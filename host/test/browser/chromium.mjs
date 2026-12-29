// Driving a headless Chromium through its DevTools protocol, for the tests of the
// page. Keys sent this way are the same to the page as real ones.

import { spawn } from 'node:child_process';
import { mkdtempSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';

const CTRL = 2;
const NAMED = { Enter: 13, Backspace: 8, Escape: 27, ArrowUp: 38, ArrowDown: 40, PageDown: 34 };

export async function launch(executable) {
  const dir = mkdtempSync(join(tmpdir(), 'prim-chromium-'));
  const child = spawn(executable, [
    '--headless', '--disable-gpu', '--no-proxy-server', '--no-first-run', '--remote-debugging-port=0',
    // Its sandbox doesn't work in most containers, and it only opens our page.
    ...(process.platform === 'linux' ? ['--no-sandbox'] : []),
    `--user-data-dir=${dir}`, 'about:blank',
  ], { stdio: ['ignore', 'ignore', 'pipe'] });
  const exited = new Promise((resolve) => { child.on('exit', resolve); });
  const address = await firstMatch(child, child.stderr, /DevTools listening on (\S+)/);

  const socket = new WebSocket(address);
  await new Promise((resolve, reject) => {
    socket.onopen = resolve;
    socket.onerror = () => reject(new Error('could not connect to the browser'));
  });
  const pending = new Map();
  let last = 0;
  socket.onmessage = ({ data }) => {
    const { id, result, error } = JSON.parse(data);
    const waiting = pending.get(id);
    pending.delete(id);
    if (error) waiting?.reject(new Error(error.message));
    else waiting?.resolve(result);
  };
  const send = (method, params = {}, sessionId = undefined) => new Promise((resolve, reject) => {
    pending.set(++last, { resolve, reject });
    socket.send(JSON.stringify({ id: last, method, params, sessionId }));
  });

  return {
    async open(url, { width = 900, height = 600 } = {}) {
      // In a window of its own: a tab behind another one isn't laid out.
      const { targetId } = await send('Target.createTarget', { url: 'about:blank', newWindow: true });
      const { sessionId } = await send('Target.attachToTarget', { targetId, flatten: true });
      const page = pageOf((method, params) => send(method, params, sessionId));
      await send('Emulation.setFocusEmulationEnabled', { enabled: true }, sessionId);
      await page.resize(width, height);
      await page.goTo(url);
      return page;
    },
    async close() {
      child.kill();
      await exited;
      rmSync(dir, { recursive: true, force: true, maxRetries: 5, retryDelay: 100 });
    },
  };
}

function pageOf(send) {
  const evaluate = async (expression) => {
    const { result, exceptionDetails } = await send('Runtime.evaluate',
      { expression, awaitPromise: true, returnByValue: true });
    if (exceptionDetails) throw new Error(exceptionDetails.exception?.description ?? exceptionDetails.text);
    return result.value;
  };
  const key = async (name) => {
    const letter = /^Ctrl-([A-Z])$/.exec(name)?.[1];
    const event = letter
      ? { key: letter.toLowerCase(), code: `Key${letter}`, windowsVirtualKeyCode: letter.charCodeAt(0), modifiers: CTRL }
      : { key: name, code: name, windowsVirtualKeyCode: NAMED[name] };
    await send('Input.dispatchKeyEvent', { type: 'rawKeyDown', ...event });
    await send('Input.dispatchKeyEvent', { type: 'keyUp', ...event });
  };
  // Everything on the page, one line per row.
  const text = () => evaluate('document.body.innerText');
  const page = {
    evaluate,
    key,
    text,
    goTo: (url) => send('Page.navigate', { url }),
    resize: (width, height) => send('Emulation.setDeviceMetricsOverride',
      { width, height, deviceScaleFactor: 1, mobile: false }),
    async type(what) {
      for (const c of what) await send('Input.dispatchKeyEvent', { type: 'char', text: c, key: c });
    },
    insert: (what) => send('Input.insertText', { text: what }),
    // Wait until an expression is true.
    async holds(expression, ms = 20000) {
      const deadline = Date.now() + ms;
      while (!await evaluate(expression).catch(() => false)) {
        if (Date.now() > deadline) {
          throw new Error(`this was never true on the page: ${expression}\n--- it shows:\n${await text()}`);
        }
        await new Promise((r) => { setTimeout(r, 20); });
      }
    },
    // Wait until some text is on the page, and get all of it.
    async until(wanted) {
      await page.holds(`document.body.innerText.includes(${JSON.stringify(wanted)})`);
      return text();
    },
    async say(what, shows) {
      await page.type(what);
      await key('Enter');
      return page.until(shows);
    },
    async screenshot() {
      return Buffer.from((await send('Page.captureScreenshot')).data, 'base64');
    },
  };
  return page;
}

// Wait for a child process to print something.
export function firstMatch(child, stream, pattern) {
  return new Promise((resolve, reject) => {
    let seen = '';
    stream.on('data', (chunk) => {
      seen += chunk;
      const match = pattern.exec(seen);
      if (match) resolve(match[1]);
    });
    child.on('error', reject);
    child.on('exit', () => reject(new Error(`it ended without printing ${pattern}:\n${seen}`)));
  });
}
