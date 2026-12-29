// Driving a headless Chromium through its DevTools protocol, for the tests of the
// page. Keys sent this way are the same to the page as real ones.

import { spawn } from 'node:child_process';
import { mkdtempSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { connect, firstMatch, pageWith } from './driver.mjs';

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

  const send = await connect(address);
  await send('Browser.grantPermissions', { permissions: ['clipboardReadWrite', 'clipboardSanitizedWrite'] });

  return {
    async open(url, { width = 900, height = 600 } = {}) {
      // In a window of its own: a tab behind another one isn't laid out.
      const { targetId } = await send('Target.createTarget', { url: 'about:blank', newWindow: true });
      const { sessionId } = await send('Target.attachToTarget', { targetId, flatten: true });
      const page = pageOf((method, params) => send(method, params, { sessionId }));
      await send('Emulation.setFocusEmulationEnabled', { enabled: true }, { sessionId });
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
  // An editing command has to be named, because it isn't found from the key.
  const key = async (name, commands = []) => {
    const letter = /^Ctrl-([A-Z])$/.exec(name)?.[1];
    const event = letter
      ? { key: letter.toLowerCase(), code: `Key${letter}`, windowsVirtualKeyCode: letter.charCodeAt(0), modifiers: CTRL }
      : { key: name, code: name, windowsVirtualKeyCode: NAMED[name] };
    await send('Input.dispatchKeyEvent', { type: 'rawKeyDown', ...event, commands });
    await send('Input.dispatchKeyEvent', { type: 'keyUp', ...event });
  };
  const mouse = (type, x, y) =>
    send('Input.dispatchMouseEvent', { type, x, y, button: 'left', buttons: type === 'mouseReleased' ? 0 : 1, clickCount: 1 });
  return pageWith({
    evaluate,
    key,
    copy: () => key('Ctrl-C', ['copy']),
    paste: () => key('Ctrl-V', ['paste']),
    fillClipboard: (what) => evaluate(`navigator.clipboard.writeText(${JSON.stringify(what)})`),
    async drag([x0, y0], [x1, y1]) {
      await mouse('mousePressed', x0, y0);
      await mouse('mouseMoved', x1, y1);
      await mouse('mouseReleased', x1, y1);
    },
    goTo: (url) => send('Page.navigate', { url }),
    resize: (width, height) => send('Emulation.setDeviceMetricsOverride',
      { width, height, deviceScaleFactor: 1, mobile: false }),
    async type(what) {
      for (const c of what) {
        await send('Input.dispatchKeyEvent', { type: 'keyDown', text: c, key: c });
        await send('Input.dispatchKeyEvent', { type: 'keyUp', key: c });
      }
    },
    async compose(started, what) {
      await send('Input.imeSetComposition', { text: started, selectionStart: started.length, selectionEnd: started.length });
      await send('Input.insertText', { text: what });
    },
    screenshot: async () => Buffer.from((await send('Page.captureScreenshot')).data, 'base64'),
  });
}
