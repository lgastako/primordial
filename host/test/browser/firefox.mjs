// Driving a headless Firefox through WebDriver BiDi, for the tests of the page.
// Keys sent this way are the same to the page as real ones.

import { spawn } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { connect, firstMatch, pageWith } from './driver.mjs';

// What WebDriver calls the keys that aren't characters.
const NAMED = {
  Enter: '\ue007', Backspace: '\ue003', Escape: '\ue00c',
  ArrowUp: '\ue013', ArrowDown: '\ue015', PageDown: '\ue00f',
};
const CTRL = '\ue009';

const PREFERENCES = {
  'network.proxy.type': 0,
  // Every window behaves as if it were the one in front.
  'focusmanager.testmode': true,
};

export async function launch(executable) {
  const dir = mkdtempSync(join(tmpdir(), 'prim-firefox-'));
  writeFileSync(join(dir, 'user.js'), Object.entries(PREFERENCES)
    .map(([name, value]) => `user_pref(${JSON.stringify(name)}, ${JSON.stringify(value)});\n`).join(''));
  const child = spawn(executable,
    // System access is for `compose`.
    ['--headless', '--no-remote', '--profile', dir, '--remote-debugging-port=0', '--remote-allow-system-access', 'about:blank'],
    { stdio: ['ignore', 'ignore', 'pipe'] });
  const exited = new Promise((resolve) => { child.on('exit', resolve); });
  const address = await firstMatch(child, child.stderr, /WebDriver BiDi listening on (\S+)/);
  const send = await connect(`${address}/session`);
  await send('session.new', { capabilities: {} });

  return {
    async open(url, { width = 900, height = 600 } = {}) {
      const { context } = await send('browsingContext.create', { type: 'window' });
      const page = pageOf((method, params) => send(method, { context, ...params }), context);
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

function pageOf(send, context) {
  const act = (input) => send('input.performActions', { actions: [input] });
  const press = (...values) => act({
    type: 'key',
    id: 'keyboard',
    actions: [
      ...values.map((value) => ({ type: 'keyDown', value })),
      ...values.toReversed().map((value) => ({ type: 'keyUp', value })),
    ],
  });
  const evaluateIn = async (target, expression, more = {}) => {
    const { result, exceptionDetails } = await send('script.evaluate',
      { expression, target: { context: target }, awaitPromise: true, ...more });
    if (exceptionDetails) throw new Error(exceptionDetails.text);
    return result.value;
  };
  const evaluate = (expression) => evaluateIn(context, expression);
  return pageWith({
    evaluate,
    key(name) {
      const letter = /^Ctrl-([A-Z])$/.exec(name)?.[1];
      return letter ? press(CTRL, letter.toLowerCase()) : press(NAMED[name]);
    },
    copy: () => press(CTRL, 'c'),
    paste: () => press(CTRL, 'v'),
    fillClipboard: (what) =>
      evaluateIn(context, `navigator.clipboard.writeText(${JSON.stringify(what)})`, { userActivation: true }),
    drag: ([x0, y0], [x1, y1]) => act({
      type: 'pointer',
      id: 'mouse',
      actions: [
        { type: 'pointerMove', x: x0, y: y0 },
        { type: 'pointerDown', button: 0 },
        { type: 'pointerMove', x: x1, y: y1 },
        { type: 'pointerUp', button: 0 },
      ],
    }),
    goTo: (url) => send('browsingContext.navigate', { url, wait: 'none' }),
    resize: (width, height) => send('browsingContext.setViewport', { viewport: { width, height } }),
    async type(what) {
      for (const c of what) await press(c);
    },
    // BiDi has nothing for input methods, but Firefox's own window can act as one. The text
    // only arrives if that window is in front.
    async compose(started, what) {
      const url = await evaluate('location.href');
      const { contexts } = await send('browsingContext.getTree', { 'moz:scope': 'chrome', context: undefined });
      const found = await Promise.all(contexts.map((window) => evaluateIn(window.context, `(async () => {
        const browser = globalThis.gBrowser?.selectedBrowser;
        if (browser?.currentURI.spec !== ${JSON.stringify(url)}) return false;
        browser.focus();
        const method = Cc['@mozilla.org/text-input-processor;1'].createInstance(Ci.nsITextInputProcessor);
        if (!method.beginInputTransactionForTests(window)) throw new Error('no input method');
        method.setPendingCompositionString(${JSON.stringify(started)});
        method.appendClauseToPendingComposition(${started.length}, method.ATTR_RAW_CLAUSE);
        method.flushPendingComposition();
        method.commitCompositionWith(${JSON.stringify(what)});
        return true;
      })()`)));
      if (!found.includes(true)) throw new Error('the window of the page was not found');
    },
    screenshot: async () => Buffer.from((await send('browsingContext.captureScreenshot')).data, 'base64'),
  });
}
