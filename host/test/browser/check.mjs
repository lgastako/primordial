// Run programs in a page in Chromium, served by the real executable:
//   CHROMIUM=chromium PRIMORDIAL=path node --test host/test/browser/check.mjs
// It isn't named *.test.mjs because not everyone has Chromium; BrowserSpec.hs runs
// it, or says that it was skipped.

import { after, before, describe, test } from 'node:test';
import assert from 'node:assert/strict';
import { spawn } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { firstMatch, launch } from './chromium.mjs';

const { CHROMIUM, PRIMORDIAL } = process.env;
const chat = readFileSync('examples/chat.prim', 'utf8');
const relabel = '```\nspeaker : Role -> String\nspeaker System = "system: "\nspeaker User = "me: "\nspeaker Assistant = "bot: "\n```';

let browser;
before(async () => { browser = await launch(CHROMIUM); });
after(() => browser?.close());

const chatBindings = (replies, more = {}) => ({
  Terminal: { interface: 'tui' },
  Chat: { interface: 'llm', provider: 'fake', replies, ...more },
  Self: { interface: 'self', approve: 'Terminal' },
  Compiler: { interface: 'compiler' },
});

// Serve a program and open it.
async function open(t, source, bindings, size) {
  const dir = mkdtempSync(join(tmpdir(), 'prim-browser-'));
  writeFileSync(join(dir, 'p.prim'), source);
  writeFileSync(join(dir, 'b.json'), JSON.stringify(bindings));
  const child = spawn(PRIMORDIAL, ['serve', join(dir, 'p.prim'), '--bindings', join(dir, 'b.json'), '--port', '0'],
    { stdio: ['ignore', 'pipe', 'inherit'] });
  const ended = new Promise((resolve) => { child.on('exit', resolve); });
  t.after(async () => {
    child.kill('SIGINT');
    await ended;
    rmSync(dir, { recursive: true, force: true });
  });
  return browser.open(await firstMatch(child, child.stdout, /Open (\S+)/), size);
}

describe('in Chromium', { concurrency: true }, () => {
test('the chat bot talks, changes itself after approval, and undoes it', async (t) => {
  const page = await open(t, chat, chatBindings(['hi <img src=x> \u4f60', relabel, relabel]));
  await page.until('Enter sends');
  assert.match(await page.say('hello', 'bot: hi'), /you: hello[^]*bot: hi <img src=x> \u4f60/);
  assert.equal(await page.evaluate('document.images.length'), 0);

  await page.type('/change my label');
  await page.key('Enter');
  assert.match(await page.until('Ctrl-Y install'), /- speaker User = "you: "\s+\+ speaker User = "me: "/);
  await page.key('Ctrl-Y');
  await page.until('me: hello');
  await page.say('/undo', 'not changed: the new version declined');
  await page.until('you: hello');

  await page.key('Enter');
  await page.until('Ctrl-Y install');
  await page.key('Escape');
  await page.until('not changed: the change was refused');
  await page.key('Ctrl-C');
  await page.until('The program has ended');
});

test('typing, pasting, input methods and a new window size', async (t) => {
  const page = await open(t, chat, chatBindings([]), { width: 900, height: 400 });
  await page.until('Enter sends');
  await page.type('abc');
  await page.key('Backspace');
  await page.insert('\u00e9\u4f60');
  await page.until('> ab\u00e9\u4f60');
  await page.evaluate(`{
    const data = new DataTransfer();
    data.setData('text/plain', 'one\\r\\ntwo');
    document.activeElement.dispatchEvent(new ClipboardEvent('paste', { clipboardData: data, bubbles: true }));
  }`);
  await page.until('one  two');
  const rows = 'document.querySelectorAll(".row").length';
  const rowsBefore = await page.evaluate(rows);
  await page.resize(500, 200);
  await page.holds(`${rows} < ${rowsBefore}`);
  assert.match(await page.until('one  two'), /> ab/);
  // No row is wider than the terminal, so nothing on it is out of sight.
  assert.equal(await page.evaluate(`{
    const edge = document.querySelector('.terminal').getBoundingClientRect().right;
    [...document.querySelectorAll('.row')].every((row) => {
      const range = document.createRange();
      range.selectNodeContents(row);
      return range.getBoundingClientRect().right <= edge + 0.5;
    });
  }`), true);
});

test('Ctrl-C ends a program that computes for ever, and one with a stuck request', async (t) => {
  const waitFor = (act) => `main : Resolver -> Eff ()
main res = do
  terminal <- resolve res "tui" "Terminal"
  model <- resolve res "llm" "Chat"
  case (terminal, model) of
    (Ok tui, Ok llm) -> do
      tuiDraw tui (Status "ready")
      ${act}
    _ -> pure ()

forever : Int -> Eff ()
forever n = if n < 0 then pure () else forever (n + 1)
`;
  const bindings = chatBindings([], { delayMs: 60000 });
  const [busy, stuck] = await Promise.all([
    open(t, waitFor('forever 0'), bindings),
    open(t, waitFor('_ <- llmComplete llm []\n      pure ()'), bindings),
  ]);
  await Promise.all([busy.until('ready'), stuck.until('ready')]);
  await busy.key('Ctrl-C');
  await stuck.key('Ctrl-C');
  await busy.until('stopped with Ctrl-C, because it was busy computing');
  await stuck.until('stopped with Ctrl-C');
});

test('a console program swaps itself, and one reads lines', async (t) => {
  const reader = `main : Resolver -> Eff ()
main res = do
  console <- resolve res "console" "Out"
  case console of
    Err _ -> pure ()
    Ok out -> do
      line <- consoleReadLine out
      consolePrint out ("read " <> fromMaybe "nothing" line)
`;
  const [swap, read] = await Promise.all([
    open(t, readFileSync('examples/swap.prim', 'utf8'), JSON.parse(readFileSync('examples/bindings.swap.json', 'utf8'))),
    open(t, reader, { Out: { interface: 'console' } }),
  ]);
  assert.match(await swap.until('The program has ended'), /counting by 1: 1 2 3\s+counting by 10: 13 23 33\s+done/);
  await read.holds('document.activeElement?.tagName === "INPUT"');
  await read.say('a line', 'read a line');
});

test('a second visitor without the token gets nothing', async (t) => {
  const page = await open(t, chat, chatBindings([]));
  await page.until('Enter sends');
  const { origin } = new URL(await page.evaluate('location.href'));
  await page.goTo(`${origin}/`);
  await page.until('Open the address that');
});
});
