// Run programs in a page in a real browser, served by the real executable.
// check-chromium.mjs and check-firefox.mjs do that, each in its browser:
//   CHROMIUM=chromium PRIMORDIAL=path node --test host/test/browser/check-chromium.mjs
//   FIREFOX=firefox PRIMORDIAL=path node --test host/test/browser/check-firefox.mjs
// They aren't named *.test.mjs because not everyone has the browsers; BrowserSpec.hs
// runs them, or says that they were skipped.

import { after, before, describe, test } from 'node:test';
import assert from 'node:assert/strict';
import { execFile, spawn } from 'node:child_process';
import { mkdirSync, mkdtempSync, readFileSync, readdirSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { promisify } from 'node:util';
import { directoryStore } from '../../directory.mjs';
import { Versions, makeArtifact } from '../../versions.mjs';
import { firstMatch } from './driver.mjs';

const { PRIMORDIAL } = process.env;
const chat = readFileSync('examples/chat.prim', 'utf8');
const relabel = '```\nspeaker : Role -> String\nspeaker System = "system: "\nspeaker User = "me: "\nspeaker Assistant = "bot: "\n```';

let browser;

const chatBindings = (replies, more = {}) => ({
  Terminal: { interface: 'tui' },
  Chat: { interface: 'llm', provider: 'fake', replies, ...more },
  Self: { interface: 'self', approve: 'Terminal' },
  Compiler: { interface: 'compiler', with: 'own' },
});

// A directory with a program and bindings for it.
function setUp(t, source, bindings) {
  const dir = mkdtempSync(join(tmpdir(), 'prim-browser-'));
  t.after(() => rmSync(dir, { recursive: true, force: true }));
  writeFileSync(join(dir, 'p.prim'), source);
  writeFileSync(join(dir, 'b.json'), JSON.stringify(bindings));
  return dir;
}

const command = (dir, name, ...args) => [name, join(dir, 'p.prim'), '--bindings', join(dir, 'b.json'), ...args];

// Serve what is in the directory: { address, stop }.
const serve = (t, dir, ...args) => serveIn(t, dir, process.env, ...args);

async function serveIn(t, dir, env, ...args) {
  const child = spawn(PRIMORDIAL, command(dir, 'serve', '--port', '0', ...args), { env, stdio: ['ignore', 'pipe', 'inherit'] });
  const ended = new Promise((resolve) => { child.on('exit', resolve); });
  const stop = () => {
    child.kill('SIGINT');
    return ended;
  };
  t.after(stop);
  return { address: await firstMatch(child, child.stdout, /Open (\S+)/), stop };
}

// Serve a program and open it.
async function open(t, source, bindings, size) {
  return browser.open((await serve(t, setUp(t, source, bindings))).address, size);
}

export const checkIn = (name, launch) => describe(`in ${name}`, () => {
before(async () => { browser = await launch(); });
after(() => browser?.close());

describe('many pages at once', { concurrency: true }, () => {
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

test('a reply is shown while it arrives, and Escape stops it', async (t) => {
  const page = await open(t, chat, chatBindings([[{ thinking: 'hmm' }, { wait: 500 }, 'Hel', { wait: 60000 }, 'lo']]));
  await page.until('Enter sends');
  await page.say('hi', '(thinking) hmm');
  await page.until('thinking... 3 characters');
  await page.until('bot: Hel');
  await page.until('writing... 3 characters');
  const dim = '[...document.querySelectorAll(".row.dim")].map((row) => row.textContent).join("")';
  assert.match(await page.evaluate(dim), /\(thinking\) hmm/);
  assert.doesNotMatch(await page.evaluate(dim), /bot:/);
  await page.key('Escape');
  await page.until('cancelled');
});

test('versions are shared with `primordial run`, and last', async (t) => {
  const bindings = chatBindings([relabel]);
  bindings.Self.versions = 'kept';
  const dir = setUp(t, chat, bindings);
  const first = await serve(t, dir);
  const page = await browser.open(first.address);
  await page.until('Enter sends');
  await page.type('/change my label');
  await page.key('Enter');
  await page.until('Ctrl-Y install');
  await page.key('Ctrl-Y');
  await page.until('I have changed');
  await page.say('hello', 'me: hello');   // this confirms it
  await page.goTo(first.address);
  await page.until('Enter sends');
  await page.say('again', 'me: again');
  await first.stop();

  // Under Node it starts from the same version.
  const Terminal = { interface: 'tui', implementation: 'headless', width: 80, script: [{ text: 'hi' }, 'Enter', 'Ctrl-C'] };
  writeFileSync(join(dir, 'b.json'), JSON.stringify({ ...bindings, Terminal }));
  const { stdout } = await promisify(execFile)(PRIMORDIAL, command(dir, 'run'));
  assert.match(stdout, /me: hi/);

  // Going back is asked for once, and is still so after a reload.
  const second = await serve(t, dir, '--version', '1');
  const back = await browser.open(second.address);
  for (let i = 0; i < 2; i++) {
    await back.until('Enter sends');
    await back.say('hello', 'you: hello');
    await back.goTo(second.address);
  }
  assert.equal(readdirSync(join(dir, 'kept', 'versions')).length, 3);
});

test('a version from before the boundary had a number is compiled again', async (t) => {
  const bindings = chatBindings([]);
  bindings.Self.versions = 'kept';
  const dir = setUp(t, chat, bindings);
  const build = (source) => {
    writeFileSync(join(dir, 'other.prim'), source);
    return promisify(execFile)(PRIMORDIAL, ['build', '--program', join(dir, 'other.prim'), '-o', join(dir, 'other.wasm')]);
  };
  // Without its number, which is in a section of this name, and without what `main` needs to run.
  const older = async (source) => {
    await build(source);
    const text = readFileSync(join(dir, 'other.wasm'), 'latin1');
    const without = text.replace('primordial.boundary', 'primordial.boundarx').replace('get_main', 'get_niam');
    assert.notEqual(without, text);
    return makeArtifact(Buffer.from(without, 'latin1'), source);
  };
  const kept = new Versions(directoryStore(join(dir, 'kept')));
  await kept.record(await older(chat), 'file', 'p.prim');
  await kept.record(await older(chat.replace('Enter sends', 'Return sends')), 'change', 'say return');
  const { address } = await serve(t, dir);
  const page = await browser.open(address);
  for (let i = 0; i < 2; i++) {
    await page.until('Return sends');
    await page.goTo(address);
  }
  assert.deepEqual((await kept.list()).map((v) => v.note), ['p.prim', 'say return', 'version 2, compiled again']);
});

test('recursion that is too deep is reported as that', async (t) => {
  const page = await open(t, `count : Int -> Int
count n = if n == 0 then 0 else 1 + count (n - 1)

main : Resolver -> Eff {Console} ()
main res = do
  console <- resolve res console "Out"
  case console of
    Err _ -> pure ()
    Ok out -> consolePrint out (showInt (count 10000000))
`, { Out: { interface: 'console' } });
  await page.until('runtime error: stack overflow (recursion too deep)');
});

test('Ctrl-C ends a program that computes for ever, and one with a stuck request', async (t) => {
  const waitFor = (act) => `main : Resolver -> Eff {Tui, Llm, Console} ()
main res = do
  terminal <- resolve res tui "Terminal"
  model <- resolve res llm "Chat"
  case (terminal, model) of
    (Ok tui, Ok llm) -> do
      tuiDraw tui (Status "ready")
      ${act}
    _ -> pure ()

forever : Int -> Eff r ()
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
  const reader = `main : Resolver -> Eff {Tui, Llm, Console} ()
main res = do
  console <- resolve res console "Out"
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
  const swapped = await swap.until('The program has ended');
  assert.match(swapped, /counting by 1: 1 2 3\s+counting by 10: 13 23 33\s+done/);
  assert.doesNotMatch(swapped, /disagree/);   // both compilers were used
  await read.holds('document.activeElement?.tagName === "INPUT"');
  await read.say('a line', 'read a line');
});

// A command that runs the executable, but not quite: some lines of a shell script do something else.
function commandWith(dir, before, after) {
  writeFileSync(join(dir, 'command.sh'), `${before}\n"$PRIMORDIAL" "$@" || exit 1\n${after}\n`);
  return ['sh', join(dir, 'command.sh')];
}

test('the chat bot changes itself in a page whose server does not compile', async (t) => {
  const bindings = chatBindings([relabel]);
  const dir = setUp(t, chat, bindings);
  // v0 can't even say that there are errors, so there is nothing to compare with.
  bindings.Compiler = { interface: 'compiler', command: commandWith(dir, '[ "$1" != build ] || kill -9 $$', '') };
  writeFileSync(join(dir, 'b.json'), JSON.stringify(bindings));
  const page = await browser.open((await serve(t, dir)).address);
  await page.until('Enter sends');
  await page.type('/change my label');
  await page.key('Enter');
  await page.until('Ctrl-Y install');
  await page.key('Ctrl-Y');
  await page.until('I have changed');
  await page.say('hello', 'me: hello');
});

test('a wrong compiler in the page is noticed', async (t) => {
  const bindings = JSON.parse(readFileSync('examples/bindings.swap.json', 'utf8'));
  const dir = setUp(t, readFileSync('examples/swap.prim', 'utf8'), bindings);
  bindings.Compiler.command = commandWith(dir, '', '[ "$1" != compiler ] || printf "\\ntooMany = 1\\n" >> "$3/Prelude.prim"');
  writeFileSync(join(dir, 'b.json'), JSON.stringify(bindings));
  const temporary = join(dir, 'tmp');
  mkdirSync(temporary);
  const page = await browser.open((await serveIn(t, dir, { ...process.env, TMPDIR: temporary })).address);
  const text = await page.until('The program has ended');
  assert.match(text, /13 23 33\s+done/);
  assert.match(text, /the two compilers disagree: .* made a module .* v0 made a module/);
  const [kept] = readdirSync(temporary).filter((name) => name.startsWith('primordial-disagreement-'));
  assert.deepEqual(readdirSync(join(temporary, kept)).sort(), ['old.prim', 'program.prim']);
});

test('a second visitor without the token gets nothing', async (t) => {
  const page = await open(t, chat, chatBindings([]));
  await page.until('Enter sends');
  const { origin } = new URL(await page.evaluate('location.href'));
  await page.goTo(`${origin}/`);
  await page.until('Open the address that');
});
});

// All pages share the clipboard, and an input method only works in the window in front.
describe('one page after the other', () => {
test('typing, input methods and a new window size', async (t) => {
  const page = await open(t, chat, chatBindings([]), { width: 900, height: 400 });
  await page.until('Enter sends');
  await page.type('abc');
  await page.key('Backspace');
  await page.compose('ni', '\u00e9\u4f60');
  await page.until('> ab\u00e9\u4f60 ');
  await page.type('one  two');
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

const otherKeys = process.platform === 'darwin' && 'on a Mac, Command is the key for that';
test('pasting, and Ctrl-C copies what is selected and then is the program\'s again', { skip: otherKeys }, async (t) => {
  const page = await open(t, chat, chatBindings(['hello']));
  await page.until('Enter sends');
  await page.say('hi', 'bot: hello');
  const [left, top, right] = JSON.parse(await page.evaluate(`{
    const row = [...document.querySelectorAll('.row')].find((r) => r.textContent.startsWith('bot: hello'));
    const range = document.createRange();
    range.setStart(row.firstChild, 0);
    range.setEnd(row.firstChild, 'bot: hello'.length);
    const box = range.getBoundingClientRect();
    JSON.stringify([box.left, box.top + box.height / 2, box.right]);
  }`)).map(Math.round);
  await page.drag([left + 1, top], [right, top]);
  assert.equal(await page.evaluate('String(getSelection())'), 'bot: hello');
  await page.copy();
  await page.holds('getSelection().isCollapsed');
  // In Firefox a slash opens a search, unless the page is quicker.
  await page.type('/x ');
  await page.until('> /x ');
  await page.paste();
  await page.until('> /x bot: hello');
  await page.fillClipboard('one\r\ntwo');
  await page.paste();
  await page.until('> /x bot: helloone  two');
  await page.key('Ctrl-C');
  await page.until('The program has ended');
});
});
});
