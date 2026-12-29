import test from 'node:test';
import assert from 'node:assert/strict';
import { EventEmitter } from 'node:events';
import { ansi } from '../tui/ansi.mjs';

// A stand-in terminal: the ANSI implementation only needs these members.
function fakeTerminal(columns = 20, rows = 6) {
  const stdin = Object.assign(new EventEmitter(), {
    isTTY: true, raw: false,
    setRawMode(on) { this.raw = on; },
    setEncoding() {}, resume() {}, pause() {},
  });
  const written = [];
  const stdout = Object.assign(new EventEmitter(), {
    isTTY: true, columns, rows,
    write(s) { written.push(s); },
  });
  return { stdin, stdout, written };
}

const widget = (text) => ({
  type: 'column',
  children: [{ type: 'lines', lines: ['hello'] }, { type: 'input', prompt: '> ', text }],
});

test('refuses to run without a terminal', () => {
  assert.throws(() => ansi({}, { stdin: { isTTY: false }, stdout: { isTTY: false } }), /interactive terminal/);
});

test('enters the alternate screen in raw mode and restores on close', () => {
  const t = fakeTerminal();
  const tui = ansi({}, t);
  assert.equal(t.stdin.raw, true);
  assert.match(t.written.join(''), /\x1b\[\?1049h/);
  tui.close();
  assert.equal(t.stdin.raw, false);
  assert.match(t.written.join(''), /\x1b\[\?1049l/);
});

test('draws rows and puts the cursor after the input', () => {
  const t = fakeTerminal(20, 4);
  const tui = ansi({}, t);
  t.written.length = 0;
  tui.draw(widget('ab'));
  const out = t.written.join('');
  assert.match(out, /hello/);
  assert.match(out, /> ab/);
  assert.match(out, /\x1b\[4;5H/); // row 4, after "> ab"
  tui.close();
});

test('redraws only the rows that changed', () => {
  const t = fakeTerminal(20, 4);
  const tui = ansi({}, t);
  tui.draw(widget('a'));
  t.written.length = 0;
  tui.draw(widget('ab'));
  const out = t.written.join('');
  assert.doesNotMatch(out, /hello/);
  assert.match(out, /> ab/);
  tui.close();
});

test('delivers key events, queued or awaited', async () => {
  const t = fakeTerminal();
  const tui = ansi({}, t);
  t.stdin.emit('data', 'ab');
  assert.deepEqual(await tui.nextEvent(), { type: 'key', key: 'a' });
  assert.deepEqual(await tui.nextEvent(), { type: 'key', key: 'b' });
  const pending = tui.nextEvent();
  t.stdin.emit('data', '\x1b[A');
  assert.deepEqual(await pending, { type: 'key', key: 'Up' });
  tui.close();
});

test('delivers resize events with the new size', async () => {
  const t = fakeTerminal();
  const tui = ansi({}, t);
  t.stdout.columns = 50;
  t.stdout.rows = 10;
  t.stdout.emit('resize');
  assert.deepEqual(await tui.nextEvent(), { type: 'resize', width: 50, height: 10 });
  tui.close();
});

test('keys go to whoever has taken the terminal over, and then to the program again', async () => {
  const t = fakeTerminal();
  const tui = ansi({}, t);
  const program = tui.nextEvent();
  const taken = tui.takeOver();
  const answer = taken.next();
  t.stdin.emit('data', '\x19q');
  assert.deepEqual(await answer, { type: 'key', key: 'Ctrl-Y' });
  assert.deepEqual(await taken.next(), { type: 'key', key: 'q' });
  taken.release();
  t.stdin.emit('data', 'p');
  assert.deepEqual(await program, { type: 'key', key: 'p' });
  tui.close();
});

test('cancelling an answered request leaves a later one alone', async () => {
  const t = fakeTerminal();
  const tui = ansi({}, t);
  const abort = new AbortController();
  const first = tui.nextEvent(abort.signal);
  t.stdin.emit('data', 'a');
  await first;
  const second = tui.nextEvent();
  abort.abort();
  t.stdin.emit('data', 'b');
  assert.deepEqual(await second, { type: 'key', key: 'b' });
  tui.close();
});

test('Ctrl-C goes through the kernel while it takes charge of it', async () => {
  const t = fakeTerminal();
  let held = null;
  let computing = true;
  const interrupt = (deliver) => {
    if (computing) held = deliver;
    return computing;
  };
  const tui = ansi({}, { ...t, interrupt });
  const next = tui.nextEvent();
  let got = null;
  next.then((e) => { got = e; });
  t.stdin.emit('data', '\x03');
  await new Promise((r) => setImmediate(r));
  assert.equal(got, null);
  held();
  assert.deepEqual(await next, { type: 'key', key: 'Ctrl-C' });
  computing = false;
  const later = tui.nextEvent();
  t.stdin.emit('data', '\x03');
  assert.deepEqual(await later, { type: 'key', key: 'Ctrl-C' });
  tui.close();
});
