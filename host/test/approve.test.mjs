// The kernel's approval screen.

import test from 'node:test';
import assert from 'node:assert/strict';
import { approve, describeChange, diffLines, visible } from '../approve.mjs';
import { headless } from '../tui/headless.mjs';
import { layout, plain } from '../tui/layout.mjs';
import { nodeHost } from '../node.mjs';

const terminal = (answers, height = 12) => headless({ width: 60, height, answers });
const long = Array.from({ length: 30 }, (_, i) => `line ${i}`).join('\n');

test('shows what changes, with context, and installs on Ctrl-Y', async () => {
  const tui = terminal(['x', 'y', 'Enter', 'Ctrl-Y']);
  assert.equal(await approve(tui, 'a\nb\nc\nd\ne', 'a\nb\nC\nd\ne'), true);
  assert.deepEqual(tui.frames[0].slice(1, 7), ['  a', '  b', '- c', '+ C', '  d', '  e']);
});

test('refuses on Escape, and when nobody answers', async () => {
  assert.equal(await approve(terminal(['Escape', 'Ctrl-Y']), 'a', 'b'), false);
  assert.equal(await approve(terminal([]), 'a', 'b'), false);
});

test('cannot be approved before all of the change has been shown', async () => {
  assert.equal(await approve(terminal(['Ctrl-Y']), '', long), false);
  assert.equal(await approve(terminal([' ', ' ', ' ', ' ', 'Ctrl-Y']), '', long), true);
  const wide = terminal(['Ctrl-Y'], 6);
  assert.equal(await approve(wide, '', 'x'.repeat(600)), false);
});

test('makes invisible and reordering characters visible', () => {
  assert.equal(visible('a\x1b[2Jb\u202ec\u200bd'), 'a\\u{1b}[2Jb\\u{202e}c\\u{200b}d');
  assert.equal(visible('\u2764\ufe0f\u3164'), '\u2764\\u{fe0f}\\u{3164}');
  assert.equal(visible('e' + '\u0301'.repeat(5)), 'e' + '\u0301'.repeat(3) + '\\u{301}'.repeat(2));
  assert.deepEqual(describeChange('a', 'a\n\x1b[2K'), ['  a', '+ \\u{1b}[2K']);
  assert.deepEqual(describeChange('a', 'a'), ['(no difference in the source)']);
});

test('diffs insertions, deletions and replacements', () => {
  const apply = (d, drop) => d.filter(([m]) => m !== drop).map(([, l]) => l);
  for (const [a, b] of [['abcdef', 'abXdf'], ['', 'abc'], ['abc', ''], ['aabbaa', 'abab'], ['xyz', 'zyx']]) {
    const d = diffLines([...a], [...b]);
    assert.deepEqual(apply(d, '+'), [...a]);
    assert.deepEqual(apply(d, '-'), [...b]);
  }
});

test('text drawn by a program cannot control the terminal', () => {
  const frame = plain(layout({ type: 'lines', lines: ['a\x1b[2Jb\tc'] }, 20, 1));
  assert.deepEqual(frame, ['a\ufffd[2Jb c']);
});

test('a self binding must say who approves', () => {
  const host = nodeHost({ Self: { interface: 'self' }, Free: { interface: 'self', approve: false } }, { log: () => {} });
  assert.throws(() => host.endpoint('Self', 'self'), /who approves/);
  assert.ok(host.endpoint('Free', 'self'));
});
