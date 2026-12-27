import test from 'node:test';
import assert from 'node:assert/strict';
import { KeyParser } from '../tui/keys.mjs';

const keys = (...chunks) => {
  const p = new KeyParser();
  return chunks.flatMap((c) => p.feed(c)).map((e) => e.key);
};

test('passes printable characters through, including non-ASCII', () => {
  assert.deepEqual(keys('ab\u00e9\u{1F600}'), ['a', 'b', '\u00e9', '\u{1F600}']);
});

test('names the control keys', () => {
  assert.deepEqual(keys('\r', '\x7f', '\t', '\x03', '\x04'), ['Enter', 'Backspace', 'Tab', 'Ctrl-C', 'Ctrl-D']);
});

test('decodes arrows and navigation keys', () => {
  assert.deepEqual(keys('\x1b[A\x1b[B\x1b[C\x1b[D'), ['Up', 'Down', 'Right', 'Left']);
  assert.deepEqual(keys('\x1bOA', '\x1b[H', '\x1b[F', '\x1b[3~', '\x1b[5~', '\x1b[6~'),
    ['Up', 'Home', 'End', 'Delete', 'PageUp', 'PageDown']);
});

test('treats a lone escape as the Escape key and escape + char as Alt', () => {
  assert.deepEqual(keys('\x1b'), ['Escape']);
  assert.deepEqual(keys('\x1bx'), ['Alt-x']);
});

test('waits for the rest of a split escape sequence', () => {
  assert.deepEqual(keys('\x1b[', 'A'), ['Up']);
  assert.deepEqual(keys('\x1b[3', '~'), ['Delete']);
});

test('turns bracketed paste into plain characters, newlines into spaces', () => {
  assert.deepEqual(keys('\x1b[200~a\nb\x1b[201~c'), ['a', ' ', 'b', 'c']);
});
