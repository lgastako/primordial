import test from 'node:test';
import assert from 'node:assert/strict';
import { layout, plain, wrap } from '../tui/layout.mjs';

const chat = (lines, input, status = '') => ({
  type: 'column',
  children: [
    { type: 'lines', lines },
    { type: 'rule' },
    { type: 'status', text: status },
    { type: 'input', prompt: '> ', text: input },
  ],
});

test('wraps long lines at the width', () => {
  assert.deepEqual(wrap('abcdefg', 3), ['abc', 'def', 'g']);
  assert.deepEqual(wrap('', 3), ['']);
});

test('gives the history pane the rows the fixed widgets leave', () => {
  const out = plain(layout(chat(['one', 'two'], 'hi'), 10, 8));
  assert.equal(out.length, 8);
  // five rows of history, anchored at the bottom, then rule, status, input
  assert.deepEqual(out.slice(0, 5), ['', '', '', 'one', 'two']);
  assert.equal(out[5], '\u2500'.repeat(10));
  assert.equal(out[7], '> hi');
});

test('anchors the history at the bottom and drops the oldest lines', () => {
  const out = plain(layout(chat(['a', 'b', 'c', 'd', 'e'], ''), 10, 6));
  assert.deepEqual(out.slice(0, 3), ['c', 'd', 'e']);
  assert.equal(out[3], '\u2500'.repeat(10));
  assert.equal(out[5], '>');
});

test('a line can be dim, on every row it takes, and nothing else', () => {
  const { rows } = layout({ type: 'lines', lines: ['a', { text: 'bcd\ne', style: 'dim' }, { text: 'f', style: 'inverse' }] }, 2, 5);
  assert.deepEqual(rows.map((r) => [r.text.trim(), r.style]), [['a', ''], ['bc', 'dim'], ['d', 'dim'], ['e', 'dim'], ['f', '']]);
});

test('splits embedded newlines and wraps them', () => {
  const out = plain(layout(chat(['ab\ncdefgh'], ''), 4, 7));
  assert.deepEqual(out.slice(0, 4), ['', 'ab', 'cdef', 'gh']);
});

test('puts the cursor at the end of the input', () => {
  const { cursor } = layout(chat([], 'hey'), 20, 5);
  assert.deepEqual(cursor, { row: 4, col: 5 });
});

test('shows the tail of an input that is too long', () => {
  const out = plain(layout(chat([], 'abcdefghij'), 8, 4));
  assert.equal(out[3], '> fghij');
});

test('counts code points, not UTF-16 units', () => {
  const out = plain(layout(chat(['\u{1F600}\u{1F600}\u{1F600}'], ''), 2, 6));
  assert.deepEqual(out.slice(1, 3), ['\u{1F600}\u{1F600}', '\u{1F600}']);
});

test('styles the status line and the rule', () => {
  const { rows } = layout(chat([], '', 'busy'), 12, 5);
  assert.equal(rows[2].style, 'dim');
  assert.equal(rows[3].style, 'inverse');
  assert.equal(rows[3].text.trim(), 'busy');
});

test('always produces exactly the requested size', () => {
  for (const [w, h] of [[1, 1], [5, 2], [30, 3], [80, 24]]) {
    const { rows } = layout(chat(['x'.repeat(100)], 'y'.repeat(100)), w, h);
    assert.equal(rows.length, h);
    for (const r of rows) assert.equal(Array.from(r.text).length, w);
  }
});
