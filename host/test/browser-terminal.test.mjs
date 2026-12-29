// The parts of the browser terminal that don't need a browser. The rest is
// tested in Chromium (browser/check.mjs).

import test from 'node:test';
import assert from 'node:assert/strict';
import { keyName } from '../browser/keys.mjs';
import { pieces, piecesAround } from '../browser/terminal.mjs';

const press = (key, more = {}) => ({ key, getModifierState: () => false, ...more });
const ctrl = (key, more = {}) => press(key, { ctrlKey: true, ...more });

test('keys have the names a terminal gives them', () => {
  assert.equal(keyName(press('Enter')), 'Enter');
  assert.equal(keyName(press('ArrowUp')), 'Up');
  assert.equal(keyName(ctrl('c')), 'Ctrl-C');
  assert.equal(keyName(ctrl('C')), 'Ctrl-C');
  assert.equal(keyName(ctrl('y')), 'Ctrl-Y');
  assert.equal(keyName(ctrl('h')), 'Backspace');
  assert.equal(keyName(ctrl('\u0441', { code: 'KeyC' })), 'Ctrl-C');
  assert.equal(keyName(press('x', { altKey: true })), 'Alt-x');
});

test('text and the shortcuts of the browser are left alone', () => {
  assert.equal(keyName(press('a')), null);
  assert.equal(keyName(press('Shift')), null);
  assert.equal(keyName(press('Tab', { shiftKey: true })), null);
  assert.equal(keyName(press('c', { metaKey: true })), null);
  assert.equal(keyName(ctrl('i', { shiftKey: true })), null);
  assert.equal(keyName(press('Enter', { isComposing: true })), null);
  // AltGr, and Option on a Mac, are for typing.
  assert.equal(keyName(press('@', { ctrlKey: true, altKey: true, getModifierState: () => true })), null);
  assert.equal(keyName(press('@', { altKey: true }), true), null);
  // Ctrl-V pastes, except on a Mac.
  assert.equal(keyName(ctrl('v')), null);
  assert.equal(keyName(ctrl('v'), true), 'Ctrl-V');
});

test('every character that is not ASCII gets a cell of its own', () => {
  assert.deepEqual(pieces('ab \u4f60\u00e9c'), [
    { text: 'ab ', style: '' },
    { text: '\u4f60', style: 'cell wide' },
    { text: '\u00e9', style: 'cell' },
    { text: 'c', style: '' },
  ]);
  assert.deepEqual(pieces(''), []);
  // Nothing is lost, whatever it is: line separators, lone surrogates, joiners.
  const odd = 'a\u2028\ud800\u200d\u0301\u{1f600}\u05d0z';
  assert.equal(pieces(odd).map((p) => p.text).join(''), odd);
  assert.deepEqual(pieces(odd).map((p) => p.text), ['a', '\u2028', '\ud800\u200d\u0301', '\u{1f600}', '\u05d0', 'z']);
});

test('the cursor is a cell of its own as well', () => {
  assert.deepEqual(piecesAround('> ab', 3), [
    { text: '> a', style: '' }, { text: 'b', style: 'cell cursor' },
  ]);
  assert.deepEqual(piecesAround('>', 1), [
    { text: '>', style: '' }, { text: ' ', style: 'cell cursor' },
  ]);
  assert.deepEqual(piecesAround('\u4f60\u4f60a', 2), [
    { text: '\u4f60', style: 'cell wide' }, { text: '\u4f60', style: 'cell wide cursor' }, { text: 'a', style: '' },
  ]);
});
