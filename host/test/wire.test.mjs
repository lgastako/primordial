import test from 'node:test';
import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';

// These tests need a compiled program. The Haskell test suite passes one in
// WIRE_TEST_WASM; run on its own, build one with the executable.
let wasm = process.env.WIRE_TEST_WASM;
let built = Boolean(wasm);
if (!wasm) {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'wire-'));
  const src = path.join(dir, 'p.prim');
  fs.writeFileSync(src, 'main : Int\nmain = 0\n');
  wasm = path.join(dir, 'p.wasm');
  try {
    execFileSync('stack', ['exec', 'primordial', '--', 'build', src, '-o', wasm], { stdio: 'pipe' });
    built = true;
  } catch (_) {
    built = false;
  }
}

const { Runtime } = await import('../wasm.mjs');
const { fromExact, fromWire, toExact, toWire } = await import('../wire.mjs');

test('round-trips JSON-like values through the wasm module', { skip: !built }, async () => {
  const rt = await Runtime.fromBytes(fs.readFileSync(wasm));
  const samples = [
    null, true, false, 0, 42, -7, '', 'h\u00e9llo \u{1F600}', [], [1, 'a', [null]],
    { a: 1, b: { c: ['x'] } },
  ];
  for (const s of samples) assert.deepEqual(fromWire(rt, toWire(rt, s)), s);
});

test('exact values survive being sent to another instance', { skip: !built }, async () => {
  const [a, b] = [await Runtime.fromBytes(fs.readFileSync(wasm)), await Runtime.fromBytes(fs.readFileSync(wasm))];
  const bytes = (...xs) => new Uint8Array(xs);
  const value = { list: [null, true, false, 9007199254740993n, -(2n ** 63n), bytes(), bytes(255, 65),
    { list: [] }, { pairs: [[bytes(107), 1n], [bytes(107), { pairs: [] }]] }] };
  const sent = structuredClone(toExact(a, fromExact(a, value)));
  assert.deepEqual(sent, value);
  assert.deepEqual(toExact(b, fromExact(b, sent)), value);
});
