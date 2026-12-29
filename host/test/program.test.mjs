// Running a program in a thread that the kernel can stop. The programs here are
// stand-ins; SwapSpec.hs runs real ones.

import test from 'node:test';
import assert from 'node:assert/strict';
import { compute } from '../kernel.mjs';
import { nodeHost } from '../node.mjs';
import { Program } from '../program.mjs';
import { startThread } from '../thread.mjs';

// A program whose steps take this long, or for ever.
const busy = (ms) => {
  let fail;
  return {
    stopped: null,
    step() {
      return new Promise((resolve, reject) => {
        fail = reject;
        if (ms !== Infinity) setTimeout(() => resolve({ done: true }), ms);
      });
    },
    async stop(reason) {
      this.stopped = reason;
      fail(new Error(reason));
    },
  };
};

test('a step that takes too long is stopped, if there is a limit', async () => {
  await assert.rejects(compute(nodeHost({}), busy(Infinity), {}, 20), /still computing after 0.02 s/);
  const program = busy(30);
  assert.deepEqual(await compute(nodeHost({}), program, {}), { done: true });
  await new Promise((r) => setTimeout(r, 30));
  assert.equal(program.stopped, null);
});

test('Ctrl-C reaches a program that finishes its step soon', async () => {
  const host = nodeHost({});
  let keys = 0;
  const step = compute(host, busy(20), {}, null, 500);
  assert.equal(host.io.interrupt(() => { keys++; }), true);
  assert.equal(host.io.interrupt(() => { keys++; }), true);
  assert.equal(keys, 0);
  await step;
  assert.equal(keys, 1);
  // Between steps it is none of the kernel's business.
  assert.equal(host.io.interrupt(() => { keys++; }), false);
});

test('Ctrl-C stops one that does not, and is used up by that', async () => {
  const host = nodeHost({});
  let keys = 0;
  const step = compute(host, busy(Infinity), {}, null, 20);
  host.io.interrupt(() => { keys++; });
  await assert.rejects(step, /stopped with Ctrl-C/);
  assert.equal(keys, 0);
});

test('a module that does not load is an error, not a hang', async () => {
  await assert.rejects(Program.load(startThread, new Uint8Array([1, 2, 3])), /WebAssembly/);
});
