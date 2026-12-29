// Background tasks: spawn, await the first to finish, cancel.

import test from 'node:test';
import assert from 'node:assert/strict';
import { Host } from '../bindings.mjs';

const bindings = {
  Slow: { interface: 'llm', provider: 'fake', delayMs: 80, replies: ['slow'] },
  Fast: { interface: 'llm', provider: 'fake', delayMs: 5, replies: ['fast'] },
};
const complete = (endpoint) => ({ endpoint, messages: [{ role: 'user', content: 'x' }] });
const host = () => new Host(bindings, { log: () => {} });

test('awaitAny returns the first task to finish, and keeps the other', async () => {
  const h = host();
  const slow = h.spawn('llm.complete', complete('Slow')).id;
  const fast = h.spawn('llm.complete', complete('Fast')).id;
  const first = await h.awaitAny([slow, fast]);
  assert.deepEqual(first, { index: 1, response: { text: 'fast' } });
  const second = await h.awaitAny([slow]);
  assert.deepEqual(second, { index: 0, response: { text: 'slow' } });
  await h.close();
});

test('a consumed task cannot be awaited again', async () => {
  const h = host();
  const id = h.spawn('llm.complete', complete('Fast')).id;
  await h.awaitAny([id]);
  const again = await h.awaitAny([id]);
  assert.match(again.error, /does not exist/);
  await h.close();
});

test('a cancelled task is gone and its request is aborted', async () => {
  const h = host();
  const id = h.spawn('llm.complete', complete('Slow')).id;
  h.cancel(id);
  assert.match((await h.awaitAny([id])).error, /does not exist/);
  await h.close();
});

test('a failing task settles with an error response instead of throwing', async () => {
  const h = host();
  const id = h.spawn('llm.complete', complete('Nobody')).id;
  const r = await h.awaitAny([id]);
  assert.match(r.response.error, /no endpoint named Nobody/);
  await h.close();
});

test('tasks cannot be nested', () => {
  const h = host();
  assert.match(h.spawn('task.await', { ids: [] }).error, /cannot run/);
});

test('closing the host aborts what is still running', async () => {
  const h = host();
  h.spawn('llm.complete', complete('Slow'));
  await h.close();
  assert.equal(h.tasks.size, 0);
});
