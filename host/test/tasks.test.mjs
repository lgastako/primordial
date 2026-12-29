// Background tasks: spawn, await the first to finish, cancel.

import test from 'node:test';
import assert from 'node:assert/strict';
import { Host } from '../bindings.mjs';
import { Grants } from '../grants.mjs';

const bindings = {
  Slow: { interface: 'llm', provider: 'fake', delayMs: 80, replies: ['slow'] },
  Fast: { interface: 'llm', provider: 'fake', delayMs: 5, replies: ['fast'] },
};
const grants = new Grants();
const complete = (name) => ({
  endpoint: grants.issue({ name, iface: 'llm' }),
  messages: [{ role: 'user', content: 'x' }],
});
const host = () => new Host(bindings, { log: () => {} });

test('awaitAny returns the first task to finish, and keeps the other', async () => {
  const h = host();
  const slow = h.spawn(grants, 'llm.complete', complete('Slow')).id;
  const fast = h.spawn(grants, 'llm.complete', complete('Fast')).id;
  const first = await h.awaitAny([slow, fast]);
  assert.deepEqual(first, { index: 1, response: { text: 'fast' } });
  const second = await h.awaitAny([slow]);
  assert.deepEqual(second, { index: 0, response: { text: 'slow' } });
  await h.close();
});

test('a consumed task cannot be awaited again', async () => {
  const h = host();
  const id = h.spawn(grants, 'llm.complete', complete('Fast')).id;
  await h.awaitAny([id]);
  const again = await h.awaitAny([id]);
  assert.match(again.error, /does not exist/);
  await h.close();
});

test('a cancelled task is gone and its request is aborted', async () => {
  const h = host();
  const id = h.spawn(grants, 'llm.complete', complete('Slow')).id;
  h.cancel(id);
  assert.match((await h.awaitAny([id])).error, /does not exist/);
  await h.close();
});

test('a failing task settles with an error response instead of throwing', async () => {
  const h = host();
  const id = h.spawn(grants, 'llm.complete', complete('Nobody')).id;
  const r = await h.awaitAny([id]);
  assert.match(r.response.error, /no endpoint named Nobody/);
  await h.close();
});

test('tasks cannot be nested', () => {
  const h = host();
  assert.match(h.spawn(grants, 'task.await', { ids: [] }).error, /cannot run/);
  assert.match(h.spawn(grants, 'self.swap', {}).error, /cannot run/);
});

test('closing the host aborts what is still running', async () => {
  const h = host();
  h.spawn(grants, 'llm.complete', complete('Slow'));
  await h.close();
  assert.equal(h.tasks.size, 0);
});

test('rolling back a trial returns consumed and cancelled tasks, and aborts new ones', async () => {
  const h = host();
  const consumed = h.spawn(grants, 'llm.complete', complete('Fast')).id;
  const cancelled = h.spawn(grants, 'llm.complete', complete('Slow')).id;
  h.beginTrial();
  assert.equal((await h.awaitAny([consumed])).response.text, 'fast');
  h.cancel(cancelled);
  const started = h.spawn(grants, 'llm.complete', complete('Slow')).id;
  h.rollBackTrial();
  assert.equal((await h.awaitAny([consumed])).response.text, 'fast');
  assert.equal((await h.awaitAny([cancelled])).response.text, 'slow');
  assert.match((await h.awaitAny([started])).error, /does not exist/);
  await h.close();
});

test('committing a trial aborts what it cancelled', async () => {
  const h = host();
  const id = h.spawn(grants, 'llm.complete', complete('Slow')).id;
  const { abort } = h.tasks.get(id);
  h.beginTrial();
  h.cancel(id);
  assert.equal(abort.signal.aborted, false);
  h.commitTrial();
  assert.equal(abort.signal.aborted, true);
  await h.close();
});
