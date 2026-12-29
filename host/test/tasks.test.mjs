// Background tasks: spawn, await the first to finish, cancel.

import test from 'node:test';
import assert from 'node:assert/strict';
import { nodeHost } from '../node.mjs';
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
const host = () => nodeHost(bindings, { log: () => {} });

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

test('cancelling a fork aborts it and all it started that was not collected', async () => {
  const h = host();
  const fork = h.fork('main');
  const inner = h.fork(fork.id);
  const slow = h.tasks.get(h.spawn(grants, 'llm.complete', complete('Slow'), inner.id).id);
  const kept = h.tasks.get(h.spawn(grants, 'llm.complete', complete('Slow'), 'main').id);
  const collected = h.fork(fork.id);
  const grandchild = h.fork(collected.id);
  collected.finish();
  assert.deepEqual(await h.awaitAny([collected.id], 'main'), { index: 0, fork: collected.id });
  h.cancel(fork.id);
  assert.deepEqual([fork, inner, slow].map((t) => t.abort.signal.aborted), [true, true, true]);
  // What was started by the one that main collected is main's now.
  assert.deepEqual([kept, grandchild].map((t) => t.abort.signal.aborted), [false, false]);
  assert.deepEqual([...h.tasks.keys()], [kept.id, grandchild.id]);
  await h.close();
});

test('of two that wait for the same task, only one gets it', async () => {
  const h = host();
  const { id } = h.spawn(grants, 'llm.complete', complete('Fast'));
  const [a, b] = await Promise.all([h.awaitAny([id]), h.awaitAny([id], 'fork')]);
  assert.equal(a.response.text, 'fast');
  assert.match(b.error, /already consumed/);
  await h.close();
});

test('waiting that is cancelled consumes nothing', async () => {
  const h = host();
  const { id } = h.spawn(grants, 'llm.complete', complete('Fast'));
  const abort = new AbortController();
  const waiting = h.awaitAny([id], 'fork', abort.signal);
  abort.abort();
  assert.match((await waiting).error, /cancelled/);
  assert.equal((await h.awaitAny([id])).response.text, 'fast');
  await h.close();
});

test('forks stay with the old version during a trial', async () => {
  for (const commit of [true, false]) {
    const h = host();
    const fork = h.fork('main');
    const { id } = h.spawn(grants, 'llm.complete', complete('Fast'), fork.id);
    const task = h.tasks.get(id);
    const waiting = h.awaitAny([id], fork.id, fork.abort.signal);
    h.beginTrial();
    assert.match((await h.awaitAny([fork.id])).error, /does not exist/);
    const added = h.fork('main');
    if (commit) {
      h.commitTrial();
      assert.deepEqual([fork, task, added].map((t) => t.abort.signal.aborted), [true, true, false]);
    } else {
      // The old fork's request went on, and it has got its task.
      assert.equal((await waiting).response.text, 'fast');
      h.rollBackTrial();
      assert.deepEqual([fork, added].map((t) => t.abort.signal.aborted), [false, true]);
      assert.deepEqual([...h.tasks.keys()], [fork.id]);
    }
    await h.close();
  }
});
