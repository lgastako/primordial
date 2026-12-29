// Replies that a program reads while they are being written.

import test from 'node:test';
import assert from 'node:assert/strict';
import { Grants } from '../grants.mjs';
import { nodeHost } from '../node.mjs';
import { pause } from '../pause.mjs';
import { Reply } from '../reply.mjs';

// A reply that is fed by hand: push(piece), end() and fail(message).
function fed() {
  const waiting = [];
  let wake = () => {};
  const add = (item) => { waiting.push(item); wake(); };
  const reply = new Reply(async function* start(signal) {
    signal.addEventListener('abort', () => add({ error: 'aborted' }));
    for (;;) {
      while (waiting.length === 0) await new Promise((r) => { wake = r; });
      const { piece, end, error } = waiting.shift();
      if (error) throw new Error(error);
      if (end) return;
      yield piece;
    }
  });
  return {
    reply,
    push: (piece) => add({ piece }),
    end: () => add({ end: true }),
    fail: (error) => add({ error }),
  };
}

test('gives all that has arrived since the last time, joining pieces of a kind', async () => {
  const { reply, push, end } = fed();
  const first = reply.next();
  push({ thinking: 'a' });
  assert.deepEqual(await first, { pieces: [{ thinking: 'a' }] });
  for (const piece of [{ thinking: 'b' }, { thinking: 'c' }, { text: 'd' }, { text: 'e' }]) push(piece);
  await pause(5);
  assert.deepEqual(await reply.next(), { pieces: [{ thinking: 'bc' }, { text: 'de' }] });
  push({ text: 'f' });
  end();
  await pause(5);
  assert.deepEqual(await reply.next(), { pieces: [{ text: 'f' }], end: true });
  assert.deepEqual(await reply.next(), { pieces: [], end: true });
});

test('a failure comes after everything that arrived before it', async () => {
  const { reply, push, fail } = fed();
  push({ text: 'half' });
  fail('cut off');
  await pause(5);
  assert.deepEqual(await reply.next(), { pieces: [{ text: 'half' }], error: 'cut off' });
});

const conversation = [{ role: 'user', content: 'x' }];
const setUp = (replies, grants = new Grants()) => {
  const host = nodeHost({ Chat: { interface: 'llm', provider: 'fake', replies } }, { log: () => {} });
  const endpoint = grants.issue({ name: 'Chat', iface: 'llm' });
  return { host, grants, start: () => host.handle(grants, 'llm.stream', { endpoint, messages: conversation }) };
};

test('a program reads a reply by its token, which only its own version can', async () => {
  const { host, grants, start } = setUp([[{ thinking: 'hm' }, 'hello']]);
  const { stream } = await start();
  const pieces = [];
  for (let part = {}; !part.end;) {
    part = await host.handle(grants, 'llm.next', { stream });
    assert.equal(part.error, undefined);
    pieces.push(...part.pieces);
  }
  assert.deepEqual(pieces, [{ thinking: 'hm' }, { text: 'hello' }]);
  await assert.rejects(host.handle(new Grants(), 'llm.next', { stream }), /not a valid stream/);
  await assert.rejects(host.handle(grants, 'llm.next', { stream: grants.root }), /not a valid stream/);
  await host.close();
});

test('cancelling the task that waits for a reply stops it, also when it has just finished', async () => {
  for (const before of [[], ['a']]) {
    const { host, grants, start } = setUp([[...before, { wait: 60000 }]]);
    const { stream } = await start();
    const { id } = host.spawn(grants, 'llm.next', { stream });
    await pause(5);
    host.cancel(id);
    assert.equal(grants.reply(stream).abort.signal.aborted, true);
    await host.close();
  }
});

test('replies are stopped when the version that read them is gone', async () => {
  const { host, grants, start } = setUp([[{ wait: 60000 }]]);
  const reply = grants.reply((await start()).stream);
  const waiting = reply.next();
  grants.close();
  assert.deepEqual(await waiting, { pieces: [], error: 'cancelled' });
  assert.equal(reply.abort.signal.aborted, true);
  await host.close();
});
