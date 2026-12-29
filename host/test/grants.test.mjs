// Capability tokens: what a token allows, and that nothing else does.

import test from 'node:test';
import assert from 'node:assert/strict';
import { Grants, matchesName, patternWithin } from '../grants.mjs';
import { Host } from '../bindings.mjs';

const host = () => new Host({ Chat: { interface: 'llm', provider: 'fake', replies: ['hi'] } }, { log: () => {} });

test('matches names against patterns', () => {
  assert.ok(matchesName('*', 'x'));
  assert.ok(matchesName('Ch*', 'Chat'));
  assert.ok(!matchesName('Ch*', 'Terminal'));
  assert.ok(matchesName('Chat', 'Chat'));
  assert.ok(!matchesName('Chat', 'Chatter'));
  assert.ok(!matchesName(null, ''));
});

test('a pattern is within another only if it allows nothing more', () => {
  assert.ok(patternWithin('*', '*'));
  assert.ok(patternWithin('A*', 'Ab*'));
  assert.ok(patternWithin('A*', 'Abc'));
  assert.ok(!patternWithin('Ab*', 'A*'));
  assert.ok(!patternWithin('A', 'A*'));
  assert.ok(!patternWithin(null, ''));
});

test('narrowing never widens, even through several steps', () => {
  const g = new Grants();
  const none = g.narrow(g.narrow(g.root, 'A*'), '*');
  assert.equal(g.pattern(none), null);
  assert.equal(g.pattern(g.narrow(none, '*')), null);
});

test('a handle works only as what it was given out as, and only where', async () => {
  const h = host();
  const [g, other] = [new Grants(), new Grants()];
  const { handle } = await h.handle(g, 'resolve', { resolver: g.root, name: 'Chat', interface: 'llm' });
  const ask = (grants, endpoint) => h.handle(grants, 'llm.complete', { endpoint, messages: [] });
  assert.deepEqual(await ask(g, handle), { text: 'hi' });
  await assert.rejects(ask(g, 'Chat'), /not a valid handle/);
  await assert.rejects(ask(g, g.root), /not a valid handle/);
  await assert.rejects(ask(other, handle), /not a valid handle/);
  await assert.rejects(h.handle(g, 'console.print', { endpoint: handle, text: '' }), /a handle for llm/);
  await assert.rejects(h.handle(g, 'resolve', { resolver: handle, name: 'Chat', interface: 'llm' }), /not a valid resolver/);
});
