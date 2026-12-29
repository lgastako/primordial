import test from 'node:test';
import assert from 'node:assert/strict';
import http from 'node:http';
import { createLlm } from '../llm/index.mjs';

// A local server that records requests and answers with a fixed body.
async function serve(status, body) {
  const seen = [];
  const server = http.createServer((req, res) => {
    let data = '';
    req.on('data', (c) => { data += c; });
    req.on('end', () => {
      seen.push({ url: req.url, headers: req.headers, body: data ? JSON.parse(data) : null });
      res.writeHead(status, { 'content-type': 'application/json' });
      res.end(typeof body === 'string' ? body : JSON.stringify(body));
    });
  });
  await new Promise((r) => server.listen(0, '127.0.0.1', r));
  const url = `http://127.0.0.1:${server.address().port}`;
  return { url, seen, close: () => new Promise((r) => server.close(r)) };
}

const conversation = [
  { role: 'system', content: 'be brief' },
  { role: 'user', content: 'hello' },
];

test('ollama: posts to /api/chat without streaming and reads message.content', async () => {
  const s = await serve(200, { message: { role: 'assistant', content: 'hi!' } });
  const llm = createLlm({ provider: 'ollama', baseUrl: s.url, model: 'tiny' });
  assert.equal(await llm.complete(conversation), 'hi!');
  assert.equal(s.seen[0].url, '/api/chat');
  assert.deepEqual(s.seen[0].body, { model: 'tiny', messages: conversation, stream: false });
  await s.close();
});

test('ollama: a reply that was cut off is an error', async () => {
  const s = await serve(200, { message: { content: 'and so on and so' }, done_reason: 'length', eval_count: 2048 });
  const llm = createLlm({ provider: 'ollama', baseUrl: s.url, model: 'tiny' });
  await assert.rejects(llm.complete(conversation), /stopped after 2048 tokens/);
  await s.close();
});

test('openai-compatible: posts to /chat/completions with the key from the environment', async () => {
  const s = await serve(200, { choices: [{ message: { content: 'yo' } }] });
  process.env.TEST_KEY = 'sekret';
  const llm = createLlm({ provider: 'openai', baseUrl: s.url, model: 'm', apiKeyEnv: 'TEST_KEY' });
  assert.equal(await llm.complete(conversation), 'yo');
  assert.equal(s.seen[0].url, '/chat/completions');
  assert.equal(s.seen[0].headers.authorization, 'Bearer sekret');
  await s.close();
});

test('openai-compatible: a missing key is reported, not sent', async () => {
  delete process.env.NOPE_KEY;
  const llm = createLlm({ provider: 'openai', baseUrl: 'http://127.0.0.1:1', model: 'm', apiKeyEnv: 'NOPE_KEY' });
  await assert.rejects(llm.complete(conversation), /NOPE_KEY is not set/);
});

test('anthropic: moves system messages into the system field', async () => {
  const s = await serve(200, { content: [{ type: 'text', text: 'ok' }] });
  process.env.TEST_ANTHROPIC = 'k';
  const llm = createLlm({ provider: 'anthropic', baseUrl: s.url, model: 'm', apiKeyEnv: 'TEST_ANTHROPIC' });
  assert.equal(await llm.complete(conversation), 'ok');
  const { url, headers, body } = s.seen[0];
  assert.equal(url, '/v1/messages');
  assert.equal(headers['x-api-key'], 'k');
  assert.equal(body.system, 'be brief');
  assert.deepEqual(body.messages, [{ role: 'user', content: 'hello' }]);
  assert.ok(body.max_tokens > 0);
  await s.close();
});

test('reports HTTP errors with the status', async () => {
  const s = await serve(500, 'boom');
  const llm = createLlm({ provider: 'ollama', baseUrl: s.url, model: 'm' });
  await assert.rejects(llm.complete(conversation), /answered 500/);
  await s.close();
});

test('reports an unreachable service', async () => {
  const llm = createLlm({ provider: 'ollama', baseUrl: 'http://127.0.0.1:1', model: 'm' });
  await assert.rejects(llm.complete(conversation), /could not reach/);
});

test('reports a reply that is not JSON', async () => {
  const s = await serve(200, 'not json');
  const llm = createLlm({ provider: 'ollama', baseUrl: s.url, model: 'm' });
  await assert.rejects(llm.complete(conversation), /did not answer with JSON/);
  await s.close();
});

test('fake: cycles through replies, or echoes', async () => {
  const cycling = createLlm({ provider: 'fake', replies: ['a', 'b'] });
  assert.deepEqual([await cycling.complete([]), await cycling.complete([]), await cycling.complete([])], ['a', 'b', 'a']);
  const echo = createLlm({ provider: 'fake' });
  assert.equal(await echo.complete(conversation), 'echo: hello');
});
