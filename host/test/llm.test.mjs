import test from 'node:test';
import assert from 'node:assert/strict';
import http from 'node:http';
import { createLlm } from '../llm/index.mjs';
import { wholeText } from '../reply.mjs';

// A local server that records requests and answers with a fixed body: a text, a
// value to send as JSON, or a list of chunks to send one after the other.
async function serve(status, body) {
  const seen = [];
  const server = http.createServer((req, res) => {
    let data = '';
    req.on('data', (c) => { data += c; });
    req.on('end', async () => {
      seen.push({ url: req.url, headers: req.headers, body: data ? JSON.parse(data) : null });
      res.writeHead(status, { 'content-type': 'application/json' });
      if (!Array.isArray(body)) return res.end(typeof body === 'string' ? body : JSON.stringify(body));
      for (const chunk of body) {
        res.write(chunk);
        await new Promise((r) => setTimeout(r, 2));
      }
      return res.end();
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

// All pieces of a reply, and the error that ended it, if one did.
async function read(llm) {
  const pieces = [];
  try {
    for await (const piece of llm.stream(conversation)) pieces.push(piece);
  } catch (e) {
    return { pieces, error: e.message };
  }
  return { pieces };
}

const jsonLines = (...values) => values.map((v) => `${JSON.stringify(v)}\n`);
const events = (...values) => values.map((v) => `event: x\ndata: ${typeof v === 'string' ? v : JSON.stringify(v)}\n\n`);

// What a provider makes of a series of answers, with the request it sent.
async function reading(binding, chunks) {
  const s = await serve(200, chunks);
  const result = await read(createLlm({ baseUrl: s.url, model: 'm', ...binding }));
  await s.close();
  return { ...result, seen: s.seen[0] };
}

const ollama = (...parts) => reading({ provider: 'ollama' }, jsonLines(...parts));
const openai = (...parts) => reading({ provider: 'openai' }, events(...parts));
const anthropic = (...parts) => {
  process.env.TEST_ANTHROPIC = 'k';
  return reading({ provider: 'anthropic', apiKeyEnv: 'TEST_ANTHROPIC' }, events(...parts));
};

test('ollama: posts to /api/chat and reads lines of JSON', async () => {
  const r = await ollama(
    { message: { role: 'assistant', content: '', thinking: 'hm' } },
    { message: { content: 'hi' } },
    { message: { content: '!' } },
    { message: { content: '' }, done: true, done_reason: 'stop' },
  );
  assert.deepEqual(r.pieces, [{ thinking: 'hm' }, { text: 'hi' }, { text: '!' }]);
  assert.equal(r.error, undefined);
  assert.equal(r.seen.url, '/api/chat');
  assert.deepEqual(r.seen.body, { model: 'm', messages: conversation, stream: true });
});

test('ollama: a reply that was cut off is an error, after its pieces', async () => {
  const r = await ollama(
    { message: { content: 'and so on' } },
    { message: { content: ' and so' }, done: true, done_reason: 'length', eval_count: 2048 },
  );
  assert.deepEqual(r.pieces, [{ text: 'and so on' }, { text: ' and so' }]);
  assert.match(r.error, /stopped after 2048 tokens/);
});

test('ollama: an error in the middle, and an end that comes too early', async () => {
  assert.match((await ollama({ message: { content: 'a' } }, { error: 'out of memory' })).error, /out of memory/);
  assert.match((await ollama({ message: { content: 'a' } })).error, /before the reply was complete/);
});

test('openai-compatible: posts to /chat/completions with the key from the environment', async () => {
  process.env.TEST_KEY = 'sekret';
  const r = await reading({ provider: 'openai', apiKeyEnv: 'TEST_KEY' }, events(
    { choices: [{ delta: { role: 'assistant', content: '' } }] },
    { choices: [{ delta: { reasoning_content: 'hm' } }] },
    { choices: [{ delta: { reasoning: 'so' } }] },
    { choices: [{ delta: { content: 'yo' } }] },
    { choices: [{ delta: {}, finish_reason: 'stop' }] },
    { choices: [], usage: {} },
    '[DONE]',
  ));
  assert.deepEqual(r.pieces, [{ thinking: 'hm' }, { thinking: 'so' }, { text: 'yo' }]);
  assert.equal(r.error, undefined);
  assert.equal(r.seen.url, '/chat/completions');
  assert.equal(r.seen.headers.authorization, 'Bearer sekret');
  assert.equal(r.seen.body.stream, true);
});

test('openai-compatible: replies that were cut off are errors', async () => {
  const text = { choices: [{ delta: { content: 'half a' } }] };
  const ends = (finish_reason) => ({ choices: [{ delta: {}, finish_reason }] });
  const cut = await openai(text, ends('length'), '[DONE]');
  assert.deepEqual(cut.pieces, [{ text: 'half a' }]);
  assert.match(cut.error, /limit of tokens/);
  assert.match((await openai(text, ends('content_filter'), '[DONE]')).error, /content_filter/);
  assert.match((await openai(text)).error, /before the reply was complete/);
  assert.match((await openai(text, { error: { message: 'overloaded' } })).error, /overloaded/);
});

test('openai-compatible: a missing key is reported, not sent', async () => {
  delete process.env.NOPE_KEY;
  const llm = createLlm({ provider: 'openai', baseUrl: 'http://127.0.0.1:1', model: 'm', apiKeyEnv: 'NOPE_KEY' });
  assert.match((await read(llm)).error, /NOPE_KEY is not set/);
});

const delta = (d) => ({ type: 'content_block_delta', index: 0, delta: d });
const stopped = (stop_reason) => [{ type: 'message_delta', delta: { stop_reason } }, { type: 'message_stop' }];

test('anthropic: moves system messages into the system field', async () => {
  const r = await anthropic(
    { type: 'message_start', message: {} },
    { type: 'ping' },
    delta({ type: 'thinking_delta', thinking: 'hm' }),
    delta({ type: 'signature_delta', signature: 'xyz' }),
    { type: 'content_block_start', index: 1, content_block: { type: 'text', text: '' } },
    delta({ type: 'text_delta', text: 'ok' }),
    ...stopped('end_turn'),
  );
  assert.deepEqual(r.pieces, [{ thinking: 'hm' }, { text: 'ok' }]);
  assert.equal(r.error, undefined);
  const { url, headers, body } = r.seen;
  assert.equal(url, '/v1/messages');
  assert.equal(headers['x-api-key'], 'k');
  assert.equal(body.system, 'be brief');
  assert.deepEqual(body.messages, [{ role: 'user', content: 'hello' }]);
  assert.ok(body.max_tokens > 0);
  assert.equal(body.stream, true);
});

test('anthropic: replies that were cut off are errors', async () => {
  const text = delta({ type: 'text_delta', text: 'half a' });
  const cut = await anthropic(text, ...stopped('max_tokens'));
  assert.deepEqual(cut.pieces, [{ text: 'half a' }]);
  assert.match(cut.error, /stopped after 1024 tokens.*maxTokens/);
  assert.match((await anthropic(text, ...stopped('refusal'))).error, /refusal/);
  assert.match((await anthropic(text)).error, /before the reply was complete/);
  assert.match((await anthropic(text, { type: 'error', error: { message: 'Overloaded' } })).error, /Overloaded/);
});

test('chunks can end anywhere, even inside a character', async () => {
  const bytes = Buffer.from(events({ choices: [{ delta: { content: 'h\u00e9 \u{1F600}' }, finish_reason: 'stop' }] })
    .join('').replaceAll('\n', '\r\n'));
  const r = await reading({ provider: 'openai' }, Array.from(bytes, (_, i) => bytes.subarray(i, i + 1)));
  assert.deepEqual(r, { pieces: [{ text: 'h\u00e9 \u{1F600}' }], seen: r.seen });
});

test('a reply without any text is an error', async () => {
  const r = await ollama({ message: { thinking: 'hm' }, done: true, done_reason: 'stop' });
  assert.deepEqual(r.pieces, [{ thinking: 'hm' }]);
  assert.match(r.error, /sent no text/);
});

test('reports HTTP errors with the status', async () => {
  const s = await serve(500, 'boom');
  const llm = createLlm({ provider: 'ollama', baseUrl: s.url, model: 'm' });
  assert.match((await read(llm)).error, /answered 500: boom/);
  await s.close();
});

test('reports an unreachable service, and one that goes away', async () => {
  const llm = createLlm({ provider: 'ollama', baseUrl: 'http://127.0.0.1:1', model: 'm' });
  assert.match((await read(llm)).error, /could not reach/);
  const server = http.createServer((_req, res) => {
    res.write(jsonLines({ message: { content: 'a' } })[0]);
    setTimeout(() => res.destroy(), 20);
  });
  await new Promise((r) => server.listen(0, '127.0.0.1', r));
  const gone = await read(createLlm({ provider: 'ollama', baseUrl: `http://127.0.0.1:${server.address().port}`, model: 'm' }));
  assert.deepEqual(gone.pieces, [{ text: 'a' }]);
  assert.match(gone.error, /lost the connection/);
  await new Promise((r) => server.close(r));
});

test('reports a reply that is not JSON', async () => {
  const s = await serve(200, 'not json');
  const llm = createLlm({ provider: 'ollama', baseUrl: s.url, model: 'm' });
  assert.match((await read(llm)).error, /did not answer with JSON/);
  await s.close();
});

test('fake: cycles through replies, or echoes', async () => {
  const cycling = createLlm({ provider: 'fake', replies: ['a', 'b'] });
  const next = () => wholeText(cycling.stream([]));
  assert.deepEqual([await next(), await next(), await next()], ['a', 'b', 'a']);
  assert.equal(await wholeText(createLlm({ provider: 'fake' }).stream(conversation)), 'echo: hello');
});

test('fake: sends a reply in pieces', async () => {
  const llm = createLlm({ provider: 'fake', replies: [[{ thinking: 'hm' }, 'a', { wait: 1 }, 'b', { error: 'cut off' }]] });
  assert.deepEqual(await read(llm), { pieces: [{ thinking: 'hm' }, { text: 'a' }, { text: 'b' }], error: 'cut off' });
});
