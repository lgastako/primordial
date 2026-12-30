// The server behind `primordial serve`: who may use it, and what it tells the page.

import test from 'node:test';
import assert from 'node:assert/strict';
import { existsSync, mkdtempSync, rmSync } from 'node:fs';
import { request } from 'node:http';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { Rejected } from '../compiling.mjs';
import { remote } from '../browser/remote.mjs';
import { nodeHost } from '../node.mjs';
import { wholeText } from '../reply.mjs';
import { pause } from '../pause.mjs';
import { createPageServer, listen } from '../server.mjs';
import { Versions, makeArtifact } from '../versions.mjs';

const program = { name: 'p.prim', source: 'main = 0', module: new Uint8Array([0, 97, 115, 109]) };
const bindings = {
  Chat: { interface: 'llm', provider: 'fake', replies: ['hi'] },
  Slow: { interface: 'llm', provider: 'fake', delayMs: 60000 },
  Real: { interface: 'llm', provider: 'openai', baseUrl: 'http://secret.example', model: 'm', apiKeyEnv: 'SECRET_KEY' },
  Odd: { interface: 'llm', provider: 'nonesuch' },
  Compiler: { interface: 'compiler', command: ['/nowhere/secret-compiler'] },
  Self: { interface: 'self', approve: 'Terminal', versions: '/secret/dir' },
  Terminal: { interface: 'tui' },
};

async function serving(t, host = nodeHost(bindings, { log: () => {} })) {
  const { server, token } = createPageServer(host, program);
  const port = await listen(server, 0, '127.0.0.1');
  t.after(() => { server.closeAllConnections(); server.close(); });
  const origin = `http://localhost:${port}`;
  // Requests as they are, with the headers of a page unless told otherwise.
  const ask = (path, { method = 'GET', headers = {}, body = '' } = {}) => new Promise((resolve, reject) => {
    const req = request({ host: '127.0.0.1', port, path, method, headers: { host: `localhost:${port}`, ...headers } }, (res) => {
      let text = '';
      res.on('data', (chunk) => { text += chunk; });
      res.on('end', () => resolve({ status: res.statusCode, headers: res.headers, text }));
    });
    req.on('error', reject);
    req.end(body);
  });
  const post = (path, body, headers = { origin }) =>
    ask(path, { method: 'POST', headers, body: JSON.stringify(body) });
  return { port, token, origin, ask, post, host, close: () => server.closeAllConnections() };
}

test('serves the page and its modules, and nothing else', async (t) => {
  const { token, ask } = await serving(t);
  const page = await ask(`/${token}/`);
  assert.equal(page.status, 200);
  assert.match(page.headers['content-security-policy'], /default-src 'none'.*frame-ancestors 'none'/);
  assert.match(page.text, /host\/browser\/page.mjs/);
  assert.equal((await ask(`/${token}/host/browser/page.mjs`)).headers['content-type'], 'text/javascript; charset=utf-8');
  assert.equal((await ask(`/${token}`)).headers.location, `/${token}/`);
  for (const path of ['host/test/server.test.mjs', 'host/../../package.yaml', 'host/%2e%2e/package.yaml', '../', 'api/start']) {
    assert.equal((await ask(`/${token}/${path}`)).status, 404, path);
  }
});

test('nothing is served without the token', async (t) => {
  const { token, ask, post } = await serving(t);
  const wrong = token.replace(/^./, (c) => (c === 'A' ? 'B' : 'A'));
  for (const path of ['/', '/host/kernel.mjs', `/${wrong}/`, `/${token}x/`, `//${token}/`, `/?${token}`]) {
    assert.equal((await ask(path)).status, 403, path);
  }
  assert.equal((await post(`/${wrong}/api/start`, {})).status, 403);
});

test('other web sites are refused even with the token', async (t) => {
  const { port, token, ask, post } = await serving(t);
  for (const host of [`evil.example:${port}`, 'localhost.evil.example', `192.168.1.2:${port}`]) {
    assert.equal((await ask(`/${token}/`, { headers: { host } })).status, 403, host);
  }
  const start = `/${token}/api/start`;
  assert.equal((await post(start, {})).status, 200);
  for (const other of ['http://evil.example', 'null', 'http://localhost:1', `https://localhost:${port}`]) {
    assert.equal((await post(start, {}, { origin: other })).status, 403, other);
  }
  assert.equal((await post(start, {}, {})).status, 403);
  assert.equal((await ask(`/${token}/`, { headers: { origin: 'http://evil.example' } })).status, 403);
  // The same machine by another name, as with a published port.
  const other = { host: 'localhost:9999', origin: 'http://localhost:9999' };
  assert.equal((await post(start, {}, other)).status, 200);
});

test('the page learns what the endpoints are, but not what is behind them', async (t) => {
  const { token, post } = await serving(t);
  const { text } = await post(`/${token}/api/start`, {});
  assert.doesNotMatch(text, /secret/i);
  assert.deepEqual(JSON.parse(text), {
    name: 'p.prim',
    source: 'main = 0',
    bindings: {
      Chat: { interface: 'llm' },
      Slow: { interface: 'llm' },
      Real: { interface: 'llm' },
      Odd: { interface: 'llm', error: 'unknown llm provider nonesuch' },
      Compiler: { interface: 'compiler', with: 'both' },
      Self: { interface: 'self', approve: 'Terminal', versions: 'the server' },
      Terminal: { interface: 'tui' },
    },
  });
});

// What the page uses to ask, with a fetch that sends the Origin a browser would.
function pageOf({ origin, token }, ended = new AbortController()) {
  const real = globalThis.fetch;
  globalThis.fetch = (url, options) => real(url, { ...options, headers: { ...options.headers, origin } });
  return { api: remote(new URL(`${origin}/${token}/api/`), ended.signal), restore: () => { globalThis.fetch = real; } };
}

test('relays requests, failures and cancelling', async (t) => {
  const s = await serving(t);
  const { api, restore } = pageOf(s);
  t.after(restore);
  const messages = [{ role: 'user', content: 'x' }];
  assert.equal(await wholeText(api.pieces('Chat', messages)), 'hi');
  assert.deepEqual([...await api.bytes('module')], [0, 97, 115, 109]);
  await assert.rejects(wholeText(api.pieces('Compiler', messages)), /bound as compiler, not llm/);
  await assert.rejects(api.bytes('compile', { endpoint: 'Compiler', source: 'x' }), /ENOENT/);
  await assert.rejects(api.value('constructor'), /no such operation/);

  // Cancelling in the page cancels what the server is doing.
  const abort = new AbortController();
  const reached = Promise.withResolvers();
  s.host.endpoints.set('Slow', {
    async* stream(_, given) {
      reached.resolve(given);
      await pause(60000, given);
    },
  });
  const reading = assert.rejects(wholeText(api.pieces('Slow', messages, abort.signal)), /cancelled/);
  const signal = await reached.promise;
  abort.abort();
  await reading;
  if (!signal.aborted) await new Promise((resolve) => { signal.addEventListener('abort', resolve); });
});

test('relays the pieces of a reply as they come', async (t) => {
  const s = await serving(t);
  const { api, restore } = pageOf(s);
  t.after(restore);
  // The server goes on only when the page has got what there was.
  const got = [Promise.withResolvers(), Promise.withResolvers()];
  s.host.endpoints.set('Slow', {
    async* stream() {
      yield { thinking: 'h\u00e9\nm' };
      await got[0].promise;
      yield { text: 'a' };
      await got[1].promise;
      throw new Error('cut off');
    },
  });
  const pieces = [];
  await assert.rejects(async () => {
    for await (const piece of api.pieces('Slow', [])) got[pieces.push(piece) - 1].resolve();
  }, /^Error: cut off$/);
  assert.deepEqual(pieces, [{ thinking: 'h\u00e9\nm' }, { text: 'a' }]);

  // A server that stops in the middle.
  s.host.endpoints.set('Slow', {
    async* stream() {
      yield { text: 'a' };
      await pause(20);
      s.close();
      await new Promise(() => {});
    },
  });
  await assert.rejects(wholeText(api.pieces('Slow', [])), /lost the connection to the server/);
});

test('the page gets the compiler, errors as such, and can report a disagreement', async (t) => {
  const s = await serving(t);
  const { api, restore } = pageOf(s);
  t.after(restore);
  const reported = [];
  const provided = [['Prelude', 'a \u00e9'], ['Bytes', '']];
  s.host.endpoints.set('Compiler', {
    parts: async () => ({ module: Buffer.from([0, 200, 255]), provided }),
    v0: async (source, base) => {
      if (source === 'bad') throw new Rejected(`wrong since ${base}`);
      if (source === 'odd') throw new Error('did not run');
      return new Uint8Array([7]);
    },
    disagree: async (...what) => { reported.push(what); },
  });
  const parts = await api.compiler('Compiler');
  assert.deepEqual([[...parts.module], parts.provided], [[0, 200, 255], provided]);
  const compile = (source, base) => api.bytes('compile', { endpoint: 'Compiler', source, base });
  assert.deepEqual([...await compile('good', null)], [7]);
  await assert.rejects(compile('bad', 'x'), (e) => e instanceof Rejected && e.message === 'wrong since x');
  await assert.rejects(compile('odd', null), (e) => !(e instanceof Rejected) && e.message === 'did not run');
  await api.value('disagree', { endpoint: 'Compiler', what: 'w', source: 's', base: null });
  assert.deepEqual(reported, [['w', 's', null]]);
  await assert.rejects(api.compiler('Chat'), /bound as llm, not compiler/);
});

test('the server compiles old versions again for the page', async (t) => {
  const host = nodeHost(bindings, { log: () => {} });
  host.platform = { ...host.platform, recompile: (source) => makeArtifact(new TextEncoder().encode(source), source) };
  const { api, restore } = pageOf(await serving(t, host));
  t.after(restore);
  assert.equal(new TextDecoder().decode(await api.bytes('recompile', { source: 'a \u00e9' })), 'a \u00e9');
});

test('the page keeps versions in the directory of the server', async (t) => {
  const dir = mkdtempSync(join(tmpdir(), 'prim-relay-'));
  t.after(() => rmSync(dir, { recursive: true, force: true }));
  const kept = { Self: { interface: 'self', approve: false, versions: join(dir, 'v') } };
  const s = await serving(t, nodeHost(kept));
  const { api, restore } = pageOf(s);
  t.after(restore);
  const page = new Versions(api.store);
  assert.deepEqual(await page.list(), []);
  // Larger than what fits in one call, and with every byte in it.
  const a = await makeArtifact(Uint8Array.from({ length: 100000 }, (_, i) => i % 256), 'a \u00e9');
  assert.equal(await page.record(a, 'change', 'a note'), 1);

  // What another host finds there, and the other way round.
  const other = new Versions(nodeHost(kept).versions.store);
  assert.deepEqual((await other.load(a.hash)).bytes.length, 100000);
  assert.equal(await other.record(await makeArtifact(new Uint8Array([1]), null), 'change'), 2);
  assert.deepEqual((await page.list()).map((v) => [v.number, v.note]), [[1, 'a note'], [2, '']]);
  const again = await new Versions(api.store).load(a.hash);
  assert.deepEqual([...again.bytes], [...a.bytes]);
  assert.equal(again.source, 'a \u00e9');
  assert.equal(await api.store.addEntry(2, { artifact: a.hash }), false);
  assert.equal(await api.store.getBlob('0'.repeat(64)), null);

  // Only hashes and numbers become names of files, and blobs are what they say.
  await assert.rejects(api.store.getBlob('../versions/1.json'), /not a hash/);
  await assert.rejects(api.store.putBlob('../../x', new Uint8Array([1])), /not a hash/);
  await assert.rejects(api.store.putBlob(a.hash, new Uint8Array([1])), /does not have that hash/);
  for (const number of ['../1', 0, 1.5, null]) {
    await assert.rejects(api.store.addEntry(number, { artifact: a.hash }), /not the number/);
  }
  await assert.rejects(api.store.addEntry(3, {}), /not a hash/);
  assert.equal(existsSync(join(dir, 'x')), false);
});

test('a server that keeps no versions refuses to', async (t) => {
  const s = await serving(t, nodeHost({ Self: { interface: 'self', approve: false } }));
  const { api, restore } = pageOf(s);
  t.after(restore);
  await assert.rejects(api.store.entries(), /no versions are kept/);
});

test('a server that is gone is reported as such', async (t) => {
  const s = await serving(t);
  const { api, restore } = pageOf({ origin: 'http://127.0.0.1:1', token: s.token });
  t.after(restore);
  await assert.rejects(api.value('start'), /could not reach the server/);
});
