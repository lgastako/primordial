// The server behind `primordial serve`: who may use it, and what it tells the page.

import test from 'node:test';
import assert from 'node:assert/strict';
import { request } from 'node:http';
import { remote } from '../browser/remote.mjs';
import { nodeHost } from '../node.mjs';
import { createPageServer, listen } from '../server.mjs';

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
  return { port, token, origin, ask, post, host };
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
      Compiler: { interface: 'compiler' },
      Self: { interface: 'self', approve: 'Terminal' },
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
  assert.equal(await api.value('complete', { endpoint: 'Chat', messages }), 'hi');
  assert.deepEqual([...await api.bytes('module')], [0, 97, 115, 109]);
  await assert.rejects(api.value('complete', { endpoint: 'Compiler', messages }), /bound as compiler, not llm/);
  await assert.rejects(api.bytes('compile', { endpoint: 'Compiler', source: 'x' }), /ENOENT/);
  await assert.rejects(api.value('constructor'), /no such operation/);

  // Cancelling in the page cancels what the server is doing.
  const { signal } = await new Promise((resolve) => {
    const abort = new AbortController();
    s.host.endpoints.set('Slow', {
      complete: (_, given) => new Promise((_resolve, reject) => {
        given.addEventListener('abort', () => reject(new Error('cancelled')));
        abort.abort();
        resolve({ signal: given });
      }),
    });
    assert.rejects(api.value('complete', { endpoint: 'Slow', messages }, abort.signal), /cancelled/);
  });
  if (!signal.aborted) await new Promise((resolve) => { signal.addEventListener('abort', resolve); });
});

test('a server that is gone is reported as such', async (t) => {
  const s = await serving(t);
  const { api, restore } = pageOf({ origin: 'http://127.0.0.1:1', token: s.token });
  t.after(restore);
  await assert.rejects(api.value('start'), /could not reach the server/);
});
