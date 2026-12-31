// The server behind `primordial serve` (serve.mjs starts it).
//
// The page runs the kernel and the program (browser/page.mjs). What a page can't
// do is done here, for the endpoints the bindings describe: compiling with v0 to compare, talking to
// language models, and keeping versions of the program in a directory. The page
// gets the names and interfaces of the bindings but not what is behind them, so
// keys and addresses stay here.
//
// Whoever can reach this server could use the models and the compiler, and
// install versions that `primordial run` starts later without asking, so
//   - every path starts with a random token, which only the printed address has;
//   - the Host header must name this machine, so that another web site can't get
//     in by pointing a domain name of its own here;
//   - a request that does something must come from the page's own origin.

import { createHash, randomBytes, timingSafeEqual } from 'node:crypto';
import { readFileSync, readdirSync } from 'node:fs';
import { createServer } from 'node:http';
import { Rejected } from './compiling.mjs';

const MAX_BODY = 64 * 1024 * 1024;

const TYPES = {
  html: 'text/html; charset=utf-8',
  css: 'text/css; charset=utf-8',
  mjs: 'text/javascript; charset=utf-8',
};

const HEADERS = {
  'cache-control': 'no-store',
  'content-security-policy': "default-src 'none'; script-src 'self' 'wasm-unsafe-eval'; worker-src 'self'; "
    + "connect-src 'self'; style-src 'self'; base-uri 'none'; form-action 'none'; frame-ancestors 'none'",
  'cross-origin-resource-policy': 'same-origin',
  'referrer-policy': 'same-origin',
  'x-content-type-options': 'nosniff',
};

// The files a page may load, by their path below the token. Nothing else can be
// asked for, whatever the path looks like.
function pageFiles() {
  const root = new URL('./', import.meta.url);
  const files = new Map([['', new URL('browser/index.html', root)]]);
  for (const name of readdirSync(root, { recursive: true })) {
    const file = name.replaceAll('\\', '/');
    if (/\.(mjs|css)$/.test(file) && !file.startsWith('test/')) files.set(`host/${file}`, new URL(file, root));
  }
  return files;
}

// What the page is told about a binding.
function publicBinding(host, name, binding) {
  const { interface: iface } = binding;
  switch (iface) {
    case 'self':
      return {
        interface: iface,
        approve: binding.approve,
        trialTimeoutMs: binding.trialTimeoutMs,
        // Where they are is not the page's business, only that they are kept.
        versions: binding.versions === undefined ? undefined : 'the server',
      };
    case 'compiler':
      try {
        const { with: choice } = host.endpoint(name, iface);
        return { interface: iface, with: choice, timeoutMs: binding.timeoutMs };
      } catch (e) {
        return { interface: iface, error: e.message };
      }
    case 'llm':
      try {
        host.endpoint(name, iface);
        return { interface: iface };
      } catch (e) {
        return { interface: iface, error: e.message };
      }
    default:
      return { interface: iface };
  }
}

// What the page can ask for: each takes the request and a signal that is aborted
// when the page has given up, and returns bytes, a value to send as JSON, or an
// async iterable of values to send as they come (sendLines).
function operations(host, { name, source, module }) {
  const store = () => {
    if (host.versionsDir === null) throw new Error('no versions are kept here');
    return host.versions.store;
  };
  return {
    start: () => ({
      name,
      source,
      bindings: Object.fromEntries(Object.entries(host.bindings)
        .map(([n, binding]) => [n, publicBinding(host, n, binding)])),
    }),
    module: () => module,
    stream: ({ endpoint, messages }, signal) => host.endpoint(endpoint, 'llm').stream(messages, signal),
    // The page has the compiler that is written in the language itself, and compares (compiling.mjs).
    compiler: async ({ endpoint }) => {
      const { module: compiled, provided } = await host.endpoint(endpoint, 'compiler').parts();
      return { base64: compiled.toString('base64'), provided };
    },
    compile: ({ endpoint, source: text, base }, signal) =>
      host.endpoint(endpoint, 'compiler').v0(text, base ?? null, signal),
    disagree: async ({ endpoint, what, source: text, base }) => {
      await host.endpoint(endpoint, 'compiler').disagree(String(what), text, base ?? null);
      return {};
    },
    recompile: async ({ source: text }) => (await host.platform.recompile(text)).bytes,

    // The store of versions (store.mjs), for browser/remote.mjs. Names of files
    // are made from hashes and numbers, so nothing else is accepted as one.
    getBlob: async ({ hash }) => {
      const bytes = await store().getBlob(checkHash(hash));
      return bytes === null ? { missing: true } : bytes;
    },
    putBlob: async ({ hash, base64 }) => {
      const bytes = Buffer.from(base64, 'base64');
      if (createHash('sha256').update(bytes).digest('hex') !== checkHash(hash)) {
        throw new Error('the blob does not have that hash');
      }
      await store().putBlob(hash, bytes);
      return {};
    },
    entries: () => store().entries(),
    addEntry: async ({ number, entry }) => {
      if (!Number.isSafeInteger(number) || number < 1) throw new Error('not the number of a version');
      checkHash(entry?.artifact);
      return store().addEntry(number, entry);
    },
  };
}

function checkHash(hash) {
  if (typeof hash !== 'string' || !/^[0-9a-f]{64}$/.test(hash)) throw new Error('not a hash');
  return hash;
}

// A server for a program { name, source, module }. It isn't listening yet.
export function createPageServer(host, program, token = randomBytes(24).toString('base64url')) {
  const files = pageFiles();
  const perform = operations(host, program);
  const digest = (s) => createHash('sha256').update(s).digest();
  const expected = digest(token);

  const answer = async (req, res) => {
    const send = (status, type, body) => {
      res.writeHead(status, { ...HEADERS, 'content-type': type });
      res.end(body);
    };
    const refuse = (status, why) => send(status, 'text/plain; charset=utf-8', `${why}\n`);

    const { host: authority = '', origin } = req.headers;
    if (!/^(localhost|127\.0\.0\.1|\[::1\])(:\d+)?$/i.test(authority)) {
      return refuse(403, 'This server can only be reached as localhost.');
    }
    const [, given, path] = /^\/([^/?]*)(?:\/([^?]*))?/.exec(req.url) ?? [];
    if (given === undefined || !timingSafeEqual(digest(given), expected)) {
      return refuse(403, 'Open the address that `primordial serve` printed; it is a new one every time.');
    }
    if (origin !== undefined && origin !== `http://${authority}`) return refuse(403, 'Not from another site.');

    if (req.method === 'GET') {
      if (path === undefined) {
        res.writeHead(301, { ...HEADERS, location: `/${token}/` });
        return res.end();
      }
      const file = files.get(path);
      if (!file) return refuse(404, 'There is no such file.');
      return send(200, TYPES[file.pathname.split('.').at(-1)], readFileSync(file));
    }

    if (req.method !== 'POST') return refuse(405, 'Only GET and POST.');
    if (origin === undefined) return refuse(403, 'Only from the page.');
    const operation = /^api\/(\w+)$/.exec(path ?? '')?.[1];
    if (!operation || !Object.hasOwn(perform, operation)) return refuse(404, 'There is no such operation.');
    const gone = new AbortController();
    res.on('close', () => gone.abort());
    try {
      const result = await perform[operation](await readJson(req), gone.signal);
      if (result[Symbol.asyncIterator]) await sendLines(res, result);
      else if (result instanceof Uint8Array) send(200, 'application/octet-stream', result);
      else send(200, 'application/json', JSON.stringify(result));
    } catch (e) {
      if (!res.destroyed) send(422, 'application/json', JSON.stringify({
        error: String(e?.message ?? e),
        rejected: e instanceof Rejected,
      }));
    }
  };

  const server = createServer((req, res) => {
    answer(req, res).catch((e) => {
      console.error(`primordial: ${e.message}`);
      res.destroy();
    });
  });
  return { server, token };
}

// Send values as they come, each as a line of JSON, and then { end: true }, or
// { error } if there was a failure on the way.
async function sendLines(res, values) {
  res.writeHead(200, { ...HEADERS, 'content-type': 'application/x-ndjson' });
  const line = (value) => {
    if (!res.destroyed) res.write(`${JSON.stringify(value)}\n`);
  };
  try {
    for await (const value of values) line(value);
    line({ end: true });
  } catch (e) {
    line({ error: String(e?.message ?? e) });
  }
  res.end();
}

async function readJson(req) {
  const chunks = [];
  let size = 0;
  for await (const chunk of req) {
    size += chunk.length;
    if (size > MAX_BODY) throw new Error('the request is too large');
    chunks.push(chunk);
  }
  return JSON.parse(new TextDecoder('utf-8', { fatal: true }).decode(Buffer.concat(chunks)));
}

export function listen(server, port, address) {
  return new Promise((resolve, reject) => {
    server.once('error', (e) => reject(e.code === 'EADDRINUSE'
      ? new Error(`port ${port} is in use; choose another with --port`) : e));
    server.listen(port, address, () => resolve(server.address().port));
  });
}
