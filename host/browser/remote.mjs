// Asking the server the page came from (serve.mjs) for what a page can't do.

import { Rejected } from '../compiling.mjs';
import { linesOf } from '../lines.mjs';

// `base` is the address the operations are under; when `ended` is aborted, so
// is every request.
export function remote(base, ended) {
  const post = async (operation, request, signal) => {
    let res;
    try {
      res = await fetch(new URL(operation, base), {
        method: 'POST',
        headers: { 'content-type': 'application/json' },
        body: JSON.stringify(request),
        signal: signal ? AbortSignal.any([signal, ended]) : ended,
      });
    } catch (e) {
      if (e.name === 'AbortError') throw new Error('cancelled');
      throw new Error('could not reach the server; is `primordial serve` still running?');
    }
    if (res.ok) return res;
    const text = await res.text();
    let error = text.trim();
    let rejected = false;
    try {
      ({ error, rejected } = JSON.parse(text));
    } catch { /* it refused the request, in plain text */ }
    throw new (rejected ? Rejected : Error)(error);
  };
  const bytesOf = async (res) => new Uint8Array(await res.arrayBuffer());
  const value = async (operation, request = {}, signal = undefined) =>
    (await post(operation, request, signal)).json();
  return {
    value,
    // The reply of a language model as it arrives (reply.mjs).
    async* pieces(endpoint, messages, signal = undefined) {
      const { body } = await post('stream', { endpoint, messages }, signal);
      try {
        for await (const line of linesOf(body)) {
          if (line === '') continue;
          const { end, error, ...piece } = JSON.parse(line);
          if (error !== undefined) throw new Error(error);
          if (end) return;
          yield piece;
        }
      } catch (e) {
        if (e.name === 'AbortError') throw new Error('cancelled');
        if (e instanceof TypeError) throw new Error('lost the connection to the server');
        throw e;
      }
      throw new Error('lost the connection to the server');
    },
    bytes: async (operation, request = {}, signal = undefined) => bytesOf(await post(operation, request, signal)),

    // What the thread of the compiler is loaded from (compile-thread.mjs).
    async compiler(endpoint) {
      const { base64, provided } = await value('compiler', { endpoint });
      return { module: Uint8Array.from(atob(base64), (c) => c.charCodeAt(0)), provided };
    },

    // The store (store.mjs) that the server keeps versions of the program in.
    store: {
      async getBlob(hash) {
        const res = await post('getBlob', { hash });
        return res.headers.get('content-type') === 'application/octet-stream' ? bytesOf(res) : null;
      },
      async putBlob(hash, bytes) {
        await value('putBlob', { hash, base64: toBase64(bytes) });
      },
      entries: () => value('entries'),
      addEntry: (number, entry) => value('addEntry', { number, entry }),
    },
  };
}

function toBase64(bytes) {
  let binary = '';
  // In parts, because there is a limit to the number of arguments.
  for (let i = 0; i < bytes.length; i += 0x8000) {
    binary += String.fromCharCode(...bytes.subarray(i, i + 0x8000));
  }
  return btoa(binary);
}
