// Asking the server the page came from (serve.mjs) for what a page can't do.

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
    try {
      ({ error } = JSON.parse(text));
    } catch { /* it refused the request, in plain text */ }
    throw new Error(error);
  };
  return {
    value: async (operation, request = {}, signal = undefined) => (await post(operation, request, signal)).json(),
    bytes: async (operation, request = {}, signal = undefined) =>
      new Uint8Array(await (await post(operation, request, signal)).arrayBuffer()),
  };
}
