// HTTP helpers shared by the adapters.

export async function postJson(url, body, headers = {}, signal = undefined) {
  let res;
  try {
    res = await fetch(url, {
      method: 'POST',
      headers: { 'content-type': 'application/json', ...headers },
      body: JSON.stringify(body),
      signal,
    });
  } catch (e) {
    throw new Error(`could not reach ${url}: ${e.cause?.message ?? e.message}`);
  }
  const text = await res.text();
  if (!res.ok) throw new Error(`${url} answered ${res.status}: ${text.slice(0, 300)}`);
  try {
    return JSON.parse(text);
  } catch (_) {
    throw new Error(`${url} did not answer with JSON`);
  }
}
