// HTTP helpers shared by the adapters.

import { linesOf } from '../lines.mjs';

// Post a request and yield the lines of the answer as they arrive.
export async function* postForLines(url, body, headers, signal) {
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
  if (!res.ok) throw new Error(`${url} answered ${res.status}: ${(await res.text()).slice(0, 300)}`);
  try {
    yield* linesOf(res.body);
  } catch (e) {
    throw new Error(`lost the connection to ${url}: ${e.cause?.message ?? e.message}`);
  }
}

// The same for an answer that has a JSON value on every line.
export async function* postForJsonLines(url, body, headers, signal) {
  for await (const line of postForLines(url, body, headers, signal)) {
    if (line.trim() !== '') yield parse(url, line);
  }
}

// The same for server-sent events with JSON as their data. Only the data
// matters: the services repeat the type of an event in it. OpenAI's "[DONE]" is
// not JSON, and ends the events.
export async function* postForEvents(url, body, headers, signal) {
  let data = [];
  for await (const line of postForLines(url, body, headers, signal)) {
    if (line.startsWith('data:')) {
      data.push(line.slice(5).replace(/^ /, ''));
    } else if (line === '' && data.length > 0) {
      const event = data.join('\n');
      if (event === '[DONE]') return;
      yield parse(url, event);
      data = [];
    }
  }
}

function parse(url, json) {
  try {
    return JSON.parse(json);
  } catch (_) {
    throw new Error(`${url} did not answer with JSON`);
  }
}

// What a service says went wrong, in the middle of an answer.
export function serviceError(error) {
  return new Error(`the service reported an error: ${error?.message ?? (typeof error === 'string' ? error : JSON.stringify(error))}`);
}
