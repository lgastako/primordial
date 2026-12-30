// The thread of the compiler in a browser; platform.mjs starts it. The first message
// is what it is loaded from.

import { load, receive } from '../compile-thread.mjs';

globalThis.onmessage = async ({ data }) => {
  globalThis.onmessage = (event) => globalThis.postMessage(receive(event.data));
  globalThis.postMessage(await load(data));
};
