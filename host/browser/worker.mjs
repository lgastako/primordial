// The thread of a program in a browser; platform.mjs starts it. The first
// message is the module.

import { load, receive } from '../evaluate.mjs';

globalThis.onmessage = ({ data }) => {
  globalThis.onmessage = (event) => receive(event.data);
  load(data, (message) => globalThis.postMessage(message));
};
