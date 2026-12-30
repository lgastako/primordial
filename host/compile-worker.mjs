// The thread of the compiler under Node; thread.mjs starts it.

import { parentPort, workerData } from 'node:worker_threads';
import { load, receive } from './compile-thread.mjs';

const post = (message) => parentPort.postMessage(message);
parentPort.on('message', (message) => post(receive(message)));
post(await load(workerData));
