// The thread of a program under Node; thread.mjs starts it.

import { parentPort, workerData } from 'node:worker_threads';
import { load, receive } from './evaluate.mjs';

parentPort.on('message', receive);
await load(workerData.bytes, (message) => parentPort.postMessage(message));
