// Threads for programs, under Node (see program.mjs).

import { Worker } from 'node:worker_threads';

// Recursion that isn't in tail position uses the WASM stack, and so does
// forcing nested thunks. This is good for some millions of calls; the default
// of 4 MB overflows after some ten thousand.
const STACK_MB = 256;

export const startThread = (bytes, on, stackMb) => startWorker('./worker.mjs', bytes, on, stackMb);

// The thread of the compiler that is written in the language itself (compile-thread.mjs).
export const startCompiler = (parts, on, stackMb) => startWorker('./compile-worker.mjs', parts, on, stackMb);

function startWorker(file, loaded, { message, ended }, stackMb = STACK_MB) {
  const worker = new Worker(new URL(file, import.meta.url),
    { workerData: loaded, resourceLimits: { stackSizeMb: stackMb } });
  worker.on('message', message);
  worker.on('error', (e) => ended(e.code === 'ERR_WORKER_OUT_OF_MEMORY'
    ? 'runtime error: out of memory' : `the program's thread failed: ${e.message}`));
  worker.on('exit', () => ended("the program's thread ended"));
  return {
    post: (m) => worker.postMessage(m),
    stop: () => worker.terminate(),
  };
}
