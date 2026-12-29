// A version of a program, running in a thread of its own (worker.mjs). It
// computes only between being sent a message and answering it, and can be
// stopped at any time, even if it would compute for ever.

import { Worker } from 'node:worker_threads';

// Recursion that isn't in tail position uses the WASM stack, and so does
// forcing nested thunks. This is good for some millions of calls; the default
// of 4 MB overflows after some ten thousand.
const STACK_MB = 256;

export class Program {
  // Load a compiled module; nothing of it is run yet.
  static async load(bytes, stackMb = STACK_MB) {
    const program = new Program(bytes, stackMb);
    try {
      program.canResume = (await program.answer()).canResume;
    } catch (e) {
      await program.stop();
      throw e;
    }
    return program;
  }

  constructor(bytes, stackMb) {
    this.waiting = null;
    this.ended = null;   // why it can't go on, once it can't
    this.worker = new Worker(new URL('./worker.mjs', import.meta.url),
      { workerData: { bytes }, resourceLimits: { stackSizeMb: stackMb } });
    this.worker.on('message', (m) => {
      if (m.failed !== undefined) this.settle('reject', new Error(m.failed));
      else this.settle('resolve', m);
    });
    this.worker.on('error', (e) => this.end(e.code === 'ERR_WORKER_OUT_OF_MEMORY'
      ? 'runtime error: out of memory' : `the program's thread failed: ${e.message}`));
    this.worker.on('exit', () => this.end("the program's thread ended"));
  }

  // Send a message (see worker.mjs) and wait for the answer to it.
  step(message) {
    if (this.ended !== null) return Promise.reject(new Error(this.ended));
    this.worker.postMessage(message);
    return this.answer();
  }

  // Stop it for good. A step in progress fails with the reason.
  async stop(reason = 'the program was stopped') {
    this.end(reason);
    await this.worker.terminate();
  }

  answer() {
    return new Promise((resolve, reject) => { this.waiting = { resolve, reject }; });
  }

  settle(how, value) {
    const { waiting } = this;
    this.waiting = null;
    waiting?.[how](value);
  }

  end(reason) {
    this.ended ??= reason;
    this.settle('reject', new Error(this.ended));
  }
}
