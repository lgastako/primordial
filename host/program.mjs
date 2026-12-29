// A version of a program, running in a thread of its own (evaluate.mjs). It
// computes only between being sent a message and answering it, and can be
// stopped at any time, even if it would compute for ever.
//
// The platform starts the thread: startThread(bytes, { message, ended }) loads the
// module in a new one and returns { post(message), stop() }. It calls `message`
// with every message from the thread, and `ended` with the reason when it is gone.

export class Program {
  // Load a compiled module; nothing of it is run yet.
  static async load(startThread, bytes) {
    const program = new Program(startThread, bytes);
    try {
      program.canResume = (await program.answer()).canResume;
    } catch (e) {
      await program.stop();
      throw e;
    }
    return program;
  }

  constructor(startThread, bytes) {
    this.waiting = null;
    this.ended = null;   // why it can't go on, once it can't
    this.thread = startThread(bytes, {
      message: (m) => {
        if (m.failed !== undefined) this.settle('reject', new Error(m.failed));
        else this.settle('resolve', m);
      },
      ended: (reason) => this.end(reason),
    });
  }

  // Send a message (see evaluate.mjs) and wait for the answer to it.
  step(message) {
    if (this.ended !== null) return Promise.reject(new Error(this.ended));
    this.thread.post(message);
    return this.answer();
  }

  // Stop it for good. A step in progress fails with the reason.
  async stop(reason = 'the program was stopped') {
    this.end(reason);
    await this.thread.stop();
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
