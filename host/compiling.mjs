// Compiling programs for the compiler endpoint, on any platform. A builder turns a
// source into a module:
//
//   build(source, base, signal)   the bytes; `base` is the source that this one was made
//                                 from, or null, for the compiler to compare them
//
// It throws a Rejected with the errors in the source, and any other error if it could not do its work.

import { Program } from './program.mjs';
import { makeArtifact } from './versions.mjs';

// The compiler found errors in the source, as opposed to not running or being stopped.
export class Rejected extends Error {}

// How long a program may take to compile, unless the binding says so.
export const TIMEOUT_MS = 60000;

// An endpoint for a binding, given what a Compiler needs.
export function compilerEndpoint({ timeoutMs }, { startCompiler, parts }) {
  const compiler = new Compiler(startCompiler, parts, timeoutMs);
  return {
    compile: compileWith((source, base, signal) => compiler.build(source, base, signal)),
    prepare: () => compiler.prepare(),
    close: () => compiler.close(),
  };
}

// The `compile` of an endpoint: to an artifact, given the source of the running version, if that is known.
// Catch-alls must not silently take in constructors that are new since then. A version that was
// compiled some time ago may be running from a source that the compiler no longer
// accepts; then the errors aren't all the fault of the change, and it says so.
export function compileWith(build) {
  const compiles = new Map();   // the source of a running version -> whether it compiles
  return async (source, signal, base = null) => {
    try {
      return await makeArtifact(await build(source, base === source ? null : base, signal), source);
    } catch (e) {
      if (!(e instanceof Rejected) || base === null || base === source) throw e;
      if (!compiles.has(base)) {
        try {
          await build(base, null, signal);
          compiles.set(base, true);
        } catch (e2) {
          if (!(e2 instanceof Rejected)) throw e;
          compiles.set(base, false);
        }
      }
      if (compiles.get(base)) throw e;
      throw new Error(`${e.message}\n\nThe program as it was before this change does not compile any more either, `
        + 'because the language has changed since. So these errors may be in definitions that you did not change.');
    }
  };
}

// The compiler, in a thread of its own (compile-thread.mjs), which is started when it is first needed and then kept, because the prelude has to be
// read and checked only once. It is not used again after a failure: a trap can leave values behind that are only
// half evaluated.
//
//   startCompiler   like startThread in program.mjs
//   parts()         what the thread is loaded from, as a promise
export class Compiler {
  constructor(startCompiler, parts, timeout = TIMEOUT_MS) {
    this.startCompiler = startCompiler;
    this.parts = parts;
    this.timeout = timeout;
    this.loading = null;             // the promise of a thread that is ready
    this.last = Promise.resolve();   // it compiles one program at a time
    this.closed = false;
  }

  // Get ready. Whoever compiles next will see it if that fails.
  prepare() {
    this.thread().catch(() => {});
  }

  thread() {
    if (this.closed) return Promise.reject(new Error('the compiler was closed'));
    if (this.loading === null) {
      const loading = this.parts().then((parts) => Program.load(this.startCompiler, parts));
      this.loading = loading;
      loading.catch(() => { if (this.loading === loading) this.loading = null; });
    }
    return this.loading;
  }

  async build(source, base, signal = undefined) {
    return (await this.run({ source, base }, signal)).bytes;
  }

  // Any message to the thread, and its answer. `locate` finds the file of a module, given the path of
  // the program's own file and the name: a promise of [path, text], or of null.
  async run(message, signal = undefined, locate = async () => null) {
    const before = this.last;
    const { promise, resolve: done } = Promise.withResolvers();
    this.last = promise;
    try {
      await unlessAborted(before, signal);
      const thread = await unlessAborted(this.thread(), signal);
      let answer = await this.compute(thread, message, signal);
      while (answer.needs) answer = await this.compute(thread, { found: await locate(...answer.needs) }, signal);
      return answer;
    } finally {
      // Giving up while waiting for another must not let the next one overtake that.
      before.then(done);
    }
  }

  async compute(thread, message, signal) {
    const stop = (reason) => { thread.stop(reason).catch(() => {}); };
    const cancel = () => stop('cancelled');
    const timer = setTimeout(() => stop(`the compiler took longer than ${this.timeout} ms`), this.timeout);
    signal?.addEventListener('abort', cancel, { once: true });
    let answer;
    try {
      answer = await thread.step(message);
    } catch (e) {
      const stopped = thread.ended !== null;
      this.loading = null;
      stop(e.message);
      throw stopped ? e : new Error(`the compiler failed: ${e.message}`);
    } finally {
      clearTimeout(timer);
      signal?.removeEventListener('abort', cancel);
    }
    if (answer.errors !== undefined) throw new Rejected(answer.errors.trim());
    return answer;
  }

  async close() {
    this.closed = true;
    const { loading } = this;
    this.loading = null;
    await loading?.then((thread) => thread.stop('the compiler was closed'), () => {});
  }
}

// Wait for a promise, but only until the signal is aborted.
function unlessAborted(promise, signal) {
  if (!signal) return promise;
  return new Promise((resolve, reject) => {
    const cancel = () => reject(new Error('cancelled'));
    if (signal.aborted) cancel();
    signal.addEventListener('abort', cancel, { once: true });
    promise.then(resolve, reject).finally(() => signal.removeEventListener('abort', cancel));
  });
}
