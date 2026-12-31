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

const CHOICES = ['both', 'v0', 'own'];

// An endpoint for a binding, given
//   v0              the builder that has v0 compile
//   disagree, uncompared   what to do if the two don't agree, or if v0 can't say (buildWithBoth)
//   startCompiler, parts   see OwnCompiler
export function compilerEndpoint(binding, { v0, disagree, uncompared, startCompiler, parts }) {
  const { with: choice = 'both', timeoutMs } = binding;
  if (!CHOICES.includes(choice)) {
    throw new Error(`"with" in a compiler binding must be one of ${CHOICES.map((c) => `"${c}"`).join(', ')}`);
  }
  if (choice === 'v0') return { with: choice, compile: compileWith(v0) };
  const own = new OwnCompiler(startCompiler, parts, timeoutMs);
  const build = (source, base, signal) => own.build(source, base, signal);
  return {
    with: choice,
    compile: compileWith(choice === 'own' ? build : buildWithBoth(build, v0, disagree, uncompared)),
    prepare: () => own.prepare(),
    close: () => own.close(),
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

// A builder that has both compilers build everything, at the same time, and compares: both make the
// same bytes, or both find errors. (The words of the errors can differ.) What the one in the
// language says counts; v0 is only there to notice mistakes. If they don't agree, `disagree` is told what happened, and
// the source and its base. If v0 could not do its work, `uncompared` is told why.
export function buildWithBoth(own, v0, disagree, uncompared = () => {}) {
  return async (source, base, signal) => {
    const [counts, other] = await Promise.all([own, v0].map(async (build) => {
      try {
        return { bytes: await build(source, base, signal) };
      } catch (error) {
        return { error };
      }
    }));
    // If it was cancelled nobody wants to know.
    if (!signal?.aborted) {
      try {
        if (!other.bytes && !(other.error instanceof Rejected)) {
          await uncompared(other.error.message);
        } else {
          const what = disagreement(counts, other);
          if (what) await disagree(what, source, base);
        }
      } catch { /* that it couldn't be reported is no reason to stop */ }
    }
    if (counts.error) throw counts.error;
    return counts.bytes;
  };
}

// What there is to say if the two didn't make the same, or null. Each is { bytes } or { error }, and has `types` if the bytes are not a
// module but types.
export function disagreement(own, v0) {
  if (agree(own, v0)) return null;
  if (own.types && v0.types) return 'they give definitions different types';
  return `${said(own, 'the one written in the language itself')}, but ${said(v0, 'v0')}`;
}

function agree(a, b) {
  if (a.bytes && b.bytes) return a.bytes.length === b.bytes.length && a.bytes.every((x, i) => x === b.bytes[i]);
  return a.error instanceof Rejected && b.error instanceof Rejected;
}

function said({ bytes, error, types }, who) {
  if (types) return `${who} found no errors`;
  if (bytes) return `${who} made a module of ${bytes.length} bytes`;
  return error instanceof Rejected ? `${who} found errors` : `${who} failed (${error.message})`;
}

// The compiler that is written in the language itself, in a thread of its own (compile-thread.mjs),
// which is started when it is first needed and then kept, because the prelude has to be
// read and checked only once. It is not used again after a failure: a trap can leave values behind that are only
// half evaluated.
//
//   startCompiler   like startThread in program.mjs
//   parts()         what the thread is loaded from, as a promise
export class OwnCompiler {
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
