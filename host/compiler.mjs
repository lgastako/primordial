// The compiler endpoint: source text in, an artifact or the errors out. It runs
// the primordial executable: the one that started this host, unless the
// binding names another with "command": ["path", "arg", ...].

import { execFile } from 'node:child_process';
import fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import { makeArtifact } from './versions.mjs';

export function createCompiler(binding) {
  const command = binding.command
    ?? (process.env.PRIMORDIAL_COMPILER ? [process.env.PRIMORDIAL_COMPILER] : null);
  if (!command) throw new Error('no compiler is available: set "command" in the binding');
  const timeout = binding.timeoutMs ?? 60000;
  const compiles = new Map();   // the source of a running version -> whether it compiles
  return {
    // `base` is the source that this one was made from, if that is known. The compiler
    // compares them: catch-alls must not silently take in constructors that are new. A version that was
    // compiled some time ago may be running from a source that the compiler no longer
    // accepts; then the errors aren't all the fault of the change, and it says so.
    async compile(source, signal, base = null) {
      try {
        return await build(source, signal, base === source ? null : base);
      } catch (e) {
        if (!(e instanceof Rejected) || base === null || base === source) throw e;
        if (!compiles.has(base)) {
          try {
            await build(base, signal);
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
    },
  };

  async function build(source, signal, base = null) {
    const dir = await fs.mkdtemp(path.join(os.tmpdir(), 'primordial-compile-'));
    try {
      await fs.writeFile(path.join(dir, 'program.prim'), source);
      if (base !== null) await fs.writeFile(path.join(dir, 'old.prim'), base);
      const since = base === null ? [] : ['--since', 'old.prim'];
      const [exe, ...args] = command;
      await execute(exe, [...args, 'build', '--program', 'program.prim', '-o', 'program.wasm', ...since],
        { cwd: dir, signal, timeout });
      return await makeArtifact(await fs.readFile(path.join(dir, 'program.wasm')), source);
    } finally {
      await fs.rm(dir, { recursive: true, force: true });
    }
  }
}

// The compiler found errors in the source, as opposed to not running or being stopped.
class Rejected extends Error {}

function execute(exe, args, options) {
  return new Promise((resolve, reject) => {
    execFile(exe, args, options, (err, _stdout, stderr) => {
      if (!err) return resolve();
      if (err.killed && !options.signal?.aborted) {
        return reject(new Error(`the compiler took longer than ${options.timeout} ms`));
      }
      const Failure = typeof err.code === 'number' ? Rejected : Error;
      reject(new Failure(stderr.trim() || err.message));
    });
  });
}
