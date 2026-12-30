// The compiler endpoint under Node: source text in, an artifact or the errors out. There are
// two compilers, and the binding says which to use:
//
//   "with": "both"  this is the default: each checks the other, and v0 counts
//   "with": "v0"    the primordial executable: the one that started this host, unless the
//                   binding names another with "command": ["path", "arg", ...]
//   "with": "own"   the one that is written in the language itself (compiling.mjs). The
//                   executable is asked for it once, because it has it with it

import { execFile } from 'node:child_process';
import fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import { OwnCompiler, Rejected, TIMEOUT_MS, buildWithBoth, compileWith } from './compiling.mjs';
import { startCompiler } from './thread.mjs';

const CHOICES = ['both', 'v0', 'own'];

export function createCompiler(binding, { log = () => {} } = {}) {
  const command = binding.command
    ?? (process.env.PRIMORDIAL_COMPILER ? [process.env.PRIMORDIAL_COMPILER] : null);
  if (!command) throw new Error('no compiler is available: set "command" in the binding');
  const { with: choice = 'both', timeoutMs: timeout = TIMEOUT_MS } = binding;
  if (!CHOICES.includes(choice)) {
    throw new Error(`"with" in a compiler binding must be one of ${CHOICES.map((c) => `"${c}"`).join(', ')}`);
  }
  const v0 = executable(command, timeout);
  if (choice === 'v0') return { compile: compileWith(v0) };

  const closed = new AbortController();
  let found = null;
  // Kept for the next thread, because it takes the executable a second or two.
  const parts = () => {
    found ??= partsFrom(command, timeout, closed.signal).catch((e) => {
      found = null;
      throw e;
    });
    return found;
  };
  const own = new OwnCompiler(startCompiler, parts, timeout);
  const buildOwn = (source, base, signal) => own.build(source, base, signal);
  return {
    parts,
    compile: compileWith(choice === 'own' ? buildOwn : buildWithBoth(buildOwn, v0, reportTo(log))),
    prepare: () => own.prepare(),
    async close() {
      closed.abort();
      await own.close();
    },
  };
}

// What to do when the compilers disagree: say so, and keep the program, because one of them has a mistake.
export function reportTo(log) {
  return async (what, source, base) => {
    const dir = await fs.mkdtemp(path.join(os.tmpdir(), 'primordial-disagreement-'));
    await fs.writeFile(path.join(dir, 'program.prim'), source);
    if (base !== null) await fs.writeFile(path.join(dir, 'old.prim'), base);
    log(`the two compilers disagree about a program: ${what}. v0 counts. This is a mistake in primordial; the program is kept in ${dir}`);
  };
}

// The builder (compiling.mjs) that runs the executable.
export function executable(command, timeout = TIMEOUT_MS) {
  return (source, base, signal) => inDirectory(async (dir) => {
    await fs.writeFile(path.join(dir, 'program.prim'), source);
    if (base !== null) await fs.writeFile(path.join(dir, 'old.prim'), base);
    const since = base === null ? [] : ['--since', 'old.prim'];
    await execute(command, ['build', '--program', 'program.prim', '-o', 'program.wasm', ...since],
      { cwd: dir, signal, timeout });
    return fs.readFile(path.join(dir, 'program.wasm'));
  });
}

// What the thread of the compiler written in the language is loaded from (compile-thread.mjs).
function partsFrom(command, timeout, signal) {
  return inDirectory(async (dir) => {
    try {
      await execute(command, ['compiler', '-o', dir], { signal, timeout });
    } catch (e) {
      throw new Error(`could not get the compiler: ${e.message}`);   // never the fault of the program
    }
    const read = (name) => fs.readFile(path.join(dir, name), 'utf8');
    const names = (await read('names')).trim().split('\n');
    return {
      module: await fs.readFile(path.join(dir, 'compiler.wasm')),
      provided: await Promise.all(names.map(async (name) => [name, await read(`${name}.prim`)])),
    };
  });
}

async function inDirectory(act) {
  const dir = await fs.mkdtemp(path.join(os.tmpdir(), 'primordial-compile-'));
  try {
    return await act(dir);
  } finally {
    await fs.rm(dir, { recursive: true, force: true });
  }
}

function execute([exe, ...given], args, options) {
  return new Promise((resolve, reject) => {
    execFile(exe, [...given, ...args], options, (err, _stdout, stderr) => {
      if (!err) return resolve();
      if (err.killed && !options.signal?.aborted) {
        return reject(new Error(`the compiler took longer than ${options.timeout} ms`));
      }
      const Failure = typeof err.code === 'number' ? Rejected : Error;
      reject(new Failure(stderr.trim() || err.message));
    });
  });
}
