// The compiler in Haskell, v0, which checks the one that is written in the language itself: a program of its own, with the commands
//
//   primordial-v0 build FILE -o OUT [--program] [--since OLD]
//   primordial-v0 check FILE [--types] [--since OLD]

import { execFile } from 'node:child_process';
import fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import { Rejected, TIMEOUT_MS } from './compiling.mjs';
import { root } from './made.mjs';

let found = null;

// Where it is: PRIMORDIAL_V0, or where Stack puts it. As the beginning of a command.
export function v0Command() {
  found ??= process.env.PRIMORDIAL_V0 ? Promise.resolve([process.env.PRIMORDIAL_V0]) : fromStack();
  return found;
}

async function fromStack() {
  const missing = () => { throw new Error('v0 is not built (make build)'); };
  const installed = await run(['stack'], ['path', '--local-install-root'], { cwd: root }).catch(missing);
  const command = path.join(installed.trim(), 'bin', 'primordial-v0');
  await fs.access(command).catch(missing);
  return [command];
}

// Its output. Throws a Rejected if it ended with an error, and any other error if it could not run.
export async function runV0(command, args, options) {
  return run(command ?? await v0Command(), args, options);
}

function run([exe, ...given], args, options) {
  return new Promise((resolve, reject) => {
    execFile(exe, [...given, ...args], { maxBuffer: Infinity, ...options }, (err, stdout, stderr) => {
      if (!err) return resolve(stdout);
      if (err.killed && !options.signal?.aborted) {
        return reject(new Error(`the compiler took longer than ${options.timeout} ms`));
      }
      const Failure = typeof err.code === 'number' ? Rejected : Error;
      reject(new Failure(stderr.trim() || err.message));
    });
  });
}

// A builder (compiling.mjs).
export const v0Builder = (command = null, timeout = TIMEOUT_MS) => (source, base, signal) => inDirectory(async (dir) => {
  await fs.writeFile(path.join(dir, 'program.prim'), source);
  if (base !== null) await fs.writeFile(path.join(dir, 'old.prim'), base);
  const since = base === null ? [] : ['--since', 'old.prim'];
  await runV0(command, ['build', '--program', 'program.prim', '-o', 'program.wasm', ...since], { cwd: dir, signal, timeout });
  return fs.readFile(path.join(dir, 'program.wasm'));
});

export async function inDirectory(act) {
  const dir = await fs.mkdtemp(path.join(os.tmpdir(), 'primordial-compile-'));
  try {
    return await act(dir);
  } finally {
    await fs.rm(dir, { recursive: true, force: true });
  }
}
