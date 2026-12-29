// The compiler endpoint: source text in, an artifact or the errors out. It runs
// the primordial executable: the one that started this host, unless the
// binding names another with "command": ["path", "arg", ...].

import { execFile } from 'node:child_process';
import { createHash } from 'node:crypto';
import fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';

export function createCompiler(binding) {
  const command = binding.command
    ?? (process.env.PRIMORDIAL_COMPILER ? [process.env.PRIMORDIAL_COMPILER] : null);
  if (!command) throw new Error('no compiler is available: set "command" in the binding');
  const timeout = binding.timeoutMs ?? 60000;
  return {
    async compile(source, signal) {
      const dir = await fs.mkdtemp(path.join(os.tmpdir(), 'primordial-compile-'));
      try {
        await fs.writeFile(path.join(dir, 'program.prim'), source);
        const [exe, ...args] = command;
        await execute(exe, [...args, 'build', '--program', 'program.prim', '-o', 'program.wasm'],
          { cwd: dir, signal, timeout });
        const bytes = await fs.readFile(path.join(dir, 'program.wasm'));
        return { hash: createHash('sha256').update(bytes).digest('hex'), bytes, source };
      } finally {
        await fs.rm(dir, { recursive: true, force: true });
      }
    },
  };
}

function execute(exe, args, options) {
  return new Promise((resolve, reject) => {
    execFile(exe, args, options, (err, _stdout, stderr) => {
      if (!err) return resolve();
      if (err.killed && !options.signal?.aborted) {
        return reject(new Error(`the compiler took longer than ${options.timeout} ms`));
      }
      reject(new Error(stderr.trim() || err.message));
    });
  });
}
