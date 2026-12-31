// The compiler endpoint under Node: source text in, an artifact or the errors out. There are
// two compilers, and the binding says which to use:
//
//   "with": "both"  this is the default: the one in the language counts, and v0 checks it
//   "with": "own"   the one that is written in the language itself (compiling.mjs), made from its source (made.mjs)
//   "with": "v0"    the one in Haskell (v0.mjs), or another with "command": ["path", "arg", ...]

import fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import { TIMEOUT_MS, compilerEndpoint } from './compiling.mjs';
import { madeCompiler } from './made.mjs';
import { readParts } from './parts.mjs';
import { startCompiler } from './thread.mjs';
import { v0Builder } from './v0.mjs';

// `compilerDir` gives the directory of the compiler in the language itself, as a promise.
export function createCompiler(binding, { log = () => {}, compilerDir = () => madeCompiler(log) } = {}) {
  const { command = null, timeoutMs: timeout = TIMEOUT_MS } = binding;
  let found = null;
  // Kept for the next thread.
  const parts = () => {
    found ??= compilerDir().then(readParts).catch((e) => {
      found = null;
      throw new Error(`could not get the compiler: ${e.message}`);   // never the fault of the program
    });
    return found;
  };
  // A page does the same with these (server.mjs, browser/platform.mjs).
  const given = { v0: v0Builder(command, timeout), disagree: reportTo(log), uncompared: (why) => log(`not compared with v0: ${plain(why)}`), parts };
  return { ...compilerEndpoint(binding, { ...given, startCompiler }), ...given };
}

// It could have come from a page, and goes to a terminal.
const plain = (text) => text.replace(/\p{Cc}/gu, ' ');

// What to do when the compilers disagree: say so, and keep the program, because one of them has a mistake.
function reportTo(log) {
  return async (what, source, base) => {
    const dir = await fs.mkdtemp(path.join(os.tmpdir(), 'primordial-disagreement-'));
    await fs.writeFile(path.join(dir, 'program.prim'), source);
    if (base !== null) await fs.writeFile(path.join(dir, 'old.prim'), base);
    log(`the two compilers disagree about a program: ${plain(what)}. The one in the language counts. This is a mistake in primordial; the program is kept in ${dir}`);
  };
}
