// The compiler endpoint under Node: source text in, an artifact or the errors out.

import { compilerEndpoint } from './compiling.mjs';
import { madeCompiler } from './made.mjs';
import { readParts } from './parts.mjs';
import { startCompiler } from './thread.mjs';

// `compilerDir` gives the directory of the compiler, as a promise.
export function createCompiler(binding, { log = () => {}, compilerDir = () => madeCompiler(log) } = {}) {
  let found = null;
  // Kept for the next thread, and a page gets them, too (server.mjs).
  const parts = () => {
    found ??= compilerDir().then(readParts).catch((e) => {
      found = null;
      throw new Error(`could not get the compiler: ${e.message}`);   // never the fault of the program
    });
    return found;
  };
  return { ...compilerEndpoint(binding, { startCompiler, parts }), parts };
}
