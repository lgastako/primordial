// The compiler that is written in the language itself, as it is kept in a directory: compiler.wasm, the
// sources of the modules that come with it, and `names`, which has their names in order, the prelude first.

import fs from 'node:fs/promises';
import path from 'node:path';
import { readSource } from './files.mjs';

// What its thread is loaded from (compile-thread.mjs).
export async function readParts(dir) {
  return { module: await fs.readFile(path.join(dir, 'compiler.wasm')), provided: await readModules(dir) };
}

// The modules that come with it: the name and source of each.
export async function readModules(dir) {
  const names = (await fs.readFile(path.join(dir, 'names'), 'utf8')).trim().split('\n');
  return Promise.all(names.map(async (name) => [name, await readSource(path.join(dir, `${name}.prim`))]));
}
