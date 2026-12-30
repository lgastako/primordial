// The compiler that is written in the language itself, as it is kept in a directory: compiler.wasm, the
// sources of the modules that come with it, and `names`, which has their names in order, the prelude first.

import fs from 'node:fs/promises';
import path from 'node:path';

// What its thread is loaded from (compile-thread.mjs).
export async function readParts(dir) {
  const read = (name) => fs.readFile(path.join(dir, name), 'utf8');
  const names = (await read('names')).trim().split('\n');
  return {
    module: await fs.readFile(path.join(dir, 'compiler.wasm')),
    provided: await Promise.all(names.map(async (name) => [name, await read(`${name}.prim`)])),
  };
}
