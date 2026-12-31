// Makes the compiler that is written in the language itself, from its source and an older one, the seed:
//
//   node bootstrap.mjs SEED COMPILER PRELUDE OUT
//
// These are directories: SEED and OUT as in parts.mjs, COMPILER with Endpoint.prim and what it imports, and PRELUDE with the
// modules that come with the compiler and `names`. The seed may have been made of another source, so what it makes of
// this one (a) has the behaviour of this source, but code as the seed generates it. What that makes of the source (b) is the
// compiler. It has to make itself (c = b), or else it depends on what it was made by.

import { realpathSync } from 'node:fs';
import fs from 'node:fs/promises';
import path from 'node:path';
import { fileURLToPath } from 'node:url';
import { OwnCompiler } from './compiling.mjs';
import { locate, readSource } from './files.mjs';
import { readModules, readParts } from './parts.mjs';
import { startCompiler } from './thread.mjs';

// The module that a compiler makes of the source in a directory.
export async function makeOnce(parts, sources) {
  const file = path.join(sources, 'Endpoint.prim');
  const compiler = new OwnCompiler(startCompiler, async () => parts);
  try {
    return Buffer.from((await compiler.run({ wanted: 'module', source: await readSource(file), file, base: null }, undefined, locate)).bytes);
  } finally {
    await compiler.close();
  }
}

export async function bootstrap(seed, sources, prelude, out) {
  const provided = await readModules(prelude);
  // The seed goes with the prelude that it came with, because this one may use what is new in the language.
  const a = await makeOnce(await readParts(seed), sources);
  const b = await makeOnce({ module: a, provided }, sources);
  const c = await makeOnce({ module: b, provided }, sources);
  if (!b.equals(c)) throw new Error('the compiler does not make itself: it makes another module of its source than it was made of');
  await fs.mkdir(out, { recursive: true });
  await fs.writeFile(path.join(out, 'compiler.wasm'), b);
  await fs.writeFile(path.join(out, 'names'), provided.map(([name]) => `${name}\n`).join(''));
  for (const [name, source] of provided) await fs.writeFile(path.join(out, `${name}.prim`), source);
}

if (process.argv[1] && realpathSync(process.argv[1]) === fileURLToPath(import.meta.url)) {
  try {
    await bootstrap(...process.argv.slice(2));
  } catch (e) {
    console.error(e.message);
    process.exitCode = 1;
  }
}
