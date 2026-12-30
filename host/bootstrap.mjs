// Makes the compiler that is written in the language itself, from its source and an older one, the seed:
//
//   node bootstrap.mjs SEED COMPILER PRELUDE OUT
//
// These are directories: SEED and OUT as in parts.mjs, COMPILER with Endpoint.prim and what it imports, and PRELUDE with the
// modules that come with the compiler and `names`. The seed may have been made of another source, so what it makes of
// this one (a) has the behaviour of this source, but code as the seed generates it. What that makes of the source (b) is the
// compiler. It has to make itself (c = b), or else it depends on what it was made by.

import fs from 'node:fs/promises';
import path from 'node:path';
import { OwnCompiler } from './compiling.mjs';
import { locate, readSource } from './files.mjs';
import { readParts } from './parts.mjs';
import { startCompiler } from './thread.mjs';

const [seedDir, sources, prelude, out] = process.argv.slice(2);
const file = path.join(sources, 'Endpoint.prim');

async function make(parts) {
  const compiler = new OwnCompiler(startCompiler, async () => parts);
  try {
    return Buffer.from((await compiler.run({ wanted: 'module', source: await readSource(file), file, base: null }, undefined, locate)).bytes);
  } finally {
    await compiler.close();
  }
}

const names = (await fs.readFile(path.join(prelude, 'names'), 'utf8')).trim().split('\n');
const provided = await Promise.all(names.map(async (name) => [name, await readSource(path.join(prelude, `${name}.prim`))]));

try {
  // The seed goes with the prelude that it came with, because this one may use what is new in the language.
  const a = await make(await readParts(seedDir));
  const b = await make({ module: a, provided });
  const c = await make({ module: b, provided });
  if (!b.equals(c)) throw new Error('the compiler does not make itself: it makes another module of its source than it was made of');
  await fs.mkdir(out, { recursive: true });
  await fs.writeFile(path.join(out, 'compiler.wasm'), b);
  await fs.writeFile(path.join(out, 'names'), `${names.join('\n')}\n`);
  for (const [name, source] of provided) await fs.writeFile(path.join(out, `${name}.prim`), source);
} catch (e) {
  console.error(e.message);
  process.exitCode = 1;
}
