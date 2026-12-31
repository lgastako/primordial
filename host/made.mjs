// The compiler that is written in the language itself, made from this source (bootstrap.mjs). It is kept in ignored/compiler/, in a
// directory for each state of the source, so it is only made again after a change.

import { createHash } from 'node:crypto';
import fs from 'node:fs/promises';
import path from 'node:path';
import { fileURLToPath } from 'node:url';
import { bootstrap } from './bootstrap.mjs';

export const root = path.dirname(path.dirname(fileURLToPath(import.meta.url)));
const kept = path.join(root, 'ignored', 'compiler');

// The directory with the compiler (parts.mjs). `log` is told if it has to be made, because that takes some seconds.
export async function madeCompiler(log = console.error) {
  const from = ['seed', 'compiler', 'prelude'].map((name) => path.join(root, name));
  const dir = path.join(kept, await hashOf(from));
  if (await isThere(dir)) return dir;
  log('making the compiler from the seed, because its source has changed since the last time ...');
  await fs.mkdir(kept, { recursive: true });
  const made = await fs.mkdtemp(path.join(kept, 'making-'));
  try {
    await bootstrap(...from, made);
    // Others can do the same at the same time. It makes no difference whose is kept.
    await fs.rename(made, dir).catch(async (e) => { if (!await isThere(dir)) throw e; });
  } finally {
    await fs.rm(made, { recursive: true, force: true });
  }
  await forgetOld(dir);
  return dir;
}

const isThere = (dir) => fs.access(dir).then(() => true, () => false);

// Of the names and contents of all files in these directories.
async function hashOf(dirs) {
  const hash = createHash('sha256');
  for (const dir of dirs) {
    for (const name of (await fs.readdir(dir)).filter((n) => /^names$|\.(prim|wasm)$/.test(n)).sort()) {
      const bytes = await fs.readFile(path.join(dir, name));
      hash.update(`${path.basename(dir)}/${name} ${bytes.length}\n`).update(bytes);
    }
  }
  return hash.digest('hex').slice(0, 24);
}

// Those of older sources. One that was made today could still be in use.
async function forgetOld(current) {
  for (const name of await fs.readdir(kept)) {
    const dir = path.join(kept, name);
    const { mtimeMs } = await fs.stat(dir).catch(() => ({ mtimeMs: Infinity }));
    if (dir !== current && Date.now() - mtimeMs > 24 * 3600 * 1000) await fs.rm(dir, { recursive: true, force: true });
  }
}
