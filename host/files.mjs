// The files of a program, under Node.

import fs from 'node:fs/promises';
import path from 'node:path';
import { Rejected } from './compiling.mjs';

const decoder = new TextDecoder('utf-8', { fatal: true, ignoreBOM: true });

// Source files are an untrusted boundary: text that isn't UTF-8 is an error.
export async function readSource(file) {
  const bytes = await fs.readFile(file);
  try {
    return decoder.decode(bytes);
  } catch {
    throw new Rejected(`${file}: not valid UTF-8`);
  }
}

// The file of a module that the program in `file` imports, as [path, text], or null: it is next to it.
export async function locate(file, name) {
  const dir = path.dirname(file);
  // Some file systems ignore case, but a program should be the same everywhere, and
  // handlers.prim isn't the module Handlers.
  if (!(await fs.readdir(dir)).includes(`${name}.prim`)) return null;
  const found = `${dir.endsWith('/') ? dir : `${dir}/`}${name}.prim`;
  return [found, await readSource(found)];
}

// What a compiler (OwnCompiler) makes of a program, given its file and perhaps that of the version before it: { bytes, source }, { types } or
// { text }, as compile-thread.mjs gives them. Says so if the old version can't be read.
export async function compileFiles(compiler, { wanted, file, since }) {
  compiler.prepare();
  const answer = await compiler.run({
    wanted, file, source: await readSource(file), baseFile: since, base: since === undefined ? null : await readSource(since),
  }, undefined, locate);
  if (answer.note !== undefined) console.error(`not compared with the old version, because it can't be read:\n${answer.note.trim()}`);
  return answer;
}
