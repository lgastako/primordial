// Compiles the files of a program with the compiler that is written in the language itself:
//
//   node compile.mjs DIR WANTED FILE [--since OLD] [--out OUT] [--source SOURCE]
//
// DIR has the compiler (parts.mjs), and WANTED is program, module, types, syntax or tree (compile-thread.mjs). The module goes
// to OUT, and the text of all files together to SOURCE; the others are printed. It ends with 1 if there are errors in
// the program, and with 2 if the compiler could not do its work.

import fs from 'node:fs/promises';
import { parseArgs } from 'node:util';
import { OwnCompiler, Rejected } from './compiling.mjs';
import { locate, readSource } from './files.mjs';
import { readParts } from './parts.mjs';
import { startCompiler } from './thread.mjs';

const { values: options, positionals: [dir, wanted, file] } = parseArgs({
  allowPositionals: true,
  options: { since: { type: 'string' }, out: { type: 'string' }, source: { type: 'string' } },
});
const { since } = options;

const compiler = new OwnCompiler(startCompiler, () => readParts(dir));
try {
  compiler.prepare();
  const answer = await compiler.run({
    wanted, file, source: await readSource(file), baseFile: since, base: since === undefined ? null : await readSource(since),
  }, undefined, locate);
  if (answer.note !== undefined) console.error(`not compared with the old version, because it can't be read:\n${answer.note.trim()}`);
  if (answer.types) for (const line of answer.types) console.log(line);
  if (answer.text !== undefined) process.stdout.write(answer.text.replace(/\n?$/, '\n'));
  if (options.out !== undefined) await fs.writeFile(options.out, answer.bytes);
  if (options.source !== undefined) await fs.writeFile(options.source, answer.source);
} catch (e) {
  console.error(e.message);
  process.exitCode = e instanceof Rejected ? 1 : 2;
} finally {
  await compiler.close();
}
