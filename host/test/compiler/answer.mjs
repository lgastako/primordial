// The compiler that is written in the language itself, for the tests in Haskell (test/Primordial/Own.hs):
//
//   node answer.mjs DIR        DIR has the compiler (parts.mjs); "made" is the one of this source (made.mjs)
//
// It says "ready" once it has read that. Then there is a request in each line of stdin, as JSON, and for each one, in order, an answer
// on stdout: a line with its kind and how many bytes it has, and those.
//
//   { prelude, wanted, file, source, files, base }
//                 what the thread of the compiler takes (compile-thread.mjs), or `wanted` is "value", to run a module
//                 and show what its main is. `files` has the path and the text of other
//                 modules by name. `prelude` is one of those below
// The kinds are bytes, types (one in each line), text (for syntax, tree and text), value (or the runtime error), errors and failed.

import { createInterface } from 'node:readline';
import { OwnCompiler, Rejected } from '../../compiling.mjs';
import { madeCompiler } from '../../made.mjs';
import { readParts } from '../../parts.mjs';
import { Program } from '../../program.mjs';
import { startCompiler, startThread } from '../../thread.mjs';

const dir = process.argv[2];
const parts = await readParts(dir === 'made' ? await madeCompiler() : dir);

const preludes = {
  // as programs have it
  usual: (source) => source,
  // with nothing in it that is private, to test the prelude itself and the host. No program can have that.
  open: (source) => {
    const [header] = /^module Prelude[^]*?\) where$/m.exec(source);
    const exported = new Set();
    for (const line of source.slice(source.indexOf(header) + header.length).split('\n')) {
      const [, value, data, synonym, class_] = /^(?:([a-z]\w*|\([^\w\s]+\)) :(?!:)|data (\w+)|type (\w+)|class (?:.*=> )?(\w+))/.exec(line) ?? [];
      if (value ?? synonym) exported.add(value ?? synonym);
      if (data ?? class_) exported.add(`${data ?? class_}(..)`);
    }
    return source.replace(header, () => `module Prelude (${[...exported].join(', ')}) where`);
  },
  // empty, so there is only what is built in
  none: () => 'module Prelude () where\n',
};

const compilers = Object.fromEntries(Object.entries(preludes).map(([name, change]) => [name, new OwnCompiler(startCompiler, async () => {
  const { module, provided: [[prelude, source], ...libraries] } = parts;
  return { module, provided: [[prelude, change(source)], ...(name === 'none' ? [] : libraries)] };
})]));

async function valueOf(bytes) {
  const program = await Program.load(startThread, bytes);
  const timer = setTimeout(() => program.stop('it does not come to an end'), 10000);
  try {
    return (await program.step({ show: true })).shown;
  } catch (e) {
    return e.message;
  } finally {
    clearTimeout(timer);
    await program.stop();
  }
}

async function answer({ prelude, files, wanted, ...message }) {
  try {
    const { bytes, types, text } = await compilers[prelude].run({ ...message, wanted: wanted === 'value' ? 'module' : wanted, baseFile: 'old' }, undefined, async (_, name) => files[name] ?? null);
    if (wanted === 'value') return ['value', await valueOf(bytes)];
    if (text !== undefined) return ['text', text];
    return types ? ['types', types.join('\n')] : ['bytes', bytes];
  } catch (e) {
    return [e instanceof Rejected ? 'errors' : 'failed', e.message];
  }
}

process.stdout.write('ready\n');
for await (const line of createInterface({ input: process.stdin })) {
  const [kind, what] = await answer(JSON.parse(line));
  const bytes = Buffer.from(what);
  process.stdout.write(`${kind} ${bytes.length}\n`);
  process.stdout.write(bytes);
}
process.exit(0);
