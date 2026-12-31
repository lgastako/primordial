// The compiler in its thread, as the endpoint runs it:
//   node --test host/test/compiler/check.mjs
// CompilerSpec.hs runs it.

import { after, test } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { createCompiler } from '../../compiler.mjs';
import { Compiler, Rejected } from '../../compiling.mjs';
import { madeCompiler } from '../../made.mjs';
import { nodeHost } from '../../node.mjs';
import { startCompiler } from '../../thread.mjs';

const compiler = createCompiler({});
after(() => compiler.close());
compiler.prepare();

const chat = readFileSync('examples/chat.prim', 'utf8');
const main = 'main : Resolver -> Eff r ()\nmain _ = pure ()\n';
const type = (constructors) => `${main}data T = ${constructors}\nf : T -> Int\nf A = 1\nf _ = 2\n`;

// What a compiler makes of a program: the name of the artifact, which covers all of it, or the errors.
const outcome = (compiler, source, base) => compiler.compile(source, undefined, base)
  .then((a) => a.hash, (e) => e.message);

test('makes modules of programs, and says what is wrong with others', { concurrency: true }, async (t) => {
  const right = /^[0-9a-f]{64}$/;
  const programs = {
    'the chat bot': [right, chat, chat.replace('Enter sends', 'Return sends')],
    'one that uses libraries': [right, `import Map\nimport Handlers\n${main}x = Map.toList (Map.fromList [(1, "\u4f60")])\n`],
    'one with a mistake': [/^program.prim:3:5: error:\n  variable not in scope: 'y'$/, `${main}x = y\n`],
    'one without main': [/main/, 'x = 1\n'],
    'one that names a new constructor': [right, type('A | B').replace('f _', 'f B = 3\nf _'), type('A')],
    'one that does not name it': [/^program.prim:6:1: error:[^]*C/, type('A | B | C'), type('A | B')],
    'one from an old version that has mistakes, too': [/'y'[^]*before this change does not compile any more/, `${main}x = y\n`, `${main}x = z\n`],
    'a right one from an old version that cannot be read': [right, main, 'x = = 1\n'],
  };
  await Promise.all(Object.entries(programs).map(([name, [wanted, source, base]]) => t.test(name, async () => {
    assert.match(await outcome(compiler, source, base), wanted);
  })));
});

test('cancelling stops it, and it compiles again afterwards', async () => {
  const wanted = await outcome(compiler, main);
  const abort = new AbortController();
  const cancelled = compiler.compile(chat, abort.signal);
  setTimeout(() => abort.abort(), 50);
  await assert.rejects(cancelled, /cancelled/);
  assert.equal(await outcome(compiler, main), wanted);
});

test('a program that is nested too deeply is a failure of the compiler, and the next one is compiled', async (t) => {
  const { parts } = compiler;
  const small = new Compiler((p, on) => startCompiler(p, on, 1), parts);
  t.after(() => small.close());
  const nested = (n) => `${main}x = ${'('.repeat(n)}1${')'.repeat(n)}\n`;
  await assert.rejects(small.build(nested(5000), null),
    (e) => !(e instanceof Rejected) && /the compiler failed: runtime error: stack overflow/.test(e.message));
  assert.ok((await small.build(nested(100), null)).length > 1000);
});

test('a stored version that no longer fits the host is compiled by it', async () => {
  const { platform } = nodeHost({});
  assert.equal((await platform.recompile(main)).hash, await outcome(compiler, main));
  await assert.rejects(platform.recompile('x = y\n'), (e) => e instanceof Rejected);
});

test('it is asked for again if it could not be had', async (t) => {
  let asked = 0;
  const again = createCompiler({}, { compilerDir: async () => {
    asked += 1;
    if (asked === 1) throw new Error('no');
    return madeCompiler();
  } });
  t.after(() => again.close());
  assert.equal(await outcome(again, main), 'could not get the compiler: no');
  assert.equal(await outcome(again, main), await outcome(compiler, main));
});
