// The compiler written in the language itself, in its thread, compared with v0:
//   PRIMORDIAL=path node --test host/test/compiler/check.mjs
// CompilerSpec.hs runs it.

import { after, test } from 'node:test';
import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { createCompiler } from '../../compiler.mjs';
import { OwnCompiler, Rejected } from '../../compiling.mjs';
import { nodeHost } from '../../node.mjs';
import { startCompiler } from '../../thread.mjs';

const command = [process.env.PRIMORDIAL];
const v0 = createCompiler({ command, with: 'v0' });
const own = createCompiler({ command, with: 'own' });
after(() => own.close());
own.prepare();

const chat = readFileSync('examples/chat.prim', 'utf8');
const main = 'main : Resolver -> Eff r ()\nmain _ = pure ()\n';
const type = (constructors) => `${main}data T = ${constructors}\nf : T -> Int\nf A = 1\nf _ = 2\n`;

// What a compiler makes of a program: the name of the artifact, which covers all of it, or the errors.
const outcome = (compiler, source, base) => compiler.compile(source, undefined, base)
  .then((a) => a.hash, (e) => e.message);

test('makes the same of programs as v0, and says the same of wrong ones', { concurrency: true }, async (t) => {
  const programs = {
    'the chat bot': [chat, chat.replace('Enter sends', 'Return sends')],
    'one that uses libraries': [`import Map\nimport Handlers\n${main}x = Map.toList (Map.fromList [(1, "\u4f60")])\n`],
    'one with a mistake': [`${main}x = y\n`],
    'one without main': ['x = 1\n'],
    'one that names a new constructor': [type('A | B').replace('f _', 'f B = 3\nf _'), type('A')],
    'one that does not name it': [type('A | B | C'), type('A | B')],
    'one from an old version that has mistakes, too': [`${main}x = y\n`, `${main}x = z\n`],
    'a right one from an old version that cannot be read': [main, 'x = = 1\n'],
  };
  await Promise.all(Object.entries(programs).map(([name, [source, base]]) => t.test(name, async () => {
    assert.equal(await outcome(own, source, base), await outcome(v0, source, base));
  })));
  assert.match(await outcome(own, chat), /^[0-9a-f]{64}$/);
  assert.match(await outcome(own, type('A | B | C'), type('A | B')), /^program.prim:6:1: error:[^]*C/);
});

test('cancelling stops it, and it compiles again afterwards', async () => {
  const wanted = await outcome(own, main);
  const abort = new AbortController();
  const cancelled = own.compile(chat, abort.signal);
  setTimeout(() => abort.abort(), 50);
  await assert.rejects(cancelled, /cancelled/);
  assert.equal(await outcome(own, main), wanted);
});

test('a program that is nested too deeply is a failure of the compiler, and the next one is compiled', async (t) => {
  const { parts } = own;
  const small = new OwnCompiler((p, on) => startCompiler(p, on, 1), parts);
  t.after(() => small.close());
  const nested = (n) => `${main}x = ${'('.repeat(n)}1${')'.repeat(n)}\n`;
  await assert.rejects(small.build(nested(5000), null),
    (e) => !(e instanceof Rejected) && /the compiler failed: runtime error: stack overflow/.test(e.message));
  assert.ok((await small.build(nested(100), null)).length > 1000);
});

test('a wrong compiler is noticed', async (t) => {
  // It has a prelude with a definition too many.
  const dir = mkdtempSync(join(tmpdir(), 'prim-wrong-'));
  t.after(() => rmSync(dir, { recursive: true, force: true }));
  writeFileSync(join(dir, 'wrong.sh'), '"$PRIMORDIAL" "$@" || exit 1\n[ "$1" != compiler ] || printf "\\ntooMany = 1\\n" >> "$3/Prelude.prim"\n');
  const wrong = ['sh', join(dir, 'wrong.sh')];
  const logged = [];
  const both = createCompiler({ command: wrong }, { log: (line) => logged.push(line) });
  t.after(() => both.close());
  const alone = createCompiler({ command: wrong, with: 'own' });
  t.after(() => alone.close());
  const wrongly = await outcome(alone, main);
  assert.notEqual(wrongly, await outcome(v0, main));
  assert.equal(await outcome(both, main), wrongly);
  assert.equal(logged.length, 1);
  const [, kept] = /^the two compilers disagree .* v0 made a module .* kept in (\S+)$/.exec(logged[0]);
  assert.equal(readFileSync(join(kept, 'program.prim'), 'utf8'), main);
  rmSync(kept, { recursive: true });
  // They agree that this is wrong.
  assert.equal(await outcome(both, `${main}x = y\n`), await outcome(v0, `${main}x = y\n`));
  assert.equal(logged.length, 1);
});

test('a stored version that no longer fits the host is compiled by it', async () => {
  process.env.PRIMORDIAL_COMPILER = process.env.PRIMORDIAL;
  const { platform } = nodeHost({});
  assert.equal((await platform.recompile(main)).hash, await outcome(own, main));
  await assert.rejects(platform.recompile('x = y\n'), (e) => e instanceof Rejected);
});

test('the compilers agree about the chat bot', async (t) => {
  const logged = [];
  const both = createCompiler({ command }, { log: (line) => logged.push(line) });
  t.after(() => both.close());
  assert.equal(await outcome(both, chat.replace('Enter sends', 'Return sends'), chat),
    await outcome(v0, chat.replace('Enter sends', 'Return sends'), chat));
  assert.deepEqual(logged, []);
});

test('an executable that fails to give the compiler is asked again', async (t) => {
  const dir = mkdtempSync(join(tmpdir(), 'prim-again-'));
  t.after(() => rmSync(dir, { recursive: true, force: true }));
  const mark = join(dir, 'asked');
  writeFileSync(join(dir, 'again.sh'), `[ -e "${mark}" ] || { touch "${mark}"; echo no >&2; exit 1; }\n"$PRIMORDIAL" "$@"\n`);
  const again = createCompiler({ command: ['sh', join(dir, 'again.sh')], with: 'own' });
  t.after(() => again.close());
  assert.equal(await outcome(again, main), 'could not get the compiler: no');
  assert.equal(await outcome(again, main), await outcome(v0, main));
});
