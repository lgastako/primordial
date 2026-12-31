// The compiler written in the language itself, from the outside: threads, waiting and giving up. The
// threads here are stand-ins; compiler/check.mjs has the real one.

import test from 'node:test';
import assert from 'node:assert/strict';
import { OwnCompiler, Rejected, buildWithBoth, compileWith } from '../compiling.mjs';
import { createCompiler } from '../compiler.mjs';
import { pause } from '../pause.mjs';

// Threads that say what a function makes of each message; null is no answer at all.
function threads(answer) {
  const all = [];
  const start = (parts, { message, ended }) => {
    const thread = { parts, got: [], stopped: false };
    all.push(thread);
    setTimeout(() => message({ ready: true }));
    return {
      post(m) {
        thread.got.push(m.source);
        const found = answer(m, all.length);
        if (found) setTimeout(() => message(found), 5);
      },
      stop() {
        thread.stopped = true;
        ended('stopped');
      },
    };
  };
  return { all, start };
}

const echo = ({ source, base }) => ({ bytes: `${source}<${base}` });
const parts = async () => 'parts';

test('keeps one thread, and compiles one program at a time', async () => {
  const { all, start } = threads(echo);
  const own = new OwnCompiler(start, parts);
  own.prepare();
  assert.deepEqual(await Promise.all([own.build('a', null), own.build('b', 'a')]), ['a<null', 'b<a']);
  assert.equal(await own.build('c', null), 'c<null');
  assert.equal(all.length, 1);
  assert.equal(all[0].parts, 'parts');
  assert.deepEqual(all[0].got, ['a', 'b', 'c']);
  await own.close();
  assert.equal(all[0].stopped, true);
  await assert.rejects(own.build('d', null), /was closed/);
});

test('errors in a program are no failure of the compiler', async () => {
  const { all, start } = threads(({ source }) => (source === 'bad' ? { errors: 'p:1:1\n' } : { bytes: source }));
  const own = new OwnCompiler(start, parts);
  await assert.rejects(own.build('bad', null), (e) => e instanceof Rejected && e.message === 'p:1:1');
  assert.equal(await own.build('good', null), 'good');
  assert.equal(all.length, 1);
});

test('gives the thread the files that it asks for, before the next program', async () => {
  const needs = { needs: ['d/p.prim', 'A'] };
  const { all, start } = threads(({ source, found }) => {
    if (source === 'files') return needs;
    if (found === null) return { bytes: 'none' };
    if (found) return found[1] === 'more' ? needs : { bytes: found[1] };
    return { bytes: source };
  });
  const own = new OwnCompiler(start, parts);
  const files = [['d/A.prim', 'more'], ['d/A.prim', 'last']];
  const asked = [];
  const locate = async (...what) => { asked.push(what); return files.shift() ?? null; };
  const [answer, next] = await Promise.all([own.run({ source: 'files', base: null }, undefined, locate), own.build('next', null)]);
  assert.deepEqual([answer.bytes, next], ['last', 'next']);
  assert.deepEqual(asked, [needs.needs, needs.needs]);
  assert.deepEqual(all[0].got, ['files', undefined, undefined, 'next']);
  assert.equal((await own.run({ source: 'files', base: null })).bytes, 'none');
  // If a file can't be read, that is the end of this program only.
  await assert.rejects(own.run({ source: 'files', base: null }, undefined, async () => { throw new Error('unreadable'); }), /unreadable/);
  assert.equal(await own.build('next', null), 'next');
  assert.equal(all.length, 1);
});

test('after a trap another thread takes over', async () => {
  const { all, start } = threads(({ source }) => (source === 'deep' ? { failed: 'runtime error: x' } : { bytes: source }));
  const own = new OwnCompiler(start, parts);
  const both = [own.build('deep', null), own.build('good', null)];
  await assert.rejects(both[0], (e) => !(e instanceof Rejected) && e.message === 'the compiler failed: runtime error: x');
  assert.equal(await both[1], 'good');
  assert.deepEqual(all.map((t) => t.stopped), [true, false]);
});

test('cancelling and taking too long stop the thread', async () => {
  const { all, start } = threads(({ source }) => (source === 'slow' ? null : { bytes: source }));
  const own = new OwnCompiler(start, parts, 30);
  await assert.rejects(own.build('slow', null), /^Error: the compiler took longer than 30 ms$/);
  own.timeout = 60000;
  const abort = new AbortController();
  const slow = own.build('slow', null, abort.signal);
  const next = own.build('good', null);
  setTimeout(() => abort.abort(), 20);
  await assert.rejects(slow, /^Error: cancelled$/);
  assert.equal(await next, 'good');
  assert.deepEqual(all.map((t) => t.stopped), [true, true, false]);
});

test('giving up while another program is compiled leaves that alone', async () => {
  let finish;
  const { all, start } = threads(({ source }) => (source === 'first' ? null : { bytes: source }));
  const own = new OwnCompiler((p, on) => {
    finish = () => on.message({ bytes: 'done' });
    return start(p, on);
  }, parts);
  const first = own.build('first', null);
  const abort = new AbortController();
  const second = own.build('second', null, abort.signal);
  const third = own.build('third', null);
  await pause(20);
  abort.abort();
  await assert.rejects(second, /cancelled/);
  await pause(20);
  assert.deepEqual(all[0].got, ['first']);
  finish();
  assert.deepEqual(await Promise.all([first, third]), ['done', 'third']);
  assert.deepEqual(all[0].got, ['first', 'third']);
});

test('a thread that could not be started is tried again', async () => {
  const { start } = threads(echo);
  let tries = 0;
  const own = new OwnCompiler(start, async () => {
    if (tries++ === 0) throw new Error('not there');
    return 'parts';
  });
  await assert.rejects(own.build('a', null), /not there/);
  assert.equal(await own.build('a', null), 'a<null');
});

test('says so if the program did not compile before the change either', async () => {
  const seen = [];
  const compile = compileWith(async (source, base) => {
    seen.push([source, base]);
    if (source.includes('broken')) throw new Error('not run');
    if (source.includes('bad')) throw new Rejected('errors');
    return new TextEncoder().encode(source);
  });
  assert.equal((await compile('new', undefined, 'old')).source, 'new');
  await compile('same', undefined, 'same');
  await assert.rejects(compile('bad', undefined, 'good old'), /^Error: errors$/);
  await assert.rejects(compile('bad', undefined, 'bad old'), /errors\n\nThe program as it was before/);
  await assert.rejects(compile('worse bad', undefined, 'bad old'), /as it was before/);
  await assert.rejects(compile('broken', undefined, 'bad old'), /^Error: not run$/);
  assert.deepEqual(seen, [['new', 'old'], ['same', null], ['bad', 'good old'], ['good old', null],
    ['bad', 'bad old'], ['bad old', null], ['worse bad', 'bad old'], ['broken', 'bad old']]);
});

test('with both compilers, the one in the language counts, and a disagreement is reported', async () => {
  const module = (...bytes) => async () => new Uint8Array(bytes);
  const fails = (e) => async () => { throw e; };
  const wrong = (message) => fails(new Rejected(message));
  const broken = fails(new Error('the compiler failed: x'));
  // [own, v0, what comes of it, what is reported, why nothing was compared]
  const cases = [
    [module(1, 2), module(1, 2), [1, 2], null],
    [wrong('a'), wrong('b'), 'a', null],
    [module(1, 3), module(1, 2), [1, 3], /itself made a module of 2 bytes, but v0 made a module of 2 bytes/],
    [module(1), module(1, 2), [1], /1 bytes, but v0 made a module of 2/],
    [module(1, 2, 3), module(1, 2), [1, 2, 3], /3 bytes/],
    [module(1), wrong('b'), [1], /made a module of 1 bytes, but v0 found errors$/],
    [wrong('a'), module(1), 'a', /itself found errors, but v0 made/],
    [broken, module(1), 'the compiler failed: x', /itself failed \(the compiler failed: x\), but/],
    [broken, wrong('b'), 'the compiler failed: x', /itself failed/],
    // If v0 can't say, that is no disagreement, but nothing was compared.
    [module(1), fails(new Error('no v0')), [1], null, 'no v0'],
    [wrong('a'), fails(new Error('no v0')), 'a', null, 'no v0'],
  ];
  for (const [own, v0, result, report, reason] of cases) {
    const reports = [];
    const reasons = [];
    const build = buildWithBoth(own, v0, async (...what) => {
      reports.push(what);
      throw new Error('the disk is full');
    }, (why) => { reasons.push(why); });
    const found = await build('s', 'b').then((b) => [...b], (e) => e.message);
    assert.deepEqual(found, result);
    assert.deepEqual(reasons, reason ? [reason] : []);
    assert.equal(reports.length, report ? 1 : 0, String(report));
    if (report) {
      assert.match(reports[0][0], report);
      assert.deepEqual(reports[0].slice(1), ['s', 'b']);
    }
  }
  // Cancelling is no disagreement, whichever notices it first.
  const abort = new AbortController();
  abort.abort();
  const build = buildWithBoth(fails(new Error('cancelled')), module(1), () => { reported = true; }, () => { reported = true; });
  let reported = false;
  await assert.rejects(build('s', null, abort.signal), /cancelled/);
  assert.equal(reported, false);
});

test('a binding has to name a compiler that there is', async () => {
  assert.throws(() => createCompiler({ command: ['x'], with: 'v1' }), /"with" in a compiler binding must be one of/);
  const missing = createCompiler({ with: 'own' }, { compilerDir: async () => '/nowhere' });
  missing.prepare();
  await assert.rejects(missing.compile('main = 1'), /could not get the compiler: .*ENOENT/);
  await missing.close();
});
