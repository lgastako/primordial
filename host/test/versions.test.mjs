// Keeping versions of a program, and which one is started.

import test from 'node:test';
import assert from 'node:assert/strict';
import { mkdtempSync, readdirSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { directoryStore } from '../directory.mjs';
import { memoryStore } from '../store.mjs';
import { Versions, makeArtifact } from '../versions.mjs';
import { loadBindings, nodeHost } from '../node.mjs';

const tempDir = (t) => {
  const dir = mkdtempSync(join(tmpdir(), 'prim-versions-'));
  t.after(() => rmSync(dir, { recursive: true, force: true }));
  return dir;
};

// Stands in for a compiled program: the module is derived from the source.
const program = (source, compiler = 'v1') => makeArtifact(new TextEncoder().encode(`${compiler}:${source}`), source);
const sources = async (versions) =>
  Promise.all((await versions.list()).map(async (v) => (await versions.load(v.artifact)).source));

for (const [name, open] of [['memory', () => memoryStore()], ['directory', (t) => directoryStore(join(tempDir(t), 'new', 'dir'))]]) {
  test(`${name} store: blobs and an append-only list`, async (t) => {
    const store = open(t);
    assert.deepEqual(await store.entries(), []);
    assert.equal(await store.getBlob('ab'), null);
    await store.putBlob('ab', new Uint8Array([0, 255]));
    await store.putBlob('ab', new Uint8Array([0, 255]));
    assert.deepEqual([...await store.getBlob('ab')], [0, 255]);
    for (const n of [10, 9, 1]) assert.equal(await store.addEntry(n, { n }), true);
    assert.equal(await store.addEntry(9, { n: 'other' }), false);
    assert.deepEqual(await store.entries(), [[1, { n: 1 }], [9, { n: 9 }], [10, { n: 10 }]]);
  });
}

test('versions are there again when the directory is reopened', async (t) => {
  const dir = tempDir(t);
  const a = await program('a \u00e9');
  await new Versions(directoryStore(dir)).record(a, 'change', 'the note');
  const again = new Versions(directoryStore(dir));
  const [v] = await again.list();
  assert.equal(v.number, 1);
  assert.equal(v.note, 'the note');
  const loaded = await again.load(v.artifact);
  assert.equal(loaded.source, 'a \u00e9');
  assert.deepEqual([...loaded.bytes], [...a.bytes]);
  assert.ok(readdirSync(join(dir, 'objects')).every((f) => /^[0-9a-f]{64}$/.test(f)));
});

test('the same module from another source is another artifact', async () => {
  const bytes = new Uint8Array([1]);
  assert.notEqual((await makeArtifact(bytes, 'x')).hash, (await makeArtifact(bytes, 'x -- comment')).hash);
});

test('hosts that share a directory do not overwrite each other', async (t) => {
  const dir = tempDir(t);
  const artifacts = await Promise.all(Array.from({ length: 12 }, (_, i) => program(`p${i}`)));
  await Promise.all(artifacts.map((a) => new Versions(directoryStore(dir)).record(a, 'change')));
  assert.deepEqual((await sources(new Versions(directoryStore(dir)))).sort(), artifacts.map((a) => a.source).sort());
});

test('damaged and missing blobs are noticed, and torn entries skipped', async (t) => {
  const dir = tempDir(t);
  const versions = new Versions(directoryStore(dir));
  const a = await program('a');
  await versions.record(a, 'change');
  writeFileSync(join(dir, 'versions', '2.json'), '{"artif');
  assert.equal((await versions.list()).length, 1);
  assert.equal(await versions.record(await program('b'), 'change'), 3);
  writeFileSync(join(dir, 'objects', a.moduleHash), 'something else');
  await assert.rejects(versions.load(a.hash), /damaged/);
  rmSync(join(dir, 'objects', a.moduleHash));
  await assert.rejects(versions.load(a.hash), /incomplete/);
});

test('only versions and new artifacts can be loaded, not any blob or path', async () => {
  const versions = new Versions(memoryStore());
  const a = await program('a');
  await assert.rejects(versions.load(a.hash), /no such artifact/);
  versions.offer(a);
  assert.equal(await versions.load(a.hash), a);
  await versions.record(a, 'change');
  await assert.rejects(versions.load(a.sourceHash), /no such artifact/);
  await assert.rejects(versions.load('../x'), /no such artifact/);
});

test('starts from the file at first, and from the latest change after that', async () => {
  const versions = new Versions(memoryStore());
  const file = await program('file');
  assert.equal(await versions.choose(file), file);
  assert.equal(await versions.choose(file), file);
  assert.equal((await versions.list()).length, 1);
  await versions.record(await program('changed'), 'change');
  assert.equal((await versions.choose(file)).source, 'changed');
  assert.equal((await versions.list()).length, 2);
});

test('an edited file becomes the latest version, and keeps the others', async () => {
  const versions = new Versions(memoryStore());
  await versions.choose(await program('file'));
  await versions.record(await program('changed'), 'change');
  const edited = await program('edited');
  assert.equal((await versions.choose(edited)).source, 'edited');
  await versions.record(await program('changed again'), 'change');
  assert.equal((await versions.choose(edited)).source, 'changed again');
  assert.deepEqual(await sources(versions), ['file', 'changed', 'edited', 'changed again']);
});

test('a change copied into the file is not taken for a later edit', async () => {
  const versions = new Versions(memoryStore());
  await versions.choose(await program('file'));
  const changed = await program('changed');
  await versions.record(changed, 'change');
  assert.equal(await versions.choose(changed), changed);
  await versions.record(await program('more'), 'change');
  assert.equal((await versions.choose(changed)).source, 'more');
});

test('a new compiler applies to the file, as long as it is the latest version', async () => {
  const versions = new Versions(memoryStore());
  await versions.choose(await program('file', 'v1'));
  const rebuilt = await program('file', 'v2');
  assert.equal(await versions.choose(rebuilt), rebuilt);
  await versions.record(await program('changed', 'v2'), 'change');
  assert.equal((await versions.choose(await program('file', 'v3'))).source, 'changed');
});

test('--version makes an earlier version the latest, and --fresh the file', async () => {
  const versions = new Versions(memoryStore());
  const file = await program('file');
  await versions.choose(file);
  await versions.record(await program('one'), 'change', 'first');
  await versions.record(await program('two'), 'change', 'second');
  assert.equal((await versions.choose(file, { version: 2 })).source, 'one');
  assert.equal((await versions.choose(file)).source, 'one');
  assert.equal((await versions.list()).at(-1).note, 'version 2 again');
  assert.equal((await versions.choose(file, { version: 4 })).source, 'one');
  assert.equal((await versions.list()).length, 4);
  assert.equal((await versions.choose(file, { fresh: true })).source, 'file');
  assert.equal((await versions.choose(file)).source, 'file');
  await assert.rejects(versions.choose(file, { version: 9 }), /no version 9; there are:\n {2}1\. .*\n {2}2\. .* first\n/);
});

test('--version holds even if the file was edited as well', async () => {
  const versions = new Versions(memoryStore());
  await versions.choose(await program('file'));
  await versions.record(await program('one'), 'change');
  const edited = await program('edited');
  assert.equal((await versions.choose(edited, { version: 2 })).source, 'one');
  assert.equal((await versions.choose(edited)).source, 'one');
  assert.deepEqual(await sources(versions), ['file', 'one', 'edited', 'one']);
});

test('the binding names the directory, relative to the bindings file', (t) => {
  const dir = tempDir(t);
  const file = join(dir, 'b.json');
  writeFileSync(file, JSON.stringify({ Self: { interface: 'self', approve: false, versions: 'kept' } }));
  assert.equal(nodeHost(loadBindings(file)).versionsDir, join(dir, 'kept'));
  assert.equal(nodeHost({}).versionsDir, null);
  assert.throws(() => nodeHost({ Self: { interface: 'self', versions: true } }), /name of a directory/);
  assert.throws(() => nodeHost({ A: { interface: 'self', versions: 'a' }, B: { interface: 'self', versions: 'b' } }), /different/);
});
