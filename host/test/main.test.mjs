// main.mjs must run as a script even when reached through a symlinked
// directory (macOS keeps the temp directory under the /var symlink).

import test from 'node:test';
import assert from 'node:assert/strict';
import { mkdtempSync, symlinkSync } from 'node:fs';
import { spawnSync } from 'node:child_process';
import { tmpdir } from 'node:os';
import { join, resolve, dirname } from 'node:path';
import { fileURLToPath } from 'node:url';

test('main.mjs runs when started through a symlinked directory', () => {
  const hostDir = resolve(dirname(fileURLToPath(import.meta.url)), '..');
  const link = join(mkdtempSync(join(tmpdir(), 'prim-link-')), 'host');
  symlinkSync(hostDir, link);
  const r = spawnSync('node', [join(link, 'main.mjs')], { encoding: 'utf8' });
  assert.equal(r.status, 2);
  assert.match(r.stderr, /usage: main.mjs/);
});
