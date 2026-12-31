// What a change to compiler/ changes in the modules it makes, for all programs in examples/ and compiler/:
//
//   node host/compare.mjs [COMMIT]      with the compiler of that commit, HEAD by default
//
// Not a test, because modules may differ. It is for seeing whether a change does what it should, and only that: a mistake in what makes
// programs faster or smaller doesn't change what they compute, so no test may notice it. Both compilers are given the prelude as it is now.

import { execFileSync } from 'node:child_process';
import fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import { makeOnce } from './bootstrap.mjs';
import { OwnCompiler } from './compiling.mjs';
import { compileFiles } from './files.mjs';
import { root } from './made.mjs';
import { readModules, readParts } from './parts.mjs';
import { startCompiler } from './thread.mjs';

const commit = process.argv[2] ?? 'HEAD';
const dir = await fs.mkdtemp(path.join(os.tmpdir(), 'primordial-compare-'));
try {
  const archive = execFileSync('git', ['archive', '--format=tar', commit, 'seed', 'compiler'], { cwd: root, maxBuffer: Infinity });
  execFileSync('tar', ['-x', '-C', dir], { input: archive });
  const provided = await readModules(path.join(root, 'prelude'));
  const compilerIn = async (where) => ({ module: await makeOnce(await readParts(path.join(where, 'seed')), path.join(where, 'compiler')), provided });
  const [before, now] = await Promise.all([dir, root].map(compilerIn));

  const files = (await Promise.all(['examples', 'compiler'].map(async (name) =>
    (await fs.readdir(path.join(root, name))).filter((n) => n.endsWith('.prim')).sort().map((n) => path.join(name, n))))).flat();
  const [old, current] = await Promise.all([before, now].map((parts) => modulesOf(parts, files)));
  let different = 0;
  for (const [i, file] of files.entries()) {
    const [a, b] = [old[i], current[i]];
    if (a.error !== undefined || b.error !== undefined ? a.error === b.error : a.bytes.equals(b.bytes)) continue;
    different += 1;
    console.log(`${file}: ${said(a)} before, ${said(b)} now`);
  }
  console.log(`${files.length - different} of ${files.length} programs are compiled to the same as by the compiler of ${commit}`);
} finally {
  await fs.rm(dir, { recursive: true, force: true });
}

async function modulesOf(parts, files) {
  const compiler = new OwnCompiler(startCompiler, async () => parts);
  try {
    const results = [];
    for (const file of files) {
      results.push(await compileFiles(compiler, { wanted: 'module', file: path.join(root, file) })
        .then(({ bytes }) => ({ bytes: Buffer.from(bytes) }), (e) => ({ error: e.message })));
    }
    return results;
  } finally {
    await compiler.close();
  }
}

function said({ bytes, error }) {
  return error === undefined ? `${bytes.length} bytes` : `errors (${error.split('\n')[0]})`;
}
