// Run a compiled program:
//   node host/main.mjs program.wasm --bindings bindings.json [--source program.prim]
//     [--version N | --fresh]
//
// The program's `main` takes the root resolver and returns an effect; the
// host performs each request through the endpoints the bindings describe. The
// source is only for programs that ask for their own. If versions of the program
// have been kept, the latest is run in place of program.wasm (versions.mjs), or
// the one asked for with --version; --fresh runs program.wasm regardless.

import { readFileSync, realpathSync } from 'node:fs';
import { basename } from 'node:path';
import { fileURLToPath } from 'node:url';
import { runKernel } from './kernel.mjs';
import { loadBindings, nodeHost } from './node.mjs';
import { makeArtifact } from './versions.mjs';

export async function runProgram(wasmPath, bindings, { source = null, start = {}, ...io } = {}) {
  const host = nodeHost(bindings, io);
  try {
    const artifact = await host.versions.choose(
      await makeArtifact(readFileSync(wasmPath), source), start);
    try {
      await runKernel(host, artifact);
    } catch (e) {
      if (host.versionsDir === null) throw e;
      // A version can be broken in a way its trial didn't show, and it would
      // be started again next time.
      const latest = (await host.versions.list()).at(-1).number;
      throw new Error(`${e.message}\n(next time the program starts from version ${latest}; `
        + 'use --version N to start from another, or --fresh for the source file)');
    }
  } finally {
    await host.close();
  }
}

// Compare real paths: the temp directory the host is unpacked into may be a
// symlink (macOS: /var -> /private/var), which Node resolves in import.meta.url
// but not in argv[1].
function runAsScript() {
  try {
    return realpathSync(process.argv[1]) === realpathSync(fileURLToPath(import.meta.url));
  } catch {
    return false;
  }
}

const isMain = runAsScript();
if (isMain) {
  const args = process.argv.slice(2);
  const wasm = args[0];
  const option = (name) => (args.includes(name) ? args[args.indexOf(name) + 1] : undefined);
  const bindings = option('--bindings');
  const sourcePath = option('--source');
  if (!wasm || !bindings) {
    console.error('usage: main.mjs PROGRAM.wasm --bindings BINDINGS.json [--source PROGRAM.prim] [--version N | --fresh]');
    process.exit(2);
  }
  try {
    await runProgram(wasm, loadBindings(bindings),
      {
        source: sourcePath ? readFileSync(sourcePath, 'utf8') : null,
        start: {
          version: args.includes('--version') ? Number(option('--version')) : null,
          fresh: args.includes('--fresh'),
          name: sourcePath ? basename(sourcePath) : undefined,
        },
      });
  } catch (e) {
    console.error(`primordial: ${e.message}`);
    process.exit(1);
  }
}
