// Run a compiled program:
//   node host/main.mjs program.wasm --bindings bindings.json [--source program.prim]
//
// The program's `main` takes the root resolver and returns an effect; the
// host performs each request through the endpoints the bindings describe. The
// source is only for programs that ask for their own.

import { readFileSync, realpathSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { Runtime } from './wasm.mjs';
import { runKernel } from './kernel.mjs';
import { Host, loadBindings } from './bindings.mjs';

export async function runProgram(wasmPath, bindings, { source = null, ...io } = {}) {
  const host = new Host(bindings, io);
  try {
    await runKernel(host, await Runtime.load(wasmPath), source);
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
    console.error('usage: main.mjs PROGRAM.wasm --bindings BINDINGS.json [--source PROGRAM.prim]');
    process.exit(2);
  }
  try {
    await runProgram(wasm, loadBindings(bindings),
      { source: sourcePath ? readFileSync(sourcePath, 'utf8') : null });
  } catch (e) {
    console.error(`primordial: ${e.message}`);
    process.exit(1);
  }
}
