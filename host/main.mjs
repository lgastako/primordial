// Run a compiled program: node host/main.mjs program.wasm --bindings bindings.json
//
// The program's `main` takes the root resolver and returns an effect; the
// host performs each request through the endpoints the bindings describe.

import { Runtime } from './wasm.mjs';
import { runEff } from './eff.mjs';
import { Host, loadBindings } from './bindings.mjs';

export async function runProgram(wasmPath, bindings, io = {}) {
  const host = new Host(bindings, io);
  try {
    const rt = await Runtime.load(wasmPath);
    const main = rt.global('main');
    const root = rt.global('rootResolver');
    await runEff(rt, rt.apply(main, root), (op, req) => host.handle(op, req));
  } finally {
    await host.close();
  }
}

const isMain = import.meta.url === new URL(process.argv[1], 'file://').href
  || process.argv[1]?.endsWith('host/main.mjs');
if (isMain) {
  const args = process.argv.slice(2);
  const wasm = args[0];
  const at = args.indexOf('--bindings');
  if (!wasm || at < 0 || !args[at + 1]) {
    console.error('usage: main.mjs PROGRAM.wasm --bindings BINDINGS.json');
    process.exit(2);
  }
  try {
    await runProgram(wasm, loadBindings(args[at + 1]));
  } catch (e) {
    console.error(`primordial: ${e.message}`);
    process.exit(1);
  }
}
