// Serve a compiled program to a browser:
//   node host/serve.mjs program.wasm --bindings bindings.json --source program.prim
//     --port N --listen ADDRESS
//
// This is how `primordial serve` starts the server (server.mjs).

import { readFileSync } from 'node:fs';
import { basename } from 'node:path';
import { loadBindings, nodeHost } from './node.mjs';
import { createPageServer, listen } from './server.mjs';

const [wasm, ...args] = process.argv.slice(2);
const option = (name) => args[args.indexOf(name) + 1];
try {
  const source = option('--source');
  const address = option('--listen');
  const program = { name: basename(source), source: readFileSync(source, 'utf8'), module: readFileSync(wasm) };
  const { server, token } = createPageServer(nodeHost(loadBindings(option('--bindings'))), program);
  const port = await listen(server, Number(option('--port')), address);
  console.log(`Open http://${address === '127.0.0.1' ? address : 'localhost'}:${port}/${token}/`);
  console.log('Whoever has this address can use the program. Ctrl-C stops the server.');
} catch (e) {
  console.error(`primordial: ${e.message}`);
  process.exit(1);
}
