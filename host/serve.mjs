// Serve a compiled program to a browser:
//   node host/serve.mjs program.wasm --bindings bindings.json --source program.prim
//     --name NAME --port N --listen ADDRESS [--version N | --fresh]
//
// This is how `primordial serve` starts the server (server.mjs). Which version of
// the program to start is up to the page (versions.mjs), but being asked for one here
// makes that the latest, once, so that reloading the page doesn't do it again.

import { readFileSync } from 'node:fs';
import { loadBindings, nodeHost } from './node.mjs';
import { createPageServer, listen } from './server.mjs';
import { makeArtifact } from './versions.mjs';

const [wasm, ...args] = process.argv.slice(2);
const option = (name) => args[args.indexOf(name) + 1];
try {
  const source = option('--source');
  const address = option('--listen');
  const program = { name: option('--name'), source: readFileSync(source, 'utf8'), module: readFileSync(wasm) };
  const host = nodeHost(loadBindings(option('--bindings')));
  if (args.includes('--version') || args.includes('--fresh')) {
    await host.versions.choose(await makeArtifact(program.module, program.source), {
      version: args.includes('--version') ? Number(option('--version')) : null,
      fresh: args.includes('--fresh'),
      name: program.name,
    });
  }
  // Endpoints can have processes of their own, which should end with the server.
  for (const signal of ['SIGINT', 'SIGTERM']) {
    process.once(signal, () => host.close().finally(() => process.exit(signal === 'SIGINT' ? 130 : 143)));
  }
  const { server, token } = createPageServer(host, program);
  const port = await listen(server, Number(option('--port')), address);
  console.log(`Open http://${address === '127.0.0.1' ? address : 'localhost'}:${port}/${token}/`);
  console.log('Whoever has this address can use the program. Ctrl-C stops the server.');
} catch (e) {
  console.error(`primordial: ${e.message}`);
  process.exit(1);
}
