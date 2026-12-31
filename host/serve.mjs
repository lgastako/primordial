// Serving a compiled program to a browser, as `primordial serve` does (server.mjs). Which version of the program to start is up to
// the page (versions.mjs), but being asked for one here makes that the latest, once, so that reloading the page doesn't do it again.

import { nodeHost } from './node.mjs';
import { createPageServer, listen } from './server.mjs';
import { makeArtifact } from './versions.mjs';

export async function serveProgram(module, source, bindings, { version, fresh, name, port, address }) {
  const host = nodeHost(bindings);
  try {
    if (version !== null || fresh) await host.versions.choose(await makeArtifact(module, source), { version, fresh, name });
    const { server, token } = createPageServer(host, { name, source, module });
    const listening = await listen(server, port, address);
    // Endpoints can have processes of their own, which should end with the server.
    for (const signal of ['SIGINT', 'SIGTERM']) {
      process.once(signal, () => host.close().finally(() => process.exit(signal === 'SIGINT' ? 130 : 143)));
    }
    console.log(`Open http://${address === '127.0.0.1' ? address : 'localhost'}:${listening}/${token}/`);
    console.log('Whoever has this address can use the program. Ctrl-C stops the server.');
  } catch (e) {
    await host.close();
    throw e;
  }
}
