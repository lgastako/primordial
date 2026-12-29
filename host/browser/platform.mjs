// The host's platform in a browser (node.mjs is the one for Node): programs run
// in web workers, the terminal and the console are parts of the page, and
// compiling, language models and the store of versions are relayed to the server.

import { makeArtifact } from '../versions.mjs';
import { browserConsole } from './console.mjs';
import { browserTerminal } from './terminal.mjs';

//   server   see remote.mjs
//   screen   the element that endpoints show themselves in
//   log      a function for messages to whoever is at the page
//   quit     ends the program, whatever it is doing
export function browserPlatform({ server, screen, log, quit }) {
  // Endpoints get the names of their bindings, because the server has to know them.
  const relayed = (make) => (binding) => {
    if (binding.error !== undefined) throw new Error(binding.error);
    return make(binding.name);
  };
  let terminal = null;
  return {
    makers: {
      llm: relayed((endpoint) => ({
        stream: (messages, signal) => server.pieces(endpoint, messages, signal),
      })),
      compiler: relayed((endpoint) => ({
        compile: async (source, signal, base) =>
          makeArtifact(await server.bytes('compile', { endpoint, source, base }, signal), source),
      })),
      tui(_binding, io) {
        if (terminal) throw new Error('a page has only one terminal');
        terminal = browserTerminal(screen, { interrupt: io.interrupt, quit });
        return terminal;
      },
      console: () => browserConsole(screen),
    },
    openStore: () => server.store,
    recompile: async (source) => makeArtifact(await server.bytes('recompile', { source }), source),
    startThread,
    log,
  };
}

// See program.mjs. How deep recursion can go is up to the browser.
function startThread(bytes, { message, ended }) {
  const worker = new Worker(new URL('./worker.mjs', import.meta.url), { type: 'module' });
  worker.onmessage = (event) => message(event.data);
  worker.onerror = (event) => ended(`the program's thread failed: ${event.message ?? 'it could not be started'}`);
  worker.postMessage(bytes);
  return {
    post: (m) => worker.postMessage(m),
    stop: () => worker.terminate(),
  };
}
