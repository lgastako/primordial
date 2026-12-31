// The host's platform in a browser (node.mjs is the one for Node): programs run
// in web workers, and so does the compiler; the terminal and the console are parts of the page, and
// comparing with v0, language models and the store of versions are relayed to the server.

import { compilerEndpoint } from '../compiling.mjs';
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
      // Only v0 needs the server, and it only compares.
      compiler: (binding, io) => relayed((endpoint) => compilerEndpoint(binding, {
        v0: (source, base, signal) => server.bytes('compile', { endpoint, source, base }, signal),
        disagree: async (what, source, base) => {
          io.log(`the two compilers disagree: ${what}. The one in the language counts. The server has kept the program.`);
          await server.value('disagree', { endpoint, what, source, base });
        },
        uncompared: (why) => io.log(`not compared with v0: ${why}`),
        startCompiler,
        parts: () => server.compiler(endpoint),
      }))(binding),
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
const startThread = (bytes, on) => startWorker(new URL('./worker.mjs', import.meta.url), bytes, on);
const startCompiler = (parts, on) => startWorker(new URL('./compile-worker.mjs', import.meta.url), parts, on);

function startWorker(url, loaded, { message, ended }) {
  const worker = new Worker(url, { type: 'module' });
  worker.onmessage = (event) => message(event.data);
  worker.onerror = (event) => ended(`the program's thread failed: ${event.message ?? 'it could not be started'}`);
  worker.postMessage(loaded);
  return {
    post: (m) => worker.postMessage(m),
    stop: () => worker.terminate(),
  };
}
