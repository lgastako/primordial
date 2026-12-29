// The page: gets the program from the server and runs it, like main.mjs.

import { Host } from '../bindings.mjs';
import { startProgram } from '../start.mjs';
import { makeArtifact } from '../versions.mjs';
import { browserPlatform } from './platform.mjs';
import { remote } from './remote.mjs';

const notes = document.getElementById('notes');
const say = (text) => notes.append(`${text}\n`);

const ended = new AbortController();
const server = remote(new URL('api/', document.baseURI), ended.signal);

async function run() {
  const { name, source, bindings } = await server.value('start');
  document.title = name;
  for (const [n, binding] of Object.entries(bindings)) binding.name = n;
  const host = new Host(bindings, browserPlatform({
    server,
    screen: document.getElementById('screen'),
    log: say,
    quit: () => ended.abort(),
  }));
  // A program that waits for something that never comes doesn't notice the end.
  const quit = new Promise((_, reject) => {
    ended.signal.addEventListener('abort', () => reject(new Error('stopped with Ctrl-C')));
  });
  try {
    await Promise.race([
      startProgram(host, await makeArtifact(await server.bytes('module'), source), { name }),
      quit,
    ]);
  } finally {
    await host.close();
  }
}

try {
  await run();
  say('The program has ended. Reload the page to start it again.');
} catch (e) {
  say(`primordial: ${e.message}`);
}
