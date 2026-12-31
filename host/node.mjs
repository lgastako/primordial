// The host's platform under Node: what bindings.mjs, kernel.mjs and program.mjs
// need from the system they run on.

import fs from 'node:fs';
import path from 'node:path';
import { Host } from './bindings.mjs';
import { createCompiler } from './compiler.mjs';
import { createConsole } from './console.mjs';
import { directoryStore } from './directory.mjs';
import { createLlm } from './llm/index.mjs';
import { startThread } from './thread.mjs';
import { createTui } from './tui/index.mjs';

const platform = {
  makers: {
    llm: createLlm,
    tui: createTui,
    console: createConsole,
    compiler: createCompiler,
  },
  openStore: directoryStore,
  async recompile(source) {
    const compiler = createCompiler({ with: 'own' });
    try {
      return await compiler.compile(source);
    } finally {
      await compiler.close();
    }
  },
  startThread,
  log: (msg) => process.stderr.write(msg + '\n'),
};

export function nodeHost(bindings, io) {
  return new Host(bindings, platform, io);
}

// Read a bindings file. The directories it names are relative to it, and it is where the
// commands of providers run.
export function loadBindings(file) {
  const bindings = JSON.parse(fs.readFileSync(file, 'utf8'));
  for (const binding of Object.values(bindings)) {
    if (binding.interface === 'self' && typeof binding.versions === 'string') {
      binding.versions = path.resolve(path.dirname(file), binding.versions);
    }
    if (binding.provider === 'process') binding.directory = path.resolve(path.dirname(file));
  }
  return bindings;
}
