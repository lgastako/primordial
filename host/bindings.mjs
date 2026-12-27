// The binding layer: which real resource stands behind each endpoint name.
//
// A bindings file is JSON mapping logical names to descriptions:
//
//   { "Chat":     { "interface": "llm", "provider": "ollama",
//                   "baseUrl": "http://localhost:11434", "model": "llama3.2" },
//     "Terminal": { "interface": "tui" } }
//
// The program never sees any of this, only the names.

import fs from 'node:fs';
import { createLlm } from './llm/index.mjs';
import { createTui } from './tui/index.mjs';
import { createConsole } from './console.mjs';

export function loadBindings(path) {
  return JSON.parse(fs.readFileSync(path, 'utf8'));
}

export class Host {
  constructor(bindings, io = {}) {
    this.bindings = bindings;
    this.io = io;
    this.endpoints = new Map();
    this.log = io.log ?? ((msg) => process.stderr.write(msg + '\n'));
  }

  // The endpoint bound to a name, if it has the interface.
  endpoint(name, iface) {
    const binding = this.bindings[name];
    if (!binding) throw new Error(`no endpoint named ${name} is bound`);
    if (binding.interface !== iface) {
      throw new Error(`${name} is bound as ${binding.interface}, not ${iface}`);
    }
    if (!this.endpoints.has(name)) {
      const make = { llm: createLlm, tui: createTui, console: createConsole }[iface];
      if (!make) throw new Error(`unknown interface ${iface}`);
      this.endpoints.set(name, make(binding, this.io));
    }
    return this.endpoints.get(name);
  }

  async handle(op, req) {
    switch (op) {
      case 'resolve': {
        try {
          this.endpoint(req.name, req.interface);
          return { ok: true };
        } catch (e) {
          this.log(`primordial: cannot resolve ${req.interface} endpoint ${req.name}: ${e.message}`);
          return { error: e.message };
        }
      }
      case 'console.print':
        return (await this.endpoint(req.endpoint, 'console').print(req.text), {});
      case 'console.readLine': {
        const line = await this.endpoint(req.endpoint, 'console').readLine();
        return line === null ? {} : { line };
      }
      case 'llm.complete':
        try {
          return { text: await this.endpoint(req.endpoint, 'llm').complete(req.messages) };
        } catch (e) {
          return { error: e.message };
        }
      case 'tui.draw':
        return (await this.endpoint(req.endpoint, 'tui').draw(req.widget), {});
      case 'tui.nextEvent':
        return await this.endpoint(req.endpoint, 'tui').nextEvent();
      default:
        return { error: `unknown operation ${op}` };
    }
  }

  async close() {
    for (const ep of this.endpoints.values()) {
      if (ep.close) await ep.close();
    }
  }
}
