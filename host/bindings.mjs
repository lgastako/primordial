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
    this.tasks = new Map();
    this.nextTask = 1;
  }

  // Tasks: a request started in the background. The program spawns one,
  // goes on, and later waits for whichever of several finishes first, or
  // cancels one. Waiting consumes the task that finished; the others keep
  // running, so no event or reply is ever dropped by losing a race.
  spawn(op, req) {
    if (typeof op !== 'string' || op.startsWith('task.')) {
      return { error: `cannot run ${op} as a task` };
    }
    const task = { id: this.nextTask++, abort: new AbortController(), settled: false, value: null };
    task.promise = this.handle(op, req, task.abort.signal)
      .catch((e) => ({ error: String(e && e.message ? e.message : e) }))
      .then((value) => {
        task.settled = true;
        task.value = value ?? null;
        return task;
      });
    this.tasks.set(task.id, task);
    return { id: task.id };
  }

  // The first of the listed tasks to finish (the earliest in the list when
  // several already have), as its position in the list and its response.
  async awaitAny(ids) {
    const tasks = (ids ?? []).map((id) => this.tasks.get(id));
    if (tasks.length === 0 || tasks.some((t) => !t)) {
      return { error: 'waiting for a task that does not exist (or was already consumed)' };
    }
    const done = tasks.find((t) => t.settled) ?? await Promise.race(tasks.map((t) => t.promise));
    this.tasks.delete(done.id);
    return { index: tasks.indexOf(done), response: done.value };
  }

  cancel(id) {
    const task = this.tasks.get(id);
    if (task) {
      task.abort.abort();
      this.tasks.delete(id);
    }
    return {};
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

  async handle(op, req, signal) {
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
      case 'task.spawn':
        return this.spawn(req.op, req.request);
      case 'task.await':
        return await this.awaitAny(req.ids);
      case 'task.cancel':
        return this.cancel(req.id);
      case 'llm.complete':
        try {
          return { text: await this.endpoint(req.endpoint, 'llm').complete(req.messages, signal) };
        } catch (e) {
          return { error: e.message };
        }
      case 'tui.draw':
        return (await this.endpoint(req.endpoint, 'tui').draw(req.widget), {});
      case 'tui.nextEvent':
        return await this.endpoint(req.endpoint, 'tui').nextEvent(signal);
      default:
        return { error: `unknown operation ${op}` };
    }
  }

  async close() {
    for (const task of this.tasks.values()) task.abort.abort();
    this.tasks.clear();
    for (const ep of this.endpoints.values()) {
      if (ep.close) await ep.close();
    }
  }
}
