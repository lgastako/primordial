// The binding layer: which real resource stands behind each endpoint name.
//
// A bindings file is JSON mapping logical names to descriptions:
//
//   { "Chat":     { "interface": "llm", "provider": "ollama",
//                   "baseUrl": "http://localhost:11434", "model": "llama3.2" },
//     "Terminal": { "interface": "tui" } }
//
// The program never sees any of this, only the names.

import { approve } from './approve.mjs';
import { fitted } from './boundary.mjs';
import { matchesName } from './grants.mjs';
import { Reply, wholeText } from './reply.mjs';
import { memoryStore } from './store.mjs';
import { Versions } from './versions.mjs';

// How many lines of the log of an endpoint are held back while a terminal is drawn on.
const KEPT_LINES = 100;

// The directory that versions of the program are kept in, if a "self" binding
// names one with "versions". There is one program, so there can be only one.
function versionsDir(bindings) {
  const dirs = Object.values(bindings)
    .filter((b) => b.interface === 'self' && b.versions !== undefined)
    .map((b) => b.versions);
  if (dirs.some((d) => typeof d !== 'string' || d === '')) {
    throw new Error('"versions" in a self binding must be the name of a directory');
  }
  if (new Set(dirs).size > 1) throw new Error('the self bindings name different directories for "versions"');
  return dirs[0] ?? null;
}

// The program itself. The kernel handles its requests (kernel.mjs); all there is
// here is who has to agree to a new version. That has to be stated, so that
// doing without is a decision and not an oversight.
function createSelf(binding) {
  const { approve } = binding;
  if (approve !== false && typeof approve !== 'string') {
    throw new Error('the binding must say who approves changes: '
      + '"approve" is the name of a terminal endpoint to ask on, or false for nobody');
  }
  const { trialTimeoutMs = 10000 } = binding;
  if (!(trialTimeoutMs > 0)) throw new Error('"trialTimeoutMs" must be a positive number');
  return { approve, trialTimeoutMs };
}

// Every request comes with the grants of the program version that made it
// (grants.mjs): a name can only be reached through a resolver that allows it,
// and an endpoint only through a handle that resolving gave out.
//
// What depends on where the host runs is in the platform (node.mjs):
//   makers              interface -> (binding, io) => endpoint; "self" is made here
//   openStore(dir)      the store (store.mjs) for the versions kept in a directory
//   startThread         see program.mjs
//   recompile(source)   an artifact, for a stored version that no longer fits the host
//   log(message)        for whoever runs the host
export class Host {
  constructor(bindings, platform, io = {}) {
    this.bindings = bindings;
    this.platform = platform;
    this.makers = { ...platform.makers, self: createSelf };
    // An endpoint that reads the keyboard calls `interrupt` on Ctrl-C, with a
    // function that passes the key on to the program. While the program computes
    // the kernel takes charge of that (kernel.mjs); otherwise this is false.
    this.interrupt = null;
    this.io = {
      ...io,
      interrupt: (deliver) => {
        if (!this.interrupt) return false;
        this.interrupt(deliver);
        return true;
      },
    };
    this.endpoints = new Map();
    this.write = io.log ?? platform.log;
    this.held = [];
    this.tasks = new Map();
    this.versionsDir = versionsDir(bindings);   // null: they are only kept in memory
    this.versions = new Versions(this.versionsDir === null ? memoryStore() : platform.openStore(this.versionsDir),
      (artifact) => fitted(artifact, platform.recompile));
    this.trial = null;
  }

  // Messages for whoever runs the host. They would garble a terminal that a
  // program is drawing on, so they wait until it is closed.
  // Of what an endpoint has to say (`from`) only the last lines are kept.
  log(msg, from = null) {
    const drawing = [...this.endpoints.keys()].some((n) => this.bindings[n].interface === 'tui');
    if (!drawing) {
      this.write(msg);
      return;
    }
    this.held.push({ msg, from });
    if (from !== null && this.held.filter((h) => h.from === from).length > KEPT_LINES) {
      this.held.splice(this.held.findIndex((h) => h.from === from), 1);
    }
  }

  // Whether the new version may replace the old one, for a "self" endpoint.
  async approves(name, before, after) {
    const { approve: terminal } = this.endpoint(name, 'self');
    return terminal === false || approve(this.endpoint(terminal, 'tui'), before, after);
  }

  // How long a new version may compute without a pause while it is on trial.
  trialLimit(name) {
    return this.endpoint(name, 'self').trialTimeoutMs;
  }

  // Tasks: a request started in the background. The program spawns one,
  // goes on, and later waits for whichever of several finishes first, or
  // cancels one. Waiting consumes the task that finished; the others keep
  // running, so no event or reply is ever dropped by losing a race. Tasks
  // belong to the host, so they outlive the version that started them.
  //
  // A fork is a task as well, but what runs is a computation of the program, which
  // the kernel drives (kernel.mjs). It does not outlive its version.
  //
  // `parent` is the computation that started a task: a fork, or "main". Cancelling a
  // fork cancels what it started, too. Whoever collects its result takes that over.
  spawn(grants, op, req, parent = 'main') {
    if (typeof op !== 'string' || op.startsWith('task.') || op.startsWith('self.')) {
      return { error: `cannot run ${op} as a task` };
    }
    const task = { id: crypto.randomUUID(), parent, abort: new AbortController(), settled: false, value: null };
    task.promise = this.handle(grants, op, req, task.abort.signal)
      .catch((e) => ({ error: String(e && e.message ? e.message : e) }))
      .then((value) => {
        task.settled = true;
        task.value = value ?? null;
        return task;
      });
    this.tasks.set(task.id, task);
    return { id: task.id };
  }

  // A task for a new fork. The kernel calls `finish` when the fork is done; its
  // result stays in the program's thread. Cancelling it aborts its signal.
  fork(parent) {
    const task = { id: crypto.randomUUID(), parent, fork: true, abort: new AbortController(), settled: false };
    const { promise, resolve } = Promise.withResolvers();
    task.promise = promise;
    task.finish = () => {
      task.settled = true;
      resolve(task);
    };
    this.tasks.set(task.id, task);
    return task;
  }

  // The first of the listed tasks to finish (the earliest in the list when
  // several already have), as its position in the list and its response, or for a
  // fork its id. `by` is the computation that waits, and the signal cancels that.
  async awaitAny(ids, by = 'main', signal = null) {
    // The version on trial has a map of its own, so a fork of the old version that
    // is still waiting goes on using the old one.
    const known = this.tasks;
    const tasks = (ids ?? []).map((id) => known.get(id));
    const missing = { error: 'waiting for a task that does not exist (or was already consumed)' };
    if (tasks.length === 0 || tasks.some((t) => !t)) return missing;
    const done = tasks.find((t) => t.settled) ?? await Promise.race(tasks.map((t) => t.promise));
    if (signal?.aborted) return { error: 'cancelled' };
    if (!known.delete(done.id)) return missing;   // another computation waited for it, too
    for (const task of known.values()) if (task.parent === done.id) task.parent = by;
    const index = tasks.indexOf(done);
    return done.fork ? { index, fork: done.id } : { index, response: done.value };
  }

  cancel(id) {
    for (const task of withStarted(this.tasks, id)) {
      this.tasks.delete(task.id);
      // One that was running before a trial is needed again if it fails.
      if (this.trial?.tasks.has(task.id)) this.trial.cancelled.push(task);
      else task.abort.abort();
    }
    return {};
  }

  // Whether some of these strings is the id of a fork.
  namesFork(strings) {
    for (const s of strings) if (this.tasks.get(s)?.fork) return true;
    return false;
  }

  // While a new version is on trial, it has its own list of tasks, so that rolling
  // back can return the ones it consumed or cancelled. Forks belong to the old one.
  beginTrial() {
    this.trial = { tasks: this.tasks, cancelled: [] };
    this.tasks = new Map([...this.tasks].filter(([, task]) => !task.fork));
  }

  // The forks of the old version end with it, and so does what they started.
  commitTrial() {
    const { tasks, cancelled } = this.trial;
    this.trial = null;
    for (const task of cancelled) task.abort.abort();
    for (const { id } of [...tasks.values()].filter((t) => t.fork)) {
      for (const task of withStarted(tasks, id)) {
        this.tasks.delete(task.id);
        task.abort.abort();
      }
    }
  }

  rollBackTrial() {
    const { tasks } = this.trial;
    this.trial = null;
    for (const task of this.tasks.values()) if (!tasks.has(task.id)) task.abort.abort();
    this.tasks = tasks;
  }

  // The endpoint bound to a name, if it has the interface.
  endpoint(name, iface) {
    const binding = Object.hasOwn(this.bindings, name) ? this.bindings[name] : null;
    if (!binding) throw new Error(`no endpoint named ${name} is bound`);
    if (binding.interface !== iface) {
      throw new Error(`${name} is bound as ${binding.interface}, not ${iface}`);
    }
    if (!this.endpoints.has(name)) {
      const make = Object.hasOwn(this.makers, iface) ? this.makers[iface] : null;
      if (!make) throw new Error(`unknown interface ${iface}`);
      this.endpoints.set(name, make(binding, { ...this.io, log: (msg) => this.log(`${name}: ${msg}`, name) }));
    }
    return this.endpoints.get(name);
  }

  resolve(grants, { resolver, name, interface: iface }) {
    if (!matchesName(grants.pattern(resolver), name)) {
      return { error: `access to ${name} is not allowed here` };
    }
    try {
      // It will be needed soon, so it can get ready meanwhile.
      this.endpoint(name, iface).prepare?.();
      return { handle: grants.issue({ name, iface }) };
    } catch (e) {
      this.log(`primordial: cannot resolve ${iface} endpoint ${name}: ${e.message}`);
      return { error: e.message };
    }
  }

  // `of` is the computation that makes the request.
  async handle(grants, op, req, signal, of = 'main') {
    const open = (iface) => this.endpoint(grants.handle(req.endpoint, iface), iface);
    switch (op) {
      case 'resolve':
        return this.resolve(grants, req);
      case 'narrow':
        return { resolver: grants.narrow(req.resolver, req.pattern) };
      case 'console.print':
        return (await open('console').print(req.text), {});
      case 'console.readLine': {
        const line = await open('console').readLine();
        return line === null ? {} : { line };
      }
      case 'task.spawn':
        return this.spawn(grants, req.op, req.request, of);
      case 'task.await':
        return await this.awaitAny(req.ids, of, signal);
      case 'task.cancel':
        return this.cancel(req.id);
      case 'llm.complete':
        return { text: await wholeText(open('llm').stream(req.messages, signal)) };
      // A reply that is read while it is being written: starting it returns at
      // once, and asking for what is next waits until something has arrived.
      // Cancelling a task that waits for it stops it.
      case 'llm.stream': {
        const llm = open('llm');
        const reply = new Reply((given) => llm.stream(req.messages, given));
        reply.stopWith(signal);
        return { stream: grants.issue({ reply }) };
      }
      case 'llm.next':
        return await grants.reply(req.stream).next(signal);
      case 'compiler.compile': {
        const artifact = await open('compiler').compile(req.source, signal, grants.source);
        this.versions.offer(artifact);
        return { artifact: artifact.hash };
      }
      case 'tui.draw':
        return (await open('tui').draw(req.widget), {});
      case 'tui.nextEvent':
        return await open('tui').nextEvent(signal);
      default:
        return { error: `unknown operation ${op}` };
    }
  }

  async close() {
    const tasks = [...this.tasks.values(), ...(this.trial?.tasks.values() ?? [])];
    for (const task of tasks) task.abort.abort();
    this.tasks.clear();
    this.trial = null;
    for (const ep of this.endpoints.values()) {
      if (ep.close) await ep.close();
    }
    for (const { msg } of this.held.splice(0)) this.write(msg);
  }
}

// A task, if there is one with the id, and all those that it started, directly or not.
function withStarted(tasks, id) {
  if (!tasks.has(id)) return [];
  const found = [tasks.get(id)];
  for (const { id: parent } of found) {   // grows meanwhile
    for (const task of tasks.values()) if (task.parent === parent) found.push(task);
  }
  return found;
}
