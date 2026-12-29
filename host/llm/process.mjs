// A language model behind a program in any language: the binding's `command` (a list: the
// program and its arguments), run without a shell in the directory of the bindings file.
//
// We talk to it in lines of JSON over its stdin and stdout; docs/providers.md describes
// that for whoever writes one. It is started by the first request and then kept, and
// started again by the next request if it has ended. What it writes to stderr goes to the log.
//
// A reply is only complete if the provider says so. So whatever else happens to it
// makes an error of the replies that are under way.

import { spawn } from 'node:child_process';

const PROTOCOL = 1;
const PATIENCE = 2000;            // ms, before each stronger way of ending it
const LONGEST_LINE = 16_000_000;  // characters

export function provider(binding, io = {}) {
  const { command } = binding;
  if (!Array.isArray(command) || command.length === 0 || command.some((c) => typeof c !== 'string') || command[0] === '') {
    throw new Error('a process provider needs a "command": a list with the program and its arguments');
  }
  let current = null;
  let closed = false;
  const running = new Set();   // also those that are being ended
  const start = () => {
    const started = new Provider(binding, io.log ?? (() => {}), () => {
      if (current === started) current = null;
    });
    running.add(started);
    started.gone.then(() => running.delete(started));
    return started;
  };
  const reply = (messages, signal) => {
    if (closed) throw new Error('the endpoint is closed');
    current ??= start();
    return current.request({ stream: { messages } }, signal);
  };
  reply.close = async () => {
    closed = true;
    await Promise.all([...running].map((p) => p.end()));
  };
  return reply;
}

class Provider {
  // `failed` is called as soon as it can't be used for another request.
  constructor({ command: [exe, ...args], directory, options = {} }, log, failed) {
    this.what = [exe, ...args].join(' ');
    this.log = log;
    this.failed = failed;
    this.failure = null;
    this.greeted = false;
    this.lastId = 0;
    this.open = new Map();   // id -> { lines, arrived, arrive }: what came for a request
    this.lastWords = '';
    this.child = spawn(exe, args, { cwd: directory, stdio: 'pipe' });
    this.gone = new Promise((resolve) => {
      // Without a process there is no "close". With one, something that it started may
      // keep the pipes open, so don't wait for that forever.
      const over = (why) => {
        this.fail(why ?? this.epitaph());
        process.off('exit', this.kill);
        resolve();
      };
      this.child.on('error', (e) => { if (this.child.pid === undefined) over(`could not start ${this.what}: ${e.message}`); });
      this.child.on('close', () => over());
      this.child.on('exit', () => setTimeout(over, 500).unref());
    });
    this.kill = () => this.child.kill('SIGKILL');
    process.on('exit', this.kill);
    this.child.stdin.on('error', () => {});   // it has ended, which we hear about anyway
    eachLine(this.child.stdout, (line) => this.receive(line));
    eachLine(this.child.stderr, (line) => {
      if (line.trim() === '') return;
      this.lastWords = line.trim();
      log(line);
    });
    this.child.stdout.on('end', () => this.end());
    this.send({ protocol: PROTOCOL, interface: 'llm', options });
  }

  send(message) {
    if (this.child.stdin.writable) this.child.stdin.write(`${JSON.stringify(message)}\n`);
  }

  receive(line) {
    if (this.failure !== null) return;
    let message = null;
    try {
      message = JSON.parse(line);
    } catch { /* not one of ours */ }
    if (!this.greeted) {
      if (message?.protocol === PROTOCOL) this.greeted = true;
      else if (typeof message?.protocol === 'number') this.reject(`speaks version ${message.protocol} of the protocol, not ${PROTOCOL}`);
      else this.reject('did not begin with the version of the protocol, but with', line);
      return;
    }
    const wrong = !Number.isInteger(message?.id) || message.id < 1 || message.id > this.lastId
      || ['text', 'thinking', 'error'].some((k) => message[k] !== undefined && typeof message[k] !== 'string');
    if (wrong) {
      this.reject('wrote something to stdout that is not part of the protocol:', line);
      return;
    }
    const request = this.open.get(message.id);   // none if it is over
    if (!request) return;
    request.lines.push(message);
    request.arrive();
  }

  // It doesn't do what it should, so nothing that it writes can be relied on.
  reject(what, line = null) {
    const quoted = line === null ? '' : ` ${JSON.stringify(line.length > 200 ? `${line.slice(0, 200)}...` : line)}`;
    this.fail(`${this.what} ${what}${quoted}`);
    this.end();
  }

  // Nothing more can come: end all replies under way.
  fail(why) {
    if (this.failure !== null) return;
    this.failure = why;
    this.failed();
    for (const request of this.open.values()) request.arrive();
  }

  epitaph() {
    const { exitCode, signalCode } = this.child;
    const how = signalCode !== null ? ` (${signalCode})` : exitCode !== null ? ` (exit code ${exitCode})` : '';
    return `${this.what} stopped${how}${this.lastWords === '' ? '' : `: ${this.lastWords}`}`;
  }

  // Ask one thing, and yield the pieces of the reply.
  async* request(message, signal) {
    const id = ++this.lastId;
    const request = { lines: [] };
    const nextArrival = () => {
      ({ promise: request.arrived, resolve: request.arrive } = Promise.withResolvers());
    };
    nextArrival();
    const stop = () => request.arrive();
    this.open.set(id, request);
    signal?.addEventListener('abort', stop, { once: true });
    let over = false;
    try {
      if (!signal?.aborted) this.send({ id, ...message });
      for (;;) {
        if (signal?.aborted) throw new Error('cancelled');
        for (const { thinking, text, error, end } of request.lines.splice(0)) {
          if (thinking) yield { thinking };
          if (text) yield { text };
          if (error !== undefined || end === true) over = true;
          if (error !== undefined) throw new Error(error);
          if (end === true) return;
        }
        if (this.failure !== null) throw new Error(this.failure);
        await request.arrived;
        nextArrival();
      }
    } finally {
      signal?.removeEventListener('abort', stop);
      this.open.delete(id);
      if (!over && this.failure === null) this.send({ id, cancel: true });
    }
  }

  // End it, gently at first.
  end() {
    this.ending ??= (async () => {
      const gone = async () => {
        let timer;
        const waited = new Promise((resolve) => { timer = setTimeout(resolve, PATIENCE, false); });
        const result = await Promise.race([this.gone.then(() => true), waited]);
        clearTimeout(timer);
        return result;
      };
      this.child.stdin.end();
      if (await gone()) return;
      this.child.kill('SIGTERM');
      if (await gone()) return;
      this.child.kill('SIGKILL');
      await gone();
    })();
    return this.ending;
  }
}

// Every complete line of a stream; what comes after the last one was cut off.
function eachLine(stream, use) {
  let rest = '';
  stream.setEncoding('utf8');
  stream.on('data', (chunk) => {
    const lines = chunk.split('\n');
    lines[0] = rest + lines[0];
    rest = lines.pop();
    for (const line of lines) use(line.replace(/\r$/, ''));
    if (rest.length > LONGEST_LINE) {
      use(rest);
      rest = '';
    }
  });
}
