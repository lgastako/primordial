// Loading compiled modules and moving values across the WASM boundary.
//
// Values are opaque references on the JS side; the module exports accessors
// (see Primordial.Codegen.Wasm). Kinds: 0 integer, 1 string, 2 constructor,
// 3 closure. The language is lazy, so a value may be an unevaluated thunk; the
// accessors evaluate it first. That means any of them can run program code and
// trap, so they all go through `call`, which explains traps.

import fs from 'node:fs';

const decoder = new TextDecoder('utf-8');
const encoder = new TextEncoder();

export class Runtime {
  constructor(exports) {
    this.x = exports;
  }

  static async load(path) {
    return Runtime.fromBytes(fs.readFileSync(path));
  }

  static async fromBytes(bytes) {
    const { instance } = await WebAssembly.instantiate(bytes, {});
    const rt = new Runtime(instance.exports);
    try {
      rt.x.init();
    } catch (e) {
      throw rt.explain(e);
    }
    return rt;
  }

  // Turn a trap into an error that carries the program's own message.
  explain(e) {
    if (e instanceof WebAssembly.RuntimeError) {
      let msg = null;
      try {
        const v = this.x.last_error();
        if (v !== null && this.x.kind(v) === 1) msg = this.str(v);
      } catch (_) { /* no message recorded */ }
      return new Error(msg ? `runtime error: ${msg}` : `runtime error: ${e.message}`);
    }
    if (e instanceof RangeError && /call stack/.test(e.message)) {
      return new Error('runtime error: stack overflow (recursion too deep)');
    }
    return e;
  }

  call(f, ...args) {
    try {
      return f(...args);
    } catch (e) {
      throw this.explain(e);
    }
  }

  has(name) { return this.x['get_' + name] !== undefined; }

  global(name) {
    const g = this.x['get_' + name];
    if (!g) throw new Error(`the program has no top-level '${name}'`);
    return this.call(g);
  }

  apply(f, a) { return this.call(this.x.apply, f, a); }

  kind(v) { return this.call(this.x.kind, v); }
  int(v) { return this.call(this.x.int_val, v); }
  mkInt(n) { return this.x.int_new(BigInt(n)); }

  str(v) { return decoder.decode(this.bytes(v)); }

  bytes(v) {
    const n = this.call(this.x.str_len, v);
    const buf = new Uint8Array(n);
    for (let i = 0; i < n; i++) buf[i] = this.x.str_at(v, i);
    return buf;
  }

  mkStr(s) { return this.mkBytes(encoder.encode(s)); }

  mkBytes(bytes) {
    const v = this.x.str_new(bytes.length);
    for (let i = 0; i < bytes.length; i++) this.x.str_set(v, i, bytes[i]);
    return v;
  }

  tag(v) { return this.call(this.x.con_tag, v); }
  len(v) { return this.call(this.x.con_len, v); }
  field(v, i) { return this.call(this.x.con_field, v, i); }

  mkCon(tag, fields = []) {
    const c = this.x.con_new(tag, fields.length);
    fields.forEach((f, i) => this.x.con_set(c, i, f));
    return c;
  }

  // A generic, type-less rendering: integers, strings, and [tag, fields...].
  show(v) {
    switch (this.kind(v)) {
      case 0: return this.int(v).toString();
      case 1: return JSON.stringify(this.str(v));
      case 2: {
        const parts = [this.tag(v)];
        for (let i = 0; i < this.len(v); i++) parts.push(this.show(this.field(v, i)));
        return '[' + parts.join(',') + ']';
      }
      default: return '<function>';
    }
  }
}
