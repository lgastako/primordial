// What a running program is allowed to do, as unguessable tokens.
//
// The program holds tokens; what each one stands for is known only here. So a
// program can't make a capability up, or widen one it was given: inventing a
// Handle or Resolver value gets it a token that means nothing. Every running
// version of a program has its own grants, which are dropped along with it.

export class Grants {
  // `source` is that of the version, or null. It isn't a grant, but the compiler endpoint
  // wants to know what a change starts from.
  constructor(source = null) {
    this.source = source;
    this.entries = new Map();
    this.root = this.issue({ resolver: '*' });
  }

  issue(grant) {
    const token = crypto.randomUUID();
    this.entries.set(token, grant);
    return token;
  }

  // The name pattern a resolver token may resolve; null for nothing at all.
  pattern(token) {
    const grant = this.entries.get(token);
    if (!grant || grant.resolver === undefined) throw new Error('not a valid resolver');
    return grant.resolver;
  }

  // The endpoint name behind a handle token for the interface.
  handle(token, iface) {
    const grant = this.entries.get(token);
    if (!grant || grant.name === undefined) throw new Error('not a valid handle');
    if (grant.iface !== iface) throw new Error(`a handle for ${grant.iface}, not ${iface}`);
    return grant.name;
  }

  // The reply of a language model (reply.mjs) behind a stream token.
  reply(token) {
    const reply = this.entries.get(token)?.reply;
    if (!reply) throw new Error('not a valid stream');
    return reply;
  }

  // The version these belong to is gone, and with it whoever read its replies.
  close() {
    for (const { reply } of this.entries.values()) reply?.stop();
    this.entries.clear();
  }

  // A weaker resolver. Asking for more than the original allows gives one that
  // resolves nothing.
  narrow(token, inner) {
    const outer = this.pattern(token);
    return this.issue({ resolver: patternWithin(outer, inner) ? inner : null });
  }
}

// A name pattern is "*", a prefix followed by "*", or an exact name.
export function matchesName(pattern, name) {
  if (pattern === null) return false;
  return pattern.endsWith('*') ? name.startsWith(pattern.slice(0, -1)) : name === pattern;
}

// Whether every name the inner pattern matches is matched by the outer one.
export function patternWithin(outer, inner) {
  if (outer === null) return false;
  if (outer.endsWith('*')) {
    const prefix = inner.endsWith('*') ? inner.slice(0, -1) : inner;
    return prefix.startsWith(outer.slice(0, -1));
  }
  return inner === outer;
}
