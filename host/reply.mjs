// The replies of language models, which arrive in pieces.
//
// An llm endpoint has one operation, stream(messages, signal). It returns an
// async iterable of pieces, { thinking: text } or { text }, that ends when the
// reply is complete and throws if it fails or was cut off.

// A reply on its way to a program. It is read as fast as it comes, whether or
// not the program is asking. It belongs to the version of the program that
// asked for it (grants.mjs), so it is stopped when that version is gone.
export class Reply {
  constructor(start) {
    this.abort = new AbortController();
    this.pieces = [];      // what has arrived and the program hasn't got yet
    this.ending = null;    // { end: true } or { error }, once there is nothing more to come
    this.watched = new WeakSet();   // the signals that stop it
    this.arrival();
    this.read(start);
  }

  // Set up `arrived`, the promise that something new has arrived.
  arrival() {
    ({ promise: this.arrived, resolve: this.arrive } = Promise.withResolvers());
  }

  async read(start) {
    try {
      for await (const piece of start(this.abort.signal)) {
        if (this.ending) return;
        this.add(piece);
        this.arrive();
      }
      this.finish({ end: true });
    } catch (e) {
      this.finish({ error: String(e?.message ?? e) });
    }
  }

  // Pieces of the same kind are joined, so a program that is slower than the
  // model gets fewer and longer ones.
  add(piece) {
    const kind = piece.thinking === undefined ? 'text' : 'thinking';
    const last = this.pieces.at(-1);
    if (last?.[kind] !== undefined) last[kind] += piece[kind];
    else this.pieces.push({ [kind]: piece[kind] });
  }

  finish(ending) {
    this.ending ??= ending;
    this.arrive();
  }

  stop() {
    this.finish({ error: 'cancelled' });
    this.abort.abort();
  }

  // Stop when the signal is aborted: no one is interested any more.
  stopWith(signal) {
    if (!signal || this.watched.has(signal)) return;
    this.watched.add(signal);
    if (signal.aborted) this.stop();
    signal.addEventListener('abort', () => this.stop(), { once: true });
  }

  // Everything that has arrived since the last time, as soon as there is
  // something: { pieces }, with `end` or `error` as well if that was all.
  async next(signal) {
    this.stopWith(signal);
    while (this.pieces.length === 0 && !this.ending) await this.arrived;
    if (!this.ending) this.arrival();
    return { pieces: this.pieces.splice(0), ...this.ending };
  }
}

// The text of a reply, once it is complete.
export async function wholeText(pieces) {
  let all = '';
  for await (const { text = '' } of pieces) all += text;
  return all;
}
