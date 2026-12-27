// Decoding terminal input into key events.
//
// Printable characters are their own name; everything else is a name such as
// "Enter", "Backspace", "Up", "Ctrl-C" or "Alt-x". Pasted text (bracketed
// paste) arrives as ordinary characters, with newlines turned into spaces so
// that a paste can't submit anything.

const CSI_KEYS = {
  A: 'Up', B: 'Down', C: 'Right', D: 'Left', H: 'Home', F: 'End',
};
const TILDE_KEYS = {
  1: 'Home', 2: 'Insert', 3: 'Delete', 4: 'End', 5: 'PageUp', 6: 'PageDown', 7: 'Home', 8: 'End',
};

export class KeyParser {
  constructor() {
    this.pasting = false;
    this.pending = '';
  }

  // Feed decoded text, get the events it completes.
  feed(text) {
    const out = [];
    const s = this.pending + text;
    this.pending = '';
    const cps = Array.from(s);
    let i = 0;
    while (i < cps.length) {
      const c = cps[i];
      if (c === '\x1b') {
        const rest = cps.slice(i + 1);
        if (rest.length === 0) {
          // A lone escape at the end of the input: the key itself.
          out.push({ type: 'key', key: 'Escape' });
          i += 1;
          continue;
        }
        const [kind, len, key] = this.escape(rest);
        if (kind === 'incomplete') {
          this.pending = cps.slice(i).join('');
          return out;
        }
        i += 1 + len;
        if (kind === 'paste-start') this.pasting = true;
        else if (kind === 'paste-end') this.pasting = false;
        else if (key) out.push({ type: 'key', key });
        continue;
      }
      i += 1;
      if (this.pasting) {
        out.push({ type: 'key', key: c === '\r' || c === '\n' ? ' ' : c });
        continue;
      }
      out.push({ type: 'key', key: plainKey(c) });
    }
    return out;
  }

  // Parse what follows an ESC: [kind, number of characters used, key name].
  escape(rest) {
    const [a, ...more] = rest;
    if (a === '[') {
      let j = 0;
      while (j < more.length && /[0-9;]/.test(more[j])) j++;
      if (j >= more.length) return ['incomplete', 0, null];
      const params = more.slice(0, j).join('');
      const final = more[j];
      const used = 1 + j + 1;
      if (final === '~') {
        if (params === '200') return ['paste-start', used, null];
        if (params === '201') return ['paste-end', used, null];
        return ['key', used, TILDE_KEYS[params.split(';')[0]] ?? null];
      }
      return ['key', used, CSI_KEYS[final] ?? null];
    }
    if (a === 'O') {
      if (more.length === 0) return ['incomplete', 0, null];
      return ['key', 2, CSI_KEYS[more[0]] ?? null];
    }
    return ['key', 1, `Alt-${plainKey(a)}`];
  }
}

export function plainKey(c) {
  const code = c.codePointAt(0);
  if (c === '\r' || c === '\n') return 'Enter';
  if (c === '\x7f' || c === '\b') return 'Backspace';
  if (c === '\t') return 'Tab';
  if (code >= 1 && code <= 26) return `Ctrl-${String.fromCharCode(64 + code)}`;
  return c;
}
