// Laying a widget tree out on a character grid. This is the part of the TUI
// that doesn't depend on any device, so the headless and the ANSI terminal
// implementations share it.
//
// Widgets (mirroring the prelude's Widget type, as the program sends them):
//   { type: 'lines', lines: [Line] }       a pane showing the tail of its lines; a
//                                          line is a String or { text, style: 'dim' }
//   { type: 'input', prompt, text }        one line, with the cursor at the end
//   { type: 'rule' }                       a horizontal line
//   { type: 'status', text }               one highlighted line
//   { type: 'column', children: [...] }    top to bottom; panes share the rest
//
// The result is `rows` rows of exactly `width` columns, each with a style
// ('' | 'inverse' | 'dim'), and the cursor position if there is one.

export function codePoints(s) {
  return Array.from(s);
}

// Text never controls the terminal: programs draw words, and some of those
// come from a model or the network. Every control character takes one column.
export function printable(s) {
  return s.replace(/\t/g, ' ').replace(/\p{Cc}/gu, '\ufffd');
}

// Break a logical line into pieces of at most `width` code points.
export function wrap(line, width) {
  const cps = codePoints(line);
  if (cps.length === 0) return [''];
  const out = [];
  for (let i = 0; i < cps.length; i += width) out.push(cps.slice(i, i + width).join(''));
  return out;
}

function pad(s, width) {
  const n = codePoints(s).length;
  return n >= width ? codePoints(s).slice(0, width).join('') : s + ' '.repeat(width - n);
}

// How many rows a widget needs regardless of the space available, and
// whether it takes the rest.
function measure(w) {
  switch (w.type) {
    case 'lines': return { fixed: 0, flex: 1 };
    case 'column': {
      let fixed = 0, flex = 0;
      for (const c of w.children) {
        const m = measure(c);
        fixed += m.fixed;
        flex += m.flex;
      }
      return { fixed, flex };
    }
    default: return { fixed: 1, flex: 0 };
  }
}

export function layout(widget, width, height) {
  const rows = [];
  let cursor = null;
  const emit = (text, style = '') => rows.push({ text: pad(printable(text), width), style });

  const draw = (w, h) => {
    switch (w.type) {
      case 'lines': {
        const visual = (w.lines ?? []).flatMap((l) => {
          const { text, style } = typeof l === 'object' && l !== null ? l : { text: l };
          return String(text).split('\n').flatMap((p) => wrap(p, width))
            .map((piece) => ({ piece, style: style === 'dim' ? 'dim' : '' }));
        });
        const shown = visual.slice(Math.max(0, visual.length - h));
        for (let i = 0; i < h - shown.length; i++) emit('');
        shown.forEach(({ piece, style }) => emit(piece, style));
        break;
      }
      case 'input': {
        const prompt = codePoints(w.prompt ?? '');
        const text = codePoints(w.text ?? '');
        const room = Math.max(1, width - prompt.length - 1);
        const shown = text.length > room ? text.slice(text.length - room) : text;
        const line = prompt.join('') + shown.join('');
        cursor = { row: rows.length, col: Math.min(width - 1, prompt.length + shown.length) };
        emit(line);
        break;
      }
      case 'rule': emit('\u2500'.repeat(width), 'dim'); break;
      case 'status': emit(` ${w.text ?? ''}`, 'inverse'); break;
      case 'column': {
        const { fixed, flex } = measure(w);
        let spare = Math.max(0, h - fixed);
        let flexLeft = flex;
        for (const c of w.children) {
          const m = measure(c);
          let ch = m.fixed;
          if (m.flex > 0) {
            const share = Math.floor(spare / flexLeft);
            ch += share * m.flex;
            spare -= share * m.flex;
            flexLeft -= m.flex;
          }
          draw(c, ch);
        }
        break;
      }
      default:
        for (let i = 0; i < h; i++) emit('');
    }
  };

  draw(widget, height);
  // Fit exactly: drop extra rows from the top, or add empty ones at the bottom.
  while (rows.length > height) {
    rows.shift();
    if (cursor) cursor.row -= 1;
  }
  while (rows.length < height) emit('');
  if (cursor && cursor.row < 0) cursor = null;
  return { rows, cursor };
}

export function plain({ rows }) {
  return rows.map((r) => r.text.replace(/\s+$/, ''));
}
