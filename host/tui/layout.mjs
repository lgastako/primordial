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

import { clusters, columns } from './width.mjs';

export function codePoints(s) {
  return Array.from(s);
}

// Text never controls the terminal: programs draw words, and some of those
// come from a model or the network. Every control character takes one column.
export function printable(s) {
  return s.replace(/\t/g, ' ').replace(/\p{Cc}/gu, '\ufffd');
}

// Break a logical line into pieces of at most `width` columns.
export function wrap(line, width) {
  const out = [];
  let piece = '';
  let used = 0;
  for (const c of clusters(line)) {
    // In a terminal one column wide, a wide character can only be hinted at.
    const { text, width: w } = c.width > width ? { text: '\ufffd', width: 1 } : c;
    if (used + w > width) {
      out.push(piece);
      piece = '';
      used = 0;
    }
    piece += text;
    used += w;
  }
  return [...out, piece];
}

// Cut or fill a line to exactly `width` columns.
function pad(s, width) {
  let out = '';
  let used = 0;
  for (const c of clusters(s)) {
    if (used + c.width > width) break;
    out += c.text;
    used += c.width;
  }
  return out + ' '.repeat(width - used);
}

// As much of the end of a line as fits in `width` columns.
function tail(s, width) {
  const cs = clusters(s);
  let start = cs.length;
  let used = 0;
  while (start > 0 && used + cs[start - 1].width <= width) used += cs[--start].width;
  return cs.slice(start).map((c) => c.text).join('');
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
        const prompt = printable(w.prompt ?? '');
        const shown = tail(printable(w.text ?? ''), Math.max(1, width - columns(prompt) - 1));
        const line = prompt + shown;
        cursor = { row: rows.length, col: Math.min(width - 1, columns(line)) };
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
