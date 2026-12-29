// A real terminal, driven with ANSI escape sequences directly: raw mode,
// the alternate screen, a diffing renderer and an input decoder. There is no
// dependency on a TUI library.

import { terminalEvents } from './events.mjs';
import { KeyParser } from './keys.mjs';
import { layout } from './layout.mjs';
import { clusters } from './width.mjs';

const ESC = '\x1b';
const STYLE = { '': '\x1b[0m', inverse: '\x1b[7m', dim: '\x1b[2m' };

// A row of text at a line of the screen. After every character that isn't ASCII the cursor
// is put where the next one belongs, so that a terminal that gives it another width than
// we do can't push the rest out of sight, which the approval screen depends on.
function drawRow(text, line) {
  const at = (col) => `${ESC}[${line};${col}H`;
  let out = at(1);
  let col = 1;
  for (const c of clusters(text)) {
    out += c.text;
    col += c.width;
    if (!/^[ -~]$/.test(c.text)) out += at(col);
  }
  return out;
}

export function ansi(binding, io = {}) {
  const input = io.stdin ?? process.stdin;
  const out = io.stdout ?? process.stdout;
  if (!input.isTTY || !out.isTTY) {
    throw new Error('the terminal endpoint needs an interactive terminal; bind it as "headless" to run without one');
  }

  const parser = new KeyParser();
  let previous = [];
  let closed = false;

  const size = () => ({ width: out.columns || 80, height: out.rows || 24 });

  const restore = () => {
    if (closed) return;
    closed = true;
    out.write(`${ESC}[?2004l${ESC}[?7h${ESC}[?25h${ESC}[0m${ESC}[?1049l`);
    input.setRawMode(false);
    input.pause();
  };

  const events = terminalEvents({
    interrupt: io.interrupt,
    quit() {
      restore();
      process.exit(130);
    },
  });

  const onData = (chunk) => {
    for (const event of parser.feed(chunk)) events.push(event);
  };

  input.setEncoding('utf8');
  input.setRawMode(true);
  input.resume();
  input.on('data', onData);
  out.on('resize', () => events.push({ type: 'resize', ...size() }));
  // Without automatic line breaks (7), a row that is too long can't get into the next one.
  out.write(`${ESC}[?1049h${ESC}[?2004h${ESC}[?7l${ESC}[2J`);
  process.on('exit', restore);

  const terminal = {
    draw(widget) {
      const { width, height } = size();
      const { rows, cursor } = layout(widget, width, height);
      let buf = '';
      rows.forEach((row, i) => {
        const key = `${row.style}|${row.text}`;
        if (previous[i] !== key || previous.length !== rows.length) {
          buf += `${STYLE[row.style] ?? ''}${drawRow(row.text, i + 1)}${STYLE['']}`;
        }
      });
      previous = rows.map((r) => `${r.style}|${r.text}`);
      buf += cursor ? `${ESC}[${cursor.row + 1};${cursor.col + 1}H${ESC}[?25h` : `${ESC}[?25l`;
      out.write(buf);
    },
    nextEvent: events.nextEvent,
    takeOver: () => events.takeOver({ size, draw: terminal.draw }),
    close() {
      restore();
    },
  };
  return terminal;
}
