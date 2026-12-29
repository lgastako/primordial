// A real terminal, driven with ANSI escape sequences directly: raw mode,
// the alternate screen, a diffing renderer and an input decoder. There is no
// dependency on a TUI library.

import { terminalEvents } from './events.mjs';
import { KeyParser } from './keys.mjs';
import { layout } from './layout.mjs';

const ESC = '\x1b';
const STYLE = { '': '\x1b[0m', inverse: '\x1b[7m', dim: '\x1b[2m' };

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
    out.write(`${ESC}[?2004l${ESC}[?25h${ESC}[0m${ESC}[?1049l`);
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
  out.write(`${ESC}[?1049h${ESC}[?2004h${ESC}[2J`);
  process.on('exit', restore);

  const terminal = {
    draw(widget) {
      const { width, height } = size();
      const { rows, cursor } = layout(widget, width, height);
      let buf = '';
      rows.forEach((row, i) => {
        const key = `${row.style}|${row.text}`;
        if (previous[i] !== key || previous.length !== rows.length) {
          buf += `${ESC}[${i + 1};1H${STYLE[row.style] ?? ''}${row.text}${STYLE['']}`;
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
