// A real terminal, driven with ANSI escape sequences directly: raw mode,
// the alternate screen, a diffing renderer and an input decoder. There is no
// dependency on a TUI library.

import { layout } from './layout.mjs';
import { KeyParser } from './keys.mjs';

const ESC = '\x1b';
const STYLE = { '': '\x1b[0m', inverse: '\x1b[7m', dim: '\x1b[2m' };

export function ansi(binding, io = {}) {
  const input = io.stdin ?? process.stdin;
  const out = io.stdout ?? process.stdout;
  if (!input.isTTY || !out.isTTY) {
    throw new Error('the terminal endpoint needs an interactive terminal; bind it as "headless" to run without one');
  }

  const parser = new KeyParser();
  const queue = [];
  let waiter = null;
  let previous = [];
  let closed = false;
  let waiting = false;
  let taken = null;   // { queue, waiter } while the kernel has the terminal

  const size = () => ({ width: out.columns || 80, height: out.rows || 24 });

  const push = (event) => {
    if (taken) {
      if (taken.waiter) {
        const w = taken.waiter;
        taken.waiter = null;
        w(event);
      } else {
        taken.queue.push(event);
      }
      // The program needs to know the new size too, later.
      if (event.type !== 'resize') return;
    }
    if (waiter) {
      const w = waiter;
      waiter = null;
      w(event);
    } else {
      queue.push(event);
    }
  };

  const restore = () => {
    if (closed) return;
    closed = true;
    out.write(`${ESC}[?2004l${ESC}[?25h${ESC}[0m${ESC}[?1049l`);
    input.setRawMode(false);
    input.pause();
  };

  const onData = (chunk) => {
    for (const event of parser.feed(chunk)) {
      // Ctrl-C always works: the kernel stops a program that is computing and
      // doesn't react, and one that isn't reading events (because of a stuck
      // request, say) is ended here.
      if (event.key === 'Ctrl-C' && !taken) {
        if (io.interrupt?.(() => push(event))) continue;
        if (!waiting) {
          restore();
          process.exit(130);
        }
      }
      push(event);
    }
  };

  input.setEncoding('utf8');
  input.setRawMode(true);
  input.resume();
  input.on('data', onData);
  out.on('resize', () => push({ type: 'resize', ...size() }));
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
    nextEvent(signal) {
      if (queue.length) return Promise.resolve(queue.shift());
      if (waiter) return Promise.reject(new Error('another request is already waiting for terminal events'));
      waiting = true;
      return new Promise((resolve, reject) => {
        const mine = (e) => { waiting = false; resolve(e); };
        waiter = mine;
        signal?.addEventListener('abort', () => {
          // It may have been answered already, and another be waiting now.
          if (waiter === mine) {
            waiter = null;
            waiting = false;
          }
          reject(new Error('cancelled'));
        }, { once: true });
      });
    },
    // Take the terminal away from the program for a while: it gets no keys
    // until the release, and must not be drawing.
    takeOver() {
      taken = { queue: [], waiter: null };
      return {
        size,
        draw: terminal.draw,
        next: () => (taken.queue.length
          ? Promise.resolve(taken.queue.shift())
          : new Promise((resolve) => { taken.waiter = resolve; })),
        release() { taken = null; },
      };
    },
    close() {
      restore();
    },
  };
  return terminal;
}
