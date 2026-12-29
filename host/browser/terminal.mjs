// The terminal endpoint in a page. The rows of layout.mjs become elements that
// hold text and nothing else, so what a program draws is never taken for HTML.

import { terminalEvents } from '../tui/events.mjs';
import { plainKey } from '../tui/keys.mjs';
import { codePoints, layout } from '../tui/layout.mjs';
import { clusters } from '../tui/width.mjs';
import { keyName } from './keys.mjs';

// Split a row into runs of plain ASCII and single other characters. Those get a cell of
// exactly the columns that the layout counts for them, because fonts disagree about
// their widths. So a row is always as wide as it says and nothing in it can be pushed out
// of sight or change places, which the approval screen depends on.
export function pieces(text) {
  return cells(clusters(text));
}

function cells(cs) {
  const out = [];
  for (const c of cs) {
    if (!/^[ -~]$/.test(c.text)) out.push({ text: c.text, style: cellStyle(c) });
    else if (out.length && out.at(-1).style === '') out.at(-1).text += c.text;
    else out.push({ text: c.text, style: '' });
  }
  return out;
}

const cellStyle = ({ width }) => (width === 2 ? 'cell wide' : 'cell');

// The same for a row with the cursor in it, at a column.
export function piecesAround(text, col) {
  const cs = clusters(text);
  let i = 0;
  for (let end = 0; i < cs.length; i++) {
    end += cs[i].width;
    if (end > col) break;
  }
  const under = cs[i] ?? { text: ' ', width: 1 };
  return [
    ...cells(cs.slice(0, i)),
    { text: under.text, style: `${cellStyle(under)} cursor` },
    ...cells(cs.slice(i + 1)),
  ];
}

export function browserTerminal(parent, { interrupt, quit }) {
  const mac = /Mac|iPhone|iPad/.test(navigator.platform);
  const events = terminalEvents({ interrupt, quit });
  const typed = (text) => {
    for (const c of codePoints(text)) events.push({ type: 'key', key: c });
  };

  const make = (tag, className) => Object.assign(document.createElement(tag), { className });
  const element = make('div', 'terminal');
  const grid = make('div', 'grid');
  const probe = make('span', 'probe');
  probe.textContent = 'M'.repeat(100);
  const input = make('textarea', '');
  input.setAttribute('aria-label', 'Terminal input');
  input.autocapitalize = 'off';
  input.autocomplete = 'off';
  input.spellcheck = false;
  element.append(grid, probe, input);
  parent.append(element);

  let cell = null;   // the size of a character
  let size = null;   // the size of the terminal in characters
  const measure = () => {
    const { width, height } = probe.getBoundingClientRect();
    cell = { width: width / 100, height };
    element.style.setProperty('--cell', `${cell.width}px`);
    size = {
      width: Math.max(1, Math.floor(element.clientWidth / cell.width)),
      height: Math.max(1, Math.floor(element.clientHeight / cell.height)),
    };
  };
  measure();
  const resized = new ResizeObserver(() => {
    const before = size;
    measure();
    if (size.width !== before.width || size.height !== before.height) events.push({ type: 'resize', ...size });
  });
  resized.observe(element);
  resized.observe(probe);   // it changes with the font

  const listening = new AbortController();
  const on = (target, type, act) => target.addEventListener(type, act, { signal: listening.signal });

  on(document, 'keydown', (event) => {
    const key = keyName(event, mac);
    if (key === 'Ctrl-C' && !mac && !getSelection().isCollapsed) {
      // This copies. Pressed again, it is the program's.
      setTimeout(() => getSelection().removeAllRanges());
      return;
    }
    if (key !== null) {
      event.preventDefault();
      events.push({ type: 'key', key });
    } else if (!event.ctrlKey && !event.metaKey && event.key !== 'Tab' && event.key !== 'Shift') {
      input.focus();
    }
  });
  const flush = (event) => {
    if (event.isComposing) return;
    const text = input.value;
    input.value = '';
    for (const c of codePoints(text)) events.push({ type: 'key', key: plainKey(c) });
  };
  on(input, 'input', flush);
  on(input, 'compositionend', flush);
  on(document, 'paste', (event) => {
    event.preventDefault();
    // Without line breaks, so that a paste can't submit anything.
    typed(event.clipboardData.getData('text/plain').replace(/[\r\n]/g, ' '));
  });
  on(document, 'mouseup', () => {
    if (getSelection().isCollapsed) input.focus();
  });
  on(window, 'focus', () => input.focus());
  input.focus();

  let drawn = [];   // what each row shows, to change only those that differ
  const draw = (widget) => {
    const { rows, cursor } = layout(widget, size.width, size.height);
    while (grid.children.length > rows.length) grid.lastChild.remove();
    drawn.length = grid.children.length;
    rows.forEach(({ text, style }, i) => {
      const col = cursor?.row === i ? cursor.col : null;
      const key = `${style}|${col}|${text}`;
      if (drawn[i] === key) return;
      drawn[i] = key;
      const row = make('div', `row ${style}`);
      row.append(...(col === null ? pieces(text) : piecesAround(text, col)).map((piece) => {
        if (piece.style === '') return piece.text;
        const span = make('span', piece.style);
        span.textContent = piece.text;
        return span;
      }));
      if (grid.children[i]) grid.children[i].replaceWith(row);
      else grid.append(row);
    });
    if (cursor) {
      input.style.left = `${cursor.col * cell.width}px`;
      input.style.top = `${cursor.row * cell.height}px`;
    }
  };

  return {
    draw,
    nextEvent: events.nextEvent,
    takeOver: () => events.takeOver({ size: () => size, draw }),
    // What was drawn last stays on the page.
    close() {
      listening.abort();
      resized.disconnect();
      input.remove();
    },
  };
}
