// Asking a person whether a new version of the program may run.
//
// This belongs to the kernel, not to the program, so that no change to the
// program can take the question away. It borrows a terminal, shows what would
// change, and wants a deliberate answer: the whole change must have been on
// the screen, and the key isn't one that is typed by accident.

import { wrap } from './tui/layout.mjs';

export async function approve(tui, before, after) {
  const screen = tui.takeOver();
  let top = 0;
  let seen = 0;
  try {
    for (;;) {
      const { width, height } = screen.size();
      const lines = describeChange(before, after).flatMap((l) => wrap(l, width));
      const room = Math.max(1, height - 3);
      const last = Math.max(0, lines.length - room);
      top = Math.min(Math.max(0, top), last);
      if (top <= seen) seen = Math.max(seen, top + room);
      const complete = seen >= lines.length;
      const shown = lines.slice(top, top + room);
      while (shown.length < room) shown.push('');
      screen.draw({
        type: 'column',
        children: [
          { type: 'status', text: 'The program wants to replace itself. The change:' },
          { type: 'lines', lines: shown },
          { type: 'rule' },
          { type: 'status', text: complete
            ? 'Ctrl-Y install   Esc refuse   Up/Down scroll'
            : `Down/Space for more (${Math.min(seen, lines.length)} of ${lines.length} lines)   Esc refuse` },
        ],
      });
      const event = await screen.next();
      if (event.type === 'closed') return false;
      if (event.type !== 'key') {
        // A new size wraps the lines differently, so start again.
        top = 0;
        seen = 0;
        continue;
      }
      switch (event.key) {
        case 'Ctrl-Y': if (complete) return true; break;
        case 'Escape': case 'Ctrl-C': return false;
        case 'Up': top -= 1; break;
        case 'Down': top += 1; break;
        case 'PageUp': top -= room; break;
        case 'PageDown': case ' ': top += room; break;
        default:
      }
    }
  } finally {
    screen.release();
  }
}

// The change as text: a line diff with some context, which includes the header of
// the module that each change is in (the compiler makes sure that headers start at the
// left margin), and anything invisible or
// able to reorder text spelled out. So are accents after the third on one character,
// because they take no room and a terminal may not show them.
export function describeChange(before, after) {
  const lines = diffLines((before ?? '').split('\n'), after.split('\n'));
  const near = lines.map(() => false);
  let header = -1;
  lines.forEach(([mark, text], i) => {
    if (mark !== '-' && /^module\s/.test(text)) header = i;
    if (mark === ' ') return;
    if (header >= 0) near[header] = true;
    for (let j = Math.max(0, i - 2); j <= Math.min(lines.length - 1, i + 2); j++) near[j] = true;
  });
  const out = [];
  lines.forEach(([mark, text], i) => {
    if (near[i]) out.push(`${mark} ${visible(text)}`);
    else if (i > 0 && near[i - 1]) out.push('  ...');
  });
  return out.length ? out : ['(no difference in the source)'];
}

export function visible(text) {
  return text.replace(/[\p{C}\p{Zl}\p{Zp}\p{Default_Ignorable_Code_Point}]|(?<=\p{M}{3})\p{M}/gu,
    (c) => `\\u{${c.codePointAt(0).toString(16)}}`);
}

// A longest-common-subsequence diff: [' ' | '-' | '+', line] in order.
export function diffLines(a, b) {
  let start = 0;
  while (start < a.length && start < b.length && a[start] === b[start]) start++;
  let endA = a.length;
  let endB = b.length;
  while (endA > start && endB > start && a[endA - 1] === b[endB - 1]) { endA--; endB--; }
  const [m, n] = [endA - start, endB - start];
  const middle = [];
  if (m * n > 25_000_000) {
    for (let i = start; i < endA; i++) middle.push(['-', a[i]]);
    for (let j = start; j < endB; j++) middle.push(['+', b[j]]);
  } else {
    const best = Array.from({ length: m + 1 }, () => new Uint32Array(n + 1));
    for (let i = m - 1; i >= 0; i--) {
      for (let j = n - 1; j >= 0; j--) {
        best[i][j] = a[start + i] === b[start + j]
          ? best[i + 1][j + 1] + 1 : Math.max(best[i + 1][j], best[i][j + 1]);
      }
    }
    let [i, j] = [0, 0];
    while (i < m || j < n) {
      if (i < m && j < n && a[start + i] === b[start + j]) { middle.push([' ', a[start + i]]); i++; j++; }
      else if (i < m && (j === n || best[i + 1][j] >= best[i][j + 1])) middle.push(['-', a[start + i++]]);
      else middle.push(['+', b[start + j++]]);
    }
  }
  return [
    ...a.slice(0, start).map((l) => [' ', l]),
    ...middle,
    ...a.slice(endA).map((l) => [' ', l]),
  ];
}
