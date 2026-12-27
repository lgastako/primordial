// A terminal with no device behind it: events come from a script and every
// drawn screen is recorded. Used by the tests and for running programs
// without a terminal.

import { layout, plain } from './layout.mjs';

// A script is a list of key names ("a", "Enter"), {text: "hello"} for a run
// of ordinary characters, or complete event objects.
export function scriptEvents(script = []) {
  return script.flatMap((item) => {
    if (typeof item === 'string') return [{ type: 'key', key: item }];
    if (item.text !== undefined) return Array.from(item.text).map((key) => ({ type: 'key', key }));
    return [item];
  });
}

export function headless(binding, io = {}) {
  const width = binding.width ?? 60;
  const height = binding.height ?? 14;
  const events = scriptEvents(binding.script);
  const frames = [];
  return {
    frames,
    draw(widget) {
      frames.push(plain(layout(widget, width, height)));
    },
    async nextEvent() {
      return events.length ? events.shift() : { type: 'closed' };
    },
    close() {
      const out = io.stdout ?? process.stdout;
      const shown = binding.printFrames === 'all' ? frames : frames.slice(-1);
      for (const f of shown) out.write(f.join('\n') + '\n' + (shown.length > 1 ? '=====\n' : ''));
    },
  };
}
