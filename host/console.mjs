// The console endpoint: lines of text in and out.

import readline from 'node:readline';

export function createConsole(binding, io) {
  const out = io.stdout ?? process.stdout;
  let rl = null;
  let lines = null;
  const ensureInput = () => {
    if (rl) return;
    rl = readline.createInterface({ input: io.stdin ?? process.stdin });
    lines = [];
    rl.on('line', (l) => { lines.push(l); wake(); });
    rl.on('close', () => { closed = true; wake(); });
  };
  let closed = false;
  let waiter = null;
  const wake = () => { if (waiter) { const w = waiter; waiter = null; w(); } };
  return {
    print(text) { out.write(text + '\n'); },
    async readLine() {
      ensureInput();
      while (lines.length === 0 && !closed) await new Promise((r) => { waiter = r; });
      return lines.length ? lines.shift() : null;
    },
    close() { if (rl) rl.close(); },
  };
}
