// The parts of the host that also have to run in a browser: they, and everything
// they import, must not need Node.

import test from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';

const roots = ['kernel.mjs', 'bindings.mjs', 'evaluate.mjs', 'compiling.mjs', 'compile-thread.mjs', 'tui/layout.mjs', 'browser/page.mjs', 'browser/worker.mjs', 'browser/compile-worker.mjs'];

test('the kernel and what runs programs do not depend on Node', () => {
  const seen = new Set();
  const visit = (url) => {
    if (seen.has(url.href)) return;
    seen.add(url.href);
    const code = readFileSync(url, 'utf8').replace(/^\s*\/\/.*$/gm, '');
    assert.doesNotMatch(code, /\b(process|Buffer|require)\b\s*[.([]|\bimport\s*\(/, url.pathname);
    for (const [, name] of code.matchAll(/\b(?:from|import)\s+'([^']+)'/g)) {
      assert.match(name, /^\.\.?\//, `${url.pathname} imports ${name}`);
      visit(new URL(name, url));
    }
  };
  for (const root of roots) visit(new URL(`../${root}`, import.meta.url));
  assert.ok(seen.size > roots.length);
});
