// Print the value of the program's `main` (for programs whose main is a
// plain value): node host/show.mjs program.wasm [stack size in MB]
import { readFileSync } from 'node:fs';
import { Program } from './program.mjs';
import { startThread } from './thread.mjs';

let program = null;
try {
  const [wasm, stackMb] = process.argv.slice(2);
  program = await Program.load(
    (bytes, on) => startThread(bytes, on, stackMb && Number(stackMb)), readFileSync(wasm));
  console.log((await program.step({ show: true })).shown);
} catch (e) {
  console.error(e.message);
  process.exitCode = 1;
} finally {
  await program?.stop();
}
