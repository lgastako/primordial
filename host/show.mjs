// Print the value of the program's `main` (for programs whose main is a
// plain value): node host/show.mjs program.wasm
import { readFileSync } from 'node:fs';
import { Program } from './program.mjs';

let program = null;
try {
  program = await Program.load(readFileSync(process.argv[2]));
  console.log((await program.step({ show: true })).shown);
} catch (e) {
  console.error(e.message);
  process.exitCode = 1;
} finally {
  await program?.stop();
}
