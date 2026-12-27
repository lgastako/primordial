// Print the value of the program's `main` (for programs whose main is a
// plain value): node host/show.mjs program.wasm
import { Runtime } from './wasm.mjs';

try {
  const rt = await Runtime.load(process.argv[2]);
  console.log(rt.show(rt.global('main')));
} catch (e) {
  console.error(e.message);
  process.exit(1);
}
