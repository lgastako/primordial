// Terminal endpoints. The program draws a widget tree and reads events; an
// implementation decides what a screen is. "ansi" drives a real terminal and
// "headless" records frames and plays a script.

import { ansi } from './ansi.mjs';
import { headless } from './headless.mjs';

const implementations = { ansi, headless };

export function createTui(binding, io) {
  const make = implementations[binding.implementation ?? 'ansi'];
  if (!make) throw new Error(`unknown terminal implementation ${binding.implementation}`);
  return make(binding, io);
}
