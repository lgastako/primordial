// A deterministic model for tests and demos. It answers with the next of the
// binding's `replies` (cycling), or, with none, echoes the last message.
// `delayMs` makes it slow, and `fail` makes every request fail.
//
// A reply is a text, or a list of what happens one after the other: a text or
// { thinking: "..." } is a piece, { wait: 20 } a pause of that many milliseconds,
// and { error: "..." } a failure.
import { pause } from '../pause.mjs';

export function fake(binding) {
  let n = 0;
  return async function* reply(messages, signal) {
    if (binding.delayMs) await pause(binding.delayMs, signal);
    if (binding.fail) throw new Error(binding.fail);
    const next = binding.replies?.length
      ? binding.replies[n++ % binding.replies.length]
      : `echo: ${messages[messages.length - 1]?.content ?? ''}`;
    for (const part of [next].flat()) {
      if (typeof part === 'string') yield { text: part };
      else if (part.wait !== undefined) await pause(part.wait, signal);
      else if (part.error !== undefined) throw new Error(part.error);
      else yield { thinking: part.thinking };
    }
  };
}
