// A deterministic model for tests and demos. It answers with the next of the
// binding's `replies` (cycling), or, with none, echoes the last message.
// `delayMs` makes it slow, and `fail` makes every request fail.
export function fake(binding) {
  let n = 0;
  return async (messages, signal) => {
    if (binding.delayMs) await sleep(binding.delayMs, signal);
    if (binding.fail) throw new Error(binding.fail);
    if (binding.replies?.length) return binding.replies[n++ % binding.replies.length];
    return `echo: ${messages[messages.length - 1]?.content ?? ''}`;
  };
}

function sleep(ms, signal) {
  return new Promise((resolve, reject) => {
    if (signal?.aborted) return reject(new Error('cancelled'));
    const timer = setTimeout(resolve, ms);
    signal?.addEventListener('abort', () => {
      clearTimeout(timer);
      reject(new Error('cancelled'));
    }, { once: true });
  });
}
