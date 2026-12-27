// A deterministic model for tests and demos. It answers with the next of the
// binding's `replies` (cycling), or, with none, echoes the last message.
export function fake(binding) {
  let n = 0;
  return async (messages) => {
    if (binding.fail) throw new Error(binding.fail);
    if (binding.replies?.length) return binding.replies[n++ % binding.replies.length];
    return `echo: ${messages[messages.length - 1]?.content ?? ''}`;
  };
}
