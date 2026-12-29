// Reading the body of a response as it arrives, one line of text at a time.
// Stopping early (leaving a `for await`) cancels the rest of the body.
export async function* linesOf(body) {
  const reader = body.getReader();
  const decoder = new TextDecoder('utf-8');   // a character can be split over two chunks
  let rest = '';
  try {
    for (;;) {
      const { done, value } = await reader.read();
      const lines = (rest + (done ? decoder.decode() : decoder.decode(value, { stream: true }))).split('\n');
      rest = done ? '' : lines.pop();
      for (const line of lines) yield line.replace(/\r$/, '');
      if (done) return;
    }
  } finally {
    reader.cancel().catch(() => {});
  }
}
