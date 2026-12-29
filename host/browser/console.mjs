// The console endpoint in a page: lines of text, and a field to type them in
// from the first time the program asks for one. Ctrl-D is the end of the input.

export function browserConsole(parent) {
  const element = document.createElement('div');
  element.className = 'console';
  const output = document.createElement('pre');
  const input = document.createElement('input');
  input.setAttribute('aria-label', 'Input for the program');
  element.append(output);
  parent.append(element);

  const lines = [];
  const waiting = [];
  let closed = false;
  const settle = () => {
    while (waiting.length && (lines.length || closed)) waiting.shift()(lines.shift() ?? null);
  };
  const print = (text) => {
    output.append(`${text}\n`);
    element.scrollTop = element.scrollHeight;
  };
  const end = () => {
    closed = true;
    input.remove();
    settle();
  };
  input.addEventListener('keydown', (event) => {
    if (event.isComposing) return;
    if (event.key === 'Enter') {
      print(input.value);
      lines.push(input.value);
      input.value = '';
      settle();
    } else if (event.key === 'd' && event.ctrlKey) {
      event.preventDefault();
      end();
    }
  });

  return {
    print,
    readLine() {
      if (!input.isConnected && !closed) {
        element.append(input);
        input.focus();
      }
      return new Promise((resolve) => {
        waiting.push(resolve);
        settle();
      });
    },
    close: end,
  };
}
