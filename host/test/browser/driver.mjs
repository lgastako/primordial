// What driving Chromium (chromium.mjs) and Firefox (firefox.mjs) have in common.

// Connect to a browser: a function that sends it a command, with whatever else
// belongs in the message, and gives the result. Both protocols number their messages.
export async function connect(address) {
  const socket = new WebSocket(address);
  await new Promise((resolve, reject) => {
    socket.onopen = resolve;
    socket.onerror = () => reject(new Error('could not connect to the browser'));
  });
  const pending = new Map();
  let last = 0;
  socket.onmessage = ({ data }) => {
    const { id, result, error, message } = JSON.parse(data);
    const waiting = pending.get(id);
    pending.delete(id);
    // An error is an object in Chromium's protocol, and a name with a message in Firefox's.
    if (error) waiting?.reject(new Error(error.message ?? `${error}: ${message}`));
    else waiting?.resolve(result);
  };
  return (method, params = {}, more = {}) => new Promise((resolve, reject) => {
    pending.set(++last, { resolve, reject });
    socket.send(JSON.stringify({ id: last, method, params, ...more }));
  });
}

// A page, from what depends on the browser:
//   evaluate(expression)   its value, which has to be a string, number or boolean
//   key(name), type(text)  press keys
//   compose(started, text) what an input method does: show one text, then enter another
//   copy()                 press Ctrl-C with something selected
//   paste()                press Ctrl-V
//   fillClipboard(text)    all pages share the clipboard, so only one test can use it
//   drag(from, to)         with the mouse, from [x, y] to [x, y]
//   goTo(url), resize(width, height), screenshot()
export function pageWith(basics) {
  const { evaluate, key, type } = basics;
  // Everything on the page, one line per row.
  const text = () => evaluate('document.body.innerText');
  const page = {
    ...basics,
    text,
    // Wait until an expression is true.
    async holds(expression, ms = 20000) {
      const deadline = Date.now() + ms;
      while (!await evaluate(expression).catch(() => false)) {
        if (Date.now() > deadline) {
          throw new Error(`this was never true on the page: ${expression}\n--- it shows:\n${await text()}`);
        }
        await new Promise((r) => { setTimeout(r, 20); });
      }
    },
    // Wait until some text is on the page, and get all of it.
    async until(wanted) {
      await page.holds(`document.body.innerText.includes(${JSON.stringify(wanted)})`);
      return text();
    },
    async say(what, shows) {
      await type(what);
      await key('Enter');
      return page.until(shows);
    },
  };
  return page;
}

// Wait for a child process to print something.
export function firstMatch(child, stream, pattern) {
  return new Promise((resolve, reject) => {
    let seen = '';
    stream.on('data', (chunk) => {
      seen += chunk;
      const match = pattern.exec(seen);
      if (match) resolve(match[1]);
    });
    child.on('error', reject);
    child.on('exit', () => reject(new Error(`it ended without printing ${pattern}:\n${seen}`)));
  });
}
