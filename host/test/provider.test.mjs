// Providers that are programs of their own (llm/process.mjs), written in JavaScript here.
import { test } from 'node:test';
import assert from 'node:assert/strict';
import { existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as sleep } from 'node:timers/promises';
import { nodeHost } from '../node.mjs';
import { createLlm } from '../llm/index.mjs';

const HELLO = 'send({ protocol: 1 });';

// An endpoint whose provider runs some code when it starts and for each message.
function providing(t, atStart, onMessage = '', more = {}) {
  const dir = mkdtempSync(join(tmpdir(), 'primordial-provider-'));
  writeFileSync(join(dir, 'p.mjs'), `
    import { createInterface } from 'node:readline';
    import { appendFileSync } from 'node:fs';
    const send = (m) => process.stdout.write(JSON.stringify(m) + '\\n');
    const note = (s) => appendFileSync('notes', s + '\\n');
    note('started');
    ${atStart}
    createInterface({ input: process.stdin }).on('line', (line) => {
      const m = JSON.parse(line);
      const said = m.stream?.messages[0].content;
      ${onMessage}
    }).on('close', () => note('stdin ended'));`);
  const log = [];
  const llm = createLlm(
    { provider: 'process', command: [process.execPath, 'p.mjs'], directory: dir, ...more }, { log: (l) => log.push(l) });
  t.after(async () => {
    await llm.close();
    rmSync(dir, { recursive: true });
  });
  const ask = async (content, signal) => {
    const pieces = [];
    try {
      for await (const p of llm.stream([{ role: 'user', content }], signal)) pieces.push(p);
      return { pieces };
    } catch (e) {
      return { pieces, error: e.message };
    }
  };
  return { llm, ask, log, dir, notes: () => (existsSync(join(dir, 'notes')) ? readFileSync(join(dir, 'notes'), 'utf8').trim().split('\n') : []) };
}

async function until(condition) {
  for (let i = 0; i < 200 && !condition(); i++) await sleep(20);
  assert.ok(condition());
}

test('a provider gets the options and the messages, and is kept', async (t) => {
  const p = providing(t, HELLO, `
    if (m.protocol) note(line);
    if (m.stream) { note(line); send({ id: m.id, thinking: 'hm' }); send({ id: m.id, text: 'h\u00e9' }); send({ id: m.id, text: '', end: true, more: 1 }); }`,
  { options: { a: 1 } });
  assert.deepEqual(p.notes(), []);   // not before the first request
  assert.deepEqual(await p.ask('one'), { pieces: [{ thinking: 'hm' }, { text: 'h\u00e9' }] });
  assert.deepEqual((await p.ask('two')).error, undefined);
  assert.deepEqual(p.notes(), ['started', '{"protocol":1,"interface":"llm","options":{"a":1}}',
    '{"id":1,"stream":{"messages":[{"role":"user","content":"one"}]}}', '{"id":2,"stream":{"messages":[{"role":"user","content":"two"}]}}']);
  await p.llm.close();
  assert.equal(p.notes().at(-1), 'stdin ended');
  assert.match((await p.ask('three')).error, /closed/);
});

test('several requests can be under way, and errors are for one of them', async (t) => {
  const p = providing(t, `${HELLO} const ids = [];`, `
    if (m.stream) ids.push(m.id);
    if (ids.length === 3) {
      for (const id of ids) send({ id, text: 'a' + id });
      send({ id: ids[2], end: true }); send({ id: ids[1], error: 'too hard' }); send({ id: ids[0], text: 'b' }); send({ id: ids[0], end: true });
    }`);
  assert.deepEqual(await Promise.all(['x', 'y', 'z'].map((c) => p.ask(c))), [
    { pieces: [{ text: 'a1' }, { text: 'b' }] },
    { pieces: [{ text: 'a2' }], error: 'too hard' },
    { pieces: [{ text: 'a3' }] }]);
});

test('cancelling tells the provider, and what still comes is ignored', async (t) => {
  const p = providing(t, HELLO, `
    if (said === 'long') send({ id: m.id, text: 'a' });
    if (m.cancel) { note('cancel ' + m.id); send({ id: m.id, text: 'late' }); send({ id: m.id, end: true }); }
    if (said === 'short') { send({ id: m.id, text: 'b' }); send({ id: m.id, end: true }); }`);
  const abort = new AbortController();
  const long = p.ask('long', abort.signal);
  assert.deepEqual(await p.ask('short'), { pieces: [{ text: 'b' }] });
  abort.abort();
  assert.deepEqual(await long, { pieces: [{ text: 'a' }], error: 'cancelled' });
  assert.deepEqual(await p.ask('short'), { pieces: [{ text: 'b' }] });
  // also if whoever reads it just stops
  for await (const _ of p.llm.stream([{ role: 'user', content: 'long' }])) break;
  await until(() => p.notes().includes('cancel 4'));
  assert.deepEqual(p.notes(), ['started', 'cancel 1', 'cancel 4']);
});

test('a provider that ends in the middle is an error, and is started again', async (t) => {
  const p = providing(t, HELLO, `
    if (said === 'crash') { send({ id: m.id, text: 'half' }); process.stdout.write('{"id":1,"te'); console.error('loading\\n\\nno memory'); process.exitCode = 3; process.stdin.destroy(); }
    if (said === 'ok') { send({ id: m.id, text: 'fine' }); send({ id: m.id, end: true }); }`);
  const r = await p.ask('crash');
  assert.deepEqual(r.pieces, [{ text: 'half' }]);
  assert.match(r.error, /p\.mjs stopped \(exit code 3\): no memory$/);
  assert.deepEqual(p.log, ['loading', 'no memory']);
  assert.deepEqual(await p.ask('ok'), { pieces: [{ text: 'fine' }] });
  assert.equal(p.notes().filter((n) => n === 'started').length, 2);
});

test('anything else on stdout is an error that shows it', async (t) => {
  const stray = providing(t, HELLO, `if (said === 'x') { send({ id: m.id, text: 'a' }); console.log('debug: here'); send({ id: m.id, end: true }); }`);
  assert.match((await stray.ask('x')).error, /not part of the protocol: "debug: here"$/);
  for (const line of ['{ id: 7, end: true }', '{ id: 1, text: 5 }', '{ text: "a" }', 'null', '{ protocol: 1 }']) {
    const p = providing(t, HELLO, `if (said) send(${line});`);
    assert.match((await p.ask('x')).error, /not part of the protocol/, line);
  }
  assert.match((await providing(t, 'console.log("Welcome!");').ask('x')).error, /did not begin with the version of the protocol, but with "Welcome!"$/);
  assert.match((await providing(t, 'send({ protocol: 2 });').ask('x')).error, /speaks version 2 of the protocol, not 1$/);
});

test('a command that is missing or can not be run', async () => {
  for (const command of [undefined, 'python3 x.py', [], [''], [1]]) {
    assert.throws(() => createLlm({ provider: 'process', command }), /needs a "command"/);
  }
  const llm = createLlm({ provider: 'process', command: ['/nowhere/model'] });
  await assert.rejects(async () => { for await (const _ of llm.stream([])); }, /could not start \/nowhere\/model/);
  await llm.close();
});

test('one that does not end when it should is killed', async (t) => {
  const p = providing(t, `${HELLO} process.on('SIGTERM', () => note('no')); setInterval(() => {}, 1000);`,
    'if (said) { send({ id: m.id, text: String(process.pid) }); send({ id: m.id, end: true }); }');
  const pid = Number((await p.ask('x')).pieces[0].text);
  await p.llm.close();
  assert.deepEqual(p.notes(), ['started', 'stdin ended', 'no']);
  assert.throws(() => process.kill(pid, 0), { code: 'ESRCH' });
});

test('the host names the endpoint in the log, and keeps the last lines while drawing', async (t) => {
  const { dir } = providing(t, '');
  writeFileSync(join(dir, 'loud.mjs'), 'for (let i = 1; i <= 150; i++) console.error("line " + i); process.exitCode = 1;');
  const run = async (drawing) => {
    const log = [];
    const host = nodeHost({
      Screen: { interface: 'tui', implementation: 'headless', script: [], printFrames: 'none' },
      Chat: { interface: 'llm', provider: 'process', command: [process.execPath, 'loud.mjs'], directory: dir },
    }, { log: (l) => log.push(l), stdout: { write() {} } });
    if (drawing) host.endpoint('Screen', 'tui');
    await assert.rejects(async () => { for await (const _ of host.endpoint('Chat', 'llm').stream([])); }, /line 150$/);
    const before = log.length;
    await host.close();
    return [before, log];
  };
  const [shown, all] = await run(false);
  assert.deepEqual([shown, all[0]], [150, 'Chat: line 1']);
  const [held, kept] = await run(true);
  assert.deepEqual([held, kept.length, kept[0], kept[99]], [0, 100, 'Chat: line 51', 'Chat: line 150']);
});

test('the example in Python', async (t) => {
  const llm = createLlm({ provider: 'process', command: ['python3', 'provider.py'], options: { delay: 0 },
    directory: new URL('../../examples', import.meta.url).pathname });
  t.after(() => llm.close());
  const pieces = [];
  try {
    for await (const p of llm.stream([{ role: 'user', content: 'I like my bot.' }])) pieces.push(p);
  } catch (e) {
    if (/could not start/.test(e.message)) return t.skip('there is no python3');
    throw e;
  }
  assert.equal(pieces.map((p) => p.text ?? '').join(''), 'Why do you say that you like your bot ?');
});
