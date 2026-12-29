// The thread a version of a program runs in. Everything that evaluates
// program code happens here, and only plain data crosses to the kernel (see
// program.mjs), which can therefore stop a version whatever it is doing. How
// a thread is started and spoken to depends on the platform: worker.mjs is the
// one for Node.
//
// A program is one computation or several, which take turns: "main", and its forks
// (kernel.mjs). Each is suspended here, waiting for the answer to its last request.
//
// In:   { of, entry, resolver, state }   run from `main`, or `resume` with a state
//       { of, response, collect }    the answer to the last request of a computation;
//                                    `collect` names a fork whose result belongs in it
//       { of, forked }               the answer to a fork: its id
//       { of }                       start a fork
//       { show: true }               render the value of `main`
//       With any of them, `forget` lists forks that were cancelled.
// Out:  { ready, canResume }         loaded, nothing run yet
//       { op, request, state, stateError }   the next request; the state only
//                                    for a swap, or why it couldn't be evaluated
//       { fork: true }               it wants another computation started
//       { done: true }, { shown }
//       { failed }                   the program trapped

import { Runtime } from './wasm.mjs';
import { fromExact, fromWire, objectFields, toExact, toWire, withField } from './wire.mjs';

const FUNCTION = 3;   // a kind of value (wasm.mjs)

let rt;
const suspended = new Map();   // computation -> what it does with the answer it waits for
const results = new Map();     // fork -> its result, until it is collected; it never leaves the thread
let post;

// Load the module and say so; `send` posts a message to the kernel. There is one
// program to a thread.
export function load(bytes, send) {
  post = send;
  return reply(async () => {
    rt = await Runtime.fromBytes(bytes);
    return { ready: true, canResume: rt.has('resume') };
  });
}

// Answer a message from the kernel.
export function receive(message) {
  return reply(() => {
    for (const id of message.forget ?? []) {
      suspended.delete(id);
      results.delete(id);
    }
    if (message.show) return { shown: rt.show(rt.global('main')) };
    if (message.entry) return nextRequest(message.of, start(message));
    const go = suspended.get(message.of);
    suspended.delete(message.of);
    return nextRequest(message.of, go(message));
  });
}

async function reply(act) {
  let message;
  try {
    message = await act();
  } catch (e) {
    message = { failed: String(e?.message ?? e) };
  }
  post(message);
}

function start({ entry, resolver, state }) {
  // data Resolver = Resolver String
  const eff = rt.apply(rt.global(entry), rt.mkCon(0, [rt.mkStr(resolver)]));
  return state === undefined ? eff : rt.apply(eff, fromExact(rt, state));
}

// The answer to a request as a Wire.
function answer({ response, collect }) {
  if (collect === undefined) return toWire(rt, response);
  const result = results.get(collect);
  results.delete(collect);
  return withField(rt, toWire(rt, response), 'response', result);
}

// The fields of a Perform or Fork: what to do next, then what is asked for. Versions that were
// compiled before that was the order have what to do next at the end.
function resumeFirst(eff, count) {
  const fields = Array.from({ length: count }, (_, i) => rt.field(eff, i));
  return rt.kind(fields[0]) === FUNCTION ? fields : [fields.at(-1), ...fields.slice(0, -1)];
}

// What the Eff value of a computation wants done, with requests fully evaluated.
function nextRequest(of, eff) {
  const tag = rt.tag(eff);
  if (tag === 0) {
    if (of !== 'main') results.set(of, rt.field(eff, 0));
    return { done: true };
  }
  const [resume, ...asked] = resumeFirst(eff, tag === 2 ? 2 : 3);
  if (tag === 2) {
    const [body] = asked;
    suspended.set(of, ({ forked }) => {
      suspended.set(forked, () => body);
      return rt.apply(resume, rt.mkStr(forked));
    });
    return { fork: true };
  }
  const op = rt.str(asked[0]);
  const wire = asked[1];
  suspended.set(of, (message) => rt.apply(resume, answer(message)));
  if (op !== 'self.swap') return { op, request: fromWire(rt, wire) ?? {} };
  const { state, ...fields } = objectFields(rt, wire);
  const request = Object.fromEntries(Object.entries(fields).map(([k, v]) => [k, fromWire(rt, v)]));
  try {
    return { op, request, state: toExact(rt, state) };
  } catch (e) {
    return { op, request, stateError: e.message };
  }
}
