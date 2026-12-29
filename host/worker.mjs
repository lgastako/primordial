// The thread a version of a program runs in. Everything that evaluates
// program code happens here, and only plain data crosses to the kernel (see
// program.mjs), which can therefore stop a version whatever it is doing.
//
// In:   { entry, resolver, state }   run from `main`, or `resume` with a state
//       { response }                 the answer to the last request
//       { show: true }               render the value of `main`
// Out:  { ready, canResume }         loaded, nothing run yet
//       { op, request, state, stateError }   the next request; the state only
//                                    for a swap, or why it couldn't be evaluated
//       { done: true }, { shown }
//       { failed }                   the program trapped

import { parentPort, workerData } from 'node:worker_threads';
import { Runtime } from './wasm.mjs';
import { fromExact, fromWire, objectFields, toExact, toWire } from './wire.mjs';

let rt;
let resume = null;   // what the program does with the response it waits for

async function reply(act) {
  let message;
  try {
    message = await act();
  } catch (e) {
    message = { failed: String(e?.message ?? e) };
  }
  parentPort.postMessage(message);
}

parentPort.on('message', (message) => reply(() => {
  if (message.show) return { shown: rt.show(rt.global('main')) };
  if (message.entry) return nextRequest(start(message));
  return nextRequest(rt.apply(resume, toWire(rt, message.response)));
}));

await reply(async () => {
  rt = await Runtime.fromBytes(workerData.bytes);
  return { ready: true, canResume: rt.has('resume') };
});

function start({ entry, resolver, state }) {
  // data Resolver = Resolver String
  const eff = rt.apply(rt.global(entry), rt.mkCon(0, [rt.mkStr(resolver)]));
  return state === undefined ? eff : rt.apply(eff, fromExact(rt, state));
}

// The request an Eff value makes, fully evaluated.
function nextRequest(eff) {
  if (rt.tag(eff) === 0) return { done: true };
  const op = rt.str(rt.field(eff, 0));
  const wire = rt.field(eff, 1);
  resume = rt.field(eff, 2);
  if (op !== 'self.swap') return { op, request: fromWire(rt, wire) ?? {} };
  const { state, ...fields } = objectFields(rt, wire);
  const request = Object.fromEntries(Object.entries(fields).map(([k, v]) => [k, fromWire(rt, v)]));
  try {
    return { op, request, state: toExact(rt, state) };
  } catch (e) {
    return { op, request, stateError: e.message };
  }
}
