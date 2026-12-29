// The kernel: runs a program, and replaces it with a new version of itself when
// it asks. It is outside the program's reach; the program only holds a handle
// to a "self" endpoint, if one is bound.
//
// Running. An Eff value is either
//   Done a                       (tag 0)
//   Perform op request resume    (tag 1)
// so the kernel loops: perform the request, resume the program with the
// response, until it is done. Each step returns promptly, so the loop doesn't
// grow the stack and the host is free to be asynchronous.
//
// Swapping. `self.swap` names a compiled artifact and gives the state to hand
// over. The new version starts at `resume` in an instance of its own, on
// trial. First the host asks for approval, if the binding says so (approve.mjs).
// The old version is left where it is, suspended in its request. If the
// new version confirms, the old one is dropped. If it traps, declines or ends
// before that, the old version's request returns with the reason and it
// carries on. So a swap that works never returns to the program that asked.

import { Runtime } from './wasm.mjs';
import { Grants } from './grants.mjs';
import { copyWire, fromWire, objectFields, toWire } from './wire.mjs';

export async function runKernel(host, rt, source = null) {
  let current = start(rt, source, 'main');
  let trial = null;   // { previous, resume } while a new version is on trial

  const rollBack = (reason) => {
    const { previous, resume } = trial;
    trial = null;
    host.rollBackTrial();
    current = previous;
    current.eff = current.rt.apply(resume, toWire(current.rt, { error: reason }));
  };

  for (;;) {
    // Anything the program does may trap, including evaluating its request.
    let step;
    try {
      step = nextRequest(current);
    } catch (e) {
      if (!trial) throw e;
      rollBack(e.message);
      continue;
    }
    if (step === null) {
      if (!trial) return;
      rollBack('the new version ended before it confirmed');
      continue;
    }

    const { op, request, resume } = step;
    let response;
    let declined = null;
    try {
      const self = op.startsWith('self.') ? current.grants.handle(request.endpoint, 'self') : null;
      switch (op) {
        case 'self.source':
          response = current.source === null ? {} : { source: current.source };
          break;
        case 'self.swap': {
          if (trial) throw new Error('this version has not confirmed yet, so it cannot be replaced');
          const { rt: nextRt, source: nextSource } = await load(host, request.artifact);
          const state = copyWire(current.rt, step.state, nextRt);
          if (!await host.approves(self, current.source, nextSource)) {
            throw new Error('the change was refused');
          }
          const next = start(nextRt, nextSource, 'resume', state);
          trial = { previous: current, resume };
          host.beginTrial();
          current = next;
          continue;
        }
        case 'self.confirm':
          if (trial) {
            trial = null;
            host.commitTrial();
          }
          response = {};
          break;
        case 'self.decline':
          if (!trial) throw new Error('this version is not on trial');
          declined = `the new version declined: ${request.reason}`;
          break;
        default:
          response = await host.handle(current.grants, op, request);
      }
    } catch (e) {
      response = { error: String(e && e.message ? e.message : e) };
    }
    if (declined !== null) {
      rollBack(declined);
      continue;
    }

    try {
      current.eff = current.rt.apply(resume, toWire(current.rt, response ?? null));
    } catch (e) {
      if (!trial) throw e;
      rollBack(e.message);
    }
  }
}

// A version of the program, about to run from an entry point that takes a
// resolver and then the given arguments.
function start(rt, source, entry, ...args) {
  const grants = new Grants();
  // data Resolver = Resolver String
  const resolver = rt.mkCon(0, [rt.mkStr(grants.root)]);
  const eff = [resolver, ...args].reduce((f, a) => rt.apply(f, a), rt.global(entry));
  return { rt, grants, source, eff };
}

// An instance of a compiled program, with nothing run yet.
async function load(host, hash) {
  const artifact = host.artifacts.get(hash);
  if (!artifact) throw new Error('no such artifact');
  const rt = await Runtime.fromBytes(artifact.bytes);
  if (!rt.has('resume')) {
    throw new Error("the new version has no 'resume : Resolver -> Wire -> Eff ()'");
  }
  return { rt, source: artifact.source };
}

// The program's next request, fully evaluated, or null when it is done. The
// state given to a swap stays in the program's own memory, to be copied
// exactly instead of going through JavaScript values.
function nextRequest({ rt, eff }) {
  if (rt.tag(eff) === 0) return null;
  const op = rt.str(rt.field(eff, 0));
  const wire = rt.field(eff, 1);
  const resume = rt.field(eff, 2);
  if (op !== 'self.swap') return { op, request: fromWire(rt, wire) ?? {}, resume };
  const { state, ...fields } = objectFields(rt, wire);
  const request = Object.fromEntries(Object.entries(fields).map(([k, v]) => [k, fromWire(rt, v)]));
  return { op, request, state, resume };
}
