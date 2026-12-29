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
//
// Versions. A version that confirms is recorded (versions.mjs) and is what the
// program starts from next time; one that fails its trial leaves no trace.
// Going back to a recorded version is a swap like any other.

import { Runtime } from './wasm.mjs';
import { Grants } from './grants.mjs';
import { localTime } from './versions.mjs';
import { copyWire, fromWire, objectFields, toWire } from './wire.mjs';

// Run an artifact until it, or a version that replaced it, is done.
export async function runKernel(host, artifact) {
  let current = start(await Runtime.fromBytes(artifact.bytes), artifact, 'main');
  let trial = null;   // { previous, resume, note } while a new version is on trial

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
          response = current.artifact.source === null ? {} : { source: current.artifact.source };
          break;
        case 'self.swap': {
          if (trial) throw new Error('this version has not confirmed yet, so it cannot be replaced');
          const next = await host.versions.load(request.artifact);
          const nextRt = await instantiate(next);
          const state = copyWire(current.rt, step.state, nextRt);
          if (!await host.approves(self, current.artifact.source, next.source)) {
            throw new Error('the change was refused');
          }
          const started = start(nextRt, next, 'resume', state);
          trial = { previous: current, resume, note: String(request.note ?? '') };
          host.beginTrial();
          current = started;
          continue;
        }
        case 'self.confirm':
          if (trial) {
            const { note } = trial;
            trial = null;
            host.commitTrial();
            await record(host, current.artifact, note);
          }
          response = {};
          break;
        case 'self.versions':
          response = {
            versions: (await host.versions.list()).map(({ number, artifact, when, note }) =>
              ({ number, artifact, when: localTime(when), note })),
          };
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
function start(rt, artifact, entry, ...args) {
  const grants = new Grants();
  // data Resolver = Resolver String
  const resolver = rt.mkCon(0, [rt.mkStr(grants.root)]);
  const eff = [resolver, ...args].reduce((f, a) => rt.apply(f, a), rt.global(entry));
  return { rt, grants, artifact, eff };
}

// Keep a version that has confirmed. It is running and has been approved, so if
// that fails (a full disk, say) it goes on running, and whoever runs the host is told.
async function record(host, artifact, note) {
  try {
    await host.versions.record(artifact, 'change', note.slice(0, 200));
  } catch (e) {
    host.log(`primordial: this change will be lost at the end, because it could not be saved: ${e.message}`);
  }
}

// An instance of a new version, with nothing run yet.
async function instantiate(artifact) {
  const rt = await Runtime.fromBytes(artifact.bytes);
  if (!rt.has('resume')) {
    throw new Error("the new version has no 'resume : Resolver -> Wire -> Eff ()'");
  }
  return rt;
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
