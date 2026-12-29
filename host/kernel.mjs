// The kernel: runs a program, and replaces it with a new version of itself when
// it asks. It is outside the program's reach; the program only holds a handle
// to a "self" endpoint, if one is bound.
//
// Running. An Eff value is either
//   Done a                       (tag 0)
//   Perform op request resume    (tag 1)
// so the kernel loops: perform the request, resume the program with the
// response, until it is done. The program computes in a thread of its own
// (program.mjs), so the kernel and every endpoint stay responsive meanwhile, and
// the kernel can stop a program that would never finish: one on trial when it
// has computed for too long, any other when its user presses Ctrl-C and it
// doesn't react.
//
// Swapping. `self.swap` names a compiled artifact and gives the state to hand
// over. The new version starts at `resume` in an instance of its own, on
// trial. First the host asks for approval, if the binding says so (approve.mjs).
// The old version is left where it is, suspended in its request. If the
// new version confirms, the old one is dropped. If it traps, declines, ends or
// is stopped before that, the old version's request returns with the reason and it
// carries on. So a swap that works never returns to the program that asked.
// Model replies that a version was still reading stay with it (grants.mjs): they
// go on arriving during the trial, and are stopped when it is dropped.
//
// Versions. A version that confirms is recorded (versions.mjs) and is what the
// program starts from next time; one that fails its trial leaves no trace.
// Going back to a recorded version is a swap like any other.

import { Grants } from './grants.mjs';
import { Program } from './program.mjs';
import { localTime } from './versions.mjs';

// Run an artifact until it, or a version that replaced it, is done.
export async function runKernel(host, artifact) {
  const running = new Set();   // at most two: the current version, and the one before it during a trial
  const load = async (loaded) => {
    const version = { program: await Program.load(host.platform.startThread, loaded.bytes), grants: new Grants(), artifact: loaded };
    running.add(version);
    return version;
  };
  const drop = (version) => {
    running.delete(version);
    version.grants.close();
    return version.program.stop();
  };
  try {
    await runVersions(host, await load(artifact), load, drop);
  } finally {
    await Promise.all([...running].map(drop));
  }
}

async function runVersions(host, first, load, drop) {
  let current = first;
  let trial = null;   // { previous, note, limit } while a new version is on trial
  // What the current version is to be told next.
  let message = { entry: 'main', resolver: current.grants.root };

  const rollBack = async (reason) => {
    const failed = current;
    current = trial.previous;
    trial = null;
    message = { response: { error: reason } };
    host.rollBackTrial();
    await drop(failed);
  };

  for (;;) {
    // Anything the program does may trap, including evaluating its request.
    let step;
    try {
      step = await compute(host, current.program, message, trial?.limit);
    } catch (e) {
      if (!trial) throw e;
      await rollBack(e.message);
      continue;
    }
    if (step.done) {
      if (!trial) return;
      await rollBack('the new version ended before it confirmed');
      continue;
    }

    const { op, request } = step;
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
          const next = await load(await host.versions.load(request.artifact));
          try {
            if (!next.program.canResume) {
              throw new Error("the new version has no 'resume : Resolver -> Wire -> Eff r ()'");
            }
            if (step.stateError !== undefined) throw new Error(step.stateError);
            if (!await host.approves(self, current.artifact.source, next.artifact.source)) {
              throw new Error('the change was refused');
            }
          } catch (e) {
            await drop(next);
            throw e;
          }
          trial = { previous: current, note: String(request.note ?? ''), limit: host.trialLimit(self) };
          host.beginTrial();
          current = next;
          message = { entry: 'resume', resolver: next.grants.root, state: step.state };
          continue;
        }
        case 'self.confirm':
          if (trial) {
            const { note, previous } = trial;
            trial = null;
            host.commitTrial();
            await drop(previous);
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
    if (declined !== null) await rollBack(declined);
    else message = { response: response ?? null };
  }
}

// Let the program compute its next request, for at most `limit` milliseconds if
// there is a limit. Pressing Ctrl-C meanwhile is held back: a program that
// finishes soon after gets the key as usual, and one that doesn't is stopped.
export async function compute(host, program, message, limit = null, grace = 1000) {
  const timers = [];
  const stopAfter = (ms, reason, note = () => {}) => {
    timers.push(setTimeout(() => {
      note();
      program.stop(reason).catch(() => {});
    }, ms));
  };
  let deliver = null;
  let stopping = false;
  if (limit !== null) stopAfter(limit, `it was still computing after ${limit / 1000} s`);
  host.interrupt = (key) => {
    if (deliver) return;
    deliver = key;
    stopAfter(grace, 'stopped with Ctrl-C, because it was busy computing', () => { stopping = true; });
  };
  try {
    return await program.step(message);
  } finally {
    host.interrupt = null;
    timers.forEach(clearTimeout);
    if (!stopping) deliver?.();
  }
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
