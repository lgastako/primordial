// Starting a program: which version of it, and what to say if that one fails.

import { runKernel } from './kernel.mjs';

// Run a program until it is done, given the artifact just compiled from its file
// and what was asked for on the command line (see `choose` in versions.mjs).
export async function startProgram(host, file, wanted = {}) {
  const artifact = await host.versions.choose(file, wanted);
  try {
    await runKernel(host, artifact);
  } catch (e) {
    if (host.versionsDir === null) throw e;
    // A version can be broken in a way its trial didn't show, and it would
    // be started again next time.
    const latest = (await host.versions.list()).at(-1).number;
    throw new Error(`${e.message}\n(next time the program starts from version ${latest}; `
      + 'use --version N to start from another, or --fresh for the source file)');
  }
}
