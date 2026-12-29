// The boundary between a compiled program and the host: the operations and the form of their
// requests, the order of the constructors that the host reads, and what a module exports.
// Each module says which number of it it was compiled for, so that a stored version
// from before a change is noticed, and not run to fail in some confusing way.

// Increase this along with `hostBoundary` in src/Primordial/Codegen/Wasm.hs.
export const BOUNDARY = 1;

const decoder = new TextDecoder();

// The number in a compiled module, or null if it is from before there was one.
export async function boundaryOf(bytes) {
  const [section] = WebAssembly.Module.customSections(await WebAssembly.compile(bytes), 'primordial.boundary');
  return section ? Number(decoder.decode(section)) : null;
}

// The artifact itself if it fits this host, or else one made from its source by
// `recompile`: source => artifact.
export async function fitted(artifact, recompile) {
  if (await boundaryOf(artifact.bytes) === BOUNDARY) return artifact;
  const old = 'that version was compiled for another version of primordial';
  if (artifact.source === null) throw new Error(`${old}, and its source was not kept`);
  let again;
  try {
    again = await recompile(artifact.source);
  } catch (e) {
    throw new Error(`${old}, and compiling it again failed: ${e.message}`);
  }
  if (await boundaryOf(again.bytes) !== BOUNDARY) {
    throw new Error(`${old}, and so is the compiler`);
  }
  return again;
}
