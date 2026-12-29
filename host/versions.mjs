// The versions of a program: which ones there have been, and which to start.
//
// An artifact is a compiled program together with its source, named by the hash
// of a manifest that holds the hashes of both. The list of versions says which
// artifact was installed when. It only grows: going back to an earlier version
// adds it to the end again, so the latest version is always the last one.

const encoder = new TextEncoder();
const decoder = new TextDecoder();

async function sha256(bytes) {
  const digest = new Uint8Array(await crypto.subtle.digest('SHA-256', bytes));
  return Array.from(digest, (b) => b.toString(16).padStart(2, '0')).join('');
}

// { hash, bytes, source, sourceHash, moduleHash }; the source may be null.
export async function makeArtifact(bytes, source) {
  const moduleHash = await sha256(bytes);
  const sourceHash = source === null ? null : await sha256(encoder.encode(source));
  const hash = await sha256(manifest(sourceHash, moduleHash));
  return { hash, bytes, source, sourceHash, moduleHash };
}

function manifest(source, module) {
  return encoder.encode(JSON.stringify({ source, module }));
}

export class Versions {
  // `fit` turns a stored artifact into one that this host can run (boundary.mjs).
  constructor(store, fit = async (artifact) => artifact) {
    this.store = store;
    this.fit = fit;
    this.compiled = new Map();   // artifacts not (yet) installed, by hash
  }

  // Make a newly compiled artifact available to `load`.
  offer(artifact) {
    this.compiled.set(artifact.hash, artifact);
  }

  // Every version, the oldest first: { number, artifact, source, origin, note,
  // when }, where artifact and source are hashes, and origin is "file" for a
  // version that came from the program's file and "change" for one that replaced
  // another.
  async list() {
    return (await this.store.entries()).map(([number, entry]) => ({ ...entry, number }));
  }

  // The artifact with a hash, if it was compiled here or is one of the versions. A
  // version that no longer fits the host is compiled again, which makes it another
  // artifact, with another hash.
  async load(hash) {
    const artifact = this.compiled.get(hash);
    if (artifact) return artifact;
    if (!(await this.list()).some((v) => v.artifact === hash)) throw new Error('no such artifact');
    const { source, module } = JSON.parse(decoder.decode(await this.blob(hash)));
    const bytes = await this.blob(module);
    return this.fit({
      hash,
      bytes,
      source: source === null ? null : decoder.decode(await this.blob(source)),
      sourceHash: source,
      moduleHash: module,
    });
  }

  async blob(hash) {
    const bytes = await this.store.getBlob(hash);
    if (!bytes) throw new Error(`the stored version is incomplete: ${hash} is missing`);
    if (await sha256(bytes) !== hash) throw new Error(`the stored version is damaged: ${hash}`);
    return bytes;
  }

  // Install an artifact as the latest version. The entry is written last, so
  // that everything a version needs is there if the version is.
  async record(artifact, origin, note = '') {
    const { hash, bytes, source, sourceHash, moduleHash } = artifact;
    if (source !== null) await this.store.putBlob(sourceHash, encoder.encode(source));
    await this.store.putBlob(moduleHash, bytes);
    await this.store.putBlob(hash, manifest(sourceHash, moduleHash));
    const entry = { artifact: hash, source: sourceHash, origin, note, when: new Date().toISOString() };
    let number = ((await this.store.entries()).at(-1)?.[0] ?? 0) + 1;
    while (!await this.store.addEntry(number, entry)) number++;
    return number;
  }

  // The artifact to start with, given the one just compiled from the program's
  // file. That is the latest version, unless the file has been edited since it was
  // last used: then the person who edited it wants to see that. The file as it is
  // now also wins if the latest version has the same source, in case the
  // compiler has changed. `version` asks for a certain version, and `fresh` for
  // the file.
  async choose(file, { version = null, fresh = false, name = 'the source file' } = {}) {
    const versions = await this.list();
    const chosen = version === null ? null : versions.find((v) => v.number === version);
    if (chosen === undefined) {
      throw new Error(`there is no version ${version}; `
        + (versions.length ? `there are:\n${versions.map(describe).join('\n')}` : 'none has been kept'));
    }
    const latest = versions.at(-1);
    const install = async (artifact, origin, note) => {
      await this.record(artifact, origin, note);
      return artifact;
    };
    // Compiling a version again can fail, and there has to be a way out of that.
    const loadVersion = async ({ number, artifact }) => {
      try {
        return await this.load(artifact);
      } catch (e) {
        throw new Error(`cannot start version ${number}: ${e.message}\n`
          + '(use --version N to start from another, or --fresh for the source file)');
      }
    };

    const edited = versions.findLast((v) => v.origin === 'file')?.source !== file.sourceHash;
    if (chosen) {
      const artifact = await loadVersion(chosen);
      // The edit has now been seen, so it doesn't displace this version next time.
      if (edited) await this.record(file, 'file', name);
      else if (chosen === latest && artifact.hash === latest.artifact) return artifact;
      return install(artifact, 'change', `version ${chosen.number} again`);
    }
    if (!edited && latest.artifact === file.hash) return file;
    if (fresh || edited || latest.source === file.sourceHash) return install(file, 'file', name);
    const artifact = await loadVersion(latest);
    if (artifact.hash === latest.artifact) return artifact;
    // Recorded, so that it needn't be compiled again every time.
    return install(artifact, 'change', `version ${latest.number}, compiled again`);
  }
}

// One line about a version, for a person.
export function describe({ number, when, note }) {
  return `  ${number}. ${localTime(when)}  ${note}`.trimEnd();
}

// "2026-12-29 14:02", in the local time zone.
export function localTime(when) {
  const d = new Date(when);
  const two = (n) => String(n).padStart(2, '0');
  return `${d.getFullYear()}-${two(d.getMonth() + 1)}-${two(d.getDate())} ${two(d.getHours())}:${two(d.getMinutes())}`;
}
