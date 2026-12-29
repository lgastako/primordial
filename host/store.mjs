// Where versions of a program are kept: content-addressed blobs and a
// numbered, append-only list of entries. These are the stores; versions.mjs
// says what goes into them. A store is
//
//   getBlob(hash)            the bytes, or null
//   putBlob(hash, bytes)
//   entries()                [[number, entry]], by number; entries are JSON
//   addEntry(number, entry)  false, changing nothing, if the number is taken
//
// all of them asynchronous, and no more than IndexedDB can do.

import fs from 'node:fs/promises';
import path from 'node:path';

// Forgets everything when the host ends.
export function memoryStore() {
  const blobs = new Map();
  const list = new Map();
  return {
    async getBlob(hash) { return blobs.get(hash) ?? null; },
    async putBlob(hash, bytes) { blobs.set(hash, bytes); },
    async entries() { return [...list].sort(([a], [b]) => a - b); },
    async addEntry(number, entry) {
      if (list.has(number)) return false;
      list.set(number, entry);
      return true;
    },
  };
}

// DIR/objects/<hash> and DIR/versions/<number>.json.
export function directoryStore(dir) {
  const objects = path.join(dir, 'objects');
  const versions = path.join(dir, 'versions');
  return {
    async getBlob(hash) {
      return unless('ENOENT', null, () => fs.readFile(path.join(objects, hash)));
    },

    // Written under another name first, so that a blob is there completely or
    // not at all.
    async putBlob(hash, bytes) {
      await fs.mkdir(objects, { recursive: true });
      const partial = path.join(objects, `partial-${crypto.randomUUID()}`);
      try {
        await fs.writeFile(partial, bytes, { flush: true });
        await fs.rename(partial, path.join(objects, hash));
      } finally {
        await fs.rm(partial, { force: true });
      }
    },

    // An entry that can't be read (the machine may have stopped while it was
    // written) is left out; its number stays taken.
    async entries() {
      const names = await unless('ENOENT', [], () => fs.readdir(versions));
      const out = [];
      for (const name of names) {
        const number = /^([1-9]\d*)\.json$/.exec(name)?.[1];
        if (!number) continue;
        try {
          out.push([Number(number), JSON.parse(await fs.readFile(path.join(versions, name), 'utf8'))]);
        } catch (e) {
          if (!(e instanceof SyntaxError)) throw e;
        }
      }
      return out.sort(([a], [b]) => a - b);
    },

    // Creating the file fails if it exists, so two hosts can't take the same
    // number.
    async addEntry(number, entry) {
      await fs.mkdir(versions, { recursive: true });
      return unless('EEXIST', false, async () => {
        await fs.writeFile(path.join(versions, `${number}.json`), JSON.stringify(entry, null, 2) + '\n',
          { flag: 'wx', flush: true });
        return true;
      });
    },
  };
}

async function unless(code, otherwise, act) {
  try {
    return await act();
  } catch (e) {
    if (e.code === code) return otherwise;
    throw e;
  }
}
