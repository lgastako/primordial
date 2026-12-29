// Where versions of a program are kept: content-addressed blobs and a
// numbered, append-only list of entries. versions.mjs says what goes into them.
// A store is
//
//   getBlob(hash)            the bytes, or null
//   putBlob(hash, bytes)
//   entries()                [[number, entry]], by number; entries are JSON
//   addEntry(number, entry)  false, changing nothing, if the number is taken
//
// all of them asynchronous, and no more than IndexedDB can do. The one here keeps
// everything in memory; directory.mjs has one that lasts.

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
