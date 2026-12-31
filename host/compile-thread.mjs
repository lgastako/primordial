// The compiler that is written in the language itself, in the thread it runs in. It is a
// function (compiler/Endpoint.prim) that is applied here, not a program: it has no
// effects and no endpoints. compiling.mjs is the other side.
//
// Loaded from   { module, provided }    the compiled compiler, and the modules that come with it
//                                       as [name, source], the prelude first
// In:   { source, base, wanted }        a program, the source it was made from, or null, and one of WANTED:
//                                       a program by default
//       { ..., file, baseFile }         the same if they are only the files with these paths, which can
//                                       import modules that are in other files
//       { found }                       the file that was needed, as [path, text], or null if there is none
// Out:  { ready }, { bytes, source, note }, { types }, { text }, { errors }, or { failed } if the compiler itself trapped
//       { needs: [file, name] }         the module that the program in this file imports. It goes on with { found }.
//
// `source` is the text of all files together. A note says why the program was not compared with the one it was
// made from.

import { Runtime } from './wasm.mjs';
import { arrayToList, listToArray } from './wire.mjs';

const WANTED = ['program', 'module', 'types', 'syntax', 'tree', 'text'];

let rt;
let compile;   // what is left of the function once it has the prelude and the libraries
let goOn;      // and of one program, once it has the file that it needs

export async function load({ module, provided }) {
  try {
    rt = await Runtime.fromBytes(module);
    const [[, prelude], ...libraries] = provided;
    const pairs = libraries.map(([name, source]) => rt.mkCon(0, [rt.mkStr(name), rt.mkStr(source)]));
    // This reads and checks the prelude, once for all. A library is checked when the first program needs it.
    compile = rt.apply(rt.apply(rt.global('main'), rt.mkStr(prelude)), arrayToList(rt, pairs));
    return { ready: true };
  } catch (e) {
    return { failed: e.message };
  }
}

export function receive(message) {
  try {
    if (message.found !== undefined) {
      const { found } = message;
      return answered(rt.apply(goOn, maybe(found && rt.mkCon(0, found.map((s) => rt.mkStr(s))))));
    }
    const { source, base, wanted = 'program', file, baseFile } = message;
    const given = [rt.mkCon(WANTED.indexOf(wanted)), sourceOf(source, file), maybe(base === null ? null : sourceOf(base, baseFile))];
    return answered(given.reduce((f, x) => rt.apply(f, x), compile));
  } catch (e) {
    return { failed: e.message };
  }
}

// data Source = OneText String | InFile String String
const sourceOf = (text, file) => (file === undefined
  ? rt.mkCon(0, [rt.mkStr(text)]) : rt.mkCon(1, [rt.mkStr(file), rt.mkStr(text)]));

// data Maybe a = Nothing | Just a
const maybe = (value) => (value === null ? rt.mkCon(0) : rt.mkCon(1, [value]));

// data Answer = Wrong String | Needs String String (Maybe (String, String) -> Answer)
//             | Made Bytes String (Maybe String) | Typed [String] | Written String
// and data Bytes = Bytes String, where any bytes can be in the string.
function answered(answer) {
  goOn = null;
  const field = (i) => rt.field(answer, i);
  switch (rt.tag(answer)) {
    case 0: return { errors: rt.str(field(0)) };
    case 1:
      goOn = field(2);
      return { needs: [rt.str(field(0)), rt.str(field(1))] };
    case 2: {
      const note = field(2);
      return {
        bytes: rt.bytes(rt.field(field(0), 0)),
        source: rt.str(field(1)),
        ...(rt.tag(note) === 1 ? { note: rt.str(rt.field(note, 0)) } : {}),
      };
    }
    case 3: return { types: listToArray(rt, field(0)).map((line) => rt.str(line)) };
    default: return { text: rt.str(field(0)) };
  }
}
