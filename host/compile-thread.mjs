// The compiler that is written in the language itself, in the thread it runs in. It is a
// function (compiler/Endpoint.prim) that is applied here, not a program: it has no
// effects and no endpoints. compiling.mjs is the other side.
//
// Loaded from   { module, provided }    the compiled compiler, and the modules that come with it
//                                       as [name, source], the prelude first
// In:   { source, base }                a program, and the source it was made from, or null
// Out:  { ready }, { bytes }, { errors }, or { failed } if the compiler itself trapped

import { Runtime } from './wasm.mjs';
import { arrayToList } from './wire.mjs';

let rt;
let compile;   // what is left of the function once it has the prelude and the libraries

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

export function receive({ source, base }) {
  try {
    // data Maybe a = Nothing | Just a
    const old = base === null ? rt.mkCon(0) : rt.mkCon(1, [rt.mkStr(base)]);
    // data Result e a = Err e | Ok a, and data Bytes = Bytes String, where any bytes can be in the string.
    const result = rt.apply(rt.apply(compile, rt.mkStr(source)), old);
    const found = rt.field(result, 0);
    return rt.tag(result) === 1 ? { bytes: rt.bytes(rt.field(found, 0)) } : { errors: rt.str(found) };
  } catch (e) {
    return { failed: e.message };
  }
}
