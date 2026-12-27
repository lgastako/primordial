// Running an effectful computation. An Eff value is either
//   Done a                       (tag 0)
//   Perform op request resume    (tag 1)
// so the host loops: perform the request, resume the program with the
// response, until the program is done. Each step returns promptly, so the
// loop doesn't grow the stack and the host is free to be asynchronous.

import { fromWire, toWire } from './wire.mjs';

export async function runEff(rt, eff, handle) {
  let e = eff;
  for (;;) {
    if (rt.tag(e) === 0) return rt.field(e, 0);
    const op = rt.str(rt.field(e, 0));
    const request = fromWire(rt, rt.field(e, 1));
    const resume = rt.field(e, 2);
    let response;
    try {
      response = await handle(op, request);
    } catch (err) {
      response = { error: String(err && err.message ? err.message : err) };
    }
    e = rt.apply(resume, toWire(rt, response ?? null));
  }
}
