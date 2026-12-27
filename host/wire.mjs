// The Wire type: a JSON-like tree that carries every request to the host and
// every response back. Its constructor order is fixed by the prelude:
//
//   data Wire = WNull | WBool Bool | WInt Int | WStr String
//             | WList [Wire] | WObj [(String, Wire)]
//
// Lists are [] (tag 0) and :: (tag 1, head and tail); pairs are tag 0.

const [W_NULL, W_BOOL, W_INT, W_STR, W_LIST, W_OBJ] = [0, 1, 2, 3, 4, 5];

export function listToArray(rt, v) {
  const out = [];
  while (rt.tag(v) === 1) {
    out.push(rt.field(v, 0));
    v = rt.field(v, 1);
  }
  return out;
}

export function arrayToList(rt, items) {
  let list = rt.mkCon(0);
  for (let i = items.length - 1; i >= 0; i--) list = rt.mkCon(1, [items[i], list]);
  return list;
}

export function fromWire(rt, v) {
  switch (rt.tag(v)) {
    case W_NULL: return null;
    case W_BOOL: return rt.tag(rt.field(v, 0)) === 1;
    case W_INT: return Number(rt.int(rt.field(v, 0)));
    case W_STR: return rt.str(rt.field(v, 0));
    case W_LIST: return listToArray(rt, rt.field(v, 0)).map((x) => fromWire(rt, x));
    case W_OBJ: {
      const obj = {};
      for (const pair of listToArray(rt, rt.field(v, 0))) {
        obj[rt.str(rt.field(pair, 0))] = fromWire(rt, rt.field(pair, 1));
      }
      return obj;
    }
    default: throw new Error('not a Wire value');
  }
}

export function toWire(rt, js) {
  if (js === null || js === undefined) return rt.mkCon(W_NULL);
  switch (typeof js) {
    case 'boolean': return rt.mkCon(W_BOOL, [rt.mkCon(js ? 1 : 0)]);
    case 'number': return rt.mkCon(W_INT, [rt.mkInt(Math.trunc(js))]);
    case 'bigint': return rt.mkCon(W_INT, [rt.mkInt(js)]);
    case 'string': return rt.mkCon(W_STR, [rt.mkStr(js)]);
    default:
      if (Array.isArray(js)) {
        return rt.mkCon(W_LIST, [arrayToList(rt, js.map((x) => toWire(rt, x)))]);
      }
      return rt.mkCon(W_OBJ, [arrayToList(rt,
        Object.entries(js).map(([k, x]) => rt.mkCon(0, [rt.mkStr(k), toWire(rt, x)])))]);
  }
}
