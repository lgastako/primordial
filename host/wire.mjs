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

// The fields of a WObj as unconverted program values.
export function objectFields(rt, v) {
  if (rt.tag(v) !== W_OBJ) throw new Error('not a Wire object');
  return Object.fromEntries(listToArray(rt, rt.field(v, 0))
    .map((pair) => [rt.str(rt.field(pair, 0)), rt.field(pair, 1)]));
}

// A WObj with one more field in front, whose value is a Wire already.
export function withField(rt, v, name, value) {
  if (rt.tag(v) !== W_OBJ) throw new Error('not a Wire object');
  const pair = rt.mkCon(0, [rt.mkStr(name), value]);
  return rt.mkCon(W_OBJ, [rt.mkCon(1, [pair, rt.field(v, 0)])]);
}

// A Wire value as plain data that can be sent to another thread, and back.
// This is exact, which going through fromWire and toWire is not: JavaScript
// numbers can't hold every Int, strings can't hold every sequence of bytes, and
// objects can't hold repeated keys. It evaluates the whole value.
//
//   null, true, false, 1n, bytes, { list: [value] }, { pairs: [[bytes, value]] }
export function toExact(rt, v) {
  switch (rt.tag(v)) {
    case W_NULL: return null;
    case W_BOOL: return rt.tag(rt.field(v, 0)) === 1;
    case W_INT: return rt.int(rt.field(v, 0));
    case W_STR: return rt.bytes(rt.field(v, 0));
    case W_LIST: return { list: listToArray(rt, rt.field(v, 0)).map((x) => toExact(rt, x)) };
    case W_OBJ:
      return {
        pairs: listToArray(rt, rt.field(v, 0)).map((pair) =>
          [rt.bytes(rt.field(pair, 0)), toExact(rt, rt.field(pair, 1))]),
      };
    default: throw new Error('not a Wire value');
  }
}

export function fromExact(rt, x) {
  if (x === null) return rt.mkCon(W_NULL);
  if (typeof x === 'boolean') return rt.mkCon(W_BOOL, [rt.mkCon(x ? 1 : 0)]);
  if (typeof x === 'bigint') return rt.mkCon(W_INT, [rt.mkInt(x)]);
  if (x instanceof Uint8Array) return rt.mkCon(W_STR, [rt.mkBytes(x)]);
  if (x.list) return rt.mkCon(W_LIST, [arrayToList(rt, x.list.map((y) => fromExact(rt, y)))]);
  return rt.mkCon(W_OBJ, [arrayToList(rt,
    x.pairs.map(([k, y]) => rt.mkCon(0, [rt.mkBytes(k), fromExact(rt, y)])))]);
}

// The strings in the result of toExact, except the names of fields.
export function* stringsIn(x) {
  if (x instanceof Uint8Array) yield decoder.decode(x);
  else if (x?.list) for (const y of x.list) yield* stringsIn(y);
  else if (x?.pairs) for (const [, y] of x.pairs) yield* stringsIn(y);
}

const decoder = new TextDecoder();
