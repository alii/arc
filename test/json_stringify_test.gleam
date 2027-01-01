// values that run code when they are written, which can change what is left to write

import arc/engine.{Returned}

fn eval_string(source: String) -> String {
  let assert Ok(#(Returned(value:), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

pub fn to_json_test() {
  assert eval_string(
      "class P { constructor(v) { this.v = v } toJSON(k) { return this.v } }
       class Same { constructor() { this.x = 1 } toJSON() { return this } }
       [JSON.stringify(new P(1)), JSON.stringify(new P(undefined)),
        JSON.stringify([1, new P({ a: new P([new P(2)]) }), new P(undefined)]),
        JSON.stringify({ a: new P('x'), b: new P(undefined), c: new Same, d: 1 }, null, 1),
        JSON.stringify({ toJSON(k) { return { k, t: typeof k } } }),
        JSON.stringify({ a: { toJSON: k => k }, b: [{ toJSON: k => k + typeof k }] }),
        JSON.stringify({ a: { toJSON: 5 } })].join('|')",
    )
    == "'1||[1,{\"a\":[2]},null]|{\\n \"a\": \"x\",\\n \"c\": {\\n  \"x\": 1\\n },\\n \"d\": 1\\n}|{\"k\":\"\",\"t\":\"string\"}|{\"a\":\"a\",\"b\":[\"0string\"]}|{\"a\":{\"toJSON\":5}}'"
}

pub fn out_of_the_ordinary_test() {
  assert eval_string(
      "var log = [], seen = new Proxy({ a: 1, b: [2] }, {
         get(t, k) { log.push(k); return t[k] } });
       [JSON.stringify({ m: new Map([[1, 2]]), s: new Set, r: /x/g, e: new Error('x'), f() {},
          n: new Number(3), t: new String('q'), b: new Boolean(false), a: [1, , () => 1] }),
        JSON.stringify([seen, Object.assign([1], { x: 2 }), new Uint8Array(2)]), log.join(),
        JSON.stringify(Object.assign(() => 1, { toJSON: () => 'fn' }))].join('|')",
    )
    == "'{\"m\":{},\"s\":{},\"r\":{},\"e\":{},\"n\":3,\"t\":\"q\",\"b\":false,\"a\":[1,null,null]}|[{\"a\":1,\"b\":[2]},[1],{\"0\":0,\"1\":0}]|toJSON,a,b|\"fn\"'"
}

pub fn changes_on_the_way_test() {
  assert eval_string(
      "var on = (o, f) => { o.a = { toJSON() { f(o); return 0 } }; return o };
       var tail = { b: 1, c: 2, d: { e: 3 } };
       [on({ a: 0, ...tail }, o => { delete o.b; o.c = 9; o.z = 1 }),
        on({ a: 0, ...tail }, o => { o.d = [o.c] }),
        on({ a: 0, ...tail }, o => Object.defineProperty(o, 'c', { get: () => 'got' })),
        on({ a: 0, ...tail }, o => { o.d.e = 4 }),
        { get a() { this.b = 5; delete this.c; return 1 }, b: 2, c: 3, d: 4 },
        [1, { toJSON() { list.length = 3; return 2 } }, 3, 4]]
         .map(o => { globalThis.list = o; return JSON.stringify(o) }).join('|')",
    )
    == "'{\"a\":0,\"c\":9,\"d\":{\"e\":3}}|{\"a\":0,\"b\":1,\"c\":2,\"d\":[2]}|{\"a\":0,\"b\":1,\"c\":\"got\",\"d\":{\"e\":3}}|{\"a\":0,\"b\":1,\"c\":2,\"d\":{\"e\":4}}|{\"a\":1,\"b\":5,\"d\":4}|[1,2,3,null]'"
}

pub fn prototypes_changed_on_the_way_test() {
  assert eval_string(
      "var rows = f => [{ x: 1 }, [2], new Date(0), { x: { toJSON() { f(); return 3 } } },
         { x: 4 }, [5], new Date(0)];
       var give = P => () => { P.toJSON = () => 'mine' };
       var own = Date.prototype.toJSON;
       var out = [Object.prototype, Array.prototype, Date.prototype].map(P => {
         var text = JSON.stringify(rows(give(P)));
         if (P === Date.prototype) P.toJSON = own; else delete P.toJSON;
         return text });
       out.push(JSON.stringify({ a: { toJSON() { Object.prototype.b = 7; return 1 } }, c: 2 },
         ['a', 'b', 'c']));
       delete Object.prototype.b;
       out.join('|')",
    )
    == "'[{\"x\":1},[2],\"1970-01-01T00:00:00.000Z\",{\"x\":3},\"mine\",\"mine\",\"1970-01-01T00:00:00.000Z\"]|[{\"x\":1},[2],\"1970-01-01T00:00:00.000Z\",{\"x\":3},{\"x\":4},\"mine\",\"1970-01-01T00:00:00.000Z\"]|[{\"x\":1},[2],\"1970-01-01T00:00:00.000Z\",{\"x\":3},{\"x\":4},[5],\"mine\"]|{\"a\":1,\"b\":7,\"c\":2}'"
}

pub fn replacer_test() {
  assert eval_string(
      "var log = [], data = { a: [1, { b: 2 }], c: 'x', 3: null };
       [JSON.stringify(data, function (k, v) { log.push(k + ':' + Object.keys(this)); return v }),
        log.join(' '),
        JSON.stringify(data, (k, v) => typeof v === 'number' ? v + 1 : k === 'c' ? undefined : v, 1),
        JSON.stringify([1, 2], (k, v) => k === '0' ? undefined : v),
        JSON.stringify(data, () => undefined),
        JSON.stringify({ n: 1n }, (k, v) => typeof v === 'bigint' ? String(v) : v),
        JSON.stringify(new Date(0), (k, v) => typeof v)].join('|')",
    )
    == "'{\"3\":null,\"a\":[1,{\"b\":2}],\"c\":\"x\"}|: 3:3,a,c a:3,a,c 0:0,1 1:0,1 b:b c:3,a,c|{\\n \"3\": null,\\n \"a\": [\\n  2,\\n  {\\n   \"b\": 3\\n  }\\n ]\\n}|[null,2]||{\"n\":\"1\"}|\"string\"'"
}

pub fn circles_test() {
  assert eval_string(
      "var show = v => { try { return JSON.stringify(v) } catch (e) { return e.message } };
       var o = { a: { b: [0, {}] } }; o.a.b[1].c = o.a;
       var t = { x: { toJSON: () => ({ y: [t] }) } };
       var deep = {}, at = deep; for (var i = 0; i < 80; i++) at = at.n = {}; at.top = at;
       [show(o), show(t), show(deep)].join('\\n').replaceAll('\\n    ', ' ')",
    )
    == "'Converting circular structure to JSON --> starting at object with constructor \\'Object\\' |     property \\'b\\' -> object with constructor \\'Array\\' |     index 1 -> object with constructor \\'Object\\' --- property \\'c\\' closes the circle\\nConverting circular structure to JSON --> starting at object with constructor \\'Object\\' |     property \\'x\\' -> object with constructor \\'Object\\' |     property \\'y\\' -> object with constructor \\'Array\\' --- index 0 closes the circle\\nConverting circular structure to JSON --> starting at object with constructor \\'Object\\' --- property \\'top\\' closes the circle'"
}

pub fn without_end_test() {
  assert eval_string(
      "function More() { this.more = 1 }
       More.prototype.toJSON = () => ({ x: new More });
       [() => JSON.stringify(new More),
        () => JSON.stringify([1], function (k, v) { return Array.isArray(this) ? [v] : v })]
         .map(f => { try { return f() } catch (e) { return e.name } }).join()",
    )
    == "'RangeError,RangeError'"
}
