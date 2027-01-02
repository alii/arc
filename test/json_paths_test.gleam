// JSON text for values that take the quick way through and ones that can't. The
// expectations are what Node prints

import arc/engine.{Returned}
import gleam/list
import gleam/string

fn eval_string(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

pub fn class_instances_test() {
  assert eval_string(
      "class P { #hid = 1; constructor(a) { this.a = a } get g() { return 1 } m() {} }
       class Q extends P { b = [new P(1)] }
       class R extends P { toJSON(key) { return key + this.a } }
       var own = new P(2); own.toJSON = () => 'own';
       var late = new P(3), before = JSON.stringify([late, late]);
       P.prototype.toJSON = function () { return 'late' };
       var after = JSON.stringify([late, new Q(4)]); delete P.prototype.toJSON;
       [JSON.stringify([new P('x'), new Q(undefined), new R(5), own]), before, after,
        JSON.stringify(Object.create({ up: 1 }, { own: { value: 2, enumerable: true } }))]
         .join(' ')",
    )
    == "'[{\"a\":\"x\"},{\"b\":[{\"a\":1}]},\"25\",\"own\"] [{\"a\":3},{\"a\":3}] [\"late\",\"late\"] {\"own\":2}'"
}

// a prototype is marked once calls go straight past it
pub fn instances_whose_methods_ran_test() {
  assert eval_string(
      "class P { constructor(a) { this.a = a } m() { return this.a } }
       class Q extends P { m() { return super.m() } }
       var v = [new P(1), new Q(2)], out = [], run = () => v.reduce((n, p) => n + p.m(), 0);
       var write = (...rest) => { run(); run(); out.push(JSON.stringify(v, ...rest)) };
       write(); write(['a', 'b']); P.prototype.b = 3; write(['a', 'b']); write();
       P.prototype.toJSON = function () { return this.m() + '!' }; write();
       delete P.prototype.toJSON; write();
       v = [v[0], P.prototype, Q.prototype]; run = () => v[0].m(); write();
       out.join(' ')",
    )
    == "'[{\"a\":1},{\"a\":2}] [{\"a\":1},{\"a\":2}] [{\"a\":1,\"b\":3},{\"a\":2,\"b\":3}] [{\"a\":1},{\"a\":2}] [\"1!\",\"2!\"] [{\"a\":1},{\"a\":2}] [{\"a\":1},{\"b\":3},{}]'"
}

pub fn indented_test() {
  assert eval_string(
      "var v = { a: [1, 'x', [], {}, [[2]]], 'q\"': { b: null, u: undefined }, f() {} };
       [JSON.stringify(v, null, 2), JSON.stringify([v.a, v.a], null, '--é'),
        JSON.stringify({ u: undefined }, null, 1), JSON.stringify(5, null, 1)].join('|')",
    )
    == "'{\\n  \"a\": [\\n    1,\\n    \"x\",\\n    [],\\n    {},\\n    [\\n      [\\n        2\\n      ]\\n    ]\\n  ],\\n  \"q\\\\\"\": {\\n    \"b\": null\\n  }\\n}|[\\n--é[\\n--é--é1,\\n--é--é\"x\",\\n--é--é[],\\n--é--é{},\\n--é--é[\\n--é--é--é[\\n--é--é--é--é2\\n--é--é--é]\\n--é--é]\\n--é],\\n--é[\\n--é--é1,\\n--é--é\"x\",\\n--é--é[],\\n--é--é{},\\n--é--é[\\n--é--é--é[\\n--é--é--é--é2\\n--é--é--é]\\n--é--é]\\n--é]\\n]|{}|5'"
}

pub fn listed_keys_test() {
  assert eval_string(
      "class P { constructor() { this.b = 1; this.a = 2; this.c = 3 } get g() { return 4 } }
       var v = { a: 1, 1: 'one', b: { b: 2, d: 3 }, list: [new P(), { c: 1 }] };
       [JSON.stringify(v, ['b', 'a', 1, 'b', 'list']), JSON.stringify(v, ['list', 'g', 'c']),
        JSON.stringify(v, []), JSON.stringify([v], ['a', 'toString'], 1),
        JSON.stringify(Object.create({ up: 1 }), ['up'])].join('|')",
    )
    == "'{\"b\":{\"b\":2},\"a\":1,\"1\":\"one\",\"list\":[{\"b\":1,\"a\":2},{}]}|{\"list\":[{\"g\":4,\"c\":3},{\"c\":1}]}|{}|[\\n {\\n  \"a\": 1\\n }\\n]|{\"up\":1}'"
}

pub fn dates_test() {
  assert eval_string(
      "var d = new Date(1e12), v = { d, list: [new Date(-1), new Date(NaN), new Date(1e15)] };
       class Day extends Date {}
       var out = [JSON.stringify(v), JSON.stringify([new Day(0)])];
       Date.prototype.toISOString = function () { return 'iso' }; out.push(JSON.stringify(d));
       Date.prototype.toJSON = () => 'json'; out.push(JSON.stringify([d]));
       delete Date.prototype.toJSON; out.push(JSON.stringify([d]));
       out.join('|')",
    )
    == "'{\"d\":\"2001-09-09T01:46:40.000Z\",\"list\":[\"1969-12-31T23:59:59.999Z\",null,\"+033658-09-27T01:46:40.000Z\"]}|[\"1970-01-01T00:00:00.000Z\"]|\"iso\"|[\"json\"]|[{}]'"
}

pub fn circles_and_repeats_test() {
  assert eval_string(
      "var same = { x: 1 }, root = {}, at = root;
       for (var i = 0; i < 100; i++) at = at.next = { same };
       var fine = JSON.stringify(root).length; at.next = root;
       var out = [JSON.stringify([same, same, { same }]), fine];
       for (var v of [root, [root], at]) {
         try { JSON.stringify(v) } catch (e) { out.push(e.name) } }
       out.join('|')",
    )
    == "'[{\"x\":1},{\"x\":1},{\"same\":{\"x\":1}}]|2401|TypeError|TypeError|TypeError'"
}

pub fn numbers_test() {
  assert eval_string(
      "var show = x => Object.is(x, -0) ? '-0' : String(x);
       [JSON.parse('[0,-0,-1,0.5,-0.25,-0.0,1.10,12.0,3e2,-1.5e-3,0.1E+2,1e400,-1e400]')
          .map(show).join(),
        JSON.parse('[123456789012.345,0.1234567890123456,5e-324,99999999999999.9,0.30000000000000004,12345678901234567890.5]')
          .map(show).join(),
        ['-', '01', '-01', '1.', '.5', '1e', '1.5e+', '--1', '-a', '[1.2.3]', '0.']
          .map(t => { try { return JSON.parse(t) } catch (e) { return e.name[0] } }).join('')
       ].join('|')",
    )
    == "'0,-0,-1,0.5,-0.25,-0,1.1,12,300,-0.0015,10,Infinity,-Infinity|123456789012.345,0.1234567890123456,5e-324,99999999999999.9,0.30000000000000004,12345678901234567000|SSSSSSSSSSS'"
}

pub fn reviver_test() {
  assert eval_string(
      "var text = '{\"a\":[1,2.50,\"x\"],\"b\":{\"c\":null},\"1\":true,\"a2\":-0}', log = [];
       var same = JSON.parse(text, function (k, v, c) {
         log.push(k + ':' + (c.source ?? typeof v)); return v });
       [JSON.stringify(same), log.join(' '),
        JSON.stringify(JSON.parse(text, (k, v) => typeof v === 'number' ? v * 2 : v)),
        JSON.stringify(JSON.parse(text, (k, v) => k === 'c' || k === '1' ? undefined : v)),
        JSON.stringify(JSON.parse('[1,2,3]', function (k, v) {
          if (k === '0') { this[1] = 9; this.push(4) } return v })),
        JSON.stringify(JSON.parse('{\"a\":1,\"b\":2}', function (k, v) {
          if (k === 'a') Object.defineProperty(this, 'b', { value: 5, writable: true,
            configurable: true, enumerable: false }); return v })),
        JSON.stringify(JSON.parse('{\"a\":1,\"a\":2}', (k, v, c) => c.source ? c.source + v : v))
       ].join('|')",
    )
    == "'{\"1\":true,\"a\":[1,2.5,\"x\"],\"b\":{\"c\":null},\"a2\":0}|1:true 0:1 1:2.50 2:\"x\" a:object c:null b:object a2:-0 :object|{\"1\":true,\"a\":[2,5,\"x\"],\"b\":{\"c\":null},\"a2\":0}|{\"a\":[1,null,\"x\"],\"b\":{},\"a2\":0}|[1,9,3,4]|{\"a\":1,\"b\":5}|{\"a\":\"22\"}'"
}

pub fn dictionaries_test() {
  assert eval_string(
      "var bare = Object.create(null); bare.b = 1; bare.a = [Object.create(null)];
       var mixed = { x: 1, 10: 'ten', y: 2, 4294967294: 'last', 2: 'two', 4294967295: 'name', '01': 0, 'q\\n': 3 };
       delete mixed.y; mixed.y = 4;
       Object.defineProperty(mixed, 'z', { value: 5, enumerable: false });
       mixed[Symbol('s')] = 6; mixed.f = () => 1; mixed.u = undefined;
       var got = { get a() { return 7 }, b: 8 }; delete got.b;
       var many = {}; for (var i = 0; i < 40; i++) many['k' + (i * 7 % 40)] = i; delete many.k7;
       [bare, mixed, [mixed, bare], got, many].map(v => JSON.stringify(v)).concat(
         JSON.stringify(mixed, null, 1), JSON.stringify(mixed, ['y', 2, 'x', 'z', 'none'])).join(' ')",
    )
    == "'{\"b\":1,\"a\":[{}]} {\"2\":\"two\",\"10\":\"ten\",\"4294967294\":\"last\",\"x\":1,\"4294967295\":\"name\",\"01\":0,\"q\\\\n\":3,\"y\":4} [{\"2\":\"two\",\"10\":\"ten\",\"4294967294\":\"last\",\"x\":1,\"4294967295\":\"name\",\"01\":0,\"q\\\\n\":3,\"y\":4},{\"b\":1,\"a\":[{}]}] {\"a\":7} {\"k0\":0,\"k14\":2,\"k21\":3,\"k28\":4,\"k35\":5,\"k2\":6,\"k9\":7,\"k16\":8,\"k23\":9,\"k30\":10,\"k37\":11,\"k4\":12,\"k11\":13,\"k18\":14,\"k25\":15,\"k32\":16,\"k39\":17,\"k6\":18,\"k13\":19,\"k20\":20,\"k27\":21,\"k34\":22,\"k1\":23,\"k8\":24,\"k15\":25,\"k22\":26,\"k29\":27,\"k36\":28,\"k3\":29,\"k10\":30,\"k17\":31,\"k24\":32,\"k31\":33,\"k38\":34,\"k5\":35,\"k12\":36,\"k19\":37,\"k26\":38,\"k33\":39} {\\n \"2\": \"two\",\\n \"10\": \"ten\",\\n \"4294967294\": \"last\",\\n \"x\": 1,\\n \"4294967295\": \"name\",\\n \"01\": 0,\\n \"q\\\\n\": 3,\\n \"y\": 4\\n} {\"y\":4,\"2\":\"two\",\"x\":1,\"z\":5}'"
}

pub fn space_test() {
  assert eval_string(
      "var v = { a: [1, 'two    spaces', { b: null }, [], {}], c: -1.5, d: { e: [[true]] } };
       var same = [1, 2, 3, 4, 5, 8, 10, ' ', '\\t', '\\t   '].every(gap =>
         JSON.stringify(JSON.parse(JSON.stringify(v, null, gap))) === JSON.stringify(v));
       var pad = '\\r\\n\\t         ', bad = ['\\u00a0', '\\v', '\\f', '    x'];
       [same, JSON.stringify(JSON.parse(pad + '[' + pad + '1' + pad + ',' + pad + '{' + pad + '\"a\"' + pad + ':' + pad + '2' + pad + '}' + pad + ']' + pad)),
        bad.map(s => ['[' + s + ']', '[1' + s + ']', '{' + s + '}', '{\"a\"' + s + ':1}', s + '1', '1' + s].map(t => {
          try { JSON.parse(t); return 'ok' } catch (e) { return e.name[0] } }).join('')).join()].join(' ')",
    )
    == "'true [1,{\"a\":2}] SSSSSS,SSSSSS,SSSSSS,SSSSSS'"
}

pub fn escapes_test() {
  assert eval_string(
      "const bits = ['a', 'é', '漢', '😀', '\"', '\\\\', '/', '\\n', '\\t', '\\r', '\\b', '\\f', '\\0', '\\x1f', ' and some words '];
       const short = { '\"': '\\\\\"', '\\\\': '\\\\\\\\', '\\n': '\\\\n', '\\t': '\\\\t', '\\r': '\\\\r', '\\b': '\\\\b', '\\f': '\\\\f', '\\0': '\\\\u0000', '\\x1f': '\\\\u001f' };
       const unit = c => '\\\\u' + c.charCodeAt(0).toString(16).padStart(4, '0');
       let wrong = 0, seed = 5;
       for (let size = 0; size < 90; size++) for (let round = 0; round < 8; round++) {
         let text = '', plain = '', units = '';
         for (let i = 0; i < size; i++) {
           seed = seed * 48271 % 2147483647;
           const bit = bits[seed % bits.length];
           text += bit; plain += short[bit] ?? bit;
           for (const c of bit) units += c === '😀' ? '\\\\uD83d\\\\uDe00' : unit(c);
         }
         if (JSON.stringify(text) !== `\"${plain}\"` || JSON.parse(`\"${plain}\"`) !== text || JSON.parse(`\"${units}\"`) !== text
             || JSON.stringify([text], (k, v) => v) !== `[\"${plain}\"]` || JSON.parse(`{\"${units}\":1}`)[text] !== 1) wrong++;
       }
       const bad = ['\\\\x', '\\\\', '\\\\u12', '\\\\u12g4', '\\\\ud83d\\\\u12', 'x\\\\n\\u0001', 'x\\\\n'].map(t => { try { return JSON.parse('\"' + t) } catch (e) { return e.name } });
       [wrong, ...bad].join()",
    )
    == "'0,SyntaxError,SyntaxError,SyntaxError,SyntaxError,SyntaxError,SyntaxError,SyntaxError'"
}

// what a text holds goes to the heap a thousand at a time, next to what was there and
// before what comes later
pub fn long_lists_of_records_test() {
  assert eval_string(
      "var before = { b: 1 }, out = [];
       for (var n of [1, 3, 4, 15, 16, 17, 340, 1500]) {
         var made = Array.from({ length: n }, (_, i) =>
           i % 7 === 3 ? { at: [i], id: -i } : i % 7 === 5 ? { id: i, name: 'n', at: [] } : { id: i, at: [i, { deep: i }] });
         var text = JSON.stringify(made), back = JSON.parse(text), after = { a: n };
         back.forEach((o, i) => { if (o.at[0] !== made[i].at[0] || o.id !== made[i].id) out.push('wrong ' + i) });
         back[0].id = after;
         out.push(JSON.stringify(back.slice(1)) === JSON.stringify(made.slice(1)), back[0].id.a === n, before.b);
       }
       out.join()",
    )
    == "'" <> string.join(list.repeat("true,true,1", 8), ",") <> "'"
}

pub fn records_with_the_same_last_key_test() {
  assert eval_string(
      "var record = ['{\"a\":1,\"z\":2}', '{\"b\":1,\"z\":-2}', '{\"z\":3}', '{\"a\":1,\"b\":2,\"z\":4}', '{\"b\":1,\"a\":2,\"z\":5}', '{\"a\":1,\"a\":2,\"z\":6}'];
       var text = '[' + Array.from({ length: 60 }, (_, i) => record[i * 7 % 13 % 6]).join() + ']';
       var back = JSON.parse(text);
       [back.length, [...new Set(back.map((o) => JSON.stringify(o)))].join(' ')].join(' ')",
    )
    == "'60 {\"a\":1,\"z\":2} {\"b\":1,\"z\":-2} {\"z\":3} {\"a\":1,\"b\":2,\"z\":4} {\"b\":1,\"a\":2,\"z\":5} {\"a\":2,\"z\":6}'"
}

pub fn arrays_of_pairs_test() {
  assert eval_string(
      "var o = Object.fromEntries(Array.from({ length: 40 }, (_, i) => ['k' + i, i]));
       var all = Object.entries(o), m = new Map(all), spread = [...m];
       all[1].push('more'); spread[2][1] = 'other';
       [all.length, all[39].join(':'), all[1].join(), spread.length, spread[1].join(), spread[2].join(),
        m.get('k2'), [...m.entries()][39].join(':'), [...new Set([5, 6]).entries()].join(':'), Object.entries('hé').join(':')].join(' ')",
    )
    == "'40 k39:39 k1,1,more 40 k1,1 k2,other 2 k39:39 5,5:6,6 0,h:1,é'"
}

pub fn numbers_of_many_digits_test() {
  assert eval_string(
      "[
         '123456789012345', '-999999999999999', '1000000000000000', '1234567890123456', '9007199254740993',
         '-98765432109876543210', '7' + '0'.repeat(90), '1'.repeat(309) + '.5', '1'.repeat(400), '-' + '1'.repeat(400),
         '[' + '12345678901234567890,'.repeat(2) + '1]',
       ].map((s) => JSON.parse(s)).join(' ')",
    )
    == "'123456789012345 -999999999999999 1000000000000000 1234567890123456 9007199254740992 -98765432109876540000 7e+90 1.1111111111111112e+308 Infinity -Infinity 12345678901234567000,12345678901234567000,1'"
}
