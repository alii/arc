//// elements read and written where there is none, arrays cut by their length,
//// and for-in. Expected strings are what Node prints

import arc/engine.{Returned}

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

pub fn absent_elements_ask_the_prototypes_test() {
  assert run(
      "
  const seen = [], up = { 1: 'up', '-1': 'minus', get 4() { return this.length } };
  const over = a => Object.setPrototypeOf(a, Object.assign(Object.create(Array.prototype), { 1: 'over' }));
  const args = function () { return arguments };
  for (const a of [[0, , 2], over([0, , 2]), Object.setPrototypeOf([0, , 2], up), args(0), args.call(0, 0, 1, 2),
                   Object.setPrototypeOf([7], [8, 9]), [0, , 2].slice(1)]) {
    seen.push([a[0], a[1], a[2], a[3], a[4], a[-1], a[1.5], a[4294967295], a['-1']].join());
  }
  Array.prototype[3] = 'late';
  seen.push([[0, 1][3], args(1)[3]].join());
  delete Array.prototype[3];
  Object.prototype[3] = 'later';
  seen.push([[0, 1][3], args(1)[3]].join());
  seen.join('|')
  ",
    )
    == "'0,,2,,,,,,|0,over,2,,,,,,|0,up,2,,3,minus,,,minus|0,,,,,,,,|0,1,2,,,,,,|7,9,,,,,,,|,2,,,,,,,|late,|later,later'"
}

pub fn odd_numbers_as_keys_test() {
  assert run(
      "
  const seen = [];
  for (const o of [[1, 2], {}, { a: 1 }, function () {}]) {
    for (const k of [-1, 1.5, 4294967295, 1e21, -0, NaN]) { o[k] = String(k); o[k] += '!'; }
    seen.push(Object.keys(o).join() + ':' + Object.keys(o).map(k => o[k]).join());
  }
  const fixed = Object.freeze([1]), closed = Object.preventExtensions([1]);
  fixed[-1] = closed[-1] = 1; fixed[0.5] = closed[0.5] = 1;
  seen.push(Object.getOwnPropertyNames(fixed) + Object.getOwnPropertyNames(closed));
  try { (function () { 'use strict'; closed[-1] = 1 })() } catch (e) { seen.push(e.name) }
  seen.join('|')
  ",
    )
    == "'0,1,-1,1.5,4294967295,1e+21,NaN:0!,2,-1!,1.5!,4294967295!,1e+21!,NaN!|0,-1,1.5,4294967295,1e+21,NaN:0!,-1!,1.5!,4294967295!,1e+21!,NaN!|0,a,-1,1.5,4294967295,1e+21,NaN:0!,1,-1!,1.5!,4294967295!,1e+21!,NaN!|0,-1,1.5,4294967295,1e+21,NaN:0!,-1!,1.5!,4294967295!,1e+21!,NaN!|0,length0,length|TypeError'"
}

pub fn writing_a_length_test() {
  assert run(
      "
  const seen = [], t = f => { try { f() } catch (e) { seen.push(e.name) } };
  const long = []; for (let i = 0; i < 300; i++) long[i] = i;
  const queue = [1, 2, 3, 4]; queue.shift();
  const sparse = []; sparse[5000000] = 1;
  for (const a of [[1, 2, 3], [1, , 3], long, queue, sparse, class extends Array {}.of(1, 2, 3)]) {
    a.length = 2; seen.push(a.join() + a.length);
    a.length = 4; seen.push(a.join() + a.length + (3 in a));
    a[1] = 9; a.length = 0; seen.push(a.join() + a.length);
    a.push(5); seen.push(a.join() + a.length);
  }
  const fixed = Object.defineProperty([1, 2], 'length', { writable: false });
  fixed.length = 0; t(() => { 'use strict'; fixed.length = 0 });
  const stuck = Object.defineProperty([1, 2, 3], 1, { configurable: false });
  stuck.length = 0; t(() => { 'use strict'; stuck.length = 1 });
  seen.push(fixed.length, stuck.length, Object.freeze([1]).length = 0);
  for (const n of [-1, 1.5, 4294967296, NaN, {}]) t(() => { [].length = n });
  const odd = [1, 2, 3]; odd.length = '1'; odd.length = { valueOf: () => 2 }; seen.push(odd.length);
  seen.join('|')
  ",
    )
    == "'1,22|1,2,,4false|0|51|1,2|1,,,4false|0|51|0,12|0,1,,4false|0|51|2,32|2,3,,4false|0|51|,2|,,,4false|0|51|1,22|1,2,,4false|0|51|TypeError|TypeError|2|2|0|RangeError|RangeError|RangeError|RangeError|RangeError|2'"
}

pub fn for_in_key_order_test() {
  assert run(
      "
  const seen = [], keys = o => { const r = []; for (const k in o) r.push(k); seen.push(r.join()) };
  class A { constructor() { this.x = 1; this.a = 2 } m() {} }
  class B extends A { constructor() { super(); this.b = 3 } get x2() { return 1 } }
  const a = new A, b = new B, hides = Object.defineProperty(Object.create({ p: 1, q: 2 }), 'p', { value: 1 });
  const extra = [1, , 3]; extra.name = 1; extra['-1'] = 1;
  const all = () => [a, b, hides, { b: 1, a: 1, 2: 1, 1: 1 }, [4, 5], [4, , 6], extra, new String('ab'), Object.create(null),
    Object.create(a), Object.create([1, 2]), function () {}, new Uint8Array(2), new Map, 1, null].forEach(keys);
  all();
  A.prototype.late = 1; Array.prototype.more = 1;
  all();
  delete Array.prototype.more; Object.prototype.any = 1;
  all();
  seen.join('|')
  ",
    )
    == "'x,a|x,a,b|q|1,2,b,a|0,1|0,2|0,2,name,-1|0,1||x,a|0,1||0,1||||x,a,late|x,a,b,late|q|1,2,b,a|0,1,more|0,2,more|0,2,name,-1,more|0,1||x,a,late|0,1,more||0,1||||x,a,late,any|x,a,b,late,any|q,any|1,2,b,a,any|0,1,any|0,2,any|0,2,name,-1,any|0,1,any||x,a,late,any|0,1,any|any|0,1,any|any|any|'"
}

pub fn past_the_end_and_in_test() {
  assert run(
      "
  const seen = [], strs = ['', 'ab', 'aéb', 'x'.repeat(300) + 'y'];
  const at = () => seen.push(strs.map(s => [s[s.length], s[0], s[7000], s[-1], s[1.5], s[4294967295]].join()).join('/'));
  const has = a => seen.push([0, 1, 2, 3, 7, '1', -1, 'length'].map(k => +(k in a)).join(''));
  const all = () => { at(); [[], [1, , 3], [0, 1, 2, 3], Object.assign([1], { x: 1 }), (function () { return arguments })(1, 2), { 1: 1 }, new Uint8Array(2), new String('abc')].forEach(has) };
  all();
  String.prototype[7000] = 'far'; Array.prototype[7] = 1;
  all();
  delete String.prototype[7000]; delete Array.prototype[7];
  Object.prototype[2] = 'two';
  all();
  delete Object.prototype[2];
  Object.defineProperty(String.prototype, 7000, { get() { 'use strict'; return typeof this }, configurable: true });
  at();
  delete String.prototype[7000];
  all();
  seen.join('|')
  ",
    )
    == "',,,,,/,a,,,,/,a,,,,/,x,,,,|00000001|10100001|11110101|10000001|11000101|01000100|11000101|11100101|,,far,,,/,a,far,,,/,a,far,,,/,x,far,,,|00001001|10101001|11111101|10001001|11000101|01000100|11000101|11100101|,,,,,/two,a,,,,/,a,,,,/,x,,,,|00100001|10100001|11110101|10100001|11100101|01100100|11000101|11100101|,,string,,,/,a,string,,,/,a,string,,,/,x,string,,,|,,,,,/,a,,,,/,a,,,,/,x,,,,|00000001|10100001|11110101|10000001|11000101|01000100|11000101|11100101'"
}

pub fn order_of_own_keys_test() {
  assert run(
      "
  const seen = [], s1 = Symbol('s1'), s2 = Symbol('s2');
  const keys = o => seen.push(Reflect.ownKeys(o).map(String).join());
  const many = {}; for (let i = 40; i > 0; i--) { many['k' + i % 7 + i] = i; many[i * 3] = i; if (i % 9 == 0) many[i % 2 ? s1 : s2] = 1 }
  keys(many); delete many.k21; many.k21 = 1; delete many[s2]; many[s2] = 1; delete many[3]; many[3] = 0; keys(many);
  const list = [1, 2, , 4]; list.b = 1; list[s1] = 1; list.a = 2;
  Object.defineProperty(list, 3, { get() {}, configurable: true }); Object.defineProperty(list, 1, { enumerable: false }); keys(list);
  Object.defineProperty(list, 'length', { writable: false }); keys(list);
  const text = Object.assign(new String('héy'), { z: 1, 9: 1, 4: 2, [s2]: 1 }); keys(text);
  class P { #a = 1; #m() {} b = 2; 7 = 3; get c() { return 1 } static #q = 1; static r = 2 }
  keys(new P); keys(P); keys(P.prototype); keys(Object.freeze(Object.assign(new P, { 1: 1, a: 1 })));
  keys((function () { return arguments })(1, 2)); keys(Object.assign(new Uint8Array(3), { q: 1, [s1]: 2 }));
  keys(Object.assign((a) => 1, { 2: 1, x: 1 })); keys(Object.defineProperties({}, { y: { get() {} }, 1: { get() {} }, x: { value: 1 }, 0: { value: 1 } }));
  seen.join('|')
  ",
    )
    == "'3,6,9,12,15,18,21,24,27,30,33,36,39,42,45,48,51,54,57,60,63,66,69,72,75,78,81,84,87,90,93,96,99,102,105,108,111,114,117,120,k540,k439,k338,k237,k136,k035,k634,k533,k432,k331,k230,k129,k028,k627,k526,k425,k324,k223,k122,k021,k620,k519,k418,k317,k216,k115,k014,k613,k512,k411,k310,k29,k18,k07,k66,k55,k44,k33,k22,k11,Symbol(s2),Symbol(s1)|3,6,9,12,15,18,21,24,27,30,33,36,39,42,45,48,51,54,57,60,63,66,69,72,75,78,81,84,87,90,93,96,99,102,105,108,111,114,117,120,k540,k439,k338,k237,k136,k035,k634,k533,k432,k331,k230,k129,k028,k627,k526,k425,k324,k223,k122,k021,k620,k519,k418,k317,k216,k115,k014,k613,k512,k411,k310,k29,k18,k07,k66,k55,k44,k33,k22,k11,k21,Symbol(s1),Symbol(s2)|0,1,3,length,b,a,Symbol(s1)|0,1,3,length,b,a,Symbol(s1)|0,1,2,4,9,length,z,Symbol(s2)|7,b|length,name,prototype,r|constructor,c|1,7,b,a|0,1,length,callee,Symbol(Symbol.iterator)|0,1,2,q,Symbol(s1)|2,length,name,x|0,1,y,x'"
}
