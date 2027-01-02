//// Names, symbols and private names share an object's one table, so these look at
//// what may not show: their order, who can see them, and keys that hash alike.

import arc/engine.{Returned}
import arc/rt/limits

const start =
  "
  var out = [];
  const log = (...v) => { out.push(v.join(' ')); };
  const a = Symbol('a'), b = Symbol('b'), c = Symbol('c');
"

fn logged(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(engine.new(), start <> source <> ";out.join(', ')")
  engine.inspect(eng, value)
}

pub fn symbols_are_listed_after_names_test() {
  assert logged(
      "const o = { b: 1, [a]: 2, 7: 3, [Symbol.iterator]: 4, c: 5, 2: 6 };
  o[b] = 7; o.d = 8; delete o[a]; o[a] = 9;
  log(Reflect.ownKeys(o).map(String).join());
  log(Object.keys(o).join(), Object.getOwnPropertyNames(o).join(), Object.getOwnPropertySymbols(o).map(String).join());
  let seen = ''; for (const k in o) seen += k; log(seen);
  log(JSON.stringify(o), Object.entries(o).join(), Object.values(o).join());
  const copy = { ...o, [b]: 'mine' }, { [a]: taken, b: one, ...rest } = copy;
  log(Reflect.ownKeys(copy).map(String).join(), copy[b], taken, one, Reflect.ownKeys(rest).map(String).join());
  log(Reflect.ownKeys(Object.assign([1], o)).map(String).join());",
    )
    == "'2,7,b,c,d,Symbol(Symbol.iterator),Symbol(b),Symbol(a), 2,7,b,c,d 2,7,b,c,d Symbol(Symbol.iterator),Symbol(b),Symbol(a), 27bcd, {\"2\":6,\"7\":3,\"b\":1,\"c\":5,\"d\":8} 2,6,7,3,b,1,c,5,d,8 6,3,1,5,8, 2,7,b,c,d,Symbol(Symbol.iterator),Symbol(b),Symbol(a) mine 9 1 2,7,c,d,Symbol(Symbol.iterator),Symbol(b), 0,2,7,length,b,c,d,Symbol(Symbol.iterator),Symbol(b),Symbol(a)'"
  assert logged(
      "const big = {};
  for (let i = 0; i < 80; i++) { big[Symbol(i)] = i; big['k' + i] = i; }
  big[a] = 'a';
  log(Object.getOwnPropertySymbols(big).length, Object.keys(big).length, big[a], big[b]);
  log(Object.getOwnPropertySymbols({ ...big }).pop().toString(), a in big, b in big, delete big[a], a in big);",
    )
    == "'81 80 a , Symbol(a) true false true false'"
}

pub fn registered_symbols_with_the_same_hash_are_different_keys_test() {
  assert logged(
      "const x = Symbol.for('ksjeg0Fdv'), y = Symbol.for('blgsn3988');
  const o = { [x]: 1, [y]: 2, ksjeg0Fdv: 3, blgsn3988: 4 };
  const read = (o, k) => o[k];
  for (const k of [x, y, 'ksjeg0Fdv', 'blgsn3988', x]) log(read(o, k), k in o);
  delete o[x];
  log(o[x], o[y], x === Symbol.for('ksjeg0Fdv'), x === y, new Map([[x, 1]]).has(y));
  const table = {}; for (let i = 0; i < 70; i++) table[i % 2 ? 'k' + i : Symbol(i)] = i;
  table[x] = 'x'; table[y] = 'y'; table.ksjeg0Fdv = 'z';
  log(table[x], table[y], table.ksjeg0Fdv, table.blgsn3988, delete table[x], table[x], table[y]);",
    )
    == "'1 true, 2 true, 3 true, 4 true, 1 true,  2 true false false, x y z  true  y'"
}

pub fn symbol_writes_ask_the_prototypes_test() {
  assert logged(
      "const top = { set [a](v) { log('set', v, Object.keys(this).join()); }, get [b]() { return 'got'; } };
  Object.defineProperty(top, c, { value: 'fixed', writable: false });
  const write = (o, k, v) => { 'use strict'; try { o[k] = v; } catch (e) { log(e.name); } return o[k]; };
  for (const make of [() => Object.create(top), () => Object.assign(Object.create(top), { n: 1 })]) {
    const o = make();
    log(write(o, a, 1), write(o, b, 2), write(o, c, 3), Reflect.ownKeys(o).map(String).join());
  }
  const o = {};
  log(write(o, a, 1), write(o, a, 2)); Object.setPrototypeOf(o, top); log(write(o, a, 3), write(o, b, 4));
  log(write(Object.freeze({ [a]: 1 }), a, 2), write(Object.seal({ [a]: 1 }), b, 2), write(Object.preventExtensions({}), a, 2));
  log(write(5, a, 1), write('s', Symbol.iterator, 1) === ''[Symbol.iterator]);",
    )
    == "'set 1 , TypeError, TypeError,  got fixed , set 1 n, TypeError, TypeError,  got fixed n, 1 2, TypeError, 3 got, TypeError, TypeError, TypeError, 1  , TypeError, TypeError,  true'"
  assert logged(
      "const proto = {}, objects = [Object.create(proto), Object.assign(Object.create(proto), { n: 1 })];
  const write = (o, v) => { o[a] = v; return o[a]; };
  log(objects.map(o => write(Object.create(proto), 1)).join());
  Object.defineProperty(proto, a, { set(v) { log('now', v); }, configurable: true });
  log(objects.map(o => write(o, 2)).join());
  delete proto[a];
  log(objects.map(o => write(o, 3)).join());",
    )
    == "'1,1, now 2, now 2, ,, 3,3'"
}

pub fn symbols_found_by_the_engine_can_change_test() {
  assert logged(
      "class Even { static [Symbol.hasInstance](n) { return n % 2 === 0; } }
  const is = v => v instanceof Even;
  log(is(2), is(3));
  Object.defineProperty(Even, Symbol.hasInstance, { value: () => 'yes' });
  log(is(3)); delete Even[Symbol.hasInstance]; log(is(2), is(new Even));
  const list = o => [...o].join('');
  const l = [1, 2];
  log(list(l)); l[Symbol.iterator] = function* () { yield 9; }; log(list(l)); delete l[Symbol.iterator]; log(list(l));
  const tag = o => Object.prototype.toString.call(o);
  const t = { n: 1 }; log(tag(t)); t[Symbol.toStringTag] = 'T'; log(tag(t)); delete t[Symbol.toStringTag]; log(tag(t));
  const p = { valueOf: () => 1 }; log(p + 1); p[Symbol.toPrimitive] = () => 5; log(p + 1);",
    )
    == "'true false, true, false true, 12, 9, 12, [object Object], [object T], [object Object], 2, 6'"
}

pub fn private_names_stay_hidden_test() {
  assert logged(
      "class Return { constructor(o) { return o; } }
  class Stamp extends Return {
    #count = 0; #text = 'x';
    #next() { return ++this.#count; }
    static next(o) { return o.#next(); } static has(o) { return #count in o; }
    static set(o, v) { o.#count = v; o.#text += v; return o.#text; }
  }
  const many = {}; for (let i = 0; i < 70; i++) many['k' + i] = i;
  const hosts = { plain: { z: 1 }, array: [1, 2], call() {}, many, map: new Map(), bare: Object.create(null), date: new Date(0) };
  for (const [name, o] of Object.entries(hosts)) {
    const keys = Reflect.ownKeys(o).length;
    log(name, Stamp.has(o)); new Stamp(o);
    log(Stamp.next(o), Stamp.next(o), Stamp.set(o, 7), Stamp.next(o), Stamp.has(o), Reflect.ownKeys(o).length - keys);
    o.late = 1; log(Stamp.next(o), o.late, delete o.late, Stamp.next(o), Stamp.has({ ...o }), Stamp.has(Object.create(o)));
    Object.freeze(o); log(Stamp.next(o), JSON.stringify(Object.keys(o)).length);
  }",
    )
    == "'plain false, 1 2 x7 8 true 0, 9 1 true 10 false false, 11 5, array false, 1 2 x7 8 true 0, 9 1 true 10 false false, 11 9, call false, 1 2 x7 8 true 0, 9 1 true 10 false false, 11 2, many false, 1 2 x7 8 true 0, 9 1 true 10 false false, 11 411, map false, 1 2 x7 8 true 0, 9 1 true 10 false false, 11 2, bare false, 1 2 x7 8 true 0, 9 1 true 10 false false, 11 2, date false, 1 2 x7 8 true 0, 9 1 true 10 false false, 11 2'"
  assert logged(
      "class Counter { static #count = 0; static #log = []; static up(by) { this.#count += by; Counter.#log.push(by); return this.#count + ':' + Counter.#log; } }
  log(Counter.up(1), Counter.up(2));
  class Sub extends Counter {}
  try { Sub.up(1); } catch (e) { log(e.name); }
  const makes = () => class { #v = 1; static get(o) { return o.#v; } };
  const One = makes(), Two = makes();
  log(One.get(new One), Two.get(new Two)); try { One.get(new Two); } catch (e) { log(e.name); }
  class Outer { #v = 'outer'; inner = new (class { #v = 'inner'; both(o) { return this.#v; } }); static out(o) { return o.#v + o.inner.both(); } }
  log(Outer.out(new Outer));",
    )
    == "'1:1 3:1,2, TypeError, 1 1, TypeError, outerinner'"
}

pub fn making_keys_without_end_test() {
  assert logged(
      "const read = o => { let n = 0; for (const s of Object.getOwnPropertySymbols(o)) n += o[s]; return n; };
  let total = 0;
  for (let i = 0; i < 5000; i++) { const s = Symbol(i), o = { [s]: i, n: 1 }; o[Symbol()] = 1; o[s]++; total += read(o) + o.n; }
  log(total);
  total = 0;
  for (let i = 0; i < 3000; i++) { const C = class { #v = i; #w = 1; up() { return this.#v += this.#w; } }, o = new C; o.up(); total += o.up(); }
  log(total);",
    )
    == "'12512500, 4504500'"
}

pub fn keys_made_while_running_get_a_bounded_number_of_shapes_test() {
  let assert Ok(#(Returned(_), eng)) =
    engine.eval(
      engine.new(),
      "for (let i = 0; i < 9000; i++) { const o = { [Symbol(i)]: i }; o.n = 1; }",
    )
  assert engine.agent(eng).store.next_shape <= limits.shapes_to_spare + 2
}

// what isn't text yet is a name all the same, and so is whatever a primitive is
// asked for
pub fn values_as_names_test() {
  assert logged(
      "
  (function () {
  var o = { undefined: 1, null: 2, true: 3, false: 4 }, none;
  out.push(o[none], o[null], o[true], o[false], [7][none], none in o, null in {});
  o = {}; o[none] = 5; o[null] = 6; o[true] = 7; o[none] += 1; delete o[true];
  out.push(JSON.stringify(o), o[5 < 4]);
  for (var p of [true, false, 5, 'text', Symbol.iterator])
    out.push(typeof p['toString'], p['no' + 1], p[9], p[none], typeof p[Symbol.toPrimitive]);
  Object.defineProperty(Boolean.prototype, 'me', { get() { 'use strict'; return typeof this; }, configurable: true });
  Number.prototype[3] = 'three'; Boolean.prototype[none] = 'no name';
  out.push(true.me, false['me'], 5[3], 5['3'], 5[4], true[none]);
  delete Boolean.prototype.me; delete Number.prototype[3]; delete Boolean.prototype[none];
  out.push(5[3], true[none]);
  })()",
    )
    == "'1, 2, 3, 4, , true, false, {\"undefined\":6,\"null\":6}, , function, , , , undefined, function, , , , undefined, function, , , , undefined, function, , , , undefined, function, , , , function, boolean, boolean, three, three, , no name, , '"
}

pub fn new_names_for_arrays_and_literals_test() {
  assert logged(
      "
  (function () {
  var show = function (o) { return Reflect.ownKeys(o).map(function (k) { return String(k) + o[k]; }).join(' '); };
  for (var i = 0; i < 2; i++) {
    var a = [1, 2]; a.index = i; a.push(3); a.input = 'in'; out.push(show(a) + a);
    var l = { a: 1, b: 2 }; l['c' + i] = 3; l.a = 4; delete l.b; l['b'] = 5; out.push(show(l));
    var n = Object.create(null); n.z = 1; n['y' + i] = 2; out.push(show(n) + Object.getPrototypeOf(n));
    var locked = Object.preventExtensions({ a: 1 }); locked['q' + i] = 1; out.push(show(locked));
    var set = 0, up = { set named(v) { set = v; } }, low = Object.create(up), list = [1];
    low['na' + 'med'] = 8; Object.setPrototypeOf(list, up); list.named = 9; out.push(show(low) + show(list) + set);
    var shut = Object.freeze([1]); shut.name = 1; out.push(show(shut));
  }
  })()",
    )
    == "'01 12 23 length3 index0 inputin1,2,3, a4 c03 b5, z1 y02null, a1, 01 length19, 01 length1, 01 12 23 length3 index1 inputin1,2,3, a4 c13 b5, z1 y12null, a1, 01 length19, 01 length1'"
}
