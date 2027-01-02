//// Copying and listing plain data goes past the steps of the specification, so
//// these look at where a program could tell.

import arc/engine.{Returned}
import arc/rt/limits
import arc/rt/store as rt_store
import arc/rt/types
import gleam/int

const start =
  "
  var out = [];
  const log = (...v) => { out.push(v.join(' ')); };
  const show = (o) => JSON.stringify(Reflect.ownKeys(o).map((k) => [String(k), o[k]]));
"

fn logged(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(engine.new(), start <> source <> ";out.join(', ')")
  engine.inspect(eng, value)
}

pub fn listed_arrays_are_new_each_time_test() {
  assert logged(
      "const o = { a: 1, b: 2 }, p = { a: 3, b: 4 };
  const k = Object.keys(o), v = Object.values(o), e = Object.entries(o);
  k.push('c'); k[0] = 'z'; v[1] = 9; v.length = 1; e[0][1] = 7; e.pop();
  log(show(o), Object.keys(o), Object.values(o), Object.entries(o), Object.keys(p), Object.values(p));
  v.push(5); log(v, k, e); o.a = 8; log(v, Object.values(o));
  log(Object.keys({}).length, Object.values({}).length, Object.entries({}).length, Object.keys({ [Symbol()]: 1 }).length);
  log(Object.values({ [Symbol()]: 1, a: 2 }), Object.entries({ b: 1, [Symbol()]: 1, a: 2 }), Object.values('ab'), Object.entries('ab'), Object.keys('ab'), Object.keys(5).length);",
    )
    == "'[[\"a\",1],[\"b\",2]] a,b 1,2 a,1,b,2 a,b 3,4, 1,5 z,b,c a,7, 1,5 8,2, 0 0 0 0, 2 b,1,a,2 a,b 0,a,1,b 0,1 0'"
}

pub fn private_names_are_not_copied_or_listed_test() {
  assert logged(
      "class A { #x = 1; y = 2; #z = 3; get x() { return this.#x; } static has(o) { return #x in o; } }
  const a = new A; a.w = 4;
  const { y, ...rest } = a, copy = { ...a }, given = Object.assign({}, a);
  log(Object.keys(a), Object.values(a), Object.entries(a), show(rest), show(copy), show(given));
  log(A.has(a), A.has(rest), A.has(copy), A.has(given)); let seen = ''; for (const k in a) seen += k; log(seen);",
    )
    == "'y,w 2,4 y,2,w,4 [[\"w\",4]] [[\"y\",2],[\"w\",4]] [[\"y\",2],[\"w\",4]], true false false false, yw'"
}

pub fn assign_goes_through_setters_and_read_only_properties_test() {
  assert logged(
      "const calls = [];
  class B { set b(v) { calls.push(v); } }
  const from = { a: 1, b: 2, c: 3 };
  const into = Object.assign(new B, from), again = Object.assign(new B, from); log(show(into), show(again), calls);
  class C {} ; log(show(Object.assign(new C, from))); Object.defineProperty(C.prototype, 'b', { set(v) { calls.push('late' + v); }, configurable: true });
  log(show(Object.assign(new C, from)), calls);
  const fixed = Object.create(Object.freeze({ c: 0 })); let threw = ''; try { Object.assign(fixed, from); } catch (e) { threw = e.name; } log(threw, show(fixed));
  const ice = Object.freeze({ a: 0 }); threw = ''; try { Object.assign(ice, from); } catch (e) { threw = e.name; } log(threw, show(ice));
  const sealed = Object.preventExtensions({ a: 0, b: 0 }); threw = ''; try { Object.assign(sealed, from); } catch (e) { threw = e.name; } log(threw, show(sealed));",
    )
    == "'[[\"a\",1],[\"c\",3]] [[\"a\",1],[\"c\",3]] 2,2, [[\"a\",1],[\"b\",2],[\"c\",3]], [[\"a\",1],[\"c\",3]] 2,2,late2, TypeError [[\"a\",1],[\"b\",2]], TypeError [[\"a\",0]], TypeError [[\"a\",1],[\"b\",2]]'"
}

pub fn an_own_proto_key_is_copied_but_assigned_to_the_setter_test() {
  assert logged(
      "const from = { a: 1, ['__proto__']: { deep: 2 }, b: 3 }; log(Object.keys(from));
  for (let i = 0; i < 3; i++) {
    const spread = { ...from }, more = { z: 0, ...from }, { a, ...rest } = from, given = Object.assign({}, from), onto = Object.assign({ q: 1 }, from);
    log(Object.keys(spread), Object.keys(more), Object.keys(rest), Object.keys(given), given.deep, Object.keys(onto), onto.deep, spread.deep, Object.getPrototypeOf(rest) === Object.prototype);
  }",
    )
    == "'a,__proto__,b, a,__proto__,b z,a,__proto__,b __proto__,b a,b 2 q,a,b 2  true, a,__proto__,b z,a,__proto__,b __proto__,b a,b 2 q,a,b 2  true, a,__proto__,b z,a,__proto__,b __proto__,b a,b 2 q,a,b 2  true'"
}

pub fn getters_run_in_order_and_see_what_came_before_test() {
  assert logged(
      "const from = { a: 1, get b() { log('b'); this.c = 'changed'; return 2; }, c: 3 };
  log(show(Object.assign({}, from))); from.c = 3; log(show({ ...from })); from.c = 3; const { a, ...rest } = from; log(show(rest)); from.c = 3; log(Object.values(from)); from.c = 3; log(Object.entries(from));
  const gone = { get a() { delete this.b; return 1; }, b: 2, c: 3 }; log(show(Object.assign({}, gone)));",
    )
    == "'b, [[\"a\",1],[\"b\",2],[\"c\",\"changed\"]], b, [[\"a\",1],[\"b\",2],[\"c\",\"changed\"]], b, [[\"b\",2],[\"c\",\"changed\"]], b, 1,2,changed, b, a,1,b,2,c,changed, [[\"a\",1],[\"c\",3]]'"
}

pub fn an_own_proto_key_among_many_sets_the_prototype_test() {
  assert logged(
      "const many = (own) => JSON.parse('{' + own + Array.from({ length: 80 }, (_, i) => '\"k' + i + '\":1').join() + '}');
  for (let i = 0; i < 3; i++) Object.assign({}, many(''));
  const from = many('\"__proto__\":{\"z\":1},');
  for (const o of [Object.assign({}, from), Object.assign({ q: 1 }, from), Object.assign(Object.create(null), from), { ...from }]) log(Object.hasOwn(o, '__proto__'), o.z, Object.keys(o).length);",
    )
    == "'false 1 80, false 1 81, true  81, true  81'"
}

pub fn assign_to_and_from_all_sorts_test() {
  assert logged(
      "log(show(Object.assign([1, 2], { 0: 5, x: 1 })), show(Object.assign({ a: 1 }, null, undefined, 'hi', 5, true, [7, 8, 9])));
  const o = { a: 1, b: 2 }; log(show(Object.assign(o, o)), Object.assign(o, { b: 3 }, { c: 4 }, { a: 5 }) === o, show(o));
  const f = Object.assign(function () {}, { x: 1, y: 2 }); log(f.x, f.y, Object.keys(f)); let threw = ''; try { Object.assign(null, {}); } catch (e) { threw = e.name; } log(threw);
  const hidden = Object.defineProperty({ a: 1 }, 'h', { value: 1 }); log(show(Object.assign({}, hidden)), show({ ...hidden }), Object.keys(hidden));
  const bare = Object.assign(Object.create(null), { a: 1, b: 2 }); log(Object.keys(bare), Object.getPrototypeOf(bare)); let seen = ''; for (const k in bare) seen += k; log(seen);",
    )
    == "'[[\"0\",5],[\"1\",2],[\"length\",2],[\"x\",1]] [[\"0\",7],[\"1\",8],[\"2\",9],[\"a\",1]], [[\"a\",1],[\"b\",2]] true [[\"a\",5],[\"b\",3],[\"c\",4]], 1 2 x,y, TypeError, [[\"a\",1]] [[\"a\",1]] a, a,b , ab'"
}

pub fn rest_leaves_out_names_symbols_and_indices_test() {
  assert logged(
      "const s = Symbol('s'), t = Symbol('t'), k = 'c';
  const from = { a: 1, [s]: 2, b: 3, [t]: 4, c: 5, 7: 6, 8: 7 };
  const { a, [s]: two, [k]: five, 7: six, ...rest } = from; log(a, two, five, six, show(rest));
  const { ...all } = { a: 1, b: 2 }; all.c = 3; log(show(all)); const { a: x, b: y, ...none } = { a: 1, b: 2 }; none.z = 1; log(show(none));
  const big = {}; for (let i = 0; i < 70; i++) big['k' + i] = i; const { k3, k69, ...most } = big; log(Object.keys(most).length, k3, k69, most.k68, 'k3' in most);
  const pick = ({ a, ...others }) => others; log(show(pick({ a: 1, b: 2 })), show(pick({ b: 2, a: 1 })), show(pick('xy')), show(pick([1, 2])));",
    )
    == "'1 2 5 6 [[\"8\",7],[\"b\",3],[\"Symbol(t)\",4]], [[\"a\",1],[\"b\",2],[\"c\",3]], [[\"z\",1]], 68 3 69 68 false, [[\"b\",2]] [[\"b\",2]] [[\"0\",\"x\"],[\"1\",\"y\"]] [[\"0\",1],[\"1\",2]]'"
}

pub fn for_in_goes_up_the_chain_test() {
  assert logged(
      "const keys = (o) => { let seen = ''; for (const k in o) seen += k + ';'; return seen; };
  function F() { this.a = 1; this.b = 2; } F.prototype.m = 1; F.prototype.a = 0;
  log(keys(new F), keys({ x: 1, y: 2 })); class G { constructor() { this.a = 1; } m() {} } log(keys(new G));
  const top = { q: 1, r: 2 }, mid = Object.create(top, { q: { value: 1, enumerable: false }, w: { value: 1, enumerable: true } }), low = Object.create(mid); low.z = 1; log(keys(low));
  Object.prototype.added = 1; log(keys({ x: 1 }), keys(new G), keys(new F)); delete Object.prototype.added; log(keys({ x: 1 }));
  Object.defineProperty(Object.prototype, 'x', { value: 1, configurable: true, writable: true }); log(keys({ x: 1, y: 2 })); delete Object.prototype.x;
  G.prototype.late = 1; log(keys(new G)); log(keys({ 3: 1, a: 2, 1: 3 }), keys([4, 5]), keys('ab'), keys(null));",
    )
    == "'a;b;m; x;y;, a;, z;w;r;, x;added; a;added; a;b;m;added;, x;, x;y;, a;late;, 1;3;a; 0;1; 0;1; '"
}

pub fn for_in_leaves_out_what_was_deleted_on_the_way_test() {
  assert logged(
      "const t = (o, f) => { const seen = []; for (const k in o) { seen.push(k); f(o, k); } log(seen); };
  t({ a: 1, b: 2, c: 3 }, (o) => { delete o.b; }); t({ a: 1, b: 2 }, (o) => { delete o.a; o.a = 1; }); t([1, 2, 3, 4], (o) => { delete o[2]; }); t([1, 2, 3, 4], (o) => { o.pop(); });
  const p = { x: 1, y: 2 }; t({ b: 1, y: 5, __proto__: p }, (o) => { delete o.y; }); t({ b: 1, __proto__: p }, () => { delete p.x; }); t({ 1: 1, 2: 2, a: 3 }, (o) => { delete o[2]; delete o.a; });
  t({ a: 1, b: 2, c: 3 }, (o, k) => { o[k] = 5; o['n' + k] = 1; delete o.c; }); t({ get a() { return 1; }, b: 2 }, (o) => { delete o.b; }); t('abc', () => {});
  function F() { this.b = 1; } F.prototype.x = 1; F.prototype.y = 2; t(new F, () => { delete F.prototype.x; }); t(new F, () => {});",
    )
    == "'a,c, a,b, 0,1,3, 0,1, b,y,x, b,y, 1, a,b, a, 0,1,2, b,y, b,y'"
}

pub fn for_in_makes_the_keys_of_an_array_on_the_way_test() {
  assert logged(
      "const t = (o, f = () => {}) => { const seen = []; for (const k in o) { seen.push(typeof k === 'string' ? k : typeof k); f(o, k); } log(seen); };
  t([]); t([1, , 3]); t([1, 2, 3], (a) => a.push(4)); t([1, 2, 3], (a) => { a.length = 1; }); t([1, 2, 3], (a) => { a.length = 0; a.push(5, 6, 7); });
  t([1, 2, 3], (a) => { a[4000000000] = 1; }); t([1, 2, 3], (a) => { Object.defineProperty(a, 1, { enumerable: true, configurable: true, get: () => 5 }); });
  t([1, 2, 3], (a) => { a.length = 1; Object.setPrototypeOf(a, [7, 8, 9]); }); t(Object.setPrototypeOf([1, 2], [7, 8, 9])); t(Object.assign([1, 2], { b: 1 }));
  Array.prototype.extra = 1; t([1, 2]); delete Array.prototype.extra; Array.prototype[3] = 9; t([1]); delete Array.prototype[3]; t([1]);
  function* g(a) { for (const k in a) yield k; } log([...g(Array(20).fill(0))].join());",
    )
    == "', 0,2, 0,1,2, 0, 0,1,2, 0,1,2, 0,1,2, 0,1,2, 0,1,2, 0,1,b, 0,1,extra, 0,3, 0, 0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19'"
}

pub fn deleted_names_leave_small_objects_as_they_are_test() {
  assert logged(
      "const o = { a: 1, b: 2, c: 3 }; log(delete o.b, delete o.zz, show(o)); o.b = 5; log(show(o)); delete o.a; delete o.b; delete o.c; log(show(o)); o.c = 1; log(show(o));
  class C { #p = 1; a = 2; b = 3; get() { return this.#p; } } const c = new C; delete c.a; log(show(c), c.get()); const k = Symbol('k'), s = { a: 1, [k]: 2, b: 3 }; delete s.a; log(show(s)); delete s[k]; log(show(s));
  const e = Object.preventExtensions({ a: 1, b: 2 }); log(delete e.a, show(e), Object.isExtensible(e)); const z = Object.seal({ a: 1 }); log(Reflect.deleteProperty(z, 'a'), Reflect.deleteProperty(z, 'q'), show(z));
  const top = { m: 1 }, low = Object.create(top); log(low.m); delete top.m; log(low.m); const i = { a: 1 }; log(delete i[0], delete i['a'], show(i));",
    )
    == "'true true [[\"a\",1],[\"c\",3]], [[\"a\",1],[\"c\",3],[\"b\",5]], [], [[\"c\",1]], [[\"b\",3]] 1, [[\"b\",3],[\"Symbol(k)\",2]], [[\"b\",3]], true [[\"b\",2]] false, false true [[\"a\",1]], 1, , true true []'"
}

pub fn names_made_while_running_test() {
  assert logged(
      "let total = 0; for (let i = 0; i < 50; i++) { const o = Object.assign({}, { ['k' + i]: i }), { ['k' + i]: v, ...rest } = { ...o, other: i }; total += v + rest.other + Object.keys(rest).length; } log(total);",
    )
    == "'2500'"
}

pub fn names_made_while_running_get_a_bounded_number_of_shapes_test() {
  let assert Ok(#(Returned(_), eng)) =
    engine.eval(
      engine.new(),
      "class Keyed { constructor(k) { this.first = 1; this[k] = 2 } }
      let right = 0;
      for (let i = 0; i < 2000; i++) {
        const k = 'k' + i;
        const all = [{ [k]: 2 }, Object.assign({}, { [k]: 2 }), new Keyed(k),
          Object.fromEntries([[k, 2]]), { ...{ [k]: 2 } }];
        if (all.every(o => o[k] === 2 && Object.keys(o).includes(k))) right++;
      }
      if (right !== 2000) throw new Error(right)",
    )
  assert engine.agent(eng).store.next_shape
    <= 2 * limits.max_keys_after_shape + 20
}

fn shapes_made_by(source: String) -> Int {
  let assert Ok(#(Returned(_), eng)) = engine.eval(engine.new(), "0")
  let before = engine.agent(eng).store.next_shape
  let assert Ok(#(Returned(_), eng)) = engine.eval(eng, source)
  engine.agent(eng).store.next_shape - before
}

pub fn names_from_data_get_a_shape_once_they_come_again_test() {
  let rows = fn(n) { "for (let i = 0; i < " <> n <> "; i++) {
      const o = {}; for (const k of ['ka', 'kb', 'kc']) o[k] = i;
    }" }
  assert shapes_made_by(rows("1")) == 0
  assert shapes_made_by(rows("20")) == 3
  // those of a dictionary don't come again
  assert shapes_made_by(
      "for (let i = 0; i < 2000; i++) { const o = {}; o['k' + i] = o['l' + i] = i; }",
    )
    == 0
  assert shapes_made_by(
      "const all = {}; for (let i = 0; i < 2000; i++) all['k' + i] = i;
      for (let i = 0; i < 9; i++) ({ head: i, ...all });",
    )
    == 1
  // and words of a text make no more shapes than are remembered
  assert shapes_made_by(
      "for (let i = 0; i < 9000; i++) { const o = {}; o['k' + i % 3000] = i; }",
    )
    <= limits.max_names_met
}

pub fn a_literal_keeps_its_shape_past_a_spread_a_method_or_a_computed_name_test() {
  assert shapes_made_by(
      "const rest = { c: 3, d: 4 };
      for (let i = 0; i < 9; i++) ({ head: i, ...rest, last() {}, ['x']: 1 });",
    )
    == 6
  assert logged(
      "const s = Symbol('s'), rest = { c: 3, a: 4, [s]: 5 }, dict = {}; for (let i = 9; i > 6; i--) dict['k' + i] = i; dict.a = 'd'; dict[2] = 'two';
  for (let i = 0; i < 3; i++) log(show({ a: 1, b: 2, ...rest, b: 6, ['c']: 7, ...dict }), show({ b: i, ...dict, a: 0 }), show({ b: i, ...'hi', ...null }));
  const o = { a: 1, ...rest, get g() { return this.a; }, 7: 'n' }; log(show(o), Object.getOwnPropertyDescriptor(o, 'a').writable);
  const p = { a: 1, __proto__: { z: 1 } }, q = { a: 1, ['__proto__']: 2, ...p }, r = { a: 1, ...{ ['__proto__']: 3 } };
  log(p.z, show(p), show(q), q.z, show(r), Object.getPrototypeOf(r) === Object.prototype);",
    )
    == "'[[\"2\",\"two\"],[\"a\",\"d\"],[\"b\",6],[\"c\",7],[\"k9\",9],[\"k8\",8],[\"k7\",7],[\"Symbol(s)\",5]] [[\"2\",\"two\"],[\"b\",0],[\"k9\",9],[\"k8\",8],[\"k7\",7],[\"a\",0]] [[\"0\",\"h\"],[\"1\",\"i\"],[\"b\",0]], [[\"2\",\"two\"],[\"a\",\"d\"],[\"b\",6],[\"c\",7],[\"k9\",9],[\"k8\",8],[\"k7\",7],[\"Symbol(s)\",5]] [[\"2\",\"two\"],[\"b\",1],[\"k9\",9],[\"k8\",8],[\"k7\",7],[\"a\",0]] [[\"0\",\"h\"],[\"1\",\"i\"],[\"b\",1]], [[\"2\",\"two\"],[\"a\",\"d\"],[\"b\",6],[\"c\",7],[\"k9\",9],[\"k8\",8],[\"k7\",7],[\"Symbol(s)\",5]] [[\"2\",\"two\"],[\"b\",2],[\"k9\",9],[\"k8\",8],[\"k7\",7],[\"a\",0]] [[\"0\",\"h\"],[\"1\",\"i\"],[\"b\",2]], [[\"7\",\"n\"],[\"a\",4],[\"c\",3],[\"g\",4],[\"Symbol(s)\",5]] true, 1 [[\"a\",1]] [[\"a\",1],[\"__proto__\",2]]  [[\"a\",1],[\"__proto__\",3]] true'"
}

pub fn objects_with_names_from_data_act_the_same_with_and_without_a_shape_test() {
  assert logged(
      "const make = (...keys) => { const o = {}; for (const k of keys) o[k] = k; return o; };
  for (let i = 0; i < 4; i++) {
    const o = make('b', 'a', 'c'); delete o.a; o.a = 1; o[1] = 2; log(show(o));
    const f = Object.freeze(make('b', 'a')); try { (() => { 'use strict'; f.b = 1; })(); } catch (e) { log(e.name); } log(show(f), Object.isFrozen({ ...f }), show({ h: 1, ...f }));
  }
  const p = make('y', 'x', 'z'), many = {}; for (let i = 0; i < 100; i++) many['m' + i] = i;
  for (let i = 0; i < 3; i++) { const m = {}; for (let j = 0; j < 100; j++) m['m' + j] = j; if (show(m) !== show(many)) log('differs'); }
  log(show(p), Object.keys(many).length, many.m63, many.m64, many.m99);",
    )
    == "'[[\"1\",2],[\"b\",\"b\"],[\"c\",\"c\"],[\"a\",1]], TypeError, [[\"b\",\"b\"],[\"a\",\"a\"]] false [[\"h\",1],[\"b\",\"b\"],[\"a\",\"a\"]], [[\"1\",2],[\"b\",\"b\"],[\"c\",\"c\"],[\"a\",1]], TypeError, [[\"b\",\"b\"],[\"a\",\"a\"]] false [[\"h\",1],[\"b\",\"b\"],[\"a\",\"a\"]], [[\"1\",2],[\"b\",\"b\"],[\"c\",\"c\"],[\"a\",1]], TypeError, [[\"b\",\"b\"],[\"a\",\"a\"]] false [[\"h\",1],[\"b\",\"b\"],[\"a\",\"a\"]], [[\"1\",2],[\"b\",\"b\"],[\"c\",\"c\"],[\"a\",1]], TypeError, [[\"b\",\"b\"],[\"a\",\"a\"]] false [[\"h\",1],[\"b\",\"b\"],[\"a\",\"a\"]], [[\"y\",\"y\"],[\"x\",\"x\"],[\"z\",\"z\"]] 100 63 64 99'"
}

// a Map keeps the same order, and says what each list has to be
pub fn large_objects_are_listed_in_the_order_of_adding_test() {
  assert logged(
      "const fill = (count, between) => {
    const o = {}, known = new Map, other = {};
    const put = (k, v) => { o[k] = v; known.set(k, v); }, drop = (k) => { delete o[k]; known.delete(k); };
    for (let i = 0; i < count; i++) {
      put(['k', 'a longer name ', 'é'][i % 3] + i, i);
      for (let j = 0; j < between; j++) other['o' + i + j] = j;
      if (i % 5 === 4) drop('k' + (i - i % 3));
      if (i % 7 === 6) { const k = [...known.keys()][i % known.size]; drop(k); put(k, -i); }
      if (i % 11 === 10) put([...known.keys()][3], i);
    }
    o[Symbol('s')] = 1; Object.defineProperty(o, 'hidden', { value: 2, configurable: true });
    return [o, known];
  };
  const same = (o, known) => {
    const names = [...known.keys()], seen = []; for (const k in o) seen.push(k);
    const is = (a, b) => JSON.stringify(a) === JSON.stringify(b);
    const text = '{' + names.map((k) => JSON.stringify(k) + ':' + known.get(k)).join() + '}';
    return [is(seen, names), is(Object.keys(o), names), is(Object.values(o), [...known.values()]), is(Object.entries(o), [...known]),
      JSON.stringify(o) === text, is(Object.keys({ ...o }), names), is(Object.keys(Object.assign({ last: 0 }, { ...o, last: 1 })).sort(), [...names, 'last'].sort()),
      is(Object.keys((({ hidden, ...rest }) => rest)(o)), names)].join('');
  };
  for (const [count, between] of [[4, 0], [60, 0], [400, 0], [400, 9]]) {
    const [o, known] = fill(count, between); const before = same(o, known);
    for (const n of [7, 3, 12]) o[n] = n; Object.defineProperty(o, 5, { get: () => 5, enumerable: true }); Object.defineProperty(o, 7, { configurable: false }); Object.defineProperty(o, 'got', { get: () => 6, enumerable: true });
    log(count, before === 'true'.repeat(8), same(o, new Map([['3', 3], ['5', 5], ['7', 7], ['12', 12], ...known, ['got', 6]])) === 'true'.repeat(8));
  }",
    )
    == "'4 true true, 60 true true, 400 true true, 400 true true'"
}

// both have 0 for when they were added
pub fn a_locked_number_does_not_hide_the_first_name_test() {
  assert logged(
      "const o = { first: 0 }, names = ['7', 'first']; for (let i = 0; i < 300; i++) { o['k' + i] = i; names.push('k' + i); }
  o[7] = 7; Object.defineProperty(o, 7, { configurable: false }); const seen = []; for (const k in o) seen.push(k);
  log(...[seen, Object.keys(o), Object.entries(o).map((e) => e[0]), Object.keys(JSON.parse(JSON.stringify(o))), Object.keys({ ...o })].map((l) => l.join() === names.join()));",
    )
    == "'true true true true true'"
}

// a big program has many literals, and the objects of its classes are to have
// shapes all the same
pub fn literals_do_not_use_up_the_shapes_of_other_objects_test() {
  let literals =
    int.range(
      from: 0,
      to: limits.max_keys_after_shape + 10,
      with: "",
      run: fn(source, i) {
        let n = int.to_string(i)
        source <> "({ a" <> n <> ": 1, b" <> n <> ": 2 });"
      },
    )
  let source =
    literals <> "class P { constructor() { this.x = 1; this.y = 2 } } new P"
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  let agent = engine.agent(eng)
  let assert types.KHandle(handle) = types.classify(value)
  let assert types.SShapedObject(..) = rt_store.cell_get(agent, handle)
  Nil
}

pub fn many_names_are_assigned_as_one_by_one_test() {
  assert logged(
      "const many = Object.fromEntries(Array.from({ length: 100 }, (_, i) => ['k' + i, i])), last = (o) => Object.keys(o).slice(-2).join();
  const a = Object.assign({ k3: 'mine', z: 1 }, many); log(Object.keys(a).slice(0, 4), a.k3, a.z, last(a), Object.keys(a).length);
  const b = Object.assign({ z: 1 }, { ...many, __own: 2 }); b.later = 3; log(last(b), Object.keys(b).length, Object.keys(many).length);
  const calls = []; class C { set k50(v) { calls.push(v); } }
  const c = Object.assign(new C, many); log(calls, 'k50' in many, Object.hasOwn(c, 'k50'), Object.keys(c).length);",
    )
    == "'k3,z,k0,k1 3 1 k98,k99 101, __own,later 103 100, 50 true false 99'"
}

pub fn numbers_are_assigned_as_one_by_one_test() {
  assert logged(
      "const from = { 7: 'x', 1: 'y', 900: 'far', name: 'n' };
  log(show(Object.assign({ a: 1, 7: 'old', 8: 'kept' }, from))); log(show({ 7: 'old', 2: 'two', ...from })); log(show(Object.assign({ b: 1 }, ['p', , 'q'])));
  const own = Object.defineProperty({ a: 1 }, 7, { value: 'ro', configurable: true }); let threw = ''; try { Object.assign(own, from); } catch (e) { threw = e.name; } log(threw, show(own));
  const got = []; log(show(Object.assign({ set 1(v) { got.push(v); }, a: 2 }, from)), got);
  Object.defineProperty(Object.prototype, 7, { set(v) { got.push('up' + v); }, configurable: true }); log(show(Object.assign({ a: 1 }, from)), got); delete Object.prototype[7];
  log(show(Object.assign({ a: 1 }, from)), got);",
    )
    == "'[[\"1\",\"y\"],[\"7\",\"x\"],[\"8\",\"kept\"],[\"900\",\"far\"],[\"a\",1],[\"name\",\"n\"]], [[\"1\",\"y\"],[\"2\",\"two\"],[\"7\",\"x\"],[\"900\",\"far\"],[\"name\",\"n\"]], [[\"0\",\"p\"],[\"2\",\"q\"],[\"b\",1]], TypeError [[\"1\",\"y\"],[\"7\",\"ro\"],[\"a\",1]], [[\"1\",null],[\"7\",\"x\"],[\"900\",\"far\"],[\"a\",2],[\"name\",\"n\"]] y, [[\"1\",\"y\"],[\"900\",\"far\"],[\"a\",1],[\"name\",\"n\"]] y,upx, [[\"1\",\"y\"],[\"7\",\"x\"],[\"900\",\"far\"],[\"a\",1],[\"name\",\"n\"]] y,upx'"
}
