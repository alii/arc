//// Steps that have a direct way for the usual kinds of values, on the other kinds

import arc/engine.{Returned}
import arc/rt/types.{
  type Agent, type JsVal, type TypedArrayKind, NumKind, Uint8Kind, mk_int,
}
import gleam/dynamic.{type Dynamic}

fn run(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

pub fn tags_of_every_kind_test() {
  assert run(
      "
  const tag = v => Object.prototype.toString.call(v).slice(8, -1);
  const TypedArray = Object.getPrototypeOf(Uint8Array), key = Symbol.toStringTag;
  class Named extends Uint8Array { get [key]() { return 'Mine'; } }
  const out = [null, undefined, true, 1, 's', Symbol(), 1n, {}, [], function () {}, class {}, () => 1, Math.max,
    (function () { return arguments; })(), new Date(0), /x/, new Error, new Map, new Uint8Array(2), new BigInt64Array(1),
    new (class extends Uint8Array {})(1), new Named(1), new ArrayBuffer(1), new Proxy([], {})].map(tag);
  Boolean.prototype[key] = 'B'; out.push(tag(true)); delete Boolean.prototype[key];
  Function.prototype[key] = 'Fé'; out.push(tag(() => 1)); delete Function.prototype[key];
  const before = Object.getOwnPropertyDescriptor(TypedArray.prototype, key);
  Object.defineProperty(TypedArray.prototype, key, { get() { return 'other'; }, configurable: true });
  out.push(tag(new Uint8Array(1)));
  Object.defineProperty(TypedArray.prototype, key, before);
  out.push(tag(new Uint8Array(1)), tag(true));
  out.join(' ')",
    )
    == "'Null Undefined Boolean Number String Symbol BigInt Object Array Function Function Function Function Arguments Date RegExp Error Map Uint8Array BigInt64Array Uint8Array Mine ArrayBuffer Array B Fé other Uint8Array Boolean'"
}

pub fn typeof_a_name_that_may_be_missing_test() {
  assert run(
      "
  const look = () => typeof sometimes, out = [look(), look()];
  globalThis.sometimes = 1; out.push(look());
  delete globalThis.sometimes; out.push(look());
  Object.defineProperty(globalThis, 'sometimes', { get() { return 's'; }, configurable: true }); out.push(look());
  delete globalThis.sometimes; Object.prototype.sometimes = null; out.push(look());
  delete Object.prototype.sometimes; out.push(look());
  const early = () => { try { return typeof late; } catch (e) { return e.name; } };
  out.push(early()); let late; out.push(early());
  out.join(' ')",
    )
    == "'undefined undefined number undefined string object undefined ReferenceError undefined'"
}

pub fn inherited_names_of_a_typed_array_test() {
  assert run(
      "
  const t = new Uint8Array(2), names = ['BYTES_PER_ELEMENT', 'Zed', 'Infinity', 'Nan', 'NaN', '-0', '_x', '1.5', ''];
  const look = () => names.map(name => t[name]).join() + names.map(name => +(name in t)).join('');
  const out = [look()];
  for (const name of names) if (name !== 'BYTES_PER_ELEMENT') Object.prototype[name] = name;
  out.push(look()); for (const name of names) t[name] = 7;
  out.push(Object.keys(t).join());
  for (const name of names) delete Object.prototype[name];
  out.join(' | ')",
    )
    == "'1,,,,,,,,100000000 | 1,Zed,,Nan,,,_x,,110100101 | 0,1,Zed,Nan,_x,'"
}

pub fn loops_over_a_list_whose_prototype_has_names_test() {
  assert run(
      "
  function List() {}
  List.prototype = { length: 0, item() {}, 3: 'p', 7: 'p' };
  const list = new List, out = [];
  const look = (o, each) => { const found = []; for (const k in o) { found.push(k); each && each(k); } out.push(found.join()); };
  for (let i = 0; i < 5; i++) list[i] = i;
  list.length = 5; list.zed = 1; look(list);
  Object.defineProperty(list, 'item', { value: 1, enumerable: false });
  Object.defineProperty(list, 2, { value: 1, enumerable: false }); look(list);
  Object.defineProperty(list, 1, { get() { return 5; }, enumerable: true, configurable: true });
  Object.defineProperty(list, 9, { get() { return 5; }, enumerable: true, configurable: true }); list[40] = 1; look(list);
  look(list, k => { if (k === '0') { delete list[3]; delete list[40]; delete list.zed; } });
  const under = Object.create(list); under[100] = 1; under.b = 2; under[1] = 3; look(under);
  look({ __proto__: { a: 1, b: 2, 6: 1 }, b: 1, 9: 1, 6: 2 });
  out.join(' | ')",
    )
    == "'0,1,2,3,4,length,zed,7,item | 0,1,3,4,length,zed,7 | 0,1,3,4,9,40,length,zed,7 | 0,1,3,4,9,length,7 | 100,b,0,1,4,9,length,3,7 | 6,9,b,a'"
}

pub fn writes_to_new_places_test() {
  assert run(
      "
  const wrong = [];
  for (const n of [1, 2, 5, 16, 17, 63, 64, 65, 66, 130, 300]) {
    const up = new Array(n), down = new Array(n), grown = [];
    for (let i = 0; i < n; i++) { up[i] = i; grown[i] = i; }
    for (let i = n - 1; i >= 0; i--) down[i] = i;
    for (const a of [up, down, grown]) {
      a[n] = n;
      if (a.length !== n + 1 || !a.every((v, i) => v === i) || Object.keys(a).length !== n + 1) wrong.push(n);
    }
  }
  const out = [wrong.length];
  for (const n of [6, 7, 70]) {
    const a = Array.from({ length: n }, (_, i) => i);
    delete a[6]; a[6] = 'six'; delete a[2]; a[2] = 'two'; out.push(a.length, a.slice(0, 7).join());
  }
  const some = new Array(4); some[0] = 1; some[3] = 4; out.push(Object.keys(some).join(), some.length);
  const fixed = Object.freeze(some); fixed[1] = 1; out.push(1 in fixed);
  const closed = Object.preventExtensions(new Array(3)); closed[0] = 1; out.push(0 in closed);
  Object.defineProperty(Array.prototype, 1, { set(v) { out.push('set' + v); }, configurable: true });
  const a = [0], b = new Array(3); a[1] = 5; b[0] = 0; b[1] = 6; out.push(a.length, 1 in b && Object.hasOwn(b, 1));
  delete Array.prototype[1]; a[1] = 7; out.push(a.join());
  out.join(' ')",
    )
    == "'0 7 0,1,two,3,4,5,six 7 0,1,two,3,4,5,six 70 0,1,two,3,4,5,six 0,3 4 false false set5 set6 1 false 0,7'"
}

@external(erlang, "arc_rt_typed_calls_ffi", "new")
fn new_typed_array(
  st: Agent,
  kind: TypedArrayKind,
  class: JsVal,
  args: List(JsVal),
) -> Dynamic

// it answers not_plain when it doesn't know the class, and then all is right but slow
pub fn a_small_typed_array_is_made_without_a_call_test() {
  let assert Ok(#(Returned(class), eng)) =
    engine.eval(engine.new(), "Uint8Array")
  let made =
    new_typed_array(engine.agent(eng), NumKind(Uint8Kind), class, [mk_int(4)])
  assert dynamic.classify(made) == "Array"
}
