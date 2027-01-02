import arc/engine.{type Engine, Returned}
import arc/rt/types
import gleam/dict
import gleam/int
import gleam/list
import gleam/string

fn run(eng: Engine(Nil), source: String) -> #(String, Engine(Nil)) {
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  #(engine.inspect(eng, value), eng)
}

fn collected(eng: Engine(Nil)) -> Engine(Nil) {
  let #(_, eng) = run(eng, "for (let i = 0; i < 5000; i++) ({ i })")
  engine.collect_garbage(eng)
}

@external(erlang, "erlang", "is_integer")
fn is_id(held: types.HeldShape) -> Bool

fn at_rest(eng: Engine(Nil)) -> Int {
  use shape <- list.count(dict.values(engine.agent(eng).store.shapes))
  is_id(shape.held)
}

// gets objects in every way that gives them a shape, and says what they are like
const objects =
  "
  class P { a = 1; #b = 2; static has(o) { return #b in o } get b() { return this.#b } }
  class Q extends P { c = 3; constructor(d) { super(); this.d = d } }
  function Old(x) { this.x = x; this.y = x + 1; this.z = x + 2 }
  Old.prototype.sum = function () { return this.x + this.y + this.z };
  const tag = Symbol('tag');
  var make = {
    literal: n => ({ one: n, two: 2, three: 3 }),
    nested: n => ({ a: { b: { c: n } }, d: [{ e: n }, { e: 2 }] }),
    added: n => { const o = {}; o.p = n; o.q = 2; o['r' + 's'] = 3; o[tag] = 4; return o },
    grown: n => { const o = { s: 1 }; for (const k of ['t', 'u', 'v', 'w']) o[k] = n; return o },
    written: n => { const o = { s: 1, t: 2 }; o.s = n; o.t = o.s + 1; o.late = 1; return o },
    old: n => new Old(n),
    child: n => new Q(n),
    lessOne: n => { const o = { k1: 1, k2: n, k3: 3 }; delete o.k2; o.k4 = 4; return o },
    frozen: n => Object.freeze({ f1: n, f2: 2 }),
    sealed: n => { const o = Object.seal({ f1: 1, f2: 2 }); o.f1 = n; return o },
    shut: n => Object.preventExtensions({ f1: n, f3: 3 }),
    spread: n => ({ ...{ m1: n, m2: 2 }, m3: 3 }),
    assigned: n => Object.assign({ a1: 1 }, { a2: n, a1: 3 }),
    rest: n => { const { r1, ...left } = { r1: 1, r2: n, r3: 3 }; return left },
    parsed: n => JSON.parse('[{\"id\":1,\"name\":\"a\"},{\"id\":2,\"name\":\"b\"},{\"id\":3,\"name\":\"c\"}]'),
    entries: n => Object.fromEntries([['e1', n], ['e2', 2]]),
    groups: n => ({ ...'2027-01'.match(/(?<year>\\d+)-(?<month>\\d+)/).groups }),
    step: n => [n].values().next(),
    defined: n => Object.defineProperty({ g1: 1 }, 'g2', { value: n, enumerable: true }),
    literalProto: n => ({ __proto__: { up: n }, own: 1 }),
  };
  function like(o) {
    const keys = Reflect.ownKeys(o).map(String);
    return [keys.join(), JSON.stringify(o), JSON.stringify({ ...o }), Object.isFrozen(o),
      Object.isSealed(o), Object.isExtensible(o), o.sum?.(), P.has(o), o.b && o.c].join('|');
  }
  function all(n) { return Object.keys(make).map(k => k + ' ' + like(make[k](n))).join('\\n') }"

pub fn objects_are_the_same_after_their_shapes_rested_test() {
  let #(_, eng) = run(engine.new(), objects)
  let #(first, eng) = run(eng, "all(7)")
  assert string.contains(first, "added p,q,rs,Symbol(tag)|")
  assert string.contains(first, "old x,y,z|{\"x\":7,\"y\":8,\"z\":9}|")
  let eng = collected(eng)
  assert at_rest(eng) > 20
  let #(again, eng) = run(eng, "all(7)")
  assert again == first
  let #(third, eng) = run(collected(eng), "all(7)")
  assert third == first
  // with some still there, and made by code that had run before
  let #(_, eng) = run(eng, "var kept = Object.keys(make).map(k => make[k](7))")
  let #(held, _) =
    run(
      collected(eng),
      "Object.keys(make).map((k, i) => k + ' ' + like(kept[i])).join('\\n') === all(7)",
    )
  assert held == "true"
}

pub fn a_shape_met_again_is_the_same_one_test() {
  let #(_, eng) = run(engine.new(), objects)
  let #(_, eng) = run(eng, "all(1)")
  let eng = collected(eng)
  let made = engine.agent(eng).store.next_shape
  let #(_, eng) = run(eng, "all(2)")
  let eng = collected(eng)
  let #(_, eng) = run(eng, "all(3)")
  assert engine.agent(eng).store.next_shape == made
}

pub fn a_saved_engine_keeps_shapes_at_rest_test() {
  let #(_, eng) = run(engine.new(), objects)
  let #(first, eng) = run(eng, "all(5)")
  let eng = collected(eng)
  // objects of shapes that came after the last look
  let #(_, eng) = run(eng, "var kept = Object.keys(make).map(k => make[k](5))")
  let assert Ok(image) = engine.serialize(eng)
  let assert Ok(loaded) = engine.deserialize(image)
  assert at_rest(loaded) > 20
  let #(seen, _) =
    run(
      loaded,
      "kept.map((o, i) => Object.keys(make)[i] + ' ' + like(o)).join('\\n')",
    )
  assert seen == first
}

// each name on the way to a big object has a shape of its own
pub fn a_big_object_leaves_little_behind_test() {
  let names =
    string.repeat("x", 60)
    |> string.to_graphemes
    |> list.index_map(fn(_, i) { "o.name" <> int.to_string(i) <> " = 1;" })
    |> string.concat
  let size = fn(source) {
    let #(_, eng) = run(engine.new(), source)
    let eng = collected(eng)
    words(engine.agent(eng).store.shapes)
  }
  let none = size("1")
  let some = size("(() => { const o = {};" <> names <> " return 1 })()")
  // 60 maps of up to 60 names take some 4000
  assert some - none < 2500
}

@external(erlang, "erts_debug", "size")
fn words(term: a) -> Int
