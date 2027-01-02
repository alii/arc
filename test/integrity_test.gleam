import arc/engine.{Returned}
import arc/internal/tree_array
import arc/rt/arena
import arc/rt/integrity
import arc/rt/prop_map
import arc/rt/store as rt_store
import arc/rt/types.{Dense, KHandle, SObject, SShapedObject}
import gleam/list

fn eval_string(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const helpers =
  "'use strict';
  const attributes = (o, k) => {
    const d = Object.getOwnPropertyDescriptor(o, k);
    return d ? (d.writable ? 'w' : '-') + (d.enumerable ? 'e' : '-') + (d.configurable ? 'c' : '-') : 'none';
  };
  const attempt = f => { try { return String(f()) } catch (e) { return e.name } };
  const level = o => [Object.isExtensible(o), Object.isSealed(o), Object.isFrozen(o)].map(Number).join('');
"

pub fn a_locked_array_keeps_its_elements_together_test() {
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(
      engine.new(),
      "Object.freeze(Array.from({ length: 50 }, String))",
    )
  let assert KHandle(h) = types.classify(value)
  let assert SObject(props:, elements: Dense(slots), extensible:, ..) =
    rt_store.cell_get(engine.agent(eng), h)
  assert prop_map.is_empty(props)
  assert tree_array.size(slots) == 50
  assert extensible == integrity.Frozen
}

pub fn freezing_locks_every_property_and_length_test() {
  assert eval_string(helpers <> "const a = Object.freeze([1, , 3]);
      [level(a), attributes(a, 0), attributes(a, 1), attributes(a, 'length'),
       attempt(() => a[0] = 2), attempt(() => a[1] = 2), attempt(() => a[3] = 2), attempt(() => a.length = 1),
       attempt(() => delete a[0]), attempt(() => a.push(1)), attempt(() => a.pop()), attempt(() => a.sort()),
       attempt(() => a.length = 3), Reflect.set(a, 0, 1), a.join()].join(' ')") == "'011 -e- none --- TypeError TypeError TypeError TypeError TypeError TypeError TypeError TypeError TypeError false 1,,3'"
}

pub fn sealing_still_lets_elements_be_written_test() {
  assert eval_string(helpers <> "const a = Object.seal([1, 2, , 4]);
      a[0] = 5;
      const shrink = attempt(() => a.length = 1);
      [level(a), attributes(a, 0), shrink, a.length, attempt(() => delete a[1]), attempt(() => a[2] = 1),
       attempt(() => a.reverse()), a.join()].join(' ')") == "'010 we- TypeError 4 TypeError TypeError TypeError 4,2,,5'"
}

pub fn a_sealed_array_loses_only_the_holes_at_its_end_test() {
  assert eval_string(helpers <> "const a = [1, 2, , , ]; Object.seal(a);
      [attempt(() => a.length = 0), a.length, attempt(() => a.length = 2), a.length].join(' ')") == "'TypeError 2 2 2'"
}

pub fn an_element_can_be_locked_further_by_itself_test() {
  assert eval_string(helpers <> "const a = Object.seal([1, 2, 3]);
      Object.defineProperty(a, 1, { writable: false });
      Object.defineProperty(a, 0, { value: 9 });
      const before = [level(a), attributes(a, 0), attributes(a, 1), a.join()];
      Object.freeze(a);
      [...before, level(a), attributes(a, 0), a.join(), Object.keys(a).join(),
       attempt(() => Object.defineProperty(a, 0, { value: 8 })), attempt(() => Object.defineProperty(a, 0, { value: 9 })),
       attempt(() => Object.defineProperty(a, 0, { enumerable: false })),
       attempt(() => Object.defineProperty(a, 'length', { value: 3, writable: false })),
       attempt(() => Object.defineProperty(a, 'length', { writable: true }))].join(' ')") == "'010 we- -e- 9,2,3 011 -e- 9,2,3 0,1,2 TypeError 9,2,3 TypeError 9,2,3 TypeError'"
}

pub fn properties_with_attributes_of_their_own_are_locked_too_test() {
  assert eval_string(helpers <> "const s = Symbol(), a = [1, 2, 3];
      Object.defineProperty(a, 1, { get: () => 7, configurable: true });
      a.name = 'x'; a[s] = 1;
      const o = { a: 1, get b() { return 2 }, 3: 4, [s]: 5 };
      function f(x) {}
      class C { #p = 1; static add(c) { return ++c.#p } }
      const c = Object.freeze(new C);
      [a, o, f].forEach(Object.freeze);
      [level(a), attributes(a, 1), attributes(a, 'name'), attributes(a, s), a[1],
       level(o), attributes(o, 'a'), attributes(o, 'b'), attributes(o, 3), attributes(o, s), Object.keys(o).join(),
       level(f), attributes(f, 'name'), attributes(f, 'prototype'), f.length, C.add(c)].join(' ')") == "'011 -e- -e- -e- 7 011 -e- -e- -e- -e- 3,a,b 011 --- --- 1 2'"
}

pub fn objects_locked_a_property_at_a_time_count_as_locked_test() {
  assert eval_string(
      helpers
      <> "const lock = (o, keys, d) => (keys.forEach(k => Object.defineProperty(o, k, d)), Object.preventExtensions(o));
      const fixed = { writable: false, configurable: false };
      [lock([1, 2], [0, 1, 'length'], fixed), lock([1, 2], [0, 1], fixed), lock([1, 2], [0, 'length'], fixed),
       lock([1, 2], [0, 1], { configurable: false }), lock({ a: 1 }, ['a'], fixed), lock({ a: 1, b: 1 }, ['a'], fixed),
       lock([], [], fixed), lock([], ['length'], fixed), lock({}, [], fixed)].map(level).join(' ')",
    )
    == "'011 010 000 010 011 000 010 011 011'"
}

pub fn a_frozen_array_as_a_prototype_refuses_writes_to_its_heirs_test() {
  assert eval_string(helpers <> "const heirs = lock => {
        const proto = [1, 2], o = Object.create(proto), a = Object.setPrototypeOf([], proto);
        o[7] = 1; a[0] = 0;
        lock(proto);
        return [attempt(() => o[1] = 5), attempt(() => a[1] = 5), attempt(() => a[2] = 5), attempt(() => a.push(6)), a.join('')].join();
      };
      [heirs(Object.freeze), heirs(Object.seal)].join(' ')") == "'TypeError,TypeError,5,4,0256 5,5,5,4,0556'"
}

pub fn a_restored_engine_has_its_arrays_still_frozen_test() {
  let assert Ok(#(_, eng)) =
    engine.eval(
      engine.new(),
      "var a = Object.freeze([1, 2]), b = Object.seal([1, 2]);",
    )
  let assert Ok(saved) = engine.serialize(eng)
  let assert Ok(eng) = engine.deserialize(saved)
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(
      eng,
      "a[0] = 5; b[0] = 5; delete b[1]; [a, b, Object.isFrozen(a), Object.isFrozen(b), Object.isSealed(b)].join()",
    )
  assert engine.inspect(eng, value) == "'1,2,5,2,true,false,true'"
}

pub fn a_locked_object_keeps_its_shape_test() {
  let cell_of = fn(source) {
    let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
    let assert KHandle(h) = types.classify(value)
    let st = engine.agent(eng)
    #(rt_store.cell_get(st, h), arena.get(types.handle_id(h), st.cells))
  }
  let #(_, plain) = cell_of("({ a: 1, b: 2 })")
  use lock <- list.each(["freeze", "seal", "preventExtensions"])
  let #(cell, held) = cell_of("Object." <> lock <> "({ a: 1, b: 2 })")
  let assert SShapedObject(..) = cell
  assert words(held) == words(plain)
}

@external(erlang, "erlang", "tuple_size")
fn words(held: types.Cell) -> Int

pub fn objects_are_locked_as_far_as_asked_test() {
  assert eval_string(helpers <> "const s = Symbol();
      const tries = o => [level(o), attributes(o, 'a'), attributes(o, s), attempt(() => o.a = 5), attempt(() => o[s] = 6),
        attempt(() => Object.assign(o, { a: 7 }).a), attempt(() => o.c = 1), attempt(() => o[0] = 1),
        attempt(() => Reflect.defineProperty(o, 'a', { value: 8 })), attempt(() => Reflect.defineProperty(o, 'c', { value: 8 })),
        attempt(() => Object.setPrototypeOf(o, null)), attempt(() => Object.setPrototypeOf(o, Object.prototype) === o),
        attempt(() => delete o.nope), attempt(() => delete o.a), JSON.stringify(o), Object.keys(o).join()].join(' ');
      [x => x, Object.preventExtensions, Object.seal, Object.freeze].map(lock => tries(lock({ a: 1, [s]: 2, b: 3 }))).join(' | ')") == "'100 wec wec 5 6 7 1 1 true true TypeError true true true {\"0\":1,\"b\":3,\"c\":8} 0,b,c | 000 wec wec 5 6 7 TypeError TypeError true false TypeError true true true {\"b\":3} b | 010 we- we- 5 6 7 TypeError TypeError true false TypeError true true TypeError {\"a\":8,\"b\":3} a,b | 011 -e- -e- TypeError TypeError TypeError TypeError TypeError false false TypeError true true TypeError {\"a\":1,\"b\":3} a,b'"
}

pub fn a_site_that_has_read_a_frozen_object_does_not_write_to_it_test() {
  assert eval_string(
      "const write = (o, v) => { const was = o.a; o.a = v; o.a += 1; return was };
      const frozen = Object.freeze({ a: 1, b: 2 }), sealed = Object.seal({ a: 1, b: 2 }), open = { a: 1, b: 2 };
      for (const o of [frozen, sealed, open, frozen]) for (let i = 0; i < 500; i++) write(o, i);
      function C(v) { this.a = v; this.b = v; Object.freeze(this) }
      C.prototype.set = function (v) { this.a = v; this.c = v };
      const made = Array.from({ length: 300 }, (_, i) => new C(i));
      made.forEach(c => c.set('x'));
      [frozen.a, sealed.a, open.a, made[299].a, JSON.stringify(made[7])].join(' ')",
    )
    == "'1 500 500 299 {\"a\":7,\"b\":7}'"
}

pub fn a_frozen_object_as_a_prototype_refuses_writes_to_its_heirs_test() {
  assert eval_string(helpers <> "const s = Symbol();
      const heirs = lock => {
        const proto = { a: 1, [s]: 1 }, make = () => Object.create(proto), early = make();
        early.a = 2;
        lock(proto);
        const o = make();
        return [attempt(() => early.a = 3), attempt(() => o.a = 3), attempt(() => o[s] = 3), attempt(() => o.b = 3),
                attempt(() => Object.assign(make(), { a: 4 }).a), attempt(() => ({ __proto__: proto, a: 5 }).a), o.a].join();
      };
      [heirs(Object.freeze), heirs(Object.seal)].join(' ')") == "'3,TypeError,TypeError,3,TypeError,5,1 3,3,3,3,4,5,3'"
}

pub fn a_copy_of_a_locked_object_is_not_locked_test() {
  assert eval_string(
      helpers
      <> "const o = Object.freeze({ a: 1, b: 2 }), d = Object.create(null);
      const { a, ...rest } = o;
      const copies = [{ ...o }, { ...o, c: 3 }, Object.assign({}, o), Object.assign(d, o), rest, structuredCopy(o)];
      function structuredCopy(x) { return JSON.parse(JSON.stringify(x)) }
      copies.forEach(c => { c.a = 9; c.z = 9 });
      [...copies.map(c => level(c) + Object.entries(c).join(':')), level(o) + Object.entries(o).join(':')].join(' ')",
    )
    == "'100a,9:b,2:z,9 100a,9:b,2:c,3:z,9 100a,9:b,2:z,9 100a,9:b,2:z,9 100b,2:a,9:z,9 100a,9:b,2:z,9 011a,1:b,2'"
}

pub fn private_names_are_not_locked_test() {
  assert eval_string(
      helpers
      <> "class A { #n = 1; m() { return ++this.#n } #k() { return 'k' } k() { return this.#k() } }
      const a = Object.freeze(new A);
      class B { constructor() { this.x = 1; Object.freeze(this) } }
      class D extends B { #late = 5; late() { return this.#late++ } }
      [a.m(), a.m(), a.k(), level(a), level(Object.seal(new A)), level(Object.preventExtensions(new A)),
       attempt(() => new D), attempt(() => new (class extends B { y = 1 }))].join(' ')",
    )
    == "'2 3 k 011 011 011 TypeError TypeError'"
}

pub fn a_lock_can_be_tightened_but_not_loosened_test() {
  assert eval_string(
      helpers
      <> "const all = [Object.preventExtensions, Object.seal, Object.freeze];
      const levels = [];
      for (const f of all) for (const g of all) for (const o of [{ a: 1 }, {}, [1], Object.create(null)]) { f(o); g(o); levels.push(level(o)) }
      levels.join(' ')",
    )
    == "'000 011 000 011 010 011 010 011 011 011 011 011 010 011 010 011 010 011 010 011 011 011 011 011 011 011 011 011 011 011 011 011 011 011 011 011'"
}

pub fn a_restored_engine_has_its_objects_still_locked_test() {
  let assert Ok(#(_, eng)) =
    engine.eval(
      engine.new(),
      "var make = lock => lock({ a: 1, b: 2 }), a = make(Object.freeze), b = make(Object.seal);",
    )
  let assert Ok(saved) = engine.serialize(eng)
  let assert Ok(eng) = engine.deserialize(saved)
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(
      eng,
      "var c = make(Object.freeze), d = { ...a };
      for (const o of [a, b, c, d]) { o.a = 5; o.c = 1; delete o.b }
      [a, b, c, d].map(o => JSON.stringify(o) + Object.isFrozen(o) + Object.isSealed(o)).join(' ')",
    )
  assert engine.inspect(eng, value)
    == "'{\"a\":1,\"b\":2}truetrue {\"a\":5,\"b\":2}falsetrue {\"a\":1,\"b\":2}truetrue {\"a\":5,\"c\":1}falsefalse'"
}
