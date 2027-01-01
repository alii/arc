import arc/engine.{Returned}
import arc/internal/tree_array
import arc/rt/integrity
import arc/rt/prop_map
import arc/rt/store as rt_store
import arc/rt/types.{Dense, KHandle, SObject}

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
