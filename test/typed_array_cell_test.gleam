//// Typed arrays and ArrayBuffers, which the heap keeps small for as long as they have
//// no properties of their own.

import arc/engine.{Returned}
import arc/rt/arena
import arc/rt/types.{
  type Agent, type Cell, KHandle, NumKind, SBuffer, SObject, STypedArray,
  Uint8Kind, classify,
}
import gleam/option.{Some}

fn run(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

// the cell of the object `source` gives, as the heap keeps it
fn cell_of(source: String) -> Cell {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  let agent: Agent = engine.agent(eng)
  let assert KHandle(handle) = classify(value)
  let assert Some(cell) = arena.get_option(types.handle_id(handle), agent.cells)
  cell
}

pub fn without_properties_they_are_small_test() {
  let assert STypedArray(
    elem_kind: NumKind(Uint8Kind),
    byte_offset: 0,
    length: 3,
    ..,
  ) = cell_of("new Uint8Array([1, 2, 3])")
  let assert STypedArray(byte_offset: 8, length: 2, ..) =
    cell_of("new Float64Array(4).subarray(1, 3)")
  let assert STypedArray(..) =
    cell_of("var a = new Uint8Array(2); a[1] = 5; a.fill(1); [...a]; a")
  let assert STypedArray(..) =
    cell_of("new (class extends Uint8Array { m() {} })(2)")
  let assert STypedArray(..) =
    cell_of("var a = new Uint8Array(2); a.x = 1; delete a.x; a")
  let assert SBuffer(bytes: <<0, 0>>, ..) = cell_of("new ArrayBuffer(2)")
  let assert SBuffer(bytes: <<7, 9>>, ..) =
    cell_of("var a = new Uint8Array([7, 8]); a[1] = 9; a.buffer")
}

pub fn others_are_objects_test() {
  let assert SObject(..) = cell_of("var a = new Uint8Array(2); a.x = 1; a")
  let assert SObject(..) = cell_of("Object.preventExtensions(new Int8Array(2))")
  let assert SObject(..) =
    cell_of("Object.setPrototypeOf(new Uint8Array(2), null)")
  let assert SObject(..) =
    cell_of("new Uint8Array(new ArrayBuffer(2, { maxByteLength: 4 }))")
  let assert SObject(..) = cell_of("new ArrayBuffer(2, { maxByteLength: 4 })")
  let assert SObject(..) = cell_of("new ArrayBuffer(100000)")
  let assert SObject(..) = cell_of("var b = new ArrayBuffer(2); b.x = 1; b")
  let assert SObject(..) =
    cell_of("var b = new ArrayBuffer(2); b.transfer(); b")
}

pub fn what_a_small_one_has_test() {
  assert run(
      "const show = a => [a.length, a.byteOffset, a.byteLength, a.buffer.byteLength, a[0], a[9],
         typeof a, Object.keys(a).join(''), 'length' in a, '0' in a, '9' in a, a.hasOwnProperty('length'),
         a.hasOwnProperty(0), Object.isExtensible(a), a instanceof Uint8Array,
         Object.prototype.toString.call(a), JSON.stringify(a), String(a), ArrayBuffer.isView(a)].join(' ');
       show(new Uint8Array([7, 8, 9]).subarray(1))",
    )
    == "'2 1 2 3 8  object 01 true true false false true true true [object Uint8Array] {\"0\":8,\"1\":9} 8,9 true'"
  assert run(
      "const b = new Uint8Array([1, 2]).buffer;
       [b.byteLength, typeof b, Object.keys(b).length, 'slice' in b, 'x' in b, b.hasOwnProperty('byteLength'),
        b instanceof ArrayBuffer, String(b), JSON.stringify(b), b.resizable, b.nope, b[0]].join(' ')",
    )
    == "'2 object 0 true false false true [object ArrayBuffer] {} false  '"
}

pub fn first_changes_to_a_small_one_test() {
  let fresh =
    "const fresh = () => new Uint8Array([1, 2, 3]), a = fresh(), name = f => { try { return f() } catch (e) { return e.name } };"
  assert run(fresh <> "a.x = 5; a[1] = 9; [a.x, a, Object.keys(a)].join(' ')")
    == "'5 1,9,3 0,1,2,x'"
  assert run(
      fresh
      <> "Object.setPrototypeOf(a, { get y() { return this[2] } }); [a.y, a[1], a.length].join()",
    )
    == "'3,2,'"
  assert run(
      fresh
      <> "Object.preventExtensions(a); a.z = 1; a[0] = 8; [a.z, a].join(' ')",
    )
    == "' 8,2,3'"
  assert run(fresh <> "name(() => Object.freeze(a))") == "'TypeError'"
  // §10.4.5 only the numbers among the names are special
  assert run(
      fresh
      <> "a['-0'] = 1; a['1.5'] = 2; a[3] = 4; a.Infinity = 5; a['+1'] = 6; a.Name = 7;
          [a['-0'], a['1.5'], a[3], a.Infinity, a['+1'], a.Name, '-0' in a, 'NaN' in a, Object.keys(a)].join()",
    )
    == "',,,,6,7,false,false,0,1,2,+1,Name'"
  assert run(
      fresh
      <> "const o = Object.create(a); o[1] = 5; [o[0], o[1], o[7], name(() => o.length), '7' in o].join()",
    )
    == "'1,5,,TypeError,false'"
  assert run(
      fresh
      <> "const b = new ArrayBuffer(4); b.tag = 'q'; new Uint8Array(b)[2] = 3; [b.tag, b.byteLength, new Uint8Array(b)].join(' ')",
    )
    == "'q 4 0,0,3,0'"
  assert run(
      fresh
      <> "const b = a.buffer.transfer(); [a.length, a.byteOffset, a[0], b.byteLength, new Uint8Array(b)].join(' ')",
    )
    == "'0 0  3 1,2,3'"
}

pub fn methods_found_on_a_small_one_follow_its_prototype_test() {
  assert run(
      "const P = Object.getPrototypeOf(Uint8Array.prototype), fresh = () => new Uint8Array([1, 2]);
       P.twice = function () { return this.map(x => x * 2) };
       const f = a => a.twice(), r = [f(fresh()), f(fresh())];
       P.twice = () => 'new'; r.push(f(fresh()));
       const b = fresh(); b.twice = () => 'own'; r.push(f(b), f(fresh())); r.join(' ')",
    )
    == "'2,4 2,4 new own new'"
  assert run(
      "class V extends Float32Array { get x() { return this[0] } set x(v) { this[0] = v } }
       const v = new V(2); for (let i = 0; i < 20; i++) v.x += i; [v.x, v.length, [...v]].join(' ')",
    )
    == "'190 2 190,0'"
}

pub fn a_saved_engine_keeps_them_test() {
  let assert Ok(#(_, eng)) =
    engine.eval(
      engine.new(),
      "var a = new Uint8Array([1, 2, 3]), b = a.subarray(1), d = new Float64Array([0.5]); d.x = 1",
    )
  let assert Ok(image) = engine.serialize(eng)
  let assert Ok(eng) = engine.deserialize(image)
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(
      eng,
      "b[0] = 9; [a, b, a.buffer === b.buffer, d, d.x, a.slice(1) instanceof Uint8Array].join(' ')",
    )
  assert engine.inspect(eng, value) == "'1,9,3 9,3 true 0.5 1 true'"
}
