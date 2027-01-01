import arc/bytecode/key
import arc/bytecode/opcode
import arc/bytecode/packed_ops
import arc/compiler
import arc/internal/tuple_array
import arc/parser
import arc/rt/types.{JFloat, mk_number, mk_string, mk_undefined}
import gleam/int
import gleam/list

fn round_trip(ops: List(opcode.Op)) -> Nil {
  let packed = packed_ops.from_list(ops)
  assert packed_ops.to_list(packed) == ops
  list.index_map(ops, fn(op, i) {
    assert packed_ops.at(i + 1, packed) == op
  })
  Nil
}

pub fn ops_come_back_as_they_were_test() {
  let name = key.named("aNameTooLongForItsId")
  round_trip([])
  round_trip([opcode.Return])
  round_trip([opcode.CompileSelf, opcode.Return])
  round_trip([
    opcode.GetLocal(0),
    opcode.GetLocal(191),
    opcode.GetLocal(192),
    opcode.GetLocal(65_535),
    opcode.GetLocal(65_536),
    opcode.GetLocal(-1),
    opcode.GetField(name),
    opcode.GetLocalField(3, name),
    opcode.PushConst(mk_string("text")),
    opcode.PushConst(mk_undefined()),
    opcode.Dup,
    opcode.Return,
  ])
}

pub fn zeros_keep_their_signs_test() {
  let ops =
    list.map([0.0, -0.0, 0.0, 1.5], fn(x) {
      opcode.PushConst(mk_number(JFloat(x)))
    })
  round_trip(ops)
}

@external(erlang, "erlang", "tl")
fn literals(packed: packed_ops.PackedOps) -> tuple_array.TupleArray(opcode.Op)

// an op that arc_bytecode_ops_ffi has no number for takes more room
pub fn common_ops_have_a_number_test() {
  let source =
    "function f(a, b) {
       var o = { x: 1, y: a }, n = 0;
       for (var i = 0; i < a.length; i++) { o.x += b[i]; n = n * 2 + i; }
       for (const e of b) if (e && e.z !== n) o.y = e.m(1) || e;
       try { g(o, -n) } catch (e) { throw new Error('no ' + e) }
       return () => [o, typeof n, a == null ? i : b?.c];
     }"
  let assert Ok(#(body, scopes)) = parser.parse_script(source)
  let assert Ok(script) = compiler.compile_script(body, scopes)
  let assert [function] = tuple_array.to_list(script.functions)
  use op <- list.each(packed_ops.to_list(function.bytecode))
  let literals = literals(packed_ops.from_list([op])) |> tuple_array.to_list
  assert !list.contains(literals, op)
}

// with more than 56 literals, then with more than two bytes can count, which also
// makes more bytes than that
pub fn big_functions_test() {
  use count <- list.each([60, 1000, 66_000])
  let ops =
    list.repeat(Nil, count)
    |> list.index_map(fn(_, i) { opcode.PushConst(mk_string(int.to_string(i))) })
  let packed = packed_ops.from_list(ops)
  assert packed_ops.to_list(packed) == ops
  let as_tuple = tuple_array.from_list(ops)
  use pc <- list.each([1, 2, 16, 17, 32, 33, 57, count - 1, count])
  assert packed_ops.at(pc, packed) == tuple_array.element(pc, as_tuple)
}
