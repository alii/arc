import arc/bytecode/key.{Index, named}
import arc/bytecode/names
import arc/interp/guard
import arc/rt/obj as rt_obj
import arc/rt/types.{
  type JsVal, JFloat, JInt, KHandle, KNum, KStr, KUndef, StringKey, classify,
  mk_bigint, mk_int, mk_number, mk_string, mk_undefined,
}
import arc/rt/val.{is_miss} as rt_val
import erlang_kernels
import gleam/option.{None, Some}
import rt_helpers

pub fn add_numbers_and_strings_test() {
  assert classify(erlang_kernels.add(mk_int(1), mk_int(2))) == KNum(JInt(3))
  assert classify(erlang_kernels.add(mk_int(1), mk_number(JFloat(0.5))))
    == KNum(JFloat(1.5))
  assert classify(erlang_kernels.add(mk_string("a"), mk_int(1))) == KStr("a1")
  assert !is_miss(erlang_kernels.add(mk_int(1), mk_int(2)))
}

pub fn add_object_misses_test() {
  let st = rt_helpers.agent()
  let #(obj, _st) = rt_obj.new_object_literal(st)
  assert is_miss(erlang_kernels.add(obj, mk_int(1)))
  assert is_miss(erlang_kernels.sub(mk_string("3"), obj))
  assert is_miss(erlang_kernels.lt(mk_string("3"), obj))
  assert is_miss(erlang_kernels.eq(mk_string("3"), obj))
  assert is_miss(erlang_kernels.step(obj, 1))
}

pub fn text_with_a_bigint_misses_test() {
  assert is_miss(erlang_kernels.sub(mk_string("3"), mk_bigint(1)))
  assert is_miss(erlang_kernels.lt(mk_string("3"), mk_bigint(1)))
  assert is_miss(erlang_kernels.eq(mk_string("3"), mk_bigint(3)))
}

pub fn text_goes_as_its_number_test() {
  assert classify(erlang_kernels.sub(mk_string("3"), mk_int(1)))
    == KNum(JInt(2))
  assert classify(erlang_kernels.step(mk_string("1"), 1)) == KNum(JInt(2))
  assert rt_val.to_boolean(erlang_kernels.lt(mk_string("1"), mk_int(2)))
  assert rt_val.to_boolean(erlang_kernels.eq(mk_int(1), mk_string("1")))
  assert !rt_val.to_boolean(erlang_kernels.neq(mk_int(1), mk_string("1")))
}

pub fn compare_and_equality_test() {
  assert rt_val.to_boolean(erlang_kernels.lt(mk_int(1), mk_number(JFloat(1.5))))
  assert !is_miss(erlang_kernels.lt(mk_int(1), mk_int(2)))
  assert rt_val.to_boolean(erlang_kernels.strict_eq(
    mk_int(1),
    mk_number(JFloat(1.0)),
  ))
  assert !rt_val.to_boolean(erlang_kernels.strict_eq(mk_int(1), mk_string("1")))
  assert rt_val.to_boolean(erlang_kernels.strict_neq(mk_int(1), mk_string("1")))
  assert !rt_val.to_boolean(erlang_kernels.neq(
    mk_int(1),
    mk_number(JFloat(1.0)),
  ))
  assert classify(erlang_kernels.step(mk_int(1), 1)) == KNum(JInt(2))
  assert classify(erlang_kernels.step(mk_number(JFloat(1.5)), -1))
    == KNum(JFloat(0.5))
  assert rt_val.to_boolean(mk_string("x"))
  assert !rt_val.to_boolean(mk_int(0))
  assert rt_val.is_nullish(mk_undefined())
}

pub fn get_and_put_field_test() {
  let st = rt_helpers.agent()
  let #(obj, st) = rt_obj.new_object_literal(st)
  let #(_, st) = rt_obj.set_prop(st, obj, StringKey(named("x")), mk_int(42))
  assert classify(erlang_kernels.get_field(st, obj, key.named("x")))
    == KNum(JInt(42))
  assert classify(erlang_kernels.get_field(st, obj, key.named("missing")))
    == KUndef
  let assert KHandle(_) =
    classify(erlang_kernels.get_field(st, obj, names.constructor))
  assert is_miss(erlang_kernels.get_field(st, obj, names.proto))
  assert classify(erlang_kernels.get_field(st, mk_string("héllo"), names.length))
    == KNum(JInt(5))
  let assert KHandle(_) =
    classify(erlang_kernels.get_field(st, mk_string("s"), key.named("slice")))
  assert classify(erlang_kernels.get_field(
      st,
      mk_string("s"),
      key.named("nope"),
    ))
    == KUndef
  let assert KHandle(_) =
    classify(erlang_kernels.get_field(st, mk_int(1), key.named("toFixed")))
  assert is_miss(erlang_kernels.get_field(st, mk_string("s"), names.proto))
  assert is_miss(erlang_kernels.get_field(st, mk_undefined(), key.named("x")))
  assert erlang_kernels.type_of(st, obj) == "object"
  assert erlang_kernels.type_of(st, mk_int(0)) == "number"
  let st =
    erlang_kernels.put_field(st, obj, key.named("x"), mk_int(43), create: True)
  assert !is_miss(st)
  let #(v, st) = rt_obj.get_prop(st, obj, StringKey(named("x")))
  assert classify(v) == KNum(JInt(43))
  let st =
    erlang_kernels.put_field(st, obj, key.named("y"), mk_int(1), create: True)
  assert !is_miss(st)
  let #(keys, st) = rt_obj.own_keys(st, handle_of(obj))
  assert keys == [StringKey(named("x")), StringKey(named("y"))]
  let #(desc, st) =
    rt_obj.get_own_property(st, handle_of(obj), StringKey(named("y")))
  let assert Some(types.DataProperty(
    writable: True,
    enumerable: True,
    configurable: True,
    ..,
  )) = desc
  assert is_miss(erlang_kernels.put_field(
    st,
    obj,
    names.proto,
    mk_int(1),
    create: True,
  ))
  let #(_, st) = rt_obj.prevent_extensions(st, handle_of(obj))
  assert is_miss(erlang_kernels.put_field(
    st,
    obj,
    key.named("z"),
    mk_int(1),
    create: True,
  ))
}

pub fn get_and_put_elem_test() {
  let st = rt_helpers.agent()
  let #(arr, st) = rt_obj.new_array(st, [mk_int(10), mk_int(20)])
  assert classify(erlang_kernels.get_elem(st, arr, mk_int(1))) == KNum(JInt(20))
  // no prototype has one either
  assert classify(erlang_kernels.get_elem(st, arr, mk_int(2))) == KUndef
  assert classify(erlang_kernels.get_elem(st, arr, mk_string("0")))
    == KNum(JInt(10))
  let st = erlang_kernels.put_elem(st, arr, mk_int(2), mk_int(30))
  assert !is_miss(st)
  let #(len, st) = rt_obj.get_prop(st, arr, StringKey(names.length))
  assert classify(len) == KNum(JInt(3))
  assert is_miss(erlang_kernels.put_elem(st, arr, mk_int(5), mk_int(1)))
}

fn handle_of(v: JsVal) -> types.Handle {
  let assert KHandle(h) = classify(v)
  h
}

fn array_prototype(
  st: types.Agent,
  arr: JsVal,
) -> #(types.Handle, types.Agent) {
  let #(proto, st) = rt_obj.get_prototype_of(st, handle_of(arr))
  let assert Some(p) = proto
  #(p, st)
}

pub fn put_elem_inherited_setter_on_append_misses_test() {
  let st = rt_helpers.agent()
  let #(arr, st) = rt_obj.new_array(st, [mk_int(10), mk_int(20)])
  let #(proto, st) = array_prototype(st, arr)
  let #(setter, st) =
    rt_helpers.func(st, fn(st, _args) { #(mk_undefined(), st) })
  let #(_, st) =
    rt_obj.define_own_accessor(
      st,
      proto,
      StringKey(Index(2)),
      None,
      Some(setter),
      enumerable: True,
    )
  assert is_miss(erlang_kernels.put_elem(st, arr, mk_int(2), mk_int(30)))
  assert !is_miss(erlang_kernels.put_elem(st, arr, mk_int(1), mk_int(21)))
}

pub fn put_elem_inherited_readonly_on_hole_fill_misses_test() {
  let st = rt_helpers.agent()
  let #(arr, st) = rt_obj.new_array(st, [mk_int(0), mk_int(1), mk_int(2)])
  let #(_, st) = rt_obj.delete_prop(st, handle_of(arr), StringKey(Index(1)))
  assert !is_miss(erlang_kernels.put_elem(st, arr, mk_int(1), mk_int(9)))
  let #(proto, st) = array_prototype(st, arr)
  let #(_, st) =
    rt_obj.define_own_data(
      st,
      proto,
      StringKey(Index(1)),
      mk_string("proto"),
      writable: False,
      enumerable: True,
      configurable: True,
    )
  assert is_miss(erlang_kernels.put_elem(st, arr, mk_int(1), mk_int(9)))
}

pub fn put_elem_frozen_length_on_append_misses_test() {
  let st = rt_helpers.agent()
  let #(arr, st) = rt_obj.new_array(st, [mk_int(1), mk_int(2)])
  let #(_, st) =
    rt_obj.define_own_data(
      st,
      handle_of(arr),
      StringKey(names.length),
      mk_int(2),
      writable: False,
      enumerable: False,
      configurable: False,
    )
  assert is_miss(erlang_kernels.put_elem(st, arr, mk_int(2), mk_int(3)))
  assert !is_miss(erlang_kernels.put_elem(st, arr, mk_int(0), mk_int(7)))
}

pub fn put_elem_sparse_hole_walks_chain_test() {
  let st = rt_helpers.agent()
  let #(arr, st) = rt_obj.new_array(st, [])
  let #(_, st) = rt_obj.set_prop(st, arr, StringKey(Index(100_000)), mk_int(1))
  assert !is_miss(erlang_kernels.put_elem(st, arr, mk_int(5), mk_int(7)))
  let #(object_ctor, st) = rt_helpers.global(st, "Object")
  let #(object_proto, st) = rt_helpers.get(st, object_ctor, "prototype")
  let #(setter, st) =
    rt_helpers.func(st, fn(st, _args) { #(mk_undefined(), st) })
  let #(_, st) =
    rt_obj.define_own_accessor(
      st,
      handle_of(object_proto),
      StringKey(Index(5)),
      None,
      Some(setter),
      enumerable: True,
    )
  assert is_miss(erlang_kernels.put_elem(st, arr, mk_int(5), mk_int(7)))
}

pub fn put_elem_past_index_range_misses_test() {
  let st = rt_helpers.agent()
  let #(arr, st) = rt_obj.new_array(st, [])
  let #(_, st) = rt_obj.set_prop(st, arr, StringKey(Index(100_000)), mk_int(1))
  let #(_, st) =
    rt_obj.set_prop(st, arr, StringKey(names.length), mk_int(4_294_967_295))
  assert is_miss(erlang_kernels.put_elem(
    st,
    arr,
    mk_int(4_294_967_295),
    mk_int(1),
  ))
  assert !is_miss(erlang_kernels.put_elem(
    st,
    arr,
    mk_int(4_294_967_294),
    mk_int(1),
  ))
}

pub fn guard_catches_js_throw_test() {
  let st = rt_helpers.agent()
  let #(obj, st) = rt_obj.new_object_literal(st)
  let assert guard.Value(value:, agent: _) =
    guard.guard3(rt_obj.get_prop, st, obj, StringKey(named("nope")))
  assert classify(value) == KUndef
  let assert guard.Thrown(agent: st, thrown:) =
    guard.guard3(rt_obj.get_prop, st, mk_undefined(), StringKey(named("x")))
  let #(msg, _) = rt_val.to_string(st, thrown)
  assert msg == "TypeError: Cannot read properties of undefined (reading 'x')"
}
