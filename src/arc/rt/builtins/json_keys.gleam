//// reading an object the way both directions of JSON do

import arc/bytecode/key.{
  type PropertyKey, Index, Named, Private, PrivateMethod, Symbol,
}
import arc/rt/abstract_ops as rt_abstract_ops
import arc/rt/obj as rt_obj
import arc/rt/prop_map.{type PropMap}
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Handle, type JsVal, type ShapeOffsets, Ordinary, SObject,
  SShapedObject, mk_object, mk_undefined,
}
import arc/rt/val as rt_val
import gleam/option.{None}

pub fn get(st: Agent, holder: Handle, pk: PropertyKey) -> #(JsVal, Agent) {
  // canonical keys, so a named key never spells an index
  case pk {
    Named(..) -> rt_val.get_named(st, mk_object(holder), pk, None)
    Index(i) -> rt_abstract_ops.get_index(st, mk_object(holder), i)
    Private(..) | PrivateMethod(..) | Symbol(..) -> #(mk_undefined(), st)
  }
}

pub fn enumerable(st: Agent, h: Handle) -> #(List(PropertyKey), Agent) {
  case rt_store.cell_get(st, h) {
    // shaped slots are all plain enumerable data
    SShapedObject(shape:, ..) -> #(shaped_keys(shape.1), st)
    SObject(kind: Ordinary, props:, elements: types.NoElements, ..) -> #(
      plain_enumerable_keys(props),
      st,
    )
    _ -> rt_obj.enumerable_own_keys(st, h)
  }
}

@external(erlang, "arc_rt_json_ffi", "shaped_keys")
fn shaped_keys(offsets: ShapeOffsets) -> List(PropertyKey)

@external(erlang, "arc_rt_json_ffi", "plain_enumerable_keys")
fn plain_enumerable_keys(props: PropMap(types.Property)) -> List(PropertyKey)
