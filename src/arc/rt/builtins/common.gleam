// helpers to allocate and install builtin objects

import arc/bytecode/key.{type PropertyKey, named}
import arc/bytecode/names
import arc/internal/tree_array.{type TreeArray}
import arc/rt/call as rt_call
import arc/rt/integrity
import arc/rt/prop_map.{type PropMap}
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type BuiltinPair, type ErrorStack, type Handle, type JsVal,
  type NativeToken, type ObjKind, type Property, AccessorProperty, ArrayObj,
  BuiltinPair, DataProperty, Dense, ErrorObj, NativeFn, NoElements, Ordinary,
  SObject, mk_int, mk_object, mk_string, plain_object,
}
import gleam/list
import gleam/option.{type Option, None, Some}

pub fn accessor_property(
  st: Agent,
  get get: JsVal,
  set set: Option(JsVal),
) -> #(Property, Agent) {
  let #(seq, st) = rt_store.next_prop_seq(st)
  let prop =
    AccessorProperty(
      get: Some(get),
      set:,
      enumerable: False,
      configurable: True,
      seq:,
    )
  #(prop, st)
}

pub fn make_configurable(prop: Property) -> Property {
  case prop {
    DataProperty(..) -> DataProperty(..prop, configurable: True)
    AccessorProperty(..) -> AccessorProperty(..prop, configurable: True)
  }
}

pub fn restamp(st: Agent, prop: Property) -> #(Property, Agent) {
  let #(seq, st) = rt_store.next_prop_seq(st)
  let prop = case prop {
    DataProperty(..) -> DataProperty(..prop, seq:)
    AccessorProperty(..) -> AccessorProperty(..prop, seq:)
  }
  #(prop, st)
}

pub fn fn_name_property(st: Agent, name: String) -> #(Property, Agent) {
  let #(seq, st) = rt_store.next_prop_seq(st)
  #(
    DataProperty(
      value: mk_string(name),
      writable: False,
      enumerable: False,
      configurable: True,
      seq:,
    ),
    st,
  )
}

pub fn fn_length_property(st: Agent, arity: Int) -> #(Property, Agent) {
  let #(seq, st) = rt_store.next_prop_seq(st)
  #(
    DataProperty(
      value: mk_int(arity),
      writable: False,
      enumerable: False,
      configurable: True,
      seq:,
    ),
    st,
  )
}

pub fn fn_prototype_property(st: Agent, proto: Handle) -> #(Property, Agent) {
  rt_store.frozen_property(st, mk_object(proto))
}

pub fn named_props(props: List(#(String, Property))) -> PropMap(Property) {
  use acc, #(k, v) <- list.fold(props, prop_map.new())
  prop_map.insert(acc, named(k), v)
}

pub fn alloc_proto(
  st: Agent,
  proto: Option(Handle),
  props: PropMap(Property),
) -> #(Handle, Agent) {
  let #(h, st) = rt_store.cell_new(st, plain_object(Ordinary, proto, props))
  #(h, rt_store.pin_root(st, h))
}

pub fn alloc_plain_object(
  st: Agent,
  object_proto: Handle,
  props: List(#(String, JsVal)),
) -> #(Handle, Agent) {
  use seq <- rt_store.cell_new_with(st, list.length(props))
  let entries =
    list.index_map(props, fn(entry, i) {
      let #(name, value) = entry
      #(named(name), types.plain_property(value, seq + i))
    })
  plain_object(Ordinary, Some(object_proto), prop_map.from_list(entries))
}

pub fn alloc_rooted_native_fn(
  st: Agent,
  fn_proto: Handle,
  token: NativeToken,
  name: String,
  arity: Int,
) -> #(Handle, Agent) {
  let #(h, st) =
    rt_call.native_new(
      st,
      Some(fn_proto),
      token,
      name,
      arity,
      constructible: False,
    )
  #(h, rt_store.pin_root(st, h))
}

// anonymous closure over a token, e.g. promise resolving functions
pub fn alloc_native_closure(
  st: Agent,
  token: NativeToken,
  arity: Int,
) -> #(JsVal, Agent) {
  let #(h, st) =
    rt_call.native_new(
      st,
      Some(st.realm.function.prototype),
      token,
      "",
      arity,
      constructible: False,
    )
  #(mk_object(h), st)
}

pub fn alloc_methods(
  st: Agent,
  fn_proto: Handle,
  specs: List(#(String, NativeToken, Int)),
) -> #(List(#(String, Property)), Agent) {
  use #(props, st), #(name, token, arity) <- list.fold(specs, #([], st))
  let #(fn_h, st) = alloc_rooted_native_fn(st, fn_proto, token, name, arity)
  let #(prop, st) = rt_store.builtin_property(st, mk_object(fn_h))
  #([#(name, prop), ..props], st)
}

pub fn alloc_getters(
  st: Agent,
  fn_proto: Handle,
  specs: List(#(String, NativeToken)),
) -> #(List(#(String, Property)), Agent) {
  use #(props, st), #(name, token) <- list.fold(specs, #([], st))
  let #(fn_h, st) =
    alloc_rooted_native_fn(st, fn_proto, token, "get " <> name, 0)
  let #(prop, st) = accessor_property(st, get: mk_object(fn_h), set: None)
  #([#(name, prop), ..props], st)
}

pub fn alloc_get_set_accessor(
  st: Agent,
  fn_proto: Handle,
  get: NativeToken,
  set: NativeToken,
  name: String,
) -> #(Property, Agent) {
  let #(get_h, st) =
    alloc_rooted_native_fn(st, fn_proto, get, "get " <> name, 0)
  let #(set_h, st) =
    alloc_rooted_native_fn(st, fn_proto, set, "set " <> name, 1)
  accessor_property(st, get: mk_object(get_h), set: Some(mk_object(set_h)))
}

fn ctor_properties(
  st: Agent,
  proto: Handle,
  name: String,
  arity: Int,
  extras: List(#(String, Property)),
) -> #(List(#(String, Property)), Agent) {
  let #(len_p, st) = fn_length_property(st, arity)
  let #(name_p, st) = fn_name_property(st, name)
  let #(proto_p, st) = fn_prototype_property(st, proto)
  // restamp extras so they sort after length/name/prototype
  let #(extras, st) = {
    use #(es, st), #(k, p) <- list.fold(extras, #([], st))
    let #(p, st) = restamp(st, p)
    #([#(k, p), ..es], st)
  }
  #(
    [
      #("length", len_p),
      #("name", name_p),
      #("prototype", proto_p),
      ..list.reverse(extras)
    ],
    st,
  )
}

fn proto_properties(
  st: Agent,
  ctor: Handle,
  extras: List(#(String, Property)),
) -> #(List(#(String, Property)), Agent) {
  let #(ctor_p, st) = rt_store.builtin_property(st, mk_object(ctor))
  #([#("constructor", ctor_p), ..extras], st)
}

pub fn init_type(
  st: Agent,
  parent_proto: Handle,
  ctor_parent: Handle,
  proto_props: List(#(String, Property)),
  ctor_token: fn(Handle) -> NativeToken,
  name: String,
  arity: Int,
  ctor_props: List(#(String, Property)),
) -> #(BuiltinPair, Agent) {
  let #(proto_h, st) = alloc_proto(st, Some(parent_proto), prop_map.new())
  init_type_on(
    st,
    proto_h,
    ctor_parent,
    proto_props,
    ctor_token,
    name,
    arity,
    ctor_props,
    constructible: True,
  )
}

pub fn init_wrapper_type(
  st: Agent,
  parent_proto: Handle,
  ctor_parent: Handle,
  proto_props: List(#(String, Property)),
  ctor_token: fn(Handle) -> NativeToken,
  name: String,
  arity: Int,
  ctor_props: List(#(String, Property)),
  proto_kind proto_kind: ObjKind,
) -> #(BuiltinPair, Agent) {
  let #(bt, st) =
    init_type(
      st,
      parent_proto,
      ctor_parent,
      proto_props,
      ctor_token,
      name,
      arity,
      ctor_props,
    )
  let st =
    rt_store.cell_update(st, bt.prototype, fn(cell) {
      let assert SObject(..) = cell
      SObject(..cell, kind: proto_kind)
    })
  #(bt, st)
}

pub fn init_namespace(
  st: Agent,
  object_proto: Handle,
  tag: String,
  props: List(#(String, Property)),
) -> #(Handle, Agent) {
  let #(#(tag_key, tag), st) = string_tag_property(st, tag)
  let #(h, st) =
    rt_store.cell_new(
      st,
      SObject(
        kind: Ordinary,
        proto: Some(object_proto),
        props: named_props(props) |> prop_map.insert(tag_key, tag),
        elements: NoElements,
        extensible: integrity.True,
      ),
    )
  #(h, rt_store.pin_root(st, h))
}

// installs a constructor over an already allocated prototype
pub fn init_type_on(
  st: Agent,
  proto_h: Handle,
  ctor_parent: Handle,
  proto_props: List(#(String, Property)),
  ctor_token: fn(Handle) -> NativeToken,
  name: String,
  arity: Int,
  ctor_props: List(#(String, Property)),
  constructible constructible: Bool,
) -> #(BuiltinPair, Agent) {
  let #(ctor_all_props, st) =
    ctor_properties(st, proto_h, name, arity, ctor_props)
  let #(ctor_h, st) =
    rt_store.cell_new(
      st,
      plain_object(
        NativeFn(
          token: ctor_token(proto_h),
          name:,
          length: arity,
          constructible:,
          birth: types.BirthSettled,
        ),
        Some(ctor_parent),
        named_props(ctor_all_props),
      ),
    )
  let st = rt_store.pin_root(st, ctor_h)
  let #(all_proto_props, st) = proto_properties(st, ctor_h, proto_props)
  let st =
    rt_store.cell_update(st, proto_h, fn(cell) {
      let assert SObject(props: existing, ..) = cell
      let merged = {
        use acc, #(k, v) <- list.fold(all_proto_props, existing)
        prop_map.insert(acc, named(k), v)
      }
      SObject(..cell, props: merged)
    })
  #(BuiltinPair(prototype: proto_h, constructor: ctor_h), st)
}

pub fn add_named_properties(
  st: Agent,
  h: Handle,
  props: List(#(String, Property)),
) -> Agent {
  use st, #(name, prop) <- list.fold(props, st)
  add_named_property(st, h, name, prop)
}

pub fn add_named_property(
  st: Agent,
  h: Handle,
  name: String,
  prop: Property,
) -> Agent {
  rt_store.cell_update(st, h, fn(cell) {
    let assert SObject(props:, ..) = cell
    SObject(..cell, props: prop_map.insert(props, named(name), prop))
  })
}

pub fn add_symbol_property(
  st: Agent,
  h: Handle,
  sym: PropertyKey,
  prop: Property,
) -> Agent {
  rt_store.cell_update(st, h, fn(cell) {
    let assert SObject(props:, ..) = cell
    SObject(..cell, props: prop_map.insert(props, sym, prop))
  })
}

pub fn string_tag_property(
  st: Agent,
  name: String,
) -> #(#(PropertyKey, Property), Agent) {
  let #(prop, st) = rt_store.frozen_property(st, mk_string(name))
  #(#(names.symbol_to_string_tag, make_configurable(prop)), st)
}

pub fn add_string_tag(st: Agent, h: Handle, name: String) -> Agent {
  let #(#(sym, prop), st) = string_tag_property(st, name)
  add_symbol_property(st, h, sym, prop)
}

pub fn add_species_accessor(
  st: Agent,
  fn_proto: Handle,
  ctor_h: Handle,
) -> Agent {
  let #(getter, st) =
    alloc_rooted_native_fn(
      st,
      fn_proto,
      types.ReturnThis,
      "get [Symbol.species]",
      0,
    )
  let #(prop, st) = accessor_property(st, get: mk_object(getter), set: None)
  add_symbol_property(st, ctor_h, names.symbol_species, prop)
}

// true when a species lookup on pair still yields its ctor without running user code
@external(erlang, "arc_rt_species_ffi", "species_intact")
pub fn species_intact(st: Agent, pair: BuiltinPair) -> Bool

// true when the prototype's constructor is still the constructor
@external(erlang, "arc_rt_species_ffi", "makes")
pub fn constructor_intact(st: Agent, pair: BuiltinPair) -> Bool

pub fn alloc_error_object(
  st: Agent,
  proto: Handle,
  props: PropMap(Property),
  stack: ErrorStack,
) -> #(Handle, Agent) {
  rt_store.cell_new(st, plain_object(ErrorObj(stack:), Some(proto), props))
}

pub fn alloc_array(
  st: Agent,
  values: List(JsVal),
  array_proto: Handle,
) -> #(Handle, Agent) {
  alloc_array_of(st, tree_array.from_list(values), array_proto)
}

/// an array of values that have no holes among them
pub fn alloc_array_of(
  st: Agent,
  values: TreeArray(JsVal),
  array_proto: Handle,
) -> #(Handle, Agent) {
  let len = tree_array.size(values)
  let elements = case len {
    0 -> NoElements
    _ -> Dense(values)
  }
  rt_store.cell_new(
    st,
    SObject(
      kind: ArrayObj(length: len),
      proto: case st.realm.shared.array_proto {
        Some(usual) as shared if usual == array_proto -> shared
        _ -> Some(array_proto)
      },
      props: prop_map.new(),
      elements:,
      extensible: integrity.True,
    ),
  )
}
