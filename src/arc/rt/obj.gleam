import arc/bytecode/key.{type PropertyKey, Index, Named, Private, named}
import arc/bytecode/names
import arc/internal/tree_array
import arc/internal/unsafe
import arc/rt/buffer
import arc/rt/bytecode.{FuncTemplate}
import arc/rt/elements
import arc/rt/integrity.{type Integrity}
import arc/rt/limits
import arc/rt/prop_map.{type PropMap}
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Cell, type Handle, type JsElements, type JsVal, type ObjKind,
  type ObjectKey, type ParsedDesc, type Property, type ShapeSlots, type SymbolId,
  type TypedArrayKind, AccessorProperty, Agent, ArgumentsObj, ArrayObj,
  BirthPending, BirthSettled, BoundFn, BytecodeFn, CompiledFn, DataProperty,
  Dense, KHandle, KNull, KTdz, KUndef, ModuleNamespace, NoElements, Ordinary,
  ParsedDesc, ProxyObj, SAsyncContext, SAsyncGen, SBox, SDisposeCapability,
  SGather, SGenerator, SObject, SShapedObject, ShapeDesc, Store, StringKey,
  StringObj, SymbolKey, TypedArrayObj, WatchedObj,
}
import arc/rt/utf8
import arc/rt/val as rt_val
import gleam/bool
import gleam/dict.{type Dict}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/pair
import gleam/result
import gleam/set
import gleam/string

@external(erlang, "arc_rt_obj_ffi", "shape_slots_new")
pub fn shape_slots_new() -> ShapeSlots

@external(erlang, "arc_rt_obj_ffi", "shape_slots_from")
pub fn shape_slots_from(values: List(JsVal)) -> ShapeSlots

@external(erlang, "arc_rt_obj_ffi", "shape_slots_get")
pub fn shape_slots_get(slots: ShapeSlots, off: Int) -> JsVal

@external(erlang, "arc_rt_obj_ffi", "shape_slots_set")
pub fn shape_slots_set(slots: ShapeSlots, off: Int, v: JsVal) -> ShapeSlots

@external(erlang, "arc_rt_obj_ffi", "shape_slots_append")
pub fn shape_slots_append(slots: ShapeSlots, v: JsVal) -> ShapeSlots

// returns SObject or SShapedObject only
fn read_object(st: Agent, h: Handle) -> Cell {
  case rt_store.cell_get(st, h) {
    SObject(..) as obj -> obj
    SShapedObject(..) as s -> s
    SBox(..)
    | SGenerator(..)
    | SAsyncGen(..)
    | SAsyncContext(..)
    | SDisposeCapability(..)
    | SGather(..) ->
      panic as "rt_obj: internal data cell used as JS receiver (engine invariant)"
  }
}

fn own_property_shaped(
  offsets: types.ShapeOffsets,
  slots: types.ShapeSlots,
  pk: PropertyKey,
) -> Option(Property) {
  use off <- option.map(shape_offset(offsets, pk))
  DataProperty(
    value: shape_slots_get(slots, off),
    writable: True,
    enumerable: True,
    configurable: True,
    seq: off,
  )
}

type ShapeLookup {
  SlotAt(offset: Int)
  NoSlot
  // another name with the same id has the place this one would take
  IdTaken
}

fn look_up_shape(offsets: types.ShapeOffsets, pk: PropertyKey) -> ShapeLookup {
  case pk {
    Named(id, name) ->
      case dict.get(offsets, id) {
        Ok(#(Named(_, held), off)) if held == name -> SlotAt(off)
        Ok(_) -> IdTaken
        Error(Nil) -> NoSlot
      }
    Index(_) | Private(..) -> NoSlot
  }
}

fn shape_offset(offsets: types.ShapeOffsets, pk: PropertyKey) -> Option(Int) {
  case look_up_shape(offsets, pk) {
    SlotAt(off) -> Some(off)
    NoSlot | IdTaken -> None
  }
}

fn read_own_and_proto(
  st: Agent,
  h: Handle,
  key: ObjectKey,
) -> #(Option(Property), Option(Handle)) {
  own_and_proto_of_cell(st, read_object(st, h), key)
}

fn own_and_proto_of_cell(
  st: Agent,
  cell: Cell,
  key: ObjectKey,
) -> #(Option(Property), Option(Handle)) {
  case cell {
    SShapedObject(offsets:, proto:, slots:, ..) -> #(
      case key {
        StringKey(pk) -> own_property_shaped(offsets, slots, pk)
        SymbolKey(_) -> None
      },
      proto,
    )
    SObject(kind:, proto:, props:, symbol_props:, elements:, extensible:) -> #(
      case key {
        StringKey(pk) ->
          own_property_of(st, kind, props, elements, extensible, pk)
        SymbolKey(sym) -> own_symbol_property_of(symbol_props, sym)
      },
      proto,
    )
    _ -> #(None, None)
  }
}

// §10.4.5 numeric index keys never reach the proto chain
fn typed_array_absorbs(cell: Cell, key: ObjectKey) -> Bool {
  case cell, key {
    SObject(kind: TypedArrayObj(..), ..), StringKey(Index(_)) -> True
    SObject(kind: TypedArrayObj(..), ..), StringKey(Named(_, s)) ->
      buffer.is_canonical_numeric_string(s)
    _, _ -> False
  }
}

pub fn as_sobject(cell: Cell) -> Cell {
  case cell {
    SShapedObject(proto:, slots:, offsets:, ..) -> {
      let props =
        dict.fold(offsets, prop_map.new(), fn(acc, _id, slot) {
          let #(key, off) = slot
          let value = shape_slots_get(slots, off)
          prop_map.insert(
            acc,
            key,
            types.DataProperty(
              value: value,
              writable: True,
              enumerable: True,
              configurable: True,
              seq: off,
            ),
          )
        })
      types.SObject(
        kind: Ordinary,
        proto: proto,
        props: props,
        symbol_props: [],
        elements: types.NoElements,
        extensible: integrity.True,
      )
    }
    _ -> cell
  }
}

// write paths call this so the update sees a plain SObject
pub fn devolve(st: Agent, h: Handle) -> Agent {
  case rt_store.cell_get(st, h) {
    SShapedObject(..) as s -> rt_store.cell_set(st, h, as_sobject(s))
    _ -> st
  }
}

// a plain object given a new name through a computed key is a dictionary:
// it leaves its shape so each new key does not mint another one
pub fn devolve_dictionary(st: Agent, receiver: JsVal, key: ObjectKey) -> Agent {
  case types.classify(receiver), key {
    types.KHandle(h), StringKey(Named(..) as pk) ->
      case rt_store.cell_get(st, h) {
        SShapedObject(proto: Some(proto), offsets:, ..) as s
          if proto == st.realm.object.prototype
        ->
          case shape_offset(offsets, pk) {
            Some(_) -> st
            None -> rt_store.cell_set(st, h, as_sobject(s))
          }
        _ -> st
      }
    _, _ -> st
  }
}

// props dict wins over dense elements, check it first
fn own_property_of(
  st: Agent,
  kind: ObjKind,
  props: PropMap(Property),
  elements: JsElements,
  extensible: Integrity,
  key: PropertyKey,
) -> Option(Property) {
  case kind, key {
    TypedArrayObj(buffer: buf, elem_kind:, byte_offset:, length:), Index(idx) ->
      buffer.typed_array_element_live(
        st,
        buf,
        elem_kind,
        byte_offset,
        length,
        idx,
      )
      |> option.map(fn(v) {
        // seq 0: index keys enumerate numerically
        case buffer.is_immutable(st, buf) {
          True ->
            DataProperty(
              value: v,
              writable: False,
              enumerable: True,
              configurable: False,
              seq: 0,
            )
          False ->
            types.DataProperty(
              value: v,
              writable: True,
              enumerable: True,
              configurable: True,
              seq: 0,
            )
        }
      })
    TypedArrayObj(..), Named(_, s) ->
      case buffer.is_canonical_numeric_string(s) {
        True -> None
        False -> prop_map.get(props, key) |> option.from_result
      }
    TypedArrayObj(..), Private(..) ->
      prop_map.get(props, key) |> option.from_result
    // §10.4.2 length value tracks ArrayObj, dict holds attributes only
    ArrayObj(length:), Named(_, "length") ->
      case prop_map.get(props, key) {
        Ok(DataProperty(writable:, enumerable:, configurable:, ..)) ->
          Some(DataProperty(
            value: types.mk_int(length),
            writable: writable && extensible != integrity.Frozen,
            enumerable:,
            configurable:,
            seq: 0,
          ))
        _ ->
          Some(DataProperty(
            value: types.mk_int(length),
            writable: extensible != integrity.Frozen,
            enumerable: False,
            configurable: False,
            seq: 0,
          ))
      }
    // §10.4.3.5 string exotic virtual own props
    StringObj(value: s), Named(_, "length") -> Some(string_length_property(s))
    StringObj(value: s), Index(i) ->
      string_index_property(s, i)
      |> option.lazy_or(fn() { prop_map.get(props, key) |> option.from_result })
    ArrayObj(_), Index(i) | ArgumentsObj(..), Index(i) ->
      case prop_map.get(props, key) {
        Ok(prop) -> Some(prop)
        Error(Nil) ->
          elements.get_option(elements, i)
          |> option.map(types.DataProperty(
            value: _,
            writable: extensible != integrity.Frozen,
            enumerable: True,
            configurable: elements_configurable(extensible),
            seq: 0,
          ))
      }
    BytecodeFn(template:, env:, birth: BirthPending(_), ..), Named(_, "length")
    ->
      Some(birth_prop(
        types.mk_int(bytecode.birth_name_and_length(template, env).1),
        0,
      ))
    BytecodeFn(template:, env:, birth: BirthPending(_), ..), Named(_, "name") ->
      Some(birth_prop(
        types.mk_string(bytecode.birth_name_and_length(template, env).0),
        1,
      ))
    CompiledFn(length:, birth: BirthPending(_), ..), Named(_, "length") ->
      Some(birth_prop(types.mk_int(length), 0))
    CompiledFn(name:, birth: BirthPending(_), ..), Named(_, "name") ->
      Some(birth_prop(types.mk_string(name), 1))
    BoundFn(length:, birth: BirthPending(_), ..), Named(_, "length") ->
      Some(birth_prop(length, 0))
    BoundFn(target_name:, birth: BirthPending(_), ..), Named(_, "name") ->
      Some(birth_prop(types.mk_string("bound " <> target_name), 1))
    _, _ -> prop_map.get(props, key) |> option.from_result
  }
}

fn elements_configurable(extensible: Integrity) -> Bool {
  case extensible {
    integrity.True | integrity.False -> True
    integrity.Sealed | integrity.Frozen -> False
  }
}

pub type OwnIndex {
  OwnIndexValue(JsVal)
  OwnIndexProperty(Property)
  OwnIndexAbsent(proto: Option(Handle))
  OwnIndexExotic
}

pub fn get_own_index(st: Agent, h: Handle, idx: Int) -> OwnIndex {
  case read_object(st, h) {
    SObject(kind: ProxyObj(..), ..)
    | SObject(kind: ModuleNamespace(..), ..)
    | SObject(kind: TypedArrayObj(..), ..) -> OwnIndexExotic
    SObject(kind: ArrayObj(_), props:, elements:, proto:, ..)
    | SObject(kind: ArgumentsObj(..), props:, elements:, proto:, ..) ->
      case prop_map.get(props, Index(idx)) {
        Ok(prop) -> OwnIndexProperty(prop)
        Error(Nil) ->
          case elements.get_option(elements, idx) {
            Some(v) -> OwnIndexValue(v)
            None -> OwnIndexAbsent(proto)
          }
      }
    cell ->
      case own_and_proto_of_cell(st, cell, StringKey(Index(idx))) {
        #(Some(prop), _) -> OwnIndexProperty(prop)
        #(None, proto) -> OwnIndexAbsent(proto)
      }
  }
}

fn own_symbol_property_of(
  symbol_props: List(#(SymbolId, Property)),
  sym: SymbolId,
) -> Option(Property) {
  list.key_find(symbol_props, sym) |> option.from_result
}

// §10.4.3.4 step 10
fn string_length_property(s: String) -> Property {
  types.DataProperty(
    value: types.mk_int(utf8.length(s)),
    writable: False,
    enumerable: False,
    configurable: False,
    seq: 0,
  )
}

// §10.4.3.5 steps 5-10
fn string_index_property(s: String, i: Int) -> Option(Property) {
  use ch <- option.map(utf8.char_at(s, i))
  DataProperty(
    value: types.mk_string(ch),
    writable: False,
    enumerable: True,
    configurable: False,
    seq: 0,
  )
}

// §7.2.10 samevalue, non-numbers by classified kind not raw term
fn same_value(a: JsVal, b: JsVal) -> Bool {
  case types.classify(a), types.classify(b) {
    types.KNum(_), types.KNum(_) -> rt_val.same_value(a, b)
    ka, kb -> ka == kb
  }
}

// §10.4.3.5 stringgetownproperty
pub fn string_exotic_own_property(
  s: String,
  key: ObjectKey,
) -> Option(Property) {
  case key {
    StringKey(Named(_, "length")) -> Some(string_length_property(s))
    StringKey(Index(i)) -> string_index_property(s, i)
    _ -> None
  }
}

// §6.2.6.1
fn desc_is_accessor(d: ParsedDesc) -> Bool {
  option.is_some(d.get) || option.is_some(d.set)
}

// §6.2.6.2
fn desc_is_data(d: ParsedDesc) -> Bool {
  option.is_some(d.value) || option.is_some(d.writable)
}

fn key_text(k: ObjectKey) -> String {
  case k {
    StringKey(pk) -> key.to_text(pk)
    SymbolKey(sym) -> types.symbol_descriptive_string(sym)
  }
}

fn key_quoted(k: ObjectKey) -> String {
  case k {
    StringKey(pk) -> "'" <> key.to_text(pk) <> "'"
    SymbolKey(_) -> "[symbol]"
  }
}

pub fn object_key_value(key: ObjectKey) -> JsVal {
  case key {
    StringKey(pk) -> types.mk_string(key.to_text(pk))
    SymbolKey(sym) -> types.mk_symbol(sym)
  }
}

fn object_key_of_value(v: JsVal) -> Option(ObjectKey) {
  case types.classify(v) {
    types.KStr(s) -> Some(StringKey(key.canonical(s)))
    types.KSym(sym) -> Some(SymbolKey(sym))
    _ -> None
  }
}

fn alloc_plain(st: Agent, entries: List(#(String, JsVal))) -> #(Handle, Agent) {
  let object_proto = st.realm.object.prototype
  use seq <- rt_store.cell_new_with(st, list.length(entries))
  let props =
    list.index_map(entries, fn(entry, i) {
      let #(name, value) = entry
      #(
        named(name),
        types.DataProperty(
          value: value,
          writable: True,
          enumerable: True,
          configurable: True,
          seq: seq + i,
        ),
      )
    })
  types.SObject(
    kind: Ordinary,
    proto: Some(object_proto),
    props: prop_map.from_list(props),
    symbol_props: [],
    elements: types.NoElements,
    extensible: integrity.True,
  )
}

pub fn new_object(st: Agent, proto: Option(Handle)) -> #(Handle, Agent) {
  rt_store.cell_new(
    st,
    types.SObject(
      kind: Ordinary,
      proto: proto,
      props: prop_map.new(),
      symbol_props: [],
      elements: types.NoElements,
      extensible: integrity.True,
    ),
  )
}

// §10.1.13 for `new`, born on the empty shape
pub fn new_receiver(st: Agent, proto: Handle) -> #(Handle, Agent) {
  rt_store.cell_new(
    st,
    SShapedObject(
      shape_id: 0,
      proto: Some(proto),
      slots: shape_slots_new(),
      offsets: dict.new(),
    ),
  )
}

pub fn new_object_literal(st: Agent) -> #(JsVal, Agent) {
  let #(h, st) = new_object(st, st.realm.shared.object_proto)
  #(types.mk_object(h), st)
}

// fn birth props: length seq 0, name seq 1, prototype seq 2
pub const prototype_seq = 2

fn birth_prop(value: JsVal, seq: Int) -> Property {
  DataProperty(
    value:,
    writable: False,
    enumerable: False,
    configurable: True,
    seq:,
  )
}

pub fn constructor_props(f: Handle) -> PropMap(Property) {
  prop_map.from_list([
    #(
      names.constructor,
      types.DataProperty(
        value: types.mk_object(f),
        writable: True,
        enumerable: False,
        configurable: True,
        seq: 0,
      ),
    ),
  ])
}

type PendingBirth {
  PendingBirth(length: JsVal, name: String, prototype_parent: Option(Handle))
}

fn pending_birth(cell: Cell) -> Option(PendingBirth) {
  case cell {
    SObject(
      kind: BytecodeFn(template:, env:, birth: BirthPending(parent), ..),
      ..,
    ) -> {
      let #(name, length) = bytecode.birth_name_and_length(template, env)
      Some(PendingBirth(types.mk_int(length), name, parent))
    }
    SObject(
      kind: CompiledFn(length:, name:, birth: BirthPending(parent), ..),
      ..,
    ) -> Some(PendingBirth(types.mk_int(length), name, parent))
    SObject(
      kind: BoundFn(length:, target_name:, birth: BirthPending(parent), ..),
      ..,
    ) -> Some(PendingBirth(length, "bound " <> target_name, parent))
    _ -> None
  }
}

fn is_birth_key(key: ObjectKey) -> Bool {
  case key {
    StringKey(Named(_, "length"))
    | StringKey(Named(_, "name"))
    | StringKey(Named(_, "prototype")) -> True
    _ -> False
  }
}

// moves pending length/name/prototype into props
fn settle_birth(
  st: Agent,
  f: Handle,
  cell: Cell,
  pending: PendingBirth,
) -> Agent {
  let PendingBirth(length:, name:, prototype_parent: parent) = pending
  let assert SObject(kind:, props:, ..) = cell
  let props =
    props
    |> prop_map.insert(names.length, birth_prop(length, 0))
    |> prop_map.insert(names.name, birth_prop(types.mk_string(name), 1))
  let #(props, st) = case parent {
    None -> #(props, st)
    Some(parent) -> {
      let #(proto, st) =
        rt_store.cell_new(
          st,
          types.SObject(
            kind: Ordinary,
            proto: Some(parent),
            props: constructor_props(f),
            symbol_props: [],
            elements: types.NoElements,
            extensible: integrity.True,
          ),
        )
      let prototype =
        DataProperty(
          value: types.mk_object(proto),
          writable: True,
          enumerable: False,
          configurable: False,
          seq: prototype_seq,
        )
      #(prop_map.insert(props, names.prototype, prototype), st)
    }
  }
  let kind = case kind {
    BytecodeFn(..) -> BytecodeFn(..kind, birth: BirthSettled)
    CompiledFn(..) -> CompiledFn(..kind, birth: BirthSettled)
    BoundFn(..) -> BoundFn(..kind, birth: BirthSettled)
    _ -> kind
  }
  rt_store.cell_set(st, f, SObject(..cell, kind:, props:))
}

fn settle(st: Agent, h: Handle, cell: Cell) -> #(Cell, Agent) {
  case pending_birth(cell) {
    Some(pending) -> {
      let st = settle_birth(st, h, cell, pending)
      #(read_object(st, h), st)
    }
    None -> #(cell, st)
  }
}

fn read_settled(st: Agent, h: Handle, key: ObjectKey) -> #(Cell, Agent) {
  let cell = read_object(st, h)
  case is_birth_key(key) {
    True -> settle(st, h, cell)
    False -> #(cell, st)
  }
}

pub fn name_if_anonymous(st: Agent, f: Handle, name: String) -> Agent {
  use cell <- rt_store.cell_update(st, f)
  case cell {
    SObject(
      kind: BytecodeFn(template:, env:, birth: BirthPending(_), ..) as kind,
      ..,
    ) ->
      case bytecode.birth_name_and_length(template, env).0 {
        "" ->
          SObject(
            ..cell,
            kind: BytecodeFn(
              ..kind,
              template: FuncTemplate(..template, name: Some(name)),
            ),
          )
        _ -> cell
      }
    SObject(kind: CompiledFn(name: "", birth: BirthPending(_), ..) as kind, ..) ->
      SObject(..cell, kind: CompiledFn(..kind, name:))
    SObject(kind: BytecodeFn(..), props:, ..)
    | SObject(kind: CompiledFn(..), props:, ..) ->
      case prop_map.get(props, names.name) {
        Ok(DataProperty(value: v, seq:, ..)) ->
          case types.classify(v) {
            types.KStr("") ->
              SObject(
                ..cell,
                props: prop_map.insert(
                  props,
                  names.name,
                  birth_prop(types.mk_string(name), seq),
                ),
              )
            _ -> cell
          }
        _ -> cell
      }
    _ -> cell
  }
}

// §10.1.1 / §10.5.1
pub fn get_prototype_of(st: Agent, obj: Handle) -> #(Option(Handle), Agent) {
  case read_object(st, obj) {
    SObject(kind: ProxyObj(target:, handler:, revoked:), ..) ->
      proxy_get_prototype_of(st, Proxy(target:, handler:, revoked:))
    SObject(proto:, ..) | SShapedObject(proto:, ..) -> #(proto, st)
    _ -> #(None, st)
  }
}

pub type SetProtoFail {
  NotExtensible
  Cyclic
  Immutable
  TrapRefused
}

pub fn set_proto_fail_message(fail: SetProtoFail) -> String {
  case fail {
    NotExtensible -> "Cannot set prototype of a non-extensible object"
    Cyclic -> "Cyclic __proto__ value"
    Immutable -> "Immutable prototype object cannot have its prototype set"
    TrapRefused -> "'setPrototypeOf' on proxy: trap returned falsish"
  }
}

// §10.1.2.1 / §10.5.2, the single dispatch for every caller
pub fn set_prototype_of(
  st: Agent,
  obj: Handle,
  new_proto: Option(Handle),
) -> #(Result(Nil, SetProtoFail), Agent) {
  let st = devolve(st, obj)
  let assert SObject(kind:, proto: current, extensible:, ..) =
    read_object(st, obj)
  use <- proxy_or(kind, fn(p) {
    let #(ok, st) = proxy_set_prototype_of(st, p, new_proto)
    case ok {
      True -> #(Ok(Nil), st)
      False -> #(Error(TrapRefused), st)
    }
  })
  use <- bool.guard(new_proto == current, #(Ok(Nil), st))
  // §10.4.7.2 object.prototype has an immutable prototype
  use <- bool.guard(obj == st.realm.object.prototype, #(Error(Immutable), st))
  use <- bool.guard(extensible != integrity.True, #(Error(NotExtensible), st))
  use <- bool.guard(would_create_cycle(st, obj, new_proto), #(Error(Cyclic), st))
  let st =
    rt_store.cell_update(st, obj, fn(cell) {
      let assert SObject(..) = cell
      SObject(..cell, proto: new_proto)
    })
  #(Ok(Nil), st)
}

// annex b §b.3.1 __proto__ in object literal
pub fn set_proto(st: Agent, obj: Handle, v: JsVal) -> #(Bool, Agent) {
  let set_to = fn(new_proto) {
    let #(res, st) = set_prototype_of(st, obj, new_proto)
    #(result.is_ok(res), st)
  }
  case types.classify(v) {
    KHandle(p) -> set_to(Some(p))
    KNull -> set_to(None)
    _ -> #(False, st)
  }
}

// §10.1.2.1 step 7, proxies end the walk
fn would_create_cycle(
  st: Agent,
  target: Handle,
  new_proto: Option(Handle),
) -> Bool {
  case new_proto {
    None -> False
    Some(p) if p == target -> True
    Some(p) ->
      case read_object(st, p) {
        SObject(kind: ProxyObj(..), ..) -> False
        SObject(proto: next, ..) | SShapedObject(proto: next, ..) ->
          would_create_cycle(st, target, next)
        _ -> False
      }
  }
}

// §10.1.8.1 ordinaryget; primitives read without wrapping
pub fn get_prop(st: Agent, recv: JsVal, key: ObjectKey) -> #(JsVal, Agent) {
  case types.classify(recv) {
    KHandle(h) -> get_from(st, h, key, recv)
    KUndef | KNull ->
      rt_val.throw_type_error(
        st,
        "Cannot read properties of "
          <> case types.classify(recv) {
          KNull -> "null"
          _ -> "undefined"
        }
          <> " (reading '"
          <> key_text(key)
          <> "')",
      )
    types.KStr(s) -> primitive_string_get(st, s, key, recv)
    types.KNum(_) -> get_from(st, st.realm.number.prototype, key, recv)
    types.KBool(_) -> get_from(st, st.realm.boolean.prototype, key, recv)
    types.KSym(_) -> get_from(st, st.realm.symbol.prototype, key, recv)
    types.KBig(_) -> get_from(st, st.realm.bigint.prototype, key, recv)
    KTdz -> panic as "get_prop: TDZ sentinel escaped into a JsVal"
  }
}

fn primitive_string_get(
  st: Agent,
  s: String,
  key: ObjectKey,
  recv: JsVal,
) -> #(JsVal, Agent) {
  case string_exotic_own_property(s, key) {
    Some(prop) -> property_get_value(st, prop, recv)
    None -> get_from(st, st.realm.string.prototype, key, recv)
  }
}

// §10.1.8.1 ordinaryget(o, p, receiver)
fn get_from(
  st: Agent,
  h: Handle,
  key: ObjectKey,
  receiver: JsVal,
) -> #(JsVal, Agent) {
  case read_object(st, h), key {
    SObject(kind: ProxyObj(..), ..) as cell, StringKey(Private(..)) ->
      ordinary_get(st, cell, key, receiver)
    SObject(kind: ProxyObj(target:, handler:, revoked:), ..), _ ->
      proxy_get(st, Proxy(target:, handler:, revoked:), key, receiver)
    // §10.4.6.8, tdz export throws referenceerror
    SObject(kind: ModuleNamespace(exports:), ..), StringKey(pk) ->
      namespace_get(st, exports, pk)
    SObject(
      kind: TypedArrayObj(buffer: buf, elem_kind:, byte_offset:, length:),
      ..,
    ),
      StringKey(Index(idx))
    -> #(
      buffer.typed_array_element_live(
        st,
        buf,
        elem_kind,
        byte_offset,
        length,
        idx,
      )
        |> option.unwrap(types.mk_undefined()),
      st,
    )
    SObject(kind: TypedArrayObj(..), ..) as cell, StringKey(Named(_, s)) ->
      case buffer.is_canonical_numeric_string(s) {
        True -> #(types.mk_undefined(), st)
        False -> ordinary_get(st, cell, key, receiver)
      }
    SObject(kind: BytecodeFn(birth: BirthPending(Some(_)), ..), ..) as cell,
      StringKey(Named(_, "prototype"))
    | SObject(kind: CompiledFn(birth: BirthPending(Some(_)), ..), ..) as cell,
      StringKey(Named(_, "prototype"))
    -> {
      let #(_, st) = settle(st, h, cell)
      get_from(st, h, key, receiver)
    }
    cell, _ -> ordinary_get(st, cell, key, receiver)
  }
}

fn ordinary_get(
  st: Agent,
  cell: Cell,
  key: ObjectKey,
  receiver: JsVal,
) -> #(JsVal, Agent) {
  let #(own, proto) = own_and_proto_of_cell(st, cell, key)
  case own {
    Some(prop) -> property_get_value(st, prop, receiver)
    None ->
      case proto {
        Some(parent) -> get_from(st, parent, key, receiver)
        None -> #(types.mk_undefined(), st)
      }
  }
}

// §10.1.8.1 steps 3-7
pub fn property_get_value(
  st: Agent,
  prop: Property,
  receiver: JsVal,
) -> #(JsVal, Agent) {
  case prop {
    DataProperty(value: v, ..) -> #(v, st)
    AccessorProperty(get: Some(getter), ..) ->
      st.store.ops.call(st, getter, receiver, [])
    AccessorProperty(get: None, ..) -> #(types.mk_undefined(), st)
  }
}

// §10.1.9.1 ordinaryset, false means rejected
pub fn set_prop(
  st: Agent,
  recv: JsVal,
  key: ObjectKey,
  v: JsVal,
) -> #(Bool, Agent) {
  case types.classify(recv) {
    KHandle(h) -> set_from(st, h, key, v, recv)
    KUndef | KNull ->
      rt_val.throw_type_error(
        st,
        "Cannot set properties of "
          <> case types.classify(recv) {
          KNull -> "null"
          _ -> "undefined"
        }
          <> " (setting '"
          <> key_text(key)
          <> "')",
      )
    // receiver stays the primitive so no setter means false
    types.KStr(s) ->
      case key {
        StringKey(Named(_, "length")) -> #(False, st)
        StringKey(Index(i)) ->
          case utf8.char_at(s, i) {
            Some(_) -> #(False, st)
            None -> set_from(st, st.realm.string.prototype, key, v, recv)
          }
        _ -> set_from(st, st.realm.string.prototype, key, v, recv)
      }
    types.KNum(_) -> set_from(st, st.realm.number.prototype, key, v, recv)
    types.KBool(_) -> set_from(st, st.realm.boolean.prototype, key, v, recv)
    types.KSym(_) -> set_from(st, st.realm.symbol.prototype, key, v, recv)
    types.KBig(_) -> set_from(st, st.realm.bigint.prototype, key, v, recv)
    KTdz -> panic as "set_prop: TDZ sentinel escaped into a JsVal"
  }
}

// §10.1.9.1 + §10.1.9.2
fn set_from(
  st: Agent,
  h: Handle,
  key: ObjectKey,
  v: JsVal,
  receiver: JsVal,
) -> #(Bool, Agent) {
  case read_object(st, h), key {
    SObject(kind: ProxyObj(..), ..) as cell, StringKey(Private(..)) ->
      ordinary_set(st, cell, key, v, receiver)
    SObject(kind: ProxyObj(target:, handler:, revoked:), ..), _ ->
      proxy_set(st, Proxy(target:, handler:, revoked:), key, v, receiver)
    SObject(kind: ModuleNamespace(..), ..), _ -> #(False, st)
    // §10.4.5.5; foreign receiver with invalid index converts nothing
    SObject(
      kind: TypedArrayObj(buffer: buf, elem_kind:, byte_offset:, length:),
      ..,
    ),
      StringKey(Index(idx))
    -> {
      let view = buffer.View(buffer: buf, elem_kind:, byte_offset:, length:)
      case same_receiver(receiver, h) {
        True -> buffer.typed_array_store(st, view, Some(idx), v)
        False ->
          case
            buffer.typed_array_element_live(
              st,
              buf,
              elem_kind,
              byte_offset,
              length,
              idx,
            )
          {
            None -> #(True, st)
            Some(_) -> set_on_receiver(st, receiver, key, v)
          }
      }
    }
    SObject(
      kind: TypedArrayObj(buffer: buf, elem_kind:, byte_offset:, length:),
      ..,
    ) as cell,
      StringKey(Named(_, s))
    ->
      case buffer.is_canonical_numeric_string(s) {
        True ->
          case same_receiver(receiver, h) {
            True ->
              buffer.typed_array_store(
                st,
                buffer.View(buffer: buf, elem_kind:, byte_offset:, length:),
                None,
                v,
              )
            False -> #(True, st)
          }
        False -> ordinary_set(st, cell, key, v, receiver)
      }
    SObject(kind: BytecodeFn(birth: BirthPending(Some(_)), ..), ..) as cell,
      StringKey(Named(_, "prototype"))
    | SObject(kind: CompiledFn(birth: BirthPending(Some(_)), ..), ..) as cell,
      StringKey(Named(_, "prototype"))
    -> {
      let #(_, st) = settle(st, h, cell)
      set_from(st, h, key, v, receiver)
    }
    cell, _ -> ordinary_set(st, cell, key, v, receiver)
  }
}

fn same_receiver(receiver: JsVal, h: Handle) -> Bool {
  case types.classify(receiver) {
    KHandle(r) -> r == h
    _ -> False
  }
}

// §10.1.9.2 on an already-read cell
fn ordinary_set(
  st: Agent,
  cell: Cell,
  key: ObjectKey,
  v: JsVal,
  receiver: JsVal,
) -> #(Bool, Agent) {
  let #(own, proto) = own_and_proto_of_cell(st, cell, key)
  case own {
    None ->
      case proto {
        Some(parent) -> set_from(st, parent, key, v, receiver)
        None -> set_on_receiver(st, receiver, key, v)
      }
    Some(DataProperty(writable: False, ..)) -> #(False, st)
    Some(DataProperty(writable: True, ..)) ->
      set_on_receiver(st, receiver, key, v)
    Some(AccessorProperty(set: None, ..)) -> #(False, st)
    Some(AccessorProperty(set: Some(setter), ..)) -> {
      let #(_, st) = st.store.ops.call(st, setter, receiver, [v])
      #(True, st)
    }
  }
}

// §10.1.9.2 steps 2.b-h
fn set_on_receiver(
  st: Agent,
  receiver: JsVal,
  key: ObjectKey,
  v: JsVal,
) -> #(Bool, Agent) {
  case types.classify(receiver) {
    KHandle(recv_h) -> {
      case read_object(st, recv_h), key {
        SShapedObject(shape_id:, proto:, slots:, offsets:),
          StringKey(Named(..) as pk)
        -> set_own_shaped(st, recv_h, shape_id, proto, slots, offsets, pk, v)
        SObject(kind: ProxyObj(..), ..), StringKey(Named(..))
        | SObject(kind: ProxyObj(..), ..), StringKey(Index(_))
        | SObject(kind: ProxyObj(..), ..), SymbolKey(_)
        -> set_on_proxy_receiver(st, recv_h, key, v)
        SObject(kind: ModuleNamespace(exports:), ..), StringKey(pk) -> {
          let _existing = namespace_own_property(st, exports, pk)
          #(False, st)
        }
        _, _ -> {
          let st = devolve(st, recv_h)
          let #(cell, st) = read_settled(st, recv_h, key)
          let assert SObject(
            kind:,
            props:,
            symbol_props:,
            elements:,
            extensible:,
            ..,
          ) = cell
          case key {
            StringKey(pk) ->
              set_own_string(
                st,
                recv_h,
                kind,
                props,
                elements,
                extensible,
                pk,
                v,
              )
            SymbolKey(sym) ->
              set_own_symbol(st, recv_h, symbol_props, extensible, sym, v)
          }
        }
      }
    }
    _ -> #(False, st)
  }
}

// new key moves to the successor shape, minted on first use
fn set_own_shaped(
  st: Agent,
  h: Handle,
  shape_id: Int,
  proto: Option(Handle),
  slots: types.ShapeSlots,
  offsets: types.ShapeOffsets,
  pk: PropertyKey,
  v: JsVal,
) -> #(Bool, Agent) {
  let as_dictionary = fn() {
    set_on_receiver(devolve(st, h), types.mk_object(h), StringKey(pk), v)
  }
  case look_up_shape(offsets, pk) {
    SlotAt(off) -> {
      let slots = shape_slots_set(slots, off, v)
      #(
        True,
        rt_store.cell_set(
          st,
          h,
          SShapedObject(shape_id:, proto:, slots:, offsets:),
        ),
      )
    }
    IdTaken -> as_dictionary()
    NoSlot -> {
      use <- bool.lazy_guard(
        dict.size(offsets) >= limits.max_shape_slots,
        as_dictionary,
      )
      case shape_after(st, shape_id, pk) {
        None -> #(False, st)
        Some(#(to, offsets, st)) -> {
          let slots = shape_slots_append(slots, v)
          #(
            True,
            rt_store.cell_set(
              st,
              h,
              SShapedObject(shape_id: to, proto:, slots:, offsets:),
            ),
          )
        }
      }
    }
  }
}

// a literal's shape is one step from the empty shape however many keys it has,
// filed under its keys joined by a byte no property name holds. The compilers
// only ask for keys with distinct ids. Also called by name from arc_rt_obj_ic_ffi
pub fn literal_shape(
  st: Agent,
  keys: List(PropertyKey),
) -> #(Int, types.ShapeOffsets, Agent) {
  shape_of_step(st, literal_step(keys), keys)
}

// step is literal_step(keys)
fn shape_of_step(
  st: Agent,
  step: types.ShapeStep,
  keys: List(PropertyKey),
) -> #(Int, types.ShapeOffsets, Agent) {
  let store = st.store
  let assert Ok(ShapeDesc(transitions:, ..) as empty) =
    dict.get(store.shapes, 0)
    as "rt_obj: the empty shape is missing (engine invariant)"
  let known =
    dict.get(transitions, step) |> result.map(fn(to) { #(to.0, to.1, st) })
  use <- result.lazy_unwrap(known)
  let to = store.next_shape
  let offsets =
    dict.from_list(
      list.index_map(keys, fn(k, slot) { #(key.id(k), #(k, slot)) }),
    )
  let shapes =
    store.shapes
    |> dict.insert(
      0,
      ShapeDesc(
        ..empty,
        transitions: dict.insert(transitions, step, #(to, offsets)),
      ),
    )
    |> dict.insert(
      to,
      ShapeDesc(
        slot_count: dict.size(offsets),
        offsets:,
        transitions: dict.new(),
      ),
    )
  #(
    to,
    offsets,
    Agent(..st, store: Store(..store, shapes:, next_shape: to + 1)),
  )
}

/// a shape for an object with these keys, all different, when they come from data.
/// None if a shape is no good for them or there are enough
pub fn shape_for_data(
  st: Agent,
  keys: List(PropertyKey),
) -> #(Option(#(Int, types.ShapeOffsets)), Agent) {
  let ids = set.from_list(list.map([names.proto, ..keys], key.id))
  let count = list.length(keys)
  let fits =
    count <= limits.max_shape_slots
    && set.size(ids) == count + 1
    && st.store.next_shape < limits.shapes_to_spare
  use <- bool.guard(!fits, #(None, st))
  let #(shape, offsets, st) = literal_shape(st, keys)
  #(Some(#(shape, offsets)), st)
}

// called by name from threaded code
pub fn literal_step(keys: List(PropertyKey)) -> types.ShapeStep {
  list.fold(keys, <<>>, fn(joined, k) {
    <<joined:bits, 255, key.to_text(k):utf8>>
  })
  |> joined_step
}

@external(erlang, "gleam_stdlib", "identity")
fn joined_step(joined_keys: BitArray) -> types.ShapeStep

@external(erlang, "arc_rt_obj_ffi", "shape_step")
pub fn shape_step(key: PropertyKey) -> types.ShapeStep

// the shape one appended key away, made on first use; also called by name
// from arc_rt_obj_ic_ffi
pub fn shape_after(
  st: Agent,
  shape_id: Int,
  pk: PropertyKey,
) -> Option(#(Int, types.ShapeOffsets, Agent)) {
  let step = shape_step(pk)
  let store = st.store
  use ShapeDesc(slot_count:, offsets:, transitions:) as from <- option.map(
    dict.get(store.shapes, shape_id) |> option.from_result,
  )
  let known =
    dict.get(transitions, step) |> result.map(fn(to) { #(to.0, to.1, st) })
  use <- result.lazy_unwrap(known)
  let to = store.next_shape
  let offsets = dict.insert(offsets, key.id(pk), #(pk, slot_count))
  let shapes =
    store.shapes
    |> dict.insert(
      shape_id,
      ShapeDesc(
        ..from,
        transitions: dict.insert(transitions, step, #(to, offsets)),
      ),
    )
    |> dict.insert(
      to,
      ShapeDesc(slot_count: slot_count + 1, offsets:, transitions: dict.new()),
    )
  #(
    to,
    offsets,
    Agent(..st, store: Store(..store, shapes:, next_shape: to + 1)),
  )
}

fn set_own_string(
  st: Agent,
  h: Handle,
  kind: ObjKind,
  props: PropMap(Property),
  elements: JsElements,
  extensible extensible: Integrity,
  key key: PropertyKey,
  v v: JsVal,
) -> #(Bool, Agent) {
  case kind, key {
    ArrayObj(_), Named(_, "length") ->
      case array_length_writable(props, extensible) {
        False -> #(False, st)
        True -> array_put_length(st, h, v)
      }
    ArrayObj(length:), Index(i) ->
      case prop_map.get(props, key) {
        Ok(DataProperty(writable: True, enumerable:, configurable:, seq:, ..)) ->
          write_props(
            st,
            h,
            prop_map.insert(
              props,
              key,
              DataProperty(
                value: v,
                writable: True,
                enumerable:,
                configurable:,
                seq:,
              ),
            ),
          )
        Ok(_) -> #(False, st)
        Error(Nil) -> {
          let refused = case extensible {
            integrity.True ->
              i >= length && !array_length_writable(props, extensible)
            integrity.False | integrity.Sealed -> !elements.has(elements, i)
            integrity.Frozen -> True
          }
          case refused {
            True -> #(False, st)
            False -> {
              let new_len = int.max(length, i + 1)
              let st =
                rt_store.cell_update(st, h, fn(cell) {
                  let assert SObject(elements: e, ..) = cell
                  SObject(
                    ..cell,
                    kind: ArrayObj(new_len),
                    elements: elements.set(e, i, v),
                  )
                })
              #(True, st)
            }
          }
        }
      }
    TypedArrayObj(buffer: buf, elem_kind:, byte_offset:, length:), Index(idx) ->
      case
        buffer.typed_array_element_live(
          st,
          buf,
          elem_kind,
          byte_offset,
          length,
          idx,
        )
      {
        Some(_) ->
          buffer.typed_array_store(
            st,
            buffer.View(buffer: buf, elem_kind:, byte_offset:, length:),
            Some(idx),
            v,
          )
        None -> #(False, st)
      }
    TypedArrayObj(..), Named(_, s) ->
      case buffer.is_canonical_numeric_string(s) {
        True -> #(False, st)
        False -> set_ordinary_string(st, h, props, extensible, key, v)
      }
    ArgumentsObj(..), Index(i) ->
      case prop_map.get(props, key) {
        Ok(DataProperty(writable: True, enumerable:, configurable:, seq:, ..)) ->
          write_props(
            st,
            h,
            prop_map.insert(
              props,
              key,
              DataProperty(
                value: v,
                writable: True,
                enumerable:,
                configurable:,
                seq:,
              ),
            ),
          )
        Ok(_) -> #(False, st)
        Error(Nil) ->
          case extensible != integrity.True && !elements.has(elements, i) {
            True -> #(False, st)
            False -> {
              let st =
                rt_store.cell_update(st, h, fn(cell) {
                  let assert SObject(elements: e, ..) = cell
                  SObject(..cell, elements: elements.set(e, i, v))
                })
              #(True, st)
            }
          }
      }
    StringObj(_), Named(_, "length") -> #(False, st)
    StringObj(value: s), Index(i) ->
      case utf8.char_at(s, i) {
        Some(_) -> #(False, st)
        None -> set_ordinary_string(st, h, props, extensible, key, v)
      }
    _, _ -> set_ordinary_string(st, h, props, extensible, key, v)
  }
}

fn set_ordinary_string(
  st: Agent,
  h: Handle,
  props: PropMap(Property),
  extensible extensible: Integrity,
  key key: PropertyKey,
  v v: JsVal,
) -> #(Bool, Agent) {
  case prop_map.get(props, key) {
    Ok(DataProperty(writable: True, enumerable:, configurable:, seq:, ..)) ->
      write_props(
        st,
        h,
        prop_map.insert(
          props,
          key,
          DataProperty(
            value: v,
            writable: True,
            enumerable:,
            configurable:,
            seq:,
          ),
        ),
      )
    Ok(_) -> #(False, st)
    Error(Nil) ->
      case extensible == integrity.True {
        False -> #(False, st)
        True -> {
          let #(prop, st) = rt_store.plain_property(st, v)
          write_props(st, h, prop_map.insert(props, key, prop))
        }
      }
  }
}

fn set_own_symbol(
  st: Agent,
  h: Handle,
  symbol_props: List(#(SymbolId, Property)),
  extensible extensible: Integrity,
  sym sym: SymbolId,
  v v: JsVal,
) -> #(Bool, Agent) {
  case list.key_find(symbol_props, sym) {
    Ok(DataProperty(writable: True, enumerable:, configurable:, seq:, ..)) ->
      write_symbol_props(
        st,
        h,
        list.key_set(
          symbol_props,
          sym,
          DataProperty(
            value: v,
            writable: True,
            enumerable:,
            configurable:,
            seq:,
          ),
        ),
      )
    Ok(_) -> #(False, st)
    Error(Nil) ->
      case extensible == integrity.True {
        False -> #(False, st)
        True -> {
          let #(prop, st) = rt_store.plain_property(st, v)
          write_symbol_props(st, h, list.key_set(symbol_props, sym, prop))
        }
      }
  }
}

fn write_props(
  st: Agent,
  h: Handle,
  props: PropMap(Property),
) -> #(Bool, Agent) {
  let st =
    rt_store.cell_update(st, h, fn(cell) {
      let assert SObject(..) = cell
      SObject(..cell, props:)
    })
  #(True, st)
}

fn write_symbol_props(
  st: Agent,
  h: Handle,
  symbol_props: List(#(SymbolId, Property)),
) -> #(Bool, Agent) {
  let st =
    rt_store.cell_update(st, h, fn(cell) {
      let assert SObject(..) = cell
      SObject(..cell, symbol_props:)
    })
  #(True, st)
}

fn array_length_writable(
  props: PropMap(Property),
  extensible: Integrity,
) -> Bool {
  extensible != integrity.Frozen
  && case prop_map.get(props, names.length) {
    Ok(DataProperty(writable:, ..)) -> writable
    Ok(AccessorProperty(..)) | Error(Nil) -> True
  }
}

// §10.4.2.4 steps 3-5, two observable coercions
fn to_array_length(st: Agent, v: JsVal) -> #(Int, Agent) {
  let #(new_len, st) = rt_val.to_uint32(st, v)
  let #(number_len, st) = rt_val.to_number(st, v)
  let same = case number_len {
    types.JInt(n) -> n == new_len
    // +. 0.0 folds -0.0 to 0.0
    types.JFloat(f) -> f +. 0.0 == int.to_float(new_len)
    types.JNan | types.JPosInf | types.JNegInf -> False
  }
  case same {
    True -> #(new_len, st)
    False -> rt_val.throw_range_error(st, "Invalid array length")
  }
}

// coercion runs first and may freeze length, so re-read after
fn array_put_length(st: Agent, h: Handle, v: JsVal) -> #(Bool, Agent) {
  let #(new_len, st) = to_array_length(st, v)
  let assert SObject(kind: ArrayObj(length: old_len), props:, extensible:, ..) =
    read_object(st, h)
  case array_length_writable(props, extensible) {
    True -> array_set_length(st, h, new_len, old_len)
    False -> #(new_len == old_len, st)
  }
}

// §10.4.2.4 steps 11-19, new_len already validated
fn array_set_length(
  st: Agent,
  h: Handle,
  new_len: Int,
  old_len: Int,
) -> #(Bool, Agent) {
  case new_len >= old_len {
    True -> {
      let st =
        rt_store.cell_update(st, h, fn(cell) {
          let assert SObject(..) = cell
          SObject(..cell, kind: ArrayObj(new_len))
        })
      #(True, st)
    }
    False -> {
      // a non-configurable index stops the shrink at index + 1
      let assert SObject(props:, elements:, extensible:, ..) =
        read_object(st, h)
      let last_sealed = case elements_configurable(extensible) {
        True -> None
        False ->
          elements.indices(elements)
          |> list.last
          |> option.from_result
          |> option.then(fn(i) {
            case i >= new_len {
              True -> Some(i)
              False -> None
            }
          })
      }
      let blocked =
        prop_map.fold(props, last_sealed, fn(acc, k, prop) {
          case k {
            Index(i) if i >= new_len ->
              case types.prop_configurable(prop) {
                False ->
                  Some(case acc {
                    Some(m) -> int.max(m, i)
                    None -> i
                  })
                True -> acc
              }
            _ -> acc
          }
        })
      let final_len = case blocked {
        Some(b) -> b + 1
        None -> new_len
      }
      let st =
        rt_store.cell_update(st, h, fn(cell) {
          let assert SObject(props: p, elements: e, ..) = cell
          SObject(
            ..cell,
            kind: ArrayObj(final_len),
            props: prop_map.filter(p, fn(k, _) {
              case k {
                Index(i) -> i < final_len
                _ -> True
              }
            }),
            elements: elements.truncate(e, final_len),
          )
        })
      #(option.is_none(blocked), st)
    }
  }
}

// §10.1.6 trap-aware, returns the raw boolean
pub fn define_own_prop(
  st: Agent,
  obj: Handle,
  key: ObjectKey,
  desc: ParsedDesc,
) -> #(Bool, Agent) {
  let st = devolve(st, obj)
  // §10.4.2.4 steps 3-6 coerce before oldlendesc is read
  let #(desc, new_len, st) = case read_object(st, obj), key, desc.value {
    SObject(kind: ArrayObj(_), ..), StringKey(Named(_, "length")), Some(v) -> {
      let #(n, st) = to_array_length(st, v)
      let value = Some(types.mk_int(n))
      #(ParsedDesc(..desc, value:), Some(n), st)
    }
    _, _, _ -> #(desc, None, st)
  }
  let #(cell, st) = read_settled(st, obj, key)
  let assert SObject(kind:, props:, symbol_props:, elements:, extensible:, ..) =
    cell
  use <- exotic_define(st, kind, key, desc)
  let indexed_kind = case kind {
    ArrayObj(_) | ArgumentsObj(..) -> True
    _ -> False
  }
  let index_blocked = case kind, key {
    ArrayObj(length:), StringKey(Index(i)) ->
      i >= length && !array_length_writable(props, extensible)
    _, _ -> False
  }
  use <- bool.guard(index_blocked, #(False, st))
  let existing = case key {
    StringKey(pk) -> own_property_of(st, kind, props, elements, extensible, pk)
    SymbolKey(sym) -> own_symbol_property_of(symbol_props, sym)
  }
  let ok = case existing {
    None -> extensible == integrity.True
    Some(cur) -> is_compatible_descriptor(desc, cur)
  }
  use <- bool.guard(!ok, #(False, st))
  let #(seq, st) = case existing {
    Some(old) -> #(types.prop_seq(old), st)
    None -> rt_store.next_prop_seq(st)
  }
  let enumerable =
    option.unwrap(desc.enumerable, case existing {
      Some(p) -> types.prop_enumerable(p)
      None -> False
    })
  let configurable =
    option.unwrap(desc.configurable, case existing {
      Some(p) -> types.prop_configurable(p)
      None -> False
    })
  let new_prop = merge_descriptor(desc, existing, enumerable, configurable, seq)
  case kind, key {
    // a frozen length only takes what it is already
    ArrayObj(_), StringKey(Named(_, "length"))
      if extensible == integrity.Frozen
    -> #(True, st)
    ArrayObj(length: old_len), StringKey(Named(_, "length") as pk) -> {
      let #(len_ok, st) = case new_len {
        Some(n) -> array_set_length(st, obj, n, old_len)
        None -> #(True, st)
      }
      let st =
        rt_store.cell_update(st, obj, fn(cell) {
          let assert SObject(props: p, ..) = cell
          SObject(..cell, props: prop_map.insert(p, pk, new_prop))
        })
      #(len_ok, st)
    }
    _, _ -> {
      let writable_here = extensible != integrity.Frozen
      let configurable_here = elements_configurable(extensible)
      // exactly one store owns an index: elements or dict
      let st =
        rt_store.cell_update(st, obj, fn(cell) {
          let assert SObject(props: p, symbol_props: sp, elements: e, ..) = cell
          case key {
            StringKey(Index(i) as pk) if indexed_kind ->
              case new_prop {
                DataProperty(
                  value: v,
                  writable:,
                  enumerable: True,
                  configurable:,
                  ..,
                )
                  if writable == writable_here
                  && configurable == configurable_here
                ->
                  SObject(
                    ..cell,
                    props: prop_map.delete(p, pk),
                    elements: elements.set(e, i, v),
                  )
                _ ->
                  SObject(
                    ..cell,
                    props: prop_map.insert(p, pk, new_prop),
                    elements: elements.delete(e, i),
                  )
              }
            StringKey(pk) ->
              SObject(..cell, props: prop_map.insert(p, pk, new_prop))
            SymbolKey(sym) ->
              SObject(..cell, symbol_props: list.key_set(sp, sym, new_prop))
          }
        })
      let st = case kind, key {
        ArrayObj(length:), StringKey(Index(i)) if i >= length ->
          rt_store.cell_update(st, obj, fn(cell) {
            let assert SObject(..) = cell
            SObject(..cell, kind: ArrayObj(i + 1))
          })
        _, _ -> st
      }
      #(True, st)
    }
  }
}

// exotic arms absorb their keys, rest is ordinary
fn exotic_define(
  st: Agent,
  kind: ObjKind,
  key: ObjectKey,
  desc: ParsedDesc,
  ordinary: fn() -> #(Bool, Agent),
) -> #(Bool, Agent) {
  case kind, key {
    ProxyObj(..), StringKey(Private(..)) -> ordinary()
    ProxyObj(target:, handler:, revoked:), _ ->
      proxy_define_own_property(
        st,
        Proxy(target:, handler:, revoked:),
        key,
        desc,
      )
    ModuleNamespace(..), SymbolKey(_) -> ordinary()
    ModuleNamespace(exports:), StringKey(pk) ->
      namespace_define(st, exports, pk, desc)
    StringObj(value: s), StringKey(Named(_, "length")) -> #(
      is_compatible_descriptor(desc, string_length_property(s)),
      st,
    )
    StringObj(value: s), StringKey(Index(i)) ->
      case string_index_property(s, i) {
        Some(cur) -> #(is_compatible_descriptor(desc, cur), st)
        None -> ordinary()
      }
    TypedArrayObj(buffer: buf, elem_kind:, byte_offset:, length:),
      StringKey(Index(idx))
    ->
      typed_array_define_index(
        st,
        buf,
        elem_kind,
        byte_offset,
        length,
        idx,
        desc,
      )
    TypedArrayObj(..), StringKey(Named(_, s)) ->
      case buffer.is_canonical_numeric_string(s) {
        True -> #(False, st)
        False -> ordinary()
      }
    _, _ -> ordinary()
  }
}

// §10.4.5.3 steps 1.b.i-vii
fn typed_array_define_index(
  st: Agent,
  buf: Handle,
  elem_kind: TypedArrayKind,
  byte_offset: Int,
  length: Option(Int),
  idx: Int,
  desc: ParsedDesc,
) -> #(Bool, Agent) {
  let current =
    buffer.typed_array_element(
      st,
      buf,
      elem_kind,
      byte_offset,
      buffer.typed_array_view_length(st, buf, elem_kind, byte_offset, length),
      idx,
    )
  use <- bool.guard(option.is_none(current), #(False, st))
  use <- bool.guard(desc.configurable == Some(False), #(False, st))
  use <- bool.guard(desc.enumerable == Some(False), #(False, st))
  use <- bool.guard(desc_is_accessor(desc), #(False, st))
  use <- bool.guard(desc.writable == Some(False), #(False, st))
  case desc.value {
    None -> #(True, st)
    Some(v) -> {
      let #(stored, st) =
        buffer.typed_array_store(
          st,
          buffer.View(buffer: buf, elem_kind:, byte_offset:, length:),
          Some(idx),
          v,
        )
      // immutable buffer: true iff samevalue and no attribute upgrade
      case stored {
        True -> #(True, st)
        False -> {
          let unchanged =
            option.map(current, same_value(v, _))
            |> option.unwrap(False)
          let widened =
            desc.writable == Some(True) || desc.configurable == Some(True)
          #(unchanged && !widened, st)
        }
      }
    }
  }
}

// §10.1.6.2
fn is_compatible_descriptor(desc: ParsedDesc, cur: Property) -> Bool {
  case types.prop_configurable(cur) {
    True -> True
    False -> {
      let bad_configurable = desc.configurable == Some(True)
      let bad_enumerable = case desc.enumerable {
        Some(e) -> e != types.prop_enumerable(cur)
        None -> False
      }
      use <- bool.guard(bad_configurable || bad_enumerable, False)
      let is_acc = desc_is_accessor(desc)
      let is_dat = desc_is_data(desc)
      use <- bool.guard(!is_acc && !is_dat, True)
      case cur {
        DataProperty(writable: cur_w, value: cur_v, ..) ->
          case is_acc {
            True -> False
            False ->
              case cur_w {
                True -> True
                False ->
                  desc.writable != Some(True)
                  && case desc.value {
                    Some(v) -> same_value(v, cur_v)
                    None -> True
                  }
              }
          }
        AccessorProperty(get: cur_g, set: cur_s, ..) ->
          case is_dat {
            True -> False
            False -> {
              let undef = types.mk_undefined()
              let g_ok = case desc.get {
                Some(g) -> same_value(g, option.unwrap(cur_g, undef))
                None -> True
              }
              let s_ok = case desc.set {
                Some(s) -> same_value(s, option.unwrap(cur_s, undef))
                None -> True
              }
              g_ok && s_ok
            }
          }
      }
    }
  }
}

fn merge_descriptor(
  desc: ParsedDesc,
  existing: Option(Property),
  enumerable enumerable: Bool,
  configurable configurable: Bool,
  seq seq: Int,
) -> Property {
  case desc_is_accessor(desc), desc_is_data(desc) {
    False, False ->
      case existing {
        Some(DataProperty(value: v, writable: w, ..)) ->
          DataProperty(value: v, writable: w, enumerable:, configurable:, seq:)
        Some(AccessorProperty(get: g, set: s, ..)) ->
          AccessorProperty(get: g, set: s, enumerable:, configurable:, seq:)
        None ->
          DataProperty(
            value: types.mk_undefined(),
            writable: False,
            enumerable:,
            configurable:,
            seq:,
          )
      }
    True, _ -> {
      let getter =
        accessor_field(desc.get, case existing {
          Some(AccessorProperty(get: g, ..)) -> g
          _ -> None
        })
      let setter =
        accessor_field(desc.set, case existing {
          Some(AccessorProperty(set: s, ..)) -> s
          _ -> None
        })
      AccessorProperty(
        get: getter,
        set: setter,
        enumerable:,
        configurable:,
        seq:,
      )
    }
    False, True -> {
      let final_value = case desc.value {
        Some(v) -> v
        None ->
          case existing {
            Some(DataProperty(value: v, ..)) -> v
            _ -> types.mk_undefined()
          }
      }
      let final_writable = case desc.writable {
        Some(w) -> w
        None ->
          case existing {
            Some(DataProperty(writable: w, ..)) -> w
            _ -> False
          }
      }
      DataProperty(
        value: final_value,
        writable: final_writable,
        enumerable:,
        configurable:,
        seq:,
      )
    }
  }
}

// some(undefined) becomes none, none inherits existing
fn accessor_field(
  field: Option(JsVal),
  inherit: Option(JsVal),
) -> Option(JsVal) {
  case field {
    Some(v) ->
      case types.classify(v) {
        KUndef -> None
        _ -> Some(v)
      }
    None -> inherit
  }
}

// §10.1.7.1; private keys are invisible here
pub fn has_prop(st: Agent, recv: JsVal, key: ObjectKey) -> #(Bool, Agent) {
  case types.classify(recv) {
    KHandle(h) -> has_from(st, h, key)
    KUndef | KNull ->
      rt_val.throw_type_error(
        st,
        "Cannot use 'in' operator to search for '"
          <> key_text(key)
          <> "' in "
          <> case types.classify(recv) {
          KNull -> "null"
          _ -> "undefined"
        },
      )
    _ -> {
      let #(h, st) = st.store.ops.to_object(st, recv)
      has_from(st, h, key)
    }
  }
}

fn has_from(st: Agent, h: Handle, key: ObjectKey) -> #(Bool, Agent) {
  case read_object(st, h), key {
    _, StringKey(Private(..)) -> #(False, st)
    SObject(kind: ProxyObj(target:, handler:, revoked:), ..), _ ->
      proxy_has(st, Proxy(target:, handler:, revoked:), key)
    SObject(kind: BytecodeFn(birth: BirthPending(Some(_)), ..), ..),
      StringKey(Named(_, "prototype"))
    | SObject(kind: CompiledFn(birth: BirthPending(Some(_)), ..), ..),
      StringKey(Named(_, "prototype"))
    -> #(True, st)
    SObject(kind: ModuleNamespace(exports:), symbol_props:, ..), _ -> #(
      case key {
        StringKey(pk) -> dict.has_key(exports, key.to_text(pk))
        SymbolKey(sym) ->
          option.is_some(own_symbol_property_of(symbol_props, sym))
      },
      st,
    )
    cell, _ -> {
      let #(own, proto) = own_and_proto_of_cell(st, cell, key)
      case own {
        Some(_) -> #(True, st)
        // §10.4.5.2 invalid index is false without the proto chain
        None ->
          case typed_array_absorbs(cell, key) {
            True -> #(False, st)
            False ->
              case proto {
                Some(parent) -> has_from(st, parent, key)
                None -> #(False, st)
              }
          }
      }
    }
  }
}

// §10.1.10.1, false when non-configurable
pub fn delete_prop(st: Agent, obj: Handle, key: ObjectKey) -> #(Bool, Agent) {
  let st = devolve(st, obj)
  let #(cell, st) = read_settled(st, obj, key)
  let assert SObject(kind:, props:, symbol_props:, elements:, extensible:, ..) =
    cell
  case key {
    SymbolKey(sym) ->
      case kind {
        ProxyObj(target:, handler:, revoked:) ->
          proxy_delete(st, Proxy(target:, handler:, revoked:), key)
        _ ->
          case list.key_pop(symbol_props, sym) {
            Ok(#(prop, rest)) ->
              case types.prop_configurable(prop) {
                False -> #(False, st)
                True -> write_symbol_props(st, obj, rest)
              }
            Error(Nil) -> #(True, st)
          }
      }
    StringKey(pk) -> {
      let ordinary_delete = fn() {
        case prop_map.get(props, pk) {
          Ok(prop) ->
            case types.prop_configurable(prop) {
              False -> #(False, st)
              True -> write_props(st, obj, prop_map.delete(props, pk))
            }
          Error(Nil) -> #(True, st)
        }
      }
      case kind, pk {
        ProxyObj(..), Private(..) -> ordinary_delete()
        ProxyObj(target:, handler:, revoked:), _ ->
          proxy_delete(st, Proxy(target:, handler:, revoked:), key)
        ModuleNamespace(exports:), _ -> #(
          !dict.has_key(exports, key.to_text(pk)),
          st,
        )
        ArrayObj(_), Named(_, "length") -> #(False, st)
        ArrayObj(_), Index(i) | ArgumentsObj(..), Index(i) ->
          case prop_map.get(props, pk) {
            Ok(prop) ->
              case types.prop_configurable(prop) {
                False -> #(False, st)
                True -> {
                  let st =
                    rt_store.cell_update(st, obj, fn(cell) {
                      let assert SObject(props: p, elements: e, ..) = cell
                      SObject(
                        ..cell,
                        props: prop_map.delete(p, pk),
                        elements: elements.delete(e, i),
                      )
                    })
                  #(True, st)
                }
              }
            Error(Nil) ->
              case elements.has(elements, i) {
                False -> #(True, st)
                True -> {
                  use <- bool.guard(!elements_configurable(extensible), #(
                    False,
                    st,
                  ))
                  let st =
                    rt_store.cell_update(st, obj, fn(cell) {
                      let assert SObject(elements: e, ..) = cell
                      SObject(..cell, elements: elements.delete(e, i))
                    })
                  #(True, st)
                }
              }
          }
        TypedArrayObj(buffer: buf, elem_kind:, byte_offset:, length:),
          Index(idx)
        ->
          case
            buffer.typed_array_element_live(
              st,
              buf,
              elem_kind,
              byte_offset,
              length,
              idx,
            )
          {
            Some(_) -> #(False, st)
            None -> #(True, st)
          }
        TypedArrayObj(..), Named(_, s) ->
          case buffer.is_canonical_numeric_string(s) {
            True -> #(True, st)
            False -> ordinary_delete()
          }
        StringObj(_), Named(_, "length") -> #(False, st)
        StringObj(value: s), Index(i) ->
          case utf8.char_at(s, i) {
            Some(_) -> #(False, st)
            None -> ordinary_delete()
          }
        _, _ -> ordinary_delete()
      }
    }
  }
}

// §10.1.11 / §10.5.11; settles pending fn birth props first
pub fn own_keys(st: Agent, obj: Handle) -> #(List(ObjectKey), Agent) {
  case read_object(st, obj) {
    SShapedObject(offsets:, ..) -> #(shaped_own_keys(offsets), st)
    cell -> {
      let #(cell, st) = settle(st, obj, cell)
      sobject_own_keys(st, cell)
    }
  }
}

@external(erlang, "arc_rt_obj_ffi", "shaped_own_keys")
fn shaped_own_keys(offsets: types.ShapeOffsets) -> List(ObjectKey)

fn sobject_own_keys(st: Agent, cell: Cell) -> #(List(ObjectKey), Agent) {
  let assert SObject(kind:, props:, symbol_props:, elements:, ..) = cell
  use <- proxy_or(kind, proxy_own_keys(st, _))
  let has_virtual_length = case kind {
    ArrayObj(_) | StringObj(_) -> True
    _ -> False
  }
  let ascending = fn(n) {
    int.range(from: n - 1, to: -1, with: [], run: fn(acc, i) { [i, ..acc] })
  }
  let elem_idx = case kind {
    ArrayObj(length:) ->
      elements.indices(elements) |> list.filter(fn(i) { i < length })
    ArgumentsObj(..) -> elements.indices(elements)
    StringObj(value: s) -> ascending(utf8.length(s))
    TypedArrayObj(buffer: buf, elem_kind:, byte_offset:, length:) ->
      ascending(buffer.typed_array_live_count(
        st,
        buf,
        elem_kind,
        byte_offset,
        length,
      ))
    _ -> []
  }
  let #(dict_idx, named) =
    prop_map.fold(props, #([], []), fn(acc, k, prop) {
      let #(idx, named) = acc
      case k {
        Index(i) -> #([i, ..idx], named)
        Named(_, "length") if has_virtual_length -> acc
        Private(..) -> acc
        Named(..) -> #(idx, [#(types.prop_seq(prop), k), ..named])
      }
    })
  let named = case kind {
    ModuleNamespace(exports:) ->
      list.sort(dict.keys(exports), string.compare)
      |> list.index_map(fn(name, i) { #(i, key.named(name)) })
    _ -> named
  }
  let index_keys =
    list.append(elem_idx, dict_idx)
    |> ascending_numbers
    |> list.map(fn(i) { StringKey(Index(i)) })
  let length_key = case has_virtual_length {
    True -> [StringKey(names.length)]
    False -> []
  }
  let named_keys =
    by_number(1, named) |> list.map(fn(pair) { StringKey(pair.1) })
  let symbol_keys = list.map(symbol_props, fn(pair) { SymbolKey(pair.0) })
  #(list.flatten([index_keys, length_key, named_keys, symbol_keys]), st)
}

@external(erlang, "lists", "sort")
fn ascending_numbers(numbers: List(Int)) -> List(Int)

@external(erlang, "lists", "keysort")
fn by_number(position: Int, pairs: List(#(Int, a))) -> List(#(Int, a))

// the cell of an object that holds all its own properties, so that listing them runs no code
fn read_listable(st: Agent, obj: Handle) -> Option(#(Cell, Agent)) {
  case read_object(st, obj) {
    SObject(kind:, ..) as cell ->
      case owns_its_properties(kind) {
        True -> Some(settle(st, obj, cell))
        False -> None
      }
    _ -> None
  }
}

// the enumerable keys that are not symbols
fn listed_keys(st: Agent, cell: Cell) -> List(PropertyKey) {
  let assert SObject(props:, ..) = cell
  let #(keys, _st) = sobject_own_keys(st, cell)
  use key <- list.filter_map(keys)
  use pk <- result.try(case key {
    StringKey(pk) -> Ok(pk)
    SymbolKey(_) -> Error(Nil)
  })
  // what props lacks is an element, a letter of a string or the length of either
  let listed = case prop_map.get(props, pk), pk {
    Ok(prop), _ -> types.prop_enumerable(prop)
    Error(Nil), Index(_) -> True
    Error(Nil), _ -> False
  }
  case listed {
    True -> Ok(pk)
    False -> Error(Nil)
  }
}

// §7.3.23, per-key descriptor read is observable
pub fn enumerable_own_keys(
  st: Agent,
  obj: Handle,
) -> #(List(PropertyKey), Agent) {
  use <- option.lazy_unwrap({
    use #(cell, st) <- option.map(read_listable(st, obj))
    #(listed_keys(st, cell), st)
  })
  let #(keys, st) = own_keys(st, obj)
  let #(found, st) =
    list.fold(keys, #([], st), fn(acc, key) {
      let #(found, st) = acc
      case key {
        SymbolKey(_) -> acc
        StringKey(pk) -> {
          let #(prop, st) = get_own_property(st, obj, key)
          case prop {
            Some(p) ->
              case types.prop_enumerable(p) {
                True -> #([pk, ..found], st)
                False -> #(found, st)
              }
            None -> #(found, st)
          }
        }
      }
    })
  #(list.reverse(found), st)
}

// key and value of each, none when a getter gives one
fn listed_entries(
  st: Agent,
  obj: Handle,
) -> Option(#(List(#(String, JsVal)), Agent)) {
  use #(cell, st) <- option.then(read_listable(st, obj))
  let assert SObject(props:, elements:, ..) = cell
  listed_keys(st, cell)
  |> list.try_map(fn(pk) {
    use value <- result.map(case prop_map.get(props, pk), pk {
      Ok(DataProperty(value:, ..)), _ -> Ok(value)
      Error(Nil), Index(i) ->
        elements.get_option(elements, i) |> option.to_result(Nil)
      Ok(AccessorProperty(..)), _ | Error(Nil), _ -> Error(Nil)
    })
    #(key.to_text(pk), value)
  })
  |> option.from_result
  |> option.map(fn(entries) { #(entries, st) })
}

// §7.3.23 key+value: descriptor read then get, per key, in order
pub fn enumerable_own_entries(
  st: Agent,
  obj: Handle,
) -> #(List(#(String, JsVal)), Agent) {
  use <- option.lazy_unwrap(listed_entries(st, obj))
  let #(keys, st) = own_keys(st, obj)
  let #(found, st) =
    list.fold(keys, #([], st), fn(acc, k) {
      let #(found, st) = acc
      case k {
        SymbolKey(_) -> acc
        StringKey(pk) -> {
          let #(prop, st) = get_own_property(st, obj, k)
          let enumerable =
            option.map(prop, types.prop_enumerable) |> option.unwrap(False)
          case enumerable {
            False -> #(found, st)
            True -> {
              let #(v, st) = get_prop(st, types.mk_object(obj), k)
              #([#(key.to_text(pk), v), ..found], st)
            }
          }
        }
      }
    })
  #(list.reverse(found), st)
}

// §14.7.5.9 enumerateobjectproperties
pub fn for_in_keys(st: Agent, obj: JsVal) -> #(List(JsVal), Agent) {
  case types.classify(obj) {
    KUndef | KNull -> #([], st)
    KHandle(h) ->
      case plain_for_in_keys(st, obj) {
        PlainKeys(keys) -> #(keys, st)
        Miss -> {
          use <- option.lazy_unwrap(for_in_first_only(st, h))
          for_in_keys_loop(
            st,
            Some(h),
            set.new(),
            [],
            limits.max_prototype_depth,
          )
        }
      }
    _ -> {
      let #(h, st) = st.store.ops.to_object(st, obj)
      for_in_keys_loop(st, Some(h), set.new(), [], limits.max_prototype_depth)
    }
  }
}

// spread of plain data onto a fresh literal in one write
pub type PlainCopy {
  Copied(Agent)
  CopyMiss
}

@external(erlang, "arc_rt_obj_ffi", "plain_copy_data_props")
pub fn plain_copy_data_props(
  st: Agent,
  target: JsVal,
  source: JsVal,
) -> PlainCopy

@external(erlang, "arc_rt_obj_ffi", "set_named")
pub fn set_named(
  st: Agent,
  obj: JsVal,
  key: PropertyKey,
  v: JsVal,
  strict strict: Bool,
) -> Agent

// plain chains only, see arc_rt_obj_ffi
type PlainKeys {
  PlainKeys(List(JsVal))
  Miss
}

@external(erlang, "arc_rt_obj_ffi", "plain_for_in_keys")
fn plain_for_in_keys(st: Agent, obj: JsVal) -> PlainKeys

// what for-in gives when the chain behind the object has nothing to list, as behind an array
fn for_in_first_only(st: Agent, h: Handle) -> Option(#(List(JsVal), Agent)) {
  use #(cell, st) <- option.then(read_listable(st, h))
  let assert SObject(proto:, ..) = cell
  case lists_nothing(st, proto, limits.max_prototype_depth) {
    True -> {
      let text = fn(pk) { types.mk_string(key.to_text(pk)) }
      Some(#(list.map(listed_keys(st, cell), text), st))
    }
    False -> None
  }
}

fn lists_nothing(st: Agent, chain: Option(Handle), fuel: Int) -> Bool {
  case option.map(chain, read_object(st, _)) {
    None -> True
    Some(SObject(kind: StringObj(_), ..)) -> False
    Some(SObject(kind:, proto:, props:, elements:, ..)) ->
      fuel > 0
      && owns_its_properties(kind)
      && elements.indices(elements) == []
      && !list.any(prop_map.values(props), types.prop_enumerable)
      && lists_nothing(st, proto, fuel - 1)
    Some(_) -> False
  }
}

// non-enumerable own key still shadows proto keys; fuel bounds trap loops
fn for_in_keys_loop(
  st: Agent,
  current: Option(Handle),
  seen: set.Set(String),
  acc: List(JsVal),
  fuel: Int,
) -> #(List(JsVal), Agent) {
  case current {
    Some(h) if fuel > 0 -> {
      let #(keys, st) = own_keys(st, h)
      let #(acc, seen, st) =
        list.fold(keys, #(acc, seen, st), fn(state, key) {
          let #(a, s, st) = state
          case key {
            SymbolKey(_) -> state
            StringKey(pk) -> {
              let name = key.to_text(pk)
              case set.contains(s, name) {
                True -> state
                False -> {
                  let s = set.insert(s, name)
                  let #(prop, st) = get_own_property(st, h, key)
                  let enumerable =
                    option.map(prop, types.prop_enumerable)
                    |> option.unwrap(False)
                  case enumerable {
                    True -> #([types.mk_string(name), ..a], s, st)
                    False -> #(a, s, st)
                  }
                }
              }
            }
          }
        })
      let #(proto, st) = get_prototype_of(st, h)
      for_in_keys_loop(st, proto, seen, acc, fuel - 1)
    }
    _ -> #(list.reverse(acc), st)
  }
}

pub fn get_prop_with_receiver(
  st: Agent,
  h: Handle,
  key: ObjectKey,
  receiver: JsVal,
) -> #(JsVal, Agent) {
  get_from(st, h, key, receiver)
}

pub fn set_prop_with_receiver(
  st: Agent,
  h: Handle,
  key: ObjectKey,
  v: JsVal,
  receiver: JsVal,
) -> #(Bool, Agent) {
  set_from(st, h, key, v, receiver)
}

// §10.5.5 / §10.4.6.5 / ordinary, the trap-aware entry
pub fn get_own_property(
  st: Agent,
  h: Handle,
  key: ObjectKey,
) -> #(Option(Property), Agent) {
  case read_object(st, h), key {
    cell, StringKey(Private(..)) -> #(
      own_and_proto_of_cell(st, cell, key).0,
      st,
    )
    SObject(kind: ProxyObj(target:, handler:, revoked:), ..), _ ->
      proxy_get_own_property(st, Proxy(target:, handler:, revoked:), key)
    SObject(kind: ModuleNamespace(exports:), ..), StringKey(pk) -> #(
      namespace_own_property(st, exports, pk),
      st,
    )
    SObject(kind: BytecodeFn(birth: BirthPending(Some(_)), ..), ..) as cell,
      StringKey(Named(_, "prototype"))
    | SObject(kind: CompiledFn(birth: BirthPending(Some(_)), ..), ..) as cell,
      StringKey(Named(_, "prototype"))
    -> {
      let #(cell, st) = settle(st, h, cell)
      #(own_and_proto_of_cell(st, cell, key).0, st)
    }
    cell, _ -> #(own_and_proto_of_cell(st, cell, key).0, st)
  }
}

// §10.1.5.1 no proto walk, no traps, no birth settle
pub fn ordinary_own_property(
  st: Agent,
  h: Handle,
  key: ObjectKey,
) -> Option(Property) {
  let #(own, _proto) = read_own_and_proto(st, h, key)
  own
}

pub fn own_property(
  st: Agent,
  h: Handle,
  key: ObjectKey,
) -> #(Option(Property), Agent) {
  let #(cell, st) = read_settled(st, h, key)
  #(own_and_proto_of_cell(st, cell, key).0, st)
}

// §7.2.5 / §10.5.3
pub fn is_extensible(st: Agent, h: Handle) -> #(Bool, Agent) {
  case read_object(st, h) {
    SObject(kind: ProxyObj(target:, handler:, revoked:), ..) ->
      proxy_is_extensible(st, Proxy(target:, handler:, revoked:))
    cell -> #(cell_extensible(cell), st)
  }
}

pub fn ordinary_is_extensible(st: Agent, h: Handle) -> Bool {
  cell_extensible(read_object(st, h))
}

fn cell_extensible(cell: Cell) -> Bool {
  case cell {
    SObject(extensible:, ..) -> extensible == integrity.True
    SShapedObject(..) -> True
    _ -> False
  }
}

// §10.5.4 / §10.1.4.1
pub fn prevent_extensions(st: Agent, h: Handle) -> #(Bool, Agent) {
  let st = devolve(st, h)
  let assert SObject(kind:, extensible:, ..) = read_object(st, h)
  use <- proxy_or(kind, proxy_prevent_extensions(st, _))
  use <- bool.guard(extensible != integrity.True, #(True, st))
  let st =
    rt_store.cell_update(st, h, fn(cell) {
      let assert SObject(..) = cell
      SObject(..cell, extensible: integrity.False)
    })
  #(True, st)
}

// true for an object whose own properties are its cell's and nobody else's: no traps,
// no bindings or parameters behind them
fn owns_its_properties(kind: ObjKind) -> Bool {
  case kind {
    ProxyObj(..) | ModuleNamespace(..) | TypedArrayObj(..) | ArgumentsObj(..) ->
      False
    _ -> True
  }
}

// §7.3.15 setintegritylevel in one write, none for an object it must ask key by key
pub fn lock_at_once(st: Agent, h: Handle, level: Integrity) -> Option(Agent) {
  let st = devolve(st, h)
  let #(cell, st) = settle(st, h, read_object(st, h))
  let assert SObject(kind:, props:, symbol_props:, extensible:, ..) = cell
  use <- bool.guard(!owns_its_properties(kind), None)
  use <- bool.guard(is_locked(extensible, level), Some(st))
  let lock = fn(prop) {
    case prop {
      DataProperty(writable:, ..) ->
        DataProperty(
          ..prop,
          configurable: False,
          writable: writable && level != integrity.Frozen,
        )
      AccessorProperty(..) -> AccessorProperty(..prop, configurable: False)
    }
  }
  SObject(
    ..cell,
    props: prop_map.map_values(props, fn(key, prop) {
      case key {
        Private(..) -> prop
        Index(_) | Named(..) -> lock(prop)
      }
    }),
    symbol_props: list.map(symbol_props, pair.map_second(_, lock)),
    extensible: level,
  )
  |> rt_store.cell_set(st, h, _)
  |> Some
}

fn is_locked(extensible: Integrity, level: Integrity) -> Bool {
  extensible == level || extensible == integrity.Frozen
}

/// §7.3.16 testintegritylevel where the object as a whole tells, without its properties
pub fn cell_integrity(st: Agent, h: Handle, level: Integrity) -> Option(Bool) {
  case rt_store.cell_get(st, h) {
    SShapedObject(..) -> Some(False)
    SObject(kind:, extensible:, ..) ->
      case owns_its_properties(kind) {
        True if extensible == integrity.True -> Some(False)
        True if extensible == integrity.Frozen || extensible == level ->
          Some(True)
        _ -> None
      }
    _ -> None
  }
}

// §7.3.16 testintegritylevel for an object that takes no new property, none for one
// it must ask key by key
pub fn locked_at_once(
  st: Agent,
  h: Handle,
  level: Integrity,
) -> Option(#(Bool, Agent)) {
  let #(cell, st) = settle(st, h, read_object(st, h))
  case cell {
    SObject(kind:, props:, symbol_props:, elements:, extensible:, ..) -> {
      use <- bool.guard(!owns_its_properties(kind), None)
      use <- bool.guard(is_locked(extensible, level), Some(#(True, st)))
      let locked = fn(prop) {
        !types.prop_configurable(prop)
        && {
          level == integrity.Sealed
          || case prop {
            DataProperty(writable:, ..) -> !writable
            AccessorProperty(..) -> True
          }
        }
      }
      let length_locked = case kind {
        ArrayObj(_) ->
          level == integrity.Sealed || !array_length_writable(props, extensible)
        _ -> True
      }
      let all_locked =
        length_locked
        && elements.indices(elements) == []
        && list.all(symbol_props, fn(entry) { locked(entry.1) })
        && prop_map.fold(props, True, fn(acc, key, prop) {
          case key {
            Private(..) -> acc
            Index(_) | Named(..) -> acc && locked(prop)
          }
        })
      Some(#(all_locked, st))
    }
    _ -> Some(#(False, st))
  }
}

// §10.4.6 exports map to live binding boxes
pub fn module_namespace_cell(
  exports: Dict(String, Handle),
  tag: String,
) -> types.Cell {
  SObject(
    kind: ModuleNamespace(exports:),
    proto: None,
    props: prop_map.new(),
    symbol_props: [
      #(
        types.symbol_to_string_tag,
        types.frozen_property(types.mk_string(tag), 0),
      ),
    ],
    elements: NoElements,
    extensible: integrity.False,
  )
}

fn namespace_binding_value(st: Agent, name: String, box: Handle) -> JsVal {
  let v = case rt_store.cell_get(st, box) {
    SBox(value:) -> value
    _ -> types.mk_undefined()
  }
  case types.classify(v) {
    KTdz ->
      rt_val.throw_reference_error(
        st,
        "Cannot access '" <> name <> "' before initialization",
      )
    _ -> v
  }
}

fn namespace_get(
  st: Agent,
  exports: Dict(String, Handle),
  pk: PropertyKey,
) -> #(JsVal, Agent) {
  let name = key.to_text(pk)
  case dict.get(exports, name) {
    Error(Nil) -> #(types.mk_undefined(), st)
    Ok(box) -> #(namespace_binding_value(st, name, box), st)
  }
}

// §10.4.6.5, tdz throws even for key-only operations
fn namespace_own_property(
  st: Agent,
  exports: Dict(String, Handle),
  pk: PropertyKey,
) -> Option(Property) {
  let name = key.to_text(pk)
  use box <- option.map(dict.get(exports, name) |> option.from_result)
  DataProperty(
    value: namespace_binding_value(st, name, box),
    writable: True,
    enumerable: True,
    configurable: False,
    seq: 0,
  )
}

// §10.4.6.6 steps 2-9, true iff nothing changes
fn namespace_define(
  st: Agent,
  exports: Dict(String, Handle),
  pk: PropertyKey,
  desc: ParsedDesc,
) -> #(Bool, Agent) {
  let name = key.to_text(pk)
  case dict.get(exports, name) {
    Error(Nil) -> #(False, st)
    Ok(box) -> {
      let incompatible =
        desc.configurable == Some(True)
        || desc.enumerable == Some(False)
        || desc_is_accessor(desc)
        || desc.writable == Some(False)
      use <- bool.guard(incompatible, #(False, st))
      case desc.value {
        None -> #(True, st)
        // tdz here must throw, not return false
        Some(requested) -> #(
          same_value(requested, namespace_binding_value(st, name, box)),
          st,
        )
      }
    }
  }
}

// a missing trap forwards through the generic ops so nested proxies trap
type Proxy {
  Proxy(target: Handle, handler: Handle, revoked: Bool)
}

fn proxy_or(
  kind: ObjKind,
  when_proxy: fn(Proxy) -> a,
  ordinary: fn() -> a,
) -> a {
  case kind {
    ProxyObj(target:, handler:, revoked:) ->
      when_proxy(Proxy(target:, handler:, revoked:))
    _ -> ordinary()
  }
}

// §10.5.14 + §7.3.10 getmethod, none means forward to target
fn proxy_trap(st: Agent, p: Proxy, name: String) -> #(Option(JsVal), Agent) {
  use <- bool.lazy_guard(p.revoked, fn() {
    rt_val.throw_type_error(
      st,
      "Cannot perform '" <> name <> "' on a proxy that has been revoked",
    )
  })
  let #(trap, st) =
    rt_val.get_named(st, types.mk_object(p.handler), trap_key(name), None)
  case types.classify(trap) {
    KUndef | KNull -> #(None, st)
    _ -> {
      case rt_val.is_callable(st, trap) {
        True -> #(Some(trap), st)
        False ->
          rt_val.throw_type_error(
            st,
            "'" <> name <> "' trap of proxy handler is not a function",
          )
      }
    }
  }
}

// its key, for the ones programs mostly have without working out its id
pub fn trap_key(name: String) -> PropertyKey {
  case name {
    "get" -> names.get
    "set" -> names.set
    "has" -> names.has
    "apply" -> names.apply
    "construct" -> names.construct
    "ownKeys" -> names.own_keys
    "deleteProperty" -> names.delete_property
    "defineProperty" -> names.define_property
    "getOwnPropertyDescriptor" -> names.get_own_property_descriptor
    "getPrototypeOf" -> names.get_prototype_of
    _ -> named(name)
  }
}

fn call_trap(
  st: Agent,
  p: Proxy,
  trap: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  st.store.ops.call(st, trap, types.mk_object(p.handler), args)
}

// §10.5.1
fn proxy_get_prototype_of(st: Agent, p: Proxy) -> #(Option(Handle), Agent) {
  let #(trap, st) = proxy_trap(st, p, "getPrototypeOf")
  case trap {
    None -> get_prototype_of(st, p.target)
    Some(trap_fn) -> {
      let #(res, st) = call_trap(st, p, trap_fn, [types.mk_object(p.target)])
      let proto = case types.classify(res) {
        KHandle(h) -> Some(h)
        KNull -> None
        _ ->
          rt_val.throw_type_error(
            st,
            "'getPrototypeOf' on proxy: trap returned neither object nor null",
          )
      }
      let #(ext, st) = is_extensible(st, p.target)
      use <- bool.guard(ext, #(proto, st))
      let #(target_proto, st) = get_prototype_of(st, p.target)
      case proto == target_proto {
        True -> #(proto, st)
        False ->
          rt_val.throw_type_error(
            st,
            "'getPrototypeOf' on proxy: proxy target is non-extensible but the trap did not return its actual prototype",
          )
      }
    }
  }
}

// §10.5.2
fn proxy_set_prototype_of(
  st: Agent,
  p: Proxy,
  new_proto: Option(Handle),
) -> #(Bool, Agent) {
  let #(trap, st) = proxy_trap(st, p, "setPrototypeOf")
  case trap {
    None -> {
      let #(res, st) = set_prototype_of(st, p.target, new_proto)
      #(result.is_ok(res), st)
    }
    Some(trap_fn) -> {
      let proto_val = case new_proto {
        Some(h) -> types.mk_object(h)
        None -> types.mk_null()
      }
      let #(res, st) =
        call_trap(st, p, trap_fn, [types.mk_object(p.target), proto_val])
      use <- bool.guard(!rt_val.to_boolean(res), #(False, st))
      let #(ext, st) = is_extensible(st, p.target)
      use <- bool.guard(ext, #(True, st))
      let #(target_proto, st) = get_prototype_of(st, p.target)
      case new_proto == target_proto {
        True -> #(True, st)
        False ->
          rt_val.throw_type_error(
            st,
            "'setPrototypeOf' on proxy: trap returned truish for setting a new prototype on the non-extensible proxy target",
          )
      }
    }
  }
}

// §10.5.3
fn proxy_is_extensible(st: Agent, p: Proxy) -> #(Bool, Agent) {
  let #(trap, st) = proxy_trap(st, p, "isExtensible")
  case trap {
    None -> is_extensible(st, p.target)
    Some(trap_fn) -> {
      let #(res, st) = call_trap(st, p, trap_fn, [types.mk_object(p.target)])
      let b = rt_val.to_boolean(res)
      let #(target_ext, st) = is_extensible(st, p.target)
      case b == target_ext {
        True -> #(b, st)
        False ->
          rt_val.throw_type_error(
            st,
            "'isExtensible' on proxy: trap result does not reflect extensibility of proxy target (which is '"
              <> case target_ext {
              True -> "true"
              False -> "false"
            }
              <> "')",
          )
      }
    }
  }
}

// §10.5.4
fn proxy_prevent_extensions(st: Agent, p: Proxy) -> #(Bool, Agent) {
  let #(trap, st) = proxy_trap(st, p, "preventExtensions")
  case trap {
    None -> prevent_extensions(st, p.target)
    Some(trap_fn) -> {
      let #(res, st) = call_trap(st, p, trap_fn, [types.mk_object(p.target)])
      use <- bool.guard(!rt_val.to_boolean(res), #(False, st))
      let #(target_ext, st) = is_extensible(st, p.target)
      case target_ext {
        True ->
          rt_val.throw_type_error(
            st,
            "'preventExtensions' on proxy: trap returned truish but the proxy target is extensible",
          )
        False -> #(True, st)
      }
    }
  }
}

// §10.5.5
fn proxy_get_own_property(
  st: Agent,
  p: Proxy,
  key: ObjectKey,
) -> #(Option(Property), Agent) {
  let #(trap, st) = proxy_trap(st, p, "getOwnPropertyDescriptor")
  case trap {
    None -> get_own_property(st, p.target, key)
    Some(trap_fn) -> {
      let #(res, st) =
        call_trap(st, p, trap_fn, [
          types.mk_object(p.target),
          object_key_value(key),
        ])
      case types.classify(res) {
        KUndef -> {
          let #(target_desc, st) = get_own_property(st, p.target, key)
          case target_desc {
            None -> #(None, st)
            Some(prop) ->
              case types.prop_configurable(prop) {
                False ->
                  rt_val.throw_type_error(
                    st,
                    "'getOwnPropertyDescriptor' on proxy: trap returned undefined for property "
                      <> key_quoted(key)
                      <> " which is non-configurable in the proxy target",
                  )
                True -> {
                  let #(ext, st) = is_extensible(st, p.target)
                  case ext {
                    False ->
                      rt_val.throw_type_error(
                        st,
                        "'getOwnPropertyDescriptor' on proxy: trap returned undefined for property "
                          <> key_quoted(key)
                          <> " which exists in the non-extensible proxy target",
                      )
                    True -> #(None, st)
                  }
                }
              }
          }
        }
        KHandle(_) -> {
          let #(target_desc, st) = get_own_property(st, p.target, key)
          let #(ext, st) = is_extensible(st, p.target)
          let #(parsed, st) = to_property_descriptor(st, res)
          let completed = complete_descriptor(parsed)
          use <- bool.lazy_guard(
            !compatible_descriptor(
              ext,
              parsed_of_property(completed),
              target_desc,
            ),
            fn() {
              rt_val.throw_type_error(
                st,
                "'getOwnPropertyDescriptor' on proxy: trap returned descriptor for property "
                  <> key_quoted(key)
                  <> " that is incompatible with the existing property in the proxy target",
              )
            },
          )
          case types.prop_configurable(completed), target_desc {
            True, _ -> #(Some(completed), st)
            False, None ->
              rt_val.throw_type_error(
                st,
                "'getOwnPropertyDescriptor' on proxy: trap reported non-configurability for property "
                  <> key_quoted(key)
                  <> " which is non-existent in the proxy target",
              )
            False, Some(td) ->
              case types.prop_configurable(td) {
                True ->
                  rt_val.throw_type_error(
                    st,
                    "'getOwnPropertyDescriptor' on proxy: trap reported non-configurability for property "
                      <> key_quoted(key)
                      <> " which is configurable in the proxy target",
                  )
                False ->
                  // completed desc: absent writable defaults to false and still counts
                  case completed, td {
                    DataProperty(writable: False, ..),
                      DataProperty(writable: True, ..)
                    ->
                      rt_val.throw_type_error(
                        st,
                        "'getOwnPropertyDescriptor' on proxy: trap reported non-writability for property "
                          <> key_quoted(key)
                          <> " which is writable in the proxy target",
                      )
                    _, _ -> #(Some(completed), st)
                  }
              }
          }
        }
        _ ->
          rt_val.throw_type_error(
            st,
            "'getOwnPropertyDescriptor' on proxy: trap returned neither object nor undefined for property "
              <> key_quoted(key),
          )
      }
    }
  }
}

// §10.5.6, raw boolean
fn proxy_define_own_property(
  st: Agent,
  p: Proxy,
  key: ObjectKey,
  desc: ParsedDesc,
) -> #(Bool, Agent) {
  let #(trap, st) = proxy_trap(st, p, "defineProperty")
  case trap {
    // only validation rejection is false, real throws propagate
    None -> define_own_prop(st, p.target, key, desc)
    Some(trap_fn) -> {
      let #(desc_obj, st) = from_property_descriptor(st, desc)
      let #(res, st) =
        call_trap(st, p, trap_fn, [
          types.mk_object(p.target),
          object_key_value(key),
          types.mk_object(desc_obj),
        ])
      use <- bool.guard(!rt_val.to_boolean(res), #(False, st))
      let #(target_desc, st) = get_own_property(st, p.target, key)
      let #(ext, st) = is_extensible(st, p.target)
      let setting_config_false = desc.configurable == Some(False)
      case target_desc {
        None -> {
          use <- bool.lazy_guard(!ext, fn() {
            rt_val.throw_type_error(
              st,
              "'defineProperty' on proxy: trap returned truish for adding property "
                <> key_quoted(key)
                <> " to the non-extensible proxy target",
            )
          })
          use <- bool.lazy_guard(setting_config_false, fn() {
            rt_val.throw_type_error(
              st,
              "'defineProperty' on proxy: trap returned truish for defining non-configurable property "
                <> key_quoted(key)
                <> " which is either non-existent or configurable in the proxy target",
            )
          })
          #(True, st)
        }
        Some(cur) -> {
          use <- bool.lazy_guard(
            !compatible_descriptor(ext, desc, Some(cur)),
            fn() {
              rt_val.throw_type_error(
                st,
                "'defineProperty' on proxy: trap returned truish for adding property "
                  <> key_quoted(key)
                  <> " that is incompatible with the existing property in the proxy target",
              )
            },
          )
          use <- bool.lazy_guard(
            setting_config_false && types.prop_configurable(cur),
            fn() {
              rt_val.throw_type_error(
                st,
                "'defineProperty' on proxy: trap returned truish for defining non-configurable property "
                  <> key_quoted(key)
                  <> " which is either non-existent or configurable in the proxy target",
              )
            },
          )
          case cur, desc.writable {
            DataProperty(configurable: False, writable: True, ..), Some(False)
            ->
              rt_val.throw_type_error(
                st,
                "'defineProperty' on proxy: trap returned truish for defining non-writable property "
                  <> key_quoted(key)
                  <> " which is writable in the proxy target",
              )
            _, _ -> #(True, st)
          }
        }
      }
    }
  }
}

// §10.5.7
fn proxy_has(st: Agent, p: Proxy, key: ObjectKey) -> #(Bool, Agent) {
  let #(trap, st) = proxy_trap(st, p, "has")
  case trap {
    None -> has_from(st, p.target, key)
    Some(trap_fn) -> {
      let #(res, st) =
        call_trap(st, p, trap_fn, [
          types.mk_object(p.target),
          object_key_value(key),
        ])
      use <- bool.guard(rt_val.to_boolean(res), #(True, st))
      let #(target_desc, st) = get_own_property(st, p.target, key)
      case target_desc {
        None -> #(False, st)
        Some(prop) ->
          case types.prop_configurable(prop) {
            False ->
              rt_val.throw_type_error(
                st,
                "'has' on proxy: trap returned falsish for property "
                  <> key_quoted(key)
                  <> " which exists in the proxy target as non-configurable",
              )
            True -> {
              let #(ext, st) = is_extensible(st, p.target)
              case ext {
                False ->
                  rt_val.throw_type_error(
                    st,
                    "'has' on proxy: trap returned falsish for property "
                      <> key_quoted(key)
                      <> " but the proxy target is not extensible",
                  )
                True -> #(False, st)
              }
            }
          }
      }
    }
  }
}

// §10.5.8
fn proxy_get(
  st: Agent,
  p: Proxy,
  key: ObjectKey,
  receiver: JsVal,
) -> #(JsVal, Agent) {
  let #(trap, st) = proxy_trap(st, p, "get")
  case trap {
    None -> get_from(st, p.target, key, receiver)
    Some(trap_fn) -> {
      let #(res, st) =
        call_trap(st, p, trap_fn, [
          types.mk_object(p.target),
          object_key_value(key),
          receiver,
        ])
      let #(target_desc, st) = fixed_property(st, p.target, key)
      case target_desc {
        Some(DataProperty(value: tv, writable: False, configurable: False, ..)) ->
          case same_value(res, tv) {
            True -> #(res, st)
            False ->
              rt_val.throw_type_error(
                st,
                "'get' on proxy: property "
                  <> key_quoted(key)
                  <> " is a read-only and non-configurable data property on the proxy target but the proxy did not return its actual value",
              )
          }
        Some(AccessorProperty(get: None, configurable: False, ..)) ->
          case types.classify(res) {
            KUndef -> #(res, st)
            _ ->
              rt_val.throw_type_error(
                st,
                "'get' on proxy: property "
                  <> key_quoted(key)
                  <> " is a non-configurable accessor property on the proxy target without a getter, but the trap did not return undefined",
              )
          }
        _ -> #(res, st)
      }
    }
  }
}

// §10.5.9
fn proxy_set(
  st: Agent,
  p: Proxy,
  key: ObjectKey,
  v: JsVal,
  receiver: JsVal,
) -> #(Bool, Agent) {
  let #(trap, st) = proxy_trap(st, p, "set")
  case trap {
    None -> set_from(st, p.target, key, v, receiver)
    Some(trap_fn) -> {
      let #(res, st) =
        call_trap(st, p, trap_fn, [
          types.mk_object(p.target),
          object_key_value(key),
          v,
          receiver,
        ])
      use <- bool.guard(!rt_val.to_boolean(res), #(False, st))
      let #(target_desc, st) = fixed_property(st, p.target, key)
      case target_desc {
        Some(DataProperty(value: tv, writable: False, configurable: False, ..)) ->
          case same_value(v, tv) {
            True -> #(True, st)
            False ->
              rt_val.throw_type_error(
                st,
                "'set' on proxy: trap returned truish for property "
                  <> key_quoted(key)
                  <> " which exists in the proxy target as a non-configurable and non-writable data property with a different value",
              )
          }
        Some(AccessorProperty(set: None, configurable: False, ..)) ->
          rt_val.throw_type_error(
            st,
            "'set' on proxy: trap returned truish for property "
              <> key_quoted(key)
              <> " which exists in the proxy target as a non-configurable accessor property without a setter",
          )
        _ -> #(True, st)
      }
    }
  }
}

// §10.1.9.2 steps 2.c-e with a proxy receiver
fn set_on_proxy_receiver(
  st: Agent,
  recv_h: Handle,
  key: ObjectKey,
  v: JsVal,
) -> #(Bool, Agent) {
  let #(existing, st) = get_own_property(st, recv_h, key)
  case existing {
    Some(AccessorProperty(..)) -> #(False, st)
    Some(DataProperty(writable: False, ..)) -> #(False, st)
    Some(DataProperty(..)) ->
      define_own_prop(
        st,
        recv_h,
        key,
        ParsedDesc(
          value: Some(v),
          get: None,
          set: None,
          writable: None,
          enumerable: None,
          configurable: None,
        ),
      )
    None ->
      define_own_data(
        st,
        recv_h,
        key,
        v,
        writable: True,
        enumerable: True,
        configurable: True,
      )
  }
}

// §10.5.10
fn proxy_delete(st: Agent, p: Proxy, key: ObjectKey) -> #(Bool, Agent) {
  let #(trap, st) = proxy_trap(st, p, "deleteProperty")
  case trap {
    None -> delete_prop(st, p.target, key)
    Some(trap_fn) -> {
      let #(res, st) =
        call_trap(st, p, trap_fn, [
          types.mk_object(p.target),
          object_key_value(key),
        ])
      use <- bool.guard(!rt_val.to_boolean(res), #(False, st))
      let #(target_desc, st) = get_own_property(st, p.target, key)
      case target_desc {
        None -> #(True, st)
        Some(prop) ->
          case types.prop_configurable(prop) {
            False ->
              rt_val.throw_type_error(
                st,
                "'deleteProperty' on proxy: trap returned truish for property "
                  <> key_quoted(key)
                  <> " which is non-configurable in the proxy target",
              )
            True -> {
              let #(ext, st) = is_extensible(st, p.target)
              case ext {
                False ->
                  rt_val.throw_type_error(
                    st,
                    "'deleteProperty' on proxy: trap returned truish but the proxy target is not extensible",
                  )
                True -> #(True, st)
              }
            }
          }
      }
    }
  }
}

// §10.5.11
fn proxy_own_keys(st: Agent, p: Proxy) -> #(List(ObjectKey), Agent) {
  let #(trap, st) = proxy_trap(st, p, "ownKeys")
  case trap {
    None -> own_keys(st, p.target)
    Some(trap_fn) -> {
      let #(res, st) = call_trap(st, p, trap_fn, [types.mk_object(p.target)])
      let #(keys, st) = keys_from_array_like(st, res)
      let given = set.from_list(keys)
      let has_duplicates = set.size(given) != list.length(keys)
      use <- bool.lazy_guard(has_duplicates, fn() {
        rt_val.throw_type_error(
          st,
          "'ownKeys' on proxy: trap returned duplicate entries",
        )
      })
      use <- bool.guard(nothing_is_fixed(st, p.target), #(keys, st))
      let #(ext, st) = is_extensible(st, p.target)
      let #(target_keys, st) = own_keys(st, p.target)
      let #(#(nonconf, conf), st) =
        partition_configurable(st, p.target, target_keys, [], [])
      use <- bool.guard(ext && nonconf == [], #(keys, st))
      let missing = fn(required) {
        list.find(required, fn(k) { !set.contains(given, k) })
      }
      use <- lazy_guard_found(missing(nonconf), fn(k) {
        rt_val.throw_type_error(
          st,
          "'ownKeys' on proxy: trap result did not include "
            <> key_quoted(k)
            <> ", a non-configurable key of the proxy target",
        )
      })
      use <- bool.guard(ext, #(keys, st))
      use <- lazy_guard_found(missing(conf), fn(k) {
        rt_val.throw_type_error(
          st,
          "'ownKeys' on proxy: trap result did not include "
            <> key_quoted(k)
            <> ", a key of the non-extensible proxy target",
        )
      })
      let expected = set.from_list(target_keys)
      case list.find(keys, fn(k) { !set.contains(expected, k) }) {
        Ok(_) ->
          rt_val.throw_type_error(
            st,
            "'ownKeys' on proxy: trap returned extra keys but proxy target is non-extensible",
          )
        Error(Nil) -> #(keys, st)
      }
    }
  }
}

fn lazy_guard_found(
  search: Result(a, Nil),
  on_found: fn(a) -> b,
  otherwise: fn() -> b,
) -> b {
  case search {
    Ok(x) -> on_found(x)
    Error(Nil) -> otherwise()
  }
}

// §10.5.11 steps 11-16, both lists in keys order
fn partition_configurable(
  st: Agent,
  target: Handle,
  keys: List(ObjectKey),
  nonconf: List(ObjectKey),
  conf: List(ObjectKey),
) -> #(#(List(ObjectKey), List(ObjectKey)), Agent) {
  case keys {
    [] -> #(#(list.reverse(nonconf), list.reverse(conf)), st)
    [k, ..rest] -> {
      let #(prop, st) = get_own_property(st, target, k)
      let is_nonconf =
        option.map(prop, fn(p) { !types.prop_configurable(p) })
        |> option.unwrap(False)
      case is_nonconf {
        True -> partition_configurable(st, target, rest, [k, ..nonconf], conf)
        False -> partition_configurable(st, target, rest, nonconf, [k, ..conf])
      }
    }
  }
}

// whether an object is extensible and all its properties are configurable. False also
// for one that has to be asked
fn nothing_is_fixed(st: Agent, h: Handle) -> Bool {
  case rt_store.cell_get(st, h) {
    SShapedObject(..) -> True
    _ -> False
  }
}

// what the answer of a get or set trap must agree with, if anything
fn fixed_property(
  st: Agent,
  target: Handle,
  key: ObjectKey,
) -> #(Option(Property), Agent) {
  let all_plain = case rt_store.cell_get(st, target), key {
    SShapedObject(..), _ -> True
    // a length that can't be written is in the props
    SObject(kind: ArrayObj(_), props:, extensible: integrity.True, ..),
      StringKey(_)
    -> prop_map.is_empty(props)
    _, _ -> False
  }
  case all_plain {
    True -> #(None, st)
    False -> get_own_property(st, target, key)
  }
}

// §7.3.20 createlistfromarraylike, property-key
fn keys_from_array_like(st: Agent, v: JsVal) -> #(List(ObjectKey), Agent) {
  case elements.arg_list(st, v), types.classify(v) {
    Some(values), _ -> #(list.map(values, key_from_trap(st, _)), st)
    _, KHandle(_) -> {
      let #(len_v, st) = get_prop(st, v, StringKey(names.length))
      let #(len, st) = rt_val.to_length(st, len_v)
      use <- bool.lazy_guard(len > limits.max_iteration, fn() {
        rt_val.throw_range_error(
          st,
          "'ownKeys' on proxy: trap result length exceeds iteration budget",
        )
      })
      gather_keys_via_get(st, v, 0, len, [])
    }
    _, _ ->
      rt_val.throw_type_error(
        st,
        "CreateListFromArrayLike called on non-object",
      )
  }
}

fn gather_keys_via_get(
  st: Agent,
  obj: JsVal,
  idx: Int,
  len: Int,
  acc: List(ObjectKey),
) -> #(List(ObjectKey), Agent) {
  use <- bool.guard(idx >= len, #(list.reverse(acc), st))
  let #(item, st) = get_prop(st, obj, StringKey(key.index(idx)))
  let acc = [key_from_trap(st, item), ..acc]
  gather_keys_via_get(st, obj, idx + 1, len, acc)
}

fn key_from_trap(st: Agent, v: JsVal) -> ObjectKey {
  case object_key_of_value(v) {
    Some(k) -> k
    None ->
      rt_val.throw_type_error(
        st,
        "'ownKeys' on proxy: trap returned a non-String, non-Symbol key",
      )
  }
}

// §6.2.6.5, field read order is observable
pub fn to_property_descriptor(st: Agent, obj: JsVal) -> #(ParsedDesc, Agent) {
  case types.classify(obj) {
    KHandle(_) -> Nil
    _ -> rt_val.throw_type_error(st, "Property description must be an object")
  }
  use <- option.lazy_unwrap(plain_descriptor(st, obj))
  let #(enumerable, st) = read_desc_bool(st, obj, "enumerable")
  let #(configurable, st) = read_desc_bool(st, obj, "configurable")
  let #(value, st) = read_desc_field(st, obj, "value")
  let #(writable, st) = read_desc_bool(st, obj, "writable")
  let #(get, st) = read_desc_field(st, obj, "get")
  let st = require_callable_accessor(st, get, "Getter")
  let #(set, st) = read_desc_field(st, obj, "set")
  let st = require_callable_accessor(st, set, "Setter")
  let desc =
    ParsedDesc(get:, set:, value:, writable:, enumerable:, configurable:)
  case desc_is_accessor(desc) && desc_is_data(desc) {
    True ->
      rt_val.throw_type_error(
        st,
        "Invalid property descriptor. Cannot both specify accessors and a value or writable attribute",
      )
    False -> #(desc, st)
  }
}

// the same when it runs no code and ends well, else none
fn plain_descriptor(st: Agent, obj: JsVal) -> Option(#(ParsedDesc, Agent)) {
  case plain_fields(st, obj, descriptor_keys) {
    Some([enumerable, configurable, value, writable, get, set]) -> {
      let is_data = value != None || writable != None
      let is_accessor = get != None || set != None
      let is_fine =
        !is_accessor
        || !is_data
        && may_be_accessor(st, get)
        && may_be_accessor(st, set)
      let flag = fn(field) { option.map(field, rt_val.to_boolean) }
      case is_fine {
        True ->
          Some(#(
            ParsedDesc(
              get:,
              set:,
              value:,
              writable: flag(writable),
              enumerable: flag(enumerable),
              configurable: flag(configurable),
            ),
            st,
          ))
        False -> None
      }
    }
    _ -> None
  }
}

const descriptor_keys = [
  names.enumerable,
  names.configurable,
  names.value,
  names.writable,
  names.get,
  names.set,
]

fn may_be_accessor(st: Agent, field: Option(JsVal)) -> Bool {
  case field {
    None -> True
    Some(f) -> types.classify(f) == KUndef || rt_val.is_callable(st, f)
  }
}

// what reading each of the keys gives, none for one that is nowhere on the chain.
// None at all where a getter or a trap may have to run
fn plain_fields(
  st: Agent,
  obj: JsVal,
  keys: List(PropertyKey),
) -> Option(List(Option(JsVal))) {
  use h <- option.then(rt_val.handle_of(obj))
  let cell = read_object(st, h)
  let own = case cell {
    SShapedObject(offsets:, slots:, ..) ->
      Some(shaped_fields(keys, offsets, slots))
    SObject(kind: Ordinary, props:, ..)
    | SObject(kind: WatchedObj, props:, ..) -> plain_props_fields(keys, props)
    _ -> None
  }
  use fields <- option.then(own)
  case chain_lacks(st, proto_of(cell), keys, fields) {
    True -> own
    False -> None
  }
}

@external(erlang, "arc_rt_fields_ffi", "of_shaped")
fn shaped_fields(
  keys: List(PropertyKey),
  offsets: types.ShapeOffsets,
  slots: ShapeSlots,
) -> List(Option(JsVal))

@external(erlang, "arc_rt_fields_ffi", "of_props")
fn plain_props_fields(
  keys: List(PropertyKey),
  props: PropMap(Property),
) -> Option(List(Option(JsVal)))

// whether no prototype has any of the keys that were not found
fn chain_lacks(
  st: Agent,
  proto: Option(Handle),
  keys: List(PropertyKey),
  fields: List(Option(JsVal)),
) -> Bool {
  case proto {
    None -> True
    Some(h) -> {
      let cell = read_object(st, h)
      let lacks = case cell {
        SShapedObject(offsets:, ..) -> shape_lacks(offsets, keys, fields)
        SObject(kind: Ordinary, props:, ..)
        | SObject(kind: WatchedObj, props:, ..) ->
          props_lack(props, keys, fields)
        _ -> False
      }
      lacks && chain_lacks(st, proto_of(cell), keys, fields)
    }
  }
}

@external(erlang, "arc_rt_fields_ffi", "lacks")
fn shape_lacks(
  offsets: types.ShapeOffsets,
  keys: List(PropertyKey),
  fields: List(Option(JsVal)),
) -> Bool

@external(erlang, "arc_rt_fields_ffi", "lacks")
fn props_lack(
  props: PropMap(Property),
  keys: List(PropertyKey),
  fields: List(Option(JsVal)),
) -> Bool

fn proto_of(cell: Cell) -> Option(Handle) {
  case cell {
    SObject(proto:, ..) | SShapedObject(proto:, ..) -> proto
    _ -> None
  }
}

// hasproperty then get, interleaved per field
fn read_desc_field(
  st: Agent,
  obj: JsVal,
  name: String,
) -> #(Option(JsVal), Agent) {
  let key = StringKey(named(name))
  let #(present, st) = has_prop(st, obj, key)
  case present {
    False -> #(None, st)
    True -> {
      let #(v, st) = get_prop(st, obj, key)
      #(Some(v), st)
    }
  }
}

fn read_desc_bool(
  st: Agent,
  obj: JsVal,
  name: String,
) -> #(Option(Bool), Agent) {
  let #(field, st) = read_desc_field(st, obj, name)
  #(option.map(field, rt_val.to_boolean), st)
}

fn require_callable_accessor(
  st: Agent,
  field: Option(JsVal),
  role: String,
) -> Agent {
  case field {
    None -> st
    Some(f) ->
      case types.classify(f) {
        KUndef -> st
        _ -> {
          case rt_val.is_callable(st, f) {
            True -> st
            False -> rt_val.throw_type_error(st, role <> " must be a function")
          }
        }
      }
  }
}

/// §6.2.6.4 of a whole property
pub fn describe_property(st: Agent, prop: Property) -> #(Handle, Agent) {
  case prop {
    DataProperty(value:, writable:, enumerable:, configurable:, ..) -> {
      let writable = types.mk_bool(writable)
      description(st, data_keys, value, writable, enumerable, configurable)
    }
    AccessorProperty(get:, set:, enumerable:, configurable:, ..) -> {
      let get = option.unwrap(get, types.mk_undefined())
      let set = option.unwrap(set, types.mk_undefined())
      description(st, accessor_keys, get, set, enumerable, configurable)
    }
  }
}

fn description(
  st: Agent,
  keys: #(BitArray, List(PropertyKey)),
  first: JsVal,
  second: JsVal,
  enumerable: Bool,
  configurable: Bool,
) -> #(Handle, Agent) {
  let #(shape_id, offsets, st) = shape_of_step(st, joined_step(keys.0), keys.1)
  let enumerable = types.mk_bool(enumerable)
  let configurable = types.mk_bool(configurable)
  let slots = shape_slots_from([first, second, enumerable, configurable])
  let proto = Some(st.realm.object.prototype)
  rt_store.cell_new(st, SShapedObject(shape_id:, proto:, slots:, offsets:))
}

// what literal_step joins, and the keys
const data_keys = #(
  <<255, "value", 255, "writable", 255, "enumerable", 255, "configurable">>,
  [names.value, names.writable, names.enumerable, names.configurable],
)

const accessor_keys = #(
  <<255, "get", 255, "set", 255, "enumerable", 255, "configurable">>,
  [names.get, names.set, names.enumerable, names.configurable],
)

// §6.2.6.4 on a partial desc, present fields only
fn from_property_descriptor(st: Agent, desc: ParsedDesc) -> #(Handle, Agent) {
  let field = fn(name, v: Option(JsVal)) {
    option.map(v, fn(x) { [#(name, x)] }) |> option.unwrap([])
  }
  let flag = fn(name, b: Option(Bool)) {
    field(name, option.map(b, types.mk_bool))
  }
  alloc_plain(
    st,
    list.flatten([
      field("value", desc.value),
      flag("writable", desc.writable),
      field("get", desc.get),
      field("set", desc.set),
      flag("enumerable", desc.enumerable),
      flag("configurable", desc.configurable),
    ]),
  )
}

fn parsed_of_property(prop: Property) -> ParsedDesc {
  case prop {
    DataProperty(value:, writable:, enumerable:, configurable:, ..) ->
      ParsedDesc(
        value: Some(value),
        writable: Some(writable),
        get: None,
        set: None,
        enumerable: Some(enumerable),
        configurable: Some(configurable),
      )
    AccessorProperty(get:, set:, enumerable:, configurable:, ..) ->
      ParsedDesc(
        value: None,
        writable: None,
        get: Some(option.unwrap(get, types.mk_undefined())),
        set: Some(option.unwrap(set, types.mk_undefined())),
        enumerable: Some(enumerable),
        configurable: Some(configurable),
      )
  }
}

// §6.2.6.6
fn complete_descriptor(desc: ParsedDesc) -> Property {
  case desc_is_accessor(desc) {
    True ->
      AccessorProperty(
        get: accessor_field(desc.get, None),
        set: accessor_field(desc.set, None),
        enumerable: option.unwrap(desc.enumerable, False),
        configurable: option.unwrap(desc.configurable, False),
        seq: 0,
      )
    False ->
      DataProperty(
        value: option.unwrap(desc.value, types.mk_undefined()),
        writable: option.unwrap(desc.writable, False),
        enumerable: option.unwrap(desc.enumerable, False),
        configurable: option.unwrap(desc.configurable, False),
        seq: 0,
      )
  }
}

// §10.1.6.2 validation only
fn compatible_descriptor(
  extensible: Bool,
  desc: ParsedDesc,
  current: Option(Property),
) -> Bool {
  case current {
    None -> extensible
    Some(cur) -> is_compatible_descriptor(desc, cur)
  }
}

// all-true data desc on a shaped receiver stays shaped
pub fn define_own_data(
  st: Agent,
  h: Handle,
  key: ObjectKey,
  value: JsVal,
  writable writable: Bool,
  enumerable enumerable: Bool,
  configurable configurable: Bool,
) -> #(Bool, Agent) {
  case key, writable && enumerable && configurable {
    StringKey(Named(..) as pk), True ->
      case rt_store.cell_get(st, h) {
        SShapedObject(shape_id:, proto:, slots:, offsets:) ->
          set_own_shaped(st, h, shape_id, proto, slots, offsets, pk, value)
        _ ->
          write_own_data(
            st,
            h,
            key,
            value,
            writable: True,
            enumerable: True,
            configurable: True,
          )
      }
    _, _ ->
      write_own_data(st, h, key, value, writable, enumerable, configurable)
  }
}

fn write_own_data(
  st: Agent,
  h: Handle,
  key: ObjectKey,
  value: JsVal,
  writable writable: Bool,
  enumerable enumerable: Bool,
  configurable configurable: Bool,
) -> #(Bool, Agent) {
  define_own_prop(
    st,
    h,
    key,
    types.ParsedDesc(
      value: Some(value),
      get: None,
      set: None,
      writable: Some(writable),
      enumerable: Some(enumerable),
      configurable: Some(configurable),
    ),
  )
}

pub fn define_own_accessor(
  st: Agent,
  h: Handle,
  key: ObjectKey,
  get: Option(JsVal),
  set: Option(JsVal),
  enumerable enumerable: Bool,
) -> #(Bool, Agent) {
  define_own_prop(
    st,
    h,
    key,
    types.ParsedDesc(
      value: None,
      get:,
      set:,
      writable: None,
      enumerable: Some(enumerable),
      configurable: Some(True),
    ),
  )
}

@external(erlang, "erlang", "is_list")
fn is_list(a: a) -> Bool

// called by name from arc_rt_obj_ffi
pub fn get_prop_untyped_key(st: Agent, recv: JsVal, key: k) -> #(JsVal, Agent) {
  get_prop(st, recv, rt_store.as_object_key(key))
}

// called by name from arc_rt_obj_ffi
pub fn set_prop_untyped_key(
  st: Agent,
  recv: JsVal,
  key: k,
  v: JsVal,
) -> #(Bool, Agent) {
  set_prop(st, recv, rt_store.as_object_key(key), v)
}

// §13.15.2 strict putvalue throws; called by name from arc_rt_obj_ffi
pub fn set_prop_strict_untyped_key(
  st: Agent,
  recv: JsVal,
  key: k,
  v: JsVal,
) -> #(Bool, Agent) {
  let object_key = rt_store.as_object_key(key)
  let #(ok, st) = set_prop(st, recv, object_key, v)
  case ok {
    True -> #(True, st)
    False ->
      rt_val.throw_type_error(
        st,
        "Cannot assign to read only property '" <> key_text(object_key) <> "'",
      )
  }
}

// §13.5.1.2 strict delete throws on non-configurable
pub fn delete_prop_strict(
  st: Agent,
  obj: Handle,
  key: ObjectKey,
) -> #(Bool, Agent) {
  let #(deleted, st) = delete_prop(st, obj, key)
  case deleted {
    True -> #(True, st)
    False ->
      rt_val.throw_type_error(
        st,
        "Cannot delete property '" <> key_text(key) <> "'",
      )
  }
}

// §7.3.5 createdatapropertyorthrow, v is a raw value
@external(erlang, "arc_rt_obj_ffi", "create_data_prop")
pub fn create_data_prop(
  st: Agent,
  recv: JsVal,
  key: k,
  v: JsVal,
) -> #(Bool, Agent)

// called by name from arc_rt_obj_ffi
pub fn create_data_prop_general(
  st: Agent,
  recv: JsVal,
  key: k,
  v: JsVal,
) -> #(Bool, Agent) {
  case types.classify(recv) {
    KHandle(h) -> {
      let object_key = rt_store.as_object_key(key)
      let #(ok, st) =
        define_own_data(
          st,
          h,
          object_key,
          v,
          writable: True,
          enumerable: True,
          configurable: True,
        )
      case ok {
        True -> #(True, st)
        False ->
          rt_val.throw_type_error(
            st,
            "Cannot define property '" <> key_text(object_key) <> "'",
          )
      }
    }
    _ ->
      rt_val.throw_type_error(
        st,
        "Cannot define property '"
          <> key_text(rt_store.as_object_key(key))
          <> "' on "
          <> case types.classify(recv) {
          KNull -> "null"
          KUndef -> "undefined"
          _ -> "primitive"
        },
      )
  }
}

// mapped is undefined or a cons-list of param boxes
pub fn new_arguments(
  st: Agent,
  args: List(JsVal),
  mapped: m,
  callee: JsVal,
) -> #(JsVal, Agent) {
  let len = list.length(args)
  // wire-level check, a list is not a JsVal
  let mapped_boxes = case is_list(mapped) {
    True -> Some(unsafe.coerce(mapped))
    False -> None
  }
  let elements = tree_array.from_list(args)
  let realm = st.realm
  let symbol_props = case
    ordinary_own_property(
      st,
      realm.array.prototype,
      SymbolKey(types.symbol_iterator),
    )
  {
    Some(values_prop) -> [#(types.symbol_iterator, values_prop)]
    None -> []
  }
  let #(h, st) = {
    use seq <- rt_store.cell_new_with(st, 2)
    let length_prop =
      types.DataProperty(
        value: types.mk_int(len),
        writable: True,
        enumerable: False,
        configurable: True,
        seq: seq,
      )
    let callee_prop = case mapped_boxes {
      Some(_) ->
        types.DataProperty(
          value: callee,
          writable: True,
          enumerable: False,
          configurable: True,
          seq: seq + 1,
        )
      None -> {
        let thrower = Some(types.mk_object(realm.throw_type_error))
        AccessorProperty(
          get: thrower,
          set: thrower,
          enumerable: False,
          configurable: False,
          seq: seq + 1,
        )
      }
    }
    SObject(
      kind: ArgumentsObj(length: len, mapped: mapped_boxes),
      proto: realm.shared.object_proto,
      props: prop_map.from_list([
        #(names.length, length_prop),
        #(names.callee, callee_prop),
      ]),
      symbol_props:,
      elements: Dense(elements),
      extensible: integrity.True,
    )
  }
  #(types.mk_object(h), st)
}

// holes arrive as mk_hole() and stay; called by name from arc_rt_obj_ffi
pub fn new_array(st: Agent, elems: List(JsVal)) -> #(JsVal, Agent) {
  let len = list.length(elems)
  let elements = tree_array.from_list(elems)
  let #(h, st) =
    rt_store.cell_new(
      st,
      SObject(
        kind: ArrayObj(length: len),
        proto: st.realm.shared.array_proto,
        props: prop_map.new(),
        symbol_props: [],
        elements: Dense(elements),
        extensible: integrity.True,
      ),
    )
  #(types.mk_object(h), st)
}
