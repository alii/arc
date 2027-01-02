import arc/bytecode/key.{Index}
import arc/bytecode/names
import arc/rt/abstract_ops as rt_abstract_ops
import arc/rt/buffer
import arc/rt/builtins/common
import arc/rt/builtins/helpers
import arc/rt/builtins/iter_protocol
import arc/rt/builtins/realm_ops
import arc/rt/builtins/sorting
import arc/rt/builtins/uint8_codec
import arc/rt/call as rt_call
import arc/rt/elements.{Found, NotFound}
import arc/rt/gc as rt_gc
import arc/rt/iteration.{HeldBytes, HeldElements, when_observable}
import arc/rt/limits
import arc/rt/obj as rt_obj
import arc/rt/prop_map
import arc/rt/store as rt_store
import arc/rt/typed_array_bytes.{zeroed}
import arc/rt/typed_elements.{Joined, TooLong}
import arc/rt/types.{
  type Agent, type ArrayIterKind, type BufferStorage, type BuiltinPair,
  type Handle, type JsVal, type Realm, type TypedArrayKind,
  type TypedArrayNative, type TypedArrays, ArrayIterEntries, ArrayIterKeys,
  ArrayIterValues, ArrayIterator, ArrayObj, BigKind, Bytes, JFloat, JInt, JNan,
  JNegInf, JPosInf, KHandle, KNull, KUndef, NativeFn, NumKind, SObject,
  TypedArrayConstructor, TypedArrayFrom, TypedArrayGetBuffer,
  TypedArrayGetByteLength, TypedArrayGetByteOffset, TypedArrayGetLength,
  TypedArrayGetToStringTag, TypedArrayIntrinsicConstructor, TypedArrayN,
  TypedArrayObj, TypedArrayOf, TypedArrayPrototypeAt,
  TypedArrayPrototypeCopyWithin, TypedArrayPrototypeEntries,
  TypedArrayPrototypeEvery, TypedArrayPrototypeFill, TypedArrayPrototypeFilter,
  TypedArrayPrototypeFind, TypedArrayPrototypeFindIndex,
  TypedArrayPrototypeFindLast, TypedArrayPrototypeFindLastIndex,
  TypedArrayPrototypeForEach, TypedArrayPrototypeIncludes,
  TypedArrayPrototypeIndexOf, TypedArrayPrototypeJoin, TypedArrayPrototypeKeys,
  TypedArrayPrototypeLastIndexOf, TypedArrayPrototypeMap,
  TypedArrayPrototypeReduce, TypedArrayPrototypeReduceRight,
  TypedArrayPrototypeReverse, TypedArrayPrototypeSet, TypedArrayPrototypeSlice,
  TypedArrayPrototypeSome, TypedArrayPrototypeSort, TypedArrayPrototypeSubarray,
  TypedArrayPrototypeToLocaleString, TypedArrayPrototypeToReversed,
  TypedArrayPrototypeToSorted, TypedArrayPrototypeValues,
  TypedArrayPrototypeWith, TypedArrays, Uint8ArrayFromBase64, Uint8ArrayFromHex,
  Uint8ArrayPrototypeSetFromBase64, Uint8ArrayPrototypeSetFromHex,
  Uint8ArrayPrototypeToBase64, Uint8ArrayPrototypeToHex, Uint8Kind,
  all_typed_array_kinds, classify, mk_bool, mk_int, mk_object, mk_string,
  mk_undefined, typed_array_name,
}
import arc/rt/val as rt_val
import gleam/bit_array
import gleam/bool
import gleam/dict
import gleam/int
import gleam/list.{type ContinueOrStop, Continue, Stop}
import gleam/option.{type Option, None, Some}
import gleam/string

fn same_content_type(a: TypedArrayKind, b: TypedArrayKind) -> Bool {
  case a, b {
    NumKind(_), NumKind(_) -> True
    BigKind(_), BigKind(_) -> True
    NumKind(_), BigKind(_) | BigKind(_), NumKind(_) -> False
  }
}

pub fn init(
  st: Agent,
  object_proto: Handle,
  function_proto: Handle,
  array: BuiltinPair,
) -> #(#(BuiltinPair, TypedArrays), Agent) {
  let #(getters, st) =
    common.alloc_getters(st, function_proto, [
      #("buffer", TypedArrayN(TypedArrayGetBuffer)),
      #("byteLength", TypedArrayN(TypedArrayGetByteLength)),
      #("byteOffset", TypedArrayN(TypedArrayGetByteOffset)),
      #("length", TypedArrayN(TypedArrayGetLength)),
    ])
  // @@iterator is the same function object as values
  let #(values_h, st) =
    common.alloc_rooted_native_fn(
      st,
      function_proto,
      TypedArrayN(TypedArrayPrototypeValues),
      "values",
      0,
    )
  let #(values_prop, st) = rt_store.builtin_property(st, mk_object(values_h))
  // tostring is the same object as array.prototype.tostring
  let #(array_to_string, st) =
    rt_obj.get_prop(st, mk_object(array.prototype), names.to_string)
  let #(to_string_prop, st) = rt_store.builtin_property(st, array_to_string)
  let #(methods, st) =
    common.alloc_methods(st, function_proto, [
      #("at", TypedArrayN(TypedArrayPrototypeAt), 1),
      #("fill", TypedArrayN(TypedArrayPrototypeFill), 1),
      #("set", TypedArrayN(TypedArrayPrototypeSet), 1),
      #("subarray", TypedArrayN(TypedArrayPrototypeSubarray), 2),
      #("slice", TypedArrayN(TypedArrayPrototypeSlice), 2),
      #("join", TypedArrayN(TypedArrayPrototypeJoin), 1),
      #("indexOf", TypedArrayN(TypedArrayPrototypeIndexOf), 1),
      #("includes", TypedArrayN(TypedArrayPrototypeIncludes), 1),
      #("keys", TypedArrayN(TypedArrayPrototypeKeys), 0),
      #("entries", TypedArrayN(TypedArrayPrototypeEntries), 0),
      #("copyWithin", TypedArrayN(TypedArrayPrototypeCopyWithin), 2),
      #("every", TypedArrayN(TypedArrayPrototypeEvery), 1),
      #("some", TypedArrayN(TypedArrayPrototypeSome), 1),
      #("forEach", TypedArrayN(TypedArrayPrototypeForEach), 1),
      #("map", TypedArrayN(TypedArrayPrototypeMap), 1),
      #("filter", TypedArrayN(TypedArrayPrototypeFilter), 1),
      #("find", TypedArrayN(TypedArrayPrototypeFind), 1),
      #("findIndex", TypedArrayN(TypedArrayPrototypeFindIndex), 1),
      #("findLast", TypedArrayN(TypedArrayPrototypeFindLast), 1),
      #("findLastIndex", TypedArrayN(TypedArrayPrototypeFindLastIndex), 1),
      #("lastIndexOf", TypedArrayN(TypedArrayPrototypeLastIndexOf), 1),
      #("reduce", TypedArrayN(TypedArrayPrototypeReduce), 1),
      #("reduceRight", TypedArrayN(TypedArrayPrototypeReduceRight), 1),
      #("reverse", TypedArrayN(TypedArrayPrototypeReverse), 0),
      #("toReversed", TypedArrayN(TypedArrayPrototypeToReversed), 0),
      #("sort", TypedArrayN(TypedArrayPrototypeSort), 1),
      #("toSorted", TypedArrayN(TypedArrayPrototypeToSorted), 1),
      #("toLocaleString", TypedArrayN(TypedArrayPrototypeToLocaleString), 0),
      #("with", TypedArrayN(TypedArrayPrototypeWith), 2),
    ])
  let proto_props =
    list.flatten([
      getters,
      [#("values", values_prop), #("toString", to_string_prop)],
      methods,
    ])
  let #(statics, st) =
    common.alloc_methods(st, function_proto, [
      #("from", TypedArrayN(TypedArrayFrom), 1),
      #("of", TypedArrayN(TypedArrayOf), 0),
    ])
  let #(ta, st) =
    common.init_type(
      st,
      object_proto,
      function_proto,
      proto_props,
      fn(_proto) { TypedArrayN(TypedArrayIntrinsicConstructor) },
      "TypedArray",
      0,
      statics,
    )
  let #(iter_prop, st) = common.restamp(st, values_prop)
  let st =
    common.add_symbol_property(
      st,
      ta.prototype,
      names.symbol_iterator,
      iter_prop,
    )
  let #(tag_get, st) =
    common.alloc_rooted_native_fn(
      st,
      function_proto,
      TypedArrayN(TypedArrayGetToStringTag),
      "get [Symbol.toStringTag]",
      0,
    )
  let #(tag_prop, st) =
    common.accessor_property(st, get: mk_object(tag_get), set: None)
  let st =
    common.add_symbol_property(
      st,
      ta.prototype,
      names.symbol_to_string_tag,
      tag_prop,
    )
  let st = common.add_species_accessor(st, function_proto, ta.constructor)
  let #(by_kind, st) =
    list.fold(all_typed_array_kinds, #(dict.new(), st), fn(acc, kind) {
      let #(d, st) = acc
      let #(pair, st) = init_ctor(st, ta, function_proto, kind)
      #(dict.insert(d, kind, pair), st)
    })
  #(#(ta, TypedArrays(by_kind:)), st)
}

fn init_ctor(
  st: Agent,
  ta: BuiltinPair,
  function_proto: Handle,
  kind: TypedArrayKind,
) -> #(BuiltinPair, Agent) {
  let size = typed_array_bytes.elem_size(kind)
  let #(size_prop, st) = rt_store.frozen_property(st, mk_int(size))
  let #(size_prop2, st) = common.restamp(st, size_prop)
  let #(bt, st) =
    common.init_type(
      st,
      ta.prototype,
      ta.constructor,
      [#("BYTES_PER_ELEMENT", size_prop)],
      fn(_) { TypedArrayN(TypedArrayConstructor(kind:)) },
      typed_array_name(kind),
      3,
      [#("BYTES_PER_ELEMENT", size_prop2)],
    )
  // proposal-arraybuffer-base64 adds these to uint8array only, not %TypedArray%
  let st = case kind {
    NumKind(Uint8Kind) -> {
      let #(uint8_methods, st) =
        common.alloc_methods(st, function_proto, [
          #("toBase64", TypedArrayN(Uint8ArrayPrototypeToBase64), 0),
          #("toHex", TypedArrayN(Uint8ArrayPrototypeToHex), 0),
          #("setFromBase64", TypedArrayN(Uint8ArrayPrototypeSetFromBase64), 1),
          #("setFromHex", TypedArrayN(Uint8ArrayPrototypeSetFromHex), 1),
        ])
      let st = common.add_named_properties(st, bt.prototype, uint8_methods)
      let #(uint8_statics, st) =
        common.alloc_methods(st, function_proto, [
          #("fromBase64", TypedArrayN(Uint8ArrayFromBase64), 1),
          #("fromHex", TypedArrayN(Uint8ArrayFromHex), 1),
        ])
      common.add_named_properties(st, bt.constructor, uint8_statics)
    }
    _ -> st
  }
  #(bt, st)
}

pub fn dispatch(
  st: Agent,
  native: TypedArrayNative,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  case native {
    TypedArrayIntrinsicConstructor ->
      rt_val.throw_type_error(
        st,
        "Abstract class TypedArray not directly constructable",
      )
    TypedArrayConstructor(kind:) ->
      rt_val.throw_type_error(
        st,
        "Constructor " <> typed_array_name(kind) <> " requires 'new'",
      )
    TypedArrayGetBuffer
    | TypedArrayGetByteLength
    | TypedArrayGetByteOffset
    | TypedArrayGetLength -> getter(st, native, this)
    TypedArrayGetToStringTag -> get_to_string_tag(st, this)
    TypedArrayPrototypeAt -> proto_at(st, this, args)
    TypedArrayPrototypeFill -> proto_fill(st, this, args)
    TypedArrayPrototypeSet -> proto_set(st, this, args)
    TypedArrayPrototypeSubarray -> proto_subarray(st, this, args)
    TypedArrayPrototypeSlice -> proto_slice(st, this, args)
    TypedArrayPrototypeJoin -> proto_join(st, this, args)
    TypedArrayPrototypeIndexOf -> proto_index_of(st, this, args)
    TypedArrayPrototypeIncludes -> proto_includes(st, this, args)
    TypedArrayPrototypeKeys -> proto_iter(st, this, ArrayIterKeys)
    TypedArrayPrototypeValues -> proto_iter(st, this, ArrayIterValues)
    TypedArrayPrototypeEntries -> proto_iter(st, this, ArrayIterEntries)
    TypedArrayPrototypeCopyWithin -> proto_copy_within(st, this, args)
    TypedArrayPrototypeEvery -> proto_every_some(st, this, args, is_every: True)
    TypedArrayPrototypeSome -> proto_every_some(st, this, args, is_every: False)
    TypedArrayPrototypeForEach -> proto_for_each(st, this, args)
    TypedArrayPrototypeMap -> proto_map(st, this, args)
    TypedArrayPrototypeFilter -> proto_filter(st, this, args)
    TypedArrayPrototypeFind ->
      found_value(proto_find(st, this, args, ascending))
    TypedArrayPrototypeFindIndex ->
      found_index(proto_find(st, this, args, ascending))
    TypedArrayPrototypeFindLast ->
      found_value(proto_find(st, this, args, descending))
    TypedArrayPrototypeFindLastIndex ->
      found_index(proto_find(st, this, args, descending))
    TypedArrayPrototypeLastIndexOf -> proto_last_index_of(st, this, args)
    TypedArrayPrototypeReduce -> proto_reduce(st, this, args, ascending)
    TypedArrayPrototypeReduceRight -> proto_reduce(st, this, args, descending)
    TypedArrayPrototypeReverse -> proto_reverse(st, this)
    TypedArrayPrototypeToReversed -> proto_to_reversed(st, this)
    TypedArrayPrototypeSort -> proto_sort(st, this, args)
    TypedArrayPrototypeToSorted -> proto_to_sorted(st, this, args)
    TypedArrayPrototypeToLocaleString -> proto_to_locale_string(st, this, args)
    TypedArrayPrototypeWith -> proto_with(st, this, args)
    TypedArrayFrom -> from(st, this, args)
    TypedArrayOf -> of(st, this, args)
    Uint8ArrayPrototypeToBase64 -> uint8_codec.to_base64(st, this, args)
    Uint8ArrayPrototypeToHex -> uint8_codec.to_hex(st, this)
    Uint8ArrayPrototypeSetFromBase64 ->
      uint8_codec.set_from_base64(st, this, args)
    Uint8ArrayPrototypeSetFromHex -> uint8_codec.set_from_hex(st, this, args)
    Uint8ArrayFromBase64 -> uint8_codec.from_base64_static(st, args)
    Uint8ArrayFromHex -> uint8_codec.from_hex_static(st, args)
  }
}

pub fn dispatch_construct(
  st: Agent,
  native: TypedArrayNative,
  args: List(JsVal),
  new_target: JsVal,
) -> #(Handle, Agent) {
  case native {
    TypedArrayIntrinsicConstructor ->
      rt_val.throw_type_error(
        st,
        "Abstract class TypedArray not directly constructable",
      )
    TypedArrayConstructor(kind:) -> construct(st, kind, new_target, args)
    _ -> rt_val.throw_type_error(st, "not a constructor")
  }
}

// §23.2.4.2 typedarraycreate. an immutable buffer throws (write mode)
fn create(st: Agent, ctor: JsVal, len: Int) -> #(JsVal, Handle, Agent) {
  let #(obj, obj_h, st) = create_with_args(st, ctor, [mk_int(len)], Some(len))
  let immutable = case view_of(st, obj_h) {
    Some(view) -> buffer.is_immutable(st, view.buffer)
    None -> False
  }
  case immutable {
    True ->
      rt_val.throw_type_error(
        st,
        "Constructor returned a TypedArray backed by an immutable ArrayBuffer",
      )
    False -> #(obj, obj_h, st)
  }
}

// §23.2.4.2 typedarraycreatefromconstructor
fn create_with_args(
  st: Agent,
  ctor: JsVal,
  ctor_args: List(JsVal),
  min_len: Option(Int),
) -> #(JsVal, Handle, Agent) {
  let #(obj_h, st) = rt_call.construct(st, ctor, ctor_args, ctor)
  let obj = mk_object(obj_h)
  case view_of(st, obj_h) {
    Some(view) ->
      case view_witness_size(st, view) {
        Error(err) -> witness_type_error(st, err)
        Ok(_byte_size) -> {
          let l =
            buffer.typed_array_view_length(
              st,
              view.buffer,
              view.kind,
              view.byte_offset,
              view.length,
            )
          case min_len {
            Some(len) if l < len ->
              rt_val.throw_type_error(
                st,
                "Derived TypedArray constructor created an array which was too small",
              )
            _ -> #(obj, view.ta, st)
          }
        }
      }
    None -> witness_type_error(st, buffer.NotAView)
  }
}

// §23.2.2.1 from
fn from(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  use <- bool.lazy_guard(!rt_call.is_constructor(st, this), fn() {
    rt_val.throw_type_error(st, "%TypedArray%.from called on non-constructor")
  })
  let source = helpers.first_arg_or_undefined(args)
  let mapfn = helpers.arg_at(args, 1)
  let this_arg = helpers.arg_at(args, 2)
  let mapping = case classify(mapfn) {
    KUndef -> None
    _ -> {
      let call = rt_call.try_prepare_call(st, mapfn, this_arg)
      use <- bool.lazy_guard(option.is_some(call), fn() { call })
      rt_val.throw_type_error(st, "mapfn is not a function")
    }
  }
  use <- bool.lazy_guard(rt_val.is_nullish(source), fn() {
    rt_val.throw_type_error(st, "Cannot convert undefined or null to object")
  })
  case mapping, intrinsic_kind(st, this) {
    None, Some(kind) ->
      case from_whole(st, kind, default_proto_for(st, kind), source) {
        Some(#(fresh, st)) -> #(fresh.value, st)
        None -> from_each(st, this, source, None)
      }
    Some(call), Some(kind) -> from_mapped(st, kind, source, call)
    _, None -> from_each(st, this, source, mapping)
  }
}

/// for a constructor of this realm. Nobody sees the new array before it is done, so what
/// the callback gives is only converted each time and written at the end
fn from_mapped(
  st: Agent,
  kind: TypedArrayKind,
  source: JsVal,
  call: elements.Callback,
) -> #(JsVal, Agent) {
  case values_of(st, source) {
    #(Some(values), st) -> from_values(st, kind, values, call)
    #(None, st) -> from_indices(st, kind, source, call)
  }
}

/// all that iterating `source` gives, if it can be iterated. Called by name from
/// arc_interp_typed_each_ffi, as are the next ones
pub fn values_of(st: Agent, source: JsVal) -> #(Option(List(JsVal)), Agent) {
  case iterator_method(st, source) {
    #(Some(iter_fn), st) -> {
      let #(values, st) = iterated(st, source, iter_fn)
      #(Some(values), st)
    }
    #(None, st) -> #(None, st)
  }
}

pub fn from_values(
  st: Agent,
  kind: TypedArrayKind,
  values: List(JsVal),
  call: elements.Callback,
) -> #(JsVal, Agent) {
  let call = converting(call, kind)
  let watch = rt_gc.watch(st)
  let #(bytes, st) = mapped_values(st, kind, values, call, 0, [], <<>>, watch)
  same_type_holding(st, kind, bytes)
}

pub fn from_indices(
  st: Agent,
  kind: TypedArrayKind,
  source: JsVal,
  call: elements.Callback,
) -> #(JsVal, Agent) {
  let #(len, st) = rt_abstract_ops.length_of_array_like(st, source)
  use <- within_buffer_limit(st, len * typed_array_bytes.elem_size(kind))
  from_indices_on(st, kind, source, len, call, 0, <<>>)
}

/// with the numbers in `bytes` made already
pub fn from_indices_on(
  st: Agent,
  kind: TypedArrayKind,
  source: JsVal,
  len: Int,
  call: elements.Callback,
  idx: Int,
  bytes: BitArray,
) -> #(JsVal, Agent) {
  let call = converting(call, kind)
  let watch = rt_gc.watch(st)
  let #(bytes, st) =
    mapped_indices(st, kind, source, len, call, idx, bytes, watch)
  same_type_holding(st, kind, bytes)
}

fn mapped_values(
  st: Agent,
  kind: TypedArrayKind,
  values: List(JsVal),
  call: elements.Callback,
  idx: Int,
  acc: List(JsVal),
  bytes: BitArray,
  watch: rt_gc.Watch,
) -> #(BitArray, Agent) {
  case values {
    [] -> #(typed_elements.append_all(kind, bytes, list.reverse(acc)), st)
    [v, ..rest] -> {
      let #(mapped, st) = call(st, [v, mk_int(idx)])
      let #(watch, st) = rt_gc.between_calls(st, watch, held: [], count: 0)
      let idx = idx + 1
      let acc = [mapped, ..acc]
      let #(acc, bytes) = case idx % batch {
        0 -> #([], typed_elements.append_all(kind, bytes, list.reverse(acc)))
        _ -> #(acc, bytes)
      }
      mapped_values(st, kind, rest, call, idx, acc, bytes, watch)
    }
  }
}

fn mapped_indices(
  st: Agent,
  kind: TypedArrayKind,
  source: JsVal,
  len: Int,
  call: elements.Callback,
  idx: Int,
  bytes: BitArray,
  watch: rt_gc.Watch,
) -> #(BitArray, Agent) {
  use <- bool.guard(idx >= len, #(bytes, st))
  let end = int.min(idx + batch, len)
  let #(idx, acc, st) = elements.from_like(st, source, idx, end, call, [])
  // it stops at what takes code to read
  let #(idx, acc, st) = case idx == end {
    True -> #(idx, acc, st)
    False -> {
      let #(v, st) = rt_abstract_ops.get_index(st, source, idx)
      let #(mapped, st) = call(st, [v, mk_int(idx)])
      #(idx + 1, [mapped, ..acc], st)
    }
  }
  let bytes = typed_elements.append_all(kind, bytes, list.reverse(acc))
  let #(watch, st) = rt_gc.between_calls(st, watch, held: [], count: 0)
  mapped_indices(st, kind, source, len, call, idx, bytes, watch)
}

/// what an array of `kind` makes of a value, before it is cut to size. Called by name
/// from arc_rt_typed_elements_ffi and arc_interp_each_ffi
pub fn converted_value(
  st: Agent,
  kind: TypedArrayKind,
  v: JsVal,
) -> #(JsVal, Agent) {
  case kind {
    NumKind(_) -> {
      let #(n, st) = rt_val.to_number(st, v)
      #(types.mk_number(n), st)
    }
    BigKind(_) -> {
      let #(n, st) = rt_val.to_bigint(st, v)
      #(types.mk_bigint(n), st)
    }
  }
}

/// §7.3.10 getmethod of what iterates a value
fn iterator_method(st: Agent, source: JsVal) -> #(Option(JsVal), Agent) {
  let #(method, st) = rt_obj.get_prop(st, source, names.symbol_iterator)
  use <- bool.guard(rt_val.is_nullish(method), #(None, st))
  case rt_val.is_callable(st, method) {
    True -> #(Some(method), st)
    False ->
      rt_val.throw_type_error(
        st,
        rt_val.type_of(st, source) <> " is not iterable",
      )
  }
}

fn from_each(
  st: Agent,
  this: JsVal,
  source: JsVal,
  mapping: Option(elements.Callback),
) -> #(JsVal, Agent) {
  let #(iter_fn, st) = iterator_method(st, source)
  case iter_fn {
    Some(iter_fn) -> {
      let #(values, st) = iterated(st, source, iter_fn)
      let #(target, target_h, st) = create(st, this, list.length(values))
      let bulk = case mapping {
        None -> try_bulk_store(st, target_h, 0, values)
        Some(_) -> None
      }
      case bulk {
        Some(st) -> #(target, st)
        None -> {
          let watch = rt_gc.watch(st)
          fill_target(st, target, target_h, values, 0, mapping, watch)
        }
      }
    }
    None -> {
      let #(len, st) = rt_abstract_ops.length_of_array_like(st, source)
      let #(target, target_h, st) = create(st, this, len)
      let bulk = case mapping, classify(source) {
        None, KHandle(src_h) -> store_plain(st, target_h, 0, src_h, len)
        _, _ -> None
      }
      case bulk {
        Some(st) -> #(target, st)
        None ->
          fill_target_from_array_like(
            st,
            target,
            target_h,
            source,
            0,
            len,
            mapping,
            rt_gc.watch(st),
          )
      }
    }
  }
}

/// the kind that a constructor of this realm makes
pub fn intrinsic_kind(st: Agent, ctor: JsVal) -> Option(TypedArrayKind) {
  use h <- option.then(as_handle(ctor))
  case rt_store.cell_get(st, h) {
    SObject(
      kind: NativeFn(token: TypedArrayN(TypedArrayConstructor(kind:)), ..),
      ..,
    ) ->
      case typed_array_pair(st, kind).constructor == h {
        True -> Some(kind)
        False -> None
      }
    _ -> None
  }
}

fn as_handle(v: JsVal) -> Option(Handle) {
  case classify(v) {
    KHandle(h) -> Some(h)
    _ -> None
  }
}

/// a new one of all that iterating `source` gives, when neither the iterating
/// nor the conversions can be observed
fn from_whole(
  st: Agent,
  kind: TypedArrayKind,
  proto: Option(Handle),
  source: JsVal,
) -> Option(#(FreshTypedArray, Agent)) {
  use #(held, st) <- option.then(iteration.held(st, source))
  use bytes <- option.map(held_bytes(kind, held))
  alloc_holding(st, kind, proto, bytes)
}

fn held_bytes(kind: TypedArrayKind, held: iteration.Held) -> Option(BitArray) {
  case held {
    HeldElements(elements:, length:) ->
      typed_elements.encode_elements(kind, elements, length)
    HeldBytes(kind: from, bytes:) ->
      case same_content_type(from, kind) {
        True -> Some(typed_elements.converted(from, kind, bytes))
        False -> None
      }
  }
}

fn iterated(st: Agent, source: JsVal, iter_fn: JsVal) -> #(List(JsVal), Agent) {
  use <- when_observable(iteration.values(st, source), fn(st, values) {
    #(values, st)
  })
  let #(rec, st) = iter_protocol.get_iterator_from_method(st, source, iter_fn)
  iter_protocol.iterator_to_list(st, rec)
}

fn fill_target(
  st: Agent,
  target: JsVal,
  target_h: Handle,
  values: List(JsVal),
  k: Int,
  mapping: Option(elements.Callback),
  watch: rt_gc.Watch,
) -> #(JsVal, Agent) {
  case values {
    [] -> #(target, st)
    [v, ..rest] -> {
      let st = map_and_store(st, target, target_h, v, k, mapping)
      let #(watch, st) = rt_gc.between_calls(st, watch, held: [], count: 0)
      fill_target(st, target, target_h, rest, k + 1, mapping, watch)
    }
  }
}

fn fill_target_from_array_like(
  st: Agent,
  target: JsVal,
  target_h: Handle,
  source: JsVal,
  k: Int,
  len: Int,
  mapping: Option(elements.Callback),
  watch: rt_gc.Watch,
) -> #(JsVal, Agent) {
  case k >= len {
    True -> #(target, st)
    False -> {
      let #(v, st) = rt_obj.get_prop(st, source, Index(k))
      let st = map_and_store(st, target, target_h, v, k, mapping)
      let #(watch, st) = rt_gc.between_calls(st, watch, held: [], count: 0)
      fill_target_from_array_like(
        st,
        target,
        target_h,
        source,
        k + 1,
        len,
        mapping,
        watch,
      )
    }
  }
}

fn map_and_store(
  st: Agent,
  target: JsVal,
  target_h: Handle,
  v: JsVal,
  k: Int,
  mapping: Option(elements.Callback),
) -> Agent {
  let #(mapped, st) = case mapping {
    Some(call) -> call(st, [v, mk_int(k)])
    None -> #(v, st)
  }
  set_index(st, target_h, target, k, mapped)
}

// §23.2.2.2 of
fn of(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  use <- bool.lazy_guard(!rt_call.is_constructor(st, this), fn() {
    rt_val.throw_type_error(st, "%TypedArray%.of called on non-constructor")
  })
  let #(target, target_h, st) = create(st, this, list.length(args))
  case try_bulk_store(st, target_h, 0, args) {
    Some(st) -> #(target, st)
    None -> fill_target(st, target, target_h, args, 0, None, rt_gc.watch(st))
  }
}

// §23.2.5.1. the allocation order in each branch is observable
fn construct(
  st: Agent,
  kind: TypedArrayKind,
  new_target: JsVal,
  args: List(JsVal),
) -> #(Handle, Agent) {
  case args {
    [] -> {
      let #(proto, st) = proto_from_new_target(st, new_target, kind)
      fresh_handle(alloc_with_length(st, kind, proto, 0))
    }
    [first, ..rest] ->
      case classify(first) {
        KHandle(h) -> {
          let #(proto, st) = proto_from_new_target(st, new_target, kind)
          case rt_store.cell_get(st, h) {
            SObject(kind: types.ArrayBufferObj(..), ..) ->
              from_buffer(st, kind, proto, h, rest)
            SObject(
              kind: TypedArrayObj(
                buffer: src_buf,
                elem_kind: src_kind,
                byte_offset: src_off,
                length: src_len,
              ),
              ..,
            ) ->
              from_typed_array(
                st,
                kind,
                proto,
                src_buf,
                src_kind,
                src_off,
                buffer.typed_array_view_length(
                  st,
                  src_buf,
                  src_kind,
                  src_off,
                  src_len,
                ),
              )
            _ -> from_object(st, kind, proto, first, h)
          }
        }
        _ -> {
          let #(len, st) = to_index(st, first)
          let #(proto, st) = proto_from_new_target(st, new_target, kind)
          fresh_handle(alloc_with_length(st, kind, proto, len))
        }
      }
  }
}

type FreshTypedArray {
  FreshTypedArray(value: JsVal, ta: Handle, buffer: Handle)
}

fn fresh_handle(r: #(FreshTypedArray, Agent)) -> #(Handle, Agent) {
  let #(fresh, st) = r
  #(fresh.ta, st)
}

// §23.2.5.1.1 allocatetypedarray
fn within_buffer_limit(st: Agent, byte_len: Int, then: fn() -> a) -> a {
  use <- bool.lazy_guard(byte_len > limits.max_buffer_byte_length, fn() {
    rt_val.throw_range_error(st, "Invalid typed array length")
  })
  then()
}

fn alloc_with_length(
  st: Agent,
  kind: TypedArrayKind,
  proto: Option(Handle),
  len: Int,
) -> #(FreshTypedArray, Agent) {
  let byte_len = len * typed_array_bytes.elem_size(kind)
  use <- within_buffer_limit(st, byte_len)
  alloc_fresh_typed_array(
    st,
    kind,
    proto,
    buffer.zeroed_storage(byte_len, None),
    len,
  )
}

/// whose elements are all of `bytes`
fn alloc_holding(
  st: Agent,
  kind: TypedArrayKind,
  proto: Option(Handle),
  bytes: BitArray,
) -> #(FreshTypedArray, Agent) {
  let byte_len = bit_array.byte_size(bytes)
  use <- within_buffer_limit(st, byte_len)
  let storage = Bytes(bytes: buffer.kept(bytes), max_byte_length: None)
  let len = byte_len / typed_array_bytes.elem_size(kind)
  alloc_fresh_typed_array(st, kind, proto, storage, len)
}

fn alloc_fresh_typed_array(
  st: Agent,
  kind: TypedArrayKind,
  proto: Option(Handle),
  storage: BufferStorage,
  len: Int,
) -> #(FreshTypedArray, Agent) {
  let #(buf, st) = realm_ops.alloc_array_buffer(st, storage)
  let #(ta, st) =
    realm_ops.alloc_instance(
      st,
      TypedArrayObj(
        buffer: buf,
        elem_kind: kind,
        byte_offset: 0,
        length: Some(len),
      ),
      proto,
    )
  #(FreshTypedArray(value: mk_object(ta), ta:, buffer: buf), st)
}

// §23.2.5.1.3 initializetypedarrayfromarraybuffer
fn from_buffer(
  st: Agent,
  kind: TypedArrayKind,
  proto: Option(Handle),
  buf_h: Handle,
  rest: List(JsVal),
) -> #(Handle, Agent) {
  let size = typed_array_bytes.elem_size(kind)
  let #(offset_arg, len_arg) = helpers.two_args_or_undefined(rest)
  let #(offset, st) = to_index(st, offset_arg)
  use <- bool.lazy_guard(offset % size != 0, fn() {
    rt_val.throw_range_error(
      st,
      "start offset of "
        <> typed_array_name(kind)
        <> " should be a multiple of "
        <> int.to_string(size),
    )
  })
  let #(new_len, st) = case classify(len_arg) {
    KUndef -> #(None, st)
    _ -> {
      let #(l, st) = to_index(st, len_arg)
      #(Some(l), st)
    }
  }
  // detached check after the observable conversions
  case buffer.is_detached(st, buf_h) {
    True ->
      rt_val.throw_type_error(
        st,
        "Cannot perform Construct on a detached ArrayBuffer",
      )
    False -> {
      let buf_len = buffer.live_byte_size(st, buf_h)
      let range_err = fn(msg) { rt_val.throw_range_error(st, msg) }
      let resizable =
        buffer.storage(st, buf_h)
        |> option.then(buffer.storage_max_byte_length)
        |> option.is_some
      case new_len {
        None if resizable ->
          case offset > buf_len {
            True -> range_err("Invalid typed array offset")
            False -> alloc_view(st, kind, proto, buf_h, offset, None)
          }
        None ->
          case buf_len % size != 0 {
            True ->
              range_err(
                "byte length of "
                <> typed_array_name(kind)
                <> " should be a multiple of "
                <> int.to_string(size),
              )
            False ->
              case buf_len - offset < 0 {
                True -> range_err("Invalid typed array length")
                False ->
                  alloc_view(
                    st,
                    kind,
                    proto,
                    buf_h,
                    offset,
                    Some({ buf_len - offset } / size),
                  )
              }
          }
        Some(l) ->
          case offset + l * size > buf_len {
            True -> range_err("Invalid typed array length")
            False -> alloc_view(st, kind, proto, buf_h, offset, Some(l))
          }
      }
    }
  }
}

fn alloc_view(
  st: Agent,
  kind: TypedArrayKind,
  proto: Option(Handle),
  buf_h: Handle,
  byte_offset: Int,
  len: Option(Int),
) -> #(Handle, Agent) {
  realm_ops.alloc_instance(
    st,
    TypedArrayObj(buffer: buf_h, elem_kind: kind, byte_offset:, length: len),
    proto,
  )
}

// §23.2.5.1.2 initializetypedarrayfromtypedarray
fn from_typed_array(
  st: Agent,
  kind: TypedArrayKind,
  proto: Option(Handle),
  src_buf: Handle,
  src_kind: TypedArrayKind,
  src_off: Int,
  src_len: Int,
) -> #(Handle, Agent) {
  use <- bool.lazy_guard(!same_content_type(kind, src_kind), fn() {
    rt_val.throw_type_error(
      st,
      "Cannot initialize "
        <> typed_array_name(kind)
        <> " from "
        <> typed_array_name(src_kind),
    )
  })
  case buffer.is_detached(st, src_buf) {
    True ->
      rt_val.throw_type_error(
        st,
        "Cannot perform Construct on a detached ArrayBuffer",
      )
    False -> {
      let size = typed_array_bytes.elem_size(kind)
      let byte_len = src_len * size
      use <- bool.lazy_guard(byte_len > limits.max_buffer_byte_length, fn() {
        rt_val.throw_range_error(st, "Invalid typed array length")
      })
      let src_size = typed_array_bytes.elem_size(src_kind)
      use <- bool.lazy_guard(
        src_off + src_len * src_size > buffer.live_byte_size(st, src_buf),
        fn() {
          rt_val.throw_type_error(
            st,
            "Cannot perform Construct on an out-of-bounds TypedArray",
          )
        },
      )
      // bounds are proved above, so crash rather than zero-fill
      let assert Some(bytes) =
        buffer.read_region(st, src_buf, src_off, src_len * src_size)
      let #(fresh, st) =
        typed_elements.converted(src_kind, kind, bytes)
        |> alloc_holding(st, kind, proto, _)
      #(fresh.ta, st)
    }
  }
}

// §23.2.5.1.4/.5 from list or array-like
fn from_object(
  st: Agent,
  kind: TypedArrayKind,
  proto: Option(Handle),
  obj_val: JsVal,
  obj_h: Handle,
) -> #(Handle, Agent) {
  case from_whole(st, kind, proto, obj_val) {
    Some(#(fresh, st)) -> #(fresh.ta, st)
    None -> from_object_each(st, kind, proto, obj_val, obj_h)
  }
}

fn from_object_each(
  st: Agent,
  kind: TypedArrayKind,
  proto: Option(Handle),
  obj_val: JsVal,
  obj_h: Handle,
) -> #(Handle, Agent) {
  let #(iter_fn, st) = iterator_method(st, obj_val)
  case iter_fn {
    Some(iter_fn) -> {
      let #(values, st) = iterated(st, obj_val, iter_fn)
      let #(fresh, st) = alloc_with_length(st, kind, proto, list.length(values))
      case try_bulk_store(st, fresh.ta, 0, values) {
        Some(st) -> #(fresh.ta, st)
        None -> #(fresh.ta, store_list(st, fresh, values, 0))
      }
    }
    None -> {
      let #(len, st) = rt_abstract_ops.length_of_array_like(st, obj_val)
      let #(fresh, st) = alloc_with_length(st, kind, proto, len)
      case store_plain(st, fresh.ta, 0, obj_h, len) {
        Some(st) -> #(fresh.ta, st)
        None -> #(fresh.ta, store_array_like(st, fresh, obj_val, 0, len))
      }
    }
  }
}

fn store_list(
  st: Agent,
  fresh: FreshTypedArray,
  values: List(JsVal),
  idx: Int,
) -> Agent {
  case values {
    [] -> st
    [v, ..rest] -> {
      let st = set_index(st, fresh.ta, fresh.value, idx, v)
      store_list(st, fresh, rest, idx + 1)
    }
  }
}

fn store_array_like(
  st: Agent,
  fresh: FreshTypedArray,
  obj_val: JsVal,
  k: Int,
  len: Int,
) -> Agent {
  case k >= len {
    True -> st
    False -> {
      let #(v, st) = rt_obj.get_prop(st, obj_val, Index(k))
      let st = set_index(st, fresh.ta, fresh.value, k, v)
      store_array_like(st, fresh, obj_val, k + 1, len)
    }
  }
}

// §7.1.22 toindex
fn to_index(st: Agent, val: JsVal) -> #(Int, Agent) {
  rt_val.to_index(st, val, "Invalid typed array length")
}

type IntOrInf {
  FiniteInteger(Int)
  PositiveInfinity
  NegativeInfinity
}

fn to_int_or_inf(st: Agent, val: JsVal) -> #(IntOrInf, Agent) {
  let #(n, st) = rt_val.to_number(st, val)
  let i = case n {
    JNan -> FiniteInteger(0)
    JInt(i) -> FiniteInteger(i)
    JFloat(f) -> FiniteInteger(rt_val.float_to_int(f))
    JPosInf -> PositiveInfinity
    JNegInf -> NegativeInfinity
  }
  #(i, st)
}

fn relative_index(i: IntOrInf, length: Int) -> Int {
  case i {
    PositiveInfinity -> length
    NegativeInfinity -> 0
    FiniteInteger(n) ->
      case n < 0 {
        True -> int.max(length + n, 0)
        False -> int.min(n, length)
      }
  }
}

// declared fields; length None = length-tracking view
type TypedArrayView {
  TypedArrayView(
    ta: Handle,
    buffer: Handle,
    kind: TypedArrayKind,
    byte_offset: Int,
    length: Option(Int),
  )
}

// length is a snapshot, ta is live; element reads go through ta
type TypedArrayWitness {
  TypedArrayWitness(
    ta: Handle,
    buffer: Handle,
    kind: TypedArrayKind,
    byte_offset: Int,
    length: Int,
  )
}

fn view_of_value(st: Agent, v: JsVal) -> Option(TypedArrayView) {
  case classify(v) {
    KHandle(h) -> view_of(st, h)
    _ -> None
  }
}

fn view_of(st: Agent, ta: Handle) -> Option(TypedArrayView) {
  case rt_store.cell_get(st, ta) {
    SObject(kind: TypedArrayObj(buffer:, elem_kind:, byte_offset:, length:), ..) ->
      Some(TypedArrayView(ta:, buffer:, kind: elem_kind, byte_offset:, length:))
    _ -> None
  }
}

// bulk store when no value runs user code; None = use per-element path
fn try_bulk_store(
  st: Agent,
  typed_array_h: Handle,
  start: Int,
  values: List(JsVal),
) -> Option(Agent) {
  use view <- option.then(view_of(st, typed_array_h))
  use region <- option.map(typed_elements.encode(view.kind, values))
  store_elements(st, view, start, region)
}

// the elements that are in `region`, from index `start` on. Those past the end
// are dropped
fn store_elements(
  st: Agent,
  view: TypedArrayView,
  start: Int,
  region: BitArray,
) -> Agent {
  let TypedArrayView(buffer: buf, kind:, byte_offset:, length:, ..) = view
  case buffer.is_detached(st, buf) {
    True -> st
    False -> {
      let size = typed_array_bytes.elem_size(kind)
      let byte_size = buffer.live_byte_size(st, buf)
      let len = case length {
        Some(n) -> n
        None -> int.max(0, { byte_size - byte_offset } / size)
      }
      use <- bool.guard(byte_offset + len * size > byte_size, st)
      let count = int.clamp(len - start, 0, bit_array.byte_size(region) / size)
      use <- bool.guard(count <= 0, st)
      let region = case count * size == bit_array.byte_size(region) {
        True -> region
        False -> {
          let assert Ok(region) = bit_array.slice(region, 0, count * size)
          region
        }
      }
      let off = byte_offset + start * size
      buffer.write_region_clamped(st, buf, off, region)
    }
  }
}

fn require_typed_array(st: Agent, this: JsVal) -> TypedArrayWitness {
  case view_of_value(st, this) {
    Some(TypedArrayView(ta:, buffer: buf, kind:, byte_offset:, length:)) ->
      TypedArrayWitness(
        ta:,
        buffer: buf,
        kind:,
        byte_offset:,
        length: buffer.typed_array_view_length(
          st,
          buf,
          kind,
          byte_offset,
          length,
        ),
      )
    None -> throw_incompatible(st)
  }
}

// §23.2.4.4 validatetypedarray
fn validate_typed_array(st: Agent, this: JsVal) -> TypedArrayWitness {
  case view_of_value(st, this) {
    Some(TypedArrayView(ta:, buffer: buf, kind:, byte_offset:, length:)) -> {
      let length =
        buffer.typed_array_length_or_throw(st, buf, kind, byte_offset, length)
      TypedArrayWitness(ta:, buffer: buf, kind:, byte_offset:, length:)
    }
    None -> throw_incompatible(st)
  }
}

/// whether making another array like `this` runs none of the program's code
@external(erlang, "arc_rt_typed_calls_ffi", "is_usual")
fn is_usual(st: Agent, this: JsVal, kind: TypedArrayKind) -> Bool

// immutable buffer write check runs before argument coercion (observable)
fn require_mutable(st: Agent, buf: Handle) -> Nil {
  case buffer.is_immutable(st, buf) {
    True ->
      rt_val.throw_type_error(
        st,
        "Cannot modify a TypedArray backed by an immutable ArrayBuffer",
      )
    False -> Nil
  }
}

fn getter(st: Agent, getter: TypedArrayNative, this: JsVal) -> #(JsVal, Agent) {
  case plain_getter(st, getter, this) {
    Some(value) -> #(value, st)
    None -> throw_incompatible(st)
  }
}

/// what these getters give on a real typed array, where they can't throw
pub fn plain_getter(
  st: Agent,
  getter: TypedArrayNative,
  this: JsVal,
) -> Option(JsVal) {
  use TypedArrayView(buffer: buf, kind:, byte_offset:, length:, ..) <- option.map(
    view_of_value(st, this),
  )
  case getter {
    TypedArrayGetBuffer -> mk_object(buf)
    _ -> {
      let view =
        buffer.View(buffer: buf, elem_kind: kind, byte_offset:, length:)
      buffer.live_view(st, view)
      |> option.map(fn(bounds) {
        case buffer.view_in_bounds(bounds), getter {
          False, _ -> mk_int(0)
          True, TypedArrayGetByteOffset -> mk_int(byte_offset)
          True, TypedArrayGetByteLength ->
            mk_int(buffer.view_len(bounds) * typed_array_bytes.elem_size(kind))
          True, _ -> mk_int(buffer.view_len(bounds))
        }
      })
      |> option.unwrap(mk_int(0))
    }
  }
}

// §23.2.3.38 undefined for foreign receivers, no throw
fn get_to_string_tag(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  case view_of_value(st, this) {
    Some(view) -> #(mk_string(typed_array_name(view.kind)), st)
    None -> #(mk_undefined(), st)
  }
}

// §23.2.3.1 at
fn proto_at(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  let view = validate_typed_array(st, this)
  let TypedArrayWitness(buffer: buf, kind:, byte_offset: off, length: len, ..) =
    view
  let #(rel, st) = to_int_or_inf(st, helpers.first_arg_or_undefined(args))
  let k = case rel {
    FiniteInteger(n) ->
      case n < 0 {
        True -> len + n
        False -> n
      }
    PositiveInfinity -> len
    NegativeInfinity -> -1
  }
  let v =
    buffer.typed_array_element(st, buf, kind, off, len, k)
    |> option.unwrap(mk_undefined())
  #(v, st)
}

// what these do when nobody can tell how, None for the general way

@external(erlang, "arc_rt_typed_regions_ffi", "fill")
fn plain_fill(st: Agent, this: JsVal, args: List(JsVal)) -> Option(Agent)

@external(erlang, "arc_rt_typed_regions_ffi", "copy_within")
fn plain_copy_within(st: Agent, this: JsVal, args: List(JsVal)) -> Option(Agent)

@external(erlang, "arc_rt_typed_regions_ffi", "set")
fn plain_set(st: Agent, this: JsVal, args: List(JsVal)) -> Option(Agent)

@external(erlang, "arc_rt_typed_regions_ffi", "subarray")
fn plain_subarray(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> Option(#(types.ObjKind, Option(Handle)))

@external(erlang, "arc_rt_typed_regions_ffi", "slice")
fn plain_slice(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> Option(#(TypedArrayKind, Option(Handle), BitArray))

// §23.2.3.8 fill
fn proto_fill(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  case plain_fill(st, this, args) {
    Some(st) -> #(this, st)
    None -> general_fill(st, this, args)
  }
}

fn general_fill(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  let view = validate_typed_array(st, this)
  let TypedArrayWitness(buffer: buf, kind:, byte_offset: off, length: len, ..) =
    view
  require_mutable(st, buf)
  let value_arg = helpers.first_arg_or_undefined(args)
  let start_arg = helpers.arg_at(args, 1)
  let end_arg = helpers.arg_at(args, 2)
  let #(converted, st) = convert_for_kind(st, kind, value_arg)
  let #(s, st) = to_int_or_inf(st, start_arg)
  let #(e, st) = case classify(end_arg) {
    KUndef -> #(PositiveInfinity, st)
    _ -> to_int_or_inf(st, end_arg)
  }
  let start = relative_index(s, len)
  let end = relative_index(e, len)
  // revalidate after the observable coercions
  let byte_size = witness_size(st, this)
  let size = typed_array_bytes.elem_size(kind)
  let avail = int.max(0, { byte_size - off } / size)
  let start = int.min(start, avail)
  let end = int.min(end, avail)
  let elem = buffer.typed_array_encode_value(zeroed(size), 0, converted)
  let region = typed_array_bytes.repeated(elem, end - start)
  #(this, buffer.write_region_clamped(st, buf, off + start * size, region))
}

fn convert_for_kind(
  st: Agent,
  kind: TypedArrayKind,
  val: JsVal,
) -> #(buffer.TypedElement, Agent) {
  case kind {
    NumKind(k) -> {
      let #(n, st) = rt_val.to_number(st, val)
      #(buffer.NumberElement(k, n), st)
    }
    BigKind(k) -> {
      let #(n, st) = rt_val.to_bigint(st, val)
      #(buffer.BigIntElement(k, n), st)
    }
  }
}

// §23.2.3.26 set
fn proto_set(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  case plain_set(st, this, args) {
    Some(st) -> #(mk_undefined(), st)
    None -> general_set(st, this, args)
  }
}

fn general_set(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  let view = require_typed_array(st, this)
  require_mutable(st, view.buffer)
  let src = helpers.first_arg_or_undefined(args)
  let #(off_i, st) = to_int_or_inf(st, helpers.arg_at(args, 1))
  let offset = case off_i {
    FiniteInteger(n) -> n
    PositiveInfinity -> limits.max_safe_integer
    NegativeInfinity -> -1
  }
  use <- bool.lazy_guard(offset < 0, fn() {
    rt_val.throw_range_error(st, "offset is out of bounds")
  })
  let dst_size = witness_size(st, this)
  let len = live_length(st, this)
  case classify(src) {
    KHandle(src_h) ->
      case view_of(st, src_h) {
        Some(src_view) -> {
          let TypedArrayView(
            buffer: src_buf,
            kind: src_kind,
            byte_offset: src_off,
            length: src_len,
            ..,
          ) = src_view
          case view_witness_size(st, src_view) {
            Error(err) -> witness_type_error(st, err)
            Ok(_src_size) ->
              set_from_typed_array(
                st,
                view,
                dst_size,
                offset,
                len,
                src_buf,
                src_kind,
                src_off,
                buffer.typed_array_live_count(
                  st,
                  src_buf,
                  src_kind,
                  src_off,
                  src_len,
                ),
              )
          }
        }
        None -> set_from_array_like(st, view, offset, len, src)
      }
    KUndef | KNull ->
      rt_val.throw_type_error(
        st,
        "Cannot convert " <> rt_val.nullish_label(src) <> " to object",
      )
    _ -> {
      let #(src_h, st) = rt_val.to_object(st, src)
      set_from_array_like(st, view, offset, len, mk_object(src_h))
    }
  }
}

fn witness_size(st: Agent, this: JsVal) -> Int {
  case try_witness_size(st, this) {
    Error(err) -> witness_type_error(st, err)
    Ok(byte_size) -> byte_size
  }
}

fn set_from_typed_array(
  st: Agent,
  view: TypedArrayWitness,
  dst_size: Int,
  offset: Int,
  len: Int,
  src_buf: Handle,
  src_kind: TypedArrayKind,
  src_off: Int,
  src_len: Int,
) -> #(JsVal, Agent) {
  let TypedArrayWitness(buffer: dst_buf, kind:, byte_offset: dst_off, ..) = view
  use <- bool.lazy_guard(buffer.is_detached(st, src_buf), fn() {
    rt_val.throw_type_error(
      st,
      "Cannot perform set from a detached ArrayBuffer",
    )
  })
  use <- bool.lazy_guard(!same_content_type(kind, src_kind), fn() {
    rt_val.throw_type_error(st, "Cannot mix BigInt and other types")
  })
  use <- bool.lazy_guard(src_len + offset > len, fn() {
    rt_val.throw_range_error(st, "offset is out of bounds")
  })
  let size = typed_array_bytes.elem_size(kind)
  let src_bytes = src_len * typed_array_bytes.elem_size(src_kind)
  let region =
    copy_region(st, src_buf, src_off, src_bytes)
    |> typed_elements.converted(src_kind, kind, _)
  let start = dst_off + offset * size
  let avail = { int.clamp(dst_size - start, 0, src_len * size) / size } * size
  let region = case avail == src_len * size {
    True -> region
    False -> {
      let assert Ok(region) = bit_array.slice(region, 0, avail)
      region
    }
  }
  #(mk_undefined(), buffer.write_region_clamped(st, dst_buf, start, region))
}

fn set_from_array_like(
  st: Agent,
  view: TypedArrayWitness,
  offset: Int,
  len: Int,
  src: JsVal,
) -> #(JsVal, Agent) {
  let #(src_len, st) = rt_abstract_ops.length_of_array_like(st, src)
  use <- bool.lazy_guard(src_len + offset > len, fn() {
    rt_val.throw_range_error(st, "offset is out of bounds")
  })
  let bulk = case classify(src) {
    KHandle(src_h) -> store_plain(st, view.ta, offset, src_h, src_len)
    _ -> None
  }
  case bulk {
    Some(st) -> #(mk_undefined(), st)
    None -> #(
      mk_undefined(),
      set_from_array_like_loop(st, view, offset, src, 0, src_len),
    )
  }
}

// try_bulk_store for the first len elements of an array-like
fn store_plain(
  st: Agent,
  typed_array_h: Handle,
  start: Int,
  src: Handle,
  len: Int,
) -> Option(Agent) {
  use view <- option.then(view_of(st, typed_array_h))
  use region <- option.map(plain_bytes(st, view.kind, src, len))
  store_elements(st, view, start, region)
}

// own data elements 0..len-1 converted without user code, else none
fn plain_bytes(
  st: Agent,
  kind: TypedArrayKind,
  h: Handle,
  len: Int,
) -> Option(BitArray) {
  let whole = case rt_store.cell_get(st, h) {
    SObject(kind: ArrayObj(_), props:, elements:, ..) ->
      case prop_map.is_empty(props) {
        True -> typed_elements.encode_elements(kind, elements, len)
        False -> None
      }
    _ -> None
  }
  use <- option.lazy_or(whole)
  buffer.plain_indexed_values(st, h, len)
  |> option.then(typed_elements.encode(kind, _))
}

fn set_from_array_like_loop(
  st: Agent,
  view: TypedArrayWitness,
  offset: Int,
  src: JsVal,
  k: Int,
  src_len: Int,
) -> Agent {
  case k >= src_len {
    True -> st
    False -> {
      let #(v, st) = rt_obj.get_prop(st, src, Index(k))
      let st = set_index(st, view.ta, mk_object(view.ta), offset + k, v)
      set_from_array_like_loop(st, view, offset, src, k + 1, src_len)
    }
  }
}

// §23.2.3.30 subarray shares the buffer and works when detached
fn proto_subarray(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  use <- option.lazy_unwrap({
    use #(view, proto) <- option.map(plain_subarray(st, this, args))
    let #(h, st) = realm_ops.alloc_instance(st, view, proto)
    #(mk_object(h), st)
  })
  case view_of_value(st, this) {
    Some(view) -> subarray_of_view(st, this, args, view)
    None -> throw_incompatible(st)
  }
}

fn throw_incompatible(st: Agent) -> a {
  rt_val.throw_type_error(
    st,
    "Method %TypedArray%.prototype called on incompatible receiver",
  )
}

fn subarray_of_view(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
  view: TypedArrayView,
) -> #(JsVal, Agent) {
  let TypedArrayView(buffer: buf, kind:, byte_offset: off, length: declared, ..) =
    view
  let b_arg = helpers.first_arg_or_undefined(args)
  let e_arg = helpers.arg_at(args, 1)
  // length snapshotted before observable start/end coercions
  let src_length = buffer.typed_array_live_count(st, buf, kind, off, declared)
  let #(b, st) = case classify(b_arg) {
    KUndef -> #(FiniteInteger(0), st)
    _ -> to_int_or_inf(st, b_arg)
  }
  let begin = relative_index(b, src_length)
  let size = typed_array_bytes.elem_size(kind)
  let new_off = off + begin * size
  // tracking source with end undefined gives a tracking result
  let #(ctor_args, st) = case declared, classify(e_arg) {
    None, KUndef -> #([mk_object(buf), mk_int(new_off)], st)
    _, _ -> {
      let #(e, st) = case classify(e_arg) {
        KUndef -> #(FiniteInteger(src_length), st)
        _ -> to_int_or_inf(st, e_arg)
      }
      let end = relative_index(e, src_length)
      let new_len = int.max(end - begin, 0)
      #([mk_object(buf), mk_int(new_off), mk_int(new_len)], st)
    }
  }
  let #(maybe_ctor, st) = species_ctor_for(st, this, kind)
  case maybe_ctor {
    None -> {
      let proto = default_proto_for(st, kind)
      let #(h, st) = from_buffer(st, kind, proto, buf, list.drop(ctor_args, 1))
      #(mk_object(h), st)
    }
    Some(ctor) -> {
      let #(obj, obj_h, st) = create_with_args(st, ctor, ctor_args, None)
      let #(obj, _) = check_content_type(st, obj, obj_h, kind)
      #(obj, st)
    }
  }
}

// §23.2.3.27 slice copies into a fresh buffer
fn proto_slice(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  case plain_slice(st, this, args) {
    Some(#(kind, proto, bytes)) -> {
      let #(fresh, st) = alloc_holding(st, kind, proto, bytes)
      #(fresh.value, st)
    }
    None -> general_slice(st, this, args)
  }
}

fn general_slice(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  let view = validate_typed_array(st, this)
  let TypedArrayWitness(buffer: buf, kind:, byte_offset: off, length: len, ..) =
    view
  let s_arg = helpers.first_arg_or_undefined(args)
  let e_arg = helpers.arg_at(args, 1)
  let #(s, st) = case classify(s_arg) {
    KUndef -> #(FiniteInteger(0), st)
    _ -> to_int_or_inf(st, s_arg)
  }
  let #(e, st) = case classify(e_arg) {
    KUndef -> #(PositiveInfinity, st)
    _ -> to_int_or_inf(st, e_arg)
  }
  let start = relative_index(s, len)
  let end = relative_index(e, len)
  let count = int.max(end - start, 0)
  let #(#(target, target_h), st) = species_create(st, this, kind, count)
  use <- bool.guard(count == 0, #(target, st))
  // revalidate the source because the species ctor may have detached or shrunk it
  let _source_size = witness_size(st, this)
  case view_of_value(st, target) {
    Some(TypedArrayView(
      buffer: target_buf,
      kind: target_kind,
      byte_offset: target_off,
      ..,
    )) ->
      case target_kind == kind {
        True -> {
          let size = typed_array_bytes.elem_size(kind)
          // copy only whole live source elements
          let copy_elems = int.clamp(live_length(st, this) - start, 0, count)
          let src_byte = off + start * size
          case buffer.is_detached(st, target_buf) {
            True -> #(target, st)
            False -> {
              let avail =
                int.clamp(
                  buffer.live_byte_size(st, target_buf) - target_off,
                  0,
                  copy_elems * size,
                )
              // when the buffers overlap, ascending byte order is observable
              let region = case target_buf == buf {
                True -> seq_copy_region(st, buf, src_byte, target_off, avail)
                False -> copy_region(st, buf, src_byte, avail)
              }
              #(
                target,
                buffer.write_region_clamped(st, target_buf, target_off, region),
              )
            }
          }
        }
        False -> {
          let size = typed_array_bytes.elem_size(kind)
          let copied = int.clamp(live_length(st, this) - start, 0, count)
          let elements = copy_region(st, buf, off + start * size, copied * size)
          #(target, store_converted(st, target_h, kind, elements))
        }
      }
    None -> #(target, st)
  }
}

// elements of another kind written from index 0 on
fn store_converted(
  st: Agent,
  target: Handle,
  from: TypedArrayKind,
  elements: BitArray,
) -> Agent {
  let stored = {
    use view <- option.map(view_of(st, target))
    typed_elements.converted(from, view.kind, elements)
    |> store_elements(st, view, 0, _)
  }
  option.unwrap(stored, st)
}

// copies bytes in ascending order within one buffer, so an overlap repeats leading bytes
fn seq_copy_region(
  st: Agent,
  buf: Handle,
  src: Int,
  dst: Int,
  n: Int,
) -> BitArray {
  case dst > src && dst < src + n {
    False -> buffer.read_region_clamped(st, buf, src, n)
    True ->
      repeat_to(buffer.read_region_clamped(st, buf, src, dst - src), n, <<>>)
  }
}

fn repeat_to(pattern: BitArray, n: Int, acc: BitArray) -> BitArray {
  use <- bool.guard(bit_array.byte_size(pattern) == 0, acc)
  case bit_array.byte_size(acc) >= n {
    True -> {
      let assert Ok(bytes) = bit_array.slice(acc, 0, n)
      bytes
    }
    False -> repeat_to(pattern, n, bit_array.concat([acc, pattern]))
  }
}

// bytes past the live buffer read as zero
fn copy_region(
  st: Agent,
  buf: Handle,
  byte_off: Int,
  byte_len: Int,
) -> BitArray {
  let bytes = buffer.read_region_clamped(st, buf, byte_off, byte_len)
  let got = bit_array.byte_size(bytes)
  case got == byte_len {
    True -> bytes
    False -> bit_array.concat([bytes, zeroed(byte_len - got)])
  }
}

fn proto_join(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  let view = validate_typed_array(st, this)
  let sep_arg = helpers.first_arg_or_undefined(args)
  let #(sep, st) = case classify(sep_arg) {
    KUndef -> #(mk_string(","), st)
    _ -> rt_val.to_js_string(st, sep_arg)
  }
  // read after the separator, whose tostring may have shrunk the buffer
  let bytes = first_elements(st, view)
  let missing =
    view.length
    - bit_array.byte_size(bytes)
    / typed_array_bytes.elem_size(view.kind)
  case
    typed_elements.join(view.kind, bytes, missing, sep, limits.max_string_bytes)
  {
    Joined(joined) -> #(joined, st)
    TooLong -> rt_val.throw_range_error(st, "Invalid string length")
  }
}

// those of the elements there were at the time of the witness that are left
fn first_elements(st: Agent, view: TypedArrayWitness) -> BitArray {
  case buffer.view_bytes(st, view.ta) {
    None -> <<>>
    Some(#(kind, bytes)) -> {
      let most = view.length * typed_array_bytes.elem_size(kind)
      case bit_array.slice(bytes, 0, most) {
        Ok(bytes) -> bytes
        Error(Nil) -> bytes
      }
    }
  }
}

fn proto_index_of(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let #(found, st) = proto_search(st, this, args, missing_undefined: False)
  #(mk_int(found), st)
}

fn proto_includes(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let #(found, st) = proto_search(st, this, args, missing_undefined: True)
  #(mk_bool(found >= 0), st)
}

// includes finds nan, and undefined for an index that is no longer valid
fn proto_search(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
  missing_undefined missing_undefined: Bool,
) -> #(Int, Agent) {
  let view = validate_typed_array(st, this)
  let len = view.length
  use <- bool.guard(len == 0, #(-1, st))
  let search = helpers.first_arg_or_undefined(args)
  let #(n, st) = to_int_or_inf(st, helpers.arg_at(args, 1))
  let from = relative_index(n, len)
  // the conversion may have shrunk the buffer
  let live = int.min(len, live_length(st, this))
  let found = case buffer.storage(st, view.buffer) {
    Some(storage) if from < live ->
      typed_elements.find(
        view.kind,
        storage,
        view.byte_offset,
        from,
        live,
        search,
        missing_undefined,
      )
    _ -> -1
  }
  let missing = missing_undefined && found < 0 && from < len && live < len
  case missing && rt_val.is_undef(search) {
    True -> #(int.max(from, live), st)
    False -> #(found, st)
  }
}

// each next revalidates and reads live
fn proto_iter(
  st: Agent,
  this: JsVal,
  iter_kind: ArrayIterKind,
) -> #(JsVal, Agent) {
  let view = validate_typed_array(st, this)
  let #(iter_h, st) =
    realm_ops.alloc_object(
      st,
      ArrayIterator(target: view.ta, index: 0, kind: iter_kind),
      st.realm.array_iter_proto,
    )
  #(mk_object(iter_h), st)
}

fn require_cb(st: Agent, args: List(JsVal)) -> elements.Callback {
  let #(cb, this_arg) = helpers.two_args_or_undefined(args)
  case rt_call.try_prepare_call(st, cb, this_arg) {
    Some(call) -> call
    None ->
      rt_val.throw_type_error(
        st,
        rt_val.type_of(st, cb) <> " is not a function",
      )
  }
}

// drops the bool, which is only false for immutable buffers and those are already rejected
fn set_index(
  st: Agent,
  target_h: Handle,
  target: JsVal,
  k: Int,
  v: JsVal,
) -> Agent {
  let #(_, st) =
    rt_obj.set_prop_with_receiver(st, target_h, Index(k), v, target)
  st
}

// §10.4.5.15 against the live view, None = invalid index
fn read_element(st: Agent, typed_array_h: Handle, k: Int) -> Option(JsVal) {
  use view <- option.then(view_of(st, typed_array_h))
  let TypedArrayView(buffer: buf, kind:, byte_offset:, length:, ..) = view
  buffer.typed_array_element_live(st, buf, kind, byte_offset, length, k)
}

fn get_element(st: Agent, typed_array_h: Handle, k: Int) -> JsVal {
  read_element(st, typed_array_h, k) |> option.unwrap(mk_undefined())
}

fn witness_type_error(st: Agent, err: buffer.ViewWitnessError) -> a {
  rt_val.throw_type_error(st, buffer.view_witness_error_message(err))
}

// §23.2.4.4 witness checks; ok carries the live byte size as proof
fn view_witness_size(
  st: Agent,
  view: TypedArrayView,
) -> Result(Int, buffer.ViewWitnessError) {
  let TypedArrayView(buffer: buf, kind:, byte_offset: off, length: declared, ..) =
    view
  case buffer.is_detached(st, buf) {
    True -> Error(buffer.BufferDetached)
    False -> {
      let byte_size = buffer.live_byte_size(st, buf)
      let size = typed_array_bytes.elem_size(kind)
      let oob = case declared {
        Some(n) -> off + n * size > byte_size
        None -> off > byte_size
      }
      case oob {
        True -> Error(buffer.OutOfBoundsView)
        False -> Ok(byte_size)
      }
    }
  }
}

fn try_witness_size(
  st: Agent,
  this: JsVal,
) -> Result(Int, buffer.ViewWitnessError) {
  case view_of_value(st, this) {
    Some(view) -> view_witness_size(st, view)
    None -> Error(buffer.NotAView)
  }
}

// §10.4.5.14 bound, the current count of valid indices
fn live_length(st: Agent, this: JsVal) -> Int {
  case view_of_value(st, this) {
    Some(TypedArrayView(buffer: buf, kind:, byte_offset:, length:, ..)) ->
      buffer.typed_array_live_count(st, buf, kind, byte_offset, length)
    None -> 0
  }
}

// how many numbers of a new array are kept as a list until they become bytes
const batch = 4096

/// The indices to call a function for: `from` and every `by` from there, up to `to`
pub type Way {
  Way(from: Int, to: Int, by: Int)
}

fn ascending(length: Int) -> Way {
  Way(from: 0, to: length, by: 1)
}

fn descending(length: Int) -> Way {
  Way(from: length - 1, to: -1, by: -1)
}

// The loops in elements go to the end if the array holds numbers and nobody resizes it.
// This goes on from where they stopped. `acc` is what `visit` has made so far, and `held`
// what of that only it knows of
fn visit_rest(
  st: Agent,
  ta: Handle,
  way: Way,
  acc: a,
  held: fn(a) -> List(JsVal),
  visit: fn(Agent, a, JsVal, Int) -> #(ContinueOrStop(a), Agent),
) -> #(a, Agent) {
  visit_each(st, ta, way, acc, held, visit, 1, rt_gc.watch(st))
}

fn visit_each(
  st: Agent,
  ta: Handle,
  way: Way,
  acc: a,
  held: fn(a) -> List(JsVal),
  visit: fn(Agent, a, JsVal, Int) -> #(ContinueOrStop(a), Agent),
  calls: Int,
  watch: rt_gc.Watch,
) -> #(a, Agent) {
  use <- bool.guard(way.from == way.to, #(acc, st))
  let el = get_element(st, ta, way.from)
  case visit(st, acc, el, way.from) {
    #(Stop(acc), st) -> #(acc, st)
    #(Continue(acc), st) -> {
      let #(watch, st) =
        rt_gc.between_calls(st, watch, held: held(acc), count: calls)
      let way = Way(..way, from: way.from + way.by)
      visit_each(st, ta, way, acc, held, visit, calls + 1, watch)
    }
  }
}

fn nothing_held(_acc: a) -> List(JsVal) {
  []
}

/// the first element for which the truth of what `call` answers is `wanted`. Called by
/// name from arc_interp_typed_each_ffi, as are the next ones
pub fn until(
  st: Agent,
  ta: Handle,
  way: Way,
  call: elements.Callback,
  wanted: Bool,
) -> #(elements.FoundAt, Agent) {
  let this = mk_object(ta)
  let Way(from:, to:, by:) = way
  let #(index, found, st) =
    elements.until(st, this, from:, to:, by:, with: call, is: wanted)
  use <- bool.guard(found != NotFound, #(found, st))
  let way = Way(..way, from: index)
  use st, _, element, k <- visit_rest(st, ta, way, NotFound, nothing_held)
  let #(res, st) = call(st, [element, mk_int(k), this])
  case rt_val.to_boolean(res) == wanted {
    True -> #(Stop(Found(element:, index: k)), st)
    False -> #(Continue(NotFound), st)
  }
}

pub fn for_each(
  st: Agent,
  ta: Handle,
  way: Way,
  call: elements.Callback,
) -> Agent {
  let this = mk_object(ta)
  let #(index, st) =
    elements.each(st, this, from: way.from, to: way.to, with: call)
  let way = Way(..way, from: index)
  let #(Nil, st) = {
    use st, _, element, k <- visit_rest(st, ta, way, Nil, nothing_held)
    let #(_, st) = call(st, [element, mk_int(k), this])
    #(Continue(Nil), st)
  }
  st
}

pub fn reduce(
  st: Agent,
  ta: Handle,
  way: Way,
  call: elements.Callback,
  acc: JsVal,
) -> #(JsVal, Agent) {
  let this = mk_object(ta)
  let Way(from:, to:, by:) = way
  let #(index, acc, st) =
    elements.reduce(st, this, from:, to:, by:, with: call, onto: acc)
  let way = Way(..way, from: index)
  use st, acc, element, k <- visit_rest(st, ta, way, acc, list.wrap)
  let #(acc, st) = call(st, [acc, element, mk_int(k), this])
  #(Continue(acc), st)
}

/// The bytes of a new array of `kind` with what `call` gives for each element, after the
/// ones in `bytes`. Nobody sees that array before it is done
pub fn mapped(
  st: Agent,
  ta: Handle,
  kind: TypedArrayKind,
  from: Int,
  length: Int,
  call: elements.Callback,
  bytes: BitArray,
) -> #(BitArray, Agent) {
  let this = mk_object(ta)
  let to = int.min(from + batch, length)
  let #(index, acc, st) =
    elements.map_to(st, this, from:, to:, of: kind, with: call, onto: [])
  let bytes = typed_elements.append_all(kind, bytes, list.reverse(acc))
  use <- bool.guard(index == length, #(bytes, st))
  use <- bool.lazy_guard(index == to, fn() {
    mapped(st, ta, kind, index, length, call, bytes)
  })
  let way = Way(from: index, to: length, by: 1)
  use st, bytes, element, k <- visit_rest(st, ta, way, bytes, nothing_held)
  let #(value, st) = call(st, [element, mk_int(k), this])
  let #(value, st) = converted_value(st, kind, value)
  #(Continue(typed_elements.append(kind, bytes, value)), st)
}

/// `call`, and the conversion of what it gives
@external(erlang, "arc_rt_typed_elements_ffi", "converting")
fn converting(
  call: elements.Callback,
  kind: TypedArrayKind,
) -> elements.Callback

// what a filter lets through: elements, and then whatever comes from the first
// one on that was gone when its turn came, last one first
type Kept {
  Kept(bytes: BitArray, rest_rev: List(JsVal))
}

/// a new array of the species of `ta`, with the elements in `bytes` and the ones from
/// `from` on for which `call` answers with something truthy
pub fn filtered(
  st: Agent,
  ta: Handle,
  kind: TypedArrayKind,
  from: Int,
  length: Int,
  call: elements.Callback,
  bytes: BitArray,
) -> #(JsVal, Agent) {
  let this = mk_object(ta)
  let to = int.min(from + batch, length)
  let #(index, acc, st) =
    elements.filter(st, this, from:, to:, with: call, onto: [])
  let bytes = typed_elements.append_all(kind, bytes, list.reverse(acc))
  use <- bool.lazy_guard(index == length, fn() {
    kept(st, this, kind, bytes, [])
  })
  use <- bool.lazy_guard(index == to, fn() {
    filtered(st, ta, kind, index, length, call, bytes)
  })
  let way = Way(from: index, to: length, by: 1)
  let #(Kept(bytes:, rest_rev:), st) = {
    let acc = Kept(bytes, [])
    // numbers, so there's nothing of them to keep
    use st, acc, element, k <- visit_rest(st, ta, way, acc, nothing_held)
    let #(res, st) = call(st, [element, mk_int(k), this])
    let acc = case rt_val.to_boolean(res) {
      False -> acc
      True ->
        case acc.rest_rev == [] && !rt_val.is_undef(element) {
          True -> Kept(typed_elements.append(kind, acc.bytes, element), [])
          False -> Kept(acc.bytes, [element, ..acc.rest_rev])
        }
    }
    #(Continue(acc), st)
  }
  kept(st, this, kind, bytes, list.reverse(rest_rev))
}

/// the last step of a filter. Called by name from arc_interp_typed_each_ffi
pub fn kept(
  st: Agent,
  this: JsVal,
  kind: TypedArrayKind,
  bytes: BitArray,
  rest: List(JsVal),
) -> #(JsVal, Agent) {
  let #(species, st) = species_ctor_for(st, this, kind)
  use <- bool.lazy_guard(species == None && rest == [], fn() {
    same_type_holding(st, kind, bytes)
  })
  let count = bit_array.byte_size(bytes) / typed_array_bytes.elem_size(kind)
  let #(#(target, target_h), st) =
    create_of_species(st, species, kind, count + list.length(rest))
  let st = store_converted(st, target_h, kind, bytes)
  #(target, write_values(st, target, target_h, rest, count))
}

fn write_values(
  st: Agent,
  target: JsVal,
  target_h: Handle,
  values: List(JsVal),
  k: Int,
) -> Agent {
  case values {
    [] -> st
    [v, ..rest] -> {
      let st = set_index(st, target_h, target, k, v)
      write_values(st, target, target_h, rest, k + 1)
    }
  }
}

fn proto_every_some(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
  is_every is_every: Bool,
) -> #(JsVal, Agent) {
  let view = validate_typed_array(st, this)
  let call = require_cb(st, args)
  let #(found, st) = until(st, view.ta, ascending(view.length), call, !is_every)
  #(mk_bool({ found == NotFound } == is_every), st)
}

fn proto_for_each(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let view = validate_typed_array(st, this)
  let call = require_cb(st, args)
  #(mk_undefined(), for_each(st, view.ta, ascending(view.length), call))
}

fn proto_find(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
  way: fn(Int) -> Way,
) -> #(elements.FoundAt, Agent) {
  let view = validate_typed_array(st, this)
  let call = require_cb(st, args)
  until(st, view.ta, way(view.length), call, True)
}

fn found_value(found: #(elements.FoundAt, Agent)) -> #(JsVal, Agent) {
  case found {
    #(Found(element:, ..), st) -> #(element, st)
    #(NotFound, st) -> #(mk_undefined(), st)
  }
}

fn found_index(found: #(elements.FoundAt, Agent)) -> #(JsVal, Agent) {
  case found {
    #(Found(index:, ..), st) -> #(mk_int(index), st)
    #(NotFound, st) -> #(mk_int(-1), st)
  }
}

fn proto_map(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  let TypedArrayWitness(ta:, kind:, length:, ..) =
    validate_typed_array(st, this)
  let call = require_cb(st, args)
  let #(species, st) = species_ctor_for(st, this, kind)
  case species {
    None -> {
      let #(bytes, st) = mapped(st, ta, kind, 0, length, call, <<>>)
      same_type_holding(st, kind, bytes)
    }
    Some(species) -> {
      let #(#(target, target_h), st) =
        species_create_with(st, species, kind, length)
      let way = ascending(length)
      let #(Nil, st) = {
        use st, _, element, k <- visit_rest(st, ta, way, Nil, nothing_held)
        let #(value, st) = call(st, [element, mk_int(k), this])
        let st = set_index(st, target_h, target, k, value)
        #(Continue(Nil), st)
      }
      #(target, st)
    }
  }
}

fn proto_filter(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  let TypedArrayWitness(ta:, kind:, length:, ..) =
    validate_typed_array(st, this)
  filtered(st, ta, kind, 0, length, require_cb(st, args), <<>>)
}

fn proto_reduce(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
  way: fn(Int) -> Way,
) -> #(JsVal, Agent) {
  let TypedArrayWitness(ta:, length:, ..) = validate_typed_array(st, this)
  let call = require_cb(st, list.take(args, 1))
  let way = way(length)
  case helpers.list_at(args, 1) {
    Some(init) -> reduce(st, ta, way, call, init)
    None if length == 0 ->
      rt_val.throw_type_error(st, "Reduce of empty array with no initial value")
    None -> {
      let first = get_element(st, ta, way.from)
      reduce(st, ta, Way(..way, from: way.from + way.by), call, first)
    }
  }
}

// §23.2.3.5 copywithin
fn proto_copy_within(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  case plain_copy_within(st, this, args) {
    Some(st) -> #(this, st)
    None -> general_copy_within(st, this, args)
  }
}

fn general_copy_within(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let view = validate_typed_array(st, this)
  let TypedArrayWitness(buffer: buf, kind:, byte_offset: off, length: len, ..) =
    view
  require_mutable(st, buf)
  let target_arg = helpers.first_arg_or_undefined(args)
  let start_arg = helpers.arg_at(args, 1)
  let end_arg = helpers.arg_at(args, 2)
  let #(t, st) = to_int_or_inf(st, target_arg)
  let #(s, st) = to_int_or_inf(st, start_arg)
  let #(e, st) = case classify(end_arg) {
    KUndef -> #(PositiveInfinity, st)
    _ -> to_int_or_inf(st, end_arg)
  }
  let to = relative_index(t, len)
  let from = relative_index(s, len)
  let final = relative_index(e, len)
  let count = int.min(final - from, len - to)
  use <- bool.guard(count <= 0, #(this, st))
  // revalidate because coercions may detach or shrink a fixed view
  let _byte_size = witness_size(st, this)
  let size = typed_array_bytes.elem_size(kind)
  // tracking view follows a shrink, never a grow
  let live_len = int.min(len, live_length(st, this))
  let to = int.min(to, live_len)
  let from = int.min(from, live_len)
  let final = int.min(final, live_len)
  let count = int.min(final - from, live_len - to)
  use <- bool.guard(count <= 0, #(this, st))
  let assert Some(region) =
    buffer.read_region(st, buf, off + from * size, count * size)
  #(this, buffer.write_region_clamped(st, buf, off + to * size, region))
}

fn proto_reverse(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  let view = validate_typed_array(st, this)
  let TypedArrayWitness(buffer: buf, kind:, byte_offset: off, length: len, ..) =
    view
  require_mutable(st, buf)
  let size = typed_array_bytes.elem_size(kind)
  case buffer.read_region(st, buf, off, len * size) {
    None -> #(this, st)
    Some(view_bytes) -> {
      let region = typed_elements.reversed(size, view_bytes)
      #(this, buffer.write_region_clamped(st, buf, off, region))
    }
  }
}

// §23.2.4.3 typedarraycreatesametype, species not consulted
fn same_type_create(
  st: Agent,
  kind: TypedArrayKind,
  len: Int,
) -> #(FreshTypedArray, Agent) {
  alloc_with_length(st, kind, default_proto_for(st, kind), len)
}

/// a new array of a class of this realm
pub fn same_type_holding(
  st: Agent,
  kind: TypedArrayKind,
  bytes: BitArray,
) -> #(JsVal, Agent) {
  let #(fresh, st) = alloc_holding(st, kind, default_proto_for(st, kind), bytes)
  #(fresh.value, st)
}

fn proto_to_reversed(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  let view = validate_typed_array(st, this)
  let TypedArrayWitness(buffer: buf, kind:, byte_offset: off, length: len, ..) =
    view
  let size = typed_array_bytes.elem_size(kind)
  copy_region(st, buf, off, len * size)
  |> typed_elements.reversed(size, _)
  |> same_type_holding(st, kind, _)
}

// §23.2.3.36 with
fn proto_with(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  let view = validate_typed_array(st, this)
  let TypedArrayWitness(buffer: buf, kind:, byte_offset: off, length: len, ..) =
    view
  let index_arg = helpers.first_arg_or_undefined(args)
  let value_arg = helpers.arg_at(args, 1)
  let #(rel, st) = to_int_or_inf(st, index_arg)
  let actual = case rel {
    FiniteInteger(i) ->
      case i >= 0 {
        True -> i
        False -> len + i
      }
    PositiveInfinity -> limits.max_safe_integer
    NegativeInfinity -> -1
  }
  // convert before the range check because valueof may resize
  let #(converted, st) = convert_for_kind(st, kind, value_arg)
  let size = typed_array_bytes.elem_size(kind)
  let valid = actual >= 0 && actual < live_length(st, this)
  use <- bool.lazy_guard(!valid, fn() {
    rt_val.throw_range_error(st, "Invalid typed array index")
  })
  // snapshot the length. the value lands only if the index is inside it
  let data = copy_region(st, buf, off, len * size)
  let new_data = case actual < len {
    True -> buffer.typed_array_encode_value(data, actual * size, converted)
    False -> data
  }
  same_type_holding(st, kind, new_data)
}

fn proto_last_index_of(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let view = validate_typed_array(st, this)
  let len = view.length
  use <- bool.guard(len == 0, #(mk_int(-1), st))
  let search = helpers.first_arg_or_undefined(args)
  // fromindex present (even undefined) differs from absent
  let #(n, st) = case helpers.list_at(args, 1) {
    None -> #(FiniteInteger(len - 1), st)
    Some(v) -> to_int_or_inf(st, v)
  }
  case n {
    NegativeInfinity -> #(mk_int(-1), st)
    _ -> {
      let count = case n {
        PositiveInfinity -> len
        FiniteInteger(i) ->
          case i >= 0 {
            True -> int.min(i + 1, len)
            False -> len + i + 1
          }
        NegativeInfinity -> 0
      }
      // the conversion may have shrunk the buffer
      let live = int.min(count, live_length(st, this))
      let found = case buffer.storage(st, view.buffer) {
        Some(storage) if live > 0 ->
          typed_elements.find_last(
            view.kind,
            storage,
            view.byte_offset,
            live,
            search,
          )
        _ -> -1
      }
      #(mk_int(found), st)
    }
  }
}

// comparefn validated before validatetypedarray
fn sorted_snapshot(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(TypedArrayWitness, BitArray, Agent) {
  let cmp = helpers.first_arg_or_undefined(args)
  use <- bool.lazy_guard(
    classify(cmp) != KUndef && !rt_val.is_callable(st, cmp),
    fn() {
      rt_val.throw_type_error(
        st,
        "The comparison function must be either a function or undefined",
      )
    },
  )
  let view = validate_typed_array(st, this)
  let bytes = first_elements(st, view)
  case classify(cmp) {
    KUndef -> #(view, typed_elements.sorted(view.kind, bytes), st)
    _ -> {
      let items = typed_elements.values(view.kind, bytes)
      let #(items, st) = sorting.by_comparator(st, items, cmp)
      let assert Some(sorted) = typed_elements.encode(view.kind, items)
      #(view, sorted, st)
    }
  }
}

fn proto_sort(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  // immutable check first. its order against the callability check is unobservable
  let view_w = require_typed_array(st, this)
  require_mutable(st, view_w.buffer)
  let #(view, sorted, st) = sorted_snapshot(st, this, args)
  let TypedArrayWitness(buffer: buf, kind:, byte_offset: off, length: len, ..) =
    view
  case buffer.is_detached(st, buf) {
    True -> #(this, st)
    False -> {
      let size = typed_array_bytes.elem_size(kind)
      // clamp to currently valid indices because comparefn may have shrunk the buffer
      let avail = int.min(len, live_length(st, this)) * size
      let region = case avail == len * size {
        True -> sorted
        False -> {
          let assert Ok(region) = bit_array.slice(sorted, 0, avail)
          region
        }
      }
      #(this, buffer.write_region_clamped(st, buf, off, region))
    }
  }
}

fn proto_to_sorted(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let #(view, sorted, st) = sorted_snapshot(st, this, args)
  same_type_holding(st, view.kind, sorted)
}

// ecma-402 §18.5.1, calls each element's toLocaleString
fn proto_to_locale_string(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let view = validate_typed_array(st, this)
  proto_to_locale_string_loop(
    st,
    view,
    0,
    helpers.first_arg_or_undefined(args),
    helpers.arg_at(args, 1),
    [],
  )
}

fn proto_to_locale_string_loop(
  st: Agent,
  view: TypedArrayWitness,
  k: Int,
  locales_v: JsVal,
  options_v: JsVal,
  acc: List(String),
) -> #(JsVal, Agent) {
  use <- bool.guard(k >= view.length, #(
    mk_string(string.join(list.reverse(acc), ",")),
    st,
  ))
  let el = get_element(st, view.ta, k)
  case rt_val.is_nullish(el) {
    True ->
      proto_to_locale_string_loop(st, view, k + 1, locales_v, options_v, [
        "",
        ..acc
      ])
    False -> {
      let #(m, st) = rt_obj.get_prop(st, el, names.to_locale_string)
      let #(res, st) = rt_call.call(st, m, el, [locales_v, options_v])
      let #(s, st) = rt_val.to_string(st, res)
      proto_to_locale_string_loop(st, view, k + 1, locales_v, options_v, [
        s,
        ..acc
      ])
    }
  }
}

// §7.3.22 speciesconstructor, None = intrinsic default
fn species_ctor_for(
  st: Agent,
  exemplar: JsVal,
  kind: TypedArrayKind,
) -> #(Option(JsVal), Agent) {
  use <- bool.guard(is_usual(st, exemplar, kind), #(None, st))
  let default_ctor = typed_array_pair(st, kind).constructor
  let #(ctor, st) = rt_obj.get_prop(st, exemplar, names.constructor)
  case classify(ctor) {
    KUndef -> #(None, st)
    KHandle(_) -> {
      let #(species, st) = rt_obj.get_prop(st, ctor, names.symbol_species)
      case classify(species) {
        KNull | KUndef -> #(None, st)
        KHandle(species_h) ->
          case species_h == default_ctor {
            True -> #(None, st)
            False ->
              case rt_call.is_constructor(st, species) {
                True -> #(Some(species), st)
                False ->
                  rt_val.throw_type_error(
                    st,
                    "Species constructor is not a constructor",
                  )
              }
          }
        _ ->
          rt_val.throw_type_error(
            st,
            "Species constructor is not a constructor",
          )
      }
    }
    _ -> rt_val.throw_type_error(st, "Constructor property is not an object")
  }
}

fn check_content_type(
  st: Agent,
  obj: JsVal,
  obj_h: Handle,
  kind: TypedArrayKind,
) -> #(JsVal, Handle) {
  case view_of(st, obj_h) {
    Some(TypedArrayView(kind: result_kind, ..)) ->
      case same_content_type(result_kind, kind) {
        True -> #(obj, obj_h)
        False ->
          rt_val.throw_type_error(
            st,
            "Content types of source and created typed arrays differ",
          )
      }
    None -> witness_type_error(st, buffer.NotAView)
  }
}

fn species_create(
  st: Agent,
  exemplar: JsVal,
  kind: TypedArrayKind,
  len: Int,
) -> #(#(JsVal, Handle), Agent) {
  let #(species, st) = species_ctor_for(st, exemplar, kind)
  create_of_species(st, species, kind, len)
}

fn create_of_species(
  st: Agent,
  species: Option(JsVal),
  kind: TypedArrayKind,
  len: Int,
) -> #(#(JsVal, Handle), Agent) {
  case species {
    None -> {
      let #(fresh, st) = same_type_create(st, kind, len)
      #(#(fresh.value, fresh.ta), st)
    }
    Some(species) -> species_create_with(st, species, kind, len)
  }
}

fn species_create_with(
  st: Agent,
  species: JsVal,
  kind: TypedArrayKind,
  len: Int,
) -> #(#(JsVal, Handle), Agent) {
  let #(obj, obj_h, st) = create(st, species, len)
  #(check_content_type(st, obj, obj_h, kind), st)
}

fn typed_array_pair(st: Agent, kind: TypedArrayKind) -> BuiltinPair {
  pair_in(st.realm, kind)
}

fn pair_in(realm: Realm, kind: TypedArrayKind) -> BuiltinPair {
  let assert Ok(bt) = dict.get(realm.typed_arrays.by_kind, kind)
    as "typed_array: kind missing from realm.typed_arrays"
  bt
}

fn default_proto_for(st: Agent, kind: TypedArrayKind) -> Option(Handle) {
  typed_array_pair(st, kind).as_proto
}

// §23.2.5.1.1 step 1 getprototypefromconstructor
fn proto_from_new_target(
  st: Agent,
  new_target: JsVal,
  kind: TypedArrayKind,
) -> #(Option(Handle), Agent) {
  rt_call.instance_proto(st, new_target, pair_in(_, kind))
}
