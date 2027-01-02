import arc/bytecode/key.{
  type PropertyKey, Index, max_array_index, max_array_length, named,
}
import arc/bytecode/names
import arc/rt/abstract_ops as rt_abstract_ops
import arc/rt/builtins/array_from_async
import arc/rt/builtins/common
import arc/rt/builtins/helpers
import arc/rt/builtins/object as b_object
import arc/rt/builtins/realm_ops
import arc/rt/call as rt_call
import arc/rt/elements.{type FoundAt, Found, NotFound}
import arc/rt/gc as rt_gc
import arc/rt/integrity
import arc/rt/js_string
import arc/rt/limits
import arc/rt/obj as rt_obj
import arc/rt/prop_map.{type PropMap}
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type ArrayNative, type BuiltinPair, type Cell, type Handle,
  type JsElements, type JsVal, type Property, ArrayConstructor, ArrayFrom,
  ArrayFromAsync, ArrayFromAsyncCloseReject, ArrayFromAsyncLikeOnMapped,
  ArrayFromAsyncLikeOnValue, ArrayFromAsyncOnMapped, ArrayFromAsyncOnNext,
  ArrayFromAsyncRejectWith, ArrayIsArray, ArrayIterEntries, ArrayIterKeys,
  ArrayIterValues, ArrayIterator, ArrayN, ArrayObj, ArrayOf, ArrayPrototypeAt,
  ArrayPrototypeConcat, ArrayPrototypeCopyWithin, ArrayPrototypeEntries,
  ArrayPrototypeEvery, ArrayPrototypeFill, ArrayPrototypeFilter,
  ArrayPrototypeFind, ArrayPrototypeFindIndex, ArrayPrototypeFindLast,
  ArrayPrototypeFindLastIndex, ArrayPrototypeFlat, ArrayPrototypeFlatMap,
  ArrayPrototypeForEach, ArrayPrototypeIncludes, ArrayPrototypeIndexOf,
  ArrayPrototypeJoin, ArrayPrototypeKeys, ArrayPrototypeLastIndexOf,
  ArrayPrototypeMap, ArrayPrototypePop, ArrayPrototypePush, ArrayPrototypeReduce,
  ArrayPrototypeReduceRight, ArrayPrototypeReverse, ArrayPrototypeShift,
  ArrayPrototypeSlice, ArrayPrototypeSome, ArrayPrototypeSort,
  ArrayPrototypeSplice, ArrayPrototypeToLocaleString, ArrayPrototypeToReversed,
  ArrayPrototypeToSorted, ArrayPrototypeToSpliced, ArrayPrototypeToString,
  ArrayPrototypeUnshift, ArrayPrototypeValues, ArrayPrototypeWith, DataProperty,
  JFloat, JInt, JNan, JNegInf, JPosInf, KHandle, KNull, KNum, KStr, KUndef,
  NoElements, ObjectPrototypeToString, Ordinary, ParsedDesc, ProxyObj, SObject,
  StringObj, classify, mk_bool, mk_int, mk_object, mk_string, mk_undefined,
  plain_object,
}
import arc/rt/val as rt_val
import gleam/bool
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}

const iteration_budget_msg = "Invalid array length"

fn check_budget(st: Agent, exhausted exhausted: Bool) -> Nil {
  case exhausted {
    True -> rt_val.throw_range_error(st, iteration_budget_msg)
    False -> Nil
  }
}

pub fn within_budget(st: Agent, length: Int, k: fn() -> a) -> a {
  case length > limits.max_iteration {
    True -> rt_val.throw_range_error(st, iteration_budget_msg)
    False -> k()
  }
}

const cannot_convert = "Cannot convert undefined or null to object"

// and %Array.prototype.values%
pub fn init(
  st: Agent,
  object_proto: Handle,
  fn_proto: Handle,
) -> #(#(BuiltinPair, JsVal), Agent) {
  let #(proto_methods, st) =
    common.alloc_methods(st, fn_proto, [
      #("join", ArrayN(ArrayPrototypeJoin), 1),
      #("push", ArrayN(ArrayPrototypePush), 1),
      #("pop", ArrayN(ArrayPrototypePop), 0),
      #("shift", ArrayN(ArrayPrototypeShift), 0),
      #("unshift", ArrayN(ArrayPrototypeUnshift), 1),
      #("slice", ArrayN(ArrayPrototypeSlice), 2),
      #("concat", ArrayN(ArrayPrototypeConcat), 1),
      #("reverse", ArrayN(ArrayPrototypeReverse), 0),
      #("fill", ArrayN(ArrayPrototypeFill), 1),
      #("at", ArrayN(ArrayPrototypeAt), 1),
      #("indexOf", ArrayN(ArrayPrototypeIndexOf), 1),
      #("lastIndexOf", ArrayN(ArrayPrototypeLastIndexOf), 1),
      #("includes", ArrayN(ArrayPrototypeIncludes), 1),
      #("forEach", ArrayN(ArrayPrototypeForEach), 1),
      #("map", ArrayN(ArrayPrototypeMap), 1),
      #("filter", ArrayN(ArrayPrototypeFilter), 1),
      #("reduce", ArrayN(ArrayPrototypeReduce), 1),
      #("reduceRight", ArrayN(ArrayPrototypeReduceRight), 1),
      #("every", ArrayN(ArrayPrototypeEvery), 1),
      #("some", ArrayN(ArrayPrototypeSome), 1),
      #("find", ArrayN(ArrayPrototypeFind), 1),
      #("findIndex", ArrayN(ArrayPrototypeFindIndex), 1),
      #("sort", ArrayN(ArrayPrototypeSort), 1),
      #("splice", ArrayN(ArrayPrototypeSplice), 2),
      #("findLast", ArrayN(ArrayPrototypeFindLast), 1),
      #("findLastIndex", ArrayN(ArrayPrototypeFindLastIndex), 1),
      #("flat", ArrayN(ArrayPrototypeFlat), 0),
      #("flatMap", ArrayN(ArrayPrototypeFlatMap), 1),
      #("copyWithin", ArrayN(ArrayPrototypeCopyWithin), 2),
      #("toSpliced", ArrayN(ArrayPrototypeToSpliced), 2),
      #("with", ArrayN(ArrayPrototypeWith), 2),
      #("toSorted", ArrayN(ArrayPrototypeToSorted), 1),
      #("toReversed", ArrayN(ArrayPrototypeToReversed), 0),
      #("toString", ArrayN(ArrayPrototypeToString), 0),
      #("toLocaleString", ArrayN(ArrayPrototypeToLocaleString), 0),
      #("keys", ArrayN(ArrayPrototypeKeys), 0),
      #("values", ArrayN(ArrayPrototypeValues), 0),
      #("entries", ArrayN(ArrayPrototypeEntries), 0),
    ])
  let #(static_methods, st) =
    common.alloc_methods(st, fn_proto, [
      #("isArray", ArrayN(ArrayIsArray), 1),
      #("from", ArrayN(ArrayFrom), 1),
      #("fromAsync", ArrayN(ArrayFromAsync), 1),
      #("of", ArrayN(ArrayOf), 0),
    ])
  let #(bt, st) =
    common.init_type(
      st,
      object_proto,
      fn_proto,
      proto_methods,
      fn(_) { ArrayN(ArrayConstructor) },
      "Array",
      1,
      static_methods,
    )
  let st =
    rt_store.cell_update(st, bt.prototype, fn(cell) {
      case cell {
        SObject(..) as cell -> SObject(..cell, kind: ArrayObj(0))
        other -> other
      }
    })
  let assert Ok(#(_, DataProperty(value: values_fn, ..))) =
    list.find(proto_methods, fn(entry) { entry.0 == "values" })
  let #(values_prop, st) = rt_store.builtin_property(st, values_fn)
  let st =
    common.add_symbol_property(
      st,
      bt.prototype,
      names.symbol_iterator,
      values_prop,
    )
  let unscopable_names = [
    "at", "copyWithin", "entries", "fill", "find", "findIndex", "findLast",
    "findLastIndex", "flat", "flatMap", "includes", "keys", "toReversed",
    "toSorted", "toSpliced", "values",
  ]
  let #(unscopable_props, st) =
    list.fold(unscopable_names, #(prop_map.new(), st), fn(acc, name) {
      let #(props, st) = acc
      let #(seq, st) = rt_store.next_prop_seq(st)
      #(
        prop_map.insert(
          props,
          named(name),
          types.plain_property(mk_bool(True), seq),
        ),
        st,
      )
    })
  let #(unscopables_h, st) =
    rt_store.cell_new(st, plain_object(Ordinary, None, unscopable_props))
  let #(seq, st) = rt_store.next_prop_seq(st)
  let st =
    common.add_symbol_property(
      st,
      bt.prototype,
      names.symbol_unscopables,
      DataProperty(
        value: mk_object(unscopables_h),
        writable: False,
        enumerable: False,
        configurable: True,
        seq:,
      ),
    )
  let st = common.add_species_accessor(st, fn_proto, bt.constructor)
  #(#(bt, values_fn), st)
}

pub fn dispatch(
  st: Agent,
  native: ArrayNative,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  case native {
    ArrayConstructor -> construct(st, args)
    ArrayIsArray -> is_array(st, args)
    ArrayFromAsync -> array_from_async.from_async(st, this, args)
    ArrayFromAsyncOnNext(ctx:) -> array_from_async.on_next(st, ctx, args)
    ArrayFromAsyncOnMapped(ctx:) -> array_from_async.on_mapped(st, ctx, args)
    ArrayFromAsyncCloseReject(iter:, reject:) ->
      array_from_async.close_reject(st, iter, reject, args)
    ArrayFromAsyncRejectWith(error:, reject:) ->
      array_from_async.reject_with(st, error, reject)
    ArrayFromAsyncLikeOnValue(ctx:) ->
      array_from_async.like_on_value(st, ctx, args)
    ArrayFromAsyncLikeOnMapped(ctx:) ->
      array_from_async.like_on_mapped(st, ctx, args)
    ArrayPrototypeJoin -> array_join(st, this, args)
    ArrayPrototypePush -> array_push(st, this, args)
    ArrayPrototypePop -> array_pop(st, this, args)
    ArrayPrototypeShift -> array_shift(st, this, args)
    ArrayPrototypeUnshift -> array_unshift(st, this, args)
    ArrayPrototypeSlice -> array_slice(st, this, args)
    ArrayPrototypeConcat -> array_concat(st, this, args)
    ArrayPrototypeReverse -> array_reverse(st, this, args)
    ArrayPrototypeFill -> array_fill(st, this, args)
    ArrayPrototypeAt -> array_at(st, this, args)
    ArrayPrototypeIndexOf -> array_index_of(st, this, args)
    ArrayPrototypeLastIndexOf -> array_last_index_of(st, this, args)
    ArrayPrototypeIncludes -> array_includes(st, this, args)
    ArrayPrototypeForEach -> array_for_each(st, this, args)
    ArrayPrototypeMap -> array_map(st, this, args)
    ArrayPrototypeFilter -> array_filter(st, this, args)
    ArrayPrototypeReduce -> array_reduce(st, this, args)
    ArrayPrototypeReduceRight -> array_reduce_right(st, this, args)
    ArrayPrototypeEvery -> array_every(st, this, args)
    ArrayPrototypeSome -> array_some(st, this, args)
    ArrayPrototypeFind -> array_find(st, this, args)
    ArrayPrototypeFindIndex -> array_find_index(st, this, args)
    ArrayPrototypeFindLast -> array_find_last(st, this, args)
    ArrayPrototypeFindLastIndex -> array_find_last_index(st, this, args)
    ArrayPrototypeSplice -> array_splice(st, this, args)
    ArrayPrototypeFlat -> array_flat(st, this, args)
    ArrayPrototypeFlatMap -> array_flat_map(st, this, args)
    ArrayPrototypeCopyWithin -> array_copy_within(st, this, args)
    ArrayPrototypeToSpliced -> array_to_spliced(st, this, args)
    ArrayPrototypeWith -> array_with(st, this, args)
    ArrayPrototypeToReversed -> array_to_reversed(st, this, args)
    ArrayPrototypeToString -> array_to_string(st, this)
    ArrayPrototypeToLocaleString -> array_to_locale_string(st, this, args)
    ArrayPrototypeKeys -> array_keys(st, this)
    ArrayPrototypeValues -> array_values(st, this)
    ArrayPrototypeEntries -> array_entries(st, this)
    ArrayFrom | ArrayOf | ArrayPrototypeSort | ArrayPrototypeToSorted ->
      panic as "routed by builtins.dispatch_native"
  }
}

fn construct(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  let array_proto = st.realm.array.prototype
  case args {
    [] -> alloc_array(st, 0, elements.new(), array_proto)
    [only] ->
      case classify(only) {
        KNum(num) ->
          case num {
            JInt(n) ->
              case n >= 0 && n <= max_array_length {
                True -> alloc_array(st, n, elements.new(), array_proto)
                False -> rt_val.throw_range_error(st, "Invalid array length")
              }
            JFloat(f) ->
              case array_length_of_float(f) {
                Some(n) -> alloc_array(st, n, elements.new(), array_proto)
                None -> rt_val.throw_range_error(st, "Invalid array length")
              }
            JNan | JPosInf | JNegInf ->
              rt_val.throw_range_error(st, "Invalid array length")
          }
        _ -> alloc_array(st, 1, elements.from_list([only]), array_proto)
      }
    _ -> {
      let count = list.length(args)
      alloc_array(st, count, elements.from_list(args), array_proto)
    }
  }
}

fn array_length_of_float(f: Float) -> Option(Int) {
  case rt_val.integral_int(f +. 0.0) {
    Some(n) if n >= 0 && n <= max_array_length -> Some(n)
    _ -> None
  }
}

fn is_array(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  #(
    mk_bool(rt_abstract_ops.is_array(st, helpers.first_arg_or_undefined(args))),
    st,
  )
}

pub fn alloc_array(
  st: Agent,
  length: Int,
  elements: JsElements,
  array_proto: Handle,
) -> #(JsVal, Agent) {
  let #(h, st) =
    rt_store.cell_new(
      st,
      SObject(
        kind: ArrayObj(length),
        proto: Some(array_proto),
        props: prop_map.new(),
        elements:,
        extensible: integrity.True,
      ),
    )
  #(mk_object(h), st)
}

// reads no properties, must not get length
fn require_object(
  st: Agent,
  this: JsVal,
  cont: fn(JsVal, Handle, Agent) -> #(JsVal, Agent),
) -> #(JsVal, Agent) {
  case classify(this) {
    KUndef | KNull -> rt_val.throw_type_error(st, cannot_convert)
    _ -> {
      let #(h, st) = rt_val.to_object(st, this)
      cont(mk_object(h), h, st)
    }
  }
}

fn require_length(
  st: Agent,
  h: Handle,
  cont: fn(Int, Agent) -> #(JsVal, Agent),
) -> #(JsVal, Agent) {
  let #(length, st) = object_length(st, h)
  cont(length, st)
}

pub fn require_array(
  st: Agent,
  this: JsVal,
  cont: fn(JsVal, Handle, Int, Agent) -> #(JsVal, Agent),
) -> #(JsVal, Agent) {
  use obj, h, st <- require_object(st, this)
  use length, st <- require_length(st, h)
  cont(obj, h, length, st)
}

fn object_length(st: Agent, h: Handle) -> #(Int, Agent) {
  case rt_store.cell_get(st, h) {
    SObject(kind: ArrayObj(length:), ..) -> #(length, st)
    SObject(kind: StringObj(value: s), ..) -> #(js_string.length(s), st)
    SObject(props:, ..) -> length_of_properties(st, h, props)
    types.SShapedObject(..) as s ->
      case rt_obj.as_sobject(s) {
        SObject(props:, ..) -> length_of_properties(st, h, props)
        _ -> #(0, st)
      }
    _ -> #(0, st)
  }
}

fn length_of_properties(
  st: Agent,
  h: Handle,
  props: PropMap(Property),
) -> #(Int, Agent) {
  case prop_map.data_value(props, names.length) {
    Some(len_val) -> rt_val.to_length(st, len_val)
    _ -> {
      rt_abstract_ops.length_of_array_like(st, mk_object(h))
    }
  }
}

fn require_callback(
  st: Agent,
  args: List(JsVal),
  cont: fn(elements.Callback, Agent) -> #(JsVal, Agent),
) -> #(JsVal, Agent) {
  let #(cb, this_arg) = helpers.two_args_or_undefined(args)
  use call <- require_prepared_call(st, cb, this_arg)
  cont(call, st)
}

fn require_prepared_call(
  st: Agent,
  cb: JsVal,
  this: JsVal,
  cont: fn(elements.Callback) -> #(JsVal, Agent),
) -> #(JsVal, Agent) {
  case rt_call.try_prepare_element_call(st, cb, this) {
    Some(call) -> cont(call)
    None -> rt_val.throw_type_error(st, not_a_function(st, cb))
  }
}

pub fn not_a_function(st: Agent, v: JsVal) -> String {
  rt_val.type_of(st, v) <> " is not a function"
}

fn delete_count(
  st: Agent,
  args: List(JsVal),
  length: Int,
  actual_start: Int,
) -> #(#(Int, List(JsVal)), Agent) {
  case args {
    [] -> #(#(0, []), st)
    [_] -> #(#(length - actual_start, []), st)
    [_, dc_val, ..rest] -> {
      let #(dc, st) = rt_val.to_integer_or_infinity(st, dc_val)
      #(#(int.clamp(dc, 0, length - actual_start), rest), st)
    }
  }
}

fn guard_safe_length(
  st: Agent,
  n: Int,
  cont: fn() -> #(JsVal, Agent),
) -> #(JsVal, Agent) {
  case n > limits.max_safe_integer {
    True ->
      rt_val.throw_type_error(st, "Array length exceeds maximum safe integer")
    False -> cont()
  }
}

fn generic_set(st: Agent, h: Handle, pk: PropertyKey, val: JsVal) -> Agent {
  let #(ok, st) = rt_obj.set_prop(st, mk_object(h), pk, val)
  case ok {
    True -> st
    False ->
      rt_val.throw_type_error(
        st,
        "Cannot assign to read only property '"
          <> key.to_text(pk)
          <> "' of object",
      )
  }
}

pub fn generic_set_index(st: Agent, h: Handle, idx: Int, val: JsVal) -> Agent {
  generic_set(st, h, key.index(idx), val)
}

pub fn generic_set_length(st: Agent, h: Handle, len: Int) -> Agent {
  generic_set(st, h, names.length, mk_int(len))
}

fn generic_delete(st: Agent, h: Handle, pk: PropertyKey) -> Agent {
  let #(ok, st) = rt_obj.delete_prop(st, h, pk)
  case ok {
    True -> st
    False ->
      rt_val.throw_type_error(
        st,
        "Cannot delete property '" <> key.to_text(pk) <> "' of object",
      )
  }
}

fn generic_delete_index(st: Agent, h: Handle, idx: Int) -> Agent {
  generic_delete(st, h, key.index(idx))
}

fn generic_has_op(st: Agent, h: Handle, idx: Int) -> #(Bool, Agent) {
  rt_obj.has_prop(st, mk_object(h), key.index(idx))
}

fn generic_get(st: Agent, h: Handle, idx: Int) -> #(JsVal, Agent) {
  rt_obj.get_prop(st, mk_object(h), key.index(idx))
}

pub fn get_index_if_present(
  st: Agent,
  this: JsVal,
  idx: Int,
) -> #(Option(JsVal), Agent) {
  case elements.own_element(st, this, idx) {
    elements.Hit(v) -> #(Some(v), st)
    elements.Miss -> probe_index_if_present(st, this, idx)
  }
}

fn probe_index_if_present(
  st: Agent,
  this: JsVal,
  idx: Int,
) -> #(Option(JsVal), Agent) {
  case classify(this), idx >= 0 && idx <= max_array_index {
    KHandle(h), True ->
      case rt_obj.get_own_index(st, h, idx) {
        rt_obj.OwnIndexValue(v) -> #(Some(v), st)
        rt_obj.OwnIndexProperty(prop) -> {
          let #(v, st) = rt_obj.property_get_value(st, prop, this)
          #(Some(v), st)
        }
        rt_obj.OwnIndexAbsent(Some(proto)) ->
          inherited_index(st, proto, this, idx)
        rt_obj.OwnIndexAbsent(None) -> #(None, st)
        rt_obj.OwnIndexExotic -> generic_index_if_present(st, this, idx)
      }
    _, _ -> generic_index_if_present(st, this, idx)
  }
}

fn inherited_index(
  st: Agent,
  proto: Handle,
  this: JsVal,
  idx: Int,
) -> #(Option(JsVal), Agent) {
  let key = key.index(idx)
  let #(has, st) = rt_obj.has_prop(st, mk_object(proto), key)
  case has {
    False -> #(None, st)
    True -> {
      let #(v, st) = rt_obj.get_prop(st, this, key)
      #(Some(v), st)
    }
  }
}

fn generic_index_if_present(
  st: Agent,
  this: JsVal,
  idx: Int,
) -> #(Option(JsVal), Agent) {
  let #(has, st) = rt_obj.has_prop(st, this, key.index(idx))
  case has {
    False -> #(None, st)
    True -> {
      let #(v, st) = rt_abstract_ops.get_index(st, this, idx)
      #(Some(v), st)
    }
  }
}

// some only when reading elements cannot run user code
pub fn dense_snapshot(
  st: Agent,
  this: JsVal,
) -> Option(#(JsElements, Option(Handle))) {
  case classify(this) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: ArrayObj(_), props:, elements: els, proto:, ..) ->
          case properties_have_index_keys(props) {
            True -> None
            False -> Some(#(els, proto))
          }
        _ -> None
      }
    _ -> None
  }
}

fn properties_have_index_keys(props: PropMap(Property)) -> Bool {
  !prop_map.is_empty(props) && any_index_key(prop_map.keys(props))
}

fn any_index_key(keys: List(PropertyKey)) -> Bool {
  case keys {
    [] -> False
    [Index(_), ..] -> True
    [_, ..rest] -> any_index_key(rest)
  }
}

pub fn with_plain_elements(
  st: Agent,
  h: Handle,
  expected_len: Int,
  from: Int,
  to: Int,
  transform: fn(JsElements, Int) -> #(JsElements, Int, payload),
) -> Option(#(payload, Agent)) {
  case rt_store.cell_get(st, h) {
    SObject(
      kind: ArrayObj(length:),
      props:,
      elements: els,
      proto:,
      extensible: integrity.True,
    ) as cell -> {
      let length_writable = case prop_map.get(props, names.length) {
        Ok(DataProperty(writable:, ..)) -> writable
        _ -> True
      }
      let count = to - from
      let eligible =
        length == expected_len
        && length_writable
        && index_range_plain(st, props, proto, from, count)
      case eligible {
        False -> None
        True -> {
          let #(els, new_length, payload) = transform(els, length)
          let st =
            rt_store.cell_set(
              st,
              h,
              SObject(..cell, kind: ArrayObj(new_length), elements: els),
            )
          Some(#(payload, st))
        }
      }
    }
    _ -> None
  }
}

fn push_dense(
  st: Agent,
  h: Handle,
  cell: Cell,
  args: List(JsVal),
) -> Option(#(Int, Agent)) {
  case cell {
    SObject(
      kind: ArrayObj(length:),
      props:,
      elements: els,
      proto:,
      extensible: integrity.True,
    ) -> {
      let arg_count = list.length(args)
      let length_writable = case prop_map.get(props, names.length) {
        Ok(DataProperty(writable:, ..)) -> writable
        _ -> True
      }
      let eligible =
        length + arg_count <= max_array_length
        && length_writable
        && index_range_plain(st, props, proto, length, arg_count)
      case eligible {
        False -> None
        True -> {
          let new_length = length + arg_count
          let st =
            rt_store.cell_set(
              st,
              h,
              SObject(
                ..cell,
                kind: ArrayObj(new_length),
                elements: elements.write_list(els, length, args),
              ),
            )
          Some(#(new_length, st))
        }
      }
    }
    _ -> None
  }
}

@external(erlang, "arc_rt_array_ffi", "index_range_plain")
fn index_range_plain(
  st: Agent,
  props: PropMap(Property),
  proto: Option(Handle),
  start: Int,
  count: Int,
) -> Bool

pub fn hole_is_inherited(
  st: Agent,
  proto: Option(Handle),
  idx: Int,
) -> #(Bool, Agent) {
  use <- bool.guard(elements.lacks_index(st, proto, idx), #(False, st))
  case proto {
    None -> #(False, st)
    Some(proto_h) ->
      case rt_store.cell_get(st, proto_h) {
        SObject(kind: ProxyObj(..), ..) -> #(True, st)
        _ -> rt_obj.has_prop(st, mk_object(proto_h), key.index(idx))
      }
  }
}

fn array_join(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  use this, _h, length, st <- require_array(st, this)
  let sep_val = case args {
    [v, ..] ->
      case classify(v) {
        KUndef -> mk_string(",")
        _ -> v
      }
    [] -> mk_string(",")
  }
  let #(separator, st) = rt_val.to_js_string(st, sep_val)
  use <- within_budget(st, length)
  case join_plain(st, this, length, separator) {
    Joined(s) -> #(s, st)
    TooLong -> rt_val.throw_range_error(st, "Invalid string length")
    JoinMiss -> {
      let separator = js_string.text(separator)
      let #(joined, st) = join_elements(st, this, 0, length, separator, [])
      #(mk_string(joined), st)
    }
    JoinedUntil(idx, texts_rev) -> {
      let separator = js_string.text(separator)
      let #(joined, st) =
        join_elements(st, this, idx, length, separator, texts_rev)
      #(mk_string(joined), st)
    }
  }
}

type PlainJoin {
  Joined(JsVal)
  TooLong
  JoinMiss
  JoinedUntil(idx: Int, texts_rev: List(String))
}

// of an array without holes whose elements are all primitives
fn join_plain(
  st: Agent,
  this: JsVal,
  length: Int,
  separator: JsVal,
) -> PlainJoin {
  let joined = {
    use #(elements, proto) <- option.then(dense_snapshot(st, this))
    case elements {
      NoElements ->
        case index_range_plain(st, prop_map.new(), proto, 0, length) {
          True -> Some(join_nothing(length, separator, limits.max_string_bytes))
          False -> None
        }
      _ if length > long_join ->
        Some(join_long(elements, length, separator, limits.max_string_bytes))
      _ ->
        elements.dense_list(elements, length)
        |> option.map(join_values(_, separator, limits.max_string_bytes))
    }
  }
  option.unwrap(joined, JoinMiss)
}

const long_join = 1024

@external(erlang, "arc_rt_array_ffi", "join")
fn join_values(
  values: List(JsVal),
  separator: JsVal,
  max_bytes: Int,
) -> PlainJoin

@external(erlang, "arc_rt_array_ffi", "join_nothing")
fn join_nothing(length: Int, separator: JsVal, max_bytes: Int) -> PlainJoin

@external(erlang, "arc_rt_array_ffi", "join_long")
fn join_long(
  elements: JsElements,
  length: Int,
  separator: JsVal,
  max_bytes: Int,
) -> PlainJoin

fn finish_join(
  st: Agent,
  acc: List(String),
  separator: String,
) -> #(String, Agent) {
  case limits.join(list.reverse(acc), separator) {
    Ok(joined) -> #(joined, st)
    Error(Nil) -> rt_val.throw_range_error(st, "Invalid string length")
  }
}

fn join_elements(
  st: Agent,
  this: JsVal,
  idx: Int,
  length: Int,
  separator: String,
  acc: List(String),
) -> #(String, Agent) {
  case dense_snapshot(st, this) {
    Some(#(els, proto)) ->
      join_elements_snapshot(st, this, els, proto, idx, length, separator, acc)
    None -> join_elements_generic(st, this, idx, length, separator, acc)
  }
}

fn join_elements_snapshot(
  st: Agent,
  this: JsVal,
  els: JsElements,
  proto: Option(Handle),
  idx: Int,
  length: Int,
  separator: String,
  acc: List(String),
) -> #(String, Agent) {
  case idx >= length {
    True -> finish_join(st, acc, separator)
    False ->
      case elements.get_option(els, idx) {
        Some(v) ->
          case classify(v) {
            KUndef | KNull ->
              join_elements_snapshot(
                st,
                this,
                els,
                proto,
                idx + 1,
                length,
                separator,
                ["", ..acc],
              )
            // object tostring may run user code, so bail to the generic path
            KHandle(_) ->
              join_elements_generic(st, this, idx, length, separator, acc)
            _ -> {
              let #(s, st) = rt_val.to_string(st, v)
              join_elements_snapshot(
                st,
                this,
                els,
                proto,
                idx + 1,
                length,
                separator,
                [s, ..acc],
              )
            }
          }
        None -> {
          let #(inherited, st) = hole_is_inherited(st, proto, idx)
          case inherited {
            False ->
              join_elements_snapshot(
                st,
                this,
                els,
                proto,
                idx + 1,
                length,
                separator,
                ["", ..acc],
              )
            True -> join_elements_generic(st, this, idx, length, separator, acc)
          }
        }
      }
  }
}

fn join_elements_generic(
  st: Agent,
  this: JsVal,
  idx: Int,
  length: Int,
  separator: String,
  acc: List(String),
) -> #(String, Agent) {
  case idx >= length {
    True -> finish_join(st, acc, separator)
    False -> {
      let #(v, st) = rt_abstract_ops.get_index(st, this, idx)
      case classify(v) {
        KUndef | KNull ->
          join_elements_generic(st, this, idx + 1, length, separator, [
            "",
            ..acc
          ])
        _ -> {
          let #(s, st) = rt_val.to_string(st, v)
          join_elements_generic(st, this, idx + 1, length, separator, [s, ..acc])
        }
      }
    }
  }
}

fn array_push(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  case push(st, this, args) {
    Pushed(new_length, st) -> #(mk_int(new_length), st)
    PushMiss -> push_general(st, this, args)
  }
}

type Push {
  Pushed(Int, Agent)
  PushMiss
}

@external(erlang, "arc_rt_array_ffi", "push")
fn push(st: Agent, this: JsVal, args: List(JsVal)) -> Push

fn push_general(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  let dense = case classify(this), args {
    KHandle(h), [_, ..] -> push_dense(st, h, rt_store.cell_get(st, h), args)
    _, _ -> None
  }
  case dense {
    Some(#(new_length, st)) -> #(mk_int(new_length), st)
    None -> {
      use _this, h, length, st <- require_array(st, this)
      use <- guard_safe_length(st, length + list.length(args))
      let #(new_length, st) = push_generic(st, h, length, args)
      #(mk_int(new_length), st)
    }
  }
}

fn push_generic(
  st: Agent,
  h: Handle,
  length: Int,
  args: List(JsVal),
) -> #(Int, Agent) {
  case args {
    [] -> {
      let is_real_array = case rt_store.cell_get(st, h) {
        SObject(kind: ArrayObj(..), ..) -> True
        _ -> False
      }
      use <- bool.lazy_guard(is_real_array && length > max_array_length, fn() {
        rt_val.throw_range_error(st, "Invalid array length")
      })
      let st = generic_set_length(st, h, length)
      #(length, st)
    }
    [val, ..rest] -> {
      let st = generic_set_index(st, h, length, val)
      push_generic(st, h, length + 1, rest)
    }
  }
}

fn array_pop(st: Agent, this: JsVal, _args: List(JsVal)) -> #(JsVal, Agent) {
  case pop(st, this) {
    Popped(val, st) -> #(val, st)
    PopMiss -> pop_general(st, this)
  }
}

type Pop {
  Popped(JsVal, Agent)
  PopMiss
}

@external(erlang, "arc_rt_array_ffi", "pop")
fn pop(st: Agent, this: JsVal) -> Pop

fn pop_general(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  use _this, h, length, st <- require_array(st, this)
  case length == 0 {
    True -> #(mk_undefined(), generic_set_length(st, h, 0))
    False -> {
      let new_len = length - 1
      let dense = {
        use els, len <- with_plain_elements(st, h, length, new_len, length)
        #(elements.truncate(els, len - 1), len - 1, elements.get(els, len - 1))
      }
      case dense {
        Some(#(val, st)) -> #(val, st)
        None -> {
          let #(val, st) = generic_get(st, h, new_len)
          let st = generic_delete_index(st, h, new_len)
          #(val, generic_set_length(st, h, new_len))
        }
      }
    }
  }
}

fn array_shift(st: Agent, this: JsVal, _args: List(JsVal)) -> #(JsVal, Agent) {
  use _this, h, length, st <- require_array(st, this)
  case length == 0 {
    True -> #(mk_undefined(), generic_set_length(st, h, 0))
    False -> {
      let dense = {
        use els, len <- with_plain_elements(st, h, length, 0, length)
        let first = elements.get(els, 0)
        let els =
          elements.splice(els, len, 0, 1, []) |> elements.truncate(len - 1)
        #(els, len - 1, first)
      }
      case dense {
        Some(#(first, st)) -> #(first, st)
        None -> {
          let #(val, st) = generic_get(st, h, 0)
          let st =
            move_range(st, h, 1, length, Ascending, -1, limits.max_iteration)
          let st = generic_delete_index(st, h, length - 1)
          #(val, generic_set_length(st, h, length - 1))
        }
      }
    }
  }
}

fn move_range(
  st: Agent,
  h: Handle,
  k: Int,
  stop: Int,
  dir: Direction,
  delta: Int,
  fuel: Int,
) -> Agent {
  let done = case dir {
    Ascending -> k >= stop
    Descending -> k < stop
  }
  case done {
    True -> st
    False -> {
      check_budget(st, fuel <= 0)
      let step = step_of(dir)
      let to = k + delta
      let #(has_k, st) = generic_has_op(st, h, k)
      let st = case has_k {
        True -> {
          let #(val, st) = generic_get(st, h, k)
          generic_set_index(st, h, to, val)
        }
        False -> generic_delete_index(st, h, to)
      }
      move_range(st, h, k + step, stop, dir, delta, fuel - 1)
    }
  }
}

fn array_unshift(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  use this, h, length, st <- require_array(st, this)
  let arg_count = list.length(args)
  let new_len = length + arg_count
  // step 5 runs even with no args, which is observable
  use <- bool.lazy_guard(arg_count == 0, fn() {
    case classify(this) {
      KHandle(_) | KStr(_) -> #(
        mk_int(new_len),
        generic_set_length(st, h, new_len),
      )
      _ -> #(mk_int(new_len), st)
    }
  })
  use <- guard_safe_length(st, new_len)
  let dense = {
    use els, len <- with_plain_elements(st, h, length, 0, new_len)
    #(elements.splice(els, len, 0, 0, args), len + arg_count, Nil)
  }
  case dense {
    Some(#(Nil, st)) -> #(mk_int(new_len), st)
    None -> {
      let st =
        move_range(
          st,
          h,
          length - 1,
          0,
          Descending,
          arg_count,
          limits.max_iteration,
        )
      let st = write_list_at(st, h, 0, args)
      #(mk_int(new_len), generic_set_length(st, h, new_len))
    }
  }
}

fn write_list_at(st: Agent, h: Handle, idx: Int, vals: List(JsVal)) -> Agent {
  case vals {
    [] -> st
    [v, ..rest] ->
      write_list_at(generic_set_index(st, h, idx, v), h, idx + 1, rest)
  }
}

fn array_slice(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  let array_proto = st.realm.array.prototype
  use this, _h, length, st <- require_array(st, this)
  let #(start, st) =
    rt_abstract_ops.relative_index(st, helpers.arg_at(args, 0), length, 0)
  let #(end, st) =
    rt_abstract_ops.relative_index(st, helpers.arg_at(args, 1), length, length)
  let count = int.max(end - start, 0)
  let #(species, st) = array_species_create(st, this, count)
  case species {
    None -> {
      let #(copied, st) = copy_range(st, this, start, 0, count, elements.new())
      alloc_array(st, count, copied, array_proto)
    }
    Some(target) -> {
      let st =
        copy_range_to_species(
          st,
          this,
          start,
          target,
          0,
          count,
          limits.max_iteration,
        )
      #(mk_object(target), generic_set_length(st, target, count))
    }
  }
}

fn copy_range_dense(
  st: Agent,
  src: JsVal,
  src_idx: Int,
  dst_idx: Int,
  remaining: Int,
  dst: JsElements,
) -> #(JsElements, Agent) {
  check_budget(st, remaining > limits.max_iteration)
  case remaining <= 0 {
    True -> #(dst, st)
    False -> {
      let #(val, st) = rt_abstract_ops.get_index(st, src, src_idx)
      copy_range_dense(
        st,
        src,
        src_idx + 1,
        dst_idx + 1,
        remaining - 1,
        elements.set(dst, dst_idx, val),
      )
    }
  }
}

fn copy_range(
  st: Agent,
  src: JsVal,
  src_idx: Int,
  dst_idx: Int,
  remaining: Int,
  dst: JsElements,
) -> #(JsElements, Agent) {
  copy_range_fueled(
    st,
    src,
    src_idx,
    dst_idx,
    remaining,
    dst,
    limits.max_iteration,
  )
}

fn copy_range_fueled(
  st: Agent,
  src: JsVal,
  src_idx: Int,
  dst_idx: Int,
  remaining: Int,
  dst: JsElements,
  fuel: Int,
) -> #(JsElements, Agent) {
  check_budget(st, fuel <= 0 && remaining > 0)
  case dense_snapshot(st, src) {
    Some(#(els, proto)) ->
      case elements.range_list(els, src_idx, remaining) {
        Some(vals) -> #(elements.write_list(dst, dst_idx, vals), st)
        None ->
          copy_range_snapshot(
            st,
            src,
            els,
            proto,
            src_idx,
            dst_idx,
            remaining,
            dst,
            fuel,
          )
      }
    None -> copy_range_generic(st, src, src_idx, dst_idx, remaining, dst, fuel)
  }
}

fn copy_range_snapshot(
  st: Agent,
  src: JsVal,
  els: JsElements,
  proto: Option(Handle),
  src_idx: Int,
  dst_idx: Int,
  remaining: Int,
  dst: JsElements,
  fuel: Int,
) -> #(JsElements, Agent) {
  check_budget(st, fuel <= 0 && remaining > 0)
  case remaining <= 0 {
    True -> #(dst, st)
    False ->
      case elements.get_option(els, src_idx) {
        Some(val) ->
          copy_range_snapshot(
            st,
            src,
            els,
            proto,
            src_idx + 1,
            dst_idx + 1,
            remaining - 1,
            elements.set(dst, dst_idx, val),
            fuel - 1,
          )
        None -> {
          let end = src_idx + remaining
          let gap = elements.after_gap(st, src, src_idx, end, 1) - src_idx
          let #(inherited, st) = case gap {
            0 -> hole_is_inherited(st, proto, src_idx)
            _ -> #(False, st)
          }
          let gap = int.max(gap, 1)
          case inherited {
            False ->
              copy_range_snapshot(
                st,
                src,
                els,
                proto,
                src_idx + gap,
                dst_idx + gap,
                remaining - gap,
                dst,
                fuel - 1,
              )
            True ->
              copy_range_generic(
                st,
                src,
                src_idx,
                dst_idx,
                remaining,
                dst,
                fuel,
              )
          }
        }
      }
  }
}

fn copy_range_generic(
  st: Agent,
  src: JsVal,
  src_idx: Int,
  dst_idx: Int,
  remaining: Int,
  dst: JsElements,
  fuel: Int,
) -> #(JsElements, Agent) {
  check_budget(st, fuel <= 0 && remaining > 0)
  case remaining <= 0 {
    True -> #(dst, st)
    False -> {
      let #(maybe_val, st) = get_index_if_present(st, src, src_idx)
      case maybe_val {
        Some(val) ->
          copy_range_generic(
            st,
            src,
            src_idx + 1,
            dst_idx + 1,
            remaining - 1,
            elements.set(dst, dst_idx, val),
            fuel - 1,
          )
        None ->
          copy_range_generic(
            st,
            src,
            src_idx + 1,
            dst_idx + 1,
            remaining - 1,
            dst,
            fuel - 1,
          )
      }
    }
  }
}

fn array_concat(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  let array_proto = st.realm.array.prototype
  use this, _this_h, st <- require_object(st, this)
  let #(species, st) = array_species_create(st, this, 0)
  let all_items = [this, ..args]
  case species {
    None -> {
      let #(#(elems, total), st) =
        concat_items(st, all_items, elements.new(), 0)
      alloc_array(st, total, elems, array_proto)
    }
    Some(target) -> {
      let #(total, st) = concat_items_species(st, all_items, target, 0)
      let st = generic_set_length(st, target, total)
      #(mk_object(target), st)
    }
  }
}

fn concat_items(
  st: Agent,
  items: List(JsVal),
  elems: JsElements,
  pos: Int,
) -> #(#(JsElements, Int), Agent) {
  case items {
    [] -> #(#(elems, pos), st)
    [item, ..rest] -> {
      let #(#(elems, pos), st) = concat_item(st, elems, pos, item)
      concat_items(st, rest, elems, pos)
    }
  }
}

fn concat_item(
  st: Agent,
  elems: JsElements,
  pos: Int,
  item: JsVal,
) -> #(#(JsElements, Int), Agent) {
  let #(spreadable, st) = is_concat_spreadable(st, item)
  case spreadable, classify(item) {
    True, KHandle(h) -> {
      let #(length, st) = object_length(st, h)
      use <- bool.lazy_guard(pos + length > limits.max_safe_integer, fn() {
        rt_val.throw_type_error(st, "Array length exceeds maximum safe integer")
      })
      let #(copied, st) = copy_range(st, item, 0, pos, length, elems)
      #(#(copied, pos + length), st)
    }
    _, _ -> {
      use <- bool.lazy_guard(pos >= limits.max_safe_integer, fn() {
        rt_val.throw_type_error(st, "Array length exceeds maximum safe integer")
      })
      #(#(elements.set(elems, pos, item), pos + 1), st)
    }
  }
}

fn concat_items_species(
  st: Agent,
  items: List(JsVal),
  target: Handle,
  pos: Int,
) -> #(Int, Agent) {
  case items {
    [] -> #(pos, st)
    [item, ..rest] -> {
      let #(spreadable, st) = is_concat_spreadable(st, item)
      case spreadable, classify(item) {
        True, KHandle(h) -> {
          let #(length, st) = object_length(st, h)
          use <- bool.lazy_guard(pos + length > limits.max_safe_integer, fn() {
            rt_val.throw_type_error(
              st,
              "Array length exceeds maximum safe integer",
            )
          })
          let st =
            copy_range_to_species(
              st,
              item,
              0,
              target,
              pos,
              length,
              limits.max_iteration,
            )
          concat_items_species(st, rest, target, pos + length)
        }
        _, _ -> {
          use <- bool.lazy_guard(pos >= limits.max_safe_integer, fn() {
            rt_val.throw_type_error(
              st,
              "Array length exceeds maximum safe integer",
            )
          })
          let st = write_species_element(st, target, pos, item)
          concat_items_species(st, rest, target, pos + 1)
        }
      }
    }
  }
}

fn is_concat_spreadable(st: Agent, item: JsVal) -> #(Bool, Agent) {
  case classify(item) {
    KHandle(_) -> {
      let #(flag, st) =
        rt_obj.get_prop(st, item, names.symbol_is_concat_spreadable)
      case classify(flag) {
        KUndef -> #(rt_abstract_ops.is_array(st, item), st)
        _ -> #(rt_val.to_boolean(flag), st)
      }
    }
    _ -> #(False, st)
  }
}

fn array_species_create(
  st: Agent,
  original: JsVal,
  length: Int,
) -> #(Option(Handle), Agent) {
  let #(species, st) = case classify(original) {
    KHandle(h) ->
      case intrinsic_species(st, rt_store.cell_get(st, h)) {
        True -> #(None, st)
        False -> species_general(st, original, length)
      }
    _ -> #(None, st)
  }
  case species {
    None if length > max_array_length ->
      rt_val.throw_range_error(st, "Invalid array length")
    _ -> #(species, st)
  }
}

fn intrinsic_species(st: Agent, cell: Cell) -> Bool {
  let array = st.realm.array
  case cell {
    SObject(kind: ArrayObj(_), proto: Some(p), props:, ..) ->
      p == array.prototype
      && !prop_map.has_key(props, names.constructor)
      && common.species_intact(st, array)
    _ -> False
  }
}

fn species_general(
  st: Agent,
  original: JsVal,
  length: Int,
) -> #(Option(Handle), Agent) {
  case classify(original) {
    KHandle(_) -> {
      case rt_abstract_ops.is_array(st, original) {
        False -> #(None, st)
        True -> {
          let #(ctor, st) = rt_obj.get_prop(st, original, names.constructor)
          // other realm %Array% gives undefined, species never read
          let ctor = case classify(ctor) {
            KHandle(ctor_h) ->
              case is_foreign_array_ctor(st, ctor_h) {
                True -> mk_undefined()
                False -> ctor
              }
            _ -> ctor
          }
          let #(ctor, st) = case classify(ctor) {
            KHandle(_) -> {
              let #(species, st) =
                rt_obj.get_prop(st, ctor, names.symbol_species)
              case classify(species) {
                KNull -> #(mk_undefined(), st)
                _ -> #(species, st)
              }
            }
            _ -> #(ctor, st)
          }
          case classify(ctor) {
            KUndef -> #(None, st)
            KHandle(ctor_h) -> {
              let realm_array_ctor = st.realm.array.constructor
              case ctor_h == realm_array_ctor {
                True -> #(None, st)
                False -> species_construct(st, ctor, length)
              }
            }
            _ -> species_construct(st, ctor, length)
          }
        }
      }
    }
    _ -> #(None, st)
  }
}

fn is_foreign_array_ctor(st: Agent, ctor: Handle) -> Bool {
  ctor != st.realm.array.constructor
  && list.any(rt_store.realms(st), fn(r) { r.array.constructor == ctor })
}

fn species_construct(
  st: Agent,
  ctor: JsVal,
  length: Int,
) -> #(Option(Handle), Agent) {
  case rt_call.is_constructor(st, ctor) {
    False ->
      rt_val.throw_type_error(st, "Species constructor is not a constructor")
    True -> {
      let #(created, st) = rt_call.construct(st, ctor, [mk_int(length)], ctor)
      #(Some(created), st)
    }
  }
}

// what writing one after the other leaves, when target is an array that takes them all as
// plain data: no property of its own is in the way, and its length can grow
fn write_side_by_side(
  st: Agent,
  target: Handle,
  from: Int,
  vals: List(JsVal),
  count: Int,
) -> Option(Agent) {
  use <- bool.guard(count == 0, Some(st))
  case rt_store.cell_get(st, target) {
    SObject(
      kind: ArrayObj(length:),
      props:,
      elements: els,
      extensible: integrity.True,
      ..,
    ) as cell
      if from + count <= max_array_length
    -> {
      let takes_all =
        index_range_plain(st, props, None, from, count)
        && !prop_map.has_key(props, names.length)
      use <- bool.guard(!takes_all, None)
      let kind = ArrayObj(int.max(length, from + count))
      let elements = elements.write_list(els, from, vals)
      Some(rt_store.cell_set(st, target, SObject(..cell, kind:, elements:)))
    }
    _ -> None
  }
}

pub fn write_species_element(
  st: Agent,
  target: Handle,
  idx: Int,
  val: JsVal,
) -> Agent {
  case rt_store.cell_get(st, target) {
    // where no property is in its way
    SObject(
      kind: ArrayObj(length:),
      props:,
      elements: els,
      extensible: integrity.True,
      ..,
    ) as cell
      if idx < max_array_length
    ->
      case prop_map.is_empty(props) {
        True -> {
          let kind = ArrayObj(int.max(length, idx + 1))
          let elements = elements.set(els, idx, val)
          rt_store.cell_set(st, target, SObject(..cell, kind:, elements:))
        }
        False -> define_species_element(st, target, idx, val)
      }
    _ -> define_species_element(st, target, idx, val)
  }
}

fn define_species_element(
  st: Agent,
  target: Handle,
  idx: Int,
  val: JsVal,
) -> Agent {
  let desc =
    ParsedDesc(
      value: Some(val),
      get: None,
      set: None,
      writable: Some(True),
      enumerable: Some(True),
      configurable: Some(True),
    )
  let #(ok, st) = rt_obj.define_own_prop(st, target, key.index(idx), desc)
  case ok {
    True -> st
    False ->
      rt_val.throw_type_error(
        st,
        "Cannot define property " <> int.to_string(idx) <> " on object",
      )
  }
}

fn copy_range_to_species(
  st: Agent,
  src: JsVal,
  src_idx: Int,
  target: Handle,
  dst_idx: Int,
  remaining: Int,
  fuel: Int,
) -> Agent {
  check_budget(st, fuel <= 0 && remaining > 0)
  let all_at_once = {
    use #(els, _proto) <- option.then(dense_snapshot(st, src))
    use vals <- option.then(elements.range_list(els, src_idx, remaining))
    write_side_by_side(st, target, dst_idx, vals, remaining)
  }
  use <- option.lazy_unwrap(all_at_once)
  copy_each_to_species(st, src, src_idx, target, dst_idx, remaining, fuel)
}

fn copy_each_to_species(
  st: Agent,
  src: JsVal,
  src_idx: Int,
  target: Handle,
  dst_idx: Int,
  remaining: Int,
  fuel: Int,
) -> Agent {
  check_budget(st, fuel <= 0 && remaining > 0)
  case remaining <= 0 {
    True -> st
    False -> {
      let #(maybe_val, st) = get_index_if_present(st, src, src_idx)
      let st = case maybe_val {
        None -> st
        Some(val) -> write_species_element(st, target, dst_idx, val)
      }
      copy_each_to_species(
        st,
        src,
        src_idx + 1,
        target,
        dst_idx + 1,
        remaining - 1,
        fuel - 1,
      )
    }
  }
}

fn array_reverse(
  st: Agent,
  this: JsVal,
  _args: List(JsVal),
) -> #(JsVal, Agent) {
  use this, h, length, st <- require_array(st, this)
  let dense = {
    use els, len <- with_plain_elements(st, h, length, 0, length)
    #(elements.reverse_range(els, len), len, Nil)
  }
  case dense {
    Some(#(Nil, st)) -> #(this, st)
    None -> #(this, reverse_generic(st, h, 0, length - 1, limits.max_iteration))
  }
}

fn reverse_generic(st: Agent, h: Handle, lo: Int, hi: Int, fuel: Int) -> Agent {
  case lo >= hi {
    True -> st
    False -> {
      check_budget(st, fuel <= 0)
      let obj = mk_object(h)
      let #(lo_val, st) = get_index_if_present(st, obj, lo)
      let #(hi_val, st) = get_index_if_present(st, obj, hi)
      let st = case lo_val, hi_val {
        Some(lo_v), Some(hi_v) -> {
          let st = generic_set_index(st, h, lo, hi_v)
          generic_set_index(st, h, hi, lo_v)
        }
        None, Some(hi_v) -> {
          let st = generic_set_index(st, h, lo, hi_v)
          generic_delete_index(st, h, hi)
        }
        Some(lo_v), None -> {
          let st = generic_delete_index(st, h, lo)
          generic_set_index(st, h, hi, lo_v)
        }
        None, None -> st
      }
      reverse_generic(st, h, lo + 1, hi - 1, fuel - 1)
    }
  }
}

fn array_fill(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  use this, h, length, st <- require_array(st, this)
  let fill_val = helpers.first_arg_or_undefined(args)
  let #(start, st) =
    rt_abstract_ops.relative_index(st, helpers.arg_at(args, 1), length, 0)
  let #(end, st) =
    rt_abstract_ops.relative_index(st, helpers.arg_at(args, 2), length, length)
  use <- within_budget(st, end - start)
  let dense = {
    use els, len <- with_plain_elements(st, h, length, start, end)
    #(elements.fill_range(els, start, end, fill_val), len, Nil)
  }
  case dense {
    Some(#(Nil, st)) -> #(this, st)
    None -> #(this, fill_generic(st, h, start, end, fill_val))
  }
}

fn fill_generic(st: Agent, h: Handle, idx: Int, end: Int, val: JsVal) -> Agent {
  case idx >= end {
    True -> st
    False ->
      fill_generic(generic_set_index(st, h, idx, val), h, idx + 1, end, val)
  }
}

fn array_at(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  use this, _h, length, st <- require_array(st, this)
  let #(raw, st) = rt_val.to_integer_or_infinity(st, helpers.arg_at(args, 0))
  let idx = case raw < 0 {
    True -> length + raw
    False -> raw
  }
  case idx < 0 || idx >= length {
    True -> #(mk_undefined(), st)
    False -> rt_abstract_ops.get_index(st, this, idx)
  }
}

fn array_index_of(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  use <- plain_array_search(st, this, args, Strict, mk_int)
  forward_search_driver(st, this, args, Strict, SkipHoles, mk_int)
}

fn array_includes(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  use <- plain_array_search(st, this, args, SameValueZero, fn(found) {
    mk_bool(found >= 0)
  })
  forward_search_driver(st, this, args, SameValueZero, VisitHoles, fn(found) {
    mk_bool(found >= 0)
  })
}

/// includes over a plain array without holes
pub fn plain_includes(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> Option(JsVal) {
  case scan_plain_array(st, this, args, SameValueZero) {
    Match(_) -> Some(mk_bool(True))
    Absent -> Some(mk_bool(False))
    HoleAt(_) -> None
  }
}

/// indexOf over a plain array without holes
pub fn plain_index_of(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> Option(JsVal) {
  case scan_plain_array(st, this, args, Strict) {
    Match(i) -> Some(mk_int(i))
    Absent -> Some(mk_int(-1))
    HoleAt(_) -> None
  }
}

// with a plain array without holes and no start that is an object, nothing can
// run user code
fn plain_array_search(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
  eq: EqMode,
  wrap: fn(Int) -> JsVal,
  otherwise: fn() -> #(JsVal, Agent),
) -> #(JsVal, Agent) {
  case scan_plain_array(st, this, args, eq) {
    Match(i) -> #(wrap(i), st)
    Absent -> #(wrap(-1), st)
    HoleAt(_) -> otherwise()
  }
}

fn forward_search_driver(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
  eq: EqMode,
  hole_mode: HoleMode,
  wrap: fn(Int) -> JsVal,
) -> #(JsVal, Agent) {
  use this, _h, length, st <- require_array(st, this)
  use <- bool.guard(length == 0, #(wrap(-1), st))
  let search = helpers.first_arg_or_undefined(args)
  let #(from, st) = rt_val.to_integer_or_infinity(st, helpers.arg_at(args, 1))
  let start = case from < 0 {
    True -> int.max(length + from, 0)
    False -> from
  }
  let #(found, st) =
    search_forward(
      st,
      this,
      start,
      length,
      search,
      eq,
      hole_mode,
      limits.max_iteration,
    )
  #(wrap(found), st)
}

fn array_last_index_of(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  use this, _h, length, st <- require_array(st, this)
  use <- bool.guard(length == 0, #(mk_int(-1), st))
  let search = helpers.first_arg_or_undefined(args)
  // checked by arg count, so an explicit undefined gives 0
  let #(from, st) = case args {
    [_, f, ..] -> rt_val.to_integer_or_infinity(st, f)
    _ -> #(length - 1, st)
  }
  let start = case from < 0 {
    True -> length + from
    False -> int.min(from, length - 1)
  }
  let #(found, st) =
    search_backward(st, this, start, search, limits.max_iteration)
  #(mk_int(found), st)
}

type EqMode {
  Strict
  SameValueZero
}

fn eq_apply(eq: EqMode, a: JsVal, b: JsVal) -> Bool {
  case eq {
    Strict -> rt_val.strict_eq(a, b)
    SameValueZero -> rt_val.same_value_zero(a, b)
  }
}

type Scan {
  Match(Int)
  HoleAt(Int)
  Absent
}

@external(erlang, "arc_rt_array_ffi", "scan_forward")
fn scan_forward(
  els: JsElements,
  search: JsVal,
  idx: Int,
  end: Int,
  eq: EqMode,
) -> Scan

@external(erlang, "arc_rt_array_ffi", "scan_plain_array")
fn scan_plain_array(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
  eq: EqMode,
) -> Scan

@external(erlang, "arc_rt_array_ffi", "scan_backward")
fn scan_backward(els: JsElements, search: JsVal, idx: Int, eq: EqMode) -> Scan

fn search_forward(
  st: Agent,
  this: JsVal,
  idx: Int,
  length: Int,
  search: JsVal,
  eq: EqMode,
  hole_mode: HoleMode,
  fuel: Int,
) -> #(Int, Agent) {
  case dense_snapshot(st, this) {
    Some(#(els, proto)) ->
      search_forward_snapshot(
        st,
        this,
        els,
        proto,
        idx,
        length,
        search,
        eq,
        hole_mode,
        fuel,
      )
    None ->
      search_forward_generic(st, this, idx, length, search, eq, hole_mode, fuel)
  }
}

fn search_forward_snapshot(
  st: Agent,
  this: JsVal,
  els: JsElements,
  proto: Option(Handle),
  idx: Int,
  length: Int,
  search: JsVal,
  eq: EqMode,
  hole_mode: HoleMode,
  fuel: Int,
) -> #(Int, Agent) {
  case scan_forward(els, search, idx, length, eq) {
    Match(i) -> #(i, st)
    Absent -> #(-1, st)
    HoleAt(i) -> {
      let fuel = fuel - { i - idx }
      check_budget(st, fuel <= 0)
      let next = case hole_mode {
        SkipHoles -> elements.after_gap(st, this, i, length, 1)
        VisitHoles -> i
      }
      let #(inherited, st) = case next == i {
        True -> hole_is_inherited(st, proto, i)
        False -> #(False, st)
      }
      let matched = case inherited, hole_mode {
        False, VisitHoles -> eq_apply(eq, mk_undefined(), search)
        _, _ -> False
      }
      case inherited, matched {
        True, _ ->
          search_forward_generic(
            st,
            this,
            i,
            length,
            search,
            eq,
            hole_mode,
            fuel,
          )
        False, True -> #(i, st)
        False, False ->
          search_forward_snapshot(
            st,
            this,
            els,
            proto,
            int.max(next, i + 1),
            length,
            search,
            eq,
            hole_mode,
            fuel - 1,
          )
      }
    }
  }
}

fn search_forward_generic(
  st: Agent,
  this: JsVal,
  idx: Int,
  length: Int,
  search: JsVal,
  eq: EqMode,
  hole_mode: HoleMode,
  fuel: Int,
) -> #(Int, Agent) {
  check_budget(st, fuel <= 0 && idx < length)
  case idx >= length {
    True -> #(-1, st)
    False -> {
      let #(maybe_val, st) = case hole_mode {
        SkipHoles -> get_index_if_present(st, this, idx)
        VisitHoles -> {
          let #(v, st) = rt_abstract_ops.get_index(st, this, idx)
          #(Some(v), st)
        }
      }
      let matched = case maybe_val {
        Some(val) -> eq_apply(eq, val, search)
        None -> False
      }
      case matched {
        True -> #(idx, st)
        False ->
          search_forward_generic(
            st,
            this,
            idx + 1,
            length,
            search,
            eq,
            hole_mode,
            fuel - 1,
          )
      }
    }
  }
}

fn search_backward(
  st: Agent,
  this: JsVal,
  idx: Int,
  search: JsVal,
  fuel: Int,
) -> #(Int, Agent) {
  case dense_snapshot(st, this) {
    Some(#(els, proto)) ->
      search_backward_snapshot(st, this, els, proto, idx, search, fuel)
    None -> search_backward_generic(st, this, idx, search, fuel)
  }
}

fn search_backward_snapshot(
  st: Agent,
  this: JsVal,
  els: JsElements,
  proto: Option(Handle),
  idx: Int,
  search: JsVal,
  fuel: Int,
) -> #(Int, Agent) {
  case scan_backward(els, search, idx, Strict) {
    Match(i) -> #(i, st)
    Absent -> #(-1, st)
    HoleAt(i) -> {
      let fuel = fuel - { idx - i }
      check_budget(st, fuel <= 0)
      let next = elements.after_gap(st, this, i, -1, -1)
      let #(inherited, st) = case next == i {
        True -> hole_is_inherited(st, proto, i)
        False -> #(False, st)
      }
      case inherited {
        True -> search_backward_generic(st, this, i, search, fuel)
        False ->
          search_backward_snapshot(
            st,
            this,
            els,
            proto,
            int.min(next, i - 1),
            search,
            fuel - 1,
          )
      }
    }
  }
}

fn search_backward_generic(
  st: Agent,
  this: JsVal,
  idx: Int,
  search: JsVal,
  fuel: Int,
) -> #(Int, Agent) {
  check_budget(st, fuel <= 0 && idx >= 0)
  case idx < 0 {
    True -> #(-1, st)
    False -> {
      let #(maybe_val, st) = get_index_if_present(st, this, idx)
      case maybe_val {
        None -> search_backward_generic(st, this, idx - 1, search, fuel - 1)
        Some(val) ->
          case rt_val.strict_eq(val, search) {
            True -> #(idx, st)
            False ->
              search_backward_generic(st, this, idx - 1, search, fuel - 1)
          }
      }
    }
  }
}

// skip gates each read on hasproperty, visit does a plain get
pub type HoleMode {
  SkipHoles
  VisitHoles
}

type Direction {
  Ascending
  Descending
}

type IndexRange {
  IndexRange(start: Int, stop: Int, step: Int)
}

fn bounds(dir: Direction, length: Int) -> IndexRange {
  case dir {
    Ascending -> IndexRange(start: 0, stop: length, step: 1)
    Descending -> IndexRange(start: length - 1, stop: -1, step: -1)
  }
}

fn step_of(dir: Direction) -> Int {
  case dir {
    Ascending -> 1
    Descending -> -1
  }
}

// calls cb until it answers with something truthy, or falsy when wanted is False
fn iterate_array(
  st: Agent,
  arr: JsVal,
  length: Int,
  dir: Direction,
  cb: elements.Callback,
  hole_mode: HoleMode,
  wanted: Bool,
  cont: fn(FoundAt, Agent) -> #(JsVal, Agent),
) -> #(JsVal, Agent) {
  let IndexRange(start:, stop: end, step:) = bounds(dir, length)
  let fuel = limits.max_iteration
  let #(found, st) =
    iterate_array_loop(st, arr, start, end, step, fuel, cb, hole_mode, wanted)
  cont(found, st)
}

pub fn iterate_array_loop(
  st: Agent,
  arr: JsVal,
  idx: Int,
  end: Int,
  step: Int,
  fuel: Int,
  cb: elements.Callback,
  hole_mode: HoleMode,
  wanted: Bool,
) -> #(FoundAt, Agent) {
  let #(idx, found, st) = case hole_mode {
    // the budget is for elements that are missing
    VisitHoles -> {
      let visit_gaps = fuel >= { end - idx } * step
      elements.find(
        st,
        arr,
        from: idx,
        to: end,
        by: step,
        with: cb,
        visit_gaps:,
      )
    }
    SkipHoles ->
      elements.until(
        st,
        arr,
        from: idx,
        to: end,
        by: step,
        with: cb,
        is: wanted,
      )
  }
  use <- bool.guard(found != NotFound || idx == end, #(found, st))
  check_budget(st, fuel <= 0)
  let #(maybe_elem, st) = probe_index_if_present(st, arr, idx)
  let #(found, st) = case maybe_elem, hole_mode {
    None, SkipHoles -> #(NotFound, st)
    _, _ -> {
      let elem = option.unwrap(maybe_elem, mk_undefined())
      let #(result, st) = cb(st, [elem, mk_int(idx), arr])
      case rt_val.to_boolean(result) == wanted {
        True -> #(Found(elem, idx), st)
        False -> #(NotFound, st)
      }
    }
  }
  use <- bool.guard(found != NotFound, #(found, st))
  let idx = idx + step
  iterate_array_loop(st, arr, idx, end, step, fuel - 1, cb, hole_mode, wanted)
}

pub fn map_dense(
  st: Agent,
  arr: JsVal,
  idx: Int,
  length: Int,
  cb: elements.Callback,
  acc: List(JsVal),
) -> #(JsElements, Agent) {
  let #(idx, acc, st) =
    elements.map(st, arr, from: idx, to: length, with: cb, onto: acc)
  case idx == length {
    True -> #(elements.from_list(list.reverse(acc)), st)
    False ->
      case probe_index_if_present(st, arr, idx) {
        #(Some(elem), st) -> {
          let #(result, st) = cb(st, [elem, mk_int(idx), arr])
          map_dense(st, arr, idx + 1, length, cb, [result, ..acc])
        }
        #(None, st) -> {
          let done = elements.from_list(list.reverse(acc))
          map_sparse(st, arr, idx + 1, length, cb, done)
        }
      }
  }
}

fn map_sparse(
  st: Agent,
  arr: JsVal,
  idx: Int,
  length: Int,
  cb: elements.Callback,
  acc: JsElements,
) -> #(JsElements, Agent) {
  case idx >= length {
    True -> #(acc, st)
    False -> {
      let #(maybe_elem, st) = get_index_if_present(st, arr, idx)
      case maybe_elem {
        Some(elem) -> {
          let #(result, st) = cb(st, [elem, mk_int(idx), arr])
          map_sparse(
            st,
            arr,
            idx + 1,
            length,
            cb,
            elements.set(acc, idx, result),
          )
        }
        None -> {
          let idx = elements.after_gap(st, arr, idx + 1, length, 1)
          map_sparse(st, arr, idx, length, cb, acc)
        }
      }
    }
  }
}

pub fn array_filter_loop(
  st: Agent,
  arr: JsVal,
  idx: Int,
  length: Int,
  cb: elements.Callback,
  kept: List(JsVal),
) -> #(List(JsVal), Agent) {
  let #(idx, kept, st) =
    elements.filter(st, arr, from: idx, to: length, with: cb, onto: kept)
  case idx == length {
    True -> #(kept, st)
    False ->
      case probe_index_if_present(st, arr, idx) {
        #(Some(elem), st) -> {
          let #(result, st) = cb(st, [elem, mk_int(idx), arr])
          let kept = case rt_val.to_boolean(result) {
            True -> [elem, ..kept]
            False -> kept
          }
          array_filter_loop(st, arr, idx + 1, length, cb, kept)
        }
        #(None, st) -> array_filter_loop(st, arr, idx + 1, length, cb, kept)
      }
  }
}

fn array_for_each(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  use this, _h, length, st <- require_array(st, this)
  use call, st <- require_callback(st, args)
  #(mk_undefined(), array_for_each_loop(st, this, 0, length, call))
}

pub fn array_for_each_loop(
  st: Agent,
  arr: JsVal,
  idx: Int,
  length: Int,
  cb: elements.Callback,
) -> Agent {
  let #(idx, st) = elements.each(st, arr, from: idx, to: length, with: cb)
  case idx == length, idx >= limits.max_iteration {
    True, _ -> st
    False, True -> rt_val.throw_range_error(st, iteration_budget_msg)
    False, False -> {
      let st = case probe_index_if_present(st, arr, idx) {
        #(Some(elem), st) -> cb(st, [elem, mk_int(idx), arr]).1
        #(None, st) -> st
      }
      array_for_each_loop(st, arr, idx + 1, length, cb)
    }
  }
}

fn array_map(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  use this, _h, length, st <- require_array(st, this)
  use call, st <- require_callback(st, args)
  let #(species, st) = array_species_create(st, this, length)
  use <- within_budget(st, length)
  case species {
    None -> {
      let #(els, st) = map_dense(st, this, 0, length, call, [])
      finish_array(st, els, length)
    }
    Some(target) -> {
      let #(Nil, st) = {
        use st, elem, idx, Nil <- fold_present(st, this, 0, length, Nil)
        let #(mapped, st) = call(st, [elem, mk_int(idx), this])
        #(Nil, write_species_element(st, target, idx, mapped))
      }
      #(mk_object(target), st)
    }
  }
}

// for a result made by a class of the program, which may look at it from a callback, a
// getter or a proxy, so each value has to be in it before the next one is asked for
fn fold_present(
  st: Agent,
  arr: JsVal,
  idx: Int,
  length: Int,
  acc: acc,
  with step: fn(Agent, JsVal, Int, acc) -> #(acc, Agent),
) -> #(acc, Agent) {
  fold_present_loop(st, arr, idx, length, acc, step, rt_gc.watch(st))
}

fn fold_present_loop(
  st: Agent,
  arr: JsVal,
  idx: Int,
  length: Int,
  acc: acc,
  step: fn(Agent, JsVal, Int, acc) -> #(acc, Agent),
  watch: rt_gc.Watch,
) -> #(acc, Agent) {
  case idx >= length {
    True -> #(acc, st)
    False ->
      case get_index_if_present(st, arr, idx) {
        #(Some(elem), st) -> {
          let #(acc, st) = step(st, elem, idx, acc)
          let #(watch, st) = rt_gc.between_calls(st, watch, held: [], count: 0)
          fold_present_loop(st, arr, idx + 1, length, acc, step, watch)
        }
        #(None, st) -> {
          let idx = elements.after_gap(st, arr, idx + 1, length, 1)
          fold_present_loop(st, arr, idx, length, acc, step, watch)
        }
      }
  }
}

pub fn finish_array(
  st: Agent,
  elements: JsElements,
  length: Int,
) -> #(JsVal, Agent) {
  let array_proto = st.realm.array.prototype
  alloc_array(st, length, elements, array_proto)
}

fn array_filter(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  use this, _h, length, st <- require_array(st, this)
  use call, st <- require_callback(st, args)
  let #(species, st) = array_species_create(st, this, 0)
  use <- within_budget(st, length)
  case species {
    None -> {
      let #(kept_rev, st) = array_filter_loop(st, this, 0, length, call, [])
      realm_ops.new_array(st, list.reverse(kept_rev))
    }
    Some(target) -> {
      let #(_kept, st) = {
        use st, elem, idx, to <- fold_present(st, this, 0, length, 0)
        let #(keep, st) = call(st, [elem, mk_int(idx), this])
        case rt_val.to_boolean(keep) {
          True -> #(to + 1, write_species_element(st, target, to, elem))
          False -> #(to, st)
        }
      }
      #(mk_object(target), st)
    }
  }
}

fn array_every(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  every_some(st, this, args, match_on: False)
}

fn array_some(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  every_some(st, this, args, match_on: True)
}

fn every_some(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
  match_on match_on: Bool,
) -> #(JsVal, Agent) {
  use this, _h, length, st <- require_array(st, this)
  use call, st <- require_callback(st, args)
  use found, st <- iterate_array(
    st,
    this,
    length,
    Ascending,
    call,
    SkipHoles,
    match_on,
  )
  let stopped_early = case found {
    Found(_, _) -> True
    NotFound -> False
  }
  #(mk_bool(stopped_early == match_on), st)
}

fn find_via_predicate(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
  dir: Direction,
  cont: fn(FoundAt, Agent) -> #(JsVal, Agent),
) -> #(JsVal, Agent) {
  use this, _h, length, st <- require_array(st, this)
  use call, st <- require_callback(st, args)
  use found, st <- iterate_array(st, this, length, dir, call, VisitHoles, True)
  cont(found, st)
}

fn array_find(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  use found, st <- find_via_predicate(st, this, args, Ascending)
  case found {
    Found(elem, _) -> #(elem, st)
    NotFound -> #(mk_undefined(), st)
  }
}

fn array_find_index(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  use found, st <- find_via_predicate(st, this, args, Ascending)
  case found {
    Found(_, idx) -> #(mk_int(idx), st)
    NotFound -> #(mk_int(-1), st)
  }
}

fn array_find_last(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  use found, st <- find_via_predicate(st, this, args, Descending)
  case found {
    Found(elem, _) -> #(elem, st)
    NotFound -> #(mk_undefined(), st)
  }
}

fn array_find_last_index(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  use found, st <- find_via_predicate(st, this, args, Descending)
  case found {
    Found(_, idx) -> #(mk_int(idx), st)
    NotFound -> #(mk_int(-1), st)
  }
}

fn array_reduce(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  reduce_directed(st, this, args, Ascending)
}

fn array_reduce_right(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  reduce_directed(st, this, args, Descending)
}

fn reduce_directed(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
  dir: Direction,
) -> #(JsVal, Agent) {
  use this, _h, length, st <- require_array(st, this)
  let cb = helpers.first_arg_or_undefined(args)
  use call <- require_prepared_call(st, cb, mk_undefined())
  let IndexRange(start:, stop: end, step:) = bounds(dir, length)
  let #(has_init, init) = case args {
    [_, v, ..] -> #(True, v)
    _ -> #(False, mk_undefined())
  }
  case has_init {
    True ->
      reduce_directed_loop(
        st,
        this,
        start,
        end,
        call,
        init,
        step,
        limits.max_iteration,
      )
    False -> {
      let #(found, st) =
        find_present(st, this, start, end, dir, limits.max_iteration)
      case found {
        None ->
          rt_val.throw_type_error(
            st,
            "Reduce of empty array with no initial value",
          )
        Some(#(first_idx, first_val)) ->
          reduce_directed_loop(
            st,
            this,
            first_idx + step,
            end,
            call,
            first_val,
            step,
            limits.max_iteration,
          )
      }
    }
  }
}

fn find_present(
  st: Agent,
  this: JsVal,
  idx: Int,
  end: Int,
  dir: Direction,
  fuel: Int,
) -> #(Option(#(Int, JsVal)), Agent) {
  case idx == end {
    True -> #(None, st)
    False -> {
      check_budget(st, fuel <= 0)
      let #(maybe_val, st) = get_index_if_present(st, this, idx)
      case maybe_val {
        Some(val) -> #(Some(#(idx, val)), st)
        None -> find_present(st, this, idx + step_of(dir), end, dir, fuel - 1)
      }
    }
  }
}

pub fn reduce_directed_loop(
  st: Agent,
  arr: JsVal,
  idx: Int,
  end: Int,
  cb: elements.Callback,
  acc: JsVal,
  step: Int,
  fuel: Int,
) -> #(JsVal, Agent) {
  let #(idx, acc, st) =
    elements.reduce(st, arr, from: idx, to: end, by: step, with: cb, onto: acc)
  use <- bool.guard(idx == end, #(acc, st))
  check_budget(st, fuel <= 0)
  let #(acc, st) = case probe_index_if_present(st, arr, idx) {
    #(Some(elem), st) -> cb(st, [acc, elem, mk_int(idx), arr])
    #(None, st) -> #(acc, st)
  }
  reduce_directed_loop(st, arr, idx + step, end, cb, acc, step, fuel - 1)
}

pub fn delete_trailing(st: Agent, h: Handle, idx: Int, length: Int) -> Agent {
  case idx >= length {
    True -> st
    False ->
      delete_trailing(generic_delete_index(st, h, idx), h, idx + 1, length)
  }
}

// the same from the end, as splice does it
fn delete_from_end(st: Agent, h: Handle, idx: Int, length: Int) -> Agent {
  case idx >= length {
    True -> st
    False -> {
      let last = length - 1
      delete_from_end(generic_delete_index(st, h, last), h, idx, last)
    }
  }
}

fn array_splice(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  let array_proto = st.realm.array.prototype
  use this, h, length, st <- require_array(st, this)
  let #(actual_start, st) =
    rt_abstract_ops.relative_index(st, helpers.arg_at(args, 0), length, 0)
  let #(#(actual_delete_count, items), st) =
    delete_count(st, args, length, actual_start)
  let item_count = list.length(items)
  let new_length = length - actual_delete_count + item_count
  use <- guard_safe_length(st, new_length)
  let #(species, st) = array_species_create(st, this, actual_delete_count)
  let #(removed_arr, st) = case species {
    None -> {
      let #(removed_elements, st) =
        copy_range(
          st,
          this,
          actual_start,
          0,
          actual_delete_count,
          elements.new(),
        )
      alloc_array(st, actual_delete_count, removed_elements, array_proto)
    }
    Some(target) -> {
      let st =
        copy_range_to_species(
          st,
          this,
          actual_start,
          target,
          0,
          actual_delete_count,
          limits.max_iteration,
        )
      let st = generic_set_length(st, target, actual_delete_count)
      #(mk_object(target), st)
    }
  }
  let shift = item_count - actual_delete_count
  let dense = {
    use els, len <- with_plain_elements(
      st,
      h,
      length,
      actual_start,
      int.max(length, new_length),
    )
    let els =
      elements.splice(els, len, actual_start, actual_delete_count, items)
      |> elements.truncate(new_length)
    #(els, new_length, Nil)
  }
  case dense {
    Some(#(Nil, st)) -> #(removed_arr, st)
    None -> {
      let st =
        splice_shift(st, h, actual_start, actual_delete_count, length, shift)
      let st = write_list_at(st, h, actual_start, items)
      #(removed_arr, generic_set_length(st, h, new_length))
    }
  }
}

fn splice_shift(
  st: Agent,
  h: Handle,
  start: Int,
  delete_count: Int,
  length: Int,
  shift: Int,
) -> Agent {
  let from_start = start + delete_count
  case shift > 0 {
    True ->
      move_range(
        st,
        h,
        length - 1,
        from_start,
        Descending,
        shift,
        limits.max_iteration,
      )
    False ->
      case shift < 0 {
        True -> {
          let st =
            move_range(
              st,
              h,
              from_start,
              length,
              Ascending,
              shift,
              limits.max_iteration,
            )
          delete_from_end(st, h, length + shift, length)
        }
        False -> st
      }
  }
}

fn array_flat(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  use this, _h, length, st <- require_array(st, this)
  let #(depth, st) = case classify(helpers.first_arg_or_undefined(args)) {
    KUndef -> #(1, st)
    _ -> {
      let #(raw, st) =
        rt_val.to_integer_or_infinity(st, helpers.arg_at(args, 0))
      #(int.max(raw, 0), st)
    }
  }
  let #(species, st) = array_species_create(st, this, 0)
  // then it ran nothing of the program's
  let plain = elements.flat(st, this, length, depth)
  case species {
    None -> {
      let #(kept_rev, st) = case plain {
        Some(kept_rev) -> #(kept_rev, st)
        None -> flatten_into(st, this, length, depth, 0, [])
      }
      realm_ops.new_array(st, list.reverse(kept_rev))
    }
    Some(target) -> {
      let all_at_once = {
        use kept_rev <- option.then(plain)
        let count = list.length(kept_rev)
        write_side_by_side(st, target, 0, list.reverse(kept_rev), count)
      }
      use <- option.lazy_unwrap(
        option.map(all_at_once, fn(st) { #(mk_object(target), st) }),
      )
      use <- within_budget(st, length)
      let #(_count, st) = {
        use st, elem, _idx, to <- fold_present(st, this, 0, length, 0)
        flatten_to_species(st, elem, depth, 0, target, to)
      }
      #(mk_object(target), st)
    }
  }
}

// the place after the last one written. `nested` is as in flatten_into
fn flatten_to_species(
  st: Agent,
  value: JsVal,
  depth: Int,
  nested: Int,
  target: Handle,
  to: Int,
) -> #(Int, Agent) {
  let is_array = depth > 0 && rt_abstract_ops.is_array(st, value)
  case classify(value) {
    KHandle(h) if is_array -> {
      let #(length, st) = object_length(st, h)
      use <- bool.lazy_guard(nested > limits.max_call_depth, fn() {
        rt_val.throw_range_error(st, "Maximum call stack size exceeded")
      })
      let all_at_once = {
        use <- bool.guard(depth > 1, None)
        use items <- option.then(elements.plain_items(st, value))
        let count = list.length(items)
        use st <- option.map(write_side_by_side(st, target, to, items, count))
        #(to + count, st)
      }
      use <- option.lazy_unwrap(all_at_once)
      use <- within_budget(st, length)
      use st, elem, _idx, to <- fold_present(st, value, 0, length, to)
      flatten_to_species(st, elem, depth - 1, nested + 1, target, to)
    }
    _ -> #(to + 1, write_species_element(st, target, to, value))
  }
}

// returns elements reversed. `nested` is how many arrays it went into, without end when
// one holds itself
fn flatten_into(
  st: Agent,
  src: JsVal,
  length: Int,
  depth: Int,
  nested: Int,
  acc: List(JsVal),
) -> #(List(JsVal), Agent) {
  use <- within_budget(st, length)
  use <- bool.lazy_guard(nested > limits.max_call_depth, fn() {
    rt_val.throw_range_error(st, "Maximum call stack size exceeded")
  })
  case elements.plain_items(st, src) {
    Some(items) if depth == 0 -> #(list.fold(items, acc, list.prepend), st)
    _ -> flatten_into_loop(st, src, 0, length, depth, nested, acc)
  }
}

fn flatten_into_loop(
  st: Agent,
  src: JsVal,
  idx: Int,
  length: Int,
  depth: Int,
  nested: Int,
  acc: List(JsVal),
) -> #(List(JsVal), Agent) {
  case idx >= length {
    True -> #(acc, st)
    False -> {
      let #(maybe_elem, st) = get_index_if_present(st, src, idx)
      case maybe_elem {
        None -> {
          let idx = elements.after_gap(st, src, idx + 1, length, 1)
          flatten_into_loop(st, src, idx, length, depth, nested, acc)
        }
        Some(elem) -> {
          let #(acc, st) = flatten_element(st, elem, depth, nested, acc)
          flatten_into_loop(st, src, idx + 1, length, depth, nested, acc)
        }
      }
    }
  }
}

fn flatten_element(
  st: Agent,
  elem: JsVal,
  depth: Int,
  nested: Int,
  acc: List(JsVal),
) -> #(List(JsVal), Agent) {
  let is_array = depth > 0 && rt_abstract_ops.is_array(st, elem)
  case classify(elem) {
    KHandle(elem_h) if is_array -> {
      let #(length, st) = object_length(st, elem_h)
      flatten_into(st, elem, length, depth - 1, nested + 1, acc)
    }
    _ -> #([elem, ..acc], st)
  }
}

fn array_flat_map(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  use this, _h, length, st <- require_array(st, this)
  use call, st <- require_callback(st, args)
  use <- within_budget(st, length)
  let #(species, st) = array_species_create(st, this, 0)
  case species {
    None -> {
      let #(kept_rev, st) =
        array_flat_map_loop(st, this, 0, length, call, [], 0, rt_gc.watch(st))
      realm_ops.new_array(st, list.reverse(kept_rev))
    }
    Some(target) -> {
      let #(_count, st) = {
        use st, elem, idx, to <- fold_present(st, this, 0, length, 0)
        let #(mapped, st) = call(st, [elem, mk_int(idx), this])
        flatten_to_species(st, mapped, 1, 0, target, to)
      }
      #(mk_object(target), st)
    }
  }
}

/// the rest from `idx` on, in front of what `acc` has, the last one first
pub fn array_flat_map_loop(
  st: Agent,
  arr: JsVal,
  idx: Int,
  length: Int,
  cb: elements.Callback,
  acc: List(JsVal),
  count: Int,
  watch: rt_gc.Watch,
) -> #(List(JsVal), Agent) {
  let elements.FlatMapped(index: idx, left:, count:, acc:, st:) =
    elements.flat_map(
      st,
      arr,
      from: idx,
      to: length,
      with: cb,
      count:,
      onto: acc,
    )
  let #(left, st) = case left {
    None if idx < length ->
      case probe_index_if_present(st, arr, idx) {
        #(Some(elem), st) -> {
          let #(mapped, st) = cb(st, [elem, mk_int(idx), arr])
          #(Some(mapped), st)
        }
        #(None, st) -> #(None, st)
      }
    _ -> #(left, st)
  }
  let #(acc, count, st) = case left {
    Some(mapped) -> flat_map_value(st, mapped, acc, count)
    None -> #(acc, count, st)
  }
  case idx >= length {
    True -> #(acc, st)
    False -> {
      let #(watch, st) = rt_gc.between_calls(st, watch, held: acc, count:)
      array_flat_map_loop(st, arr, idx + 1, length, cb, acc, count, watch)
    }
  }
}

/// `acc` with `mapped`, or with all its elements when that is an array
pub fn flat_map_value(
  st: Agent,
  mapped: JsVal,
  acc: List(JsVal),
  count: Int,
) -> #(List(JsVal), Int, Agent) {
  case classify(mapped) {
    KHandle(mapped_h) -> flat_map_object(st, mapped, mapped_h, acc, count)
    _ -> #([mapped, ..acc], count + 1, st)
  }
}

fn flat_map_object(
  st: Agent,
  mapped: JsVal,
  mapped_h: Handle,
  acc: List(JsVal),
  count: Int,
) -> #(List(JsVal), Int, Agent) {
  case elements.plain_items(st, mapped) {
    Some(items) -> #(
      list.fold(items, acc, list.prepend),
      count + list.length(items),
      st,
    )
    None ->
      case rt_abstract_ops.is_array(st, mapped) {
        True -> {
          let #(length, st) = object_length(st, mapped_h)
          let #(acc, st) = flatten_into(st, mapped, length, 0, 0, acc)
          #(acc, count + length, st)
        }
        False -> #([mapped, ..acc], count + 1, st)
      }
  }
}

fn array_copy_within(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  use this, h, length, st <- require_array(st, this)
  let #(target, st) =
    rt_abstract_ops.relative_index(st, helpers.arg_at(args, 0), length, 0)
  let #(from, st) =
    rt_abstract_ops.relative_index(st, helpers.arg_at(args, 1), length, 0)
  let #(final, st) =
    rt_abstract_ops.relative_index(st, helpers.arg_at(args, 2), length, length)
  let count = int.min(final - from, length - target)
  use <- within_budget(st, count)
  case count <= 0 {
    True -> #(this, st)
    False -> {
      let dense = {
        use els, len <- with_plain_elements(st, h, length, 0, length)
        #(elements.copy_within(els, from, target, count), len, Nil)
      }
      case dense {
        Some(#(Nil, st)) -> #(this, st)
        None ->
          case from < target && target < from + count {
            True -> #(
              this,
              copy_within_step(
                st,
                h,
                from + count - 1,
                target + count - 1,
                Descending,
                count,
              ),
            )
            False -> #(
              this,
              copy_within_step(st, h, from, target, Ascending, count),
            )
          }
      }
    }
  }
}

fn copy_within_step(
  st: Agent,
  h: Handle,
  from: Int,
  to: Int,
  dir: Direction,
  remaining: Int,
) -> Agent {
  case remaining <= 0 {
    True -> st
    False -> {
      let step = step_of(dir)
      let #(has_from, st) = generic_has_op(st, h, from)
      let st = case has_from {
        True -> {
          let #(val, st) = generic_get(st, h, from)
          generic_set_index(st, h, to, val)
        }
        False -> generic_delete_index(st, h, to)
      }
      copy_within_step(st, h, from + step, to + step, dir, remaining - 1)
    }
  }
}

fn array_to_spliced(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let array_proto = st.realm.array.prototype
  use this, _h, length, st <- require_array(st, this)
  let #(actual_start, st) =
    rt_abstract_ops.relative_index(st, helpers.arg_at(args, 0), length, 0)
  let #(#(actual_skip_count, items), st) =
    delete_count(st, args, length, actual_start)
  let item_count = list.length(items)
  let new_len = length + item_count - actual_skip_count
  use <- guard_safe_length(st, new_len)
  use <- option.lazy_unwrap({
    use whole <- option.map(elements.whole(st, this, length))
    let new_elements =
      elements.spliced(whole, length, actual_start, actual_skip_count, items)
      |> elements.truncate(new_len)
    alloc_array(st, new_len, new_elements, array_proto)
  })
  let #(new_elements, st) =
    copy_range_dense(st, this, 0, 0, actual_start, elements.new())
  let new_elements = elements.write_list(new_elements, actual_start, items)
  let src_from = actual_start + actual_skip_count
  let dst_from = actual_start + item_count
  let remaining = length - src_from
  let #(new_elements, st) =
    copy_range_dense(st, this, src_from, dst_from, remaining, new_elements)
  alloc_array(st, new_len, new_elements, array_proto)
}

fn array_with(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  let array_proto = st.realm.array.prototype
  use this, _h, length, st <- require_array(st, this)
  let #(raw, st) = rt_val.to_integer_or_infinity(st, helpers.arg_at(args, 0))
  let actual_index = case raw < 0 {
    True -> length + raw
    False -> raw
  }
  use <- bool.lazy_guard(length > max_array_length, fn() {
    rt_val.throw_range_error(st, "Invalid array length")
  })
  case actual_index < 0 || actual_index >= length {
    True -> rt_val.throw_range_error(st, "Invalid index")
    False -> {
      let replacement = case args {
        [_, r, ..] -> r
        _ -> mk_undefined()
      }
      use <- option.lazy_unwrap({
        use whole <- option.map(elements.whole(st, this, length))
        let new_elements = elements.set(whole, actual_index, replacement)
        alloc_array(st, length, new_elements, array_proto)
      })
      let #(new_elements, st) =
        copy_range_dense(st, this, 0, 0, actual_index, elements.new())
      let new_elements = elements.set(new_elements, actual_index, replacement)
      let #(new_elements, st) =
        copy_range_dense(
          st,
          this,
          actual_index + 1,
          actual_index + 1,
          length - actual_index - 1,
          new_elements,
        )
      alloc_array(st, length, new_elements, array_proto)
    }
  }
}

fn array_to_reversed(
  st: Agent,
  this: JsVal,
  _args: List(JsVal),
) -> #(JsVal, Agent) {
  let array_proto = st.realm.array.prototype
  use this, _h, length, st <- require_array(st, this)
  use <- within_budget(st, length)
  let #(reversed, st) = case elements.plain_items(st, this) {
    Some(items) -> #(list.reverse(items), st)
    None -> collect_elements_descending(st, this, length - 1, [])
  }
  alloc_array(st, length, elements.from_list(reversed), array_proto)
}

fn collect_elements_descending(
  st: Agent,
  this: JsVal,
  idx: Int,
  acc: List(JsVal),
) -> #(List(JsVal), Agent) {
  case idx < 0 {
    True -> #(list.reverse(acc), st)
    False -> {
      let #(val, st) = rt_abstract_ops.get_index(st, this, idx)
      collect_elements_descending(st, this, idx - 1, [val, ..acc])
    }
  }
}

fn array_to_string(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  use array, h, st <- require_object(st, this)
  let #(func, st) = rt_obj.get_prop(st, mk_object(h), names.join)
  case rt_val.is_callable(st, func) {
    True -> rt_call.call(st, func, array, [])
    False -> b_object.dispatch(st, ObjectPrototypeToString, array, [])
  }
}

fn array_to_locale_string(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  use this, _h, length, st <- require_array(st, this)
  use <- within_budget(st, length)
  array_to_locale_string_loop(
    st,
    this,
    0,
    length,
    helpers.first_arg_or_undefined(args),
    helpers.arg_at(args, 1),
    [],
  )
}

fn array_to_locale_string_loop(
  st: Agent,
  this: JsVal,
  idx: Int,
  length: Int,
  locales_v: JsVal,
  options_v: JsVal,
  acc: List(String),
) -> #(JsVal, Agent) {
  case idx >= length {
    True ->
      case limits.join(list.reverse(acc), ",") {
        Ok(result) -> #(mk_string(result), st)
        Error(Nil) -> rt_val.throw_range_error(st, "Invalid string length")
      }
    False -> {
      let #(elem, st) = rt_abstract_ops.get_index(st, this, idx)
      case classify(elem) {
        KUndef | KNull ->
          array_to_locale_string_loop(
            st,
            this,
            idx + 1,
            length,
            locales_v,
            options_v,
            ["", ..acc],
          )
        _ -> {
          let #(method, st) = rt_obj.get_prop(st, elem, names.to_locale_string)
          use method <- helpers.require_callable(st, method, fn() {
            not_a_function(st, method)
          })
          let #(locale_val, st) =
            rt_call.call(st, method, elem, [locales_v, options_v])
          let #(s, st) = rt_val.to_string(st, locale_val)
          array_to_locale_string_loop(
            st,
            this,
            idx + 1,
            length,
            locales_v,
            options_v,
            [s, ..acc],
          )
        }
      }
    }
  }
}

// toobject only, must not read length
fn create_array_iterator(
  st: Agent,
  this: JsVal,
  kind: types.ArrayIterKind,
) -> #(JsVal, Agent) {
  use _this, h, st <- require_object(st, this)
  let #(iter_h, st) =
    realm_ops.alloc_object(
      st,
      ArrayIterator(target: h, index: 0, kind:),
      st.realm.array_iter_proto,
    )
  #(mk_object(iter_h), st)
}

fn array_keys(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  create_array_iterator(st, this, ArrayIterKeys)
}

fn array_values(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  create_array_iterator(st, this, ArrayIterValues)
}

fn array_entries(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  create_array_iterator(st, this, ArrayIterEntries)
}
