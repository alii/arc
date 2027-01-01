import arc/bytecode/error_kind.{RangeError, TypeError}
import arc/bytecode/key.{type PropertyKey}
import arc/bytecode/names
import arc/rt/abstract_ops as rt_abstract_ops
import arc/rt/async as rt_async
import arc/rt/buffer
import arc/rt/builtins/common
import arc/rt/builtins/helpers.{arg_at, first_arg_or_undefined}
import arc/rt/builtins/iter_protocol.{
  type Quantifier, AtLeastOne, Every, IterateStrings, RejectPrimitives,
}
import arc/rt/builtins/realm_ops
import arc/rt/call.{NormalCompletion, ThrowCompletion} as rt_call
import arc/rt/elements
import arc/rt/gc as rt_gc
import arc/rt/integrity
import arc/rt/limits
import arc/rt/obj as rt_obj
import arc/rt/ops as rt_ops
import arc/rt/prop_map
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type ArrayIterKind, type BuiltinPair, type ConcatItem,
  type GeneratorState, type Handle, type HelperBody, type IteratorHelperKind,
  type IteratorNative, type IteratorRecord, type JsVal, type NativeToken,
  type ObjKind, type Undersized, type ZipMember, type ZipMode, AllowPartial,
  ArrayIterEntries, ArrayIterKeys, ArrayIterValues, ArrayIterator, ArrayObj,
  AsyncFromSyncClose, AsyncFromSyncNext, AsyncFromSyncReturn, AsyncFromSyncThrow,
  AsyncFromSyncUnwrap, ClassicHelper, ConcatHelper, ConcatItem, GenCompleted,
  GenExecuting, GenSuspendedStart, GenSuspendedYield, HelperChunks, HelperDrop,
  HelperFilter, HelperFlatMap, HelperMap, HelperTake, HelperWindows,
  IteratorConstructor, IteratorHelperObj, IteratorN, JFloat, JInt, JNan, JNegInf,
  JPosInf, KHandle, KNull, KNum, KStr, KUndef, MapIterator, NoElements, OnlyFull,
  Ordinary, PromiseFinallyValueThunk, PromiseN, ReturnThis, SObject, SetIterator,
  StringIterator, TypedArrayObj, WrapForValidIteratorObj, ZipExhausted,
  ZipHelper, ZipLongest, ZipOpen, ZipShortest, ZipStrict, classify, mk_bool,
  mk_int, mk_object, mk_string, mk_undefined,
}
import arc/rt/val as rt_val
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/string

pub type IteratorProtos {
  IteratorProtos(
    iterator_proto: Handle,
    array_iter_proto: Handle,
    string_iter_proto: Handle,
    map_iter_proto: Handle,
    set_iter_proto: Handle,
    async_iterator_proto: Handle,
    async_from_sync_proto: Handle,
    iterator: BuiltinPair,
    iterator_helper_proto: Handle,
    wrap_for_valid_proto: Handle,
    regexp_string_iter_proto: Handle,
  )
}

pub fn init(
  st: Agent,
  object_proto: Handle,
  fn_proto: Handle,
) -> #(IteratorProtos, Agent) {
  let #(iter_sym_fn, st) =
    common.alloc_rooted_native_fn(
      st,
      fn_proto,
      ReturnThis,
      "[Symbol.iterator]",
      0,
    )
  let #(dispose_fn, st) =
    common.alloc_rooted_native_fn(
      st,
      fn_proto,
      IteratorN(types.IteratorPrototypeDispose),
      "[Symbol.dispose]",
      0,
    )
  let #(iterator_proto, st) =
    alloc_proto_with_symbols(st, object_proto, [
      #(names.symbol_iterator, iter_sym_fn),
      #(names.symbol_dispose, dispose_fn),
    ])
  let #(array_iter_proto, st) =
    alloc_iter_proto(
      st,
      fn_proto,
      iterator_proto,
      IteratorN(types.ArrayIteratorNext),
      "Array Iterator",
    )
  let #(string_iter_proto, st) =
    alloc_iter_proto(
      st,
      fn_proto,
      iterator_proto,
      IteratorN(types.StringIteratorNext),
      "String Iterator",
    )
  let #(map_iter_proto, st) =
    alloc_iter_proto(
      st,
      fn_proto,
      iterator_proto,
      IteratorN(types.MapIteratorNext),
      "Map Iterator",
    )
  let #(set_iter_proto, st) =
    alloc_iter_proto(
      st,
      fn_proto,
      iterator_proto,
      IteratorN(types.SetIteratorNext),
      "Set Iterator",
    )
  let #(async_sym_fn, st) =
    common.alloc_rooted_native_fn(
      st,
      fn_proto,
      ReturnThis,
      "[Symbol.asyncIterator]",
      0,
    )
  let #(async_dispose_fn, st) =
    common.alloc_rooted_native_fn(
      st,
      fn_proto,
      IteratorN(types.AsyncIteratorPrototypeAsyncDispose),
      "[Symbol.asyncDispose]",
      0,
    )
  let #(async_iterator_proto, st) =
    alloc_proto_with_symbols(st, object_proto, [
      #(names.symbol_async_iterator, async_sym_fn),
      #(names.symbol_async_dispose, async_dispose_fn),
    ])
  let #(async_from_sync_methods, st) =
    common.alloc_methods(st, fn_proto, [
      #("next", IteratorN(AsyncFromSyncNext), 1),
      #("return", IteratorN(AsyncFromSyncReturn), 1),
      #("throw", IteratorN(AsyncFromSyncThrow), 1),
    ])
  let #(async_from_sync_proto, st) =
    common.alloc_proto(
      st,
      Some(async_iterator_proto),
      common.named_props(async_from_sync_methods),
    )
  let #(proto_methods, st) =
    common.alloc_methods(st, fn_proto, [
      #("map", IteratorN(types.IteratorPrototypeMap), 1),
      #("filter", IteratorN(types.IteratorPrototypeFilter), 1),
      #("take", IteratorN(types.IteratorPrototypeTake), 1),
      #("drop", IteratorN(types.IteratorPrototypeDrop), 1),
      #("flatMap", IteratorN(types.IteratorPrototypeFlatMap), 1),
      #("chunks", IteratorN(types.IteratorPrototypeChunks), 1),
      #("windows", IteratorN(types.IteratorPrototypeWindows), 1),
      #("toArray", IteratorN(types.IteratorPrototypeToArray), 0),
      #("forEach", IteratorN(types.IteratorPrototypeForEach), 1),
      #("reduce", IteratorN(types.IteratorPrototypeReduce), 1),
      #("some", IteratorN(types.IteratorPrototypeSome), 1),
      #("every", IteratorN(types.IteratorPrototypeEvery), 1),
      #("find", IteratorN(types.IteratorPrototypeFind), 1),
      #("includes", IteratorN(types.IteratorPrototypeIncludes), 1),
      #("join", IteratorN(types.IteratorPrototypeJoin), 1),
    ])
  let #(ctor_props, st) =
    common.alloc_methods(st, fn_proto, [
      #("from", IteratorN(types.IteratorFrom), 1),
      #("concat", IteratorN(types.IteratorConcat), 0),
      #("zip", IteratorN(types.IteratorZip), 1),
      #("zipKeyed", IteratorN(types.IteratorZipKeyed), 1),
    ])
  let #(iterator, st) =
    common.init_type_on(
      st,
      iterator_proto,
      fn_proto,
      proto_methods,
      fn(_proto) { IteratorN(IteratorConstructor) },
      "Iterator",
      0,
      ctor_props,
      constructible: True,
    )
  let #(ctor_acc, st) =
    common.alloc_get_set_accessor(
      st,
      fn_proto,
      IteratorN(types.IteratorProtoGetConstructor),
      IteratorN(types.IteratorProtoSetConstructor),
      "constructor",
    )
  let #(tag_acc, st) =
    common.alloc_get_set_accessor(
      st,
      fn_proto,
      IteratorN(types.IteratorProtoGetToStringTag),
      IteratorN(types.IteratorProtoSetToStringTag),
      "[Symbol.toStringTag]",
    )
  let st =
    common.add_named_property(st, iterator_proto, "constructor", ctor_acc)
  let st =
    common.add_symbol_property(
      st,
      iterator_proto,
      names.symbol_to_string_tag,
      tag_acc,
    )
  let #(helper_methods, st) =
    common.alloc_methods(st, fn_proto, [
      #("next", IteratorN(types.IteratorHelperNext), 0),
      #("return", IteratorN(types.IteratorHelperReturn), 0),
    ])
  let #(iterator_helper_proto, st) =
    common.init_namespace(st, iterator_proto, "Iterator Helper", helper_methods)
  let #(wrap_methods, st) =
    common.alloc_methods(st, fn_proto, [
      #("next", IteratorN(types.WrapForValidIteratorNext), 0),
      #("return", IteratorN(types.WrapForValidIteratorReturn), 0),
    ])
  let #(wrap_for_valid_proto, st) =
    common.alloc_proto(
      st,
      Some(iterator_proto),
      common.named_props(wrap_methods),
    )
  let #(regexp_string_iter_proto, st) =
    alloc_iter_proto(
      st,
      fn_proto,
      iterator_proto,
      IteratorN(types.RegExpStringIteratorNext),
      "RegExp String Iterator",
    )
  #(
    IteratorProtos(
      iterator_proto:,
      array_iter_proto:,
      string_iter_proto:,
      map_iter_proto:,
      set_iter_proto:,
      async_iterator_proto:,
      async_from_sync_proto:,
      iterator:,
      iterator_helper_proto:,
      wrap_for_valid_proto:,
      regexp_string_iter_proto:,
    ),
    st,
  )
}

fn alloc_proto_with_symbols(
  st: Agent,
  parent: Handle,
  methods: List(#(PropertyKey, Handle)),
) -> #(Handle, Agent) {
  let #(st, props) = {
    use st, #(sym, fn_h) <- list.map_fold(methods, st)
    let #(prop, st) = rt_store.builtin_property(st, mk_object(fn_h))
    #(st, #(sym, prop))
  }
  let #(h, st) =
    rt_store.cell_new(
      st,
      SObject(
        kind: Ordinary,
        proto: Some(parent),
        props: prop_map.from_list(props),
        elements: NoElements,
        extensible: integrity.True,
      ),
    )
  #(h, rt_store.pin_root(st, h))
}

fn alloc_iter_proto(
  st: Agent,
  fn_proto: Handle,
  iterator_proto: Handle,
  next: NativeToken,
  tag: String,
) -> #(Handle, Agent) {
  let #(methods, st) = common.alloc_methods(st, fn_proto, [#("next", next, 0)])
  let #(h, st) =
    common.alloc_proto(st, Some(iterator_proto), common.named_props(methods))
  let st = common.add_string_tag(st, h, tag)
  #(h, st)
}

pub fn dispatch(
  st: Agent,
  n: IteratorNative,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  case n {
    AsyncFromSyncNext
    | AsyncFromSyncReturn
    | AsyncFromSyncThrow
    | AsyncFromSyncUnwrap(..)
    | AsyncFromSyncClose(..)
    | types.RegExpStringIteratorNext ->
      panic as "routed by builtins.dispatch_native"
    IteratorConstructor ->
      rt_val.throw_type_error(
        st,
        "Abstract class Iterator not directly constructable",
      )
    types.IteratorFrom -> from(st, args)
    types.IteratorZip -> zip(st, args)
    types.IteratorZipKeyed -> zip_keyed(st, args)
    types.IteratorConcat -> concat(st, args)
    types.IteratorPrototypeMap -> lazy_helper(st, this, args, HelperMap, "map")
    types.IteratorPrototypeFilter ->
      lazy_helper(st, this, args, HelperFilter, "filter")
    types.IteratorPrototypeFlatMap ->
      lazy_helper(
        st,
        this,
        args,
        fn(func) { HelperFlatMap(func:, inner: None) },
        "flatMap",
      )
    types.IteratorPrototypeTake ->
      take_or_drop(st, this, args, HelperTake, "take")
    types.IteratorPrototypeDrop ->
      take_or_drop(st, this, args, HelperDrop, "drop")
    types.IteratorPrototypeChunks -> chunks(st, this, args)
    types.IteratorPrototypeWindows -> windows(st, this, args)
    types.IteratorPrototypeIncludes -> includes(st, this, args)
    types.IteratorPrototypeJoin -> join(st, this, args)
    types.IteratorPrototypeDispose -> dispose(st, this)
    types.AsyncIteratorPrototypeAsyncDispose -> async_dispose(st, this)
    types.IteratorPrototypeToArray -> to_array(st, this)
    types.IteratorPrototypeForEach -> for_each(st, this, args)
    types.IteratorPrototypeReduce -> reduce(st, this, args)
    types.IteratorPrototypeSome ->
      every_some(st, this, args, AtLeastOne, "some")
    types.IteratorPrototypeEvery -> every_some(st, this, args, Every, "every")
    types.IteratorPrototypeFind -> find(st, this, args)
    types.IteratorHelperNext -> helper_next(st, this)
    types.IteratorHelperReturn -> helper_return(st, this)
    types.WrapForValidIteratorNext -> wrap_next(st, this)
    types.WrapForValidIteratorReturn -> wrap_return(st, this)
    types.IteratorProtoGetToStringTag -> #(mk_string("Iterator"), st)
    types.IteratorProtoGetConstructor -> #(
      mk_object(st.realm.iterator.constructor),
      st,
    )
    types.IteratorProtoSetToStringTag ->
      ignore_proto_setter(st, this, args, IgnoreSetTag)
    types.IteratorProtoSetConstructor ->
      ignore_proto_setter(st, this, args, IgnoreSetCtor)
    types.ArrayIteratorNext -> array_iterator_next(st, this)
    types.MapIteratorNext -> map_iterator_next(st, this)
    types.SetIteratorNext -> set_iterator_next(st, this)
    types.StringIteratorNext -> string_iterator_next(st, this)
  }
}

// §23.1.5.2.1
fn array_iterator_next(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  use iter_h, target, index, kind, st <- require_array_iter(st, this)
  case index < 0 {
    True -> iter_done(st)
    False -> {
      let #(len, st) = array_source_length(st, target)
      case index >= len {
        True ->
          iter_done(set_iter_kind(
            st,
            iter_h,
            ArrayIterator(target:, index: -1, kind:),
          ))
        False -> {
          let #(out, st) = case kind {
            ArrayIterKeys -> #(mk_int(index), st)
            _ -> {
              let #(elem, st) =
                rt_obj.get_prop(st, mk_object(target), key.index(index))
              case kind {
                ArrayIterValues -> #(elem, st)
                ArrayIterEntries -> alloc_pair(st, mk_int(index), elem)
                ArrayIterKeys -> #(elem, st)
              }
            }
          }
          let st =
            set_iter_kind(
              st,
              iter_h,
              ArrayIterator(target:, index: index + 1, kind:),
            )
          iter_yield(st, out)
        }
      }
    }
  }
}

fn require_array_iter(
  st: Agent,
  this: JsVal,
  cont: fn(Handle, Handle, Int, ArrayIterKind, Agent) -> #(JsVal, Agent),
) -> #(JsVal, Agent) {
  case classify(this) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: ArrayIterator(target:, index:, kind:), ..) ->
          cont(h, target, index, kind, st)
        _ -> iter_incompatible(st, "Array")
      }
    _ -> iter_incompatible(st, "Array")
  }
}

fn array_source_length(st: Agent, target: Handle) -> #(Int, Agent) {
  case rt_store.cell_get(st, target) {
    SObject(kind: ArrayObj(length:), ..) -> #(length, st)
    SObject(
      kind: TypedArrayObj(buffer: b, elem_kind:, byte_offset:, length:),
      ..,
    ) -> #(
      buffer.typed_array_length_or_throw(st, b, elem_kind, byte_offset, length),
      st,
    )
    _ -> {
      let #(len, st) =
        rt_abstract_ops.length_of_array_like(st, mk_object(target))
      case len > limits.max_iteration {
        True -> rt_val.throw_range_error(st, iteration_budget_msg)
        False -> #(len, st)
      }
    }
  }
}

const iteration_budget_msg =
  "Array-like length exceeds the maximum supported iteration"

// §24.1.5.2.1
fn map_iterator_next(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  case classify(this) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: MapIterator(..), ..) as cell ->
          yield_step(iter_protocol.map_iterator_step(st, h, cell))
        _ -> iter_incompatible(st, "Map")
      }
    _ -> iter_incompatible(st, "Map")
  }
}

// §24.2.5.2.1
fn set_iterator_next(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  case classify(this) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: SetIterator(..), ..) as cell ->
          yield_step(iter_protocol.set_iterator_step(st, h, cell))
        _ -> iter_incompatible(st, "Set")
      }
    _ -> iter_incompatible(st, "Set")
  }
}

// §22.1.5.1.1, index is a utf-8 byte offset
fn string_iterator_next(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  case classify(this) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: StringIterator(..), ..) as cell ->
          yield_step(iter_protocol.string_iterator_step(st, h, cell))
        _ -> iter_incompatible(st, "String")
      }
    _ -> iter_incompatible(st, "String")
  }
}

fn yield_step(step: #(Option(JsVal), Agent)) -> #(JsVal, Agent) {
  case step {
    #(Some(v), st) -> iter_yield(st, v)
    #(None, st) -> iter_done(st)
  }
}

fn yielding(step: fn() -> #(Option(JsVal), Agent)) -> #(JsVal, Agent) {
  yield_step(step())
}

fn iter_done(st: Agent) -> #(JsVal, Agent) {
  let #(h, st) = rt_async.alloc_iter_result(st, mk_undefined(), done: True)
  #(mk_object(h), st)
}

fn iter_yield(st: Agent, value: JsVal) -> #(JsVal, Agent) {
  let #(h, st) = rt_async.alloc_iter_result(st, value, done: False)
  #(mk_object(h), st)
}

fn alloc_pair(st: Agent, a: JsVal, b: JsVal) -> #(JsVal, Agent) {
  let #(h, st) = realm_ops.alloc_array(st, [a, b])
  #(mk_object(h), st)
}

// re-reads the cell so getter mutations survive
fn set_iter_kind(st: Agent, iter_h: Handle, kind: ObjKind) -> Agent {
  case rt_store.cell_get(st, iter_h) {
    SObject(..) as obj -> rt_store.cell_set(st, iter_h, SObject(..obj, kind:))
    _ -> st
  }
}

fn iter_incompatible(st: Agent, tag: String) -> a {
  rt_val.throw_type_error(
    st,
    tag <> " Iterator next called on incompatible receiver",
  )
}

// §27.1.4.2, any sync throw rejects the promise
pub fn dispatch_construct(
  st: Agent,
  n: IteratorNative,
  _args: List(JsVal),
  new_target: JsVal,
) -> #(Handle, Agent) {
  case n {
    IteratorConstructor -> {
      let self = mk_object(st.realm.iterator.constructor)
      case rt_val.is_undef(new_target) || same_handle(new_target, self) {
        True ->
          rt_val.throw_type_error(
            st,
            "Abstract class Iterator not directly constructable",
          )
        False -> {
          let #(proto, st) =
            rt_call.get_prototype_from_constructor(st, new_target, fn(r) {
              r.iterator.prototype
            })
          rt_obj.new_object(st, Some(proto))
        }
      }
    }
    _ -> rt_val.throw_type_error(st, "not a constructor")
  }
}

fn same_handle(a: JsVal, b: JsVal) -> Bool {
  case classify(a), classify(b) {
    KHandle(ha), KHandle(hb) -> ha == hb
    _, _ -> False
  }
}

// §27.1.2.1
fn from(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  let o = first_arg_or_undefined(args)
  let #(rec, st) =
    iter_protocol.get_iterator_flattenable(
      st,
      o,
      IterateStrings,
      "Iterator.from argument",
    )
  let ctor = st.realm.iterator.constructor
  let #(is_iter, st) = rt_ops.ordinary_has_instance(st, ctor, rec.iterator)
  case is_iter {
    True -> #(rec.iterator, st)
    False -> {
      let #(h, st) =
        realm_ops.alloc_object(
          st,
          WrapForValidIteratorObj(record: rec),
          st.realm.wrap_for_valid_proto,
        )
      #(mk_object(h), st)
    }
  }
}

fn lazy_helper(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
  make_kind: fn(JsVal) -> IteratorHelperKind,
  name: String,
) -> #(JsVal, Agent) {
  use rec, func, st <- consumer_with_callback(st, this, args, name)
  alloc_helper(st, make_kind(func), rec)
}

fn take_or_drop(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
  make_kind: fn(Int) -> IteratorHelperKind,
  name: String,
) -> #(JsVal, Agent) {
  use <- require_iterator_this(st, this, name)
  // §27.1.4.10 tonumber(limit) before getiteratordirect
  let #(remaining, st) = coerce_limit(st, this, args, name)
  let #(rec, st) = get_iterator_direct_for(st, this, name)
  alloc_helper(st, make_kind(remaining), rec)
}

fn coerce_limit(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
  name: String,
) -> #(Int, Agent) {
  let arg = first_arg_or_undefined(args)
  let #(nout, st) = rt_call.try_run(st, fn(st) { rt_val.to_number(st, arg) })
  let range_error = fn(st, problem) {
    close_throw_range(st, this, name <> " limit is " <> problem)
  }
  case nout {
    ThrowCompletion(thrown) -> iter_protocol.close_throw(st, this, thrown)
    NormalCompletion(JNan) -> range_error(st, "NaN")
    NormalCompletion(n) ->
      case rt_val.jsnum_to_integer_or_infinity(n) {
        i if i < 0 -> range_error(st, "negative")
        i if i > limits.max_safe_integer -> range_error(st, "too large")
        i -> #(i, st)
      }
  }
}

fn close_throw_range(st: Agent, this: JsVal, msg: String) -> a {
  let #(err, st) = rt_val.new_error(st, RangeError, msg)
  iter_protocol.close_throw(st, this, err)
}

fn chunks(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  use <- require_iterator_this(st, this, "chunks")
  let size = chunk_size(st, this, first_arg_or_undefined(args), "chunks")
  let #(rec, st) = get_iterator_direct_for(st, this, "chunks")
  alloc_helper(st, HelperChunks(size:), rec)
}

fn windows(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  use <- require_iterator_this(st, this, "windows")
  let size = chunk_size(st, this, first_arg_or_undefined(args), "windows")
  let undersized = case classify(arg_at(args, 1)) {
    KUndef | KStr("only-full") -> OnlyFull
    KStr("allow-partial") -> AllowPartial
    _ ->
      iter_protocol.close_throw_type(
        st,
        this,
        "windows undersized must be \"only-full\" or \"allow-partial\"",
      )
  }
  let #(rec, st) = get_iterator_direct_for(st, this, "windows")
  alloc_helper(st, HelperWindows(size:, undersized:, buffer: []), rec)
}

const max_chunk_size = 4_294_967_295

// doesn't coerce, so non-numbers are a typeerror
fn chunk_size(st: Agent, this: JsVal, arg: JsVal, name: String) -> Int {
  case integral_number(arg) {
    None ->
      iter_protocol.close_throw_type(
        st,
        this,
        name <> " size must be an integral number",
      )
    Some(size) if size < 1 || size > max_chunk_size ->
      close_throw_range(st, this, name <> " size must be between 1 and 2^32-1")
    Some(size) -> size
  }
}

fn integral_number(v: JsVal) -> Option(Int) {
  case classify(v) {
    KNum(JInt(i)) -> Some(i)
    KNum(JFloat(f)) -> rt_val.integral_int(f)
    _ -> None
  }
}

fn alloc_helper(
  st: Agent,
  kind: IteratorHelperKind,
  underlying: IteratorRecord,
) -> #(JsVal, Agent) {
  alloc_helper_body(st, ClassicHelper(kind:, underlying:, counter: 0))
}

fn alloc_helper_body(st: Agent, body: HelperBody) -> #(JsVal, Agent) {
  let #(h, st) =
    realm_ops.alloc_object(
      st,
      IteratorHelperObj(gen_state: GenSuspendedStart, body:),
      st.realm.iterator_helper_proto,
    )
  #(mk_object(h), st)
}

const helper_receiver_err =
  "Iterator Helper method called on incompatible receiver"

const helper_running_err = "Iterator Helper is currently being iterated"

// §27.1.4.1
fn helper_next(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  use helper_h, gen_state, body <- require_helper(st, this)
  use <- yielding
  helper_resumed(st, helper_h, gen_state, body)
}

// the same for who wouldn't show anyone the result; called by name from iter_protocol
pub fn helper_step(st: Agent, helper_h: Handle) -> #(Option(JsVal), Agent) {
  let assert SObject(kind: IteratorHelperObj(gen_state:, body:), ..) =
    rt_store.cell_get(st, helper_h)
    as "helper_step: handle is not an iterator helper"
  helper_resumed(st, helper_h, gen_state, body)
}

fn helper_resumed(
  st: Agent,
  helper_h: Handle,
  gen_state: GeneratorState,
  body: HelperBody,
) -> #(Option(JsVal), Agent) {
  case gen_state, body {
    GenSuspendedStart, ClassicHelper(kind:, underlying:, counter:)
    | GenSuspendedYield, ClassicHelper(kind:, underlying:, counter:)
    ->
      case kind {
        HelperMap(func:) ->
          step_map(st, helper_h, kind, underlying, func, counter)
        HelperFilter(func:) ->
          step_filter(st, helper_h, kind, underlying, func, counter)
        HelperTake(remaining:) -> step_take(st, helper_h, underlying, remaining)
        HelperDrop(remaining:) -> step_drop(st, helper_h, underlying, remaining)
        HelperFlatMap(..) | HelperChunks(..) | HelperWindows(..) ->
          helper_resumed_whole(st, helper_h, gen_state, body)
      }
    _, _ -> helper_resumed_whole(st, helper_h, gen_state, body)
  }
}

// executing from before the underlying iterator is asked until all is done
fn helper_resumed_whole(
  st: Agent,
  helper_h: Handle,
  gen_state: GeneratorState,
  body: HelperBody,
) -> #(Option(JsVal), Agent) {
  use st <- resume(st, helper_h, gen_state)
  case body {
    ClassicHelper(kind:, underlying:, counter:) ->
      gathering_helper_next(st, helper_h, kind, underlying, counter)
    ZipHelper(members:, mode:, keys:) ->
      zip_next(st, helper_h, members, mode, keys)
    ConcatHelper(remaining:, inner:) ->
      concat_next(st, helper_h, remaining, inner)
  }
}

fn require_helper(
  st: Agent,
  this: JsVal,
  cont: fn(Handle, GeneratorState, HelperBody) -> #(JsVal, Agent),
) -> #(JsVal, Agent) {
  case classify(this) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: IteratorHelperObj(gen_state:, body:), ..) ->
          cont(h, gen_state, body)
        _ -> rt_val.throw_type_error(st, helper_receiver_err)
      }
    _ -> rt_val.throw_type_error(st, helper_receiver_err)
  }
}

// §27.5.3.3 generatorresume
fn resume(
  st: Agent,
  helper_h: Handle,
  gen_state: GeneratorState,
  body: fn(Agent) -> #(Option(JsVal), Agent),
) -> #(Option(JsVal), Agent) {
  case gen_state {
    GenExecuting -> rt_val.throw_type_error(st, helper_running_err)
    GenCompleted -> #(None, st)
    GenSuspendedStart | GenSuspendedYield -> {
      let st = set_gen_state(st, helper_h, GenExecuting)
      let #(out, st) = rt_call.try_run(st, body)
      let st = map_gen_state(st, helper_h, suspend_if_executing)
      case out {
        NormalCompletion(v) -> #(v, st)
        ThrowCompletion(e) -> rt_store.throw(st, e)
      }
    }
  }
}

// §27.5.3.4 generatorresumeabrupt
fn resume_abrupt(
  st: Agent,
  helper_h: Handle,
  gen_state: GeneratorState,
  body: fn(Agent) -> #(Option(JsVal), Agent),
) -> #(Option(JsVal), Agent) {
  case gen_state {
    GenExecuting -> rt_val.throw_type_error(st, helper_running_err)
    GenCompleted -> #(None, st)
    GenSuspendedStart -> body(set_gen_state(st, helper_h, GenCompleted))
    GenSuspendedYield -> body(set_gen_state(st, helper_h, GenExecuting))
  }
}

fn suspend_if_executing(gs: GeneratorState) -> GeneratorState {
  case gs {
    GenExecuting -> GenSuspendedYield
    GenSuspendedStart | GenSuspendedYield | GenCompleted -> gs
  }
}

fn set_gen_state(st: Agent, helper_h: Handle, gs: GeneratorState) -> Agent {
  case rt_store.cell_get(st, helper_h) {
    SObject(kind: IteratorHelperObj(gen_state:, body:), ..) as helper
      if gen_state != gs
    -> {
      let kind = IteratorHelperObj(gen_state: gs, body:)
      rt_store.cell_set(st, helper_h, SObject(..helper, kind:))
    }
    _ -> st
  }
}

fn map_gen_state(
  st: Agent,
  helper_h: Handle,
  update: fn(GeneratorState) -> GeneratorState,
) -> Agent {
  rt_store.cell_update(st, helper_h, fn(cell) {
    case cell {
      SObject(kind: IteratorHelperObj(gen_state:, ..) as k, ..) ->
        SObject(
          ..cell,
          kind: IteratorHelperObj(..k, gen_state: update(gen_state)),
        )
      other -> other
    }
  })
}

fn gathering_helper_next(
  st: Agent,
  helper_h: Handle,
  kind: IteratorHelperKind,
  underlying: IteratorRecord,
  counter: Int,
) -> #(Option(JsVal), Agent) {
  case kind {
    HelperFlatMap(func:, inner:) ->
      step_flat_map(st, helper_h, underlying, func, inner, counter)
    HelperChunks(size:) -> step_chunks(st, helper_h, underlying, size, [], 0)
    HelperWindows(size:, undersized:, buffer:) -> {
      let filled = list.length(buffer)
      step_windows(st, helper_h, underlying, size, undersized, buffer, filled)
    }
    HelperMap(..) | HelperFilter(..) | HelperTake(..) | HelperDrop(..) ->
      helper_step(st, helper_h)
  }
}

// §27.1.4.2
fn helper_return(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  use helper_h, gen_state, body <- require_helper(st, this)
  use <- yielding
  use st <- resume_abrupt(st, helper_h, gen_state)
  case body {
    ClassicHelper(kind:, underlying:, counter: _) ->
      classic_helper_return(st, helper_h, kind, underlying)
    ZipHelper(members:, mode: _, keys: _) -> zip_return(st, helper_h, members)
    ConcatHelper(remaining: _, inner:) -> concat_return(st, helper_h, inner)
  }
}

fn classic_helper_return(
  st: Agent,
  helper_h: Handle,
  kind: IteratorHelperKind,
  underlying: IteratorRecord,
) -> #(Option(JsVal), Agent) {
  let #(inner_res, st) = case kind {
    HelperFlatMap(inner: Some(inner), func: _) ->
      close_normal_catch(st, inner.iterator)
    HelperFlatMap(inner: None, func: _)
    | HelperMap(func: _)
    | HelperFilter(func: _)
    | HelperTake(remaining: _)
    | HelperDrop(remaining: _)
    | HelperChunks(size: _)
    | HelperWindows(..) -> #(Ok(Nil), st)
  }
  let #(outer_res, st) = close_normal_catch(st, underlying.iterator)
  let st = mark_done(st, helper_h)
  case inner_res, outer_res {
    Error(e), _ -> rt_store.throw(st, e)
    _, Error(e) -> rt_store.throw(st, e)
    Ok(Nil), Ok(Nil) -> #(None, st)
  }
}

// The steps of these four show that the helper is executing only to code that could
// look, which is most of what they cost

fn step_map(
  st: Agent,
  helper_h: Handle,
  kind: IteratorHelperKind,
  underlying: IteratorRecord,
  func: JsVal,
  count: Int,
) -> #(Option(JsVal), Agent) {
  case pull(st, helper_h, underlying) {
    #(None, st) -> finish(st, helper_h)
    #(Some(v), st) -> {
      let st = set_gen_state(st, helper_h, GenExecuting)
      let count_v = mk_int(count)
      case rt_call.try_call(st, func, mk_undefined(), [v, count_v]) {
        #(NormalCompletion(mapped), st) -> #(
          Some(mapped),
          write_waiting(st, helper_h, kind, underlying, count + 1),
        )
        #(ThrowCompletion(thrown), st) ->
          close_throw_done(st, helper_h, underlying, thrown)
      }
    }
  }
}

fn step_filter(
  st: Agent,
  helper_h: Handle,
  kind: IteratorHelperKind,
  underlying: IteratorRecord,
  func: JsVal,
  count: Int,
) -> #(Option(JsVal), Agent) {
  case pull(st, helper_h, underlying) {
    #(None, st) -> finish(st, helper_h)
    #(Some(v), st) -> {
      let st = set_gen_state(st, helper_h, GenExecuting)
      let count_v = mk_int(count)
      case rt_call.try_call(st, func, mk_undefined(), [v, count_v]) {
        #(ThrowCompletion(thrown), st) ->
          close_throw_done(st, helper_h, underlying, thrown)
        #(NormalCompletion(selected), st) ->
          case rt_val.to_boolean(selected) {
            True -> #(
              Some(v),
              write_waiting(st, helper_h, kind, underlying, count + 1),
            )
            False ->
              step_filter(st, helper_h, kind, underlying, func, count + 1)
          }
      }
    }
  }
}

fn step_take(
  st: Agent,
  helper_h: Handle,
  underlying: IteratorRecord,
  remaining: Int,
) -> #(Option(JsVal), Agent) {
  case remaining <= 0 {
    True -> close_taken(st, helper_h, underlying)
    False ->
      case pull(st, helper_h, underlying) {
        #(None, st) -> finish(st, helper_h)
        #(Some(v), st) -> {
          let kind = HelperTake(remaining - 1)
          #(Some(v), write_waiting(st, helper_h, kind, underlying, 0))
        }
      }
  }
}

fn close_taken(
  st: Agent,
  helper_h: Handle,
  underlying: IteratorRecord,
) -> #(Option(JsVal), Agent) {
  let st = set_gen_state(st, helper_h, GenExecuting)
  let #(close_res, st) = close_normal_catch(st, underlying.iterator)
  finish_after_close(st, helper_h, close_res)
}

fn step_drop(
  st: Agent,
  helper_h: Handle,
  underlying: IteratorRecord,
  remaining: Int,
) -> #(Option(JsVal), Agent) {
  case pull(st, helper_h, underlying) {
    #(None, st) -> finish(st, helper_h)
    #(Some(_), st) if remaining > 0 ->
      step_drop(st, helper_h, underlying, remaining - 1)
    #(Some(v), st) -> #(
      Some(v),
      write_waiting(st, helper_h, HelperDrop(0), underlying, 0),
    )
  }
}

// what the underlying iterator gives next. When next() throws, the iterator is already
// broken and isn't closed
fn pull(
  st: Agent,
  helper_h: Handle,
  rec: IteratorRecord,
) -> #(Option(JsVal), Agent) {
  use <- option.lazy_unwrap(iter_protocol.unseen_step(st, rec))
  pull_executing(set_gen_state(st, helper_h, GenExecuting), helper_h, rec)
}

fn pull_executing(
  st: Agent,
  helper_h: Handle,
  rec: IteratorRecord,
) -> #(Option(JsVal), Agent) {
  let #(step, st) =
    rt_call.try_run(st, iter_protocol.iterator_step_value(_, rec))
  case step {
    NormalCompletion(v) -> #(v, st)
    ThrowCompletion(thrown) -> rt_store.throw(mark_done(st, helper_h), thrown)
  }
}

// what the next step starts from
fn write_waiting(
  st: Agent,
  helper_h: Handle,
  kind: IteratorHelperKind,
  underlying: IteratorRecord,
  counter: Int,
) -> Agent {
  let body = ClassicHelper(kind:, underlying:, counter:)
  let kind = IteratorHelperObj(gen_state: GenSuspendedYield, body:)
  set_iter_kind(st, helper_h, kind)
}

type Stage {
  Maps(call: elements.Callback)
  Filters(call: elements.Callback)
  Takes(remaining: Int)
  Drops(remaining: Int)
}

/// All that a helper has yet to give, when that is map, filter, take or drop. It's
/// executing all along then, as nobody gets to see it in between. Called by name from
/// iter_protocol
pub fn helper_rest(
  st: Agent,
  helper_h: Handle,
) -> Option(#(List(JsVal), Agent)) {
  case rt_store.cell_get(st, helper_h) {
    SObject(
      kind: IteratorHelperObj(
        gen_state:,
        body: ClassicHelper(kind:, underlying:, counter:),
      ),
      ..,
    )
      if gen_state == GenSuspendedStart || gen_state == GenSuspendedYield
    -> {
      use stage <- option.map(stage_of(st, kind))
      let st = set_gen_state(st, helper_h, GenExecuting)
      drain(st, helper_h, stage, underlying, counter, [], 0, rt_gc.watch(st))
    }
    _ -> None
  }
}

fn stage_of(st: Agent, kind: IteratorHelperKind) -> Option(Stage) {
  let prepared = rt_call.prepare_call(st, _, mk_undefined())
  case kind {
    HelperMap(func:) -> Some(Maps(prepared(func)))
    HelperFilter(func:) -> Some(Filters(prepared(func)))
    HelperTake(remaining:) -> Some(Takes(remaining))
    HelperDrop(remaining:) -> Some(Drops(remaining))
    HelperFlatMap(..) | HelperChunks(..) | HelperWindows(..) -> None
  }
}

fn drain(
  st: Agent,
  helper_h: Handle,
  stage: Stage,
  rec: IteratorRecord,
  count: Int,
  acc: List(JsVal),
  kept: Int,
  watch: rt_gc.Watch,
) -> #(List(JsVal), Agent) {
  let #(step, st) = case stage {
    Takes(remaining) if remaining <= 0 -> close_taken(st, helper_h, rec)
    _ -> {
      let #(step, st) = {
        use <- option.lazy_unwrap(iter_protocol.unseen_step(st, rec))
        pull_executing(st, helper_h, rec)
      }
      case step {
        Some(_) -> #(step, st)
        None -> finish(st, helper_h)
      }
    }
  }
  case step {
    None -> #(list.reverse(acc), st)
    Some(v) -> {
      let #(stage, result, st) = case stage {
        Maps(call) -> {
          let #(mapped, st) = call_stage(st, helper_h, rec, call, v, count)
          #(stage, Some(mapped), st)
        }
        Filters(call) -> {
          let #(chosen, st) = call_stage(st, helper_h, rec, call, v, count)
          case rt_val.to_boolean(chosen) {
            True -> #(stage, Some(v), st)
            False -> #(stage, None, st)
          }
        }
        Takes(remaining) -> #(Takes(remaining - 1), Some(v), st)
        Drops(0) -> #(stage, Some(v), st)
        Drops(remaining) -> #(Drops(remaining - 1), None, st)
      }
      let #(acc, kept) = case result {
        Some(result) -> #([result, ..acc], kept + 1)
        None -> #(acc, kept)
      }
      let #(watch, st) = rt_gc.between_calls(st, watch, held: acc, count: kept)
      drain(st, helper_h, stage, rec, count + 1, acc, kept, watch)
    }
  }
}

fn call_stage(
  st: Agent,
  helper_h: Handle,
  rec: IteratorRecord,
  call: elements.Callback,
  v: JsVal,
  count: Int,
) -> #(JsVal, Agent) {
  case rt_call.try_run(st, call(_, [v, mk_int(count)])) {
    #(NormalCompletion(result), st) -> #(result, st)
    #(ThrowCompletion(thrown), st) ->
      close_throw_done(st, helper_h, rec, thrown)
  }
}

fn step_flat_map(
  st: Agent,
  helper_h: Handle,
  underlying: IteratorRecord,
  func: JsVal,
  inner: Option(IteratorRecord),
  count: Int,
) -> #(Option(JsVal), Agent) {
  case inner {
    Some(inner_rec) -> {
      let #(step, st) =
        rt_call.try_run(st, fn(st) {
          iter_protocol.iterator_step_value(st, inner_rec)
        })
      case step {
        ThrowCompletion(thrown) ->
          close_throw_done(st, helper_h, underlying, thrown)
        NormalCompletion(Some(v)) -> #(Some(v), st)
        NormalCompletion(None) -> {
          let st = write_kind(st, helper_h, HelperFlatMap(func:, inner: None))
          step_flat_map(st, helper_h, underlying, func, None, count)
        }
      }
    }
    None -> {
      use step, st <- after_step(st, helper_h, underlying)
      case step {
        None -> finish(st, helper_h)
        Some(v) -> {
          let idx = mk_int(count)
          let st = write_counter(st, helper_h, count + 1)
          case rt_call.try_call(st, func, mk_undefined(), [v, idx]) {
            #(rt_call.ThrowCompletion(thrown), st) ->
              close_throw_done(st, helper_h, underlying, thrown)
            #(rt_call.NormalCompletion(mapped), st) -> {
              let #(open, st) =
                rt_call.try_run(st, fn(st) {
                  iter_protocol.get_iterator_flattenable(
                    st,
                    mapped,
                    RejectPrimitives,
                    "flatMap callback result",
                  )
                })
              case open {
                ThrowCompletion(thrown) ->
                  close_throw_done(st, helper_h, underlying, thrown)
                NormalCompletion(new_inner) -> {
                  let st =
                    write_kind(
                      st,
                      helper_h,
                      HelperFlatMap(func:, inner: Some(new_inner)),
                    )
                  step_flat_map(
                    st,
                    helper_h,
                    underlying,
                    func,
                    Some(new_inner),
                    count + 1,
                  )
                }
              }
            }
          }
        }
      }
    }
  }
}

// a trailing partial chunk is the last yield, so complete early
fn step_chunks(
  st: Agent,
  helper_h: Handle,
  underlying: IteratorRecord,
  size: Int,
  buffer: List(JsVal),
  filled: Int,
) -> #(Option(JsVal), Agent) {
  use step, st <- after_step(st, helper_h, underlying)
  case step, buffer {
    None, [] -> finish(st, helper_h)
    None, _ -> yield_list(mark_done(st, helper_h), list.reverse(buffer))
    Some(v), _ if filled + 1 >= size ->
      yield_list(st, list.reverse([v, ..buffer]))
    Some(v), _ ->
      step_chunks(st, helper_h, underlying, size, [v, ..buffer], filled + 1)
  }
}

fn step_windows(
  st: Agent,
  helper_h: Handle,
  underlying: IteratorRecord,
  size: Int,
  undersized: Undersized,
  buffer: List(JsVal),
  filled: Int,
) -> #(Option(JsVal), Agent) {
  use step, st <- after_step(st, helper_h, underlying)
  case step, undersized {
    None, AllowPartial if 0 < filled && filled < size ->
      yield_list(mark_done(st, helper_h), buffer)
    None, _ -> finish(st, helper_h)
    Some(v), _ if filled + 1 < size ->
      step_windows(
        st,
        helper_h,
        underlying,
        size,
        undersized,
        list.append(buffer, [v]),
        filled + 1,
      )
    Some(v), _ -> {
      let window = list.append(list.drop(buffer, filled + 1 - size), [v])
      let st =
        write_kind(
          st,
          helper_h,
          HelperWindows(size:, undersized:, buffer: window),
        )
      yield_list(st, window)
    }
  }
}

fn yield_list(st: Agent, values: List(JsVal)) -> #(Option(JsVal), Agent) {
  let #(arr, st) = realm_ops.alloc_array(st, values)
  #(Some(mk_object(arr)), st)
}

fn wrap_next(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  use rec <- require_wrap(st, this)
  rt_call.call(st, rec.next_method, rec.iterator, [])
}

fn wrap_return(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  use rec <- require_wrap(st, this)
  case iter_protocol.call_return(st, rec.iterator) {
    #(Ok(iter_protocol.NoReturnMethod), st) -> iter_done(st)
    #(Ok(iter_protocol.Returned(result)), st) -> #(result, st)
    #(Error(thrown), st) -> rt_store.throw(st, thrown)
  }
}

fn require_wrap(
  st: Agent,
  this: JsVal,
  cont: fn(IteratorRecord) -> #(JsVal, Agent),
) -> #(JsVal, Agent) {
  let err = "WrapForValidIterator method called on incompatible receiver"
  case classify(this) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: WrapForValidIteratorObj(record:), ..) -> cont(record)
        _ -> rt_val.throw_type_error(st, err)
      }
    _ -> rt_val.throw_type_error(st, err)
  }
}

fn to_array(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  let #(rec, st) = get_iterator_direct_for(st, this, "toArray")
  let #(values, st) = iter_protocol.iterator_to_list(st, rec)
  let #(h, st) = realm_ops.alloc_array(st, values)
  #(mk_object(h), st)
}

fn for_each(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  use rec, func, st <- consumer_with_callback(st, this, args, "forEach")
  let call = rt_call.prepare_call(st, func, mk_undefined())
  for_each_loop(st, rec, call, 0, rt_gc.watch(st))
}

fn for_each_loop(
  st: Agent,
  rec: IteratorRecord,
  call: elements.Callback,
  counter: Int,
  watch: rt_gc.Watch,
) -> #(JsVal, Agent) {
  case iter_protocol.iterator_step_value(st, rec) {
    #(None, st) -> #(mk_undefined(), st)
    #(Some(v), st) -> {
      let #(_result, st) = call_or_close(st, rec, call, [v, mk_int(counter)])
      let #(watch, st) = rt_gc.between_calls(st, watch, held: [], count: 0)
      for_each_loop(st, rec, call, counter + 1, watch)
    }
  }
}

// a throw from the callback closes the iterator
fn call_or_close(
  st: Agent,
  rec: IteratorRecord,
  call: elements.Callback,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  case rt_call.try_run(st, call(_, args)) {
    #(NormalCompletion(result), st) -> #(result, st)
    #(ThrowCompletion(thrown), st) ->
      iter_protocol.close_throw(st, rec.iterator, thrown)
  }
}

fn reduce(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  use rec, func, st <- consumer_with_callback(st, this, args, "reduce")
  let call = rt_call.prepare_call(st, func, mk_undefined())
  let watch = rt_gc.watch(st)
  case args {
    [_, initial, ..] -> reduce_loop(st, rec, call, initial, 0, watch)
    _ ->
      case iter_protocol.iterator_step_value(st, rec) {
        #(None, st) ->
          rt_val.throw_type_error(
            st,
            "Reduce of empty iterator with no initial value",
          )
        #(Some(seed), st) -> reduce_loop(st, rec, call, seed, 1, watch)
      }
  }
}

fn reduce_loop(
  st: Agent,
  rec: IteratorRecord,
  call: elements.Callback,
  acc: JsVal,
  counter: Int,
  watch: rt_gc.Watch,
) -> #(JsVal, Agent) {
  case iter_protocol.iterator_step_value(st, rec) {
    #(None, st) -> #(acc, st)
    #(Some(v), st) -> {
      let args = [acc, v, mk_int(counter)]
      let #(acc, st) = call_or_close(st, rec, call, args)
      let counter = counter + 1
      // each result may be new
      let #(watch, st) =
        rt_gc.between_calls(st, watch, held: [acc], count: counter)
      reduce_loop(st, rec, call, acc, counter, watch)
    }
  }
}

fn every_some(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
  quantifier: Quantifier,
  name: String,
) -> #(JsVal, Agent) {
  use rec, func, st <- consumer_with_callback(st, this, args, name)
  let stop_on = case quantifier {
    Every -> False
    AtLeastOne -> True
  }
  let call = rt_call.prepare_call(st, func, mk_undefined())
  let #(stopped_at, st) =
    step_until(st, rec, call, 0, rt_gc.watch(st), stop_on:)
  let result = case quantifier {
    Every -> option.is_none(stopped_at)
    AtLeastOne -> option.is_some(stopped_at)
  }
  #(mk_bool(result), st)
}

// closes and returns the element once the predicate gives stop_on
fn step_until(
  st: Agent,
  rec: IteratorRecord,
  call: elements.Callback,
  counter: Int,
  watch: rt_gc.Watch,
  stop_on stop_on: Bool,
) -> #(Option(JsVal), Agent) {
  case iter_protocol.iterator_step_value(st, rec) {
    #(None, st) -> #(None, st)
    #(Some(v), st) -> {
      let #(result, st) = call_or_close(st, rec, call, [v, mk_int(counter)])
      case rt_val.to_boolean(result) == stop_on {
        True -> #(
          Some(v),
          iter_protocol.iterator_close_normal(st, rec.iterator),
        )
        False -> {
          let #(watch, st) = rt_gc.between_calls(st, watch, held: [], count: 0)
          step_until(st, rec, call, counter + 1, watch, stop_on:)
        }
      }
    }
  }
}

fn find(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  use rec, func, st <- consumer_with_callback(st, this, args, "find")
  let call = rt_call.prepare_call(st, func, mk_undefined())
  let #(matched, st) =
    step_until(st, rec, call, 0, rt_gc.watch(st), stop_on: True)
  #(option.unwrap(matched, mk_undefined()), st)
}

type Skip {
  Skip(remaining: Int)
  SkipAll
}

fn includes(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  use <- require_iterator_this(st, this, "includes")
  let skip = skipped_elements(st, this, arg_at(args, 1))
  let #(rec, st) = get_iterator_direct_for(st, this, "includes")
  includes_loop(st, rec, first_arg_or_undefined(args), skip)
}

// doesn't coerce, so only integral numbers and infinities pass
fn skipped_elements(st: Agent, this: JsVal, arg: JsVal) -> Skip {
  let negative = fn() {
    close_throw_range(st, this, "includes skippedElements is negative")
  }
  case classify(arg), integral_number(arg) {
    KUndef, _ -> Skip(0)
    KNum(JPosInf), _ -> SkipAll
    KNum(JNegInf), _ -> negative()
    _, None ->
      iter_protocol.close_throw_type(
        st,
        this,
        "includes skippedElements must be an integral number",
      )
    _, Some(n) if n < 0 -> negative()
    _, Some(n) if n > limits.max_safe_integer ->
      close_throw_range(st, this, "includes skippedElements is too large")
    _, Some(n) -> Skip(n)
  }
}

fn includes_loop(
  st: Agent,
  rec: IteratorRecord,
  search: JsVal,
  skip: Skip,
) -> #(JsVal, Agent) {
  case iter_protocol.iterator_step_value(st, rec), skip {
    #(None, st), _ -> #(mk_bool(False), st)
    #(Some(_skipped), st), SkipAll -> includes_loop(st, rec, search, skip)
    #(Some(_skipped), st), Skip(n) if n > 0 ->
      includes_loop(st, rec, search, Skip(n - 1))
    #(Some(v), st), Skip(_) ->
      case rt_val.same_value_zero(v, search) {
        True -> {
          let st = iter_protocol.iterator_close_normal(st, rec.iterator)
          #(mk_bool(True), st)
        }
        False -> includes_loop(st, rec, search, skip)
      }
  }
}

fn join(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  use <- require_iterator_this(st, this, "join")
  let separator = first_arg_or_undefined(args)
  // step 4: only undefined defaults, null joins as "null"
  use sep, st <- iter_protocol.or_close(st, this, fn(st) {
    case classify(separator) {
      KUndef -> #(",", st)
      _ -> rt_val.to_string(st, separator)
    }
  })
  let #(rec, st) = get_iterator_direct_for(st, this, "join")
  join_loop(st, rec, sep, [], 0)
}

fn join_loop(
  st: Agent,
  rec: IteratorRecord,
  sep: String,
  acc: List(String),
  bytes: Int,
) -> #(JsVal, Agent) {
  case iter_protocol.iterator_step_value(st, rec), acc {
    #(None, st), _ -> #(mk_string(string.join(list.reverse(acc), sep)), st)
    #(Some(v), st), [] -> join_part(st, rec, sep, acc, bytes, v)
    #(Some(v), st), _ ->
      join_part(st, rec, sep, acc, bytes + string.byte_size(sep), v)
  }
}

fn join_part(
  st: Agent,
  rec: IteratorRecord,
  sep: String,
  acc: List(String),
  bytes: Int,
  v: JsVal,
) -> #(JsVal, Agent) {
  // step 7.d: nullish values join as empty
  use s, st <- iter_protocol.or_close(st, rec.iterator, fn(st) {
    case classify(v) {
      KUndef | KNull -> #("", st)
      _ -> rt_val.to_string(st, v)
    }
  })
  let bytes = bytes + string.byte_size(s)
  case bytes > limits.max_string_bytes {
    True -> close_throw_range(st, rec.iterator, "Invalid string length")
    False -> join_loop(st, rec, sep, [s, ..acc], bytes)
  }
}

// ignores the return() result, and a missing return is fine
fn dispose(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  case iter_protocol.call_return(st, this) {
    #(Ok(_returned), st) -> #(mk_undefined(), st)
    #(Error(thrown), st) -> rt_store.throw(st, thrown)
  }
}

fn async_dispose(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  let #(promise_h, st) = rt_async.new_promise(st)
  let promise = mk_object(promise_h)
  let st = case iter_protocol.call_return(st, this) {
    #(Error(thrown), st) -> rt_async.promise_reject(st, promise_h, thrown)
    #(Ok(iter_protocol.NoReturnMethod), st) ->
      rt_async.promise_resolve(st, promise_h, mk_undefined())
    #(Ok(iter_protocol.Returned(result)), st) -> {
      let #(wrapper, st) = rt_async.promise_resolve_static(st, result)
      // the return() result is dropped, the promise settles with undefined
      let #(unwrap, st) =
        common.alloc_native_closure(
          st,
          PromiseN(PromiseFinallyValueThunk(mk_undefined())),
          1,
        )
      rt_async.perform_then(
        st,
        wrapper,
        unwrap,
        mk_undefined(),
        promise,
        promise,
      )
    }
  }
  #(promise, st)
}

type IgnoreSetterKey {
  IgnoreSetCtor
  IgnoreSetTag
}

// §27.1.3.2 setterthatignoresprototypeproperties
fn ignore_proto_setter(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
  which: IgnoreSetterKey,
) -> #(JsVal, Agent) {
  let proto = st.realm.iterator.prototype
  case classify(this) {
    KHandle(h) ->
      case h == proto {
        True ->
          rt_val.throw_type_error(
            st,
            "Cannot assign to read only property of Iterator.prototype",
          )
        False -> {
          let val = first_arg_or_undefined(args)
          let key = case which {
            IgnoreSetCtor -> names.constructor
            IgnoreSetTag -> names.symbol_to_string_tag
          }
          let #(ok, st) =
            rt_obj.define_own_data(
              st,
              h,
              key,
              val,
              writable: True,
              enumerable: True,
              configurable: True,
            )
          case ok {
            True -> #(mk_undefined(), st)
            False ->
              rt_val.throw_type_error(
                st,
                "Cannot define property on this receiver",
              )
          }
        }
      }
    _ ->
      rt_val.throw_type_error(
        st,
        "Cannot set property on non-object Iterator receiver",
      )
  }
}

// §7.4.9 getiteratordirect
fn get_iterator_direct_for(
  st: Agent,
  this: JsVal,
  name: String,
) -> #(IteratorRecord, Agent) {
  iter_protocol.get_iterator_direct(st, this, non_object_message(name))
}

fn non_object_message(name: String) -> String {
  "Iterator.prototype." <> name <> " called on non-object"
}

fn require_iterator_this(
  st: Agent,
  this: JsVal,
  name: String,
  cont: fn() -> #(JsVal, Agent),
) -> #(JsVal, Agent) {
  use _h <- require_object_of(st, this, non_object_message(name))
  cont()
}

// callback checked before reading .next, §27.1.4.5 step 3
fn consumer_with_callback(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
  name: String,
  cont: fn(IteratorRecord, JsVal, Agent) -> #(JsVal, Agent),
) -> #(JsVal, Agent) {
  use <- require_iterator_this(st, this, name)
  let func = first_arg_or_undefined(args)
  case rt_val.is_callable(st, func) {
    False ->
      iter_protocol.close_throw_type(
        st,
        this,
        name <> " argument is not callable",
      )
    True -> {
      let #(rec, st) = get_iterator_direct_for(st, this, name)
      cont(rec, func, st)
    }
  }
}

fn require_object_of(
  st: Agent,
  this: JsVal,
  msg: String,
  cont: fn(Handle) -> #(JsVal, Agent),
) -> #(JsVal, Agent) {
  case classify(this) {
    KHandle(h) -> cont(h)
    _ -> rt_val.throw_type_error(st, msg)
  }
}

// next() threw, so the iterator is already broken and isn't closed
fn after_step(
  st: Agent,
  helper_h: Handle,
  rec: IteratorRecord,
  cont: fn(Option(JsVal), Agent) -> #(Option(JsVal), Agent),
) -> #(Option(JsVal), Agent) {
  let #(step, st) =
    rt_call.try_run(st, fn(st) { iter_protocol.iterator_step_value(st, rec) })
  case step {
    NormalCompletion(v) -> cont(v, st)
    ThrowCompletion(thrown) -> rt_store.throw(mark_done(st, helper_h), thrown)
  }
}

fn finish(st: Agent, helper_h: Handle) -> #(Option(JsVal), Agent) {
  #(None, mark_done(st, helper_h))
}

fn close_throw_done(
  st: Agent,
  helper_h: Handle,
  underlying: IteratorRecord,
  thrown: JsVal,
) -> a {
  let #(original, st) =
    iter_protocol.close_and_throw(st, underlying.iterator, thrown)
  rt_store.throw(mark_done(st, helper_h), original)
}

fn close_normal_catch(st: Agent, iter: JsVal) -> #(Result(Nil, JsVal), Agent) {
  let #(out, st) =
    rt_call.try_run(st, fn(st) {
      #(Nil, iter_protocol.iterator_close_normal(st, iter))
    })
  case out {
    NormalCompletion(Nil) -> #(Ok(Nil), st)
    ThrowCompletion(e) -> #(Error(e), st)
  }
}

fn mark_done(st: Agent, helper_h: Handle) -> Agent {
  set_gen_state(st, helper_h, GenCompleted)
}

fn write_counter(st: Agent, helper_h: Handle, counter: Int) -> Agent {
  use kind, _counter <- update_helper(st, helper_h)
  #(kind, counter)
}

fn write_kind(st: Agent, helper_h: Handle, kind: IteratorHelperKind) -> Agent {
  use _kind, counter <- update_helper(st, helper_h)
  #(kind, counter)
}

fn map_helper_body(
  st: Agent,
  helper_h: Handle,
  update: fn(HelperBody) -> HelperBody,
) -> Agent {
  rt_store.cell_update(st, helper_h, fn(cell) {
    case cell {
      SObject(kind: IteratorHelperObj(body:, ..) as helper, ..) ->
        SObject(..cell, kind: IteratorHelperObj(..helper, body: update(body)))
      other -> other
    }
  })
}

fn update_helper(
  st: Agent,
  helper_h: Handle,
  update: fn(IteratorHelperKind, Int) -> #(IteratorHelperKind, Int),
) -> Agent {
  use body <- map_helper_body(st, helper_h)
  case body {
    ClassicHelper(kind:, underlying:, counter:) -> {
      let #(kind, counter) = update(kind, counter)
      ClassicHelper(kind:, underlying:, counter:)
    }
    ZipHelper(..) | ConcatHelper(..) -> body
  }
}

fn finish_after_close(
  st: Agent,
  helper_h: Handle,
  close_res: Result(Nil, JsVal),
) -> #(Option(JsVal), Agent) {
  let st = mark_done(st, helper_h)
  case close_res {
    Error(e) -> rt_store.throw(st, e)
    Ok(Nil) -> #(None, st)
  }
}

type ZipModeOption {
  ShortestOption
  StrictOption
  LongestOption(padding: JsVal)
}

fn zip_mode(opt: ZipModeOption) -> ZipMode {
  case opt {
    ShortestOption -> ZipShortest
    StrictOption -> ZipStrict
    LongestOption(padding: _) -> ZipLongest
  }
}

fn zip(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  let iterables = first_arg_or_undefined(args)
  use _h <- require_object_of(
    st,
    iterables,
    "Iterator.zip iterables argument is not an object",
  )
  let #(mode, st) = zip_options(st, args, "zip")
  let #(input_rec, st) = iter_protocol.get_iterator_sync(st, iterables)
  let #(iters, st) = zip_collect(st, input_rec, [])
  let #(padding, st) = case mode {
    LongestOption(padding: opt) -> zip_padding_iterated(st, opt, iters)
    ShortestOption | StrictOption -> #(unread_padding(iters), st)
  }
  alloc_zip(st, iters, zip_mode(mode), padding, None)
}

fn unread_padding(iters: List(IteratorRecord)) -> List(JsVal) {
  list.map(iters, fn(_iter) { mk_undefined() })
}

fn zip_keyed(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  let iterables = first_arg_or_undefined(args)
  use iterables_h <- require_object_of(
    st,
    iterables,
    "Iterator.zipKeyed iterables argument is not an object",
  )
  let #(mode, st) = zip_options(st, args, "zipKeyed")
  let #(all_keys, st) = rt_obj.own_keys(st, iterables_h)
  let #(#(keys, iters), st) =
    zip_keyed_collect(st, iterables, iterables_h, all_keys, [], [])
  let #(padding, st) = case mode {
    LongestOption(padding: opt) -> zip_keyed_padding(st, opt, keys, iters)
    ShortestOption | StrictOption -> #(unread_padding(iters), st)
  }
  alloc_zip(st, iters, zip_mode(mode), padding, Some(keys))
}

fn zip_options(
  st: Agent,
  args: List(JsVal),
  name: String,
) -> #(ZipModeOption, Agent) {
  let options = arg_at(args, 1)
  case classify(options) {
    KUndef -> #(ShortestOption, st)
    KHandle(_) -> {
      let #(mode_v, st) = rt_obj.get_prop(st, options, names.mode)
      case classify(mode_v) {
        KUndef -> #(ShortestOption, st)
        KStr("shortest") -> #(ShortestOption, st)
        KStr("strict") -> #(StrictOption, st)
        KStr("longest") -> {
          let #(pad, st) = rt_obj.get_prop(st, options, names.padding)
          case classify(pad) {
            KUndef | KHandle(_) -> #(LongestOption(padding: pad), st)
            _ ->
              rt_val.throw_type_error(
                st,
                "Iterator." <> name <> " padding is not an object",
              )
          }
        }
        _ ->
          rt_val.throw_type_error(
            st,
            "Iterator."
              <> name
              <> " mode must be \"shortest\", \"longest\", or \"strict\"",
          )
      }
    }
    _ ->
      rt_val.throw_type_error(
        st,
        "Iterator." <> name <> " options is not an object",
      )
  }
}

fn zip_collect(
  st: Agent,
  input_rec: IteratorRecord,
  acc: List(IteratorRecord),
) -> #(List(IteratorRecord), Agent) {
  let #(step, st) =
    rt_call.try_run(st, fn(st) {
      iter_protocol.iterator_step_value(st, input_rec)
    })
  case step {
    ThrowCompletion(thrown) -> close_all_throw(st, collected_iters(acc), thrown)
    NormalCompletion(None) -> #(list.reverse(acc), st)
    NormalCompletion(Some(v)) -> {
      use rec, st <- or_close_all(
        st,
        fn() { [input_rec.iterator, ..collected_iters(acc)] },
        fn(st) {
          iter_protocol.get_iterator_flattenable(
            st,
            v,
            RejectPrimitives,
            "Iterator.zip input",
          )
        },
      )
      zip_collect(st, input_rec, [rec, ..acc])
    }
  }
}

fn collected_iters(acc: List(IteratorRecord)) -> List(JsVal) {
  list.reverse(acc) |> list.map(fn(rec) { rec.iterator })
}

fn zip_padding_iterated(
  st: Agent,
  padding_option: JsVal,
  iters: List(IteratorRecord),
) -> #(List(JsVal), Agent) {
  let iter_count = list.length(iters)
  case classify(padding_option) {
    KUndef -> #(list.repeat(mk_undefined(), iter_count), st)
    _ -> {
      let opened = list.map(iters, fn(rec) { rec.iterator })
      use pad_rec, st <- or_close_all(st, fn() { opened }, fn(st) {
        iter_protocol.get_iterator_sync(st, padding_option)
      })
      zip_padding_iterated_loop(st, pad_rec, opened, iter_count, [])
    }
  }
}

fn zip_padding_iterated_loop(
  st: Agent,
  pad_rec: IteratorRecord,
  opened: List(JsVal),
  remaining: Int,
  acc: List(JsVal),
) -> #(List(JsVal), Agent) {
  case remaining <= 0 {
    True -> {
      let #(close_res, st) = close_normal_catch(st, pad_rec.iterator)
      case close_res {
        Error(thrown) -> close_all_throw(st, opened, thrown)
        Ok(Nil) -> #(list.reverse(acc), st)
      }
    }
    False -> {
      let #(step, st) =
        rt_call.try_run(st, fn(st) {
          iter_protocol.iterator_step_value(st, pad_rec)
        })
      case step {
        ThrowCompletion(thrown) -> close_all_throw(st, opened, thrown)
        NormalCompletion(None) -> #(
          list.append(list.reverse(acc), list.repeat(mk_undefined(), remaining)),
          st,
        )
        NormalCompletion(Some(v)) ->
          zip_padding_iterated_loop(st, pad_rec, opened, remaining - 1, [
            v,
            ..acc
          ])
      }
    }
  }
}

fn zip_keyed_collect(
  st: Agent,
  iterables: JsVal,
  iterables_h: Handle,
  keys_left: List(PropertyKey),
  keys_acc: List(PropertyKey),
  iters_acc: List(IteratorRecord),
) -> #(#(List(PropertyKey), List(IteratorRecord)), Agent) {
  case keys_left {
    [] -> #(#(list.reverse(keys_acc), list.reverse(iters_acc)), st)
    [key, ..rest] -> {
      let opened = fn() { collected_iters(iters_acc) }
      use desc, st <- or_close_all(st, opened, fn(st) {
        rt_obj.get_own_property(st, iterables_h, key)
      })
      let enumerable = case desc {
        Some(prop) -> types.prop_enumerable(prop)
        None -> False
      }
      case enumerable {
        False ->
          zip_keyed_collect(
            st,
            iterables,
            iterables_h,
            rest,
            keys_acc,
            iters_acc,
          )
        True -> {
          use v, st <- or_close_all(st, opened, fn(st) {
            rt_obj.get_prop(st, iterables, key)
          })
          case classify(v) {
            KUndef ->
              zip_keyed_collect(
                st,
                iterables,
                iterables_h,
                rest,
                keys_acc,
                iters_acc,
              )
            _ -> {
              use rec, st <- or_close_all(st, opened, fn(st) {
                iter_protocol.get_iterator_flattenable(
                  st,
                  v,
                  RejectPrimitives,
                  "Iterator.zipKeyed input",
                )
              })
              zip_keyed_collect(
                st,
                iterables,
                iterables_h,
                rest,
                [key, ..keys_acc],
                [rec, ..iters_acc],
              )
            }
          }
        }
      }
    }
  }
}

fn zip_keyed_padding(
  st: Agent,
  padding_option: JsVal,
  keys: List(PropertyKey),
  iters: List(IteratorRecord),
) -> #(List(JsVal), Agent) {
  case classify(padding_option) {
    KUndef -> #(list.repeat(mk_undefined(), list.length(iters)), st)
    _ -> {
      let opened = list.map(iters, fn(rec) { rec.iterator })
      zip_keyed_padding_loop(st, padding_option, opened, keys, [])
    }
  }
}

fn zip_keyed_padding_loop(
  st: Agent,
  padding_option: JsVal,
  opened: List(JsVal),
  keys_left: List(PropertyKey),
  acc: List(JsVal),
) -> #(List(JsVal), Agent) {
  case keys_left {
    [] -> #(list.reverse(acc), st)
    [key, ..rest] -> {
      use v, st <- or_close_all(st, fn() { opened }, fn(st) {
        rt_obj.get_prop(st, padding_option, key)
      })
      zip_keyed_padding_loop(st, padding_option, opened, rest, [v, ..acc])
    }
  }
}

fn alloc_zip(
  st: Agent,
  iters: List(IteratorRecord),
  mode: ZipMode,
  padding: List(JsVal),
  keys: Option(List(PropertyKey)),
) -> #(JsVal, Agent) {
  let assert Ok(paired) = list.strict_zip(iters, padding)
    as "Iterator.zip padding must have one entry per iterator"
  let members =
    list.map(paired, fn(pair) {
      let #(record, pad) = pair
      ZipOpen(record:, padding: pad)
    })
  alloc_helper_body(st, ZipHelper(members:, mode:, keys:))
}

fn zip_next(
  st: Agent,
  helper_h: Handle,
  members: List(ZipMember),
  mode: ZipMode,
  keys: Option(List(PropertyKey)),
) -> #(Option(JsVal), Agent) {
  case members {
    [] -> finish(st, helper_h)
    _ -> zip_round(st, helper_h, mode, keys, [], members, [])
  }
}

fn zip_round(
  st: Agent,
  helper_h: Handle,
  mode: ZipMode,
  keys: Option(List(PropertyKey)),
  prev: List(ZipMember),
  rest: List(ZipMember),
  results: List(JsVal),
) -> #(Option(JsVal), Agent) {
  case rest {
    [] ->
      zip_emit(st, helper_h, keys, list.reverse(prev), list.reverse(results))
    [member, ..tail] ->
      case member {
        ZipExhausted(padding:) ->
          zip_round(st, helper_h, mode, keys, [member, ..prev], tail, [
            padding,
            ..results
          ])
        ZipOpen(record:, padding:) -> {
          let #(step, st) =
            rt_call.try_run(st, fn(st) {
              iter_protocol.iterator_step_value(st, record)
            })
          case step {
            ThrowCompletion(thrown) ->
              close_all_throw_done(
                st,
                helper_h,
                open_others(prev, tail),
                thrown,
              )
            NormalCompletion(Some(v)) ->
              zip_round(st, helper_h, mode, keys, [member, ..prev], tail, [
                v,
                ..results
              ])
            NormalCompletion(None) ->
              case mode {
                ZipShortest -> {
                  let #(close_res, st) =
                    close_all_normal(st, open_others(prev, tail))
                  finish_after_close(st, helper_h, close_res)
                }
                ZipStrict ->
                  case prev {
                    [] -> zip_strict_check(st, helper_h, tail)
                    _ -> zip_strict_throw(st, helper_h, open_others(prev, tail))
                  }
                ZipLongest ->
                  case open_others(prev, tail) {
                    [] -> finish(st, helper_h)
                    _ ->
                      zip_round(
                        st,
                        helper_h,
                        mode,
                        keys,
                        [ZipExhausted(padding:), ..prev],
                        tail,
                        [padding, ..results],
                      )
                  }
              }
          }
        }
      }
  }
}

fn zip_strict_check(
  st: Agent,
  helper_h: Handle,
  rest: List(ZipMember),
) -> #(Option(JsVal), Agent) {
  case rest {
    [] -> finish(st, helper_h)
    [ZipExhausted(padding: _), ..tail] -> zip_strict_check(st, helper_h, tail)
    [ZipOpen(record:, padding: _), ..tail] -> {
      let #(step, st) =
        rt_call.try_run(st, fn(st) {
          iter_protocol.iterator_step_done(st, record)
        })
      case step {
        ThrowCompletion(thrown) ->
          close_all_throw_done(st, helper_h, open_members(tail), thrown)
        NormalCompletion(True) -> zip_strict_check(st, helper_h, tail)
        NormalCompletion(False) ->
          zip_strict_throw(st, helper_h, [record.iterator, ..open_members(tail)])
      }
    }
  }
}

fn zip_strict_throw(
  st: Agent,
  helper_h: Handle,
  open: List(JsVal),
) -> #(Option(JsVal), Agent) {
  let #(terr, st) =
    rt_val.new_error(
      st,
      TypeError,
      "Iterator.zip strict mode: iterators have different lengths",
    )
  close_all_throw_done(st, helper_h, open, terr)
}

fn zip_emit(
  st: Agent,
  helper_h: Handle,
  keys: Option(List(PropertyKey)),
  members: List(ZipMember),
  results: List(JsVal),
) -> #(Option(JsVal), Agent) {
  let st = zip_write_members(st, helper_h, members)
  case keys {
    None -> {
      let #(arr, st) = realm_ops.alloc_array(st, results)
      #(Some(mk_object(arr)), st)
    }
    Some(ks) -> {
      let #(obj, st) = alloc_zip_keyed_result(st, ks, results)
      #(Some(mk_object(obj)), st)
    }
  }
}

fn alloc_zip_keyed_result(
  st: Agent,
  keys: List(PropertyKey),
  results: List(JsVal),
) -> #(Handle, Agent) {
  let #(h, st) = rt_obj.new_object(st, None)
  let st =
    list.zip(keys, results)
    |> list.fold(st, fn(st, pair) {
      let #(key, v) = pair
      let #(_ok, st) =
        rt_obj.define_own_data(
          st,
          h,
          key,
          v,
          writable: True,
          enumerable: True,
          configurable: True,
        )
      st
    })
  #(h, st)
}

fn zip_return(
  st: Agent,
  helper_h: Handle,
  members: List(ZipMember),
) -> #(Option(JsVal), Agent) {
  let #(close_res, st) = close_all_normal(st, open_members(members))
  finish_after_close(st, helper_h, close_res)
}

fn open_others(prev: List(ZipMember), tail: List(ZipMember)) -> List(JsVal) {
  list.append(open_members(list.reverse(prev)), open_members(tail))
}

fn open_members(members: List(ZipMember)) -> List(JsVal) {
  list.filter_map(members, fn(m) {
    case m {
      ZipOpen(record:, ..) -> Ok(record.iterator)
      ZipExhausted(padding: _) -> Error(Nil)
    }
  })
}

fn or_close_all(
  st: Agent,
  iters: fn() -> List(JsVal),
  body: fn(Agent) -> #(a, Agent),
  cont: fn(a, Agent) -> #(b, Agent),
) -> #(b, Agent) {
  case rt_call.try_run(st, body) {
    #(NormalCompletion(v), st) -> cont(v, st)
    #(ThrowCompletion(thrown), st) -> close_all_throw(st, iters(), thrown)
  }
}

fn close_all_throw(st: Agent, iters: List(JsVal), original: JsVal) -> a {
  let st =
    list.fold(list.reverse(iters), st, fn(st, it) {
      let #(_superseded, st) = iter_protocol.call_return(st, it)
      st
    })
  rt_store.throw(st, original)
}

fn close_all_throw_done(
  st: Agent,
  helper_h: Handle,
  open: List(JsVal),
  thrown: JsVal,
) -> a {
  let st =
    list.fold(list.reverse(open), st, fn(st, it) {
      let #(_superseded, st) = iter_protocol.call_return(st, it)
      st
    })
  rt_store.throw(mark_done(st, helper_h), thrown)
}

fn close_all_normal(
  st: Agent,
  iters: List(JsVal),
) -> #(Result(Nil, JsVal), Agent) {
  list.fold(list.reverse(iters), #(Ok(Nil), st), fn(acc, it) {
    let #(completion, st) = acc
    case completion {
      Ok(Nil) -> close_normal_catch(st, it)
      Error(e) -> {
        let #(_superseded, st) = iter_protocol.call_return(st, it)
        #(Error(e), st)
      }
    }
  })
}

fn zip_write_members(
  st: Agent,
  helper_h: Handle,
  members: List(ZipMember),
) -> Agent {
  use body <- map_helper_body(st, helper_h)
  case body {
    ZipHelper(mode:, keys:, members: _) -> ZipHelper(members:, mode:, keys:)
    ClassicHelper(..) | ConcatHelper(..) -> body
  }
}

fn concat(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  concat_validate(st, args, [])
}

fn concat_validate(
  st: Agent,
  items: List(JsVal),
  acc: List(ConcatItem),
) -> #(JsVal, Agent) {
  case items {
    [] ->
      alloc_helper_body(
        st,
        ConcatHelper(remaining: list.reverse(acc), inner: None),
      )
    [item, ..rest] ->
      case classify(item) {
        KHandle(_) -> {
          let #(method, st) = rt_obj.get_prop(st, item, names.symbol_iterator)
          case classify(method) {
            KUndef | KNull ->
              rt_val.throw_type_error(
                st,
                "Iterator.concat argument is not iterable",
              )
            _ ->
              case rt_val.is_callable(st, method) {
                True ->
                  concat_validate(st, rest, [
                    ConcatItem(open_method: method, iterable: item),
                    ..acc
                  ])
                False ->
                  rt_val.throw_type_error(
                    st,
                    "Iterator.concat argument [Symbol.iterator] is not callable",
                  )
              }
          }
        }
        _ ->
          rt_val.throw_type_error(
            st,
            "Iterator.concat argument is not an object",
          )
      }
  }
}

fn concat_next(
  st: Agent,
  helper_h: Handle,
  remaining: List(ConcatItem),
  inner: Option(IteratorRecord),
) -> #(Option(JsVal), Agent) {
  case inner {
    Some(inner_rec) -> {
      let #(step, st) =
        rt_call.try_run(st, fn(st) {
          iter_protocol.iterator_step_value(st, inner_rec)
        })
      case step {
        ThrowCompletion(thrown) ->
          rt_store.throw(concat_mark_done(st, helper_h), thrown)
        NormalCompletion(Some(v)) -> #(Some(v), st)
        NormalCompletion(None) -> {
          let st = concat_write(st, helper_h, remaining, None)
          concat_open_next(st, helper_h, remaining)
        }
      }
    }
    None -> concat_open_next(st, helper_h, remaining)
  }
}

fn concat_open_next(
  st: Agent,
  helper_h: Handle,
  remaining: List(ConcatItem),
) -> #(Option(JsVal), Agent) {
  case remaining {
    [] -> #(None, concat_mark_done(st, helper_h))
    [ConcatItem(open_method: method, iterable:), ..rest] ->
      case rt_call.try_call(st, method, iterable, []) {
        #(rt_call.ThrowCompletion(thrown), st) ->
          rt_store.throw(concat_mark_done(st, helper_h), thrown)
        #(rt_call.NormalCompletion(iter), st) -> {
          let #(open, st) =
            rt_call.try_run(st, fn(st) {
              iter_protocol.get_iterator_direct(
                st,
                iter,
                "Result of the Symbol.iterator method is not an object",
              )
            })
          case open {
            ThrowCompletion(thrown) ->
              rt_store.throw(concat_mark_done(st, helper_h), thrown)
            NormalCompletion(inner) -> {
              let st = concat_write(st, helper_h, rest, Some(inner))
              concat_next(st, helper_h, rest, Some(inner))
            }
          }
        }
      }
  }
}

fn concat_return(
  st: Agent,
  helper_h: Handle,
  inner: Option(IteratorRecord),
) -> #(Option(JsVal), Agent) {
  let #(close_res, st) = case inner {
    Some(inner_rec) -> close_normal_catch(st, inner_rec.iterator)
    None -> #(Ok(Nil), st)
  }
  finish_after_close(concat_mark_done(st, helper_h), helper_h, close_res)
}

fn concat_mark_done(st: Agent, helper_h: Handle) -> Agent {
  let st = mark_done(st, helper_h)
  use body <- map_helper_body(st, helper_h)
  case body {
    ConcatHelper(remaining:, inner: _) -> ConcatHelper(remaining:, inner: None)
    ClassicHelper(..) | ZipHelper(..) -> body
  }
}

fn concat_write(
  st: Agent,
  helper_h: Handle,
  remaining: List(ConcatItem),
  inner: Option(IteratorRecord),
) -> Agent {
  use body <- map_helper_body(st, helper_h)
  case body {
    ConcatHelper(..) -> ConcatHelper(remaining:, inner:)
    ClassicHelper(..) | ZipHelper(..) -> body
  }
}
