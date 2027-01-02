//// natives that let node's util.inspect, util.types and structuredClone look
//// inside values in ways javascript itself can't

import arc/host.{type Context, type HostMethod, HostMethod}
import arc/internal/ordered_entries
import arc/rt/async as rt_async
import arc/rt/obj as rt_obj
import arc/rt/prop_map
import arc/rt/store as rt_store
import arc/rt/types.{
  type JsVal, ArgumentsObj, ArrayBufferObj, ArrayIterator, ArrayObj,
  AsyncFromSyncIterator, AsyncGeneratorObj, BigIntObj, BooleanObj, BoundFn,
  BytecodeFn, CompiledFn, DataViewObj, DateObj, DisposableStackObj, ErrorObj,
  FinalizationRegistryObj, GeneratorObj, GlobalObj, HostObj, IntlObj,
  IteratorHelperObj, MapIterEntries, MapIterKeys, MapIterValues, MapIterator,
  MapObj, ModuleNamespace, NativeFn, NumberObj, PromiseFulfilled, PromiseObj,
  PromisePending, PromiseRejected, ProxyObj, RawJsonObj, RegExpObj, SObject,
  SetIterEntries, SetIterValues, SetIterator, SetObj, ShadowRealmObj, Shared,
  StringIterator, StringObj, SymbolObj, TemporalObj, TypedArrayObj, WeakMapObj,
  WeakRefObj, WeakSetObj, WrapForValidIteratorObj, map_key_to_js, mk_bool,
  mk_int, mk_null, mk_object, mk_string, mk_undefined,
}
import arc/rt/val as rt_val
import gleam/dict
import gleam/list
import gleam/option.{None, Some}

type Reply(host) =
  #(Result(JsVal, JsVal), Context(host))

pub fn natives() -> List(HostMethod(host)) {
  [
    // the engine's name for what a value is, "" for a primitive
    HostMethod("kind", 1, fn(ctx, args, _this) {
      #(Ok(mk_string(kind(ctx, host.first_arg(args)))), ctx)
    }),
    // a copy of an object that is plain data all the way down, undefined if it
    // isn't or the WeakMap given with it has something in it
    HostMethod("cloneData", 2, fn(ctx, args, _this) {
      let copied = case args {
        [value, apart, ..] -> host.clone_data(ctx, value, apart:)
        _ -> None
      }
      case copied {
        Some(#(copy, ctx)) -> #(Ok(copy), ctx)
        None -> #(Ok(mk_undefined()), ctx)
      }
    }),
    HostMethod("markPromiseAsHandled", 1, fn(ctx, args, _this) {
      let agent = case rt_async.as_promise(ctx.agent, host.first_arg(args)) {
        Some(promise) -> rt_async.promise_mark_handled(ctx.agent, promise)
        None -> ctx.agent
      }
      #(Ok(mk_undefined()), host.Context(..ctx, agent:))
    }),
    // [0 pending | 1 fulfilled | 2 rejected, result], undefined if no promise
    HostMethod("promiseDetails", 1, fn(ctx, args, _this) {
      case promise_state(ctx, host.first_arg(args)) {
        Some(PromisePending(..)) -> pair(ctx, mk_int(0), mk_undefined())
        Some(PromiseFulfilled(value)) -> pair(ctx, mk_int(1), value)
        Some(PromiseRejected(reason)) -> pair(ctx, mk_int(2), reason)
        None -> #(Ok(mk_undefined()), ctx)
      }
    }),
    // [target, handler], both null once revoked; undefined if no proxy
    HostMethod("proxyDetails", 1, fn(ctx, args, _this) {
      case object_kind(ctx, host.first_arg(args)) {
        Some(ProxyObj(revoked: True, ..)) -> pair(ctx, mk_null(), mk_null())
        Some(ProxyObj(target:, handler:, revoked: False)) ->
          pair(ctx, mk_object(target), mk_object(handler))
        _ -> #(Ok(mk_undefined()), ctx)
      }
    }),
    // [entries as a flat list, whether they run key, value, ...], holding what
    // a map or set iterator has left to visit, or all of a weak map or set
    HostMethod("previewEntries", 1, fn(ctx, args, _this) {
      case preview(ctx, host.first_arg(args)) {
        None -> #(Ok(mk_undefined()), ctx)
        Some(#(entries, keyed)) -> {
          let #(entries, ctx) = host.array(ctx, entries)
          pair(ctx, entries, mk_bool(keyed))
        }
      }
    }),
    // whether a typed array or data view was made with no length, so that
    // it follows its buffer as the buffer is resized
    HostMethod("tracksLength", 1, fn(ctx, args, _this) {
      let tracks = case object_kind(ctx, host.first_arg(args)) {
        Some(TypedArrayObj(length: None, ..)) -> True
        Some(DataViewObj(byte_length: None, ..)) -> True
        _ -> False
      }
      #(Ok(mk_bool(tracks)), ctx)
    }),
    // whether an array or typed array has no keys but its indices and length
    HostMethod("onlyIndices", 1, fn(ctx, args, _this) {
      #(Ok(mk_bool(only_indices(ctx, host.first_arg(args)))), ctx)
    }),
  ]
}

fn only_indices(ctx: Context(host), value: JsVal) -> Bool {
  let cell =
    rt_val.handle_of(value) |> option.map(rt_store.cell_get(ctx.agent, _))
  case cell {
    Some(SObject(kind: TypedArrayObj(..), props:, ..))
    | Some(SObject(kind: ArrayObj(..), props:, ..)) -> prop_map.is_empty(props)
    _ -> False
  }
}

fn pair(ctx: Context(host), a: JsVal, b: JsVal) -> Reply(host) {
  let #(array, ctx) = host.array(ctx, [a, b])
  #(Ok(array), ctx)
}

fn object_kind(
  ctx: Context(host),
  value: JsVal,
) -> option.Option(types.ObjKind) {
  use h <- option.then(rt_val.handle_of(value))
  case rt_store.cell_get(ctx.agent, h) {
    SObject(kind:, ..) -> Some(kind)
    _ -> None
  }
}

fn promise_state(
  ctx: Context(host),
  value: JsVal,
) -> option.Option(types.PromiseState) {
  case object_kind(ctx, value) {
    Some(PromiseObj(state:, ..)) -> Some(state)
    _ -> None
  }
}

fn kind(ctx: Context(host), value: JsVal) -> String {
  case rt_val.handle_of(value) {
    None -> ""
    Some(h) ->
      case object_kind(ctx, value) {
        None ->
          case rt_obj.is_opaque_object(ctx.agent, h) {
            True -> "opaque"
            False -> "object"
          }
        Some(kind) -> kind_name(kind)
      }
  }
}

fn kind_name(kind: types.ObjKind) -> String {
  case kind {
    ArrayObj(..) -> "array"
    ArgumentsObj(..) -> "arguments"
    StringObj(..) -> "string_object"
    NumberObj(..) -> "number_object"
    BooleanObj(..) -> "boolean_object"
    BigIntObj(..) -> "bigint_object"
    SymbolObj(..) -> "symbol_object"
    BytecodeFn(template:, ..) ->
      function_name(template.is_async, template.is_generator)
    CompiledFn(flags:, ..) -> function_name(flags.is_async, flags.is_generator)
    NativeFn(..) | BoundFn(..) -> "function"
    ErrorObj(..) -> "error"
    MapObj(..) -> "map"
    SetObj(..) -> "set"
    WeakMapObj(..) -> "weak_map"
    WeakSetObj(..) -> "weak_set"
    DateObj(..) -> "date"
    RegExpObj(..) -> "regexp"
    ArrayBufferObj(storage: Shared(..)) -> "shared_array_buffer"
    ArrayBufferObj(..) -> "array_buffer"
    TypedArrayObj(..) -> "typed_array"
    DataViewObj(..) -> "data_view"
    ModuleNamespace(..) -> "module_namespace"
    ProxyObj(..) -> "proxy"
    MapIterator(..) -> "map_iterator"
    SetIterator(..) -> "set_iterator"
    PromiseObj(..) -> "promise"
    GeneratorObj(..) | AsyncGeneratorObj(..) -> "generator_object"
    ArrayIterator(..) -> "array_iterator"
    StringIterator(..) -> "string_iterator"
    AsyncFromSyncIterator(..)
    | IteratorHelperObj(..)
    | WrapForValidIteratorObj(..) -> "iterator_helper"
    WeakRefObj(..) -> "weak_ref"
    FinalizationRegistryObj(..) -> "finalization_registry"
    GlobalObj -> "global"
    IntlObj(..) -> "intl"
    TemporalObj(..) -> "temporal"
    DisposableStackObj(..) -> "disposable_stack"
    ShadowRealmObj(..) -> "shadow_realm"
    types.RealmObj(..) -> "realm"
    RawJsonObj(..) -> "raw_json"
    HostObj(..) -> "host"
    _ -> "object"
  }
}

fn function_name(is_async: Bool, is_generator: Bool) -> String {
  case is_async, is_generator {
    True, True -> "async_generator_function"
    True, False -> "async_function"
    False, True -> "generator_function"
    False, False -> "function"
  }
}

fn preview(
  ctx: Context(host),
  value: JsVal,
) -> option.Option(#(List(JsVal), Bool)) {
  case object_kind(ctx, value) {
    Some(MapIterator(target:, index:, kind:)) -> {
      let left = case rt_store.cell_get(ctx.agent, target) {
        SObject(kind: MapObj(entries:), ..) -> rest(entries, index, [])
        _ -> []
      }
      Some(case kind {
        MapIterKeys -> #(list.map(left, fn(e) { map_key_to_js(e.0) }), False)
        MapIterValues -> #(list.map(left, fn(e) { e.1 }), False)
        MapIterEntries -> #(
          list.flat_map(left, fn(e) { [map_key_to_js(e.0), e.1] }),
          True,
        )
      })
    }
    Some(SetIterator(target:, index:, kind:)) -> {
      let left = case rt_store.cell_get(ctx.agent, target) {
        SObject(kind: SetObj(entries:), ..) -> rest(entries, index, [])
        _ -> []
      }
      Some(case kind {
        SetIterValues -> #(list.map(left, fn(e) { e.1 }), False)
        SetIterEntries -> #(list.flat_map(left, fn(e) { [e.1, e.1] }), True)
      })
    }
    Some(WeakMapObj(entries:)) ->
      Some(#(
        dict.to_list(entries)
          |> list.flat_map(fn(e) { [e.0, e.1] }),
        True,
      ))
    Some(WeakSetObj(entries:)) -> Some(#(dict.keys(entries), False))
    _ -> None
  }
}

// a finished iterator's cursor is -1
fn rest(
  entries: ordered_entries.OrderedEntries(k, v),
  cursor: Int,
  found: List(#(k, v)),
) -> List(#(k, v)) {
  case cursor < 0 {
    True -> []
    False ->
      case ordered_entries.next_from(entries, cursor) {
        None -> list.reverse(found)
        Some(#(next, key, value)) ->
          rest(entries, next, [#(key, value), ..found])
      }
  }
}
