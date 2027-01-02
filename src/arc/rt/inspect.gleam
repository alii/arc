import arc/bytecode/key.{
  type PropertyKey, Index, Named, Private, PrivateMethod, Symbol, named,
}
import arc/bytecode/names
import arc/bytecode/symbol
import arc/internal/ordered_entries
import arc/rt/buffer
import arc/rt/elements
import arc/rt/error_stack
import arc/rt/intl_data
import arc/rt/js_string
import arc/rt/obj as rt_obj
import arc/rt/prop_map.{type PropMap}
import arc/rt/store as rt_store
import arc/rt/temporal_data.{
  type TemporalData, TemporalDate, TemporalDateTime, TemporalDuration,
  TemporalInstant, TemporalMonthDay, TemporalTime, TemporalYearMonth,
  TemporalZonedDateTime,
}
import arc/rt/types.{
  type Agent, type Handle, type JsElements, type JsVal, type Property,
  ArgumentsObj, ArrayBufferObj, ArrayIterator, ArrayObj, AsyncFromSyncIterator,
  AsyncGeneratorObj, BigIntObj, BooleanObj, BoundFn, BytecodeFn, CompiledFn,
  DataProperty, DataViewObj, DateObj, DisposableStackObj, ErrorObj,
  FinalizationRegistryObj, GeneratorObj, HostObj, IntlObj, IteratorHelperObj,
  KBig, KBool, KHandle, KNull, KNum, KStr, KSym, KTdz, KUndef, MapIterator,
  MapObj, ModuleNamespace, NativeFn, NumberObj, Ordinary, PromiseObj, ProxyObj,
  RawJsonObj, RegExpObj, RegExpStringIterator, SObject, SetIterator, SetObj,
  Shared, StringIterator, StringObj, SymbolObj, TemporalObj, TypedArrayObj,
  WeakMapObj, WeakSetObj, WrapForValidIteratorObj, classify,
}
import arc/rt/val as rt_val
import gleam/bool
import gleam/dict
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/set.{type Set}
import gleam/string

const max_items = 100

// read only: never invokes js, safe on error paths
pub fn describe(st: Agent, val: JsVal) -> String {
  inspect_at_depth(st, val, 0, set.new()) |> valid
}

// property names and the sources of regexes can have halves of surrogate pairs
@external(erlang, "arc_rt_wtf8_ffi", "valid")
fn valid(text: String) -> String

fn inspect_at_depth(
  st: Agent,
  val: JsVal,
  depth: Int,
  visited: Set(Handle),
) -> String {
  case classify(val) {
    KUndef -> "undefined"
    KNull -> "null"
    KBool(True) -> "true"
    KBool(False) -> "false"
    KNum(n) -> rt_val.jsnum_to_string(n)
    KStr(s) -> "'" <> escape_string(s) <> "'"
    KSym(id) -> "Symbol(" <> option.unwrap(symbol.description(id), "") <> ")"
    KBig(n) -> int.to_string(n) <> "n"
    KTdz -> "<uninitialized>"
    KHandle(h) ->
      case set.contains(visited, h) {
        True -> "[Circular]"
        False -> inspect_object(st, h, depth, set.insert(visited, h))
      }
  }
}

fn escape_string(s: String) -> String {
  s
  |> string.replace("\\", "\\\\")
  |> string.replace("'", "\\'")
  |> string.replace("\n", "\\n")
  |> string.replace("\r", "\\r")
  |> string.replace("\t", "\\t")
}

fn inspect_object(
  st: Agent,
  h: Handle,
  depth: Int,
  visited: Set(Handle),
) -> String {
  case rt_obj.as_sobject(rt_store.cell_get(st, h)) {
    SObject(kind:, props:, elements:, ..) ->
      case kind {
        ArrayObj(length:) -> inspect_array(st, elements, length, depth, visited)
        CompiledFn(..) | BytecodeFn(..) | NativeFn(..) | BoundFn(..) -> {
          let name = case rt_obj.ordinary_own_property(st, h, names.name) {
            Some(DataProperty(value:, ..)) ->
              case classify(value) {
                KStr(n) -> n
                _ -> ""
              }
            _ -> ""
          }
          case name {
            "" -> "[Function (anonymous)]"
            n -> "[Function: " <> n <> "]"
          }
        }
        PromiseObj(..) -> "Promise {}"
        ProxyObj(..) ->
          case rt_val.is_callable(st, types.mk_object(h)) {
            True -> "[Function (Proxy)]"
            False -> "Proxy {}"
          }
        GeneratorObj(_) -> "Object [Generator] {}"
        AsyncGeneratorObj(_) -> "Object [AsyncGenerator] {}"
        ArgumentsObj(length:, ..) ->
          "[Arguments] " <> inspect_array(st, elements, length, depth, visited)
        StringObj(value:) ->
          "[String: '" <> escape_string(js_string.text(value)) <> "']"
        NumberObj(value: n) -> "[Number: " <> rt_val.jsnum_to_string(n) <> "]"
        BooleanObj(value: True) -> "[Boolean: true]"
        BooleanObj(value: False) -> "[Boolean: false]"
        BigIntObj(value: bi) -> "[BigInt: " <> int.to_string(bi) <> "n]"
        SymbolObj(value: sym) ->
          "[Symbol: "
          <> inspect_at_depth(st, types.mk_symbol(sym), depth, visited)
          <> "]"
        MapObj(entries:) ->
          "Map(" <> int.to_string(ordered_entries.size(entries)) <> ")"
        SetObj(entries:) ->
          "Set(" <> int.to_string(ordered_entries.size(entries)) <> ")"
        WeakMapObj(_) -> "WeakMap {}"
        WeakSetObj(_) -> "WeakSet {}"
        ArrayIterator(..) -> "Object [Array Iterator] {}"
        StringIterator(..) -> "Object [String Iterator] {}"
        RegExpStringIterator(..) -> "Object [RegExp String Iterator] {}"
        SetIterator(..) -> "Object [Set Iterator] {}"
        MapIterator(..) -> "Object [Map Iterator] {}"
        AsyncFromSyncIterator(..) -> "Object [Async-from-Sync Iterator] {}"
        DateObj(time:) ->
          case classify(time) {
            types.KNum(types.JInt(t)) -> "Date(" <> int.to_string(t) <> ")"
            _ -> "Invalid Date"
          }
        RegExpObj(source:, flags:, ..) -> {
          let source = case source {
            "" -> "(?:)"
            p -> p
          }
          "/" <> source <> "/" <> flags
        }
        DataViewObj(..) -> "DataView {}"
        ArrayBufferObj(storage: Shared(..) as storage) ->
          "SharedArrayBuffer { byteLength: "
          <> int.to_string(buffer.storage_byte_size(storage))
          <> " }"
        ArrayBufferObj(storage:) ->
          "ArrayBuffer { byteLength: "
          <> int.to_string(buffer.storage_byte_size(storage))
          <> " }"
        TypedArrayObj(buffer: buf, elem_kind:, byte_offset:, length:) ->
          types.typed_array_name(elem_kind)
          <> "("
          <> int.to_string(buffer.view_length(
            st,
            buffer.View(buffer: buf, elem_kind:, byte_offset:, length:),
          ))
          <> ")"
        IteratorHelperObj(..) -> "[Iterator Helper]"
        WrapForValidIteratorObj(..) -> "[Iterator]"
        ModuleNamespace(exports:) ->
          "[Module: { "
          <> string.join(
            list.sort(dict.keys(exports), js_string.compare_texts),
            ", ",
          )
          <> " }]"
        RawJsonObj(raw:) -> "[RawJSON " <> raw <> "]"
        ErrorObj(_) -> error_display(st, h) |> option.unwrap("[Error]")
        IntlObj(data:, ..) ->
          "[Intl."
          <> intl_data.service_name(intl_data.intl_service(data))
          <> "]"
        TemporalObj(data:) -> temporal_label(data)
        DisposableStackObj(async: False, ..) -> "DisposableStack {}"
        DisposableStackObj(async: True, ..) -> "AsyncDisposableStack {}"
        FinalizationRegistryObj(..) -> "FinalizationRegistry {}"
        types.WeakRefObj(..) -> "WeakRef {}"
        types.ShadowRealmObj(..) -> "ShadowRealm {}"
        types.RealmObj(..) -> "realm"
        Ordinary | types.GlobalObj | types.WatchedObj | HostObj(_) -> {
          let body = inspect_plain_object(st, props, elements, depth, visited)
          case prop_map.data_value(props, names.symbol_to_string_tag) {
            Some(value) ->
              case classify(value) {
                KStr(t) -> "Object [" <> t <> "] " <> body
                _ -> body
              }
            _ -> body
          }
        }
      }
    _ -> "[Object]"
  }
}

fn inspect_array(
  st: Agent,
  elements: JsElements,
  length: Int,
  depth: Int,
  visited: Set(Handle),
) -> String {
  case depth > 2 {
    True -> "[Array]"
    False -> {
      let items =
        inspect_array_loop(st, elements, 0, length, depth, visited, [])
      "[ " <> string.join(items, ", ") <> " ]"
    }
  }
}

fn inspect_array_loop(
  st: Agent,
  elements: JsElements,
  idx: Int,
  length: Int,
  depth: Int,
  visited: Set(Handle),
  acc: List(String),
) -> List(String) {
  case idx >= length, idx >= max_items {
    True, _ -> list.reverse(acc)
    False, True ->
      list.reverse([
        "… " <> int.to_string(length - max_items) <> " more items",
        ..acc
      ])
    False, False -> {
      let item =
        elements.get_option(elements, idx)
        |> option.map(inspect_at_depth(st, _, depth + 1, visited))
        |> option.unwrap("<empty>")
      inspect_array_loop(st, elements, idx + 1, length, depth, visited, [
        item,
        ..acc
      ])
    }
  }
}

fn inspect_plain_object(
  st: Agent,
  props: PropMap(Property),
  elements: JsElements,
  depth: Int,
  visited: Set(Handle),
) -> String {
  case depth > 2 {
    True -> "[Object]"
    False -> {
      let visible =
        ordered_property_pairs(props)
        |> list.filter_map(fn(pair) {
          case pair {
            #(key, DataProperty(enumerable: True, value: val, ..)) ->
              Ok(#(key, val))
            _ -> Error(Nil)
          }
        })
      let visible =
        elements.numbered(elements)
        |> list.map(fn(pair) { #(Index(pair.0), pair.1) })
        |> list.append(visible)
      let total = list.length(visible)
      let entries =
        list.take(visible, max_items)
        |> list.map(fn(pair) {
          let #(pk, val) = pair
          key.to_text(pk)
          <> ": "
          <> inspect_at_depth(st, val, depth + 1, visited)
        })
      let entries = case total > max_items {
        True ->
          list.append(entries, [
            "… " <> int.to_string(total - max_items) <> " more",
          ])
        False -> entries
      }
      case entries {
        [] -> "{}"
        _ -> "{ " <> string.join(entries, ", ") <> " }"
      }
    }
  }
}

fn ordered_property_pairs(
  props: PropMap(Property),
) -> List(#(PropertyKey, Property)) {
  let #(idx, named) =
    prop_map.fold(props, #([], []), fn(acc, key, prop) {
      let #(idx, named) = acc
      case key {
        Index(i) -> #([#(i, prop), ..idx], named)
        Named(..) | Private(..) -> #(idx, [#(key, prop), ..named])
        Symbol(..) | PrivateMethod(..) -> acc
      }
    })
  let idx =
    list.sort(idx, fn(a, b) { int.compare(a.0, b.0) })
    |> list.map(fn(pair) { #(Index(pair.0), pair.1) })
  let named =
    list.sort(named, fn(a, b) {
      int.compare(types.prop_seq(a.1), types.prop_seq(b.1))
    })
  list.append(idx, named)
}

pub fn format_error(st: Agent, val: JsVal) -> String {
  case classify(val) {
    KStr(s) -> s
    KHandle(h) -> error_display(st, h) |> option.unwrap(describe(st, val))
    _ -> describe(st, val)
  }
}

fn temporal_label(data: TemporalData) -> String {
  case data {
    TemporalInstant(..) -> "Temporal.Instant {}"
    TemporalDate(..) -> "Temporal.PlainDate {}"
    TemporalTime(..) -> "Temporal.PlainTime {}"
    TemporalDateTime(..) -> "Temporal.PlainDateTime {}"
    TemporalYearMonth(..) -> "Temporal.PlainYearMonth {}"
    TemporalMonthDay(..) -> "Temporal.PlainMonthDay {}"
    TemporalDuration(..) -> "Temporal.Duration {}"
    TemporalZonedDateTime(..) -> "Temporal.ZonedDateTime {}"
  }
}

fn error_display(st: Agent, h: Handle) -> Option(String) {
  case rt_store.cell_get(st, h) {
    SObject(kind: ErrorObj(stack:), ..) -> {
      let stack =
        error_stack.text(st, stack)
        |> option.lazy_or(fn() { error_property(st, h, "stack", 100) })
      Some(case stack {
        Some(s) -> s
        None -> {
          let name =
            error_property(st, h, "name", 100) |> option.unwrap("Error")
          let message =
            error_property(st, h, "message", 100) |> option.unwrap("")
          case name, message {
            "", _ -> message
            _, "" -> name
            _, _ -> name <> ": " <> message
          }
        }
      })
    }
    _ -> None
  }
}

fn error_property(
  st: Agent,
  h: Handle,
  key: String,
  fuel: Int,
) -> Option(String) {
  use <- bool.guard(fuel <= 0, None)
  case rt_obj.as_sobject(rt_store.cell_get(st, h)) {
    SObject(props:, proto:, ..) ->
      case prop_map.get(props, named(key)) {
        Ok(DataProperty(value:, ..)) ->
          case classify(value) {
            KStr(s) -> Some(s)
            _ -> None
          }
        Ok(_) -> None
        Error(Nil) ->
          case proto {
            Some(parent) -> error_property(st, parent, key, fuel - 1)
            None -> None
          }
      }
    _ -> None
  }
}
