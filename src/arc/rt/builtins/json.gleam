import arc/bytecode/key.{type PropertyKey, Index, Named, Private, named}
import arc/bytecode/names
import arc/rt/abstract_ops as rt_abstract_ops
import arc/rt/builtins/common
import arc/rt/builtins/helpers
import arc/rt/builtins/json_error.{
  type JsonParseError, ParseFailure, RawJsonEmpty, RawJsonNotPrimitive,
  RawJsonSurroundingWhitespace, TrailingContent,
}
import arc/rt/builtins/realm_ops
import arc/rt/call as rt_call
import arc/rt/integrity
import arc/rt/limits
import arc/rt/obj as rt_obj
import arc/rt/prop_map.{type PropMap}
import arc/rt/realm as rt_realm
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Handle, type JsNum, type JsVal, type JsonNative, BigIntObj,
  BooleanObj, JFloat, JInt, JNan, JNegInf, JPosInf, JsonIsRawJson, JsonN,
  JsonParse, JsonRawJson, JsonStringify, KBig, KBool, KHandle, KNull, KNum, KStr,
  KSym, KUndef, NumberObj, Ordinary, RawJsonObj, SObject, SShapedObject,
  StringKey, StringObj, classify, mk_bool, mk_null, mk_number, mk_object,
  mk_string, mk_undefined, plain_object,
}
import arc/rt/val as rt_val
import gleam/bit_array
import gleam/bool
import gleam/dict
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set.{type Set}
import gleam/string
import gleam/string_tree.{type StringTree}

pub fn init(
  st: Agent,
  object_proto: Handle,
  function_proto: Handle,
  realm: Int,
) -> #(Handle, Agent) {
  let #(methods, st) =
    common.alloc_methods(st, function_proto, [
      #("parse", JsonN(JsonParse(realm:)), 2),
      #("stringify", JsonN(JsonStringify(realm:)), 3),
      #("rawJSON", JsonN(JsonRawJson(realm:)), 1),
      #("isRawJSON", JsonN(JsonIsRawJson(realm:)), 1),
    ])

  common.init_namespace(st, object_proto, "JSON", methods)
}

// body runs in the function's realm, callbacks in the caller's
pub fn dispatch(
  st: Agent,
  native: JsonNative,
  _this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let caller_realm = st.realm.id
  use st <- rt_realm.with_realm(st, native.realm)
  case native {
    JsonParse(_) -> json_parse(st, args, caller_realm)
    JsonStringify(_) -> json_stringify(st, args, caller_realm)
    JsonRawJson(_) -> json_raw_json(st, args)
    JsonIsRawJson(_) -> json_is_raw_json(st, args)
  }
}

fn call_in_caller_realm(
  st: Agent,
  caller: Int,
  callee: JsVal,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  use st <- rt_realm.with_realm(st, caller)
  rt_call.call(st, callee, this, args)
}

// §25.5.1
fn json_parse(
  st: Agent,
  args: List(JsVal),
  caller_realm: Int,
) -> #(JsVal, Agent) {
  let #(json_text, st) =
    rt_val.to_string(st, helpers.first_arg_or_undefined(args))
  let bytes = bit_array.from_string(json_text)
  let reviver = helpers.arg_at(args, 1)
  // iscallable has no side effects, so it can run before the parse
  let revive = rt_val.is_callable(st, reviver)
  let plain = case revive {
    True -> ParseMiss
    False -> plain_parse(st, bytes)
  }
  case plain {
    Parsed(value:, st:) -> #(value, st)
    ParseMiss -> parse_general(st, bytes, reviver, revive, caller_realm)
  }
}

type PlainParse {
  Parsed(value: JsVal, st: Agent)
  ParseMiss
}

@external(erlang, "arc_rt_json_ffi", "plain_parse")
fn plain_parse(st: Agent, bytes: BitArray) -> PlainParse

fn parse_general(
  st: Agent,
  bytes: BitArray,
  reviver: JsVal,
  revive: Bool,
  caller_realm: Int,
) -> #(JsVal, Agent) {
  case parse_text(bytes, revive), revive {
    Error(e), _ -> rt_val.throw_syntax_error(st, json_error.message(e, bytes))
    Ok(val), False -> materialize_plain(st, val)
    Ok(val), True -> {
      let #(record, st) = materialize(st, val)
      let #(root, st) = alloc_holder(st, record_value(record))
      let ctx = ReviveContext(reviver:, caller: caller_realm)
      internalize_json_property(st, ctx, root, "", Some(record))
    }
  }
}

// parses a whole json text, allowing only whitespace after it
fn parse_text(
  bytes: BitArray,
  with_source with_source: Bool,
) -> Result(JsonValue, JsonParseError) {
  use #(val, rest) <- result.try(parse_value(bytes, with_source))
  use Nil <- result.map(only_whitespace(bytes, rest))
  val
}

fn only_whitespace(
  bytes: BitArray,
  rest: BitArray,
) -> Result(Nil, JsonParseError) {
  case skip_whitespace(rest) {
    <<>> -> Ok(Nil)
    extra ->
      Error(ParseFailure(
        kind: TrailingContent,
        at: bit_array.byte_size(bytes) - bit_array.byte_size(extra),
      ))
  }
}

// parsejsonmodule step 1, run before any realm exists
pub fn parse_module_source(source: String) -> Result(JsonValue, String) {
  let bytes = bit_array.from_string(source)
  parse_text(bytes, False)
  |> result.map_error(json_error.message(_, bytes))
}

// the default export of a json module, plain objects in st's realm
pub fn module_value(st: Agent, json: JsonValue) -> #(JsVal, Agent) {
  materialize_plain(st, json)
}

// §25.5.1.1 internalizejsonproperty
fn internalize_json_property(
  st: Agent,
  ctx: ReviveContext,
  holder: Handle,
  name: String,
  node: Option(ParseRecord),
) -> #(JsVal, Agent) {
  let #(val, st) =
    rt_obj.get_prop(st, mk_object(holder), StringKey(key.canonical(name)))
  let node = fresh_record(node, val)
  let st = case classify(val) {
    KHandle(h) ->
      case rt_abstract_ops.is_array_handle(st, h) {
        True -> {
          let #(len, st) =
            rt_abstract_ops.length_of_array_like(st, mk_object(h))
          internalize_elements(st, ctx, h, 0, len, record_elements(node))
        }
        False -> {
          let #(keys, st) = enumerable_string_keys(st, h)
          let keys = list.map(keys, key.to_text)
          internalize_keys(st, ctx, h, keys, record_members(node))
        }
      }
    _ -> st
  }
  let #(context, st) = alloc_context(st, record_source(node))
  call_in_caller_realm(st, ctx.caller, ctx.reviver, mk_object(holder), [
    mk_string(name),
    val,
    mk_object(context),
  ])
}

type ReviveContext {
  ReviveContext(reviver: JsVal, caller: Int)
}

// stale record must leak neither source nor children
fn fresh_record(node: Option(ParseRecord), val: JsVal) -> Option(ParseRecord) {
  use record <- option.then(node)
  case rt_val.same_value(record_value(record), val) {
    True -> Some(record)
    False -> None
  }
}

fn internalize_elements(
  st: Agent,
  ctx: ReviveContext,
  h: Handle,
  i: Int,
  len: Int,
  children: List(ParseRecord),
) -> Agent {
  case i >= len {
    True -> st
    False -> {
      let #(child, rest_children) = case children {
        [child, ..rest] -> #(Some(child), rest)
        [] -> #(None, [])
      }
      let name = int.to_string(i)
      let #(new_element, st) =
        internalize_json_property(st, ctx, h, name, child)
      let st = replace_or_delete(st, h, name, new_element)
      internalize_elements(st, ctx, h, i + 1, len, rest_children)
    }
  }
}

fn internalize_keys(
  st: Agent,
  ctx: ReviveContext,
  h: Handle,
  keys: List(String),
  members: dict.Dict(String, ParseRecord),
) -> Agent {
  case keys {
    [] -> st
    [p, ..rest] -> {
      let #(new_element, st) =
        internalize_json_property(
          st,
          ctx,
          h,
          p,
          dict.get(members, p) |> option.from_result,
        )
      let st = replace_or_delete(st, h, p, new_element)
      internalize_keys(st, ctx, h, rest, members)
    }
  }
}

// false delete/define results deliberately discarded per spec
fn replace_or_delete(
  st: Agent,
  h: Handle,
  name: String,
  new_element: JsVal,
) -> Agent {
  let k = StringKey(key.canonical(name))
  case classify(new_element) {
    KUndef -> {
      let #(_, st) = rt_obj.delete_prop(st, h, k)
      st
    }
    _ -> {
      let #(_, st) =
        rt_obj.define_own_prop(
          st,
          h,
          k,
          types.ParsedDesc(
            value: Some(new_element),
            get: None,
            set: None,
            writable: Some(True),
            enumerable: Some(True),
            configurable: Some(True),
          ),
        )
      st
    }
  }
}

fn alloc_holder(st: Agent, val: JsVal) -> #(Handle, Agent) {
  common.alloc_plain_object(st, st.realm.object.prototype, [#("", val)])
}

fn alloc_context(st: Agent, source: Option(BitArray)) -> #(Handle, Agent) {
  let props = case source {
    Some(raw) -> {
      // valid utf-8 by construction
      let assert Ok(text) = bit_array.to_string(raw)
      [#("source", mk_string(text))]
    }
    None -> []
  }
  common.alloc_plain_object(st, st.realm.object.prototype, props)
}

// source stays raw bytes until a reviver asks
pub opaque type JsonValue {
  JsonNull(source: BitArray)
  JsonBool(value: Bool, source: BitArray)
  JsonNumber(value: JsNum, source: BitArray)
  JsonString(value: String, source: BitArray)
  JsonArray(List(JsonValue))
  JsonObject(List(#(String, JsonValue)))
}

type ParseRecord {
  PrimitiveRecord(value: JsVal, source: BitArray)
  ArrayRecord(value: JsVal, elements: List(ParseRecord))
  ObjectRecord(value: JsVal, entries: List(#(String, ParseRecord)))
}

fn record_value(record: ParseRecord) -> JsVal {
  case record {
    PrimitiveRecord(value:, ..)
    | ArrayRecord(value:, ..)
    | ObjectRecord(value:, ..) -> value
  }
}

fn record_source(record: Option(ParseRecord)) -> Option(BitArray) {
  case record {
    Some(PrimitiveRecord(source:, ..)) -> Some(source)
    Some(ArrayRecord(..)) | Some(ObjectRecord(..)) | None -> None
  }
}

fn record_elements(record: Option(ParseRecord)) -> List(ParseRecord) {
  case record {
    Some(ArrayRecord(elements:, ..)) -> elements
    _ -> []
  }
}

fn record_members(
  record: Option(ParseRecord),
) -> dict.Dict(String, ParseRecord) {
  case record {
    Some(ObjectRecord(entries:, ..)) ->
      list.fold(entries, dict.new(), fn(acc, entry) {
        dict.insert(acc, entry.0, entry.1)
      })
    _ -> dict.new()
  }
}

fn skip_whitespace(bytes: BitArray) -> BitArray {
  case bytes {
    <<0x20, rest:bytes>>
    | <<0x09, rest:bytes>>
    | <<0x0a, rest:bytes>>
    | <<0x0d, rest:bytes>> -> skip_whitespace(rest)
    _ -> bytes
  }
}

@external(erlang, "arc_rt_json_ffi", "parse_value")
fn parse_value(
  bytes: BitArray,
  with_source with_source: Bool,
) -> Result(#(JsonValue, BitArray), JsonParseError)

fn materialize(st: Agent, val: JsonValue) -> #(ParseRecord, Agent) {
  case val {
    JsonNull(source:) -> #(PrimitiveRecord(value: mk_null(), source:), st)
    JsonBool(value: b, source:) -> #(
      PrimitiveRecord(value: mk_bool(b), source:),
      st,
    )
    JsonNumber(value: n, source:) -> #(
      PrimitiveRecord(value: mk_number(n), source:),
      st,
    )
    JsonString(value: s, source:) -> #(
      PrimitiveRecord(value: mk_string(s), source:),
      st,
    )
    JsonArray(items) -> {
      let #(elements, st) = materialize_list(st, items, [])
      let #(h, st) = realm_ops.alloc_array(st, list.map(elements, record_value))
      #(ArrayRecord(value: mk_object(h), elements:), st)
    }
    JsonObject(entries) -> {
      let #(entries, st) = materialize_object_entries(st, entries, [])
      let #(props, st) = props_from_entries(st, entries, prop_map.new())
      let #(h, st) =
        rt_store.cell_new(
          st,
          plain_object(Ordinary, st.realm.shared.object_proto, props),
        )
      #(ObjectRecord(value: mk_object(h), entries:), st)
    }
  }
}

fn materialize_plain(st: Agent, val: JsonValue) -> #(JsVal, Agent) {
  case val {
    JsonNull(..) -> #(mk_null(), st)
    JsonBool(value: b, ..) -> #(mk_bool(b), st)
    JsonNumber(value: n, ..) -> #(mk_number(n), st)
    JsonString(value: s, ..) -> #(mk_string(s), st)
    JsonArray(items) -> {
      let #(values, st) = materialize_plain_list(st, items, [])
      let #(h, st) = realm_ops.alloc_array(st, values)
      #(mk_object(h), st)
    }
    JsonObject(entries) -> {
      let #(entries, st) = materialize_plain_entries(st, entries, [])
      let object_proto = st.realm.shared.object_proto
      let #(h, st) = {
        use seq <- rt_store.cell_new_with(st, list.length(entries))
        let props = case plain_prop_dict(entries, seq) {
          PlainProps(props:, ..) -> props
          PropsMiss -> plain_props(entries, prop_map.new(), seq)
        }
        plain_object(Ordinary, object_proto, props)
      }
      #(mk_object(h), st)
    }
  }
}

fn materialize_plain_list(
  st: Agent,
  items: List(JsonValue),
  acc: List(JsVal),
) -> #(List(JsVal), Agent) {
  case items {
    [] -> #(list.reverse(acc), st)
    [item, ..rest] -> {
      let #(v, st) = materialize_plain(st, item)
      materialize_plain_list(st, rest, [v, ..acc])
    }
  }
}

fn materialize_plain_entries(
  st: Agent,
  entries: List(#(String, JsonValue)),
  acc: List(#(String, JsVal)),
) -> #(List(#(String, JsVal)), Agent) {
  case entries {
    [] -> #(list.reverse(acc), st)
    [#(name, val), ..rest] -> {
      let #(v, st) = materialize_plain(st, val)
      materialize_plain_entries(st, rest, [#(name, v), ..acc])
    }
  }
}

type PlainProps {
  PlainProps(props: PropMap(types.Property), seq: Int)
  PropsMiss
}

@external(erlang, "arc_rt_json_ffi", "plain_prop_dict")
fn plain_prop_dict(entries: List(#(String, JsVal)), seq: Int) -> PlainProps

fn plain_props(
  entries: List(#(String, JsVal)),
  acc: PropMap(types.Property),
  seq: Int,
) -> PropMap(types.Property) {
  case entries {
    [] -> acc
    [#(name, value), ..rest] -> {
      let pk = key.canonical(name)
      case prop_map.get(acc, pk) {
        Ok(first) -> {
          let prop = types.plain_property(value, types.prop_seq(first))
          plain_props(rest, prop_map.insert(acc, pk, prop), seq)
        }
        Error(Nil) -> {
          let prop = types.plain_property(value, seq)
          plain_props(rest, prop_map.insert(acc, pk, prop), seq + 1)
        }
      }
    }
  }
}

fn materialize_list(
  st: Agent,
  items: List(JsonValue),
  acc: List(ParseRecord),
) -> #(List(ParseRecord), Agent) {
  case items {
    [] -> #(list.reverse(acc), st)
    [item, ..rest] -> {
      let #(record, st) = materialize(st, item)
      materialize_list(st, rest, [record, ..acc])
    }
  }
}

fn materialize_object_entries(
  st: Agent,
  entries: List(#(String, JsonValue)),
  acc: List(#(String, ParseRecord)),
) -> #(List(#(String, ParseRecord)), Agent) {
  case entries {
    [] -> #(list.reverse(acc), st)
    [#(name, val), ..rest] -> {
      let #(record, st) = materialize(st, val)
      materialize_object_entries(st, rest, [#(name, record), ..acc])
    }
  }
}

// a duplicate key keeps its first position and its last value
fn props_from_entries(
  st: Agent,
  entries: List(#(String, ParseRecord)),
  acc: PropMap(types.Property),
) -> #(PropMap(types.Property), Agent) {
  case entries {
    [] -> #(acc, st)
    [#(name, record), ..rest] -> {
      let pk = key.canonical(name)
      let value = record_value(record)
      case prop_map.get(acc, pk) {
        Ok(first) -> {
          let prop = types.plain_property(value, types.prop_seq(first))
          props_from_entries(st, rest, prop_map.insert(acc, pk, prop))
        }
        Error(Nil) -> {
          let #(prop, st) = rt_store.plain_property(st, value)
          props_from_entries(st, rest, prop_map.insert(acc, pk, prop))
        }
      }
    }
  }
}

fn json_raw_json(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  let #(json_text, st) =
    rt_val.to_string(st, helpers.first_arg_or_undefined(args))
  let bytes = bit_array.from_string(json_text)
  case validate_raw_json_text(bytes) {
    Error(e) -> rt_val.throw_syntax_error(st, json_error.message(e, bytes))
    Ok(Nil) -> {
      let #(seq, st) = rt_store.next_prop_seq(st)
      let prop =
        types.DataProperty(
          value: mk_string(json_text),
          writable: False,
          enumerable: True,
          configurable: False,
          seq:,
        )
      let #(h, st) =
        rt_store.cell_new(
          st,
          SObject(
            kind: RawJsonObj(raw: json_text),
            proto: None,
            props: prop_map.from_list([#(names.raw_json, prop)]),
            symbol_props: [],
            elements: types.NoElements,
            extensible: integrity.False,
          ),
        )
      #(mk_object(h), st)
    }
  }
}

fn validate_raw_json_text(bytes: BitArray) -> Result(Nil, JsonParseError) {
  use Nil <- result.try(case bit_array.byte_size(bytes) {
    0 -> Error(RawJsonEmpty)
    _ ->
      case first_byte_is_ws(bytes) || last_byte_is_ws(bytes) {
        True -> Error(RawJsonSurroundingWhitespace)
        False -> Ok(Nil)
      }
  })
  use #(parsed, rest) <- result.try(parse_value(bytes, with_source: False))
  use Nil <- result.try(only_whitespace(bytes, rest))
  case parsed {
    JsonArray(_) | JsonObject(_) -> Error(RawJsonNotPrimitive)
    _ -> Ok(Nil)
  }
}

fn is_json_ws_byte(b: Int) -> Bool {
  b == 0x09 || b == 0x0a || b == 0x0d || b == 0x20
}

fn first_byte_is_ws(bytes: BitArray) -> Bool {
  case bytes {
    <<b, _:bytes>> -> is_json_ws_byte(b)
    _ -> False
  }
}

fn last_byte_is_ws(bytes: BitArray) -> Bool {
  case bit_array.slice(bytes, bit_array.byte_size(bytes) - 1, 1) {
    Ok(<<b>>) -> is_json_ws_byte(b)
    _ -> False
  }
}

fn json_is_raw_json(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  #(mk_bool(is_raw_json(st, helpers.arg_at(args, 0))), st)
}

fn is_raw_json(st: Agent, v: JsVal) -> Bool {
  option.is_some(raw_json_text(st, v))
}

fn raw_json_text(st: Agent, v: JsVal) -> Option(String) {
  case classify(v) {
    KHandle(h) ->
      case obj_kind(st, h) {
        Some(RawJsonObj(raw:)) -> Some(raw)
        _ -> None
      }
    _ -> None
  }
}

type Replacer {
  NoReplacer
  ReplacerFn(f: JsVal)
  PropertyList(names: List(String))
}

type StringifyContext {
  StringifyContext(replacer: Replacer, gap: String, caller: Int)
}

// an object being written, and the key that led to it
type Visit {
  Visit(key: PropertyKey, object: Handle)
}

const circle_lines_before_gap = 2

// the long form names the objects on the circle, as v8 does
fn throw_circular(
  st: Agent,
  stack: List(Visit),
  closing_key: PropertyKey,
  h: Handle,
) -> #(a, Agent) {
  let circle =
    list.reverse(stack) |> list.drop_while(fn(v) { v.object.id != h.id })
  let holders = list.map(circle, fn(v) { v.object })
  let steps =
    list.zip(holders, list.drop(circle, 1))
    |> list.map(fn(step) {
      let #(holder, Visit(key:, object:)) = step
      "\n    |     "
      <> describe_key(st, holder, key)
      <> " -> object with constructor '"
      <> constructor_name(st, object)
      <> "'"
    })
  let shown = case list.split(steps, circle_lines_before_gap) {
    #(first, [_, _, ..] as rest) ->
      list.flatten([
        first,
        ["\n    |     ..."],
        list.drop(rest, list.length(rest) - 1),
      ])
    #(_, _) -> steps
  }
  let closing_holder = list.last(holders) |> result.unwrap(h)
  rt_val.throw_type_error(
    st,
    "Converting circular structure to JSON\n    --> starting at object with constructor '"
      <> constructor_name(st, h)
      <> "'"
      <> string.concat(shown)
      <> "\n    --- "
      <> describe_key(st, closing_holder, closing_key)
      <> " closes the circle",
  )
}

fn describe_key(st: Agent, holder: Handle, pk: PropertyKey) -> String {
  case pk, rt_abstract_ops.is_array_handle(st, holder) {
    Index(i), True -> "index " <> int.to_string(i)
    Named(_, ""), _ -> "<anonymous>"
    _, _ -> "property '" <> key.to_text(pk) <> "'"
  }
}

// reads data properties only, so nothing can observe it
fn constructor_name(st: Agent, h: Handle) -> String {
  let name = {
    use ctor <- option.then(inherited_data(st, Some(h), "constructor"))
    case classify(ctor) {
      KHandle(c) -> inherited_data(st, Some(c), "name")
      _ -> None
    }
  }
  case option.map(name, classify) {
    Some(KStr("")) | None -> "Object"
    Some(KStr(s)) -> s
    Some(_) -> "Object"
  }
}

fn inherited_data(
  st: Agent,
  from: Option(Handle),
  name: String,
) -> Option(JsVal) {
  use h <- option.then(from)
  case
    rt_obj.ordinary_own_property(st, h, StringKey(named(name))),
    rt_obj.as_sobject(rt_store.cell_get(st, h))
  {
    Some(types.DataProperty(value:, ..)), _ -> Some(value)
    Some(_), _ -> None
    None, SObject(proto:, ..) -> inherited_data(st, proto, name)
    None, _ -> None
  }
}

// §25.5.2
fn json_stringify(
  st: Agent,
  args: List(JsVal),
  caller_realm: Int,
) -> #(JsVal, Agent) {
  let val = helpers.first_arg_or_undefined(args)
  let replacer_arg = helpers.arg_at(args, 1)
  let space = helpers.arg_at(args, 2)
  let #(replacer, st) = build_replacer(st, replacer_arg)
  let #(gap, st) = compute_gap(st, space)
  let plain = case replacer {
    NoReplacer -> plain_stringify(st, val, gap)
    _ -> JsonMiss
  }
  use <- bool.lazy_guard(plain != JsonMiss, fn() {
    case plain {
      JsonDone(text) ->
        case string.byte_size(text) > limits.max_string_bytes {
          True -> rt_val.throw_range_error(st, "Invalid string length")
          False -> #(mk_string(text), st)
        }
      JsonMiss -> #(mk_undefined(), st)
    }
  })
  let #(wrapper, st) = alloc_holder(st, val)
  let ctx = StringifyContext(replacer:, gap:, caller: caller_realm)
  case serialize_property(st, ctx, [], "", names.empty, wrapper) {
    #(Some(tree), st) ->
      case string_tree.byte_size(tree) > limits.max_string_bytes {
        True -> rt_val.throw_range_error(st, "Invalid string length")
        False -> #(mk_string(flatten(tree)), st)
      }
    #(None, st) -> #(mk_undefined(), st)
  }
}

fn build_replacer(st: Agent, replacer: JsVal) -> #(Replacer, Agent) {
  case classify(replacer) {
    KHandle(h) ->
      case rt_val.is_callable(st, replacer) {
        True -> #(ReplacerFn(replacer), st)
        False ->
          case rt_abstract_ops.is_array_handle(st, h) {
            False -> #(NoReplacer, st)
            True -> {
              let #(len, st) =
                rt_abstract_ops.length_of_array_like(st, mk_object(h))
              let #(items, st) =
                collect_property_list(st, h, 0, len, set.new(), [])
              #(PropertyList(items), st)
            }
          }
      }
    _ -> #(NoReplacer, st)
  }
}

fn collect_property_list(
  st: Agent,
  h: Handle,
  k: Int,
  len: Int,
  seen: Set(String),
  acc: List(String),
) -> #(List(String), Agent) {
  case k >= len {
    True -> #(list.reverse(acc), st)
    False -> {
      let #(v, st) = rt_obj.get_prop(st, mk_object(h), StringKey(key.index(k)))
      let #(item, st) = replacer_item(st, v)
      case item {
        Some(s) ->
          case set.contains(seen, s) {
            True -> collect_property_list(st, h, k + 1, len, seen, acc)
            False ->
              collect_property_list(st, h, k + 1, len, set.insert(seen, s), [
                s,
                ..acc
              ])
          }
        None -> collect_property_list(st, h, k + 1, len, seen, acc)
      }
    }
  }
}

fn replacer_item(st: Agent, v: JsVal) -> #(Option(String), Agent) {
  case classify(v) {
    KStr(s) -> #(Some(s), st)
    KNum(_) -> {
      let #(s, st) = rt_val.to_string(st, v)
      #(Some(s), st)
    }
    KHandle(h) ->
      case obj_kind(st, h) {
        Some(StringObj(_)) | Some(NumberObj(_)) -> {
          let #(s, st) = rt_val.to_string(st, v)
          #(Some(s), st)
        }
        _ -> #(None, st)
      }
    _ -> #(None, st)
  }
}

fn compute_gap(st: Agent, space: JsVal) -> #(String, Agent) {
  let #(space, st) = case classify(space) {
    KHandle(h) ->
      case obj_kind(st, h) {
        Some(NumberObj(_)) -> {
          let #(n, st) = rt_val.to_number(st, space)
          #(mk_number(n), st)
        }
        Some(StringObj(_)) -> {
          let #(s, st) = rt_val.to_string(st, space)
          #(mk_string(s), st)
        }
        _ -> #(space, st)
      }
    _ -> #(space, st)
  }
  let gap = case classify(space) {
    KNum(n) -> {
      let mv = int.min(10, rt_val.jsnum_to_integer_or_infinity(n))
      case mv < 1 {
        True -> ""
        False -> string.repeat(" ", mv)
      }
    }
    KStr(s) ->
      case string.length(s) <= 10 {
        True -> s
        False -> string.slice(s, 0, 10)
      }
    _ -> ""
  }
  #(gap, st)
}

// §25.5.2.1 serializejsonproperty
fn serialize_property(
  st: Agent,
  ctx: StringifyContext,
  stack: List(Visit),
  indent: String,
  pk: PropertyKey,
  holder: Handle,
) -> #(Option(StringTree), Agent) {
  // canonical keys, so a named key never spells an index
  let #(val, st) = case pk {
    Named(..) -> rt_val.get_named(st, mk_object(holder), pk, None)
    Index(i) -> rt_abstract_ops.get_index(st, mk_object(holder), i)
    Private(..) -> #(mk_undefined(), st)
  }
  let #(val, st) = case classify(val) {
    KHandle(_) | KBig(_) -> {
      let #(to_json, st) = rt_val.get_named(st, val, names.to_json, None)
      case rt_val.is_callable(st, to_json) {
        True ->
          call_in_caller_realm(st, ctx.caller, to_json, val, [
            mk_string(key.to_text(pk)),
          ])
        False -> #(val, st)
      }
    }
    _ -> #(val, st)
  }
  let #(val, st) = case ctx.replacer {
    ReplacerFn(rf) ->
      call_in_caller_realm(st, ctx.caller, rf, mk_object(holder), [
        mk_string(key.to_text(pk)),
        val,
      ])
    NoReplacer | PropertyList(_) -> #(val, st)
  }
  serialize_value(st, ctx, stack, indent, pk, val)
}

fn serialize_value(
  st: Agent,
  ctx: StringifyContext,
  stack: List(Visit),
  indent: String,
  pk: PropertyKey,
  val: JsVal,
) -> #(Option(StringTree), Agent) {
  case classify(val) {
    KStr(s) -> #(Some(quote_tree(s)), st)
    KNum(n) ->
      case n {
        JInt(_) | JFloat(_) -> #(
          Some(string_tree.from_string(rt_val.jsnum_to_string(n))),
          st,
        )
        JNan | JPosInf | JNegInf -> #(Some(string_tree.from_string("null")), st)
      }
    KNull -> #(Some(string_tree.from_string("null")), st)
    KBool(True) -> #(Some(string_tree.from_string("true")), st)
    KBool(False) -> #(Some(string_tree.from_string("false")), st)
    KHandle(h) -> serialize_handle(st, ctx, stack, indent, pk, val, h)
    KBig(_) ->
      rt_val.throw_type_error(st, "Do not know how to serialize a BigInt")
    KUndef | KSym(_) | types.KTdz -> #(None, st)
  }
}

fn serialize_handle(
  st: Agent,
  ctx: StringifyContext,
  stack: List(Visit),
  indent: String,
  pk: PropertyKey,
  val: JsVal,
  h: Handle,
) -> #(Option(StringTree), Agent) {
  case obj_kind(st, h) {
    Some(RawJsonObj(raw:)) -> #(Some(string_tree.from_string(raw)), st)
    Some(NumberObj(_)) -> {
      let #(n, st) = rt_val.to_number(st, val)
      serialize_value(st, ctx, stack, indent, pk, mk_number(n))
    }
    Some(StringObj(_)) -> {
      let #(s, st) = rt_val.to_string(st, val)
      #(Some(quote_tree(s)), st)
    }
    Some(BooleanObj(b)) ->
      serialize_value(st, ctx, stack, indent, pk, mk_bool(b))
    Some(BigIntObj(_)) ->
      rt_val.throw_type_error(st, "Do not know how to serialize a BigInt")
    _ ->
      case rt_val.is_callable(st, val) {
        True -> #(None, st)
        False -> {
          let #(tree, st) = case rt_abstract_ops.is_array_handle(st, h) {
            True -> serialize_array(st, ctx, stack, indent, pk, h)
            False -> serialize_object(st, ctx, stack, indent, pk, h)
          }
          #(Some(tree), st)
        }
      }
  }
}

fn serialize_object(
  st: Agent,
  ctx: StringifyContext,
  stack: List(Visit),
  indent: String,
  pk: PropertyKey,
  h: Handle,
) -> #(StringTree, Agent) {
  case list.any(stack, fn(v) { v.object.id == h.id }) {
    True -> throw_circular(st, stack, pk, h)
    False -> {
      let stack = [Visit(key: pk, object: h), ..stack]
      let step_indent = indent <> ctx.gap
      let #(keys, st) = case ctx.replacer {
        PropertyList(names) -> #(list.map(names, key.canonical), st)
        NoReplacer | ReplacerFn(_) -> enumerable_string_keys(st, h)
      }
      let #(partial, st) =
        serialize_members(st, ctx, stack, step_indent, h, keys, [])
      #(finalize_brackets(partial, ctx.gap, step_indent, indent, "{", "}"), st)
    }
  }
}

fn serialize_members(
  st: Agent,
  ctx: StringifyContext,
  stack: List(Visit),
  step_indent: String,
  h: Handle,
  keys: List(PropertyKey),
  acc: List(StringTree),
) -> #(List(StringTree), Agent) {
  case keys {
    [] -> #(acc, st)
    [k, ..rest] -> {
      let #(str_p, st) = serialize_property(st, ctx, stack, step_indent, k, h)
      case str_p {
        Some(tree) -> {
          let sep = case ctx.gap {
            "" -> ":"
            _ -> ": "
          }
          let member =
            quote_tree(key.to_text(k))
            |> string_tree.append(sep)
            |> string_tree.append_tree(tree)
          serialize_members(st, ctx, stack, step_indent, h, rest, [
            member,
            ..acc
          ])
        }
        None -> serialize_members(st, ctx, stack, step_indent, h, rest, acc)
      }
    }
  }
}

fn serialize_array(
  st: Agent,
  ctx: StringifyContext,
  stack: List(Visit),
  indent: String,
  pk: PropertyKey,
  h: Handle,
) -> #(StringTree, Agent) {
  case list.any(stack, fn(v) { v.object.id == h.id }) {
    True -> throw_circular(st, stack, pk, h)
    False -> {
      let stack = [Visit(key: pk, object: h), ..stack]
      let step_indent = indent <> ctx.gap
      let #(len, st) = rt_abstract_ops.length_of_array_like(st, mk_object(h))
      let #(partial, st) =
        serialize_elements(st, ctx, stack, step_indent, h, 0, len, [])
      #(finalize_brackets(partial, ctx.gap, step_indent, indent, "[", "]"), st)
    }
  }
}

fn serialize_elements(
  st: Agent,
  ctx: StringifyContext,
  stack: List(Visit),
  step_indent: String,
  h: Handle,
  i: Int,
  len: Int,
  acc: List(StringTree),
) -> #(List(StringTree), Agent) {
  case i >= len {
    True -> #(acc, st)
    False -> {
      let #(str_p, st) =
        serialize_property(st, ctx, stack, step_indent, key.index(i), h)
      let item =
        option.lazy_unwrap(str_p, fn() { string_tree.from_string("null") })
      serialize_elements(st, ctx, stack, step_indent, h, i + 1, len, [
        item,
        ..acc
      ])
    }
  }
}

fn finalize_brackets(
  partial_rev: List(StringTree),
  gap: String,
  step_indent: String,
  stepback: String,
  open: String,
  close: String,
) -> StringTree {
  let items = list.reverse(partial_rev)
  case items, gap {
    [], _ -> string_tree.from_strings([open, close])
    _, "" ->
      string_tree.join(items, ",")
      |> string_tree.prepend(open)
      |> string_tree.append(close)
    _, _ ->
      string_tree.join(items, ",\n" <> step_indent)
      |> string_tree.prepend(open <> "\n" <> step_indent)
      |> string_tree.append("\n" <> stepback <> close)
  }
}

type Stringified {
  JsonDone(String)
  JsonMiss
}

// whole value in one pass when nothing can run user code
@external(erlang, "arc_rt_json_ffi", "plain_stringify")
fn plain_stringify(st: Agent, value: JsVal, gap: String) -> Stringified

@external(erlang, "arc_rt_json_ffi", "quote_tree")
fn quote_tree(s: String) -> StringTree

// the parts are utf-8 binaries already, so skip the unicode rescan
@external(erlang, "erlang", "iolist_to_binary")
fn flatten(tree: StringTree) -> String

fn obj_kind(st: Agent, h: Handle) -> Option(types.ObjKind) {
  case rt_store.cell_get(st, h) {
    SObject(kind:, ..) -> Some(kind)
    SShapedObject(..) -> Some(Ordinary)
    _ -> None
  }
}

fn enumerable_string_keys(st: Agent, h: Handle) -> #(List(PropertyKey), Agent) {
  case rt_store.cell_get(st, h) {
    // shaped slots are all plain enumerable data
    SShapedObject(..) -> {
      let #(keys, st) = rt_obj.own_keys(st, h)
      #(list.filter_map(keys, string_key), st)
    }
    SObject(kind: Ordinary, props:, elements: types.NoElements, ..) -> #(
      plain_enumerable_keys(props),
      st,
    )
    _ -> {
      let #(keys, st) = rt_obj.enumerable_own_keys(st, h)
      #(keys, st)
    }
  }
}

fn string_key(key: types.ObjectKey) -> Result(PropertyKey, Nil) {
  case key {
    StringKey(pk) -> Ok(pk)
    types.SymbolKey(_) -> Error(Nil)
  }
}

@external(erlang, "arc_rt_json_ffi", "plain_enumerable_keys")
fn plain_enumerable_keys(props: PropMap(types.Property)) -> List(PropertyKey)
