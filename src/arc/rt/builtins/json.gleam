import arc/bytecode/key
import arc/bytecode/names
import arc/rt/builtins/common
import arc/rt/builtins/helpers
import arc/rt/builtins/json_callback
import arc/rt/builtins/json_error.{
  type JsonParseError, ParseFailure, RawJsonEmpty, RawJsonNotPrimitive,
  RawJsonSurroundingWhitespace, TrailingContent,
}
import arc/rt/builtins/json_revive.{
  type ParseRecord, ArrayRecord, ObjectRecord, PrimitiveRecord,
}
import arc/rt/builtins/json_write
import arc/rt/builtins/realm_ops
import arc/rt/integrity
import arc/rt/prop_map.{type PropMap}
import arc/rt/realm as rt_realm
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Handle, type JsNum, type JsVal, type JsonNative,
  JsonIsRawJson, JsonN, JsonParse, JsonRawJson, JsonStringify, KHandle, Ordinary,
  RawJsonObj, SObject, classify, mk_bool, mk_null, mk_number, mk_object,
  mk_string, plain_object,
}
import arc/rt/val as rt_val
import gleam/bit_array
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result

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
    JsonStringify(_) -> json_write.stringify(st, args, caller_realm)
    JsonRawJson(_) -> json_raw_json(st, args)
    JsonIsRawJson(_) -> json_is_raw_json(st, args)
  }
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
  case rt_val.is_callable(st, reviver) {
    // as parse_plainly does, a call short of it
    False ->
      case plain_parse(st, bytes) {
        Parsed(value:, st:) -> #(value, st)
        ParseMiss -> parse_unusual(st, bytes)
      }
    True -> {
      let #(reviver, st) = json_callback.new(st, reviver, caller_realm)
      let #(value, record, st) = case json_revive.sees_context(reviver) {
        True -> {
          let #(record, st) = materialize(st, parsed(st, bytes, True))
          #(record.value, Some(record), st)
        }
        False -> {
          let #(value, st) = parse_plainly(st, bytes)
          #(value, None, st)
        }
      }
      json_revive.revive(st, reviver, value, record)
    }
  }
}

fn parse_plainly(st: Agent, bytes: BitArray) -> #(JsVal, Agent) {
  case plain_parse(st, bytes) {
    Parsed(value:, st:) -> #(value, st)
    ParseMiss -> parse_unusual(st, bytes)
  }
}

/// text in which plain_parse found something wrong
pub fn parse_unusual(st: Agent, bytes: BitArray) -> #(JsVal, Agent) {
  materialize_plain(st, parsed(st, bytes, False))
}

fn parsed(
  st: Agent,
  bytes: BitArray,
  with_source with_source: Bool,
) -> JsonValue {
  case parse_text(bytes, with_source:) {
    Ok(value) -> value
    Error(e) -> rt_val.throw_syntax_error(st, json_error.message(e, bytes))
  }
}

type PlainParse {
  Parsed(value: JsVal, st: Agent)
  ParseMiss
}

@external(erlang, "arc_rt_json_ffi", "plain_parse")
fn plain_parse(st: Agent, bytes: BitArray) -> PlainParse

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

pub opaque type JsonValue {
  JsonNull(source: BitArray)
  JsonBool(value: Bool, source: BitArray)
  JsonNumber(value: JsNum, source: BitArray)
  JsonString(value: String, source: BitArray)
  JsonArray(List(JsonValue))
  JsonObject(List(#(String, JsonValue)))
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
      let #(h, st) =
        realm_ops.alloc_array(
          st,
          list.map(elements, fn(record) { record.value }),
        )
      #(ArrayRecord(value: mk_object(h), elements:), st)
    }
    JsonObject(entries) -> {
      let #(entries, st) = materialize_object_entries(st, entries, [])
      let values =
        list.map(entries, fn(entry) { #(entry.0, { entry.1 }.value) })
      let #(h, st) = alloc_parsed_object(st, values)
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
      let #(h, st) = alloc_parsed_object(st, entries)
      #(mk_object(h), st)
    }
  }
}

fn alloc_parsed_object(
  st: Agent,
  entries: List(#(String, JsVal)),
) -> #(Handle, Agent) {
  case parsed_object(st, entries) {
    ParsedObject(cell:, st:) -> rt_store.cell_new(st, cell)
    RepeatedKey -> {
      let object_proto = st.realm.shared.object_proto
      use seq <- rt_store.cell_new_with(st, list.length(entries))
      plain_object(
        Ordinary,
        object_proto,
        plain_props(entries, prop_map.new(), seq),
      )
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

type ParsedObject {
  ParsedObject(cell: types.Cell, st: Agent)
  RepeatedKey
}

@external(erlang, "arc_rt_json_ffi", "parsed_object")
fn parsed_object(st: Agent, entries: List(#(String, JsVal))) -> ParsedObject

// a duplicate key keeps its first position and its last value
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
      case rt_store.cell_get(st, h) {
        SObject(kind: RawJsonObj(raw:), ..) -> Some(raw)
        _ -> None
      }
    _ -> None
  }
}
