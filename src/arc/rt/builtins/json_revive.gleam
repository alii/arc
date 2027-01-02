//// §25.5.1.1 internalizejsonproperty, the walk JSON.parse's reviver takes over
//// what was parsed

import arc/bytecode/key.{type PropertyKey}
import arc/bytecode/names
import arc/rt/abstract_ops as rt_abstract_ops
import arc/rt/builtins/common
import arc/rt/builtins/json_callback.{type Call, type Callback}
import arc/rt/builtins/json_keys
import arc/rt/gc as rt_gc
import arc/rt/limits
import arc/rt/obj as rt_obj
import arc/rt/types.{
  type Agent, type Handle, type JsVal, KHandle, KUndef, classify, mk_object,
  mk_string,
}
import arc/rt/val as rt_val
import gleam/bit_array
import gleam/bool
import gleam/dict.{type Dict}
import gleam/option.{type Option, None, Some}

/// what a value was parsed from, for a reviver that asks. Source stays raw bytes
/// until one does
pub type ParseRecord {
  PrimitiveRecord(value: JsVal, source: BitArray)
  ArrayRecord(value: JsVal, elements: List(ParseRecord))
  ObjectRecord(value: JsVal, entries: List(#(String, ParseRecord)))
}

/// whether the reviver can see the context it gets after the key and the value
pub fn sees_context(reviver: Callback) -> Bool {
  reviver.arguments > 2
}

pub fn revive(
  st: Agent,
  reviver: Callback,
  value: JsVal,
  record: Option(ParseRecord),
) -> #(JsVal, Agent) {
  let #(root, st) = common.alloc_plain_object(st, [#("", value)])
  let call = reviver.on(st, root)
  revive_property(st, reviver, call, root, names.empty, record, 0)
}

fn revive_property(
  st: Agent,
  reviver: Callback,
  call: Call,
  holder: Handle,
  pk: PropertyKey,
  record: Option(ParseRecord),
  depth: Int,
) -> #(JsVal, Agent) {
  let #(val, st) = json_keys.get(st, holder, pk)
  let record = fresh_record(record, val)
  let st = case classify(val) {
    KHandle(h) -> revive_members(st, reviver, h, record, depth + 1)
    _ -> st
  }
  let name = types.mk_key(pk)
  case sees_context(reviver) {
    True -> {
      let #(context, st) = alloc_context(st, record)
      call(st, [name, val, mk_object(context)])
    }
    False -> call(st, [name, val])
  }
}

fn revive_members(
  st: Agent,
  reviver: Callback,
  h: Handle,
  record: Option(ParseRecord),
  depth: Int,
) -> Agent {
  case sees_context(reviver) {
    True -> revive_generally(st, reviver, h, record, depth)
    False -> members(st, reviver, h, depth)
  }
}

@external(erlang, "arc_rt_json_revive_ffi", "members")
fn members(st: Agent, reviver: Callback, h: Handle, depth: Int) -> Agent

/// the members of any object. This and put are called by name from arc_rt_json_revive_ffi
pub fn revive_generally(
  st: Agent,
  reviver: Callback,
  h: Handle,
  record: Option(ParseRecord),
  depth: Int,
) -> Agent {
  // a reviver that always puts in another object would go on until memory ran out
  use <- bool.lazy_guard(depth > limits.max_call_depth, fn() {
    rt_val.throw_range_error(st, "Maximum call stack size exceeded")
  })
  case rt_abstract_ops.is_array_handle(st, h) {
    True -> {
      let #(len, st) = rt_abstract_ops.length_of_array_like(st, mk_object(h))
      let call = reviver.on(st, h)
      revive_elements(
        st,
        reviver,
        call,
        h,
        0,
        len,
        record_elements(record),
        depth,
        rt_gc.watch(st),
      )
    }
    False -> {
      let #(keys, st) = json_keys.enumerable(st, h)
      let call = reviver.on(st, h)
      let records = record_entries(record)
      revive_keys(st, reviver, call, h, keys, records, depth, rt_gc.watch(st))
    }
  }
}

fn revive_keys(
  st: Agent,
  reviver: Callback,
  call: Call,
  h: Handle,
  keys: List(PropertyKey),
  records: Dict(String, ParseRecord),
  depth: Int,
  watch: rt_gc.Watch,
) -> Agent {
  case keys {
    [] -> st
    [pk, ..keys] -> {
      let record = dict.get(records, key.to_text(pk)) |> option.from_result
      let #(new, st) = revive_property(st, reviver, call, h, pk, record, depth)
      let st = put(st, h, pk, new)
      // all that is held here was there before this object's turn came
      let #(watch, st) = rt_gc.between_calls(st, watch, held: [], count: 0)
      revive_keys(st, reviver, call, h, keys, records, depth, watch)
    }
  }
}

fn revive_elements(
  st: Agent,
  reviver: Callback,
  call: Call,
  h: Handle,
  i: Int,
  len: Int,
  records: List(ParseRecord),
  depth: Int,
  watch: rt_gc.Watch,
) -> Agent {
  case i >= len {
    True -> st
    False -> {
      let #(record, records) = case records {
        [record, ..rest] -> #(Some(record), rest)
        [] -> #(None, [])
      }
      let pk = key.index(i)
      let #(new, st) = revive_property(st, reviver, call, h, pk, record, depth)
      let st = put(st, h, pk, new)
      let #(watch, st) = rt_gc.between_calls(st, watch, held: [], count: 0)
      revive_elements(st, reviver, call, h, i + 1, len, records, depth, watch)
    }
  }
}

// false delete/define results deliberately discarded per spec
pub fn put(st: Agent, h: Handle, pk: PropertyKey, new: JsVal) -> Agent {
  case classify(new) {
    KUndef -> rt_obj.delete_prop(st, h, pk).1
    _ ->
      case put_plainly(st, h, pk, new) {
        Ok(st) -> st
        Error(Nil) -> {
          let desc =
            types.ParsedDesc(
              value: Some(new),
              get: None,
              set: None,
              writable: Some(True),
              enumerable: Some(True),
              configurable: Some(True),
            )
          rt_obj.define_own_prop(st, h, pk, desc).1
        }
      }
  }
}

// only where there is a plain property already
@external(erlang, "arc_rt_json_ffi", "put_plainly")
fn put_plainly(
  st: Agent,
  h: Handle,
  pk: PropertyKey,
  value: JsVal,
) -> Result(Agent, Nil)

// stale record must leak neither source nor children
fn fresh_record(
  record: Option(ParseRecord),
  val: JsVal,
) -> Option(ParseRecord) {
  use record <- option.then(record)
  case rt_val.same_value(record.value, val) {
    True -> Some(record)
    False -> None
  }
}

fn alloc_context(st: Agent, record: Option(ParseRecord)) -> #(Handle, Agent) {
  let props = case record {
    Some(PrimitiveRecord(source:, ..)) -> {
      // valid utf-8 by construction
      let assert Ok(text) = bit_array.to_string(source)
      [#("source", mk_string(text))]
    }
    Some(ArrayRecord(..)) | Some(ObjectRecord(..)) | None -> []
  }
  common.alloc_plain_object(st, props)
}

fn record_elements(record: Option(ParseRecord)) -> List(ParseRecord) {
  case record {
    Some(ArrayRecord(elements:, ..)) -> elements
    _ -> []
  }
}

// the last of entries with one name is the one that counts
fn record_entries(record: Option(ParseRecord)) -> Dict(String, ParseRecord) {
  case record {
    Some(ObjectRecord(entries:, ..)) -> dict.from_list(entries)
    _ -> dict.new()
  }
}
