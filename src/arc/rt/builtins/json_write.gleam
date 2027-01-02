//// §25.5.2 json.stringify. arc_rt_json_write_ffi goes through a value, and calls this
//// for what can run code when it is read and for objects out of the ordinary. With a
//// function as the second argument, this goes through everything

import arc/bytecode/key.{type PropertyKey, Index, Named, named}
import arc/bytecode/names
import arc/internal/unsafe
import arc/rt/abstract_ops as rt_abstract_ops
import arc/rt/builtins/common
import arc/rt/builtins/helpers
import arc/rt/builtins/json_callback.{type Callback}
import arc/rt/builtins/json_keys
import arc/rt/gc as rt_gc
import arc/rt/limits
import arc/rt/obj as rt_obj
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Handle, type JsVal, BigIntObj, BooleanObj, KBig, KHandle,
  KNum, KStr, KSym, KTdz, KUndef, NumberObj, Ordinary, RawJsonObj, SObject,
  SShapedObject, StringObj, classify, mk_bool, mk_built_string, mk_null,
  mk_number, mk_object, mk_string, mk_undefined,
}
import arc/rt/val as rt_val
import gleam/bool
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set.{type Set}
import gleam/string

/// how to write, the same all the way through. arc_rt_json_write_ffi reads this and
/// State by position
pub type Writer {
  // `caller` is the realm that stringify was called from
  Writer(replacer: Replacer, gap: String, caller: Handle)
}

/// what the second argument asks for
pub type Replacer {
  All
  // the properties with these names
  Only(List(PropertyKey))
  Function(Callback)
}

/// `round` goes up when code has run, and `plans` holds what was found out about
/// shapes and prototypes before that
pub type State {
  State(st: Agent, plans: Plans, round: Int)
}

pub type Plans

/// the objects being written, the innermost one first
pub type Stack

/// what a property or an item is written under
pub type Name

pub fn stringify(
  st: Agent,
  args: List(JsVal),
  caller: Handle,
) -> #(JsVal, Agent) {
  let val = helpers.first_arg_or_undefined(args)
  let #(replacer, st) = build_replacer(st, helpers.arg_at(args, 1), caller)
  let #(gap, st) = compute_gap(st, helpers.arg_at(args, 2))
  let writer = Writer(replacer:, gap:, caller:)
  let state = State(st:, plans: no_plans(), round: 0)
  let line = case gap {
    "" -> ""
    _ -> "\n"
  }
  let #(text, State(st:, ..)) = case replacer {
    Function(_) -> write_root(state, writer, line, val)
    All | Only(_) -> root(state, writer, line, val)
  }
  written(st, text)
}

/// the text of a value with no replacer and no gap, for a call from the running realm
pub fn stringify_alone(st: Agent, val: JsVal) -> #(JsVal, Agent) {
  let writer = Writer(replacer: All, gap: "", caller: st.realm.id)
  let state = State(st:, plans: no_plans(), round: 0)
  let #(text, State(st:, ..)) = root(state, writer, "", val)
  written(st, text)
}

fn written(st: Agent, text: String) -> #(JsVal, Agent) {
  case string.byte_size(text) {
    0 -> #(mk_undefined(), st)
    size if size > limits.max_string_bytes -> throw_too_long(st)
    _ -> #(mk_built_string(text), st)
  }
}

/// before each item or member, as an object can be in the same text many times over
pub fn throw_too_long(st: Agent) -> a {
  rt_val.throw_range_error(st, "Invalid string length")
}

/// a whole value after all that reading it may run
pub fn write_root(
  state: State,
  writer: Writer,
  line: String,
  val: JsVal,
) -> #(String, State) {
  let name = key_name(names.empty)
  let #(val, state) = case writer.replacer {
    Function(callback) -> {
      let st = state.st
      let #(holder, st) = common.alloc_plain_object(st, [#("", val)])
      let call = replacing(callback, st, holder)
      changed(val, State(..state, st:), writer, name, call)
    }
    All | Only(_) -> changed(val, state, writer, name, None)
  }
  write_value(state, writer, line, no_stack(), name, val, "", "")
}

/// one property after all that reading it may run. `line` starts the line it is on,
/// and `mark` is the bracket or comma in front of it. The text comes back as it was
/// if the value is one to leave out
pub fn write_property(
  state: State,
  writer: Writer,
  line: String,
  stack: Stack,
  holder: Handle,
  name: Name,
  mark: String,
  text: String,
) -> #(String, State) {
  let #(val, state) = read(state, writer, holder, name, None)
  let #(written, state) =
    write_value(state, writer, line, stack, name, val, mark, text)
  case is_item(name) && string.byte_size(written) == string.byte_size(text) {
    True -> #(scalar(text, mark, name, line, mk_null()), state)
    False -> #(written, state)
  }
}

/// an object that the other module can't go through, from its opening bracket.
/// `line` starts the line it is on
pub fn write_generally(
  state: State,
  writer: Writer,
  line: String,
  stack: Stack,
  h: Handle,
  text: String,
) -> #(String, State) {
  let inner = line <> writer.gap
  case rt_abstract_ops.is_array_handle(state.st, h) {
    True -> {
      let #(len, st) =
        rt_abstract_ops.length_of_array_like(state.st, mk_object(h))
      let state = after(state, st)
      let end = line <> "]"
      write_items(state, writer, inner, stack, h, 0, len, end, text)
    }
    False -> {
      let #(names, state) = own_names(state, writer, line, h)
      let end = line <> "}"
      write_members(state, writer, inner, stack, h, names, "{", end, text)
    }
  }
}

fn own_names(
  state: State,
  writer: Writer,
  line: String,
  h: Handle,
) -> #(List(Name), State) {
  case writer.replacer {
    Only(keys) -> #(list.map(keys, key_name), state)
    All | Function(_) -> {
      use <- result.lazy_unwrap(shape_names(state, writer, line, h))
      let #(keys, st) = json_keys.enumerable(state.st, h)
      #(list.map(keys, key_name), after(state, st))
    }
  }
}

/// the properties with these names and the end of the object they are in
pub fn write_members(
  state: State,
  writer: Writer,
  line: String,
  stack: Stack,
  holder: Handle,
  names: List(Name),
  mark: String,
  end: String,
  text: String,
) -> #(String, State) {
  let call = replacer_call(writer, state.st, holder)
  let #(mark, text, state, _) = {
    let first = #(mark, text, state, rt_gc.watch(state.st))
    use #(mark, text, state, watch), name <- list.fold(names, first)
    let #(val, state) = read(state, writer, holder, name, call)
    let #(written, state) =
      write_value(state, writer, line, stack, name, val, mark, text)
    let #(watch, state) = between(state, watch)
    case string.byte_size(written) == string.byte_size(text) {
      True -> #(mark, text, state, watch)
      False -> #(",", written, state, watch)
    }
  }
  case mark {
    "{" -> #(text <> "{}", state)
    _ -> #(text <> end, state)
  }
}

/// the items from `from` on and the end of the array
pub fn write_items(
  state: State,
  writer: Writer,
  line: String,
  stack: Stack,
  holder: Handle,
  from: Int,
  len: Int,
  end: String,
  text: String,
) -> #(String, State) {
  use <- bool.guard(len == 0, #(text <> "[]", state))
  let call = replacer_call(writer, state.st, holder)
  let #(text, state, _) = {
    let first = #(text, state, rt_gc.watch(state.st))
    use #(text, state, watch), i <- int.range(from:, to: len, with: first)
    let name = item_name(i)
    let mark = case i {
      0 -> "["
      _ -> ","
    }
    let #(val, state) = read(state, writer, holder, name, call)
    let #(written, state) =
      write_value(state, writer, line, stack, name, val, mark, text)
    let #(watch, state) = between(state, watch)
    case string.byte_size(written) == string.byte_size(text) {
      True -> #(scalar(text, mark, name, line, mk_null()), state, watch)
      False -> #(written, state, watch)
    }
  }
  #(text <> end, state)
}

// the objects being written were all there before the watch began
fn between(state: State, watch: rt_gc.Watch) -> #(rt_gc.Watch, State) {
  let #(watch, st) = rt_gc.between_calls(state.st, watch, held: [], count: 0)
  #(watch, State(..state, st:))
}

type Replacing =
  Option(json_callback.Call)

fn replacer_call(writer: Writer, st: Agent, holder: Handle) -> Replacing {
  case writer.replacer {
    Function(callback) -> replacing(callback, st, holder)
    All | Only(_) -> None
  }
}

fn replacing(callback: Callback, st: Agent, holder: Handle) -> Replacing {
  Some(callback.on(st, holder))
}

fn read(
  state: State,
  writer: Writer,
  holder: Handle,
  name: Name,
  call: Replacing,
) -> #(JsVal, State) {
  let #(val, st) = json_keys.get(state.st, holder, key_of(name))
  changed(val, after(state, st), writer, name, call)
}

/// what toJSON and the replacer make of a value
fn changed(
  val: JsVal,
  state: State,
  writer: Writer,
  name: Name,
  call: Replacing,
) -> #(JsVal, State) {
  let #(val, state) = case classify(val) {
    KHandle(_) | KBig(_) -> {
      let #(to_json, st) = rt_val.get_named(state.st, val, names.to_json, None)
      let #(val, st) = case rt_val.is_callable(st, to_json) {
        True ->
          json_callback.call_from(st, writer.caller, to_json, val, [
            name_string(name),
          ])
        False -> #(val, st)
      }
      #(val, after(state, st))
    }
    _ -> #(val, state)
  }
  case call {
    Some(call) -> {
      let #(val, st) = call(state.st, [name_string(name), val])
      #(val, after(state, st))
    }
    None -> #(val, state)
  }
}

fn name_string(name: Name) -> JsVal {
  types.mk_key(key_of(name))
}

fn after(state: State, st: Agent) -> State {
  case st == state.st {
    True -> state
    False -> State(..state, st:, round: state.round + 1)
  }
}

fn write_value(
  state: State,
  writer: Writer,
  line: String,
  stack: Stack,
  name: Name,
  val: JsVal,
  mark: String,
  text: String,
) -> #(String, State) {
  let st = state.st
  let kind = case string.byte_size(text) > limits.max_string_bytes {
    True -> throw_too_long(st)
    False -> classify(val)
  }
  case kind {
    KUndef | KSym(_) | KTdz -> #(text, state)
    KBig(_) -> throw_bigint(st)
    KHandle(h) ->
      case obj_kind(st, h) {
        Some(RawJsonObj(raw:)) -> #(
          opened(text, mark, name, line) <> raw,
          state,
        )
        Some(NumberObj(_)) -> {
          let #(n, st) = rt_val.to_number(st, val)
          let text = scalar(text, mark, name, line, mk_number(n))
          #(text, after(state, st))
        }
        Some(StringObj(_)) -> {
          let #(s, st) = rt_val.to_string(st, val)
          let text = scalar(text, mark, name, line, mk_string(s))
          #(text, after(state, st))
        }
        Some(BooleanObj(b)) -> #(
          scalar(text, mark, name, line, mk_bool(b)),
          state,
        )
        Some(BigIntObj(_)) -> throw_bigint(st)
        _ -> {
          let left_out =
            rt_val.is_callable(st, val) || rt_obj.is_opaque_object(st, h)
          use <- bool.guard(left_out, #(text, state))
          let stack = enter(state, stack, h, name)
          let text = opened(text, mark, name, line)
          case writer.replacer {
            Function(_) -> write_generally(state, writer, line, stack, h, text)
            All | Only(_) -> walk(state, writer, line, stack, h, text)
          }
        }
      }
    _ -> #(scalar(text, mark, name, line, val), state)
  }
}

fn throw_bigint(st: Agent) -> a {
  rt_val.throw_type_error(st, "Do not know how to serialize a BigInt")
}

// a function that always gives another object would go on until memory ran out
fn enter(state: State, stack: Stack, h: Handle, name: Name) -> Stack {
  case depth(stack) > limits.max_call_depth {
    True ->
      rt_val.throw_range_error(state.st, "Maximum call stack size exceeded")
    False -> entered_as(state, stack, h, name)
  }
}

// nothing for a value that is left out
@external(erlang, "arc_rt_json_write_ffi", "root")
fn root(
  state: State,
  writer: Writer,
  line: String,
  val: JsVal,
) -> #(String, State)

// an object that has had its toJSON called
@external(erlang, "arc_rt_json_write_ffi", "walk")
fn walk(
  state: State,
  writer: Writer,
  line: String,
  stack: Stack,
  h: Handle,
  text: String,
) -> #(String, State)

// the text with a string, number, boolean or null after it
@external(erlang, "arc_rt_json_write_ffi", "write_scalar")
fn scalar(
  text: String,
  mark: String,
  name: Name,
  line: String,
  val: JsVal,
) -> String

// the text with what goes before a value after it, which is nothing without a mark
@external(erlang, "arc_rt_json_write_ffi", "opened")
fn opened(text: String, mark: String, name: Name, line: String) -> String

@external(erlang, "arc_rt_json_write_ffi", "shape_names")
fn shape_names(
  state: State,
  writer: Writer,
  line: String,
  h: Handle,
) -> Result(#(List(Name), State), Nil)

@external(erlang, "arc_rt_json_write_ffi", "entered_as")
fn entered_as(state: State, stack: Stack, h: Handle, name: Name) -> Stack

@external(erlang, "arc_rt_json_write_ffi", "depth")
fn depth(stack: Stack) -> Int

@external(erlang, "arc_rt_json_write_ffi", "key_of")
fn key_of(name: Name) -> PropertyKey

@external(erlang, "erlang", "is_integer")
fn is_item(name: Name) -> Bool

// a key is a name, one that hasn't been made ready to write
fn key_name(key: PropertyKey) -> Name {
  unsafe.coerce(key)
}

fn item_name(i: Int) -> Name {
  unsafe.coerce(i)
}

@external(erlang, "maps", "new")
fn no_plans() -> Plans

fn no_stack() -> Stack {
  unsafe.coerce([])
}

fn build_replacer(
  st: Agent,
  replacer: JsVal,
  caller: Handle,
) -> #(Replacer, Agent) {
  case classify(replacer) {
    KHandle(h) ->
      case rt_val.is_callable(st, replacer) {
        True -> {
          let #(callback, st) = json_callback.new(st, replacer, caller)
          #(Function(callback), st)
        }
        False ->
          case rt_abstract_ops.is_array_handle(st, h) {
            False -> #(All, st)
            True -> {
              let #(len, st) =
                rt_abstract_ops.length_of_array_like(st, mk_object(h))
              let #(items, st) =
                collect_property_list(st, h, 0, len, set.new(), [])
              #(Only(list.map(items, key.canonical)), st)
            }
          }
      }
    _ -> #(All, st)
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
      let #(v, st) = rt_obj.get_prop(st, mk_object(h), key.index(k))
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

/// an object being written, and the key that led to it
pub type Visit {
  Visit(key: PropertyKey, object: Handle)
}

const circle_lines_before_gap = 2

/// `circle` starts with `h`, which has turned up in itself again. Names the objects
/// on the way, as v8 does
pub fn throw_circular(
  st: Agent,
  circle: List(Visit),
  closing_key: PropertyKey,
  h: Handle,
) -> a {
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
    rt_obj.ordinary_own_property(st, h, named(name)),
    rt_obj.as_sobject(rt_store.cell_get(st, h))
  {
    Some(types.DataProperty(value:, ..)), _ -> Some(value)
    Some(_), _ -> None
    None, SObject(proto:, ..) -> inherited_data(st, proto, name)
    None, _ -> None
  }
}

fn obj_kind(st: Agent, h: Handle) -> Option(types.ObjKind) {
  case rt_store.cell_get(st, h) {
    SObject(kind:, ..) -> Some(kind)
    SShapedObject(..) -> Some(Ordinary)
    _ -> None
  }
}
