// what replace and replaceAll put in place of a match, §22.1.3.19 and §22.2.6.11

import arc/bytecode/key
import arc/rt/builtins/helpers
import arc/rt/builtins/regexp.{groups_object}
import arc/rt/builtins/substitution.{
  type Segment, After, Before, Capture, Literal, Matched, NamedCapture,
}
import arc/rt/call as rt_call
import arc/rt/gc as rt_gc
import arc/rt/js_string
import arc/rt/limits
import arc/rt/types.{
  type Agent, type CompiledRegExp, type JsVal, type Match, CompiledRegExp,
  GroupNames, KNull, KUndef, Match, NoGroupNames, NoMatch, NotCompiled, classify,
  mk_built_string, mk_int, mk_undefined,
}
import arc/rt/utf8
import arc/rt/val as rt_val
import gleam/list
import gleam/option.{None, Some}
import gleam/result
import gleam/string

// arc_rt_regexp_ffi makes them as well
pub type Replacer {
  Function(call: fn(Agent, List(JsVal)) -> #(JsVal, Agent))
  // with no $ in it
  Text(text: String)
  Template(template: String)
}

pub fn replacer(st: Agent, value: JsVal) -> #(Replacer, Agent) {
  case rt_call.try_prepare_call(st, value, mk_undefined()) {
    Some(call) -> #(Function(call), st)
    None -> {
      let #(text, st) = rt_val.to_wtf8(st, value)
      case utf8.has_byte(text, 0x24) {
        True -> #(Template(text), st)
        False -> #(Text(text), st)
      }
    }
  }
}

/// `s` with all of `hits` replaced. They come from `compiled`, or from a search
/// for a string if that is not compiled
pub fn matches(
  st: Agent,
  compiled: CompiledRegExp,
  hits: List(Match),
  s: JsVal,
  replacer: Replacer,
) -> #(JsVal, Agent) {
  case hits, replacer {
    [], _ -> #(s, st)
    _, Function(call) -> {
      let watch = rt_gc.watch(st)
      by_function(st, compiled, hits, s, call, 0, "", watch)
    }
    _, Text(replacement) ->
      built(st, replace_spans(s, hits, replacement, limits.max_string_bytes))
    _, Template(template) -> {
      let segments = segments(template, compiled)
      built(st, fill_spans(s, hits, segments, limits.max_string_bytes))
    }
  }
}

fn built(st: Agent, text: Result(String, Nil)) -> #(JsVal, Agent) {
  case text {
    Ok(text) -> #(mk_built_string(text), st)
    Error(Nil) -> too_long(st)
  }
}

fn too_long(st: Agent) -> a {
  rt_val.throw_range_error(st, "Invalid string length")
}

/// both together, or an error that they are too long to be a string
pub fn added(st: Agent, text: String, more: String) -> String {
  case string.byte_size(text) + string.byte_size(more) {
    size if size > limits.max_string_bytes -> too_long(st)
    _ -> text <> more
  }
}

// `from` is a byte offset
fn by_function(
  st: Agent,
  compiled: CompiledRegExp,
  hits: List(Match),
  s: JsVal,
  call: fn(Agent, List(JsVal)) -> #(JsVal, Agent),
  from: Int,
  acc: String,
  watch: rt_gc.Watch,
) -> #(JsVal, Agent) {
  case hits {
    [] | [NoMatch, ..] -> {
      let size = js_string.byte_size(s)
      let text = case string.byte_size(acc) + size - from {
        total if total > limits.max_string_bytes -> too_long(st)
        _ -> spliced(acc, s, from, size, "")
      }
      #(mk_built_string(text), st)
    }
    [Match(whole: #(start, size), groups:), ..rest] -> {
      let position = mk_int(js_string.index_at(s, start))
      let #(args, st) = case compiled {
        CompiledRegExp(names: GroupNames(..), ..) -> {
          let captures = regexp.captures(s, groups)
          let #(named, st) = groups_object(st, compiled, captures)
          #(list.append(captures, [position, s, named]), st)
        }
        _ -> #(captures_then(s, groups, [position, s]), st)
      }
      let matched = js_string.byte_slice(s, start, size)
      let #(result, st) = call(st, [matched, ..args])
      let #(replacement, st) = rt_val.to_wtf8(st, result)
      let acc = case
        string.byte_size(acc) + start - from + string.byte_size(replacement)
      {
        size if size > limits.max_string_bytes -> too_long(st)
        _ -> spliced(acc, s, from, start, replacement)
      }
      let #(watch, st) = rt_gc.between_calls(st, watch, held: [], count: 0)
      by_function(st, compiled, rest, s, call, start + size, acc, watch)
    }
  }
}

@external(erlang, "arc_rt_regexp_ffi", "captures")
fn captures_then(
  s: JsVal,
  groups: List(#(Int, Int)),
  rest: List(JsVal),
) -> List(JsVal)

@external(erlang, "arc_rt_regexp_ffi", "spliced")
fn spliced(acc: String, s: JsVal, from: Int, until: Int, more: String) -> String

@external(erlang, "arc_rt_regexp_ffi", "replace_spans")
fn replace_spans(
  s: JsVal,
  hits: List(Match),
  replacement: String,
  most: Int,
) -> Result(String, Nil)

@external(erlang, "arc_rt_regexp_ffi", "fill_spans")
fn fill_spans(
  s: JsVal,
  hits: List(Match),
  segments: List(Segment),
  most: Int,
) -> Result(String, Nil)

// no segment is a name, and at most one of the groups with a name takes part
fn segments(template: String, compiled: CompiledRegExp) -> List(Segment) {
  case compiled {
    CompiledRegExp(names: NoGroupNames, group_count:, ..) ->
      substitution.tokenize(template, captures: group_count, named: False)
    NotCompiled -> substitution.tokenize(template, captures: 0, named: False)
    CompiledRegExp(names: GroupNames(names:, ..), group_count:, ..) -> {
      use segment <- list.flat_map(substitution.tokenize(
        template,
        captures: group_count,
        named: True,
      ))
      case segment {
        NamedCapture(name) ->
          list.key_find(names, key.named(name))
          |> result.unwrap([])
          |> list.map(Capture)
        _ -> [segment]
      }
    }
  }
}

/// a match as whatever an exec found it describes it
pub type Found {
  Found(
    matched: JsVal,
    s: JsVal,
    position: Int,
    captures: List(JsVal),
    named_captures: JsVal,
  )
}

pub fn one(st: Agent, found: Found, replacer: Replacer) -> #(String, Agent) {
  let named = classify(found.named_captures)
  case replacer, named {
    Function(call), _ -> {
      let last = case named {
        KUndef -> [mk_int(found.position), found.s]
        _ -> [mk_int(found.position), found.s, found.named_captures]
      }
      let args = [found.matched, ..list.append(found.captures, last)]
      let #(result, st) = call(st, args)
      rt_val.to_wtf8(st, result)
    }
    _, KNull -> rt_val.throw_type_error(st, "Cannot convert null to object")
    Text(text), _ -> #(text, st)
    Template(template), _ -> {
      let segments =
        substitution.tokenize(
          template,
          captures: list.length(found.captures),
          named: named != KUndef,
        )
      use #(text, st), segment <- list.fold(segments, #("", st))
      let #(more, st) = expanded(st, segment, found)
      #(added(st, text, more), st)
    }
  }
}

fn expanded(st: Agent, segment: Segment, found: Found) -> #(String, Agent) {
  let Found(matched:, s:, position:, captures:, named_captures:) = found
  case segment {
    Literal(text) -> #(text, st)
    Matched -> #(js_string.wtf8(matched), st)
    Before -> #(js_string.wtf8(js_string.substring(s, 0, position)), st)
    After -> {
      let end = position + js_string.length(matched)
      let after = js_string.substring(s, end, js_string.length(s) - end)
      #(js_string.wtf8(after), st)
    }
    Capture(number) -> #(capture_or_empty(captures, number), st)
    NamedCapture(name) -> {
      let #(value, st) =
        rt_val.get_named(st, named_captures, key.named(name), None)
      case classify(value) {
        KUndef -> #("", st)
        _ -> rt_val.to_wtf8(st, value)
      }
    }
  }
}

fn capture_or_empty(captures: List(JsVal), number: Int) -> String {
  let value = {
    use value <- option.map(helpers.list_at(captures, number - 1))
    case classify(value) {
      types.KStr(_) -> js_string.wtf8(value)
      _ -> ""
    }
  }
  option.unwrap(value, "")
}
