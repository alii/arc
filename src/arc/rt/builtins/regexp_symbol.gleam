// §22.2.6 regexp.prototype [symbol.*] methods and the regexp string iterator

import arc/bytecode/key.{type PropertyKey, Index}
import arc/bytecode/names
import arc/internal/bytes
import arc/rt/async as rt_async
import arc/rt/builtins/helpers
import arc/rt/builtins/realm_ops
import arc/rt/builtins/regexp.{
  type Match, type Subject, Match, NoMatch, exec_ready, groups_object, has_flag,
  is_handle, plain_matcher, read_flags, ready_to_run, require_object,
  reset_last_index, set_last_index, species_constructor, update_legacy_statics,
}
import arc/rt/builtins/substitution
import arc/rt/call as rt_call
import arc/rt/js_string
import arc/rt/limits
import arc/rt/obj as rt_obj
import arc/rt/prop_map
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Cell, type CompiledRegExp, type Handle, type JsVal,
  type MatchAllStep, CompiledRegExp, GroupNames, KHandle, KNull, KUndef,
  MatchByExec, MatchFrom, MatchesDone, NoGroupNames, NotCompiled,
  RegExpStringIterator, SObject, StringKey, classify, mk_built_string, mk_int,
  mk_null, mk_object, mk_string, mk_undefined, plain_object,
}
import arc/rt/utf8
import arc/rt/val as rt_val
import gleam/bool
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string

pub fn symbol_match(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let h = require_object(st, this, "[Symbol.match]")
  let #(s, st) = rt_val.to_js_string(st, helpers.first_arg_or_undefined(args))
  let #(plain, st) = plain_matcher(st, h)
  case plain {
    Some(CompiledRegExp(global: True, ..) as compiled) -> {
      let #(hits, subject, st) = all_matches(st, h, compiled, s)
      case hits {
        [] -> #(mk_null(), st)
        _ -> realm_ops.new_array(st, matched_texts(hits, subject.value, []))
      }
    }
    Some(_) -> {
      let #(compiled, last_index, st) = ready_to_run(st, h)
      exec_ready(st, h, compiled, last_index, s)
    }
    None -> {
      let #(flags, st) = read_flags(st, this)
      case has_flag(flags, "g") {
        False -> regexp.exec_abstract(st, this, s)
        True -> {
          let st = set_last_index(st, h, mk_int(0))
          collect_global_matches(st, this, h, s, [])
        }
      }
    }
  }
}

// every match of a plain regexp with the g flag, last first. No user code can
// run on the way, so lastIndex and the statics are only written for the end
fn all_matches(
  st: Agent,
  h: Handle,
  compiled: CompiledRegExp,
  s: JsVal,
) -> #(List(Match), Subject, Agent) {
  let st = reset_last_index(st, h)
  let #(subject, st) = regexp.subject(st, s)
  let hits =
    scan(compiled, subject, sticky: is_sticky(compiled), from: 0, acc: [])
  let st = case hits {
    [last, ..] -> update_legacy_statics(st, subject.text, last)
    [] -> st
  }
  #(hits, subject, st)
}

fn is_global(compiled: CompiledRegExp) -> Bool {
  case compiled {
    CompiledRegExp(global:, ..) -> global
    NotCompiled -> False
  }
}

fn is_sticky(compiled: CompiledRegExp) -> Bool {
  case compiled {
    CompiledRegExp(sticky:, ..) -> sticky
    NotCompiled -> False
  }
}

fn scan(
  compiled: CompiledRegExp,
  subject: Subject,
  sticky sticky: Bool,
  from from: Int,
  acc acc: List(Match),
) -> List(Match) {
  case regexp.find(compiled, subject, from:, sticky:) {
    NoMatch -> acc
    Match(whole: #(start, 0), ..) as hit -> {
      let from = bytes.next_char_boundary(subject.text, start)
      scan(compiled, subject, sticky:, from:, acc: [hit, ..acc])
    }
    Match(whole: #(start, size), ..) as hit ->
      scan(compiled, subject, sticky:, from: start + size, acc: [hit, ..acc])
  }
}

fn matched_texts(
  last_first: List(Match),
  s: JsVal,
  acc: List(JsVal),
) -> List(JsVal) {
  case last_first {
    [Match(whole: #(start, size), ..), ..rest] ->
      matched_texts(rest, s, [js_string.byte_slice(s, start, size), ..acc])
    [NoMatch, ..rest] -> matched_texts(rest, s, acc)
    [] -> acc
  }
}

fn collect_global_matches(
  st: Agent,
  rx: JsVal,
  h: Handle,
  s: JsVal,
  acc: List(JsVal),
) -> #(JsVal, Agent) {
  let #(result, st) = regexp.exec_abstract(st, rx, s)
  case classify(result), acc {
    KNull, [] -> #(mk_null(), st)
    KNull, _ -> realm_ops.new_array(st, list.reverse(acc))
    _, _ -> {
      let #(m_v, st) = rt_obj.get_prop(st, result, StringKey(Index(0)))
      let #(match_text, st) = rt_val.to_js_string(st, m_v)
      let st = advance_if_empty(st, h, match_text)
      collect_global_matches(st, rx, h, s, [match_text, ..acc])
    }
  }
}

fn advance_if_empty(st: Agent, h: Handle, match_text: JsVal) -> Agent {
  case js_string.length(match_text) {
    0 -> {
      let #(li_v, st) =
        rt_val.get_named(st, mk_object(h), names.last_index, None)
      let #(this_index, st) = rt_val.to_length(st, li_v)
      set_last_index(st, h, mk_int(this_index + 1))
    }
    _ -> st
  }
}

pub fn symbol_search(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let h = require_object(st, this, "[Symbol.search]")
  let #(s, st) = rt_val.to_js_string(st, helpers.first_arg_or_undefined(args))
  let #(plain, st) = plain_matcher(st, h)
  case plain {
    // lastIndex would be put back to what it was
    Some(CompiledRegExp(sticky: False, ..) as compiled) -> {
      let #(found, s, st) = regexp.run_once(st, compiled, s, 0, False)
      let st = update_legacy_statics(st, js_string.text(s), found)
      case found {
        NoMatch -> #(mk_int(-1), st)
        Match(whole: #(start, _), ..) -> #(
          mk_int(js_string.index_at(s, start)),
          st,
        )
      }
    }
    _ -> {
      let #(previous, st) = rt_val.get_named(st, this, names.last_index, None)
      let st = set_unless_same_value(st, h, previous, mk_int(0))
      let #(result, st) = regexp.exec_abstract(st, this, s)
      let st = restore_last_index(st, h, previous)
      case classify(result) {
        KNull -> #(mk_int(-1), st)
        _ -> rt_val.get_named(st, result, names.index, None)
      }
    }
  }
}

fn restore_last_index(st: Agent, h: Handle, previous: JsVal) -> Agent {
  let #(current, st) =
    rt_val.get_named(st, mk_object(h), names.last_index, None)
  set_unless_same_value(st, h, current, previous)
}

fn set_unless_same_value(
  st: Agent,
  h: Handle,
  current: JsVal,
  target: JsVal,
) -> Agent {
  case rt_val.same_value(current, target) {
    True -> st
    False -> set_last_index(st, h, target)
  }
}

type Replacer {
  FunctionalReplacer(fun: JsVal)
  // a template with no $ in it
  LiteralReplacer(text: String)
  TemplateReplacer(
    with_named: List(substitution.NamedSegment),
    without_named: List(substitution.PlainSegment),
  )
  // a template in which every `$<name>` is the number of a group
  NumberedReplacer(segments: List(substitution.PlainSegment))
}

fn read_replacer(st: Agent, replace_value: JsVal) -> #(Replacer, Agent) {
  case rt_val.is_callable(st, replace_value) {
    True -> #(FunctionalReplacer(replace_value), st)
    False -> {
      let #(template, st) = rt_val.to_string(st, replace_value)
      let replacer = case utf8.has_byte(template, 0x24) {
        False -> LiteralReplacer(template)
        True ->
          TemplateReplacer(
            substitution.tokenize_named(template),
            substitution.tokenize_plain(template),
          )
      }
      #(replacer, st)
    }
  }
}

pub fn symbol_replace(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let h = require_object(st, this, "[Symbol.replace]")
  let #(s, st) = rt_val.to_js_string(st, helpers.first_arg_or_undefined(args))
  let #(replacer, st) = read_replacer(st, helpers.arg_at(args, 1))
  let #(plain, st) = plain_matcher(st, h)
  case plain {
    Some(CompiledRegExp(global: True, ..) as compiled) -> {
      let #(hits, subject, st) = all_matches(st, h, compiled, s)
      replace_matches(st, compiled, list.reverse(hits), subject.value, replacer)
    }
    Some(_) -> {
      let #(compiled, last_index, st) = ready_to_run(st, h)
      let #(found, s, st) = regexp.run_ready(st, h, compiled, last_index, s)
      case found {
        NoMatch -> #(s, st)
        Match(..) -> {
          let st = update_legacy_statics(st, js_string.text(s), found)
          replace_matches(st, compiled, [found], s, replacer)
        }
      }
    }
    None -> {
      let #(flags, st) = read_flags(st, this)
      let #(results, st) = case has_flag(flags, "g") {
        True -> {
          let st = set_last_index(st, h, mk_int(0))
          collect_replace_results(st, this, h, s, [])
        }
        False -> {
          let #(result, st) = regexp.exec_abstract(st, this, s)
          case classify(result) {
            KNull -> #([], st)
            _ -> #([result], st)
          }
        }
      }
      process_replace_results(st, results, s, replacer, 0, "")
    }
  }
}

fn replace_matches(
  st: Agent,
  compiled: CompiledRegExp,
  hits: List(Match),
  s: JsVal,
  replacer: Replacer,
) -> #(JsVal, Agent) {
  case hits, replacer {
    [], _ -> #(s, st)
    _, LiteralReplacer(replacement) -> #(
      mk_built_string(replace_spans(js_string.text(s), hits, replacement)),
      st,
    )
    _, _ -> {
      let replacer = with_names_numbered(compiled, replacer)
      replace_each(st, compiled, hits, s, replacer, 0, "")
    }
  }
}

// a template can do without the `groups` object, unless two groups have a name
// in it and only the match says which of them it stands for
fn with_names_numbered(
  compiled: CompiledRegExp,
  replacer: Replacer,
) -> Replacer {
  case replacer, compiled {
    TemplateReplacer(without_named:, ..),
      CompiledRegExp(names: NoGroupNames, ..)
    -> NumberedReplacer(without_named)
    TemplateReplacer(with_named:, ..),
      CompiledRegExp(names: GroupNames(names:, ..), ..)
    ->
      list.try_map(with_named, numbered(_, names))
      |> result.map(NumberedReplacer)
      |> result.unwrap(replacer)
    _, _ -> replacer
  }
}

fn numbered(
  segment: substitution.NamedSegment,
  names: List(#(PropertyKey, List(Int))),
) -> Result(substitution.PlainSegment, Nil) {
  case segment {
    substitution.Plain(segment) -> Ok(segment)
    substitution.NamedGroupSegment(name) ->
      case list.key_find(names, key.named(name)) {
        Ok([group]) -> Ok(substitution.CaptureSegment(group))
        Ok(_) -> Error(Nil)
        Error(Nil) -> Ok(substitution.LiteralSegment(""))
      }
  }
}

@external(erlang, "arc_rt_regexp_ffi", "replace_spans")
fn replace_spans(text: String, hits: List(Match), replacement: String) -> String

// `from` is a byte offset
fn replace_each(
  st: Agent,
  compiled: CompiledRegExp,
  hits: List(Match),
  s: JsVal,
  replacer: Replacer,
  from: Int,
  acc: String,
) -> #(JsVal, Agent) {
  let text = js_string.text(s)
  case hits {
    [] | [NoMatch, ..] -> #(
      mk_built_string(acc <> bytes.drop_start(text, from)),
      st,
    )
    [Match(whole: #(start, size), groups:), ..rest] -> {
      let captures = regexp.captures(s, groups)
      let #(named_captures, st) = case replacer {
        NumberedReplacer(_) -> #(mk_undefined(), st)
        _ -> groups_object(st, compiled, captures)
      }
      let #(replacement, st) =
        compute_replacement(
          st,
          js_string.byte_slice(s, start, size),
          s,
          js_string.index_at(s, start),
          captures,
          named_captures,
          replacer,
        )
      let kept = bytes.unsafe_slice(text, from, start - from)
      let acc = acc <> kept <> replacement
      replace_each(st, compiled, rest, s, replacer, start + size, acc)
    }
  }
}

fn collect_replace_results(
  st: Agent,
  rx: JsVal,
  h: Handle,
  s: JsVal,
  acc: List(JsVal),
) -> #(List(JsVal), Agent) {
  let #(result, st) = regexp.exec_abstract(st, rx, s)
  case classify(result) {
    KNull -> #(list.reverse(acc), st)
    _ -> {
      let #(m_v, st) = rt_obj.get_prop(st, result, StringKey(Index(0)))
      let #(match_text, st) = rt_val.to_js_string(st, m_v)
      let st = advance_if_empty(st, h, match_text)
      collect_replace_results(st, rx, h, s, [result, ..acc])
    }
  }
}

// `next_pos` is an index, as the results' own are
fn process_replace_results(
  st: Agent,
  results: List(JsVal),
  s: JsVal,
  replacer: Replacer,
  next_pos: Int,
  acc: String,
) -> #(JsVal, Agent) {
  case results {
    [] -> #(mk_built_string(acc <> text_from(s, next_pos)), st)
    [result, ..rest] -> {
      let #(len_v, st) = rt_val.get_named(st, result, names.length, None)
      let #(result_length, st) = rt_val.to_length(st, len_v)
      let n_captures = int.max(result_length - 1, 0)
      let #(m_v, st) = rt_obj.get_prop(st, result, StringKey(Index(0)))
      let #(matched, st) = rt_val.to_js_string(st, m_v)
      let #(pos_v, st) = rt_val.get_named(st, result, names.index, None)
      let #(pos_raw, st) = rt_val.to_integer_or_infinity(st, pos_v)
      let position = int.clamp(pos_raw, 0, js_string.length(s))
      let #(captures, st) =
        collect_coerced_captures(st, result, 1, n_captures, [])
      let #(named_captures, st) =
        rt_val.get_named(st, result, names.groups, None)
      let #(replacement, st) =
        compute_replacement(
          st,
          matched,
          s,
          position,
          captures,
          named_captures,
          replacer,
        )
      case position >= next_pos {
        True -> {
          let kept = js_string.substring(s, next_pos, position - next_pos)
          process_replace_results(
            st,
            rest,
            s,
            replacer,
            position + js_string.length(matched),
            acc <> js_string.text(kept) <> replacement,
          )
        }
        False -> process_replace_results(st, rest, s, replacer, next_pos, acc)
      }
    }
  }
}

fn text_from(s: JsVal, index: Int) -> String {
  js_string.substring(s, index, js_string.length(s) - index) |> js_string.text
}

fn collect_coerced_captures(
  st: Agent,
  result: JsVal,
  n: Int,
  n_captures: Int,
  acc: List(JsVal),
) -> #(List(JsVal), Agent) {
  case n > n_captures {
    True -> #(list.reverse(acc), st)
    False -> {
      let #(cap, st) = rt_obj.get_prop(st, result, StringKey(Index(n)))
      let #(cap, st) = case classify(cap) {
        KUndef -> #(cap, st)
        _ -> rt_val.to_js_string(st, cap)
      }
      collect_coerced_captures(st, result, n + 1, n_captures, [cap, ..acc])
    }
  }
}

fn compute_replacement(
  st: Agent,
  matched: JsVal,
  s: JsVal,
  position: Int,
  captures: List(JsVal),
  named_captures: JsVal,
  replacer: Replacer,
) -> #(String, Agent) {
  case replacer {
    FunctionalReplacer(fun) -> {
      let last = case classify(named_captures) {
        KUndef -> [mk_int(position), s]
        _ -> [mk_int(position), s, named_captures]
      }
      let call_args = [matched, ..list.append(captures, last)]
      let store = st.store
      let #(result, st) = store.ops.call(st, fun, mk_undefined(), call_args)
      rt_val.to_string(st, result)
    }
    LiteralReplacer(text) ->
      case classify(named_captures) {
        KNull -> null_groups(st)
        _ -> #(text, st)
      }
    NumberedReplacer(segments) ->
      segments
      |> substitution.expand_plain_parts(match_context(
        matched,
        s,
        position,
        captures,
      ))
      |> finish_replacement(st, _)
    TemplateReplacer(with_named, without_named) -> {
      let ctx = match_context(matched, s, position, captures)
      case classify(named_captures) {
        KUndef ->
          substitution.expand_plain_parts(without_named, ctx)
          |> finish_replacement(st, _)
        KNull -> null_groups(st)
        _ -> expand_segments(st, with_named, ctx, named_captures, [])
      }
    }
  }
}

fn match_context(
  matched: JsVal,
  s: JsVal,
  position: Int,
  captures: List(JsVal),
) -> substitution.MatchContext {
  substitution.MatchContext(
    matched: js_string.text(matched),
    before: fn() { js_string.text(js_string.substring(s, 0, position)) },
    after: fn() { text_from(s, position + js_string.length(matched)) },
    capture: fn(idx) { capture_or_empty(captures, idx) },
    capture_count: list.length(captures),
  )
}

fn null_groups(st: Agent) -> a {
  rt_val.throw_type_error(st, "Cannot convert null to object")
}

fn expand_segments(
  st: Agent,
  segments: List(substitution.NamedSegment),
  ctx: substitution.MatchContext,
  nc: JsVal,
  acc: List(String),
) -> #(String, Agent) {
  case segments {
    [] -> finish_replacement(st, list.reverse(acc))
    [segment, ..rest] ->
      case substitution.expand(segment, ctx) {
        substitution.Text(text) ->
          expand_segments(st, rest, ctx, nc, [text, ..acc])
        substitution.NamedGroup(name) -> {
          let #(cap, st) = rt_val.get_named(st, nc, key.named(name), None)
          case classify(cap) {
            KUndef -> expand_segments(st, rest, ctx, nc, ["", ..acc])
            _ -> {
              let #(cap_text, st) = rt_val.to_string(st, cap)
              expand_segments(st, rest, ctx, nc, [cap_text, ..acc])
            }
          }
        }
      }
  }
}

fn finish_replacement(st: Agent, parts: List(String)) -> #(String, Agent) {
  let total = list.fold(parts, 0, fn(sum, p) { sum + string.byte_size(p) })
  case total > limits.max_string_bytes {
    True -> rt_val.throw_range_error(st, "Invalid string length")
    False -> #(string.concat(parts), st)
  }
}

fn capture_or_empty(captures: List(JsVal), idx: Int) -> String {
  case idx < 1 {
    True -> ""
    False ->
      case helpers.list_at(captures, idx - 1) {
        Some(v) ->
          case classify(v) {
            types.KStr(s) -> s
            _ -> ""
          }
        None -> ""
      }
  }
}

pub fn symbol_split(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let h = require_object(st, this, "[Symbol.split]")
  let #(s, st) = rt_val.to_js_string(st, helpers.first_arg_or_undefined(args))
  let limit_arg = helpers.arg_at(args, 1)
  let #(c, st) =
    species_constructor(st, mk_object(h), st.realm.regexp.constructor)
  let #(plain, st) = case rt_val.is_object(limit_arg) {
    True -> #(None, st)
    False -> plain_to_copy(st, h, c)
  }
  case plain {
    // nobody could tell the splitter the spec makes from this regexp
    Some(compiled) -> {
      let #(lim, st) = split_limit(st, limit_arg)
      use <- bool.lazy_guard(lim == 0, fn() { realm_ops.new_array(st, []) })
      let #(subject, st) = regexp.subject(st, s)
      let #(pieces, last) = split_plain(compiled, subject, lim)
      let st = update_legacy_statics(st, subject.text, last)
      realm_ops.new_array(st, list.reverse(pieces))
    }
    None -> {
      let #(flags, st) = read_flags(st, this)
      let new_flags = case has_flag(flags, "y") {
        True -> flags
        False -> flags <> "y"
      }
      let #(sp_h, st) =
        rt_call.construct(st, c, [this, mk_string(new_flags)], c)
      let splitter = mk_object(sp_h)
      let #(lim, st) = split_limit(st, limit_arg)
      let size = js_string.length(s)
      case lim, size {
        0, _ -> realm_ops.new_array(st, [])
        _, 0 -> {
          let #(z, st) = regexp.exec_abstract(st, splitter, s)
          case classify(z) {
            KNull -> realm_ops.new_array(st, [s])
            _ -> realm_ops.new_array(st, [])
          }
        }
        _, _ -> symbol_split_loop(st, splitter, sp_h, s, size, lim, 0, 0, [], 0)
      }
    }
  }
}

fn split_limit(st: Agent, limit: JsVal) -> #(Int, Agent) {
  case classify(limit) {
    KUndef -> #(4_294_967_295, st)
    _ -> rt_val.to_uint32(st, limit)
  }
}

// the pieces, last first, and the last match there was. An unanchored search
// replaces the spec's sticky one at every index and finds the same matches
fn split_plain(
  compiled: CompiledRegExp,
  subject: Subject,
  lim: Int,
) -> #(List(JsVal), Match) {
  case string.byte_size(subject.text) {
    0 ->
      case regexp.find(compiled, subject, from: 0, sticky: True) {
        NoMatch -> #([subject.value], NoMatch)
        found -> #([], found)
      }
    size -> split_from(compiled, subject, size, lim, 0, 0, [], 0, NoMatch)
  }
}

// the piece being read starts at `start`, both it and `from` being byte offsets
fn split_from(
  compiled: CompiledRegExp,
  subject: Subject,
  size: Int,
  lim: Int,
  start: Int,
  from: Int,
  acc: List(JsVal),
  count: Int,
  last: Match,
) -> #(List(JsVal), Match) {
  let found = case from < size {
    True -> regexp.find(compiled, subject, from:, sticky: False)
    False -> NoMatch
  }
  case found {
    // the spec never tries the very end, so a match there is none
    Match(whole: #(at, _), ..) if at >= size -> #(
      [rest_of(subject, start, size), ..acc],
      last,
    )
    NoMatch -> #([rest_of(subject, start, size), ..acc], last)
    Match(whole: #(at, 0), ..) if at == start -> {
      let from = bytes.next_char_boundary(subject.text, at)
      split_from(compiled, subject, size, lim, start, from, acc, count, found)
    }
    Match(whole: #(at, taken), groups:) -> {
      let piece = js_string.byte_slice(subject.value, start, at - start)
      let #(acc, count) =
        add_captures(
          regexp.captures(subject.value, groups),
          [piece, ..acc],
          count + 1,
          lim,
        )
      let next = at + taken
      case count == lim {
        True -> #(acc, found)
        False ->
          split_from(
            compiled,
            subject,
            size,
            lim,
            next,
            next,
            acc,
            count,
            found,
          )
      }
    }
  }
}

fn rest_of(subject: Subject, start: Int, size: Int) -> JsVal {
  js_string.byte_slice(subject.value, start, size - start)
}

fn add_captures(
  captures: List(JsVal),
  acc: List(JsVal),
  count: Int,
  lim: Int,
) -> #(List(JsVal), Int) {
  case captures {
    [capture, ..rest] if count < lim ->
      add_captures(rest, [capture, ..acc], count + 1, lim)
    _ -> #(acc, count)
  }
}

// `p` and `q` are indexes, as lastIndex is
fn symbol_split_loop(
  st: Agent,
  splitter: JsVal,
  sp_h: Handle,
  s: JsVal,
  size: Int,
  lim: Int,
  p: Int,
  q: Int,
  acc: List(JsVal),
  count: Int,
) -> #(JsVal, Agent) {
  let next_index = fn(st) {
    symbol_split_loop(st, splitter, sp_h, s, size, lim, p, q + 1, acc, count)
  }
  use <- bool.lazy_guard(q >= size, fn() {
    let last = js_string.substring(s, p, size - p)
    realm_ops.new_array(st, list.reverse([last, ..acc]))
  })
  let st = set_last_index(st, sp_h, mk_int(q))
  let #(z, st) = regexp.exec_abstract(st, splitter, s)
  use <- bool.lazy_guard(classify(z) == KNull, fn() { next_index(st) })
  let #(li_v, st) = rt_val.get_named(st, splitter, names.last_index, None)
  let #(e, st) = rt_val.to_length(st, li_v)
  let e = int.min(e, size)
  use <- bool.lazy_guard(e == p, fn() { next_index(st) })
  let acc = [js_string.substring(s, p, q - p), ..acc]
  let count = count + 1
  use <- bool.lazy_guard(count == lim, fn() {
    realm_ops.new_array(st, list.reverse(acc))
  })
  let #(len_v, st) = rt_val.get_named(st, z, names.length, None)
  let #(z_len, st) = rt_val.to_length(st, len_v)
  let n_caps = int.max(z_len - 1, 0)
  let #(acc, count, hit, st) = split_captures(st, z, 1, n_caps, acc, count, lim)
  case hit {
    True -> realm_ops.new_array(st, list.reverse(acc))
    False ->
      symbol_split_loop(st, splitter, sp_h, s, size, lim, e, e, acc, count)
  }
}

fn split_captures(
  st: Agent,
  z: JsVal,
  i: Int,
  n_caps: Int,
  acc: List(JsVal),
  count: Int,
  lim: Int,
) -> #(List(JsVal), Int, Bool, Agent) {
  case i > n_caps {
    True -> #(acc, count, False, st)
    False -> {
      let #(cap, st) = rt_obj.get_prop(st, z, StringKey(Index(i)))
      let acc = [cap, ..acc]
      let count = count + 1
      case count == lim {
        True -> #(acc, count, True, st)
        False -> split_captures(st, z, i + 1, n_caps, acc, count, lim)
      }
    }
  }
}

pub fn symbol_match_all(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let h = require_object(st, this, "[Symbol.matchAll]")
  let #(s, st) = rt_val.to_js_string(st, helpers.first_arg_or_undefined(args))
  let #(c, st) =
    species_constructor(st, mk_object(h), st.realm.regexp.constructor)
  let #(plain, st) = plain_to_copy(st, h, c)
  let #(matcher, global, st) = case plain {
    Some(compiled) -> {
      let #(matcher, st) = regexp.copy(st, h)
      #(matcher, is_global(compiled), st)
    }
    None -> {
      let #(flags, st) = read_flags(st, this)
      let #(matcher, st) = rt_call.construct(st, c, [this, mk_string(flags)], c)
      #(matcher, has_flag(flags, "g"), st)
    }
  }
  let #(li_v, st) = rt_val.get_named(st, this, names.last_index, None)
  let #(last_index, st) = rt_val.to_length(st, li_v)
  let #(step, st) = case plain {
    Some(_) if global ->
      case last_index <= js_string.length(s) {
        True -> #(MatchFrom(js_string.byte_offset(s, last_index)), st)
        False -> by_exec(st, matcher, last_index, global)
      }
    _ -> by_exec(st, matcher, last_index, global)
  }
  let #(iter_h, st) =
    rt_store.cell_new(
      st,
      plain_object(
        RegExpStringIterator(matcher:, subject: s, step:),
        Some(st.realm.regexp_string_iter_proto),
        prop_map.new(),
      ),
    )
  #(mk_object(iter_h), st)
}

/// `plain_matcher`, for a method that the spec has work on a copy made by the
/// constructor `c`. None if anybody could tell that there is no copy
fn plain_to_copy(
  st: Agent,
  h: Handle,
  c: JsVal,
) -> #(Option(CompiledRegExp), Agent) {
  let unwatched =
    is_handle(c, st.realm.regexp.constructor) && regexp.inherits_plain_match(st)
  case unwatched {
    True -> plain_matcher(st, h)
    False -> #(None, st)
  }
}

fn by_exec(
  st: Agent,
  matcher: Handle,
  last_index: Int,
  global: Bool,
) -> #(MatchAllStep, Agent) {
  #(MatchByExec(global:), set_last_index(st, matcher, mk_int(last_index)))
}

pub fn string_iterator_next(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  let h = case classify(this) {
    KHandle(h) -> h
    _ ->
      rt_val.throw_type_error(
        st,
        "next method called on incompatible receiver: not an Object",
      )
  }
  let cell = rt_store.cell_get(st, h)
  case unwatched_step(st, h, cell), cell {
    Some(#(Some(found), st)), _ -> iter_result(st, found, done: False)
    Some(#(None, st)), _ -> iter_result(st, mk_undefined(), done: True)
    None, SObject(kind: RegExpStringIterator(matcher:, subject:, step:), ..) -> {
      let #(global, st) = case step {
        MatchFrom(offset) -> {
          // an empty match at the end leaves it one past that
          let last_index = case
            offset > string.byte_size(js_string.text(subject))
          {
            True -> js_string.length(subject) + 1
            False -> js_string.index_at(subject, offset)
          }
          let #(step, st) = by_exec(st, matcher, last_index, True)
          #(True, set_step(st, h, step))
        }
        MatchByExec(global:) -> #(global, st)
        MatchesDone -> #(False, st)
      }
      step_by_exec(st, h, matcher, subject, global)
    }
    None, _ ->
      rt_val.throw_type_error(
        st,
        "next method called on incompatible receiver: not a RegExp String Iterator",
      )
  }
}

fn step_by_exec(
  st: Agent,
  h: Handle,
  matcher: Handle,
  subject: JsVal,
  global: Bool,
) -> #(JsVal, Agent) {
  let #(found, st) = regexp.exec_abstract(st, mk_object(matcher), subject)
  case classify(found), global {
    KNull, _ ->
      set_step(st, h, MatchesDone)
      |> iter_result(mk_undefined(), done: True)
    _, False -> set_step(st, h, MatchesDone) |> iter_result(found, done: False)
    _, True -> {
      let #(m_v, st) = rt_obj.get_prop(st, found, StringKey(Index(0)))
      let #(match_text, st) = rt_val.to_js_string(st, m_v)
      let st = advance_if_empty(st, matcher, match_text)
      iter_result(st, found, done: False)
    }
  }
}

fn set_step(st: Agent, h: Handle, step: MatchAllStep) -> Agent {
  use cell <- rt_store.cell_update(st, h)
  case cell {
    SObject(kind: RegExpStringIterator(matcher:, subject:, ..), ..) ->
      SObject(..cell, kind: RegExpStringIterator(matcher:, subject:, step:))
    _ -> cell
  }
}

/// the next match of a matchAll iterator, or a None in the Some when there are
/// no more. None if finding it could run somebody's code. Called by name from
/// iter_protocol, which this module depends on
pub fn unwatched_step(
  st: Agent,
  h: Handle,
  cell: Cell,
) -> Option(#(Option(JsVal), Agent)) {
  case cell {
    SObject(kind: RegExpStringIterator(step: MatchesDone, ..), ..) ->
      Some(#(None, st))
    SObject(
      kind: RegExpStringIterator(matcher:, subject:, step: MatchFrom(offset)),
      ..,
    ) ->
      case regexp.proto_pristine(st) {
        #(False, _) -> None
        #(True, st) -> {
          let #(compiled, st) = regexp.matcher(st, matcher)
          let #(found, subject, st) =
            regexp.run_once(st, compiled, subject, offset, is_sticky(compiled))
          let step = case found {
            NoMatch -> MatchesDone
            Match(whole: #(start, 0), ..) ->
              MatchFrom(bytes.next_char_boundary(js_string.text(subject), start))
            Match(whole: #(start, size), ..) -> MatchFrom(start + size)
          }
          let kind = RegExpStringIterator(matcher:, subject:, step:)
          let st = rt_store.cell_set(st, h, SObject(..cell, kind:))
          case found {
            NoMatch -> Some(#(None, st))
            Match(whole:, groups:) -> {
              let #(result, st) =
                regexp.build_exec_result(st, compiled, subject, whole, groups)
              Some(#(Some(result), st))
            }
          }
        }
      }
    _ -> None
  }
}

fn iter_result(st: Agent, v: JsVal, done done: Bool) -> #(JsVal, Agent) {
  let #(h, st) = rt_async.alloc_iter_result(st, v, done)
  #(mk_object(h), st)
}
