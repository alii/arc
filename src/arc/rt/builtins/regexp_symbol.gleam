// §22.2.6 regexp.prototype [symbol.*] methods and the regexp string iterator

import arc/bytecode/key.{Index}
import arc/bytecode/names
import arc/internal/tree_array.{type Growing, type TreeArray}
import arc/rt/async as rt_async
import arc/rt/builtins/helpers
import arc/rt/builtins/realm_ops
import arc/rt/builtins/regexp.{
  type Hits, type Plain, Done, Exec, ItselfAndPrototype, NotPlain, Part, Plain,
  Search, batch, has_flag, is_global, is_handle, is_sticky, read_flags,
  require_object, set_last_index, species_constructor, update_legacy_statics,
}
import arc/rt/builtins/replace.{type Replacer, Found}
import arc/rt/call as rt_call
import arc/rt/gc as rt_gc
import arc/rt/js_string
import arc/rt/obj as rt_obj
import arc/rt/prop_map
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Cell, type CompiledRegExp, type Handle, type JsVal,
  type Match, type MatchAllStep, KHandle, KNull, KUndef, Match, MatchByExec,
  MatchFrom, MatchesDone, NoMatch, RegExpObj, RegExpStringIterator, SObject,
  classify, handle_id, mk_built_string, mk_int, mk_null, mk_object, mk_string,
  mk_undefined, plain_object,
}
import arc/rt/val as rt_val
import gleam/bool
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/string

pub fn symbol_match(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let h = require_object(st, this, "[Symbol.match]")
  let #(s, st) = rt_val.to_js_string(st, helpers.first_arg_or_undefined(args))
  let #(plain, st) = regexp.plain(st, h, ItselfAndPrototype)
  case plain {
    Plain(compiled:, last_index:) -> match_plain(st, h, compiled, last_index, s)
    NotPlain -> {
      let #(flags, st) = read_flags(st, this)
      case has_flag(flags, "g") {
        False -> regexp.exec_abstract(st, this, s)
        True -> {
          let st = set_last_index(st, h, mk_int(0))
          collect_global_matches(st, this, h, s, is_unicode(flags), [])
        }
      }
    }
  }
}

// called by name from arc_rt_regexp_ffi. Runs no code and can't throw
pub fn match_plain(
  st: Agent,
  h: Handle,
  compiled: CompiledRegExp,
  last_index: Int,
  s: JsVal,
) -> #(JsVal, Agent) {
  case is_global(compiled) {
    False -> regexp.run(Exec, st, h, compiled, last_index, s)
    True -> {
      let st = reset_last_index(st, h, last_index)
      let #(found, st) = all_matches(st, compiled, s)
      case found {
        Done([]) -> #(mk_null(), st)
        Done([last, ..] as hits) ->
          st
          |> update_legacy_statics(js_string.wtf8(s), last)
          |> realm_ops.new_array(matched_texts(hits, s, []))
        Part(..) -> {
          let #(texts, last) =
            texts_in_parts(found, s, NoMatch, tree_array.nothing_yet())
          st
          |> update_legacy_statics(js_string.wtf8(s), last)
          |> realm_ops.new_array_of(texts)
        }
      }
    }
  }
}

// every match of a plain regexp with the g flag. No user code can run on the way, so
// lastIndex and the statics need only be written for the end
fn all_matches(
  st: Agent,
  compiled: CompiledRegExp,
  s: JsVal,
) -> #(Hits, Agent) {
  let sticky = is_sticky(compiled)
  regexp.find_all(st, compiled, s, from: 0, sticky:, batch:)
}

fn texts_in_parts(
  found: Hits,
  s: JsVal,
  last: Match,
  texts: Growing(JsVal),
) -> #(TreeArray(JsVal), Match) {
  let texts = tree_array.with_more(matched_texts(found.hits, s, []), texts)
  let last = replace.last_of(found, or: last)
  case found {
    Done(..) -> #(tree_array.whole(texts), last)
    Part(next:, ..) -> texts_in_parts(next(), s, last, texts)
  }
}

fn is_unicode(flags: String) -> Bool {
  has_flag(flags, "u") || has_flag(flags, "v")
}

fn reset_last_index(st: Agent, h: Handle, last_index: Int) -> Agent {
  case last_index {
    0 -> st
    _ -> set_last_index(st, h, mk_int(0))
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
  unicode: Bool,
  acc: List(JsVal),
) -> #(JsVal, Agent) {
  let #(result, st) = regexp.exec_abstract(st, rx, s)
  case classify(result), acc {
    KNull, [] -> #(mk_null(), st)
    KNull, _ -> realm_ops.new_array(st, list.reverse(acc))
    _, _ -> {
      let #(m_v, st) = rt_obj.get_prop(st, result, Index(0))
      let #(match_text, st) = rt_val.to_js_string(st, m_v)
      let st = advance_if_empty(st, h, match_text, s, unicode)
      collect_global_matches(st, rx, h, s, unicode, [match_text, ..acc])
    }
  }
}

fn advance_if_empty(
  st: Agent,
  h: Handle,
  match_text: JsVal,
  s: JsVal,
  unicode: Bool,
) -> Agent {
  case js_string.length(match_text) {
    0 -> {
      let #(li_v, st) =
        rt_val.get_named(st, mk_object(h), names.last_index, None)
      let #(this_index, st) = rt_val.to_length(st, li_v)
      set_last_index(st, h, mk_int(advanced(s, this_index, unicode)))
    }
    _ -> st
  }
}

// §22.2.7.3 advancestringindex
fn advanced(s: JsVal, index: Int, unicode: Bool) -> Int {
  use <- bool.guard(!unicode, index + 1)
  case js_string.codepoint_at(s, index) {
    Some(codepoint) if codepoint > 0xFFFF -> index + 2
    Some(_) | None -> index + 1
  }
}

pub fn symbol_search(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let h = require_object(st, this, "[Symbol.search]")
  let #(s, st) = rt_val.to_js_string(st, helpers.first_arg_or_undefined(args))
  let #(plain, st) = regexp.plain(st, h, ItselfAndPrototype)
  case plain {
    Plain(compiled:, last_index:) ->
      regexp.run(Search, st, h, compiled, last_index, s)
    NotPlain -> {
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

pub fn symbol_replace(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let h = require_object(st, this, "[Symbol.replace]")
  let #(s, st) = rt_val.to_js_string(st, helpers.first_arg_or_undefined(args))
  let #(replacer, st) = replace.replacer(st, helpers.arg_at(args, 1))
  let #(plain, st) = regexp.plain(st, h, ItselfAndPrototype)
  case plain {
    Plain(compiled:, last_index:) ->
      replace_plain(st, h, compiled, last_index, s, replacer)
    NotPlain -> {
      let #(flags, st) = read_flags(st, this)
      let #(results, st) = case has_flag(flags, "g") {
        True -> {
          let st = set_last_index(st, h, mk_int(0))
          collect_replace_results(st, this, h, s, is_unicode(flags), [])
        }
        False -> {
          let #(result, st) = regexp.exec_abstract(st, this, s)
          case classify(result) {
            KNull -> #([], st)
            _ -> #([result], st)
          }
        }
      }
      let watch = rt_gc.watch(st)
      process_replace_results(st, results, s, replacer, 0, "", watch)
    }
  }
}

// called by name from arc_rt_regexp_ffi. Given a text, it runs no code, and throws
// only if what it makes is too long
pub fn replace_plain(
  st: Agent,
  h: Handle,
  compiled: CompiledRegExp,
  last_index: Int,
  s: JsVal,
  replacer: Replacer,
) -> #(JsVal, Agent) {
  case is_global(compiled) {
    True -> {
      let st = reset_last_index(st, h, last_index)
      let #(found, st) = all_matches(st, compiled, s)
      case found {
        Done([]) -> #(s, st)
        Done([last, ..] as hits) ->
          st
          |> update_legacy_statics(js_string.wtf8(s), last)
          |> replace.matches(compiled, list.reverse(hits), s, replacer)
        Part(..) -> replace.parts(st, compiled, found, s, replacer)
      }
    }
    False -> {
      let #(found, st) = regexp.find_plain(st, h, compiled, last_index, s)
      case found {
        NoMatch -> #(s, st)
        Match(..) -> replace.matches(st, compiled, [found], s, replacer)
      }
    }
  }
}

fn collect_replace_results(
  st: Agent,
  rx: JsVal,
  h: Handle,
  s: JsVal,
  unicode: Bool,
  acc: List(JsVal),
) -> #(List(JsVal), Agent) {
  let #(result, st) = regexp.exec_abstract(st, rx, s)
  case classify(result) {
    KNull -> #(list.reverse(acc), st)
    _ -> {
      let #(m_v, st) = rt_obj.get_prop(st, result, Index(0))
      let #(match_text, st) = rt_val.to_js_string(st, m_v)
      let st = advance_if_empty(st, h, match_text, s, unicode)
      collect_replace_results(st, rx, h, s, unicode, [result, ..acc])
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
  watch: rt_gc.Watch,
) -> #(JsVal, Agent) {
  case results {
    [] -> {
      let text = replace.added(st, acc, text_from(s, next_pos))
      #(mk_built_string(text), st)
    }
    [result, ..rest] -> {
      let #(len_v, st) = rt_val.get_named(st, result, names.length, None)
      let #(result_length, st) = rt_val.to_length(st, len_v)
      let n_captures = int.max(result_length - 1, 0)
      let #(m_v, st) = rt_obj.get_prop(st, result, Index(0))
      let #(matched, st) = rt_val.to_js_string(st, m_v)
      let #(pos_v, st) = rt_val.get_named(st, result, names.index, None)
      let #(pos_raw, st) = rt_val.to_integer_or_infinity(st, pos_v)
      let position = int.clamp(pos_raw, 0, js_string.length(s))
      let #(captures, st) =
        collect_coerced_captures(st, result, 1, n_captures, [])
      let #(named_captures, st) =
        rt_val.get_named(st, result, names.groups, None)
      let #(replacement, st) =
        replace.one(
          st,
          Found(matched:, s:, position:, captures:, named_captures:),
          replacer,
        )
      // the results were all there before the watch began
      let #(watch, st) = rt_gc.between_calls(st, watch, held: [], count: 0)
      case position >= next_pos {
        True -> {
          let kept = js_string.substring(s, next_pos, position - next_pos)
          let acc =
            st
            |> replace.added(acc, js_string.wtf8(kept))
            |> replace.added(st, _, replacement)
          let next_pos = position + js_string.length(matched)
          process_replace_results(st, rest, s, replacer, next_pos, acc, watch)
        }
        False ->
          process_replace_results(st, rest, s, replacer, next_pos, acc, watch)
      }
    }
  }
}

fn text_from(s: JsVal, index: Int) -> String {
  js_string.substring(s, index, js_string.length(s) - index) |> js_string.wtf8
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
      let #(cap, st) = rt_obj.get_prop(st, result, Index(n))
      let #(cap, st) = case classify(cap) {
        KUndef -> #(cap, st)
        _ -> rt_val.to_js_string(st, cap)
      }
      collect_coerced_captures(st, result, n + 1, n_captures, [cap, ..acc])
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
    True -> #(NotPlain, st)
    False -> plain_to_copy(st, h, c)
  }
  case plain {
    // nobody could tell the splitter the spec makes from this regexp
    Plain(compiled:, ..) -> {
      let #(lim, st) = split_limit(st, limit_arg)
      split_known(st, compiled, s, lim)
    }
    NotPlain -> {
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
        _, _ -> {
          let split =
            Split(splitter:, h: sp_h, s:, unicode: is_unicode(flags), lim:)
          symbol_split_loop(st, split, size, 0, 0, [], 0)
        }
      }
    }
  }
}

// called by name from arc_rt_regexp_ffi. It runs no code and doesn't throw
pub fn split_known(
  st: Agent,
  compiled: CompiledRegExp,
  s: JsVal,
  lim: Int,
) -> #(JsVal, Agent) {
  use <- bool.lazy_guard(lim == 0, fn() { realm_ops.new_array(st, []) })
  split_plain(st, compiled, s, lim)
}

fn split_limit(st: Agent, limit: JsVal) -> #(Int, Agent) {
  case classify(limit) {
    KUndef -> #(4_294_967_295, st)
    _ -> rt_val.to_uint32(st, limit)
  }
}

// An unanchored search replaces the spec's sticky one at every index and finds the
// same matches
fn split_plain(
  st: Agent,
  compiled: CompiledRegExp,
  s: JsVal,
  lim: Int,
) -> #(JsVal, Agent) {
  let text = js_string.wtf8(s)
  let size = string.byte_size(text)
  // a limit counts pieces, and each match makes one except for an empty one right
  // after the last
  let batch = case size {
    0 -> 1
    _ if 2 * lim < batch -> 2 * lim + 1
    _ -> batch
  }
  let #(found, st) =
    regexp.find_all(st, compiled, s, from: 0, sticky: False, batch:)
  case size, found.hits {
    0, [] -> realm_ops.new_array(update_legacy_statics(st, text, NoMatch), [s])
    0, [found, ..] ->
      realm_ops.new_array(update_legacy_statics(st, text, found), [])
    _, _ -> {
      let cut =
        split_at(s, size, lim, list.reverse(found.hits), 0, [], 0, NoMatch)
      case found {
        Part(next:, ..) if cut.count < lim -> {
          let #(pieces, last) =
            split_parts(next(), s, size, lim, cut, tree_array.nothing_yet())
          st
          |> update_legacy_statics(text, last)
          |> realm_ops.new_array_of(pieces)
        }
        _ ->
          st
          |> update_legacy_statics(text, cut.last)
          |> realm_ops.new_array(list.reverse(all_pieces(cut, s, size, lim)))
      }
    }
  }
}

// how far a split has come. `start` is the byte offset where the next piece begins,
// and `pieces` has the last first
type Cut {
  Cut(start: Int, pieces: List(JsVal), count: Int, last: Match)
}

fn split_parts(
  found: Hits,
  s: JsVal,
  size: Int,
  lim: Int,
  cut: Cut,
  made: Growing(JsVal),
) -> #(TreeArray(JsVal), Match) {
  let made = tree_array.with_more(list.reverse(cut.pieces), made)
  let hits = list.reverse(found.hits)
  let cut = split_at(s, size, lim, hits, cut.start, [], cut.count, cut.last)
  case found {
    Part(next:, ..) if cut.count < lim ->
      split_parts(next(), s, size, lim, cut, made)
    _ -> {
      let pieces = list.reverse(all_pieces(cut, s, size, lim))
      #(tree_array.whole(tree_array.with_more(pieces, made)), cut.last)
    }
  }
}

fn all_pieces(cut: Cut, s: JsVal, size: Int, lim: Int) -> List(JsVal) {
  case cut.count < lim {
    True -> [rest_of(s, cut.start, size), ..cut.pieces]
    False -> cut.pieces
  }
}

fn split_at(
  s: JsVal,
  size: Int,
  lim: Int,
  hits: List(Match),
  start: Int,
  acc: List(JsVal),
  count: Int,
  last: Match,
) -> Cut {
  case hits {
    [] -> Cut(start, acc, count, last)
    // the spec never tries the very end, so a match there is none
    [Match(whole: #(at, _), ..), ..] if at >= size ->
      Cut(start, acc, count, last)
    [NoMatch, ..hits] -> split_at(s, size, lim, hits, start, acc, count, last)
    [Match(whole: #(at, 0), ..) as hit, ..hits] if at == start ->
      split_at(s, size, lim, hits, start, acc, count, hit)
    [Match(whole: #(at, taken), groups:) as hit, ..hits] -> {
      let piece = js_string.byte_slice(s, start, at - start)
      let #(acc, count) =
        add_captures(regexp.captures(s, groups), [piece, ..acc], count + 1, lim)
      case count == lim {
        True -> Cut(at + taken, acc, count, hit)
        False -> split_at(s, size, lim, hits, at + taken, acc, count, hit)
      }
    }
  }
}

fn rest_of(s: JsVal, start: Int, size: Int) -> JsVal {
  js_string.byte_slice(s, start, size - start)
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

type Split {
  Split(splitter: JsVal, h: Handle, s: JsVal, unicode: Bool, lim: Int)
}

// `p` and `q` are indexes, as lastIndex is
fn symbol_split_loop(
  st: Agent,
  split: Split,
  size: Int,
  p: Int,
  q: Int,
  acc: List(JsVal),
  count: Int,
) -> #(JsVal, Agent) {
  let Split(splitter:, h:, s:, unicode:, lim:) = split
  let next_index = fn(st) {
    symbol_split_loop(st, split, size, p, advanced(s, q, unicode), acc, count)
  }
  use <- bool.lazy_guard(q >= size, fn() {
    let last = js_string.substring(s, p, size - p)
    realm_ops.new_array(st, list.reverse([last, ..acc]))
  })
  let st = set_last_index(st, h, mk_int(q))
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
    False -> symbol_split_loop(st, split, size, e, e, acc, count)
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
      let #(cap, st) = rt_obj.get_prop(st, z, Index(i))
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
  case plain {
    Plain(compiled:, last_index:) ->
      match_all_known(st, h, compiled, last_index, s)
    NotPlain -> {
      let #(flags, st) = read_flags(st, this)
      let #(matcher, st) = rt_call.construct(st, c, [this, mk_string(flags)], c)
      let #(li_v, st) = rt_val.get_named(st, this, names.last_index, None)
      let #(last_index, st) = rt_val.to_length(st, li_v)
      let #(step, st) =
        by_exec(
          st,
          matcher,
          last_index,
          has_flag(flags, "g"),
          is_unicode(flags),
        )
      string_iterator(st, s, step)
    }
  }
}

// called by name from arc_rt_regexp_ffi. It runs no code and doesn't throw
pub fn match_all_known(
  st: Agent,
  h: Handle,
  compiled: CompiledRegExp,
  last_index: Int,
  s: JsVal,
) -> #(JsVal, Agent) {
  let #(matcher, st) = regexp.copy(st, h)
  let global = is_global(compiled)
  case global && last_index <= js_string.length(s) {
    True -> {
      let offset = js_string.byte_offset(s, last_index)
      string_iterator(st, s, MatchFrom(offset:, matcher:, ahead: []))
    }
    False -> {
      let #(step, st) = by_copy(st, matcher, last_index, global)
      string_iterator(st, s, step)
    }
  }
}

fn string_iterator(
  st: Agent,
  subject: JsVal,
  step: MatchAllStep,
) -> #(JsVal, Agent) {
  let #(h, st) =
    rt_store.cell_new(
      st,
      plain_object(
        RegExpStringIterator(subject:, step:),
        Some(st.realm.regexp_string_iter_proto),
        prop_map.new(),
      ),
    )
  #(mk_object(h), st)
}

/// `plain`, for a method that the spec has work on a copy made by the
/// constructor `c`. NotPlain if anybody could tell that there is no copy
fn plain_to_copy(st: Agent, h: Handle, c: JsVal) -> #(Plain, Agent) {
  // asking whether a regexp is one, as the constructor does, reads Symbol.match
  let #(usual, st) = regexp.usual_symbols(st)
  case usual && is_handle(c, st.realm.regexp.constructor) {
    True -> regexp.plain(st, h, ItselfAndPrototype)
    False -> #(NotPlain, st)
  }
}

fn by_exec(
  st: Agent,
  matcher: Handle,
  last_index: Int,
  global: Bool,
  unicode: Bool,
) -> #(MatchAllStep, Agent) {
  let st = set_last_index(st, matcher, mk_int(last_index))
  #(MatchByExec(matcher:, global:, unicode:), st)
}

/// the same with a copy of a plain regexp that isn't in the heap yet
fn by_copy(
  st: Agent,
  copy: Cell,
  last_index: Int,
  global: Bool,
) -> #(MatchAllStep, Agent) {
  let unicode = case copy {
    SObject(kind: RegExpObj(flags:, ..), ..) -> is_unicode(flags)
    _ -> False
  }
  let #(matcher, st) = rt_store.cell_new(st, copy)
  by_exec(st, matcher, last_index, global, unicode)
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
    None, SObject(kind: RegExpStringIterator(subject:, step:), ..) ->
      case step {
        MatchesDone -> iter_result(st, mk_undefined(), done: True)
        MatchByExec(matcher:, global:, unicode:) ->
          step_by_exec(st, h, matcher, subject, global, unicode)
        MatchFrom(offset:, matcher:, ahead: _) -> {
          // an empty match at the end leaves it one past that
          let last_index = case offset > js_string.byte_size(subject) {
            True -> js_string.length(subject) + 1
            False -> js_string.index_at(subject, offset)
          }
          let #(step, st) = by_copy(st, matcher, last_index, True)
          // it goes by that from now on
          string_iterator_next(set_step(st, h, step), this)
        }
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
  unicode: Bool,
) -> #(JsVal, Agent) {
  let #(found, st) = regexp.exec_abstract(st, mk_object(matcher), subject)
  case classify(found), global {
    KNull, _ ->
      set_step(st, h, MatchesDone)
      |> iter_result(mk_undefined(), done: True)
    _, False -> set_step(st, h, MatchesDone) |> iter_result(found, done: False)
    _, True -> {
      let #(m_v, st) = rt_obj.get_prop(st, found, Index(0))
      let #(match_text, st) = rt_val.to_js_string(st, m_v)
      let st = advance_if_empty(st, matcher, match_text, subject, unicode)
      iter_result(st, found, done: False)
    }
  }
}

fn set_step(st: Agent, h: Handle, step: MatchAllStep) -> Agent {
  use cell <- rt_store.cell_update(st, h)
  case cell {
    SObject(kind: RegExpStringIterator(subject:, ..), ..) ->
      SObject(..cell, kind: RegExpStringIterator(subject:, step:))
    _ -> cell
  }
}

type Stepped {
  Advanced(done: Bool, value: JsVal, agent: Agent)
  IterMiss
}

@external(erlang, "arc_rt_regexp_ffi", "next_match")
fn next_match(st: Agent, id: Int, cell: Cell) -> Stepped

/// the next match of a matchAll iterator, or a None in the Some when there are
/// no more. None if finding it could run somebody's code. Called by name from
/// iter_protocol, which this module depends on
pub fn unwatched_step(
  st: Agent,
  h: Handle,
  cell: Cell,
) -> Option(#(Option(JsVal), Agent)) {
  case next_match(st, handle_id(h), cell) {
    Advanced(done: True, agent:, ..) -> Some(#(None, agent))
    Advanced(done: False, value:, agent:) -> Some(#(Some(value), agent))
    IterMiss -> None
  }
}

fn iter_result(st: Agent, v: JsVal, done done: Bool) -> #(JsVal, Agent) {
  let #(h, st) = rt_async.alloc_iter_result(st, v, done)
  #(mk_object(h), st)
}
