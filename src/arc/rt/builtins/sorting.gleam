//// stable sorts of plain lists

import arc/rt/call as rt_call
import arc/rt/gc as rt_gc
import arc/rt/types.{
  type Agent, type JsVal, JFloat, JInt, JNan, JNegInf, JPosInf, mk_undefined,
}
import arc/rt/val as rt_val
import gleam/bool
import gleam/list
import gleam/option.{type Option}

pub fn by_comparator(
  st: Agent,
  items: List(JsVal),
  comparefn: JsVal,
) -> #(List(JsVal), Agent) {
  use <- bool.guard(items == [], #([], st))
  let compare = rt_call.prepare_call(st, comparefn, mk_undefined())
  let #(sorted, _rest, _watch, st) =
    take_sorted(st, items, list.length(items), True, compare, rt_gc.watch(st))
  #(sorted, st)
}

// the first count items sorted, and the items after them. Merging turns the
// order around, so both halves come the other way around
fn take_sorted(
  st: Agent,
  items: List(JsVal),
  count: Int,
  ascending: Bool,
  compare: fn(Agent, List(JsVal)) -> #(JsVal, Agent),
  watch: rt_gc.Watch,
) -> #(List(JsVal), List(JsVal), rt_gc.Watch, Agent) {
  case items {
    [item, ..rest] if count == 1 -> #([item], rest, watch, st)
    _ -> {
      let half = count / 2
      let #(left, rest, watch, st) =
        take_sorted(st, items, half, !ascending, compare, watch)
      let #(right, rest, watch, st) =
        take_sorted(st, rest, count - half, !ascending, compare, watch)
      let #(merged, st) = merge(st, left, right, !ascending, compare, [])
      let #(watch, st) = case rt_gc.is_watch_due(st, watch) {
        // all that is being sorted was there before the watch began
        True -> rt_gc.collect_watched(st, watch, [], 0)
        False -> #(watch, st)
      }
      #(merged, rest, watch, st)
    }
  }
}

fn merge(
  st: Agent,
  left: List(JsVal),
  right: List(JsVal),
  ascending: Bool,
  compare: fn(Agent, List(JsVal)) -> #(JsVal, Agent),
  acc: List(JsVal),
) -> #(List(JsVal), Agent) {
  case left, right {
    [], _ -> #(reverse_onto(right, acc), st)
    _, [] -> #(reverse_onto(left, acc), st)
    [l, ..ls], [r, ..rs] -> {
      let #(res, st) = compare(st, [l, r])
      let #(num, st) = rt_val.to_number(st, res)
      let in_order = case num {
        JInt(n) -> n <= 0
        JFloat(f) -> f <=. 0.0
        JNegInf | JNan -> True
        JPosInf -> False
      }
      case in_order == ascending {
        True -> merge(st, ls, right, ascending, compare, [l, ..acc])
        False -> merge(st, left, rs, ascending, compare, [r, ..acc])
      }
    }
  }
}

@external(erlang, "lists", "reverse")
fn reverse_onto(items: List(a), tail: List(a)) -> List(a)

pub type Plain {
  Sorted(List(JsVal))
  Unsorted(List(JsVal))
}

/// in the order of their text when all are strings or all are whole numbers
@external(erlang, "arc_rt_sorting_ffi", "plain")
pub fn plain(items: List(JsVal)) -> Plain

/// finite numbers by size, none when -0 or something else is among them
@external(erlang, "arc_rt_sorting_ffi", "numbers")
pub fn numbers(items: List(JsVal)) -> Option(List(JsVal))

@external(erlang, "arc_rt_sorting_ffi", "text_key")
pub fn text_key(st: Agent, value: JsVal) -> #(String, Agent)

@external(erlang, "arc_rt_sorting_ffi", "by_text")
pub fn by_text(pairs: List(#(String, JsVal))) -> List(JsVal)
