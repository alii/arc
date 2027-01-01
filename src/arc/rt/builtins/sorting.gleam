//// stable sorts of plain lists

import arc/rt/call as rt_call
import arc/rt/elements
import arc/rt/gc as rt_gc
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type JsVal, JFloat, JInt, JNan, JNegInf, JPosInf, KHandle,
  SClosure, classify, mk_undefined,
}
import arc/rt/val as rt_val
import gleam/bool
import gleam/list
import gleam/option.{None}
import gleam/pair

pub fn by_comparator(
  st: Agent,
  items: List(JsVal),
  comparefn: JsVal,
) -> #(List(JsVal), Agent) {
  use <- bool.guard(items == [], #([], st))
  let uncalled = case classify(comparefn) {
    KHandle(h) ->
      case rt_store.callee_get(st, h) {
        SClosure(..) as comparator -> st.store.ops.sorted(st, comparator, items)
        _ -> None
      }
    _ -> None
  }
  use <- option.lazy_unwrap(option.map(uncalled, pair.new(_, st)))
  by_calls(st, items, comparefn)
}

/// of at least one item. Called by name from arc_interp_each_ffi too
pub fn by_calls(
  st: Agent,
  items: List(JsVal),
  comparefn: JsVal,
) -> #(List(JsVal), Agent) {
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
  compare: elements.Callback,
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
      // all that is being sorted was there before the watch began
      let #(watch, st) = rt_gc.between_calls(st, watch, held: [], count: 0)
      #(merged, rest, watch, st)
    }
  }
}

fn merge(
  st: Agent,
  left: List(JsVal),
  right: List(JsVal),
  ascending: Bool,
  compare: elements.Callback,
  acc: List(JsVal),
) -> #(List(JsVal), Agent) {
  case left, right {
    [], _ -> #(reverse_onto(right, acc), st)
    _, [] -> #(reverse_onto(left, acc), st)
    [l, ..ls], [r, ..rs] -> {
      // the later item goes first, as in other engines. A comparator that never
      // gives 0, such as (a, b) => a < b ? -1 : 1, then keeps equal items in order
      let #(res, st) = compare(st, [r, l])
      let #(in_order, st) = is_in_order(st, res)
      case in_order == ascending {
        True -> merge(st, ls, right, ascending, compare, [l, ..acc])
        False -> merge(st, left, rs, ascending, compare, [r, ..acc])
      }
    }
  }
}

/// what a comparator gave for the later of two items and the earlier one
pub fn is_in_order(st: Agent, res: JsVal) -> #(Bool, Agent) {
  let #(num, st) = rt_val.to_number(st, res)
  let in_order = case num {
    JInt(n) -> n >= 0
    JFloat(f) -> f >=. 0.0
    JPosInf | JNan -> True
    JNegInf -> False
  }
  #(in_order, st)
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

@external(erlang, "arc_rt_sorting_ffi", "by_text")
pub fn by_text(pairs: List(#(String, JsVal))) -> List(JsVal)
