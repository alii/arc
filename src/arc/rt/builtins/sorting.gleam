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
  let compare =
    rt_call.try_prepare_element_call(st, comparefn, mk_undefined())
    |> option.lazy_unwrap(fn() {
      rt_call.prepare_call(st, comparefn, mk_undefined())
    })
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
      let #(merged, watch, st) =
        merge(st, left, right, !ascending, compare, [], watch)
      // all that is being sorted was there before the watch began
      let #(watch, st) = rt_gc.between_calls(st, watch, held: [], count: 0)
      #(merged, rest, watch, st)
    }
  }
}

// ends in both, the last one first
@external(erlang, "arc_rt_sorting_ffi", "merge")
fn merge(
  st: Agent,
  left: List(JsVal),
  right: List(JsVal),
  ascending: Bool,
  compare: elements.Callback,
  acc: List(JsVal),
  watch: rt_gc.Watch,
) -> #(List(JsVal), rt_gc.Watch, Agent)

/// what a comparator gave for the later of two items and the earlier one. Called by
/// name from arc_rt_sorting_ffi too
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

pub type Plain {
  Sorted(List(JsVal))
  Unsorted(List(JsVal))
}

/// in the order of their text when all are strings or all are whole numbers
@external(erlang, "arc_rt_sorting_ffi", "plain")
pub fn plain(items: List(JsVal)) -> Plain

@external(erlang, "arc_rt_sorting_ffi", "text_key")
pub fn text_key(st: Agent, value: JsVal) -> #(String, Agent)

@external(erlang, "arc_rt_sorting_ffi", "by_text")
pub fn by_text(pairs: List(#(String, JsVal))) -> List(JsVal)
