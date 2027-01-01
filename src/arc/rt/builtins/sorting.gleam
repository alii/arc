//// stable sorts of plain lists

import arc/rt/call as rt_call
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
  let #(sorted, _rest, st) =
    take_sorted(st, items, list.length(items), True, compare)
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
) -> #(List(JsVal), List(JsVal), Agent) {
  case items {
    [item, ..rest] if count == 1 -> #([item], rest, st)
    _ -> {
      let half = count / 2
      let #(left, rest, st) = take_sorted(st, items, half, !ascending, compare)
      let #(right, rest, st) =
        take_sorted(st, rest, count - half, !ascending, compare)
      let #(merged, st) = merge(st, left, right, !ascending, compare, [])
      #(merged, rest, st)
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

/// strings in the order of their text, none when something else is among them
@external(erlang, "arc_rt_sorting_ffi", "strings")
pub fn strings(items: List(JsVal)) -> Option(List(JsVal))

/// finite numbers by size, none when -0 or something else is among them
@external(erlang, "arc_rt_sorting_ffi", "numbers")
pub fn numbers(items: List(JsVal)) -> Option(List(JsVal))

@external(erlang, "arc_rt_sorting_ffi", "by_text")
pub fn by_text(pairs: List(#(String, JsVal))) -> List(JsVal)
