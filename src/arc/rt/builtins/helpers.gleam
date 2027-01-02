// receiver and argument coercion with builtin error messages

import arc/bytecode/symbol
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Handle, type JsVal, type ObjKind, KHandle, KSym, SObject,
  classify, mk_undefined,
}
import arc/rt/val as rt_val
import gleam/dict
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}

pub fn list_at(lst: List(a), idx: Int) -> Option(a) {
  case idx, lst {
    0, [x, ..] -> Some(x)
    _, [_, ..rest] if idx > 0 -> list_at(rest, idx - 1)
    _, _ -> None
  }
}

pub fn arg_at(args: List(JsVal), idx: Int) -> JsVal {
  case args, idx {
    [v, ..], 0 -> v
    [_, ..rest], _ -> arg_at(rest, idx - 1)
    [], _ -> mk_undefined()
  }
}

pub fn first_arg_or_undefined(args: List(JsVal)) -> JsVal {
  case args {
    [v, ..] -> v
    [] -> mk_undefined()
  }
}

pub fn two_args_or_undefined(args: List(JsVal)) -> #(JsVal, JsVal) {
  case args {
    [a, b, ..] -> #(a, b)
    [a] -> #(a, mk_undefined())
    [] -> #(mk_undefined(), mk_undefined())
  }
}

pub fn three_args_or_undefined(args: List(JsVal)) -> #(JsVal, JsVal, JsVal) {
  case args {
    [a, b, c, ..] -> #(a, b, c)
    [a, b] -> #(a, b, mk_undefined())
    [a] -> #(a, mk_undefined(), mk_undefined())
    [] -> #(mk_undefined(), mk_undefined(), mk_undefined())
  }
}

// list.map that threads the agent, with results in input order
pub fn map_threaded(
  st: Agent,
  items: List(a),
  f: fn(Agent, a) -> #(b, Agent),
) -> #(List(b), Agent) {
  let #(rev, st) = {
    use #(acc, st), item <- list.fold(items, #([], st))
    let #(out, st) = f(st, item)
    #([out, ..acc], st)
  }
  #(list.reverse(rev), st)
}

pub fn guard(cond: Bool, or_else: fn() -> r, cont: fn(Nil) -> r) -> r {
  case cond {
    True -> cont(Nil)
    False -> or_else()
  }
}

pub fn some_or(opt: Option(a), or_else: fn() -> r, cont: fn(a) -> r) -> r {
  case opt {
    Some(v) -> cont(v)
    None -> or_else()
  }
}

pub fn brand_of(
  st: Agent,
  this: JsVal,
  extract: fn(ObjKind) -> Option(a),
) -> Option(#(a, Handle)) {
  case classify(this) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind:, ..) ->
          case extract(kind) {
            Some(v) -> Some(#(v, h))
            None -> None
          }
        _ -> None
      }
    _ -> None
  }
}

pub fn require_brand(
  st: Agent,
  this: JsVal,
  msg: fn() -> String,
  extract: fn(ObjKind) -> Option(a),
  cont: fn(a, Handle) -> #(JsVal, Agent),
) -> #(JsVal, Agent) {
  case brand_of(st, this, extract) {
    Some(#(v, h)) -> cont(v, h)
    None -> rt_val.throw_type_error(st, msg())
  }
}

pub fn require_callable(
  st: Agent,
  val: JsVal,
  msg: fn() -> String,
  cont: fn(JsVal) -> #(JsVal, Agent),
) -> #(JsVal, Agent) {
  case rt_val.is_callable(st, val) {
    True -> cont(val)
    False -> rt_val.throw_type_error(st, msg())
  }
}

pub fn can_be_held_weakly(v: JsVal) -> Bool {
  case classify(v) {
    KHandle(_) -> True
    KSym(id) -> !symbol.is_registered(id)
    _ -> False
  }
}

/// The groups that items fall in by their keys, in the order that each got its first.
/// `held` is the last item, its key, the one before it, its key and so on
pub fn grouped(
  held: List(JsVal),
  key_of: fn(JsVal) -> key,
) -> List(#(key, List(JsVal))) {
  grouped_loop(held, key_of, 0, dict.new())
  |> dict.to_list
  // what was seen last came first
  |> list.sort(fn(a, b) { int.compare(b.1.0, a.1.0) })
  |> list.map(fn(group) { #(group.0, group.1.1) })
}

fn grouped_loop(
  held: List(JsVal),
  key_of: fn(JsVal) -> key,
  seen: Int,
  groups: dict.Dict(key, #(Int, List(JsVal))),
) -> dict.Dict(key, #(Int, List(JsVal))) {
  case held {
    [item, key, ..rest] -> {
      let key = key_of(key)
      let members = case dict.get(groups, key) {
        Ok(#(_, members)) -> [item, ..members]
        Error(Nil) -> [item]
      }
      dict.insert(groups, key, #(seen, members))
      |> grouped_loop(rest, key_of, seen + 1, _)
    }
    _ -> groups
  }
}
