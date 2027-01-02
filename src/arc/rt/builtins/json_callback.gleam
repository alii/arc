//// the function that JSON.parse or JSON.stringify is given

import arc/rt/call as rt_call
import arc/rt/realm as rt_realm
import arc/rt/types.{
  type Agent, type Handle, type JsVal, mk_object, mk_undefined,
}

pub type Call =
  fn(Agent, List(JsVal)) -> #(JsVal, Agent)

pub type Callback {
  Callback(
    // the calls with this object as `this`
    on: fn(Agent, Handle) -> Call,
    // how many of its arguments it can see
    arguments: Int,
  )
}

/// `caller` is the realm that JSON's own function was called from
pub fn new(st: Agent, f: JsVal, caller: Handle) -> #(Callback, Agent) {
  let #(view, st) = rt_call.settle(st, f)
  let on = case caller == st.realm.id, view.this {
    True, True -> fn(st, holder) {
      rt_call.prepare_call(st, f, mk_object(holder))
    }
    True, False -> {
      let call = rt_call.prepare_call(st, f, mk_undefined())
      fn(_, _) { call }
    }
    False, _ -> fn(_, holder) {
      fn(st, args) { call_from(st, caller, f, mk_object(holder), args) }
    }
  }
  #(Callback(on:, arguments: view.arguments), st)
}

pub fn call_from(
  st: Agent,
  caller: Handle,
  f: JsVal,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  use st <- rt_realm.with_realm(st, caller)
  rt_call.call(st, f, this, args)
}
