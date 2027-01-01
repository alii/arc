//// Going through a built-in iterable all at once, when nobody could tell

import arc/bytecode/key.{type PropertyKey}
import arc/rt/types.{type Agent, type Handle, type JsVal, type NativeToken}
import gleam/option.{type Option}

pub type Iterated(a) {
  Plain(values: List(a), st: Agent)
  // through its iterator then, as if nothing had been tried
  Observable
}

@external(erlang, "arc_rt_iteration_ffi", "values")
pub fn values(st: Agent, iterable: JsVal) -> Iterated(JsVal)

// plain only if every value is an array that starts with a key and a value
@external(erlang, "arc_rt_iteration_ffi", "entries")
pub fn entries(st: Agent, iterable: JsVal) -> Iterated(#(JsVal, JsVal))

/// the object's own property, if that is still the function the engine made
@external(erlang, "arc_rt_iteration_ffi", "engine_method")
pub fn engine_method(
  st: Agent,
  object: Handle,
  key: PropertyKey,
  token: NativeToken,
) -> Option(JsVal)

/// what to do with all of them, or else otherwise
pub fn when_observable(
  iterated: Iterated(a),
  then: fn(Agent, List(a)) -> b,
  otherwise: fn() -> b,
) -> b {
  case iterated {
    Plain(values:, st:) -> then(st, values)
    Observable -> otherwise()
  }
}
