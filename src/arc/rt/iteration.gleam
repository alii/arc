//// Going through a built-in iterable all at once, when nobody could tell

import arc/bytecode/key.{type PropertyKey}
import arc/rt/types.{
  type Agent, type Handle, type JsElements, type JsVal, type NativeToken,
  type TypedArrayKind,
}
import gleam/option.{type Option}

pub type Iterated(a) {
  Plain(values: List(a), st: Agent)
  // through its iterator then, as if nothing had been tried
  Observable
}

@external(erlang, "arc_rt_iteration_ffi", "values")
pub fn values(st: Agent, iterable: JsVal) -> Iterated(JsVal)

/// where all that iterating gives already is
pub type Held {
  /// one of them may be missing, and then iterating can be observed after all
  HeldElements(elements: JsElements, length: Int)
  HeldBytes(kind: TypedArrayKind, bytes: BitArray)
}

/// for an array or a typed array
@external(erlang, "arc_rt_iteration_ffi", "held")
pub fn held(st: Agent, iterable: JsVal) -> Option(#(Held, Agent))

// plain only if every value is an array that starts with a key and a value
@external(erlang, "arc_rt_iteration_ffi", "entries")
pub fn entries(st: Agent, iterable: JsVal) -> Iterated(#(JsVal, JsVal))

/// what the object has or inherits as key, if that is still the function the engine made
/// and finding it runs no code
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

pub type IterPlan {
  Advanced(done: Bool, value: JsVal, st: Agent)
  // an entry that still needs its pair array
  PairAdvanced(key: JsVal, value: JsVal, st: Agent)
  ResumeGenerator(gen_h: Handle)
  // what map, filter and the like return, which iter_protocol.helper_step steps
  StepHelper(helper_h: Handle)
  IterMiss
}

/// what the next step of the record's iterator is, or what makes it. IterMiss unless the
/// iterator is the engine's own and the step observes nothing
@external(erlang, "arc_rt_lang_ffi", "iter_step")
pub fn iter_step(st: Agent, rec: JsVal) -> IterPlan

pub type PlainResult {
  PlainValue(JsVal)
  PlainDone
  ResultMiss
}

/// what a next method returned. ResultMiss unless it's as plain as `{ done, value }`
@external(erlang, "arc_rt_lang_ffi", "plain_result")
pub fn plain_result(st: Agent, result: JsVal) -> PlainResult
