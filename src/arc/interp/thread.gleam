// threaded code: a function's ops as closures that call one another, built
// the first time it runs

import arc/interp/state.{type Outcome, type State, type VmError}
import arc/rt/bytecode.{type FuncTemplate, FuncTemplate}
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Cell, type GenTaken, type Handle, type JsVal, type Resume,
  BytecodeFn, SObject, StoreMeta,
}
import gleam/dict
import gleam/option.{type Option}
import gleam/result

/// runs from state.pc until the outermost frame finishes or parks
@external(erlang, "arc_interp_thread_ffi", "enter")
pub fn enter(state: State) -> Result(#(Outcome, State), VmError)

/// ends the step of the generator whose body parked as `state`, and goes on with
/// what took it if that is of this run
@external(erlang, "arc_interp_thread_ffi", "yielded")
pub fn yielded(state: State, value: JsVal) -> Result(#(Outcome, State), VmError)

/// the same for a yield* that hands on the result of another iterator
@external(erlang, "arc_interp_thread_ffi", "handed_on")
pub fn handed_on(
  state: State,
  result: JsVal,
) -> Result(#(Outcome, State), VmError)

/// the same for a body that returned
@external(erlang, "arc_interp_thread_calls_ffi", "returned")
pub fn returned(
  state: State,
  value: JsVal,
) -> Result(#(Outcome, State), VmError)

/// what the frame of a call keeps of its arguments: all of them, unless it is
/// known that the function never asks for them
@external(erlang, "arc_interp_thread_ffi", "kept_arguments")
pub fn kept_arguments(template: FuncTemplate, args: List(JsVal)) -> List(JsVal)

@external(erlang, "arc_interp_thread_ffi", "build")
fn build(agent: Agent, template: FuncTemplate) -> #(FuncTemplate, Agent)

/// JsOps.call_bytecode
@external(erlang, "arc_interp_thread_calls_ffi", "call_bytecode")
pub fn call_bytecode(
  agent: Agent,
  fn_h: Handle,
  cell: Cell,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent)

/// JsOps.prepare_call
@external(erlang, "arc_interp_thread_calls_ffi", "prepare_call")
pub fn prepare_call(
  agent: Agent,
  fn_h: Handle,
  closure: Cell,
  this: JsVal,
) -> fn(Agent, List(JsVal)) -> #(JsVal, Agent)

/// JsOps.sorted
@external(erlang, "arc_interp_sort_ffi", "sorted")
pub fn sorted(
  agent: Agent,
  comparator: Cell,
  items: List(JsVal),
) -> Option(List(JsVal))

/// JsOps.resume_async
@external(erlang, "arc_interp_thread_ffi", "resume_async")
pub fn resume_async(
  agent: Agent,
  context: Handle,
  resume: Resume,
  promise: Handle,
  value: JsVal,
) -> Option(Agent)

/// JsOps.resume_asyncgen
@external(erlang, "arc_interp_thread_ffi", "resume_asyncgen")
pub fn resume_asyncgen(
  agent: Agent,
  generator: Handle,
  resume: Resume,
  value: JsVal,
) -> Option(Agent)

/// JsOps.take_from_generator
@external(erlang, "arc_interp_thread_ffi", "take_from_generator")
pub fn take_from_generator(
  agent: Agent,
  generator: Handle,
  resume: Resume,
  sent: JsVal,
  onto values: List(JsVal),
  count count: Int,
  up_to most: Int,
  until id: Int,
) -> Option(#(GenTaken, Agent))

/// JsOps.resume_turns
@external(erlang, "arc_interp_thread_ffi", "resume_turns")
pub fn resume_turns(agent: Agent) -> Agent

/// the template of the function at `fn_h`, ready to run. From the second call of
/// its code on, the function keeps it
pub fn for_call(
  agent: Agent,
  fn_h: Handle,
  template: FuncTemplate,
) -> #(FuncTemplate, Agent) {
  case bytecode.is_threaded(template) {
    True -> #(template, agent)
    False -> {
      let #(threaded, runs, agent) = threaded(agent, template)
      case runs {
        Once -> #(threaded, agent)
        Again -> #(threaded, keep(agent, fn_h, threaded))
      }
    }
  }
}

/// has the function keep the code from now on, whether or not it ran before
pub fn settle(
  agent: Agent,
  fn_h: Handle,
  template: FuncTemplate,
) -> #(FuncTemplate, Agent) {
  let #(threaded, runs, agent) = threaded(agent, template)
  let agent = case runs {
    Once -> remember(agent, threaded)
    Again -> agent
  }
  #(threaded, keep(agent, fn_h, threaded))
}

/// for what settle gave
pub fn call_view(threaded: FuncTemplate) -> bytecode.CallView {
  bytecode.call_view(threaded, reaches_all: reads_arguments(threaded))
}

@external(erlang, "arc_interp_thread_ffi", "reads_arguments")
fn reads_arguments(threaded: FuncTemplate) -> Bool

fn keep(agent: Agent, fn_h: Handle, threaded: FuncTemplate) -> Agent {
  use cell <- rt_store.cell_update(agent, fn_h)
  case cell {
    SObject(kind: BytecodeFn(..) as kind, ..) ->
      SObject(..cell, kind: BytecodeFn(..kind, template: threaded))
    _ -> cell
  }
}

/// much of what a program runs, such as the body of a module, runs just once.
/// Its code is several times the size of its ops, so nothing holds on to code
/// for longer than to the next gc until it runs again
pub type Runs {
  Once
  Again
}

/// the template ready to run, built now unless it is still there
pub fn threaded(
  agent: Agent,
  template: FuncTemplate,
) -> #(FuncTemplate, Runs, Agent) {
  let meta = agent.store.meta
  let id = template.id
  case dict.get(meta.threaded, id), dict.get(meta.threaded_before, id) {
    Ok(threaded), _ -> #(named_as(threaded, template), Again, agent)
    Error(Nil), Ok(threaded) -> #(
      named_as(threaded, template),
      Again,
      remember(agent, threaded),
    )
    Error(Nil), Error(Nil) ->
      case dict.get(meta.ran_once, id), ran(agent, template) {
        Ok(threaded), _ -> #(
          named_as(threaded, template),
          Again,
          remember(agent, threaded),
        )
        Error(Nil), True -> {
          let #(template, agent) = with_id(agent, template)
          let #(threaded, agent) = build(agent, template)
          #(threaded, Again, remember(agent, threaded))
        }
        Error(Nil), False -> {
          let #(threaded, agent) = build(agent, template)
          #(threaded, Once, remember_once(agent, threaded))
        }
      }
  }
}

/// whether its code has run before, or there is no telling
@external(erlang, "arc_interp_thread_ffi", "ran")
fn ran(agent: Agent, template: FuncTemplate) -> Bool

/// the template as it has been threaded lately, or else as it came
pub fn known(agent: Agent, template: FuncTemplate) -> FuncTemplate {
  dict.get(agent.store.meta.threaded, template.id)
  |> result.map(named_as(_, template))
  |> result.unwrap(template)
}

// a name given at run time is on a closure's own copy
fn named_as(threaded: FuncTemplate, template: FuncTemplate) -> FuncTemplate {
  case threaded.name == template.name {
    True -> threaded
    False -> FuncTemplate(..threaded, name: template.name)
  }
}

fn remember(agent: Agent, threaded: FuncTemplate) -> Agent {
  let meta = agent.store.meta
  rt_store.with_meta(
    agent,
    StoreMeta(
      ..meta,
      threaded: dict.insert(meta.threaded, threaded.id, threaded),
      ran_once: dict.delete(meta.ran_once, threaded.id),
    ),
  )
}

fn remember_once(agent: Agent, threaded: FuncTemplate) -> Agent {
  let meta = agent.store.meta
  let ran_once = dict.insert(meta.ran_once, threaded.id, threaded)
  rt_store.with_meta(agent, StoreMeta(..meta, ran_once:))
}

/// the template under an id its threaded form can be remembered by
pub fn with_id(agent: Agent, template: FuncTemplate) -> #(FuncTemplate, Agent) {
  case template.id {
    0 -> {
      let meta = agent.store.meta
      let id = meta.next_template_id
      #(
        FuncTemplate(..template, id:),
        rt_store.with_meta(agent, StoreMeta(..meta, next_template_id: id + 1)),
      )
    }
    _ -> #(template, agent)
  }
}
