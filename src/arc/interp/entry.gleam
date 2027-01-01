import arc/bytecode/error_kind.{TypeError}
import arc/interp/call
import arc/interp/eval
import arc/interp/frames
import arc/interp/guard
import arc/interp/lazy
import arc/interp/resume
import arc/interp/state.{type State, State}
import arc/interp/thread
import arc/rt/bytecode.{type FuncTemplate}
import arc/rt/call.{type Completion} as rt_call
import arc/rt/limits
import arc/rt/realm as rt_realm
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type EvalKind, type Handle, type JsOps, type JsVal, type Step,
  type UnitOrigin, Agent, BytecodeFn, JsOps, KHandle, SObject, StepThrow, Store,
  classify, mk_undefined,
}
import arc/rt/val as rt_val
import gleam/bool
import gleam/option.{type Option, None}

pub fn link(agent: Agent) -> Agent {
  let store = agent.store
  Agent(..agent, store: Store(..store, ops: linked_ops(store.ops)))
}

fn linked_ops(ops: JsOps) -> JsOps {
  JsOps(
    ..ops,
    eval_hook: eval_source,
    call_bytecode:,
    prepare_call:,
    settle: lazy.settle,
    construct_bytecode:,
    resume_frame: resume.resume_frame,
    resume_async: thread.resume_async,
    resume_turns: thread.resume_turns,
  )
}

fn run(state: State) -> #(Result(JsVal, JsVal), Agent) {
  let m = frames.mark(state.agent)
  let state.Frame(func:, unit_id:, ..) = state.frame
  let agent = frames.push_frame_info(state.agent, func, unit_id)
  let body = fn(agent) {
    let #(res, state) = resume.complete(State(..state, agent:), "run")
    #(res, state.agent)
  }
  resume.backstopped(agent, m, body, Error)
}

fn to_completion(res: Result(JsVal, JsVal)) -> Completion(JsVal) {
  case res {
    Ok(v) -> rt_call.NormalCompletion(v)
    Error(e) -> rt_call.ThrowCompletion(e)
  }
}

pub fn run_script(
  agent: Agent,
  template: FuncTemplate,
) -> #(Completion(JsVal), Agent) {
  run_script_from(agent, template, None)
}

pub fn run_script_from(
  agent: Agent,
  template: FuncTemplate,
  origin: Option(UnitOrigin),
) -> #(Completion(JsVal), Agent) {
  use <- rt_store.with_room
  let #(res, agent) = run(eval.script_activation(agent, template, origin))
  #(to_completion(res), agent)
}

fn call_bytecode(
  agent: Agent,
  fn_h: Handle,
  kind: types.ObjKind,
  this: JsVal,
  args: List(JsVal),
) -> #(Result(JsVal, JsVal), Agent) {
  let assert BytecodeFn(
    template:,
    env:,
    home_object:,
    flags:,
    realm:,
    unit_id:,
    ..,
  ) = kind
    as "call_bytecode: not a BytecodeFn kind"
  case agent.call_depth >= limits.max_call_depth, realm == agent.realm.id {
    True, _ -> depth_exceeded(agent)
    False, True ->
      run_call(
        agent,
        fn_h,
        template,
        env,
        home_object,
        flags,
        unit_id,
        this,
        args,
      )
    False, False -> {
      use agent <- rt_realm.with_realm(agent, realm)
      run_call(
        agent,
        fn_h,
        template,
        env,
        home_object,
        flags,
        unit_id,
        this,
        args,
      )
    }
  }
}

fn prepare_call(
  agent: Agent,
  fn_h: Handle,
  kind: types.ObjKind,
  this: JsVal,
) -> fn(Agent, List(JsVal)) -> #(JsVal, Agent) {
  let assert BytecodeFn(template:, realm:, ..) = kind
    as "prepare_call: not a BytecodeFn kind"
  let general = fn(kind) {
    fn(agent, args) { raised(call_bytecode(agent, fn_h, kind, this, args)) }
  }
  let settled = bytecode.is_threaded(template) && !bytecode.is_stub(template)
  case
    realm == agent.realm.id
    && !template.is_generator
    && !template.is_async
    && !template.is_class_constructor
  {
    // its first call leaves the function with the code to run from then on
    True if !settled -> fn(agent, args) {
      let assert SObject(kind: BytecodeFn(template:, ..) as kind, ..) =
        rt_store.cell_get(agent, fn_h)
        as "prepare_call: the function's cell went away"
      case bytecode.is_threaded(template) && !bytecode.is_stub(template) {
        True -> thread.prepare(fn_h, kind, this, general(kind))(agent, args)
        False -> general(kind)(agent, args)
      }
    }
    True -> thread.prepare(fn_h, kind, this, general(kind))
    False -> general(kind)
  }
}

fn raised(outcome: #(Result(JsVal, JsVal), Agent)) -> #(JsVal, Agent) {
  case outcome {
    #(Ok(v), agent) -> #(v, agent)
    #(Error(e), agent) -> rt_store.throw(agent, e)
  }
}

fn depth_exceeded(agent: Agent) -> #(Result(JsVal, JsVal), Agent) {
  let #(e, agent) = state.stack_overflow_error(agent)
  #(Error(e), agent)
}

fn run_call(
  agent: Agent,
  fn_h: Handle,
  template: FuncTemplate,
  env: bytecode.EnvTuple,
  home_object: Option(Handle),
  flags: bytecode.FnFlags,
  unit_id: Int,
  this: JsVal,
  args: List(JsVal),
) -> #(Result(JsVal, JsVal), Agent) {
  let #(template, agent) = thread.for_call(agent, fn_h, template)
  let callee =
    call.root_callee(fn_h, template, env, home_object, flags, unit_id)
  case template.is_generator || template.is_async {
    False -> run_plain_call(agent, callee, this, args)
    True -> {
      let m = frames.mark(agent)
      case call.enter_root(agent, callee, this, args, mk_undefined()) {
        Error(#(thrown, agent)) -> #(Error(thrown), agent)
        Ok(state) -> {
          let agent = state.agent
          let body = fn(agent) {
            let #(res, state) =
              resume.start_coroutine_root(
                State(..state, agent:),
                call.root_coroutine(state, fn_h),
              )
            #(res, state.agent)
          }
          resume.backstopped(agent, m, body, Error)
        }
      }
    }
  }
}

fn run_plain_call(
  agent: Agent,
  callee: call.RootCallee,
  this: JsVal,
  args: List(JsVal),
) -> #(Result(JsVal, JsVal), Agent) {
  let frames = agent.frames
  let depth = agent.call_depth
  let gc_at = agent.gc_at
  case call.enter_root(agent, callee, this, args, mk_undefined()) {
    Error(#(thrown, agent)) -> #(Error(thrown), agent)
    Ok(state) ->
      case guard.guard1(resume.complete_call, state) {
        guard.Value(value:, agent:) -> #(
          value,
          frames.resettle(agent, frames, depth, gc_at),
        )
        guard.Thrown(agent:, thrown:) -> #(
          Error(thrown),
          frames.resettle(agent, frames, depth, gc_at),
        )
      }
  }
}

fn construct_bytecode(
  agent: Agent,
  fn_h: Handle,
  args: List(JsVal),
  new_target: JsVal,
) -> #(Handle, Agent) {
  use <- bool.lazy_guard(agent.call_depth >= limits.max_call_depth, fn() {
    let #(e, agent) = state.stack_overflow_error(agent)
    rt_store.throw(agent, e)
  })
  let #(completion, agent) = run_construct(agent, fn_h, args, new_target)
  let #(v, agent) = case completion {
    rt_call.NormalCompletion(v) -> #(v, agent)
    rt_call.ThrowCompletion(e) -> rt_store.throw(agent, e)
  }
  case classify(v) {
    KHandle(h) -> #(h, agent)
    _ -> {
      let #(e, agent) =
        rt_val.new_error(
          agent,
          TypeError,
          "internal error: constructor completed with a non-object",
        )
      rt_store.throw(agent, e)
    }
  }
}

fn run_construct(
  agent: Agent,
  callee_h: Handle,
  args: List(JsVal),
  new_target: JsVal,
) -> #(Completion(JsVal), Agent) {
  let assert SObject(
    kind: BytecodeFn(
      template:,
      env:,
      home_object:,
      flags:,
      realm:,
      unit_id:,
      ..,
    ),
    ..,
  ) = rt_store.cell_get(agent, callee_h)
    as "construct_bytecode: handle is not a BytecodeFn cell"
  let #(template, agent) = thread.for_call(agent, callee_h, template)
  let m = frames.mark(agent)
  case call.root_this(agent, template, new_target) {
    Error(#(thrown, agent)) -> #(
      rt_call.ThrowCompletion(thrown),
      frames.settle(agent, m),
    )
    Ok(#(this, kind, agent)) -> {
      let #(outcome, agent) = {
        use agent <- rt_realm.with_realm(agent, realm)
        let callee =
          call.root_callee(callee_h, template, env, home_object, flags, unit_id)
        case call.enter_root(agent, callee, this, args, new_target) {
          Error(#(thrown, agent)) -> #(
            ActivationSettled(rt_call.ThrowCompletion(thrown)),
            agent,
          )
          Ok(state) -> {
            let body = fn(agent) {
              let #(res, state) =
                resume.complete(State(..state, agent:), "run_bytecode")
              case res {
                Ok(v) -> #(ActivationReturned(v, state), state.agent)
                Error(e) -> #(
                  ActivationSettled(rt_call.ThrowCompletion(e)),
                  state.agent,
                )
              }
            }
            resume.backstopped(state.agent, m, body, escaped)
          }
        }
      }
      case outcome {
        ActivationSettled(c) -> #(c, agent)
        ActivationReturned(v, final) ->
          case call.finish_root(kind, v, State(..final, agent:)) {
            Ok(#(v, agent)) -> #(rt_call.NormalCompletion(v), agent)
            Error(#(e, agent)) -> #(rt_call.ThrowCompletion(e), agent)
          }
      }
    }
  }
}

type ActivationOutcome {
  ActivationSettled(Completion(JsVal))
  ActivationReturned(JsVal, State)
}

fn escaped(thrown: JsVal) -> ActivationOutcome {
  ActivationSettled(rt_call.ThrowCompletion(thrown))
}

fn eval_source(
  agent: Agent,
  source: String,
  kind: EvalKind,
) -> #(JsVal, Agent) {
  eval.hook(agent, source, kind, run)
}

pub fn run_turn(state: State) -> #(Step, Agent) {
  let m = frames.mark(state.agent)
  let state.Frame(func:, unit_id:, ..) = state.frame
  let agent = frames.push_frame_info(state.agent, func, unit_id)
  let turn = fn(agent) {
    resume.step_of(resume.executed(State(..state, agent:)))
  }
  resume.backstopped(agent, m, turn, StepThrow)
}
