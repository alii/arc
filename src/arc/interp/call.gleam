// flat bytecode calls; other callees nest via rt/call

import arc/bytecode/error_kind.{ReferenceError, TypeError}
import arc/bytecode/lexical
import arc/bytecode/opcode
import arc/internal/tuple_array.{type TupleArray}
import arc/interp/guard
import arc/interp/kernel
import arc/interp/state.{
  type Expects, type ReturnTo, type State, type StepExit, AnyValue, Direct,
  Frame, Instance, LoopValue, Outermost, Resumption, SavedAllRegs, SavedCont,
  SavedFrame, SavedRegs, SavedThread, State, StepOf, Threw,
}
import arc/interp/thread
import arc/rt/abstract_ops as rt_abstract_ops
import arc/rt/async as rt_async
import arc/rt/builtins as rt_builtins
import arc/rt/bytecode.{type EnvTuple, type FnFlags, type FuncTemplate}
import arc/rt/call as rt_call
import arc/rt/elements
import arc/rt/inspect as rt_inspect
import arc/rt/limits
import arc/rt/obj as rt_obj
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Cell, type Handle, type JsVal, type NativeToken, Agent,
  ArgumentsObj, ArrayObj, BoundFn, BytecodeFn, CompiledFn, FunctionApply,
  FunctionCall, FunctionN, KHandle, KNull, KTdz, KUndef, NativeFn, ProxyObj,
  ReflectApply, ReflectN, SBox, SObject, classify, mk_object, mk_tdz,
  mk_undefined,
}
import arc/rt/val as rt_val
import gleam/bool
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result

// frames above agent.call_depth were never pushed
fn leave_frame(agent: Agent, depth: Int) -> Agent {
  case agent.call_depth == depth {
    False -> agent
    True -> {
      let frames = case agent.frames {
        [_, ..rest] -> rest
        [] -> []
      }
      Agent(..agent, call_depth: depth - 1, frames:)
    }
  }
}

pub type CoroutineCall {
  CoroutineCall(
    template: FuncTemplate,
    unit_id: Int,
    locals: TupleArray(JsVal),
    args: List(JsVal),
    rest_stack: List(JsVal),
  )
}

// resume imports this module, so it is called by name
@external(erlang, "arc@interp@resume", "start_coroutine")
fn start_coroutine(state: State, call: CoroutineCall) -> Result(State, StepExit)

// §10.2.1.2 bind this, then lay out locals
fn setup_frame(
  agent: Agent,
  env: EnvTuple,
  callee: JsVal,
  home: JsVal,
  template: FuncTemplate,
  flags: FnFlags,
  args: List(JsVal),
  this_arg: JsVal,
  new_target: JsVal,
) -> #(TupleArray(JsVal), Agent) {
  let #(this_val, agent) = case template.is_arrow || flags.is_strict {
    True -> #(this_arg, agent)
    False ->
      case kernel.is(this_arg, kernel.Undefined) {
        True -> #(kernel.object_val([agent.realm.global_object]), agent)
        False -> {
          let coerced = kernel.sloppy_this(this_arg, agent.realm.global_object)
          case kernel.is(coerced, kernel.Miss) {
            False -> #(coerced, agent)
            True -> rt_call.callee_this(agent, flags, this_arg)
          }
        }
      }
  }
  #(
    kernel.frame_locals(
      env,
      template.lexical,
      this_val,
      callee,
      home,
      new_target,
      args,
      template.arity,
      template.local_count,
    ),
    agent,
  )
}

fn home_value(home_object: Option(Handle)) -> JsVal {
  case home_object {
    Some(h) -> kernel.object_val([h])
    None -> kernel.literal([kernel.Undefined])
  }
}

fn class_constructor_call_error(
  agent: Agent,
  template: FuncTemplate,
) -> #(JsVal, Agent) {
  rt_val.new_error(
    agent,
    TypeError,
    "Class constructor "
      <> option.unwrap(template.name, "")
      <> " cannot be invoked without 'new'",
  )
}

// a generator has the function there until it is made, for its prototype
fn first_stack(template: FuncTemplate, callee: JsVal) -> List(JsVal) {
  case template.is_generator {
    True -> [callee]
    False -> []
  }
}

// §10.2.1 flat entry: park caller, switch to callee
fn call_function(
  state: State,
  fn_h: Handle,
  template: FuncTemplate,
  unit_id: Int,
  env: EnvTuple,
  home_object: Option(Handle),
  flags: FnFlags,
  args: List(JsVal),
  rest_stack: List(JsVal),
  this_arg: JsVal,
  expects: Expects,
  new_target: JsVal,
) -> Result(State, StepExit) {
  call_function_then(
    state,
    fn_h,
    template,
    unit_id,
    env,
    home_object,
    flags,
    args,
    rest_stack,
    this_arg,
    expects,
    new_target,
    None,
  )
}

// cont, when given, finishes the calling op with the callee's result
pub fn call_function_then(
  state: State,
  fn_h: Handle,
  template: FuncTemplate,
  unit_id: Int,
  env: EnvTuple,
  home_object: Option(Handle),
  flags: FnFlags,
  args: List(JsVal),
  rest_stack: List(JsVal),
  this_arg: JsVal,
  expects: Expects,
  new_target: JsVal,
  cont: Option(fn(JsVal, State) -> Result(State, StepExit)),
) -> Result(State, StepExit) {
  case
    template.is_class_constructor && kernel.is(new_target, kernel.Undefined)
  {
    True -> {
      let #(err, agent) = class_constructor_call_error(state.agent, template)
      Error(Threw(err, State(..state, agent:, stack: rest_stack)))
    }
    False -> {
      let home = home_value(home_object)
      let #(template, agent) = thread.for_call(state.agent, fn_h, template)
      let #(locals, agent) =
        setup_frame(
          agent,
          env,
          kernel.object_val([fn_h]),
          home,
          template,
          flags,
          args,
          this_arg,
          new_target,
        )
      // a generator's first run ends at the yield before its body
      case template.is_async && !template.is_generator {
        True ->
          start_coroutine(
            State(..state, agent:),
            CoroutineCall(template:, unit_id:, locals:, args:, rest_stack:),
          )
        False -> {
          let depth = state.frame.depth
          case depth >= limits.max_call_depth {
            True ->
              state.throw_stack_overflow(
                State(..state, agent:, stack: rest_stack),
              )
            False -> {
              let saved = case cont {
                None ->
                  SavedFrame(
                    caller: state.frame,
                    pc: state.pc + 1,
                    stack: rest_stack,
                    locals: state.locals,
                    expects:,
                  )
                Some(cont) ->
                  SavedCont(
                    caller: state.frame,
                    pc: state.pc + 1,
                    stack: rest_stack,
                    locals: state.locals,
                    expects: AnyValue,
                    cont:,
                    resume: None,
                  )
              }
              Ok(State(
                agent:,
                stack: first_stack(template, kernel.object_val([fn_h])),
                locals:,
                pc: 1,
                frame: Frame(
                  func: template,
                  unit_id:,
                  return_to: saved,
                  began: state.frame.began,
                  depth: depth + 1,
                  try_stack: [],
                  call_args: args,
                  eval_env: None,
                  realm: state.frame.realm,
                ),
              ))
            }
          }
        }
      }
    }
  }
}

// §15.10 isintailposition, for the ops that do nothing but call
fn at_tail_call(state: State) -> Bool {
  let func = state.frame.func
  func.is_strict
  && !func.is_derived_constructor
  && case
    tuple_array.element(state.pc, func.bytecode),
    tuple_array.element(state.pc + 1, func.bytecode)
  {
    opcode.CallEval(..), opcode.Return
    | opcode.CallApply, opcode.Return
    | opcode.CallMethodApply, opcode.Return
    | opcode.ApplyArguments(..), opcode.Return
    -> True
    _, _ -> False
  }
}

fn gives_up_frame(state: State, callee: FuncTemplate) -> Bool {
  case state.frame.try_stack, state.frame.return_to {
    [], SavedFrame(expects: AnyValue, ..)
    | [], SavedThread(expects: AnyValue, ..)
    | [], SavedRegs(expects: AnyValue, ..)
    | [], SavedAllRegs(expects: AnyValue, ..)
    -> callee.is_generator || !callee.is_async
    _, _ -> False
  }
}

// §15.10.3 drop the just-parked caller frame
fn elide_tail_frame(new_state: State) -> State {
  case new_state.frame.return_to {
    SavedFrame(caller:, ..) ->
      State(
        ..new_state,
        frame: Frame(
          ..new_state.frame,
          return_to: caller.return_to,
          depth: caller.depth,
        ),
        agent: leave_frame(new_state.agent, caller.depth),
      )
    _ -> new_state
  }
}

pub fn call(
  state: State,
  callee: JsVal,
  this: JsVal,
  args: List(JsVal),
  rest_stack: List(JsVal),
) -> Result(State, StepExit) {
  call_from(state, callee, this, args, rest_stack, at_tail_call(state))
}

// called by name from threaded code, which knows what is in tail position
pub fn call_from(
  state: State,
  callee: JsVal,
  this: JsVal,
  args: List(JsVal),
  rest_stack: List(JsVal),
  in_tail: Bool,
) -> Result(State, StepExit) {
  let cell = kernel.cell_of(state.agent, callee)
  case kernel.is(cell, kernel.Miss) {
    False ->
      call_cell(
        state,
        kernel.to_handle_unchecked([callee]),
        cell,
        this,
        args,
        rest_stack,
        in_tail,
      )
    True ->
      case classify(callee) {
        // dangling handle: cell_get names the use-after-free
        KHandle(h) ->
          call_cell(
            state,
            h,
            rt_store.cell_get(state.agent, h),
            this,
            args,
            rest_stack,
            in_tail,
          )
        _ -> not_a_function(state, callee)
      }
  }
}

fn call_cell(
  state: State,
  h: Handle,
  cell: Cell,
  this: JsVal,
  args: List(JsVal),
  rest_stack: List(JsVal),
  in_tail: Bool,
) -> Result(State, StepExit) {
  case cell {
    SObject(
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
    )
      if realm == state.agent.realm.id
    -> {
      let res =
        call_function(
          state,
          h,
          template,
          unit_id,
          env,
          home_object,
          flags,
          args,
          rest_stack,
          this,
          AnyValue,
          kernel.literal([kernel.Undefined]),
        )
      case in_tail && gives_up_frame(state, template) {
        True -> result.map(res, elide_tail_frame)
        False -> res
      }
    }
    // §10.4.1.1 bound call
    SObject(kind: BoundFn(target:, bound_this:, bound_args:, ..), ..) ->
      call_from(
        state,
        mk_object(target),
        bound_this,
        list.append(bound_args, args),
        rest_stack,
        in_tail,
      )
    // §20.2.3.3 function.prototype.call
    SObject(kind: NativeFn(token: FunctionN(FunctionCall), ..), ..) -> {
      let #(this_arg, call_args) = case args {
        [t, ..rest] -> #(t, rest)
        [] -> #(mk_undefined(), [])
      }
      call_from(state, this, this_arg, call_args, rest_stack, in_tail)
    }
    // §20.2.3.1 function.prototype.apply
    SObject(kind: NativeFn(token: FunctionN(FunctionApply), ..), ..) -> {
      let #(this_arg, arg_array) = case args {
        [t, a, ..] -> #(t, a)
        [t] -> #(t, mk_undefined())
        [] -> #(mk_undefined(), mk_undefined())
      }
      use <- require_callable(state, this)
      use #(call_args, state) <- result.try(case classify(arg_array) {
        KUndef | KNull -> Ok(#([], state))
        _ -> list_from_array_like(state, arg_array, rest_stack)
      })
      call_from(state, this, this_arg, call_args, rest_stack, in_tail)
    }
    // §28.1.1 reflect.apply
    SObject(kind: NativeFn(token: ReflectN(ReflectApply), ..), ..) -> {
      let #(target, this_arg, args_list) = case args {
        [t, a, l, ..] -> #(t, a, l)
        [t, a] -> #(t, a, mk_undefined())
        [t] -> #(t, mk_undefined(), mk_undefined())
        [] -> #(mk_undefined(), mk_undefined(), mk_undefined())
      }
      use <- require_callable(state, target)
      use #(call_args, state) <- result.try(list_from_array_like(
        state,
        args_list,
        rest_stack,
      ))
      call_from(state, target, this_arg, call_args, rest_stack, in_tail)
    }
    SObject(kind: NativeFn(token:, ..), ..) ->
      call_native(state, token, mk_object(h), this, args, rest_stack)
    // other-realm, compiled or proxy: nested activation
    SObject(kind: BytecodeFn(..), ..)
    | SObject(kind: CompiledFn(..), ..)
    | SObject(kind: ProxyObj(..), ..) ->
      call_nested(state, mk_object(h), this, args, rest_stack)
    _ -> not_a_function(state, mk_object(h))
  }
}

// §7.3.20 createlistfromarraylike
fn list_from_array_like(
  state: State,
  array_like: JsVal,
  rest_stack: List(JsVal),
) -> Result(#(List(JsVal), State), StepExit) {
  let args = kernel.list_from_array_like(state.agent, array_like)
  case kernel.is(args, kernel.Miss) {
    False -> Ok(#(args, state))
    True ->
      guard.guarded(State(..state, stack: rest_stack), fn(agent) {
        rt_abstract_ops.create_list_from_array_like(agent, array_like)
      })
  }
}

// at the depth limit the nested try_call raises rangeerror
fn call_native(
  state: State,
  token: NativeToken,
  callee: JsVal,
  this: JsVal,
  args: List(JsVal),
  rest_stack: List(JsVal),
) -> Result(State, StepExit) {
  case state.agent.call_depth >= limits.max_call_depth {
    True -> call_nested(state, callee, this, args, rest_stack)
    False -> {
      let agent = rt_store.enter_call(state.agent)
      case guard.guard4(rt_builtins.dispatch_native, agent, token, this, args) {
        guard.Value(value: v, agent:) ->
          Ok(
            State(
              ..state,
              agent: rt_store.leave_call(agent),
              stack: [v, ..rest_stack],
              pc: state.pc + 1,
            ),
          )
        guard.Thrown(agent:, thrown:) ->
          Error(Threw(
            thrown,
            State(..state, agent: rt_store.leave_call(agent), stack: rest_stack),
          ))
      }
    }
  }
}

fn require_callable(
  state: State,
  v: JsVal,
  k: fn() -> Result(State, StepExit),
) -> Result(State, StepExit) {
  case rt_val.is_callable(state.agent, v) {
    True -> k()
    False -> not_a_function(state, v)
  }
}

// stack left as is; unwind truncates it
fn not_a_function(state: State, callee: JsVal) -> Result(State, StepExit) {
  state.throw_type_error(
    state,
    rt_inspect.describe(state.agent, callee) <> " is not a function",
  )
}

fn call_nested(
  state: State,
  callee: JsVal,
  this: JsVal,
  args: List(JsVal),
  rest_stack: List(JsVal),
) -> Result(State, StepExit) {
  case rt_call.try_call(state.agent, callee, this, args) {
    #(rt_call.NormalCompletion(v), agent) ->
      Ok(State(..state, agent:, stack: [v, ..rest_stack], pc: state.pc + 1))
    #(rt_call.ThrowCompletion(thrown), agent) ->
      Error(Threw(thrown, State(..state, agent:, stack: rest_stack)))
  }
}

// reads holes as undefined
pub fn array_values(agent: Agent, v: JsVal) -> List(JsVal) {
  case classify(v) {
    KHandle(h) ->
      case rt_obj.as_sobject(rt_store.cell_get(agent, h)) {
        SObject(kind: ArrayObj(length:), elements: els, ..)
        | SObject(kind: ArgumentsObj(length:, ..), elements: els, ..) ->
          elements.dense_list(els, length)
          |> option.lazy_unwrap(fn() { padded_elements(els, length - 1, []) })
        _ -> []
      }
    _ -> []
  }
}

fn padded_elements(
  els: types.JsElements,
  i: Int,
  acc: List(JsVal),
) -> List(JsVal) {
  case i < 0 {
    True -> acc
    False -> padded_elements(els, i - 1, [elements.get(els, i), ..acc])
  }
}

// §10.1.13, reading prototype may raise
fn new_base_this(agent: Agent, new_target: JsVal) -> #(Handle, Agent) {
  let #(proto, agent) =
    rt_call.get_prototype_from_constructor(
      agent,
      new_target,
      rt_call.object_prototype,
    )
  rt_obj.new_receiver(agent, proto)
}

// §10.2.2 construct
pub fn construct(
  state: State,
  ctor: JsVal,
  args: List(JsVal),
  rest_stack: List(JsVal),
  new_target: JsVal,
) -> Result(State, StepExit) {
  // §7.2.4 gate runs after argument evaluation
  case rt_call.is_constructor(state.agent, ctor), classify(ctor) {
    True, KHandle(ctor_h) ->
      construct_handle(state, ctor_h, args, rest_stack, new_target)
    _, _ ->
      state.throw_type_error(
        State(..state, stack: rest_stack),
        rt_inspect.describe(state.agent, ctor) <> " is not a constructor",
      )
  }
}

fn construct_handle(
  state: State,
  ctor_h: Handle,
  args: List(JsVal),
  rest_stack: List(JsVal),
  new_target: JsVal,
) -> Result(State, StepExit) {
  case rt_store.cell_get(state.agent, ctor_h) {
    SObject(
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
    )
      if realm == state.agent.realm.id
    ->
      case template.is_derived_constructor {
        // derived: this starts in tdz, super() writes it
        True ->
          call_function(
            state,
            ctor_h,
            template,
            unit_id,
            env,
            home_object,
            flags,
            args,
            rest_stack,
            mk_tdz(),
            AnyValue,
            new_target,
          )
        False -> {
          use #(new_obj, state) <- result.try(guard.guarded2(
            State(..state, stack: rest_stack),
            new_base_this,
            new_target,
          ))
          let this_val = mk_object(new_obj)
          call_function(
            state,
            ctor_h,
            template,
            unit_id,
            env,
            home_object,
            flags,
            args,
            rest_stack,
            this_val,
            Instance(this_val),
            new_target,
          )
        }
      }
    // §10.4.1.2 bound construct
    SObject(kind: BoundFn(target:, bound_args:, ..), ..) -> {
      let nt = case classify(new_target) {
        KHandle(nt_h) if nt_h == ctor_h -> mk_object(target)
        _ -> new_target
      }
      construct(
        state,
        mk_object(target),
        list.append(bound_args, args),
        rest_stack,
        nt,
      )
    }
    _ ->
      case
        guard.guard4(
          rt_call.construct,
          state.agent,
          kernel.object_val([ctor_h]),
          args,
          new_target,
        )
      {
        guard.Value(value: h, agent:) ->
          Ok(
            State(
              ..state,
              agent:,
              stack: [kernel.object_val([h]), ..rest_stack],
              pc: state.pc + 1,
            ),
          )
        guard.Thrown(agent:, thrown:) ->
          Error(Threw(thrown, State(..state, agent:, stack: rest_stack)))
      }
  }
}

fn read_lexical_local(state: State, ref: lexical.LexicalRef) -> JsVal {
  case lexical.slot_of(state.frame.func.lexical, ref) {
    None -> mk_undefined()
    Some(idx) -> {
      let raw = tuple_array.get_unchecked(idx, state.locals)
      case classify(raw) {
        KHandle(h) ->
          case rt_store.cell_get(state.agent, h) {
            SBox(value:) -> value
            _ -> raw
          }
        _ -> raw
      }
    }
  }
}

fn read_this_local(state: State) -> JsVal {
  read_lexical_local(state, lexical.ThisRef)
}

// §10.2.2 steps 10-12 constructor return override; threaded code calls it by
// name
pub fn constructor_result(
  state: State,
  return_value: JsVal,
  constructor_this: Option(JsVal),
) -> Result(JsVal, #(JsVal, State)) {
  case constructor_this {
    Some(constructed) ->
      case classify(return_value) {
        KHandle(_) -> Ok(return_value)
        _ -> Ok(constructed)
      }
    None ->
      case state.frame.func.is_derived_constructor {
        False -> Ok(return_value)
        True ->
          case classify(return_value) {
            KHandle(_) -> Ok(return_value)
            KUndef -> {
              let this_val = read_this_local(state)
              case classify(this_val) {
                KTdz ->
                  Error(state.new_error(
                    state,
                    ReferenceError,
                    "Must call super constructor in derived class before returning from derived constructor",
                  ))
                _ -> Ok(this_val)
              }
            }
            _ ->
              Error(state.new_error(
                state,
                TypeError,
                "Derived constructors may only return object or undefined",
              ))
          }
      }
  }
}

/// the state of the frame `saved` goes back to, `pushing` on top of its stack
pub fn restore_frame(
  agent: Agent,
  saved: ReturnTo,
  pushing pushing: List(JsVal),
) -> Option(State) {
  let restored = fn(frame, pc, stack, locals) {
    Some(State(agent:, pc:, stack: list.append(pushing, stack), locals:, frame:))
  }
  case saved {
    Outermost | Direct -> None
    SavedRegs(caller:, pc:, stack:, locals:, r0:, r1:, r2:, r3:, ..) ->
      kernel.flush_few_registers(locals, caller.func.regs, r0, r1, r2, r3)
      |> restored(caller, pc, stack, _)
    SavedAllRegs(
      caller:,
      pc:,
      stack:,
      locals:,
      r0:,
      r1:,
      r2:,
      r3:,
      r4:,
      r5:,
      r6:,
      r7:,
      ..,
    )
    | SavedCont(
        caller:,
        pc:,
        stack:,
        locals:,
        resume: Some(Resumption(r0:, r1:, r2:, r3:, r4:, r5:, r6:, r7:, ..)),
        ..,
      ) ->
      kernel.flush_registers(
        locals,
        caller.func.regs,
        r0,
        r1,
        r2,
        r3,
        r4,
        r5,
        r6,
        r7,
      )
      |> restored(caller, pc, stack, _)
    SavedFrame(caller:, pc:, stack:, locals:, ..)
    | SavedThread(caller:, pc:, stack:, locals:, ..)
    | SavedCont(caller:, pc:, stack:, locals:, ..) ->
      restored(caller, pc, stack, locals)
  }
}

// this frame has no handlers left, so carry on the search in the caller. The error
// is the same frame, when nothing here called it
pub fn unwind_frame(state: State) -> Result(State, State) {
  let agent = leave_frame(state.agent, state.frame.depth)
  case state.frame.return_to {
    Outermost | Direct -> Error(state)
    SavedThread(expects: StepOf(generator:, wants:, ..), ..) as saved
    | SavedRegs(expects: StepOf(generator:, wants:, ..), ..) as saved
    | SavedAllRegs(expects: StepOf(generator:, wants:, ..), ..) as saved -> {
      let agent = rt_async.end_generator(agent, generator)
      use state <- result.map(
        restore_frame(agent, saved, []) |> option.to_result(state),
      )
      case wants, state.stack {
        LoopValue, [_iterator, ..rest] ->
          State(..state, stack: [mk_undefined(), ..rest])
        _, _ -> state
      }
    }
    saved -> restore_frame(agent, saved, []) |> option.to_result(state)
  }
}

// §10.4.4.7 unmapped when strict or non-simple params
pub fn arguments_object(
  state: State,
  simple_params simple_params: Bool,
) -> #(JsVal, Agent) {
  let callee = read_lexical_local(state, lexical.ActiveFuncRef)
  case state.frame.func.is_strict || !simple_params {
    True ->
      rt_obj.new_arguments(
        state.agent,
        state.frame.call_args,
        mk_undefined(),
        callee,
      )
    False -> {
      let no_boxes: List(Handle) = []
      rt_obj.new_arguments(state.agent, state.frame.call_args, no_boxes, callee)
    }
  }
}

pub type RootKind {
  RootBaseConstruct(this: Handle)
  RootDerivedConstruct
}

// §10.2.2 steps 1-3, taken in the caller's realm
pub fn root_this(
  agent: Agent,
  template: FuncTemplate,
  new_target: JsVal,
) -> Result(#(JsVal, RootKind, Agent), #(JsVal, Agent)) {
  use <- bool.guard(
    template.is_derived_constructor,
    Ok(#(mk_tdz(), RootDerivedConstruct, agent)),
  )
  case guard.guard1(new_base_this(_, new_target), agent) {
    guard.Value(value: h, agent:) ->
      Ok(#(mk_object(h), RootBaseConstruct(h), agent))
    guard.Thrown(agent:, thrown:) -> Error(#(thrown, agent))
  }
}

// what a root call needs from a function cell, so callers making many calls
// build it once
pub type RootCallee {
  RootCallee(
    callee: JsVal,
    template: FuncTemplate,
    env: EnvTuple,
    home: JsVal,
    flags: FnFlags,
    unit_id: Int,
  )
}

pub fn root_callee(
  fn_h: Handle,
  template: FuncTemplate,
  env: EnvTuple,
  home_object: Option(Handle),
  flags: FnFlags,
  unit_id: Int,
) -> RootCallee {
  RootCallee(
    callee: mk_object(fn_h),
    template:,
    env:,
    home: home_value(home_object),
    flags:,
    unit_id:,
  )
}

// caller has already checked the depth limit
pub fn enter_root(
  agent: Agent,
  callee: RootCallee,
  this_arg: JsVal,
  args: List(JsVal),
  new_target: JsVal,
) -> Result(State, #(JsVal, Agent)) {
  let template = callee.template
  case
    template.is_class_constructor && kernel.is(new_target, kernel.Undefined)
  {
    True -> Error(class_constructor_call_error(agent, template))
    False -> Ok(root_state(agent, callee, this_arg, args, new_target))
  }
}

fn root_state(
  agent: Agent,
  callee: RootCallee,
  this_arg: JsVal,
  args: List(JsVal),
  new_target: JsVal,
) -> State {
  let RootCallee(callee:, template:, env:, home:, flags:, unit_id:) = callee
  let #(locals, agent) =
    setup_frame(
      agent,
      env,
      callee,
      home,
      template,
      flags,
      args,
      this_arg,
      new_target,
    )
  // frame push and depth bump happen lazily at the first sync
  let depth = agent.call_depth + 1
  State(
    agent:,
    pc: 1,
    stack: first_stack(template, callee),
    locals:,
    frame: Frame(
      func: template,
      unit_id:,
      return_to: Outermost,
      began: agent.next_id,
      depth:,
      try_stack: [],
      call_args: args,
      eval_env: None,
      realm: agent.realm.id,
    ),
  )
}

pub fn root_coroutine(state: State) -> CoroutineCall {
  CoroutineCall(
    template: state.frame.func,
    unit_id: state.frame.unit_id,
    locals: state.locals,
    args: state.frame.call_args,
    rest_stack: [],
  )
}

// §10.2.2 steps 10-13 for a root construct
pub fn finish_root(
  kind: RootKind,
  value: JsVal,
  final_state: State,
) -> Result(#(JsVal, Agent), #(JsVal, Agent)) {
  let constructor_this = case kind {
    RootBaseConstruct(h) -> Some(mk_object(h))
    RootDerivedConstruct -> None
  }
  case constructor_result(final_state, value, constructor_this) {
    Ok(v) -> Ok(#(v, final_state.agent))
    Error(#(thrown, state)) -> Error(#(thrown, state.agent))
  }
}
