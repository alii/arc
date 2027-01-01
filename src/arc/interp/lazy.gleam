import arc/bytecode/lazy
import arc/bytecode/lexical
import arc/compiler
import arc/compiler/compile_task
import arc/compiler/scope
import arc/internal/tuple_array.{type TupleArray}
import arc/interp/frames
import arc/interp/kernel
import arc/interp/state.{type State, type StepExit, Frame, State}
import arc/interp/thread
import arc/rt/bytecode.{type EnvTuple, type FuncTemplate, FuncTemplate}
import arc/rt/closure as rt_closure
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Handle, type JsVal, type UnitText, Agent, BytecodeFn, KHandle,
  SObject, Store, StoreMeta, UnitText, classify,
}
import gleam/dict
import gleam/option.{None, Some}
import gleam/result
import gleam/string

// the closure's captures are the first `count` locals
@external(erlang, "arc_interp_locals_ffi", "captured")
fn captured(locals: TupleArray(JsVal), count: Int) -> EnvTuple

// captures the parent's values at `slots`, then the record
@external(erlang, "arc_rt_env_ffi", "capture_with")
fn captured_with(
  slots: List(Int),
  locals: TupleArray(JsVal),
  from: Int,
  record: BitArray,
) -> EnvTuple

@external(erlang, "arc_rt_env_ffi", "renest")
fn renest(env: EnvTuple, nested: Int) -> EnvTuple

// a stub's frame holds its function's record where its last capture goes
@external(erlang, "erlang", "element")
fn record_at(position: Int, locals: TupleArray(JsVal)) -> BitArray

/// makes a closure of an uncompiled function, whose text starts at `start`,
/// from the stub its kind shares. It captures the parent's values at `slots`
/// and then the function's record. Once any closure of the function has been
/// called, later ones are ordinary closures of the real code
pub fn make_closure(
  agent: Agent,
  parent: FuncTemplate,
  unit_id: Int,
  locals: TupleArray(JsVal),
  stub_index: Int,
  start: Int,
  slots: List(Int),
  record: BitArray,
) -> #(Handle, Agent) {
  let slots = bytecode.capture_slots(parent, slots)
  case dict.get(agent.store.meta.lazy_code, #(unit_id, start)) {
    Ok(template) ->
      rt_closure.new_bytecode_function(
        agent,
        thread.known(agent, template),
        kernel.capture_env(
          slots,
          template.nested_captures,
          locals,
          parent.nested_captures,
        ),
        unit_id,
      )
    Error(Nil) ->
      rt_closure.new_bytecode_function(
        agent,
        tuple_array.element(stub_index + 1, parent.functions),
        captured_with(slots, locals, parent.nested_captures, record),
        unit_id,
      )
  }
}

/// runs the first call of such a closure. It compiles the function from the
/// unit's text, or takes what another closure of it compiled, then lays the
/// frame out again for the real code. A stub's frame holds its captures with
/// the record last, then this, the function object, the home object and
/// new.target
pub fn first_call(state: State) -> Result(State, StepExit) {
  let assert lexical.OwnedLexicalSlots(base: env_size) =
    state.frame.func.lexical
    as "interp: a stub's frame is not laid out as one"
  let agent = state.agent
  use UnitText(bytes:, is_module:) <- result.try(
    case dict.get(agent.store.meta.unit_texts, state.frame.unit_id) {
      Ok(text) -> Ok(text)
      Error(Nil) ->
        state.throw_syntax_error(state, "a function's unit kept no text")
    },
  )
  let record = record_at(env_size, state.locals)
  let read_back = fn(read: Result(a, Nil)) {
    case read {
      Ok(value) -> Ok(value)
      Error(Nil) ->
        state.throw_syntax_error(
          state,
          "a function's record does not read back",
        )
    }
  }
  use start <- result.try(read_back(lazy.start(record)))
  let key = #(state.frame.unit_id, start)
  use #(template, agent) <- result.map(
    case dict.get(agent.store.meta.lazy_code, key) {
      Ok(template) -> Ok(#(template, agent))
      Error(Nil) -> {
        use function <- result.try(read_back(lazy.unpack(record)))
        case
          {
            let scope.FnSource(start:, end:, ..) = function.source
            use <- compile_task.run(end - start, lazy: True)
            compiler.compile_function_alone(
              bytes,
              is_module:,
              function:,
              lazy: True,
            )
          }
        {
          Ok(template) -> {
            let #(template, agent) =
              thread.with_id(agent, bytecode.shared(template))
            Ok(#(template, remember(agent, key, template)))
          }
          Error(error) -> state.throw_syntax_error(state, string.inspect(error))
        }
      }
    },
  )
  // a name given at run time is on this closure's own copy of the stub
  let template = case template.name, state.frame.func.name {
    None, Some(_) as name -> FuncTemplate(..template, name:)
    _, _ -> template
  }
  let #(threaded, runs, agent) = thread.threaded(agent, template)
  let kept = case runs {
    thread.Once -> template
    thread.Again -> threaded
  }
  let lexical_at = fn(ref) {
    tuple_array.get_unchecked(env_size + lexical.ref_offset(ref), state.locals)
  }
  let callee = lexical_at(lexical.ActiveFuncRef)
  let env =
    renest(captured(state.locals, env_size - 1), template.nested_captures)
  let locals =
    kernel.frame_locals(
      env,
      template.lexical,
      lexical_at(lexical.ThisRef),
      callee,
      lexical_at(lexical.HomeObjectRef),
      lexical_at(lexical.NewTargetRef),
      state.frame.call_args,
      template.arity,
      template.local_count,
    )
  State(
    ..state,
    agent: adopt(agent, callee, kept, env) |> frames.name_top(template),
    frame: Frame(..state.frame, func: threaded),
    locals:,
    pc: 1,
  )
}

/// stores the text a unit's functions compile from when first called
pub fn keep_unit_text(agent: Agent, unit_id: Int, text: UnitText) -> Agent {
  let store = agent.store
  let unit_texts = dict.insert(store.meta.unit_texts, unit_id, text)
  Agent(
    ..agent,
    store: Store(..store, meta: StoreMeta(..store.meta, unit_texts:)),
  )
}

fn remember(agent: Agent, key: #(Int, Int), template: FuncTemplate) -> Agent {
  let store = agent.store
  let lazy_code = dict.insert(store.meta.lazy_code, key, template)
  Agent(
    ..agent,
    store: Store(..store, meta: StoreMeta(..store.meta, lazy_code:)),
  )
}

// the function object becomes an ordinary closure of the real code
fn adopt(
  agent: Agent,
  callee: JsVal,
  template: FuncTemplate,
  env: EnvTuple,
) -> Agent {
  case classify(callee) {
    KHandle(handle) -> {
      use cell <- rt_store.cell_update(agent, handle)
      case cell {
        SObject(kind: BytecodeFn(..) as kind, ..) ->
          SObject(..cell, kind: BytecodeFn(..kind, template:, env:))
        _ -> cell
      }
    }
    _ -> agent
  }
}
