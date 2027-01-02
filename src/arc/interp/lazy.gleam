import arc/bytecode/lazy
import arc/bytecode/lexical
import arc/bytecode/source_text.{type UnitSource}
import arc/compiler
import arc/compiler/compile_task
import arc/internal/tuple_array.{type TupleArray}
import arc/interp/frames
import arc/interp/kernel
import arc/interp/state.{type State, type StepExit, Frame, State}
import arc/interp/thread
import arc/parser/packed_syntax
import arc/rt/bytecode.{type EnvTuple, type FuncTemplate, FuncTemplate}
import arc/rt/closure as rt_closure
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Handle, type JsVal, type LazyCode, type Unit, Agent,
  BytecodeFn, ForAll, KHandle, LetGo, RanBy, SObject, Store, StoreMeta, classify,
  mk_object,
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

@external(erlang, "arc_interp_locals_ffi", "captured")
fn first_captures(env: EnvTuple, count: Int) -> EnvTuple

@external(erlang, "erlang", "element")
fn last_capture(count: Int, env: EnvTuple) -> BitArray

@external(erlang, "arc_rt_env_ffi", "renest")
fn renest(env: EnvTuple, nested: Int) -> EnvTuple

// a stub's frame holds its function's record where its last capture goes
@external(erlang, "erlang", "element")
fn record_at(position: Int, locals: TupleArray(JsVal)) -> BitArray

/// makes a closure of an uncompiled function from the stub its kind shares,
/// with the function's record as its last capture. Once any closure of the
/// function has been called, later ones are ordinary closures of the real code
pub fn make_closure(
  agent: Agent,
  parent: FuncTemplate,
  unit: Unit,
  locals: TupleArray(JsVal),
  stub_index: Int,
  record: BitArray,
) -> #(Handle, Agent) {
  let #(at, slots) = lazy.creation(record)
  let slots = bytecode.capture_slots(parent, slots)
  case kept_code(agent, #(unit.id, at)) {
    Ok(#(template, agent)) ->
      rt_closure.new_bytecode_function(
        agent,
        thread.known(agent, template),
        kernel.capture_env(
          slots,
          template.nested_captures,
          locals,
          parent.nested_captures,
        ),
        unit,
      )
    Error(Nil) ->
      rt_closure.new_bytecode_function(
        agent,
        tuple_array.element(stub_index + 1, parent.functions),
        captured_with(slots, locals, parent.nested_captures, record),
        unit,
      )
  }
}

// the code of a function that has been called, for another closure of it
fn kept_code(
  agent: Agent,
  key: #(Int, Int),
) -> Result(#(FuncTemplate, Agent), Nil) {
  use code <- result.try(dict.get(agent.store.meta.lazy_code, key))
  case code {
    ForAll(template:) -> Ok(#(template, agent))
    RanBy(template:, ..) ->
      Ok(#(template, remember(agent, key, ForAll(template:))))
    LetGo -> Error(Nil)
  }
}

/// runs the first call of such a closure. It compiles the function from the
/// unit's packed syntax, or takes what another closure of it compiled, then lays the
/// frame out again for the real code. A stub's frame holds its captures with
/// the record last, then this, the function object, the home object and
/// new.target
pub fn first_call(state: State) -> Result(State, StepExit) {
  let assert lexical.OwnedLexicalSlots(base: env_size) =
    state.frame.func.lexical
    as "interp: a stub's frame is not laid out as one"
  let record = record_at(env_size, state.locals)
  let lexical_at = fn(ref) {
    tuple_array.get_unchecked(env_size + lexical.ref_offset(ref), state.locals)
  }
  let callee = lexical_at(lexical.ActiveFuncRef)
  use #(template, agent) <- result.map(
    compiled(state.agent, state.frame.func, state.frame.unit.id, record, callee)
    |> result.try_recover(state.throw_syntax_error(state, _)),
  )
  let #(threaded, runs, agent) = thread.threaded(agent, template)
  let kept = case runs {
    thread.Once -> template
    thread.Again -> threaded
  }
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
      threaded.local_count,
    )
  State(
    ..state,
    agent: adopt(agent, callee, kept, env) |> frames.name_top(template),
    frame: Frame(
      ..state.frame,
      func: threaded,
      call_args: thread.kept_arguments(threaded, state.frame.call_args),
    ),
    locals:,
    pc: 1,
  )
}

/// the real code of a stub with this record, which `callee` is a closure of
fn compiled(
  agent: Agent,
  stub: FuncTemplate,
  unit_id: Int,
  record: BitArray,
  callee: JsVal,
) -> Result(#(FuncTemplate, Agent), String) {
  use packed <- result.try(
    dict.get(agent.store.meta.unit_sources, unit_id)
    |> result.try(fn(source) { option.to_result(source.packed, Nil) })
    |> result.replace_error("a function's unit kept no syntax"),
  )
  use at <- result.try(read_back(lazy.position(record)))
  let key = #(unit_id, at)
  use #(template, agent) <- result.map(case kept_code(agent, key) {
    Ok(found) -> Ok(found)
    Error(Nil) -> {
      use function <- result.try(read_back(lazy.unpack(record)))
      let size = packed_syntax.size(packed, at)
      use template <- result.map(
        {
          use <- compile_task.run(size, lazy: True)
          compiler.compile_function_alone(packed, function)
        }
        |> result.map_error(string.inspect),
      )
      let #(template, agent) =
        thread.with_id(agent, bytecode.shared_alone(template))
      let was_let_go = dict.has_key(agent.store.meta.lazy_code, key)
      let code = case classify(callee) {
        KHandle(function) if !was_let_go ->
          RanBy(function:, template:, stub:, record:, rests: 0)
        _ -> ForAll(template:)
      }
      #(template, remember(agent, key, code))
    }
  })
  // a name given at run time is on this closure's own copy of the stub
  case template.name, stub.name {
    None, Some(_) as name -> #(FuncTemplate(..template, name:), agent)
    _, _ -> #(template, agent)
  }
}

fn read_back(read: Result(a, Nil)) -> Result(a, String) {
  result.replace_error(read, "a function's record does not read back")
}

/// does what a function's first call would to get ready, for a caller with many
/// to make, and says what the function can tell about them
pub fn settle(agent: Agent, fn_h: Handle) -> #(bytecode.CallView, Agent) {
  let assert types.SClosure(template:, env:, unit:, ..) =
    rt_store.callee_get(agent, fn_h)
    as "settle: not a function in bytecode"
  case bytecode.is_stub(template), template.lexical {
    True, lexical.OwnedLexicalSlots(base: env_size) ->
      case
        compiled(
          agent,
          template,
          unit.id,
          last_capture(env_size, env),
          mk_object(fn_h),
        )
      {
        Ok(#(template, agent)) -> {
          let captures = first_captures(env, env_size - 1)
          let env = renest(captures, template.nested_captures)
          let agent = adopt(agent, mk_object(fn_h), template, env)
          let #(template, agent) = thread.settle(agent, fn_h, template)
          #(thread.call_view(template), agent)
        }
        // left for its first call to throw
        Error(_message) -> #(bytecode.full_view, agent)
      }
    _, _ -> {
      let #(template, agent) = case bytecode.is_threaded(template) {
        True -> #(template, agent)
        False -> thread.settle(agent, fn_h, template)
      }
      #(thread.call_view(template), agent)
    }
  }
}

/// stores what a unit's functions compile from when first called, and their
/// text
pub fn keep_source(agent: Agent, unit_id: Int, source: UnitSource) -> Agent {
  let store = agent.store
  let unit_sources = dict.insert(store.meta.unit_sources, unit_id, source)
  Agent(
    ..agent,
    store: Store(..store, meta: StoreMeta(..store.meta, unit_sources:)),
  )
}

fn remember(agent: Agent, key: #(Int, Int), code: LazyCode) -> Agent {
  let store = agent.store
  let lazy_code = dict.insert(store.meta.lazy_code, key, code)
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
      use cell <- rt_store.code_update(agent, handle)
      case cell {
        SObject(kind: BytecodeFn(..) as kind, ..) ->
          SObject(..cell, kind: BytecodeFn(..kind, template:, env:))
        _ -> cell
      }
    }
    _ -> agent
  }
}
