import arc/bytecode/lexical
import arc/bytecode/line_table
import arc/internal/tuple_array
import arc/interp/safepoint
import arc/interp/state.{
  type State, AnyValue, Frame, Outermost, SavedFrame, State,
}
import arc/rt/async as rt_async
import arc/rt/bytecode.{type FuncTemplate, FnFlags, FuncTemplate, ParkedOp}
import arc/rt/gc as rt_gc
import arc/rt/lang as rt_lang
import arc/rt/obj as rt_obj
import arc/rt/prop_map
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Handle, type JsVal, Agent, BirthSettled, BodyWaits,
  BytecodeFn, GeneratorObj, HostJob, KHandle, SuspendedFrame, classify,
  mk_object, mk_undefined, plain_object,
}
import gleam/option.{None, Some}
import gleam/set
import rt_helpers

const threshold = 64

fn small_agent() -> Agent {
  let st = rt_gc.collect(rt_helpers.agent(), [])
  rt_gc.set_threshold(st, threshold)
}

fn new_object(st: Agent) -> #(Handle, JsVal, Agent) {
  let #(v, st) = rt_obj.new_object_literal(st)
  let assert KHandle(h) = classify(v)
  #(h, v, st)
}

fn churn(st: Agent, n: Int) -> Agent {
  case n {
    0 -> st
    _ -> {
      let #(_, _, st) = new_object(st)
      churn(st, n - 1)
    }
  }
}

fn empty_template() -> FuncTemplate {
  FuncTemplate(
    name: None,
    arity: 0,
    length: 0,
    local_count: 1,
    bytecode: tuple_array.from_list([]),
    lines: line_table.from_list([]),
    functions: tuple_array.from_list([]),
    env_descriptors: [],
    is_strict: True,
    is_arrow: False,
    is_derived_constructor: False,
    is_generator: False,
    is_async: False,
    is_constructor: False,
    is_class_constructor: False,
    local_names: None,
    lexical: lexical.NoLexicalSlots,
    code_kind: lexical.ScriptCode,
    regs: bytecode.NoRegs,
    nested_captures: 0,
    code: tuple_array.from_list([]),
    id: 0,
  )
}

fn root_state(st: Agent, locals: List(JsVal), stack: List(JsVal)) -> State {
  let func = empty_template()
  State(
    agent: st,
    pc: 1,
    stack:,
    locals: tuple_array.from_list(locals),
    frame: Frame(
      func:,
      unit_id: 0,
      return_to: Outermost,
      began: rt_gc.began(st),
      depth: st.call_depth,
      try_stack: [],
      call_args: [],
      eval_env: None,
      realm: st.realm.id,
    ),
  )
}

pub fn toplevel_return_collects_and_keeps_frame_values_test() {
  let st = small_agent()
  let #(local_h, local, st) = new_object(st)
  let #(stacked_h, stacked, st) = new_object(st)
  let #(dead_h, _, st) = new_object(st)
  let st = churn(st, threshold)
  let state =
    safepoint.maybe_collect_at_return(root_state(st, [local], [stacked]))
  assert rt_gc.is_live(state.agent, local_h)
  assert rt_gc.is_live(state.agent, stacked_h)
  assert !rt_gc.is_live(state.agent, dead_h)
  assert rt_gc.stats(state.agent).alloc_since_gc == 0
}

pub fn below_threshold_does_not_collect_test() {
  let st = small_agent()
  let #(dead_h, _, st) = new_object(st)
  let state = safepoint.maybe_collect_at_return(root_state(st, [], []))
  assert rt_gc.is_live(state.agent, dead_h)
}

// more than a nested run waits for before it collects
const many = 5000

pub fn nested_activation_frees_only_what_it_made_test() {
  let st = rt_store.enter_call(small_agent())
  let #(older_h, _, st) = new_object(st)
  let state = root_state(st, [], [])
  let #(dead_h, _, st) = new_object(st)
  let #(local_h, local, st) = new_object(st)
  let st = churn(st, many)
  let locals = tuple_array.from_list([local])
  let state =
    safepoint.maybe_collect_at_return(State(..state, agent: st, locals:))
  assert rt_gc.is_live(state.agent, older_h)
  assert rt_gc.is_live(state.agent, local_h)
  assert !rt_gc.is_live(state.agent, dead_h)
}

pub fn nested_activation_waits_for_much_to_be_made_test() {
  let st = rt_store.enter_call(small_agent())
  let state = root_state(st, [], [])
  let #(dead_h, _, st) = new_object(st)
  let st = churn(st, threshold)
  let state = safepoint.maybe_collect_at_return(State(..state, agent: st))
  assert rt_gc.is_live(state.agent, dead_h)
}

fn with_caller_frame(state: State, held: JsVal) -> State {
  let caller =
    SavedFrame(
      caller: state.frame,
      pc: 1,
      stack: [held],
      locals: state.locals,
      expects: AnyValue,
    )
  State(
    ..state,
    frame: Frame(..state.frame, return_to: caller, depth: state.frame.depth + 1),
    agent: Agent(..state.agent, call_depth: state.agent.call_depth + 1),
  )
}

pub fn inner_frame_return_collects_and_keeps_caller_values_test() {
  let st = small_agent()
  let #(held_h, held, st) = new_object(st)
  let #(dead_h, _, st) = new_object(st)
  let st = churn(st, threshold)
  let state =
    safepoint.maybe_collect_at_return(with_caller_frame(
      root_state(st, [], []),
      held,
    ))
  assert rt_gc.is_live(state.agent, held_h)
  assert !rt_gc.is_live(state.agent, dead_h)
}

pub fn inner_frame_under_nested_entry_frees_only_what_the_run_made_test() {
  let st = rt_store.enter_call(small_agent())
  let #(older_h, _, st) = new_object(st)
  let state = root_state(st, [], [])
  let #(dead_h, _, st) = new_object(st)
  let #(held_h, held, st) = new_object(st)
  let st = churn(st, many)
  let state =
    safepoint.maybe_collect_at_return(with_caller_frame(
      State(..state, agent: st),
      held,
    ))
  assert rt_gc.is_live(state.agent, older_h)
  assert rt_gc.is_live(state.agent, held_h)
  assert !rt_gc.is_live(state.agent, dead_h)
}

pub fn allocation_loop_stays_bounded_test() {
  let st = small_agent()
  let #(kept_h, kept, st) = new_object(st)
  let base = rt_gc.stats(st).live_count
  let state = stress(root_state(st, [kept], []), 200, base)
  assert rt_gc.is_live(state.agent, kept_h)
  assert rt_gc.stats(state.agent).live_count <= base + 2 * threshold
}

fn stress(state: State, rounds: Int, base: Int) -> State {
  case rounds {
    0 -> state
    _ -> {
      let state = State(..state, agent: churn(state.agent, 2 * threshold))
      let state = safepoint.maybe_collect_at_return(state)
      assert rt_gc.stats(state.agent).live_count <= base + 2 * threshold
      stress(state, rounds - 1, base)
    }
  }
}

pub fn end_turn_keeps_completion_value_across_drain_test() {
  let st = small_agent()
  let #(kept_h, kept, st) = new_object(st)
  let #(dead_h, _, st) = new_object(st)
  let base = rt_gc.stats(st).live_count
  let alloc_job = HostJob(churn(_, 2 * threshold))
  let st =
    st
    |> rt_async.enqueue_job(alloc_job)
    |> rt_async.enqueue_job(alloc_job)
    |> rt_async.enqueue_job(alloc_job)
  let st = rt_helpers.end_turn(st, [kept])
  assert rt_gc.is_live(st, kept_h)
  assert !rt_gc.is_live(st, dead_h)
  assert rt_gc.stats(st).live_count <= base + 2 * threshold
  assert !set.contains(st.store.pinned_roots, kept_h.id)
}

pub fn end_turn_leaves_permanent_pins_alone_test() {
  let st = small_agent()
  let #(pinned_h, pinned, st) = new_object(st)
  let st = rt_store.pin_root(st, pinned_h)
  let st = rt_helpers.end_turn(st, [pinned])
  assert set.contains(st.store.pinned_roots, pinned_h.id)
}

pub fn parked_frame_roots_its_registers_test() {
  let st = small_agent()
  let #(local_h, local, st) = new_object(st)
  let #(stacked_h, stacked, st) = new_object(st)
  let #(arg_h, arg, st) = new_object(st)
  let #(env_h, _, st) = new_object(st)
  let #(dead_h, _, st) = new_object(st)
  let #(proto_h, _, st) = new_object(st)
  let resume =
    SuspendedFrame(
      template: empty_template(),
      pc: 3,
      locals: tuple_array.from_list([mk_undefined(), local]),
      stack: [stacked],
      try_stack: [],
      eval_env: Some(env_h),
      parked: ParkedOp,
      call_args: [arg],
      realm: st.realm.id,
      unit_id: 0,
    )
  let #(gen_h, st) =
    rt_store.cell_new(
      st,
      plain_object(
        GeneratorObj(BodyWaits(resume:)),
        Some(proto_h),
        prop_map.new(),
      ),
    )
  let st = rt_gc.collect(st, [gen_h])
  assert rt_gc.is_live(st, local_h)
  assert rt_gc.is_live(st, stacked_h)
  assert rt_gc.is_live(st, arg_h)
  assert rt_gc.is_live(st, env_h)
  assert rt_gc.is_live(st, proto_h)
  assert !rt_gc.is_live(st, dead_h)
  let st = rt_gc.collect(st, [])
  assert !rt_gc.is_live(st, local_h)
  assert !rt_gc.is_live(st, gen_h)
}

pub fn closure_environment_is_traced_test() {
  let st = small_agent()
  let #(captured_h, captured, st) = new_object(st)
  let #(dead_h, _, st) = new_object(st)
  let template = empty_template()
  let flags =
    FnFlags(
      is_constructor: False,
      is_class_constructor: False,
      is_derived_constructor: False,
      is_arrow: True,
      is_generator: False,
      is_async: False,
      is_strict: True,
    )
  let #(fn_h, st) =
    rt_store.cell_new(
      st,
      plain_object(
        BytecodeFn(
          template:,
          env: bytecode.env_from_list([captured]),
          home_object: None,
          flags:,
          fields_init: None,
          realm: 0,
          unit_id: 0,
          birth: BirthSettled,
        ),
        None,
        prop_map.new(),
      ),
    )
  let st = rt_lang.global_set(st, <<"f">>, mk_object(fn_h))
  let st = rt_gc.collect(st, [])
  assert rt_gc.is_live(st, captured_h)
  assert !rt_gc.is_live(st, dead_h)
}
