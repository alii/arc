import arc/bytecode/error_kind.{RangeError, TypeError}
import arc/bytecode/names
import arc/rt/builtins/common
import arc/rt/call.{
  type Completion, type Frame, NormalCompletion, ThrowCompletion, try_call,
} as rt_call
import arc/rt/gather
import arc/rt/gc as rt_gc
import arc/rt/inspect as rt_inspect
import arc/rt/integrity
import arc/rt/iteration
import arc/rt/limits
import arc/rt/obj as rt_obj
import arc/rt/prop_map
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type AsyncGenRequest, type AsyncGenResumeKind, type AsyncGenState,
  type AsyncWaiter, type Cell, type GatherKind, type GeneratorCompletion,
  type Handle, type Job, type JsVal, type Locals, type NativeToken,
  type PromiseEvent, type PromiseHook, type PromiseReaction, type PromiseState,
  type ReactionHandler, type Resume, type SabOwner, type StateMachine, type Step,
  type WaiterRef, AdoptJob, Agent, AsyncGenAwaitingReturn, AsyncGenCompleted,
  AsyncGenExecuting, AsyncGenRequest, AsyncGenResume, AsyncGenSuspendedStart,
  AsyncGenSuspendedYield, AsyncGeneratorObj, AsyncWaiter, AwaitingReturnKind,
  CallJob, CleanupJob, DataProperty, GatherErrors, GatherOutcomes, GatherReason,
  GatherValue, GatherValues, GenCompleted, GenExecuting, GenNext, GenReturn,
  GenSuspendedStart, GenSuspendedYield, GenThrow, GeneratorObj, Handle, Handler,
  HostJob, IdentityPassThrough, KHandle, NativeFn, PromiseAfter, PromiseBefore,
  PromiseFulfilled, PromiseMade, PromiseObj, PromisePending, PromiseReaction,
  PromiseRejectFn, PromiseRejected, PromiseResolveFn, PromiseSettled,
  ReactionJob, Rejection, ResolveThenableJob, ResumeCompiled, ResumeFrame,
  ReturnUnwindKind, SAsyncContext, SAsyncGen, SGenerator, SObject, StepAwait,
  StepReturn, StepThrow, StepYield, Store, StoreMeta, StringKey,
  ThrowerPassThrough, Watched, classify, job_queue_new, job_queue_pop,
  job_queue_push, job_queue_to_list, mk_bool, mk_object, mk_string, mk_undefined,
}
import arc/rt/val.{is_callable} as rt_val
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}

// sent = #(mode, value): 0 next, 1 throw, 2 return
pub const sent_next = 0

pub const sent_throw = 1

pub const sent_return = 2

fn sent_start() -> #(Int, JsVal) {
  #(sent_next, mk_undefined())
}

@external(erlang, "arc_rt_async_ffi", "apply_state_machine")
fn apply_state_machine(
  st: Agent,
  machine: StateMachine,
  resume_point: Int,
  sent: #(Int, JsVal),
  locals: Locals,
) -> #(Step, Agent)

fn apply_resume(
  st: Agent,
  resume: Resume,
  sent: #(Int, JsVal),
) -> #(Step, Agent) {
  case resume {
    ResumeCompiled(machine:, resume_point:, locals:) ->
      apply_state_machine(st, machine, resume_point, sent, locals)
    ResumeFrame(frame:) -> st.store.ops.resume_frame(st, frame, sent)
  }
}

fn alloc_native_fn(
  st: Agent,
  token: NativeToken,
  name: String,
  length: Int,
) -> #(Handle, Agent) {
  rt_call.native_new(
    st,
    Some(st.realm.function.prototype),
    token,
    name,
    length,
    constructible: False,
  )
}

pub type ResolvingFunctions {
  ResolvingFunctions(resolve: Handle, reject: Handle)
}

pub fn alloc_resolving_fns(
  st: Agent,
  promise_h: Handle,
) -> #(ResolvingFunctions, Agent) {
  let turn = case promise_data(st, promise_h).state {
    PromisePending(turn:, ..) -> turn
    PromiseFulfilled(_) | PromiseRejected(_) -> 0
  }
  let #(resolve_h, st) =
    alloc_native_fn(st, PromiseResolveFn(promise_h, turn), "", 1)
  let #(reject_h, st) =
    alloc_native_fn(st, PromiseRejectFn(promise_h, turn), "", 1)
  #(ResolvingFunctions(resolve: resolve_h, reject: reject_h), st)
}

fn alloc_asyncgen_resume(
  st: Agent,
  gen_h: Handle,
  is_throw is_throw: Bool,
  kind kind: AsyncGenResumeKind,
) -> #(Handle, Agent) {
  alloc_native_fn(st, AsyncGenResume(gen: gen_h, is_throw:, kind:), "", 1)
}

pub fn enqueue_job(st: Agent, job: Job) -> Agent {
  let store = st.store
  Agent(
    ..st,
    store: Store(..store, microtasks: job_queue_push(store.microtasks, job)),
  )
}

/// calls a function with nothing once the jobs already queued have run. What it
/// throws is an error no js can catch
pub fn queue_call(st: Agent, callback: JsVal) -> Agent {
  enqueue_job(st, CallJob(callback:, snapshot: async_context(st)))
}

// runs when a turn ends to drain microtasks and any embedder loop
pub type Drain =
  fn(Agent) -> Agent

// for code already inside a job
pub fn no_drain(st: Agent) -> Agent {
  st
}

// gc safepoint between jobs only; called by name from arc_aot_run_ffi
pub fn drain(st: Agent) -> Agent {
  use <- rt_store.with_room
  finish_drain(drain_jobs(st, report_thrown))
}

// what to do with an error no js can catch: one from a FinalizationRegistry's
// callback, from a queued call or from a host's own job
pub type Thrown =
  fn(Agent, JsVal) -> Agent

// drain, leaving unhandled rejections listed for `take_unhandled`
pub fn drain_only(st: Agent, thrown: Thrown) -> Agent {
  use <- rt_store.with_room
  drain_jobs(st, thrown)
}

/// drop the calls that a FinalizationRegistry still has to make, for a program
/// that's over
pub fn without_cleanup(st: Agent) -> Agent {
  let store = st.store
  let microtasks = {
    use kept, job <- list.fold(
      job_queue_to_list(store.microtasks),
      job_queue_new(),
    )
    case job {
      CleanupJob(..) -> kept
      _ -> job_queue_push(kept, job)
    }
  }
  Agent(..st, store: Store(..store, microtasks:))
}

fn drain_jobs(st: Agent, thrown: Thrown) -> Agent {
  let st = case st.store.meta.waiters {
    [] -> st
    [_, ..] -> service_waiters(st)
  }
  let store = st.store
  case job_queue_pop(store.microtasks) {
    None ->
      case earliest_deadline(st) {
        Some(deadline) -> drain_jobs(idle_until(st, deadline), thrown)
        None -> st
      }
    Some(#(job, rest)) -> {
      let st = Agent(..st, store: Store(..store, microtasks: rest))
      let st = run_job(st, job, thrown)
      let st = rt_gc.maybe_collect(st)
      drain_jobs(st, thrown)
    }
  }
}

pub type WaitResult {
  Woken
  TimedOut
  NotEqual
}

pub fn wait_result_js(result: WaitResult) -> JsVal {
  mk_string(case result {
    Woken -> "ok"
    TimedOut -> "timed-out"
    NotEqual -> "not-equal"
  })
}

// erlang receive after rejects larger timeouts
const max_receive_ms = 0xFFFFFFFF

type Cancellation {
  Cancelled
  AlreadyWoken
}

@external(erlang, "arc_rt_sab_ffi", "cancel")
fn cancel(owner: SabOwner, ref: WaiterRef) -> Cancellation

@external(erlang, "arc_rt_sab_ffi", "take_wake")
fn take_wake(refs: List(WaiterRef), timeout_ms: Int) -> Option(WaiterRef)

@external(erlang, "arc_rt_sab_ffi", "await_wake")
fn await_wake(ref: WaiterRef) -> Nil

pub fn add_waiter(
  st: Agent,
  owner: SabOwner,
  ref: WaiterRef,
  deadline: Option(Int),
) -> #(Handle, Agent) {
  let #(promise, st) = new_promise(st)
  let waiter = AsyncWaiter(owner:, ref:, promise:, deadline:)
  #(
    promise,
    rt_store.with_meta(
      st,
      types.StoreMeta(
        ..st.store.meta,
        waiters: list.append(st.store.meta.waiters, [waiter]),
      ),
    ),
  )
}

fn service_waiters(st: Agent) -> Agent {
  fire_due_waiters(apply_pending_wakes(st), st.store.meta.hooks.monotonic_now())
}

fn pending_refs(st: Agent) -> List(WaiterRef) {
  list.map(st.store.meta.waiters, fn(w) { w.ref })
}

fn apply_pending_wakes(st: Agent) -> Agent {
  case take_wake(pending_refs(st), -1) {
    None -> st
    Some(ref) -> apply_pending_wakes(wake_waiter(st, ref))
  }
}

// waits in real time so a frozen host clock cannot stall the drain
fn idle_until(st: Agent, deadline: Int) -> Agent {
  let wait_ms = int.max(deadline - st.store.meta.hooks.monotonic_now(), 0) + 1
  case take_wake(pending_refs(st), wait_ms) {
    Some(ref) -> wake_waiter(st, ref)
    None if wait_ms <= max_receive_ms -> fire_due_waiters(st, deadline)
    None -> st
  }
}

pub fn wake_waiter(st: Agent, ref: WaiterRef) -> Agent {
  case list.partition(st.store.meta.waiters, fn(w) { w.ref == ref }) {
    #([], _) -> st
    #([w, ..], kept) ->
      enqueue_resolve_ok(
        rt_store.with_meta(st, types.StoreMeta(..st.store.meta, waiters: kept)),
        w,
      )
  }
}

fn enqueue_resolve_ok(st: Agent, w: AsyncWaiter) -> Agent {
  enqueue_job(
    st,
    ReactionJob(
      handler: IdentityPassThrough,
      arg: wait_result_js(Woken),
      resolve: mk_object(w.promise),
      reject: mk_object(w.promise),
      snapshot: async_context(st),
    ),
  )
}

fn fire_due_waiters(st: Agent, cutoff: Int) -> Agent {
  let #(due, pending) =
    list.partition(st.store.meta.waiters, fn(w) {
      case w.deadline {
        Some(d) -> d <= cutoff
        None -> False
      }
    })
  let st =
    rt_store.with_meta(st, types.StoreMeta(..st.store.meta, waiters: pending))
  use st, w <- list.fold(due, st)
  case cancel(w.owner, w.ref) {
    Cancelled ->
      settle(st, mk_object(w.promise), Fulfil, wait_result_js(TimedOut))
    AlreadyWoken -> {
      let Nil = await_wake(w.ref)
      enqueue_resolve_ok(st, w)
    }
  }
}

fn earliest_deadline(st: Agent) -> Option(Int) {
  list.fold(st.store.meta.waiters, None, fn(acc, w) {
    case acc, w.deadline {
      None, d -> d
      Some(a), Some(d) -> Some(int.min(a, d))
      Some(a), None -> Some(a)
    }
  })
}

fn finish_drain(st: Agent) -> Agent {
  let #(unhandled, st) = take_unhandled(st)
  list.each(unhandled, fn(rejection) {
    st.store.meta.hooks.report_uncaught(
      "Uncaught (in promise) " <> describe_thrown(st, rejection.reason),
    )
  })
  st
}

/// a rejection nobody listened for, with the async context it happened in
pub type Unhandled {
  Unhandled(promise: JsVal, reason: JsVal, context: JsVal)
}

/// every promise that was rejected with nobody listening since the last take,
/// oldest first
pub fn take_unhandled(st: Agent) -> #(List(Unhandled), Agent) {
  let meta = st.store.meta
  let unhandled =
    list.fold(meta.unhandled_rejections, [], fn(acc, rejection) {
      let Rejection(promise:, context:) = rejection
      case promise_data(st, Handle(promise)) {
        PromiseRecord(state: PromiseRejected(reason), is_handled: False, ..) -> [
          Unhandled(promise: mk_object(Handle(promise)), reason:, context:),
          ..acc
        ]
        _ -> acc
      }
    })
  #(
    unhandled,
    rt_store.with_meta(st, StoreMeta(..meta, unhandled_rejections: [])),
  )
}

type Side {
  Fulfil
  Reject
}

// target is undefined, a child promise, a coroutine data cell or a user fn
fn settle(st: Agent, target: JsVal, side: Side, value: JsVal) -> Agent {
  case classify(target) {
    types.KUndef -> st
    KHandle(h) ->
      case rt_store.cell_get(st, h), side {
        SObject(kind: PromiseObj(..), ..), Fulfil ->
          promise_resolve(st, h, value)
        SObject(kind: PromiseObj(..), ..), Reject ->
          promise_reject(st, h, value)
        SAsyncContext(resume:, promise:), _ -> {
          use st <- resume_from_job(st)
          let #(step, st) = apply_resume(st, resume, sent_of(side, value))
          drive_async_step(st, Some(h), promise, step)
        }
        SAsyncGen(..), _ -> {
          use st <- resume_from_job(st)
          resume_asyncgen(st, h, sent_of(side, value))
        }
        _, _ -> call_settle(st, target, [value])
      }
    _ -> call_settle(st, target, [value])
  }
}

fn sent_of(side: Side, value: JsVal) -> #(Int, JsVal) {
  case side {
    Fulfil -> #(sent_next, value)
    Reject -> #(sent_throw, value)
  }
}

fn resume_from_job(st: Agent, turn: fn(Agent) -> Agent) -> Agent {
  let st = rt_store.enter_call(st)
  let #(outcome, st) =
    rt_call.try_run(st, fn(st) { #(mk_undefined(), turn(st)) })
  report_job_throw(#(outcome, rt_store.leave_call(st)))
}

fn call_settle(st: Agent, target: JsVal, args: List(JsVal)) -> Agent {
  report_job_throw(try_call(st, target, mk_undefined(), args))
}

fn report_job_throw(outcome: #(Completion(JsVal), Agent)) -> Agent {
  handing(outcome, report_thrown)
}

fn handing(outcome: #(Completion(JsVal), Agent), thrown: Thrown) -> Agent {
  case outcome {
    #(NormalCompletion(_), st) -> st
    #(ThrowCompletion(error), st) -> thrown(st, error)
  }
}

pub fn report_thrown(st: Agent, error: JsVal) -> Agent {
  st.store.meta.hooks.report_uncaught(
    "Uncaught (in promise job) " <> describe_thrown(st, error),
  )
  st
}

fn describe_thrown(st: Agent, thrown: JsVal) -> String {
  rt_inspect.format_error(st, thrown)
}

pub fn async_context(st: Agent) -> JsVal {
  st.store.meta.async_context_mapping
}

pub fn set_async_context(st: Agent, mapping: JsVal) -> Agent {
  let store = st.store
  Agent(
    ..st,
    store: Store(
      ..store,
      meta: StoreMeta(..store.meta, async_context_mapping: mapping),
    ),
  )
}

// a job runs under the mapping current when it was made
fn run_job(st: Agent, job: Job, thrown: Thrown) -> Agent {
  let outer = async_context(st)
  let snapshot = case job {
    ReactionJob(snapshot:, ..)
    | ResolveThenableJob(snapshot:, ..)
    | AdoptJob(snapshot:, ..)
    | CallJob(snapshot:, ..) -> snapshot
    CleanupJob(..) | HostJob(..) -> outer
  }
  case snapshot == outer {
    True -> watched_job(st, job, thrown)
    False ->
      set_async_context(st, snapshot)
      |> watched_job(job, thrown)
      |> set_async_context(outer)
  }
}

fn watched_job(st: Agent, job: Job, thrown: Thrown) -> Agent {
  let st = case st.store.meta.promise_hook {
    None -> st
    Some(hook) -> tell_of_job(st, hook, PromiseBefore, job)
  }
  let st = execute_job(st, job, thrown)
  // the job itself may have set it
  case st.store.meta.promise_hook {
    None -> st
    Some(hook) -> tell_of_job(st, hook, PromiseAfter, job)
  }
}

fn tell_of_job(
  st: Agent,
  hook: PromiseHook,
  event: PromiseEvent,
  job: Job,
) -> Agent {
  let promise = case job {
    ReactionJob(handler: Watched(promise:, ..), ..) -> Some(promise)
    ReactionJob(handler: GatherValue(..), ..)
    | ReactionJob(handler: GatherReason(..), ..) -> None
    ReactionJob(resolve:, ..) | ResolveThenableJob(resolve:, ..) ->
      settled_by(st, resolve)
    AdoptJob(by:, ..) -> Some(by)
    CleanupJob(..) | CallJob(..) | HostJob(..) -> None
  }
  case promise {
    Some(promise) -> hook(st, event, promise, None)
    None -> st
  }
}

fn settled_by(st: Agent, target: JsVal) -> Option(Handle) {
  case classify(target) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: PromiseObj(..), ..) -> Some(h)
        SObject(kind: NativeFn(token: PromiseResolveFn(promise, _), ..), ..) ->
          Some(promise)
        _ -> None
      }
    _ -> None
  }
}

/// runs something with no promise hook set
pub fn untold(st: Agent, run: fn(Agent) -> #(a, Agent)) -> #(a, Agent) {
  let set = fn(st: Agent, promise_hook) {
    rt_store.with_meta(st, StoreMeta(..st.store.meta, promise_hook:))
  }
  case st.store.meta.promise_hook {
    None -> run(st)
    hook -> {
      let #(result, st) = run(set(st, None))
      #(result, set(st, hook))
    }
  }
}

fn tell_settled(st: Agent, promise_h: Handle) -> Agent {
  case st.store.meta.promise_hook {
    None -> st
    Some(hook) ->
      case promise_data(st, promise_h).state {
        PromisePending(..) -> hook(st, PromiseSettled, promise_h, None)
        PromiseFulfilled(_) | PromiseRejected(_) -> st
      }
  }
}

fn execute_job(st: Agent, job: Job, thrown: Thrown) -> Agent {
  case job {
    ReactionJob(handler:, arg:, resolve:, reject:, snapshot: _) ->
      case handler {
        IdentityPassThrough -> settle(st, resolve, Fulfil, arg)
        ThrowerPassThrough -> settle(st, reject, Reject, arg)
        GatherValue(into:, index:) ->
          settle_gathered(gather.add(st, into, index, True, arg))
        GatherReason(into:, index:) ->
          settle_gathered(gather.add(st, into, index, False, arg))
        Watched(promise:, handler:) ->
          ReactionJob(..job, handler:)
          |> execute_job(st, _, thrown)
          |> promise_resolve(promise, mk_undefined())
        Handler(fun) ->
          case try_call(st, fun, mk_undefined(), [arg]) {
            #(NormalCompletion(v), st) -> settle(st, resolve, Fulfil, v)
            #(ThrowCompletion(e), st) -> settle(st, reject, Reject, e)
          }
      }
    ResolveThenableJob(thenable:, then_fn:, resolve:, reject:, snapshot: _) ->
      case try_call(st, then_fn, thenable, [resolve, reject]) {
        #(NormalCompletion(_), st) -> st
        #(ThrowCompletion(e), st) -> call_settle(st, reject, [e])
      }
    AdoptJob(promise:, by:, then_fn:, snapshot:) ->
      case is_plain(st, promise) && option.is_some(intrinsic_then(st)) {
        True -> {
          let by = mk_object(by)
          perform_then_handlers(
            st,
            promise,
            IdentityPassThrough,
            ThrowerPassThrough,
            by,
            by,
          )
        }
        False -> {
          let thenable = mk_object(promise)
          let #(job, st) = thenable_job(st, thenable, then_fn, by, snapshot)
          execute_job(st, job, thrown)
        }
      }
    CleanupJob(callback:, held:) ->
      try_call(st, callback, mk_undefined(), [held]) |> handing(thrown)
    CallJob(callback:, snapshot: _) ->
      try_call(st, callback, mk_undefined(), []) |> handing(thrown)
    HostJob(run:) ->
      rt_call.try_run(st, fn(st) { #(mk_undefined(), run(st)) })
      |> handing(thrown)
  }
}

/// settles promise once all of values have, or one of them decides it. Each has to
/// be a primitive or a promise that is_plain, while there is an intrinsic_then
pub fn gather(
  st: Agent,
  kind: GatherKind,
  promise: Handle,
  values: List(JsVal),
) -> Agent {
  case values {
    [] -> settle_gathered(gather.of_none(st, kind, promise))
    _ -> {
      let count = list.length(values)
      let #(into, st) = gather.new(st, kind, promise, count)
      let #(resolve, st) = case kind {
        // the one that comes first can have got a then method since
        GatherErrors -> {
          let #(ResolvingFunctions(resolve:, ..), st) =
            alloc_resolving_fns(st, promise)
          #(resolve, st)
        }
        GatherValues | GatherOutcomes -> #(promise, st)
      }
      let resolve = mk_object(resolve)
      let reject = mk_object(promise)
      use st, value, index <- list.index_fold(values, st)
      let on_fulfill = case kind {
        GatherErrors -> IdentityPassThrough
        GatherValues | GatherOutcomes -> GatherValue(into:, index:)
      }
      let on_reject = case kind {
        GatherValues -> ThrowerPassThrough
        GatherErrors | GatherOutcomes -> GatherReason(into:, index:)
      }
      react(st, value, on_fulfill, on_reject, resolve, reject)
    }
  }
}

/// gives promise what the first of values to settle does, under the same conditions
pub fn race(st: Agent, promise: Handle, values: List(JsVal)) -> Agent {
  let #(ResolvingFunctions(resolve:, reject:), st) =
    alloc_resolving_fns(st, promise)
  let resolve = mk_object(resolve)
  let reject = mk_object(reject)
  use st, value <- list.fold(values, st)
  react(st, value, IdentityPassThrough, ThrowerPassThrough, resolve, reject)
}

fn settle_gathered(gathered: #(gather.Gathered, Agent)) -> Agent {
  case gathered {
    #(gather.Waiting, st) -> st
    #(gather.Fulfil(promise:, value:), st) ->
      promise_resolve(st, promise, value)
    #(gather.Reject(promise:, reason:), st) ->
      promise_reject(st, promise, reason)
  }
}

// §7.4.11 createiterresultobject
pub fn alloc_iter_result(
  st: Agent,
  value: JsVal,
  done done: Bool,
) -> #(Handle, Agent) {
  rt_store.new_iter_result(st, value, mk_bool(done))
}

fn alloc_shell(
  st: Agent,
  kind: types.ObjKind,
  proto: Option(Handle),
) -> #(Handle, Agent) {
  rt_store.cell_new(
    st,
    types.SObject(
      kind: kind,
      proto: proto,
      props: prop_map.new(),
      symbol_props: [],
      elements: types.NoElements,
      extensible: integrity.True,
    ),
  )
}

// §27.5.3.2 generatorvalidate
pub fn generator_data(st: Agent, this: JsVal) -> Handle {
  let data = case classify(this) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: GeneratorObj(data:), ..) -> Some(data)
        _ -> None
      }
    _ -> None
  }
  case data {
    Some(data) -> data
    None ->
      rt_val.throw_type_error(
        st,
        "Generator.prototype method called on incompatible receiver",
      )
  }
}

fn read_generator(st: Agent, gen_h: Handle) -> Cell {
  case rt_store.cell_get(st, gen_h) {
    SGenerator(..) as gen -> gen
    _ -> panic as "rt_async: Handle is not an SGenerator cell (engine invariant)"
  }
}

fn set_gen_state(
  st: Agent,
  gen_h: Handle,
  gen: Cell,
  new_state: types.GeneratorState,
) -> Agent {
  let assert SGenerator(resume:, ..) = gen
  rt_store.cell_set(st, gen_h, SGenerator(state: new_state, resume:))
}

// §27.5.1.2 generatorstart
pub fn gen_start(
  st: Agent,
  machine: StateMachine,
  frame: Frame,
  _args: List(JsVal),
  locals: Locals,
) -> #(Handle, Agent) {
  gen_new(
    st,
    rt_call.frame_active_func(frame),
    ResumeCompiled(machine:, resume_point: 0, locals:),
  )
}

pub fn gen_new(st: Agent, callee: JsVal, resume: Resume) -> #(Handle, Agent) {
  let #(data, st) =
    rt_store.cell_new(st, SGenerator(state: GenSuspendedStart, resume:))
  let proto = generator_prototype(st, callee, fn(r) { r.generator.prototype })
  alloc_shell(st, GeneratorObj(data:), Some(proto))
}

// §10.1.14 getprototypefromconstructor
fn generator_prototype(
  st: Agent,
  callee: JsVal,
  intrinsic: fn(types.Realm) -> Handle,
) -> Handle {
  case classify(callee) {
    KHandle(fn_h) ->
      case rt_obj.ordinary_own_property(st, fn_h, StringKey(names.prototype)) {
        Some(DataProperty(value:, ..)) ->
          case classify(value) {
            KHandle(p) -> p
            _ -> intrinsic(rt_call.function_realm(st, fn_h))
          }
        _ -> intrinsic(rt_call.function_realm(st, fn_h))
      }
    _ -> intrinsic(st.realm)
  }
}

// §27.5.3.3 generatorresume
pub fn gen_next(st: Agent, gen_h: Handle, sent: JsVal) -> #(Handle, Agent) {
  let #(#(done, v), st) = gen_step(st, gen_h, sent)
  alloc_iter_result(st, v, done)
}

pub fn gen_step(
  st: Agent,
  gen_h: Handle,
  sent: JsVal,
) -> #(#(Bool, JsVal), Agent) {
  let gen = read_generator(st, gen_h)
  let assert SGenerator(state:, resume:) = gen
  case state {
    GenCompleted -> #(#(True, mk_undefined()), st)
    GenExecuting -> rt_val.throw_type_error(st, "Generator is already running")
    GenSuspendedStart | GenSuspendedYield ->
      gen_resume(st, gen_h, gen, resume, #(sent_next, sent))
  }
}

// §27.5.3.4 generatorresumeabrupt, return
pub fn gen_return(st: Agent, gen_h: Handle, v: JsVal) -> #(Handle, Agent) {
  let gen = read_generator(st, gen_h)
  let assert SGenerator(state:, resume:) = gen
  case state {
    GenExecuting -> rt_val.throw_type_error(st, "Generator is already running")
    GenCompleted | GenSuspendedStart -> {
      let st = set_gen_state(st, gen_h, gen, GenCompleted)
      alloc_iter_result(st, v, done: True)
    }
    GenSuspendedYield -> {
      let #(#(done, v), st) =
        gen_resume(st, gen_h, gen, resume, #(sent_return, v))
      alloc_iter_result(st, v, done)
    }
  }
}

// §27.5.3.4 generatorresumeabrupt, throw
pub fn gen_throw(st: Agent, gen_h: Handle, e: JsVal) -> #(Handle, Agent) {
  let gen = read_generator(st, gen_h)
  let assert SGenerator(state:, resume:) = gen
  case state {
    GenExecuting -> rt_val.throw_type_error(st, "Generator is already running")
    GenCompleted | GenSuspendedStart -> {
      let st = set_gen_state(st, gen_h, gen, GenCompleted)
      rt_store.throw(st, e)
    }
    GenSuspendedYield -> {
      let #(#(done, v), st) =
        gen_resume(st, gen_h, gen, resume, #(sent_throw, e))
      alloc_iter_result(st, v, done)
    }
  }
}

fn gen_resume(
  st: Agent,
  gen_h: Handle,
  gen: Cell,
  resume: Resume,
  sent: #(Int, JsVal),
) -> #(#(Bool, JsVal), Agent) {
  let st = set_gen_state(st, gen_h, gen, GenExecuting)
  let st = rt_store.enter_call(st)
  let #(step, st) = apply_resume(st, resume, sent)
  let st = rt_store.leave_call(st)
  case step {
    StepReturn(v) -> #(#(True, v), set_gen_state(st, gen_h, gen, GenCompleted))
    StepThrow(e) -> {
      let st = set_gen_state(st, gen_h, gen, GenCompleted)
      rt_store.throw(st, e)
    }
    StepYield(value:, resume:) -> {
      let st =
        rt_store.cell_set(
          st,
          gen_h,
          SGenerator(state: GenSuspendedYield, resume:),
        )
      #(#(False, value), st)
    }
    StepAwait(..) ->
      panic as "rt_async: sync generator body produced an await step"
  }
}

// §27.2.1.6 ispromise
pub fn as_promise(st: Agent, v: JsVal) -> Option(Handle) {
  case classify(v) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: PromiseObj(..), ..) -> Some(h)
        _ -> None
      }
    _ -> None
  }
}

pub type PromiseRecord {
  PromiseRecord(cell: Cell, state: PromiseState, is_handled: Bool)
}

pub fn promise_data(st: Agent, promise_h: Handle) -> PromiseRecord {
  case rt_store.cell_get(st, promise_h) {
    SObject(kind: PromiseObj(state:, is_handled:), ..) as cell ->
      PromiseRecord(cell:, state:, is_handled:)
    _ -> panic as "rt_async: Handle is not a promise object (engine invariant)"
  }
}

fn set_promise(
  st: Agent,
  promise_h: Handle,
  cell: Cell,
  state: PromiseState,
  is_handled is_handled: Bool,
) -> Agent {
  let assert SObject(..) as cell = cell
  let kind = PromiseObj(state:, is_handled:)
  rt_store.cell_set(st, promise_h, SObject(..cell, kind:))
}

const unsettled = PromisePending(reactions: [], turn: 0)

pub fn new_promise_with_proto(
  st: Agent,
  proto: Option(Handle),
) -> #(Handle, Agent) {
  make_promise(st, proto, None)
}

pub fn new_promise(st: Agent) -> #(Handle, Agent) {
  new_promise_from(st, None)
}

fn new_promise_from(st: Agent, parent: Option(Handle)) -> #(Handle, Agent) {
  make_promise(st, Some(st.realm.promise.prototype), parent)
}

fn make_promise(
  st: Agent,
  proto: Option(Handle),
  parent: Option(Handle),
) -> #(Handle, Agent) {
  let kind = PromiseObj(state: unsettled, is_handled: False)
  let #(h, st) as made = alloc_shell(st, kind, proto)
  case st.store.meta.promise_hook {
    None -> made
    Some(hook) -> #(h, hook(st, PromiseMade, h, parent))
  }
}

pub type PromiseCapability {
  PromiseCapability(promise: Handle, resolve: Handle, reject: Handle)
}

// §27.2.1.5 newpromisecapability
pub fn new_promise_capability(st: Agent) -> #(PromiseCapability, Agent) {
  let #(promise, st) = new_promise(st)
  let #(ResolvingFunctions(resolve:, reject:), st) =
    alloc_resolving_fns(st, promise)
  #(PromiseCapability(promise:, resolve:, reject:), st)
}

// §27.2.1.4 fulfillpromise
fn fulfill_promise(st: Agent, promise_h: Handle, value: JsVal) -> Agent {
  let st = tell_settled(st, promise_h)
  case promise_data(st, promise_h) {
    PromiseRecord(cell:, state: PromisePending(reactions:, ..), is_handled:) -> {
      let st =
        set_promise(st, promise_h, cell, PromiseFulfilled(value), is_handled:)
      enqueue_reactions(st, reactions, value, on_fulfill_handler)
    }
    _ -> st
  }
}

// §27.2.1.7 rejectpromise
pub fn promise_reject(st: Agent, promise_h: Handle, reason: JsVal) -> Agent {
  let st = tell_settled(st, promise_h)
  case promise_data(st, promise_h) {
    PromiseRecord(cell:, state: PromisePending(reactions:, ..), is_handled:) -> {
      let st =
        set_promise(st, promise_h, cell, PromiseRejected(reason), is_handled:)
      let st = case is_handled {
        False -> {
          let store = st.store
          Agent(
            ..st,
            store: Store(
              ..store,
              meta: StoreMeta(..store.meta, unhandled_rejections: [
                Rejection(
                  promise: promise_h.id,
                  context: store.meta.async_context_mapping,
                ),
                ..store.meta.unhandled_rejections
              ]),
            ),
          )
        }
        True -> st
      }
      enqueue_reactions(st, reactions, reason, on_reject_handler)
    }
    _ -> st
  }
}

// §27.2.1.8 triggerpromisereactions
fn enqueue_reactions(
  st: Agent,
  reactions: List(PromiseReaction),
  arg: JsVal,
  pick: fn(PromiseReaction) -> ReactionHandler,
) -> Agent {
  list.fold(list.reverse(reactions), st, fn(st, r) {
    enqueue_job(
      st,
      ReactionJob(
        handler: pick(r),
        arg:,
        resolve: r.child_resolve,
        reject: r.child_reject,
        snapshot: r.snapshot,
      ),
    )
  })
}

fn on_fulfill_handler(r: PromiseReaction) -> ReactionHandler {
  r.on_fulfill
}

fn on_reject_handler(r: PromiseReaction) -> ReactionHandler {
  r.on_reject
}

// §27.2.1.3.2 promise resolve functions steps 7-16
pub fn promise_resolve(
  st: Agent,
  promise_h: Handle,
  resolution: JsVal,
) -> Agent {
  case classify(resolution) {
    KHandle(h) if h == promise_h -> {
      let #(e, st) =
        rt_val.new_error(st, TypeError, "Chaining cycle detected for promise")
      promise_reject(st, promise_h, e)
    }
    KHandle(h) -> resolve_with_handle(st, promise_h, resolution, h)
    _ -> fulfill_promise(st, promise_h, resolution)
  }
}

fn resolve_with_handle(
  st: Agent,
  promise_h: Handle,
  resolution: JsVal,
  h: Handle,
) -> Agent {
  let cell = rt_store.cell_get(st, h)
  use <- or_adopted(st, promise_h, h, cell)
  case cell {
    SObject(..) | types.SShapedObject(..) -> {
      let #(outcome, st) =
        rt_call.try_run(st, fn(st) {
          rt_obj.get_prop(st, resolution, StringKey(names.then))
        })
      case outcome {
        ThrowCompletion(e) -> promise_reject(st, promise_h, e)
        NormalCompletion(then_val) ->
          case is_callable(st, then_val) {
            False -> fulfill_promise(st, promise_h, resolution)
            True -> {
              let snapshot = async_context(st)
              let #(job, st) =
                thenable_job(st, resolution, then_val, promise_h, snapshot)
              enqueue_job(st, job)
            }
          }
      }
    }
    _ -> fulfill_promise(st, promise_h, resolution)
  }
}

fn thenable_job(
  st: Agent,
  thenable: JsVal,
  then_fn: JsVal,
  promise_h: Handle,
  snapshot: JsVal,
) -> #(Job, Agent) {
  let #(ResolvingFunctions(resolve_h, reject_h), st) =
    alloc_resolving_fns(st, promise_h)
  let resolve = mk_object(resolve_h)
  let reject = mk_object(reject_h)
  #(ResolveThenableJob(thenable:, then_fn:, resolve:, reject:, snapshot:), st)
}

// a promise of the engine's own is a thenable that needs no function objects
fn or_adopted(
  st: Agent,
  promise_h: Handle,
  h: Handle,
  cell: Cell,
  otherwise: fn() -> Agent,
) -> Agent {
  case cell {
    SObject(kind: PromiseObj(..), proto: Some(proto), props:, ..)
      if proto == st.realm.promise.prototype
    ->
      case prop_map.has_key(props, names.then), intrinsic_then(st) {
        False, Some(then_fn) -> {
          let snapshot = async_context(st)
          enqueue_job(
            st,
            AdoptJob(promise: h, by: promise_h, then_fn:, snapshot:),
          )
        }
        _, _ -> otherwise()
      }
    _ -> otherwise()
  }
}

/// the then method, if calling it on a promise that is_plain runs none of the
/// program's code before a job does
pub fn intrinsic_then(st: Agent) -> Option(JsVal) {
  let pair = st.realm.promise
  let token = types.PromiseN(types.PromiseThen)
  case st.store.meta.promise_hook, common.species_intact(st, pair) {
    None, True -> iteration.engine_method(st, pair.prototype, names.then, token)
    _, _ -> None
  }
}

/// a promise that gets then and constructor from the engine's own prototype
pub fn is_plain(st: Agent, promise_h: Handle) -> Bool {
  is_plain_cell(st, rt_store.cell_get(st, promise_h))
}

fn is_plain_cell(st: Agent, cell: Cell) -> Bool {
  case cell {
    SObject(kind: PromiseObj(..), proto: Some(proto), props:, ..) ->
      proto == st.realm.promise.prototype
      && {
        prop_map.is_empty(props)
        || !prop_map.has_key(props, names.constructor)
        && !prop_map.has_key(props, names.then)
      }
    _ -> False
  }
}

// §27.2.4.7.1 promiseresolve, where what looking for v's constructor throws
// rejects the promise
pub fn promise_resolve_static(st: Agent, v: JsVal) -> #(Handle, Agent) {
  case resolved_to(st, v, None) {
    #(NormalCompletion(h), st) -> #(h, st)
    #(ThrowCompletion(e), st) -> {
      let #(h, st) = new_promise(st)
      #(h, promise_reject(st, h, e))
    }
  }
}

// §27.2.5.4.1 performpromisethen
pub fn promise_then(
  st: Agent,
  promise_h: Handle,
  on_fulfilled: JsVal,
  on_rejected: JsVal,
) -> #(Handle, Agent) {
  let #(child_h, st) = new_promise_from(st, Some(promise_h))
  let child = mk_object(child_h)
  #(
    child_h,
    perform_then(st, promise_h, on_fulfilled, on_rejected, child, child),
  )
}

pub fn perform_then(
  st: Agent,
  promise_h: Handle,
  on_fulfilled: JsVal,
  on_rejected: JsVal,
  resolve: JsVal,
  reject: JsVal,
) -> Agent {
  let fulfill_handler = to_handler(st, on_fulfilled, IdentityPassThrough)
  let reject_handler = to_handler(st, on_rejected, ThrowerPassThrough)
  perform_then_handlers(
    st,
    promise_h,
    fulfill_handler,
    reject_handler,
    resolve,
    reject,
  )
}

// §27.7.5.3 await; always enqueues
pub fn await(st: Agent, data_h: Handle, awaited: JsVal) -> Agent {
  let target = mk_object(data_h)
  case st.store.meta.promise_hook {
    None ->
      react(
        st,
        awaited,
        IdentityPassThrough,
        ThrowerPassThrough,
        target,
        target,
      )
    Some(_) -> watched_await(st, data_h, awaited)
  }
}

// like v8, makes the promises that are left out when nothing can see them: the
// awaited one even for a plain value, and one that stands for the wait
fn watched_await(st: Agent, data_h: Handle, awaited: JsVal) -> Agent {
  let waiting = case rt_store.cell_get(st, data_h) {
    SAsyncContext(promise:, ..) -> Some(promise)
    SAsyncGen(front: [request, ..], ..) -> settled_by(st, request.resolve)
    _ -> None
  }
  let target = mk_object(data_h)
  case resolved_to(st, awaited, waiting) {
    #(NormalCompletion(h), st) -> {
      let #(promise, st) = new_promise_from(st, Some(h))
      let on_fulfill = Watched(promise:, handler: IdentityPassThrough)
      let on_reject = Watched(promise:, handler: ThrowerPassThrough)
      perform_then_handlers(st, h, on_fulfill, on_reject, target, target)
    }
    #(ThrowCompletion(e), st) -> settle(st, target, Reject, e)
  }
}

// reacts to the promise that value is or would be wrapped in
fn react(
  st: Agent,
  value: JsVal,
  on_fulfill: ReactionHandler,
  on_reject: ReactionHandler,
  resolve: JsVal,
  reject: JsVal,
) -> Agent {
  case rt_val.is_object(value) {
    True ->
      case resolved_to(st, value, None) {
        #(NormalCompletion(h), st) ->
          perform_then_handlers(st, h, on_fulfill, on_reject, resolve, reject)
        #(ThrowCompletion(e), st) -> settle(st, reject, Reject, e)
      }
    // nobody else would ever see that promise
    False -> {
      let snapshot = async_context(st)
      enqueue_job(
        st,
        ReactionJob(
          handler: on_fulfill,
          arg: value,
          resolve:,
          reject:,
          snapshot:,
        ),
      )
    }
  }
}

// §27.2.4.7.1 promiseresolve, which asks a promise for its constructor
fn resolved_to(
  st: Agent,
  value: JsVal,
  parent: Option(Handle),
) -> #(Completion(Handle), Agent) {
  case classify(value) {
    KHandle(h) -> {
      let cell = rt_store.cell_get(st, h)
      let pair = st.realm.promise
      let ours = mk_object(pair.constructor)
      let is_ours =
        is_plain_cell(st, cell) && common.constructor_intact(st, pair)
      case cell {
        _ if is_ours -> #(NormalCompletion(h), st)
        SObject(kind: PromiseObj(..), ..) -> {
          let #(constructor, st) =
            rt_call.try_run(st, fn(st) {
              rt_obj.get_prop(st, value, StringKey(names.constructor))
            })
          case constructor {
            NormalCompletion(c) if c == ours -> #(NormalCompletion(h), st)
            NormalCompletion(_) -> wrapped(st, value, parent)
            ThrowCompletion(e) -> #(ThrowCompletion(e), st)
          }
        }
        _ -> wrapped(st, value, parent)
      }
    }
    _ -> wrapped(st, value, parent)
  }
}

fn wrapped(
  st: Agent,
  value: JsVal,
  parent: Option(Handle),
) -> #(Completion(Handle), Agent) {
  let #(h, st) = new_promise_from(st, parent)
  #(NormalCompletion(h), promise_resolve(st, h, value))
}

fn perform_then_handlers(
  st: Agent,
  promise_h: Handle,
  fulfill_handler: ReactionHandler,
  reject_handler: ReactionHandler,
  resolve: JsVal,
  reject: JsVal,
) -> Agent {
  let snapshot = async_context(st)
  case promise_data(st, promise_h) {
    PromiseRecord(cell:, state: PromisePending(reactions:, turn:), ..) -> {
      let reaction =
        PromiseReaction(
          on_fulfill: fulfill_handler,
          on_reject: reject_handler,
          child_resolve: resolve,
          child_reject: reject,
          snapshot:,
        )
      let reactions = [reaction, ..reactions]
      let state = PromisePending(reactions:, turn:)
      set_promise(st, promise_h, cell, state, is_handled: True)
    }
    // whether a fulfilled one is handled is of no interest
    PromiseRecord(state: PromiseFulfilled(value), ..) ->
      enqueue_job(
        st,
        ReactionJob(
          handler: fulfill_handler,
          arg: value,
          resolve:,
          reject:,
          snapshot:,
        ),
      )
    PromiseRecord(cell:, state: PromiseRejected(reason) as state, is_handled:) -> {
      let st = set_promise(st, promise_h, cell, state, is_handled: True)
      let st = case is_handled {
        False -> untrack_rejection(st, promise_h)
        True -> st
      }
      enqueue_job(
        st,
        ReactionJob(
          handler: reject_handler,
          arg: reason,
          resolve:,
          reject:,
          snapshot:,
        ),
      )
    }
  }
}

fn to_handler(
  st: Agent,
  v: JsVal,
  otherwise: ReactionHandler,
) -> ReactionHandler {
  case is_callable(st, v) {
    True -> Handler(v)
    False -> otherwise
  }
}

// one further back stays listed, as handled, until the drain or a full gc
fn untrack_rejection(st: Agent, promise_h: Handle) -> Agent {
  let meta = st.store.meta
  case meta.unhandled_rejections {
    [newest, ..rest] if newest.promise == promise_h.id ->
      rt_store.with_meta(st, StoreMeta(..meta, unhandled_rejections: rest))
    _ -> st
  }
}

// §27.6.3.1 asyncgeneratorstart
pub fn asyncgen_start(
  st: Agent,
  machine: StateMachine,
  frame: Frame,
  _args: List(JsVal),
  locals: Locals,
) -> #(Handle, Agent) {
  asyncgen_new(
    st,
    rt_call.frame_active_func(frame),
    ResumeCompiled(machine:, resume_point: 0, locals:),
  )
}

pub fn asyncgen_new(
  st: Agent,
  callee: JsVal,
  resume: Resume,
) -> #(Handle, Agent) {
  let #(data, st) =
    rt_store.cell_new(
      st,
      SAsyncGen(state: AsyncGenSuspendedStart, resume:, front: [], back: []),
    )
  let proto = generator_prototype(st, callee, fn(r) { r.async_gen.prototype })
  alloc_shell(st, AsyncGeneratorObj(data:), Some(proto))
}

pub fn asyncgen_next(st: Agent, this: JsVal, value: JsVal) -> #(Handle, Agent) {
  asyncgen_method(st, this, GenNext, value)
}

pub fn asyncgen_return(
  st: Agent,
  this: JsVal,
  value: JsVal,
) -> #(Handle, Agent) {
  asyncgen_method(st, this, GenReturn, value)
}

pub fn asyncgen_throw(
  st: Agent,
  this: JsVal,
  exception: JsVal,
) -> #(Handle, Agent) {
  asyncgen_method(st, this, GenThrow, exception)
}

// brand check failure rejects the promise, never throws sync
fn asyncgen_method(
  st: Agent,
  this: JsVal,
  completion: GeneratorCompletion,
  value: JsVal,
) -> #(Handle, Agent) {
  let #(promise_h, st) = new_promise(st)
  case asyncgen_data_of(st, this) {
    None -> {
      let #(e, st) =
        rt_val.new_error(
          st,
          TypeError,
          "AsyncGenerator method called on incompatible receiver",
        )
      #(promise_h, promise_reject(st, promise_h, e))
    }
    Some(#(gen_h, ag)) -> {
      let promise = mk_object(promise_h)
      let req =
        AsyncGenRequest(completion:, value:, resolve: promise, reject: promise)
      let st = put_asyncgen(st, gen_h, enqueue_request(ag, req))
      let st = case ag.state {
        AsyncGenExecuting | AsyncGenAwaitingReturn -> st
        _ -> drain_queue(st, gen_h)
      }
      #(promise_h, st)
    }
  }
}

fn asyncgen_data_of(st: Agent, this: JsVal) -> Option(#(Handle, AsyncGenLive)) {
  case classify(this) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: AsyncGeneratorObj(data:), ..) ->
          Some(#(data, read_asyncgen(st, data)))
        _ -> None
      }
    _ -> None
  }
}

// §27.6.3.5 asyncgeneratorresumenext
fn drain_queue(st: Agent, gen_h: Handle) -> Agent {
  let ag = normalize_queue(read_asyncgen(st, gen_h))
  case ag.front {
    [] -> st
    [req, ..] ->
      case ag.state {
        AsyncGenExecuting | AsyncGenAwaitingReturn -> st
        AsyncGenCompleted ->
          case req.completion {
            GenNext -> {
              let st = put_asyncgen(st, gen_h, drop_head(ag))
              let st = fulfill_iter(st, req.resolve, mk_undefined(), done: True)
              drain_queue(st, gen_h)
            }
            GenThrow -> {
              let st = put_asyncgen(st, gen_h, drop_head(ag))
              let st = settle(st, req.reject, Reject, req.value)
              drain_queue(st, gen_h)
            }
            GenReturn -> {
              let st =
                put_asyncgen(st, gen_h, with_state(ag, AsyncGenAwaitingReturn))
              setup_return_await(st, gen_h, req.value, AwaitingReturnKind)
            }
          }
        AsyncGenSuspendedStart ->
          case req.completion {
            GenReturn | GenThrow -> {
              let st =
                put_asyncgen(st, gen_h, with_state(ag, AsyncGenCompleted))
              drain_queue(st, gen_h)
            }
            GenNext -> run_asyncgen_body(st, gen_h, ag, req, sent_start())
          }
        AsyncGenSuspendedYield ->
          case req.completion {
            GenNext ->
              run_asyncgen_body(st, gen_h, ag, req, #(sent_next, req.value))
            GenThrow ->
              run_asyncgen_body(st, gen_h, ag, req, #(sent_throw, req.value))
            GenReturn -> {
              let st =
                put_asyncgen(st, gen_h, with_state(ag, AsyncGenExecuting))
              setup_return_await(st, gen_h, req.value, ReturnUnwindKind)
            }
          }
      }
  }
}

// marks executing first so re-entrant calls enqueue
fn run_asyncgen_body(
  st: Agent,
  gen_h: Handle,
  ag: AsyncGenLive,
  req: AsyncGenRequest,
  sent: #(Int, JsVal),
) -> Agent {
  let st = put_asyncgen(st, gen_h, with_state(ag, AsyncGenExecuting))
  let #(step, st) = asyncgen_turn(st, ag.resume, sent)
  drive_asyncgen_step(st, gen_h, req, step)
}

fn asyncgen_turn(
  st: Agent,
  resume: Resume,
  sent: #(Int, JsVal),
) -> #(Step, Agent) {
  case st.call_depth >= limits.max_call_depth {
    True -> {
      let #(e, st) =
        rt_val.new_error(st, RangeError, "Maximum call stack size exceeded")
      #(StepThrow(e), st)
    }
    False -> {
      let st = rt_store.enter_call(st)
      let #(step, st) = apply_resume(st, resume, sent)
      #(step, rt_store.leave_call(st))
    }
  }
}

fn drive_asyncgen_step(
  st: Agent,
  gen_h: Handle,
  req: AsyncGenRequest,
  step: Step,
) -> Agent {
  case step {
    StepReturn(v) -> {
      let st = write_asyncgen(st, gen_h, complete_and_drop_head)
      let st = fulfill_iter(st, req.resolve, v, done: True)
      drain_queue(st, gen_h)
    }
    StepThrow(e) -> {
      let st = write_asyncgen(st, gen_h, complete_and_drop_head)
      let st = settle(st, req.reject, Reject, e)
      drain_queue(st, gen_h)
    }
    StepYield(value:, resume:) -> {
      let st =
        write_asyncgen(st, gen_h, fn(ag) {
          AsyncGenLive(..ag, resume:, state: AsyncGenSuspendedYield)
          |> drop_head
        })
      let st = fulfill_iter(st, req.resolve, value, done: False)
      drain_queue(st, gen_h)
    }
    StepAwait(value:, resume:) -> {
      let st = write_asyncgen(st, gen_h, fn(ag) { AsyncGenLive(..ag, resume:) })
      await(st, gen_h, value)
    }
  }
}

fn resume_asyncgen(st: Agent, gen_h: Handle, sent: #(Int, JsVal)) -> Agent {
  let ag = normalize_queue(read_asyncgen(st, gen_h))
  case ag.front {
    [] -> st
    [req, ..] -> redrive_asyncgen(st, gen_h, ag, req, sent)
  }
}

fn redrive_asyncgen(
  st: Agent,
  gen_h: Handle,
  ag: AsyncGenLive,
  req: AsyncGenRequest,
  sent: #(Int, JsVal),
) -> Agent {
  let #(step, st) = asyncgen_turn(st, ag.resume, sent)
  drive_asyncgen_step(st, gen_h, req, step)
}

pub fn asyncgen_resume(
  st: Agent,
  gen_h: Handle,
  is_throw is_throw: Bool,
  kind kind: AsyncGenResumeKind,
  settled settled: JsVal,
) -> Agent {
  let ag = normalize_queue(read_asyncgen(st, gen_h))
  case ag.front {
    [] -> st
    [req, ..] ->
      case kind, is_throw {
        AwaitingReturnKind, _ -> {
          let st = put_asyncgen(st, gen_h, complete_and_drop_head(ag))
          let st = case is_throw {
            False -> fulfill_iter(st, req.resolve, settled, done: True)
            True -> settle(st, req.reject, Reject, settled)
          }
          drain_queue(st, gen_h)
        }
        ReturnUnwindKind, True ->
          redrive_asyncgen(st, gen_h, ag, req, #(sent_throw, settled))
        ReturnUnwindKind, False ->
          redrive_asyncgen(st, gen_h, ag, req, #(sent_return, settled))
      }
  }
}

fn setup_return_await(
  st: Agent,
  gen_h: Handle,
  awaited: JsVal,
  kind: AsyncGenResumeKind,
) -> Agent {
  case resolved_to(st, awaited, None) {
    #(ThrowCompletion(e), st) ->
      asyncgen_resume(st, gen_h, is_throw: True, kind:, settled: e)
    #(NormalCompletion(promise_h), st) -> {
      let #(on_fulfill, st) =
        alloc_asyncgen_resume(st, gen_h, is_throw: False, kind:)
      let #(on_reject, st) =
        alloc_asyncgen_resume(st, gen_h, is_throw: True, kind:)
      perform_then_handlers(
        st,
        promise_h,
        Handler(mk_object(on_fulfill)),
        Handler(mk_object(on_reject)),
        mk_undefined(),
        mk_undefined(),
      )
    }
  }
}

fn fulfill_iter(
  st: Agent,
  resolve: JsVal,
  value: JsVal,
  done done: Bool,
) -> Agent {
  let #(result_h, st) = alloc_iter_result(st, value, done)
  settle(st, resolve, Fulfil, mk_object(result_h))
}

type AsyncGenLive {
  AsyncGenLive(
    state: AsyncGenState,
    resume: Resume,
    front: List(AsyncGenRequest),
    back: List(AsyncGenRequest),
  )
}

fn read_asyncgen(st: Agent, gen_h: Handle) -> AsyncGenLive {
  case rt_store.cell_get(st, gen_h) {
    SAsyncGen(state:, resume:, front:, back:) ->
      AsyncGenLive(state:, resume:, front:, back:)
    _ -> panic as "rt_async: Handle is not an SAsyncGen cell (engine invariant)"
  }
}

fn encode_asyncgen(ag: AsyncGenLive) -> Cell {
  SAsyncGen(state: ag.state, resume: ag.resume, front: ag.front, back: ag.back)
}

// re-reads the live cell so re-entrant enqueues are not lost
fn write_asyncgen(
  st: Agent,
  gen_h: Handle,
  update: fn(AsyncGenLive) -> AsyncGenLive,
) -> Agent {
  put_asyncgen(st, gen_h, update(read_asyncgen(st, gen_h)))
}

fn put_asyncgen(st: Agent, gen_h: Handle, ag: AsyncGenLive) -> Agent {
  rt_store.cell_set(st, gen_h, encode_asyncgen(ag))
}

fn normalize_queue(ag: AsyncGenLive) -> AsyncGenLive {
  case ag.front, ag.back {
    [], [_, ..] -> AsyncGenLive(..ag, front: list.reverse(ag.back), back: [])
    _, _ -> ag
  }
}

fn enqueue_request(ag: AsyncGenLive, req: AsyncGenRequest) -> AsyncGenLive {
  AsyncGenLive(..ag, back: [req, ..ag.back])
}

fn with_state(ag: AsyncGenLive, s: AsyncGenState) -> AsyncGenLive {
  AsyncGenLive(..ag, state: s)
}

fn drop_head(ag: AsyncGenLive) -> AsyncGenLive {
  let ag = normalize_queue(ag)
  case ag.front {
    [_, ..rest] -> AsyncGenLive(..ag, front: rest)
    [] -> ag
  }
}

fn complete_and_drop_head(ag: AsyncGenLive) -> AsyncGenLive {
  ag |> drop_head |> with_state(AsyncGenCompleted)
}

fn first_arg(args: List(JsVal)) -> JsVal {
  case args {
    [v, ..] -> v
    [] -> mk_undefined()
  }
}

// §27.7.5.1 asyncfunctionstart
pub fn start(
  st: Agent,
  machine: StateMachine,
  _frame: Frame,
  _args: List(JsVal),
  locals: Locals,
) -> #(Handle, Agent) {
  run(st, ResumeCompiled(machine:, resume_point: 0, locals:))
}

pub fn reject(st: Agent, reason: JsVal) -> #(Handle, Agent) {
  let #(promise_h, st) = new_promise(st)
  let st = promise_reject(st, promise_h, reason)
  #(promise_h, st)
}

pub fn run(st: Agent, resume: Resume) -> #(Handle, Agent) {
  let #(ahead, st) = promise_ahead(st)
  let #(step, st) = apply_resume(st, resume, sent_start())
  started(st, ahead, step)
}

/// an async function's promise is made when it first waits or ends, except for a
/// promise hook, which has to hear of it before anything that the function does
pub fn promise_ahead(st: Agent) -> #(Option(Handle), Agent) {
  case st.store.meta.promise_hook {
    None -> #(None, st)
    Some(_) -> {
      let #(h, st) = new_promise(st)
      #(Some(h), st)
    }
  }
}

/// the promise of an async function that got as far as step without waiting
pub fn started(
  st: Agent,
  ahead: Option(Handle),
  step: Step,
) -> #(Handle, Agent) {
  case ahead {
    None -> first_step(st, step)
    Some(h) -> #(h, drive_async_step(st, None, h, step))
  }
}

fn first_step(st: Agent, step: Step) -> #(Handle, Agent) {
  let state = case step {
    StepReturn(v) ->
      case rt_val.is_object(v) {
        True -> unsettled
        False -> PromiseFulfilled(v)
      }
    StepThrow(_) | StepAwait(..) | StepYield(..) -> unsettled
  }
  let kind = PromiseObj(state:, is_handled: False)
  let #(h, st) = alloc_shell(st, kind, Some(st.realm.promise.prototype))
  case state {
    PromiseFulfilled(_) -> #(h, st)
    PromisePending(..) | PromiseRejected(_) -> #(
      h,
      drive_async_step(st, None, h, step),
    )
  }
}

fn drive_async_step(
  st: Agent,
  ctx: Option(Handle),
  promise_h: Handle,
  step: Step,
) -> Agent {
  case step {
    StepReturn(v) -> promise_resolve(st, promise_h, v)
    StepThrow(e) -> promise_reject(st, promise_h, e)
    StepAwait(value:, resume:) -> {
      let context = SAsyncContext(resume:, promise: promise_h)
      let #(ctx_h, st) = case ctx {
        Some(h) -> #(h, rt_store.cell_set(st, h, context))
        None -> rt_store.cell_new(st, context)
      }
      await(st, ctx_h, value)
    }
    StepYield(..) ->
      panic as "rt_async: plain async function body produced a yield step"
  }
}

// §27.2.1.3.2 promise resolve functions. A promise settles once, and resolving it
// with an object starts a new turn, so each pair of functions works just once
pub fn promise_resolve_fn(
  st: Agent,
  promise_h: Handle,
  turn: Int,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let value = first_arg(args)
  let st = case promise_data(st, promise_h) {
    PromiseRecord(
      cell:,
      state: PromisePending(reactions:, turn: now),
      is_handled:,
    )
      if now == turn
    ->
      case rt_val.is_object(value) {
        False -> fulfill_promise(st, promise_h, value)
        True -> {
          // looking for its then method can run anything
          let state = PromisePending(reactions:, turn: turn + 1)
          set_promise(st, promise_h, cell, state, is_handled:)
          |> promise_resolve(promise_h, value)
        }
      }
    _ -> st
  }
  #(mk_undefined(), st)
}

// §27.2.1.3.1 promise reject functions
pub fn promise_reject_fn(
  st: Agent,
  promise_h: Handle,
  turn: Int,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let st = case promise_data(st, promise_h).state {
    PromisePending(turn: now, ..) if now == turn ->
      promise_reject(st, promise_h, first_arg(args))
    _ -> st
  }
  #(mk_undefined(), st)
}
