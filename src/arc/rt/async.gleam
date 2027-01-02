import arc/bytecode/error_kind.{RangeError, TypeError}
import arc/bytecode/names
import arc/internal/tree_array.{type TreeArray}
import arc/internal/unsafe
import arc/rt/builtins/common
import arc/rt/bytecode.{ParkedStart}
import arc/rt/call.{
  type Completion, type Frame, NormalCompletion, ThrowCompletion, try_call,
} as rt_call
import arc/rt/gather
import arc/rt/gc as rt_gc
import arc/rt/inspect as rt_inspect
import arc/rt/integrity
import arc/rt/limits
import arc/rt/obj as rt_obj
import arc/rt/prop_map
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type AsyncGenRequest, type AsyncGenResumeKind, type AsyncGenState,
  type AsyncWaiter, type Cell, type GatherKind, type GenStep, type GenTaken,
  type GeneratorBody, type GeneratorCompletion, type Handle, type Job,
  type JobQueue, type JsVal, type Locals, type NativeToken, type PromiseReaction,
  type PromiseState, type ReactionHandler, type Resume, type SabOwner,
  type StateMachine, type Step, type WaiterRef, AdoptJob, AfterwardsReaction,
  Agent, AsyncGenAwaitingReturn, AsyncGenCompleted, AsyncGenExecuting,
  AsyncGenRequest, AsyncGenResume, AsyncGenSuspendedStart,
  AsyncGenSuspendedYield, AsyncGeneratorObj, AsyncWaiter, AwaitingReturnKind,
  BodyEnded, BodyRuns, BodyWaits, CallJob, CatchReaction, CleanupJob,
  DataProperty, Ends, FinallyReaction, FulfilledJob, GatherErrors, GatherJob,
  GatherOutcomes, GatherReaction, GatherReason, GatherValue, GatherValues,
  GenNext, GenReturn, GenTaken, GenThrow, GeneratorObj, Handler, HandsOn,
  HostJob, IdentityPassThrough, KHandle, LoopReaction, LoopRequest, LoopStep,
  LoopValueReaction, PassReaction, PromiseFinallyThrower,
  PromiseFinallyValueThunk, PromiseFulfilled, PromiseN, PromiseObj,
  PromisePending, PromiseReaction, PromiseRejectFn, PromiseRejected,
  PromiseResolveFn, RejectedJob, Rejection, RelayJob, ResolveThenableJob,
  ResumeCompiled, ReturnUnwindKind, SAsyncContext, SAsyncGen, SGenerator,
  SObject, SPromise, StepAwait, StepHandOn, StepReturn, StepThrow, StepYield,
  Store, StoreMeta, SuspendedFrame, ThenReaction, ThrowerPassThrough, Yields,
  classify, job_queue_new, job_queue_pop, job_queue_push, job_queue_to_list,
  mk_bool, mk_object, mk_string, mk_undefined,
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
    SuspendedFrame(..) -> st.store.ops.resume_frame(st, resume, sent)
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
  use <- rt_store.with_room(st)
  finish_drain(drain_jobs(st, report_thrown))
}

/// whether a drain and a gc would both find nothing to do
pub fn is_at_rest(st: Agent) -> Bool {
  case st.store.meta {
    StoreMeta(
      waiters: [],
      unhandled_rejections: [],
      held_for_job: types.NothingHeld,
      ..,
    ) ->
      job_queue_pop(st.store.microtasks) == None && !rt_gc.is_wanted_at_rest(st)
    _ -> False
  }
}

// what to do with an error no js can catch: one from a FinalizationRegistry's
// callback, from a queued call or from a host's own job
pub type Thrown =
  fn(Agent, JsVal) -> Agent

// drain, leaving unhandled rejections listed for `take_unhandled`
pub fn drain_only(st: Agent, thrown: Thrown) -> Agent {
  use <- rt_store.with_room(st)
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
    [] -> st.store.ops.resume_turns(st)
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
    FulfilledJob(
      pass_reaction(mk_object(w.promise), async_context(st)),
      value: wait_result_js(Woken),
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
      case promise_data(st, promise) {
        PromiseRecord(state: PromiseRejected(reason), is_handled: False, ..) -> [
          Unhandled(promise: mk_object(promise), reason:, context:),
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
      case kept_cell(st, h), side {
        SPromise(..), Fulfil | SObject(kind: PromiseObj(..), ..), Fulfil ->
          promise_resolve(st, h, value)
        SPromise(..), Reject | SObject(kind: PromiseObj(..), ..), Reject ->
          promise_reject(st, h, value)
        SAsyncContext(resume:, promise:), Fulfil ->
          case st.store.ops.resume_async(st, h, resume, promise, value) {
            Some(st) -> st
            None -> async_turn(st, h, resume, promise, side, value)
          }
        SAsyncContext(resume:, promise:), Reject ->
          async_turn(st, h, resume, promise, side, value)
        SAsyncGen(resume:, ..), Fulfil -> go_on(st, h, resume, value)
        SAsyncGen(..), Reject -> {
          use st <- resume_from_job(st)
          resume_asyncgen(st, h, sent_of(side, value))
        }
        _, _ -> call_settle(st, target, [value])
      }
    _ -> call_settle(st, target, [value])
  }
}

fn async_turn(
  st: Agent,
  context: Handle,
  resume: Resume,
  promise: Handle,
  side: Side,
  value: JsVal,
) -> Agent {
  use st <- resume_from_job(st)
  let #(step, st) = apply_resume(st, resume, sent_of(side, value))
  drive_async_step(st, Some(context), promise, step)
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
    FulfilledJob(reaction:, value: _) | RejectedJob(reaction:, reason: _) ->
      reaction_context(reaction)
    ResolveThenableJob(snapshot:, ..)
    | AdoptJob(snapshot:, ..)
    | CallJob(snapshot:, ..) -> snapshot
    GatherJob(..) | RelayJob(..) -> mk_undefined()
    CleanupJob(..) | HostJob(..) -> outer
  }
  case snapshot == outer {
    True -> execute_job(st, job, thrown)
    False ->
      set_async_context(st, snapshot)
      |> execute_job(job, thrown)
      |> set_async_context(outer)
  }
}

fn execute_job(st: Agent, job: Job, thrown: Thrown) -> Agent {
  case job {
    FulfilledJob(reaction:, value:) ->
      case reaction {
        PassReaction(target:) -> settle(st, target, Fulfil, value)
        ThenReaction(fun:, child:) ->
          settle_with_result(st, fun, value, child, child)
        CatchReaction(fun: _, child:) -> settle(st, child, Fulfil, value)
        FinallyReaction(fun:, child:) ->
          run_finally(st, fun, fulfills: True, value:, child:)
        AfterwardsReaction(fulfills: True, value:, child:) ->
          settle(st, child, Fulfil, value)
        AfterwardsReaction(fulfills: False, value: reason, child:) ->
          settle(st, child, Reject, reason)
        GatherReaction(into:, index:) ->
          settle_gathered(gather.add(st, into, index, True, value))
        LoopReaction(context:, done:, snapshot: _) -> {
          let step = unsafe.coerce(LoopStep(done:, value:))
          settle(st, mk_object(context), Fulfil, step)
        }
        LoopValueReaction(context:, done:, iterator: _, snapshot:) ->
          give_loop(st, context, value, done, snapshot)
        PromiseReaction(on_fulfill:, child_resolve:, child_reject:, ..) ->
          handle(st, on_fulfill, value, child_resolve, child_reject)
      }
    RejectedJob(reaction:, reason:) ->
      case reaction {
        PassReaction(target:)
        | ThenReaction(fun: _, child: target)
        | AfterwardsReaction(fulfills: _, value: _, child: target) ->
          settle(st, target, Reject, reason)
        CatchReaction(fun:, child:) ->
          settle_with_result(st, fun, reason, child, child)
        FinallyReaction(fun:, child:) ->
          run_finally(st, fun, fulfills: False, value: reason, child:)
        GatherReaction(into:, index:) ->
          settle_gathered(gather.add(st, into, index, False, reason))
        LoopReaction(context:, done: _, snapshot: _) ->
          settle(st, mk_object(context), Reject, reason)
        LoopValueReaction(context:, done:, iterator:, snapshot:) ->
          value_rejected(st, context, done, iterator, snapshot, reason)
        PromiseReaction(on_reject:, child_resolve:, child_reject:, ..) ->
          handle(st, on_reject, reason, child_resolve, child_reject)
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
    RelayJob(fulfills:, value:, child: by, then_fn:) -> {
      use <- option.lazy_unwrap(relay(st, fulfills, value, by))
      let #(promise, st) = new_promise(st)
      let side = case fulfills {
        True -> Fulfil
        False -> Reject
      }
      let st = settle(st, mk_object(promise), side, value)
      let snapshot = mk_undefined()
      execute_job(st, AdoptJob(promise:, by:, then_fn:, snapshot:), thrown)
    }
    GatherJob(kind:, promise:, values:) ->
      settle_gathered(gather.all_fulfilled(st, kind, promise, values))
    CleanupJob(callback:, held:) ->
      try_call(st, callback, mk_undefined(), [held]) |> handing(thrown)
    CallJob(callback:, snapshot: _) ->
      try_call(st, callback, mk_undefined(), []) |> handing(thrown)
    HostJob(run:) ->
      rt_call.try_run(st, fn(st) { #(mk_undefined(), run(st)) })
      |> handing(thrown)
  }
}

fn handle(
  st: Agent,
  handler: ReactionHandler,
  arg: JsVal,
  resolve: JsVal,
  reject: JsVal,
) -> Agent {
  case handler {
    IdentityPassThrough -> settle(st, resolve, Fulfil, arg)
    ThrowerPassThrough -> settle(st, reject, Reject, arg)
    GatherValue(into:, index:) ->
      settle_gathered(gather.add(st, into, index, True, arg))
    GatherReason(into:, index:) ->
      settle_gathered(gather.add(st, into, index, False, arg))
    Handler(fun) -> settle_with_result(st, fun, arg, resolve, reject)
  }
}

fn settle_with_result(
  st: Agent,
  fun: JsVal,
  arg: JsVal,
  resolve: JsVal,
  reject: JsVal,
) -> Agent {
  case try_call(st, fun, mk_undefined(), [arg]) {
    #(NormalCompletion(v), st) -> settle(st, resolve, Fulfil, v)
    #(ThrowCompletion(e), st) -> settle(st, reject, Reject, e)
  }
}

// §27.2.5.3.1 and §27.2.5.3.2
fn run_finally(
  st: Agent,
  fun: JsVal,
  fulfills fulfills: Bool,
  value value: JsVal,
  child child: JsVal,
) -> Agent {
  case try_call(st, fun, mk_undefined(), []) {
    #(NormalCompletion(result), st) ->
      after_finally(st, result, fulfills:, value:, child:)
    #(ThrowCompletion(e), st) -> settle(st, child, Reject, e)
  }
}

/// steps 2 and on of both. Called by name from arc_interp_thread_ffi
pub fn after_finally(
  st: Agent,
  result: JsVal,
  fulfills fulfills: Bool,
  value value: JsVal,
  child child: JsVal,
) -> Agent {
  use <- option.lazy_unwrap(relays(st, result, fulfills, value, child))
  let ended = rt_call.try_run(st, waiting_for(_, result, fulfills:, value:))
  case ended {
    #(NormalCompletion(promise), st) -> settle(st, child, Fulfil, promise)
    #(ThrowCompletion(e), st) -> settle(st, child, Reject, e)
  }
}

@external(erlang, "arc_rt_async_ffi", "relays")
fn relays(
  st: Agent,
  result: JsVal,
  fulfills: Bool,
  value: JsVal,
  child: JsVal,
) -> Option(Agent)

@external(erlang, "arc_rt_async_ffi", "relay")
fn relay(
  st: Agent,
  fulfills: Bool,
  value: JsVal,
  child: Handle,
) -> Option(Agent)

// a promise of that value or reason once result has settled
fn waiting_for(
  st: Agent,
  result: JsVal,
  fulfills fulfills: Bool,
  value value: JsVal,
) -> #(JsVal, Agent) {
  let #(waits_for, st) = case resolved_to(st, result) {
    #(NormalCompletion(promise), st) -> #(promise, st)
    #(ThrowCompletion(e), st) -> rt_store.throw(st, e)
  }
  case
    is_plain(st, waits_for)
    && async_context(st) == mk_undefined()
    && option.is_some(intrinsic_then(st))
  {
    True -> {
      let #(promise, st) = new_promise(st)
      let promise = mk_object(promise)
      let reaction = AfterwardsReaction(fulfills:, value:, child: promise)
      #(promise, add_reaction(st, waits_for, reaction))
    }
    False -> {
      let token = case fulfills {
        True -> PromiseN(PromiseFinallyValueThunk(value))
        False -> PromiseN(PromiseFinallyThrower(value))
      }
      let #(thunk, st) = common.alloc_native_closure(st, token, 0)
      rt_call.call_method(st, mk_object(waits_for), names.then, [thunk])
    }
  }
}

/// what reacts to a promise and settles others, in as few words as it can be kept in
fn reaction(
  on_fulfill: ReactionHandler,
  on_reject: ReactionHandler,
  child_resolve: JsVal,
  child_reject: JsVal,
  snapshot: JsVal,
) -> PromiseReaction {
  let fits = snapshot == mk_undefined() && child_resolve == child_reject
  case on_fulfill, on_reject {
    Handler(fun:), ThrowerPassThrough if fits ->
      ThenReaction(fun:, child: child_resolve)
    IdentityPassThrough, Handler(fun:) if fits ->
      CatchReaction(fun:, child: child_resolve)
    IdentityPassThrough, ThrowerPassThrough if fits ->
      PassReaction(target: child_resolve)
    GatherValue(into:, index:), ThrowerPassThrough
    | GatherValue(into:, index:), GatherReason(..)
      if fits
    -> GatherReaction(into:, index:)
    _, _ ->
      PromiseReaction(
        on_fulfill:,
        on_reject:,
        child_resolve:,
        child_reject:,
        snapshot:,
      )
  }
}

fn pass_reaction(target: JsVal, snapshot: JsVal) -> PromiseReaction {
  reaction(IdentityPassThrough, ThrowerPassThrough, target, target, snapshot)
}

fn reaction_context(reaction: PromiseReaction) -> JsVal {
  case reaction {
    PromiseReaction(snapshot:, ..)
    | LoopReaction(snapshot:, ..)
    | LoopValueReaction(snapshot:, ..) -> snapshot
    ThenReaction(..)
    | CatchReaction(..)
    | FinallyReaction(..)
    | AfterwardsReaction(..)
    | PassReaction(..)
    | GatherReaction(..) -> mk_undefined()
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
  let is_quick =
    kind != GatherErrors
    && async_context(st) == mk_undefined()
    && makes_promises(st)
  case values {
    [] -> settle_gathered(gather.of_none(st, kind, promise))
    _ if is_quick -> gather.at_once(st, kind, promise, values)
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

/// the last of them has been fulfilled. Called by name from arc_rt_gather_ffi
pub fn gather_ends(
  st: Agent,
  kind: GatherKind,
  promise: Handle,
  values: TreeArray(JsVal),
) -> Agent {
  settle_gathered(gather.finish(st, kind, promise, values))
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
      elements: types.NoElements,
      extensible: integrity.True,
    ),
  )
}

// §27.5.3.2 generatorvalidate
pub fn validate_generator(st: Agent, this: JsVal) -> Handle {
  let generator = {
    use h <- option.then(rt_val.handle_of(this))
    case rt_store.cell_get(st, h) {
      SObject(kind: GeneratorObj(..), ..) -> Some(h)
      _ -> None
    }
  }
  use <- option.lazy_unwrap(generator)
  rt_val.throw_type_error(
    st,
    "Generator.prototype method called on incompatible receiver",
  )
}

fn generator_body(st: Agent, gen_h: Handle) -> GeneratorBody {
  let assert SObject(kind: GeneratorObj(body:), ..) =
    rt_store.cell_get(st, gen_h)
    as "rt_async: no generator at this handle (engine invariant)"
  body
}

/// called by name from arc_rt_generators_ffi too
pub fn set_generator_body(
  st: Agent,
  gen_h: Handle,
  body: GeneratorBody,
) -> Agent {
  use cell <- rt_store.cell_update(st, gen_h)
  let assert SObject(..) = cell
    as "rt_async: no generator at this handle (engine invariant)"
  SObject(..cell, kind: GeneratorObj(body:))
}

// its body returned or threw
pub fn end_generator(st: Agent, gen_h: Handle) -> Agent {
  set_generator_body(st, gen_h, BodyEnded)
}

// its body has yet to run, past the parameters
fn is_at_start(resume: Resume) -> Bool {
  case resume {
    ResumeCompiled(resume_point:, ..) -> resume_point == 0
    SuspendedFrame(parked:, ..) -> parked == ParkedStart
  }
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

// also called by name from threaded code
pub fn gen_new(st: Agent, callee: JsVal, resume: Resume) -> #(Handle, Agent) {
  let proto = generator_prototype(st, callee, fn(r) { r.generator.prototype })
  rt_store.cell_new(st, SGenerator(proto:, body: BodyWaits(resume:)))
}

// §10.1.14 getprototypefromconstructor
fn generator_prototype(
  st: Agent,
  callee: JsVal,
  intrinsic: fn(types.Realm) -> Handle,
) -> Handle {
  case classify(callee) {
    KHandle(fn_h) ->
      case rt_obj.ordinary_own_property(st, fn_h, names.prototype) {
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
  let #(step, st) = gen_step(st, gen_h, sent)
  iter_result_of(st, step)
}

/// what a step of a generator came to
fn iter_result_of(st: Agent, step: GenStep) -> #(Handle, Agent) {
  case step {
    Yields(v) -> alloc_iter_result(st, v, False)
    Ends(v) -> alloc_iter_result(st, v, True)
    HandsOn(result) -> {
      let assert Some(h) = rt_val.handle_of(result)
        as "rt_async: yield* handed on what is not an object"
      #(h, st)
    }
  }
}

@external(erlang, "arc_rt_generators_ffi", "step")
pub fn gen_step(st: Agent, gen_h: Handle, sent: JsVal) -> #(GenStep, Agent)

/// called by name from arc_rt_generators_ffi
pub fn gen_step_general(
  st: Agent,
  gen_h: Handle,
  sent: JsVal,
) -> #(GenStep, Agent) {
  case generator_body(st, gen_h) {
    BodyEnded -> #(Ends(mk_undefined()), st)
    BodyRuns -> rt_val.throw_type_error(st, "Generator is already running")
    BodyWaits(resume:) ->
      case
        st.store.ops.take_from_generator(st, gen_h, resume, sent, [], 0, 1, 0)
      {
        Some(#(GenTaken(end: Some(step), ..), st)) -> #(step, st)
        Some(#(GenTaken(values:, end: None, ..), st)) -> {
          let assert [value] = values as "rt_async: one step takes one value"
          #(Yields(value), st)
        }
        None -> gen_resume(st, gen_h, resume, #(sent_next, sent))
      }
  }
}

/// Steps of a generator that runs ahead of what is done with its values, when nobody can
/// tell. They go onto `values`, of which there are `count`. It stops when that is `most`,
/// or once a cell has got the id `until`
pub fn gen_take(
  st: Agent,
  gen_h: Handle,
  onto values: List(JsVal),
  count count: Int,
  up_to most: Int,
  until id: Int,
) -> #(GenTaken, Agent) {
  let taken = case generator_body(st, gen_h) {
    BodyWaits(resume:) ->
      st.store.ops.take_from_generator(
        st,
        gen_h,
        resume,
        mk_undefined(),
        values,
        count,
        most,
        id,
      )
    BodyEnded | BodyRuns -> None
  }
  use <- option.lazy_unwrap(taken)
  case gen_step(st, gen_h, mk_undefined()) {
    #(Yields(value), st) -> #(GenTaken([value, ..values], count + 1, None), st)
    #(step, st) -> #(GenTaken(values, count, Some(step)), st)
  }
}

// §27.5.3.4 generatorresumeabrupt, return
pub fn gen_return(st: Agent, gen_h: Handle, v: JsVal) -> #(Handle, Agent) {
  use st, resume <- gen_abrupt(st, gen_h)
  let #(step, st) = case resume {
    None -> #(Ends(v), st)
    Some(resume) -> gen_resume(st, gen_h, resume, #(sent_return, v))
  }
  iter_result_of(st, step)
}

// §27.5.3.4 generatorresumeabrupt, throw
pub fn gen_throw(st: Agent, gen_h: Handle, e: JsVal) -> #(Handle, Agent) {
  use st, resume <- gen_abrupt(st, gen_h)
  case resume {
    None -> rt_store.throw(st, e)
    Some(resume) -> {
      let #(step, st) = gen_resume(st, gen_h, resume, #(sent_throw, e))
      iter_result_of(st, step)
    }
  }
}

// §27.5.3.4 steps 1-3. A body that hasn't begun never will
fn gen_abrupt(
  st: Agent,
  gen_h: Handle,
  then: fn(Agent, Option(Resume)) -> #(Handle, Agent),
) -> #(Handle, Agent) {
  case generator_body(st, gen_h) {
    BodyRuns -> rt_val.throw_type_error(st, "Generator is already running")
    BodyEnded -> then(st, None)
    BodyWaits(resume:) ->
      case is_at_start(resume) {
        True -> then(end_generator(st, gen_h), None)
        False -> then(st, Some(resume))
      }
  }
}

fn gen_resume(
  st: Agent,
  gen_h: Handle,
  resume: Resume,
  sent: #(Int, JsVal),
) -> #(GenStep, Agent) {
  let st = set_generator_body(st, gen_h, BodyRuns) |> rt_store.enter_call
  let #(step, st) = apply_resume(st, resume, sent)
  let st = rt_store.leave_call(st)
  case step {
    StepReturn(v) -> #(Ends(v), end_generator(st, gen_h))
    StepThrow(e) -> end_generator(st, gen_h) |> rt_store.throw(e)
    StepYield(value:, resume:) -> #(
      Yields(value),
      set_generator_body(st, gen_h, BodyWaits(resume:)),
    )
    StepHandOn(result:, resume:) -> #(
      HandsOn(result),
      set_generator_body(st, gen_h, BodyWaits(resume:)),
    )
    StepAwait(..) ->
      panic as "rt_async: sync generator body produced an await step"
  }
}

// §27.2.1.6 ispromise
pub fn as_promise(st: Agent, v: JsVal) -> Option(Handle) {
  case classify(v) {
    KHandle(h) ->
      case kept_cell(st, h) {
        SPromise(..) | SObject(kind: PromiseObj(..), ..) -> Some(h)
        _ -> None
      }
    _ -> None
  }
}

// a cell as the heap has it
@external(erlang, "arc_rt_async_ffi", "kept_cell")
fn kept_cell(st: Agent, h: Handle) -> Cell

pub type PromiseRecord {
  PromiseRecord(cell: Cell, state: PromiseState, is_handled: Bool)
}

/// the handle has to be a promise's. Whether one that isn't rejected is handled is not
/// kept as such: it is once it has reactions, and no matter when it is fulfilled
@external(erlang, "arc_rt_async_ffi", "promise_data")
pub fn promise_data(st: Agent, promise_h: Handle) -> PromiseRecord

// cell is the one that promise_data gave
@external(erlang, "arc_rt_async_ffi", "set_promise")
fn set_promise(
  st: Agent,
  promise_h: Handle,
  cell: Cell,
  state: PromiseState,
  is_handled is_handled: Bool,
) -> Agent

pub fn new_promise_with_proto(st: Agent, proto: Handle) -> #(Handle, Agent) {
  case proto == st.realm.promise.prototype {
    True -> new_promise(st)
    False -> new_pending(st, Some(proto))
  }
}

pub fn new_promise(st: Agent) -> #(Handle, Agent) {
  new_pending(st, st.realm.shared.promise_proto)
}

@external(erlang, "arc_rt_async_ffi", "new_pending")
fn new_pending(st: Agent, proto: Option(Handle)) -> #(Handle, Agent)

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
@external(erlang, "arc_rt_async_ffi", "fulfill_promise")
fn fulfill_promise(st: Agent, promise_h: Handle, value: JsVal) -> Agent

/// fulfill_promise for one that is kept as an SObject. Called by name
pub fn fulfill_any(st: Agent, promise_h: Handle, value: JsVal) -> Agent {
  case promise_data(st, promise_h) {
    PromiseRecord(cell:, state: PromisePending(reactions:, ..), is_handled:) -> {
      let st =
        set_promise(st, promise_h, cell, PromiseFulfilled(value), is_handled:)
      enqueue_reactions(st, reactions, FulfilledJob(_, value:))
    }
    _ -> st
  }
}

// §27.2.1.7 rejectpromise
pub fn promise_reject(st: Agent, promise_h: Handle, reason: JsVal) -> Agent {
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
                  promise: promise_h,
                  context: store.meta.async_context_mapping,
                ),
                ..store.meta.unhandled_rejections
              ]),
            ),
          )
        }
        True -> st
      }
      enqueue_reactions(st, reactions, RejectedJob(_, reason:))
    }
    _ -> st
  }
}

// §27.2.1.8 triggerpromisereactions
fn enqueue_reactions(
  st: Agent,
  reactions: List(PromiseReaction),
  job: fn(PromiseReaction) -> Job,
) -> Agent {
  use st, reaction <- list.fold(list.reverse(reactions), st)
  enqueue_job(st, job(reaction))
}

// §27.2.1.3.2 promise resolve functions steps 7-16
@external(erlang, "arc_rt_async_ffi", "resolve")
pub fn promise_resolve(st: Agent, promise_h: Handle, resolution: JsVal) -> Agent

/// the same for anything. Called by name from arc_rt_async_ffi
pub fn resolve_any(st: Agent, promise_h: Handle, resolution: JsVal) -> Agent {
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
  use <- or_adopted(st, promise_h, h)
  case rt_store.cell_get(st, h) {
    SObject(..) | types.SShapedObject(..) -> {
      let #(outcome, st) =
        rt_call.try_run(st, fn(st) {
          rt_obj.get_prop(st, resolution, names.then)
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
  otherwise: fn() -> Agent,
) -> Agent {
  let proto = Some(st.realm.promise.prototype)
  let has_no_then = case kept_cell(st, h) {
    SPromise(proto: of, ..) -> of == proto
    SObject(kind: PromiseObj(..), proto: of, props:, ..) ->
      of == proto && !prop_map.has_key(props, names.then)
    _ -> False
  }
  let then_fn = case has_no_then {
    True -> intrinsic_then(st)
    False -> None
  }
  case then_fn {
    Some(then_fn) -> {
      let snapshot = async_context(st)
      enqueue_job(st, AdoptJob(promise: h, by: promise_h, then_fn:, snapshot:))
    }
    None -> otherwise()
  }
}

/// the then method, if calling it on a promise that is_plain runs none of the
/// program's code before a job does
@external(erlang, "arc_rt_async_ffi", "then_method")
pub fn intrinsic_then(st: Agent) -> Option(JsVal)

/// whether the class of promises is what one that is_plain has for a constructor
@external(erlang, "arc_rt_async_ffi", "makes_promises")
fn makes_promises(st: Agent) -> Bool

/// whether that class has the engine's own resolve
@external(erlang, "arc_rt_async_ffi", "resolves_promises")
pub fn resolves_promises(st: Agent) -> Bool

/// a promise that gets then and constructor from the engine's own prototype
pub fn is_plain(st: Agent, promise_h: Handle) -> Bool {
  is_plain_cell(st, kept_cell(st, promise_h))
}

fn is_plain_cell(st: Agent, cell: Cell) -> Bool {
  case cell {
    SPromise(proto: Some(proto), ..) -> proto == st.realm.promise.prototype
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
  case resolved_to(st, v) {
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
  let #(child_h, st) = new_promise(st)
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
  use <- option.lazy_unwrap(quick_await(st, data_h, awaited))
  let target = mk_object(data_h)
  react(st, awaited, IdentityPassThrough, ThrowerPassThrough, target, target)
}

/// promise.prototype.then where none of the program's code can tell how it is done
@external(erlang, "arc_rt_async_ffi", "quick_then")
pub fn quick_then(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> Option(#(JsVal, Agent))

/// the same for promise.prototype.catch and finally
@external(erlang, "arc_rt_async_ffi", "quick_catch")
pub fn quick_catch(
  st: Agent,
  this: JsVal,
  on_rejected: JsVal,
) -> Option(#(JsVal, Agent))

@external(erlang, "arc_rt_async_ffi", "quick_finally")
pub fn quick_finally(
  st: Agent,
  this: JsVal,
  on_finally: JsVal,
) -> Option(#(JsVal, Agent))

@external(erlang, "arc_rt_async_ffi", "quick_await")
fn quick_await(st: Agent, data_h: Handle, awaited: JsVal) -> Option(Agent)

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
      case resolved_to(st, value) {
        #(NormalCompletion(h), st) ->
          perform_then_handlers(st, h, on_fulfill, on_reject, resolve, reject)
        #(ThrowCompletion(e), st) -> settle(st, reject, Reject, e)
      }
    // nobody else would ever see that promise
    False -> {
      let snapshot = async_context(st)
      let reaction = reaction(on_fulfill, on_reject, resolve, reject, snapshot)
      enqueue_job(st, FulfilledJob(reaction:, value:))
    }
  }
}

// §27.2.4.7.1 promiseresolve, which asks a promise for its constructor
fn resolved_to(st: Agent, value: JsVal) -> #(Completion(Handle), Agent) {
  case classify(value) {
    KHandle(h) -> {
      let cell = kept_cell(st, h)
      let pair = st.realm.promise
      let ours = mk_object(pair.constructor)
      let is_ours = is_plain_cell(st, cell) && makes_promises(st)
      case cell {
        _ if is_ours -> #(NormalCompletion(h), st)
        SPromise(..) | SObject(kind: PromiseObj(..), ..) -> {
          let #(constructor, st) =
            rt_call.try_run(st, fn(st) {
              rt_obj.get_prop(st, value, names.constructor)
            })
          case constructor {
            NormalCompletion(c) if c == ours -> #(NormalCompletion(h), st)
            NormalCompletion(_) -> wrapped(st, value)
            ThrowCompletion(e) -> #(ThrowCompletion(e), st)
          }
        }
        _ -> wrapped(st, value)
      }
    }
    _ -> wrapped(st, value)
  }
}

fn wrapped(st: Agent, value: JsVal) -> #(Completion(Handle), Agent) {
  let #(h, st) = new_promise(st)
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
  reaction(fulfill_handler, reject_handler, resolve, reject, snapshot)
  |> add_reaction(st, promise_h, _)
}

/// called by name from arc_rt_gather_ffi
pub fn add_reaction(
  st: Agent,
  promise_h: Handle,
  reaction: PromiseReaction,
) -> Agent {
  case promise_data(st, promise_h) {
    PromiseRecord(cell:, state: PromisePending(reactions:, turn:), ..) -> {
      let reactions = [reaction, ..reactions]
      let state = PromisePending(reactions:, turn:)
      set_promise(st, promise_h, cell, state, is_handled: True)
    }
    // whether a fulfilled one is handled is of no interest
    PromiseRecord(state: PromiseFulfilled(value), ..) ->
      enqueue_job(st, FulfilledJob(reaction:, value:))
    PromiseRecord(state: PromiseRejected(reason), ..) as promise -> {
      let st = mark_handled(st, promise_h, promise)
      enqueue_job(st, RejectedJob(reaction:, reason:))
    }
  }
}

/// keeps a promise from being reported if it's rejected and nobody listens
pub fn promise_mark_handled(st: Agent, promise_h: Handle) -> Agent {
  mark_handled(st, promise_h, promise_data(st, promise_h))
}

fn mark_handled(st: Agent, promise_h: Handle, promise: PromiseRecord) -> Agent {
  case promise {
    PromiseRecord(is_handled: True, ..) -> st
    PromiseRecord(cell:, state:, is_handled: False) -> {
      let st = set_promise(st, promise_h, cell, state, is_handled: True)
      case state {
        PromiseRejected(_) -> untrack_rejection(st, promise_h)
        PromisePending(..) | PromiseFulfilled(_) -> st
      }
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

/// one further back stays listed, as handled, until the drain or a full gc. Called by
/// name
pub fn untrack_rejection(st: Agent, promise_h: Handle) -> Agent {
  let meta = st.store.meta
  case meta.unhandled_rejections {
    [newest, ..rest] if newest.promise == promise_h ->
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
      let req = AsyncGenRequest(completion:, value:, promise:)
      #(promise_h, request(st, gen_h, ag, req))
    }
  }
}

fn request(
  st: Agent,
  gen_h: Handle,
  ag: AsyncGenLive,
  req: AsyncGenRequest,
) -> Agent {
  let st = put_asyncgen(st, gen_h, enqueue_request(ag, req))
  case ag.state {
    AsyncGenExecuting | AsyncGenAwaitingReturn -> st
    AsyncGenSuspendedStart | AsyncGenSuspendedYield | AsyncGenCompleted ->
      drain_queue(st, gen_h)
  }
}

/// next() of the async generator with that cell from a `for await` in the coroutine
/// context, with no promise in between. Called by name from arc_rt_async_ffi
pub fn loop_asks(st: Agent, context: Handle, gen_h: Handle) -> Agent {
  let req = LoopRequest(context:, snapshot: async_context(st))
  case kept_cell(st, gen_h) {
    SAsyncGen(state: AsyncGenSuspendedStart, resume:, front: [], back: [])
    | SAsyncGen(state: AsyncGenSuspendedYield, resume:, front: [], back: []) -> {
      let state = AsyncGenExecuting
      let ag = AsyncGenLive(state:, resume:, front: [req], back: [])
      go_on(put_asyncgen(st, gen_h, ag), gen_h, resume, mk_undefined())
    }
    _ -> request(st, gen_h, read_asyncgen(st, gen_h), req)
  }
}

/// the same once the generator is back, when either it has changed what awaiting a
/// promise does or it isn't plain that what it gave comes after the jobs it has made.
/// Called by name from arc_rt_async_ffi
pub fn loop_asked(st: Agent, context: Handle, gen_h: Handle) -> Agent {
  let given = job_for(st.store.microtasks, context)
  case given, makes_promises(st) {
    Some(#(job, others)), True -> enqueue_job(with_microtasks(st, others), job)
    Some(#(job, others)), False -> {
      let #(promise, st) = new_promise(with_microtasks(st, others))
      settled_by(st, promise, job)
      |> await(context, mk_object(promise))
    }
    None, True -> st
    None, False -> {
      let #(promise_h, st) = new_promise(st)
      let promise = mk_object(promise_h)
      let told = fn(req) {
        case req {
          LoopRequest(context: asks, ..) if asks == context ->
            AsyncGenRequest(
              completion: GenNext,
              value: mk_undefined(),
              promise:,
            )
          _ -> req
        }
      }
      write_asyncgen(st, gen_h, fn(ag) {
        let front = list.map(ag.front, told)
        AsyncGenLive(..ag, front:, back: list.map(ag.back, told))
      })
      |> await(context, promise)
    }
  }
}

// the job that has the coroutine context go on, and the others
@external(erlang, "arc_rt_async_ffi", "job_for")
fn job_for(jobs: JobQueue, context: Handle) -> Option(#(Job, JobQueue))

fn with_microtasks(st: Agent, microtasks: JobQueue) -> Agent {
  Agent(..st, store: Store(..st.store, microtasks:))
}

// settles a promise as one that made the job
fn settled_by(st: Agent, promise: Handle, job: Job) -> Agent {
  case job {
    FulfilledJob(reaction: LoopReaction(done:, ..), value:) -> {
      let #(result, st) = alloc_iter_result(st, value, done)
      fulfill_promise(st, promise, mk_object(result))
    }
    FulfilledJob(value:, ..) -> fulfill_promise(st, promise, value)
    RejectedJob(reason:, ..) -> promise_reject(st, promise, reason)
    _ -> st
  }
}

/// §27.1.6.4 steps 6 on for what the sync iterator of a `for await` gave, which the
/// coroutine context gets once value has settled. Called by name from arc_rt_async_ffi
pub fn loop_value(
  st: Agent,
  context: Handle,
  done: Bool,
  value: JsVal,
  iterator: JsVal,
) -> Agent {
  let snapshot = async_context(st)
  let reaction = LoopValueReaction(context:, done:, iterator:, snapshot:)
  case rt_val.is_object(value) {
    False -> enqueue_job(st, FulfilledJob(reaction:, value:))
    True ->
      case resolved_to(st, value) {
        #(NormalCompletion(h), st) -> add_reaction(st, h, reaction)
        #(ThrowCompletion(e), st) ->
          value_rejected(st, context, done, iterator, snapshot, e)
      }
  }
}

/// has the coroutine context throw reason once it is its turn. Called by name from
/// arc_rt_async_ffi
pub fn loop_threw(st: Agent, context: Handle, reason: JsVal) -> Agent {
  case makes_promises(st) {
    True -> {
      let reaction = pass_reaction(mk_object(context), async_context(st))
      enqueue_job(st, RejectedJob(reaction:, reason:))
    }
    False -> {
      let #(promise, st) = new_promise(st)
      promise_reject(st, promise, reason)
      |> await(context, mk_object(promise))
    }
  }
}

fn value_rejected(
  st: Agent,
  context: Handle,
  done: Bool,
  iterator: JsVal,
  snapshot: JsVal,
  reason: JsVal,
) -> Agent {
  let st = case done {
    True -> st
    False -> close_sync(st, iterator)
  }
  let reaction = pass_reaction(mk_object(context), snapshot)
  enqueue_job(st, RejectedJob(reaction:, reason:))
}

// that module imports this one
@external(erlang, "arc@rt@async_loop", "close_sync")
fn close_sync(st: Agent, iterator: JsVal) -> Agent

@external(erlang, "arc_rt_async_ffi", "give_loop")
fn give_loop(
  st: Agent,
  context: Handle,
  value: JsVal,
  done: Bool,
  snapshot: JsVal,
) -> Agent

/// that for a program where the result may have a then method. Called by name from
/// arc_rt_async_ffi
pub fn give_loop_any(
  st: Agent,
  context: Handle,
  value: JsVal,
  done: Bool,
  snapshot: JsVal,
) -> Agent {
  let #(promise_h, st) = new_promise(st)
  let reaction = pass_reaction(mk_object(context), snapshot)
  let st = add_reaction(st, promise_h, reaction)
  let #(result_h, st) = alloc_iter_result(st, value, done)
  promise_resolve(st, promise_h, mk_object(result_h))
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
    [req, ..] -> {
      let #(completion, value) = case req {
        AsyncGenRequest(completion:, value:, promise: _) -> #(completion, value)
        LoopRequest(..) -> #(GenNext, mk_undefined())
      }
      case ag.state {
        AsyncGenExecuting | AsyncGenAwaitingReturn -> st
        AsyncGenCompleted ->
          case completion {
            GenNext -> {
              let st = put_asyncgen(st, gen_h, drop_head(ag))
              let st = answer(st, req, mk_undefined(), done: True)
              drain_queue(st, gen_h)
            }
            GenThrow -> {
              let st = put_asyncgen(st, gen_h, drop_head(ag))
              let st = refuse(st, req, value)
              drain_queue(st, gen_h)
            }
            GenReturn -> {
              let st =
                put_asyncgen(st, gen_h, with_state(ag, AsyncGenAwaitingReturn))
              setup_return_await(st, gen_h, value, AwaitingReturnKind)
            }
          }
        AsyncGenSuspendedStart ->
          case completion {
            GenReturn | GenThrow -> {
              let st =
                put_asyncgen(st, gen_h, with_state(ag, AsyncGenCompleted))
              drain_queue(st, gen_h)
            }
            GenNext -> {
              let st =
                put_asyncgen(st, gen_h, with_state(ag, AsyncGenExecuting))
              go_on(st, gen_h, ag.resume, mk_undefined())
            }
          }
        AsyncGenSuspendedYield ->
          case completion {
            GenNext -> {
              let st =
                put_asyncgen(st, gen_h, with_state(ag, AsyncGenExecuting))
              go_on(st, gen_h, ag.resume, value)
            }
            GenThrow -> {
              let st =
                put_asyncgen(st, gen_h, with_state(ag, AsyncGenExecuting))
              resume_asyncgen(st, gen_h, #(sent_throw, value))
            }
            GenReturn -> {
              let st =
                put_asyncgen(st, gen_h, with_state(ag, AsyncGenExecuting))
              setup_return_await(st, gen_h, value, ReturnUnwindKind)
            }
          }
      }
    }
  }
}

// goes on with value for the request at the front, or begins. It has to say that it is
// executing by then, so that requests made meanwhile wait
fn go_on(st: Agent, gen_h: Handle, resume: Resume, value: JsVal) -> Agent {
  use <- option.lazy_unwrap(st.store.ops.resume_asyncgen(
    st,
    gen_h,
    resume,
    value,
  ))
  resume_asyncgen(st, gen_h, #(sent_next, value))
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

/// what becomes of the request at the front now that the body came to step. Called by
/// name from threaded code
pub fn drive_asyncgen_step(st: Agent, gen_h: Handle, step: Step) -> Agent {
  let ag = normalize_queue(read_asyncgen(st, gen_h))
  let assert [req, ..] = ag.front
    as "rt_async: an async generator ran without being asked"
  case step {
    StepReturn(v) -> {
      let st = write_asyncgen(st, gen_h, complete_and_drop_head)
      let st = answer(st, req, v, done: True)
      drain_queue(st, gen_h)
    }
    StepThrow(e) -> {
      let st = write_asyncgen(st, gen_h, complete_and_drop_head)
      let st = refuse(st, req, e)
      drain_queue(st, gen_h)
    }
    StepYield(value:, resume:) -> {
      let st =
        write_asyncgen(st, gen_h, fn(ag) {
          AsyncGenLive(..ag, resume:, state: AsyncGenSuspendedYield)
          |> drop_head
        })
      let st = answer(st, req, value, done: False)
      drain_queue(st, gen_h)
    }
    StepHandOn(..) ->
      panic as "rt_async: async generator body handed on a result"
    StepAwait(value:, resume:) -> {
      let st = write_asyncgen(st, gen_h, fn(ag) { AsyncGenLive(..ag, resume:) })
      await(st, gen_h, value)
    }
  }
}

fn resume_asyncgen(st: Agent, gen_h: Handle, sent: #(Int, JsVal)) -> Agent {
  let #(step, st) = asyncgen_turn(st, read_asyncgen(st, gen_h).resume, sent)
  drive_asyncgen_step(st, gen_h, step)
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
            False -> answer(st, req, settled, done: True)
            True -> refuse(st, req, settled)
          }
          drain_queue(st, gen_h)
        }
        ReturnUnwindKind, True ->
          resume_asyncgen(st, gen_h, #(sent_throw, settled))
        ReturnUnwindKind, False ->
          resume_asyncgen(st, gen_h, #(sent_return, settled))
      }
  }
}

fn setup_return_await(
  st: Agent,
  gen_h: Handle,
  awaited: JsVal,
  kind: AsyncGenResumeKind,
) -> Agent {
  case resolved_to(st, awaited) {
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

fn answer(
  st: Agent,
  req: AsyncGenRequest,
  value: JsVal,
  done done: Bool,
) -> Agent {
  case req {
    AsyncGenRequest(promise:, ..) -> {
      let #(result_h, st) = alloc_iter_result(st, value, done)
      settle(st, promise, Fulfil, mk_object(result_h))
    }
    LoopRequest(context:, snapshot:) ->
      give_loop(st, context, value, done, snapshot)
  }
}

fn refuse(st: Agent, req: AsyncGenRequest, reason: JsVal) -> Agent {
  case req {
    AsyncGenRequest(promise:, ..) -> settle(st, promise, Reject, reason)
    LoopRequest(context:, snapshot:) -> {
      let reaction = pass_reaction(mk_object(context), snapshot)
      enqueue_job(st, RejectedJob(reaction:, reason:))
    }
  }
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
  let #(step, st) = apply_resume(st, resume, sent_start())
  started(st, step)
}

/// the promise of an async function that got as far as step without waiting
pub fn started(st: Agent, step: Step) -> #(Handle, Agent) {
  let plain = case step {
    StepReturn(v) ->
      case rt_val.is_object(v) {
        True -> None
        False -> Some(v)
      }
    StepThrow(_) | StepAwait(..) | StepYield(..) | StepHandOn(..) -> None
  }
  case plain {
    Some(value) -> new_fulfilled(st, st.realm.shared.promise_proto, value)
    None -> {
      let #(h, st) = new_promise(st)
      #(h, drive_async_step(st, None, h, step))
    }
  }
}

@external(erlang, "arc_rt_async_ffi", "new_fulfilled")
fn new_fulfilled(
  st: Agent,
  proto: Option(Handle),
  value: JsVal,
) -> #(Handle, Agent)

pub fn drive_async_step(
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
    StepYield(..) | StepHandOn(..) ->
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
