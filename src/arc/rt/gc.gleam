import arc/internal/ordered_entries
import arc/internal/tree_array
import arc/rt/arena.{type Arena}
import arc/rt/bytecode.{type FuncTemplate}
import arc/rt/prop_map.{type PropMap}
import arc/rt/resting_code
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type AsyncGenRequest, type Callees, type Cell, type DraftRun,
  type GeneratorBody, type Handle, type HeldForJob, type IcEntry, type Job,
  type JobQueue, type JsElements, type JsVal, type Kept, type ObjKind,
  type PromiseReaction, type PromiseState, type Property, type ReactionHandler,
  type Resume, type StoreMeta, AfterwardsReaction, Agent, ArgumentsObj,
  ArrayBufferObj, ArrayIterator, ArrayObj, AsyncFromSyncIterator,
  AsyncGenRequest, AsyncGeneratorObj, BigIntObj, BodyEnded, BodyRuns, BodyWaits,
  BooleanObj, BoundFn, BytecodeFn, CatchReaction, CleanupJob, CompiledFn,
  DataViewObj, DateObj, Dense, DisposableStackObj, ErrorObj,
  FinalizationRegistryObj, FinallyReaction, GatherReaction, GatherReason,
  GatherValue, GeneratorObj, Handler, HeldForJob, HostObj, IcCall, IcGlobal,
  IcInit, IcLiteral, IcOff, IcRead, IdentityPassThrough, IntlObj,
  IteratorHelperObj, KHandle, Kept, LoopReaction, LoopRequest, LoopValueReaction,
  MapIterator, MapObj, ModuleNamespace, NativeFn, NoElements, NothingHeld,
  NumberObj, Ordinary, PassReaction, PromiseFulfilled, PromiseObj,
  PromisePending, PromiseReaction, PromiseRejected, ProxyObj, RawJsonObj,
  RegExpObj, RegExpStringIterator, Registration, ResumeCompiled, SArguments,
  SArray, SAsyncContext, SAsyncGen, SBox, SClosure, SDisposeCapability, SGather,
  SGenerator, SObject, SPromise, SShapedObject, SetIterator, SetObj, Sparse,
  Store, StringIterator, StringObj, SuspendedFrame, SymbolObj, TemporalObj,
  ThenReaction, ThrowerPassThrough, TypedArrayObj, WeakMapObj, WeakRefObj,
  WeakSetObj, WrapForValidIteratorObj, classify, handle_at, handle_id,
  job_queue_aged, job_queue_fresh, job_queue_push, job_queue_to_list,
}
import gleam/bit_array
import gleam/bool
import gleam/dict.{type Dict}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set

// every handle id inside any term, fun envs included
@external(erlang, "arc_rt_gc_ffi", "push_refs")
pub fn push_refs(term: a, acc: List(Handle)) -> List(Handle)

// push_cell_refs for a cell as the arena has it
@external(erlang, "arc_rt_gc_ffi", "cell_refs")
fn cell_refs(cell: Cell, acc: List(Handle)) -> List(Handle)

// refs only in what changed since the old copy, since unchanged parts were already seen
@external(erlang, "arc_rt_gc_ffi", "diff_cells")
fn diff_cells(before: Cell, now: Cell, acc: List(Handle)) -> List(Handle)

@external(erlang, "arc_rt_gc_ffi", "push_props_refs")
fn push_props_refs(props: PropMap(Property), acc: List(Handle)) -> List(Handle)

pub fn agent_roots(st: Agent) -> List(Handle) {
  roots_with(st, job_queue_to_list, full: True)
}

// exhaustive destructure: a new store field must be rooted here
fn roots_with(
  st: Agent,
  jobs: fn(JobQueue) -> List(Job),
  full full: Bool,
) -> List(Handle) {
  let Store(
    callees: _,
    shapes: _,
    next_shape: _,
    // ics are validated on use, so weak
    ics: _,
    plain_write_protos: _,
    global_epoch: _,
    ops: _,
    microtasks:,
    roots: types.Roots(pinned:, fresh:, host:, seen:),
    meta: types.StoreMeta(
      gc_threshold: _,
      live_count: _,
      next_private_id: _,
      next_symbol_id: _,
      next_unit_id: _,
      unhandled_rejections:,
      old_gen: _,
      young_start: _,
      major_live: _,
      minors_since_major: _,
      plain_index_protos: _,
      async_context_mapping:,
      lazy_code: _,
      threaded: _,
      threaded_before: _,
      ran_once: _,
      ran_before: _,
      thread_keys: _,
      draft_runs: _,
      names_met: _,
      hooks: _,
      next_template_id: _,
      unit_syntax: _,
      units_kept: _,
      unit_origins: _,
      kept: _,
      // what they hold is in roots
      host_fns: _,
      realms: _,
      import_hook:,
      waiters:,
      tz_zones: _,
      formatters: _,
      checked_subject: _,
      json_keys: _,
      run_major_live: _,
      run_major_minors: _,
      run_major_began: _,
      times_put_off: _,
      boxes_known: _,
      held_for_job:,
      shapes_rested: _,
    ),
  ) = st.store
  let acc = case full {
    True -> pinned
    False -> fresh
  }
  let acc = push_refs(async_context_mapping, set.to_list(acc))
  let acc =
    list.fold(unhandled_rejections, acc, fn(acc, rejection) {
      push_refs(rejection.context, [rejection.promise, ..acc])
    })
  let acc = case held_for_job {
    NothingHeld -> acc
    HeldForJob(ids:, ..) if full -> push_marked(ids, acc)
    // the others are old, and no minor gc frees those
    HeldForJob(fresh:, ..) -> list.append(fresh, acc)
  }
  let acc = push_refs(jobs(microtasks), acc)
  let acc = list.append(host, acc)
  let acc = push_refs(waiters, acc)
  let acc = [st.realm.id, ..acc]
  // what didn't change holds only old cells
  case !full && seen == Some(import_hook) {
    True -> acc
    False -> push_refs(import_hook, acc)
  }
}

// for the next minor gc, which passes over all that this one saw
fn roots_seen(st: Agent) -> types.Roots {
  let Store(roots:, meta:, ..) = st.store
  let seen = Some(meta.import_hook)
  types.Roots(..roots, fresh: set.new(), seen:)
}

// exhaustive, no wildcard: a new variant must be traced; called by name from
// arc_rt_gc_ffi
pub fn push_cell_refs(cell: Cell, acc: List(Handle)) -> List(Handle) {
  case cell {
    SObject(kind:, proto:, props:, elements:, extensible: _) ->
      push_objkind_refs(kind, push_optional_handle(proto, acc))
      |> push_props_refs(props, _)
      |> push_elements_refs(elements, _)
    SShapedObject(shape: _, proto:, slots:) ->
      push_refs(slots, push_optional_handle(proto, acc))
    SArray(items:, proto:) ->
      push_elements_refs(Dense(items), push_optional_handle(proto, acc))
    SClosure(template: _, env:, home_object:, unit:) ->
      push_refs(env, push_optional_handle(home_object, [unit.realm, ..acc]))
    SArguments(items:, callee:, shared: _) ->
      push_elements_refs(Dense(items), push_refs(callee, acc))
    SGenerator(proto:, body:) -> push_body_refs(body, [proto, ..acc])
    SPromise(stage: _, proto:, held:) ->
      push_refs(held, push_optional_handle(proto, acc))
    types.STypedArray(buffer:, proto:, ..) -> [buffer, proto, ..acc]
    types.SBuffer(bytes: _, proto:) -> [proto, ..acc]
    SBox(value:) -> push_refs(value, acc)
    SAsyncGen(state: _, resume:, front:, back:) -> {
      let acc = push_resume_refs(resume, acc)
      let acc = list.fold(front, acc, push_request_refs)
      list.fold(back, acc, push_request_refs)
    }
    SAsyncContext(resume:, promise:) ->
      push_resume_refs(resume, [promise, ..acc])
    SDisposeCapability(resources:) -> push_refs(resources, acc)
    SGather(kind: _, promise:, remaining: _, values:) ->
      tree_array.sparse_fold(
        fn(_, v, acc) { push_refs(v, acc) },
        [promise, ..acc],
        values,
      )
  }
}

fn push_resume_refs(resume: Resume, acc: List(Handle)) -> List(Handle) {
  case resume {
    ResumeCompiled(machine:, locals:, ..) ->
      push_refs(locals, push_refs(machine, acc))
    SuspendedFrame(
      // compiled code holds primitives only
      template: _,
      pc: _,
      locals:,
      stack:,
      try_stack: _,
      parked: _,
      call_args:,
      unit:,
    ) -> {
      let acc = push_refs(locals, [unit.realm, ..acc])
      let acc = list.fold(stack, acc, fn(a, v) { push_refs(v, a) })
      list.fold(call_args, acc, fn(a, v) { push_refs(v, a) })
    }
  }
}

fn push_body_refs(body: GeneratorBody, acc: List(Handle)) -> List(Handle) {
  case body {
    BodyWaits(resume:) -> push_resume_refs(resume, acc)
    BodyRuns | BodyEnded -> acc
  }
}

fn push_request_refs(acc: List(Handle), req: AsyncGenRequest) -> List(Handle) {
  case req {
    AsyncGenRequest(completion: _, value:, promise:) ->
      push_refs(value, push_refs(promise, acc))
    LoopRequest(context:, snapshot:) -> push_refs(snapshot, [context, ..acc])
  }
}

// exhaustive; weak keys not traced, see prune_weak_cell
fn push_objkind_refs(kind: ObjKind, acc: List(Handle)) -> List(Handle) {
  case kind {
    Ordinary | types.GlobalObj | types.WatchedObj -> acc
    ArrayObj(length: _) -> acc
    ArgumentsObj(length: _, mapped:) ->
      case mapped {
        Some(hs) -> list.fold(hs, acc, fn(a, h) { [h, ..a] })
        None -> acc
      }
    StringObj(value: _) -> acc
    NumberObj(value: _) -> acc
    BooleanObj(value: _) -> acc
    BigIntObj(value: _) -> acc
    SymbolObj(value: _) -> acc
    CompiledFn(
      code:,
      home_object:,
      flags: _,
      fields_init:,
      direct_entry:,
      name: _,
      length: _,
      birth:,
    ) -> {
      let acc = push_optional_handle(home_object, acc)
      let acc = push_optional_handle(fields_init, acc)
      let acc = push_birth_refs(birth, acc)
      let acc = push_refs(code, acc)
      push_refs(direct_entry, acc)
    }
    BytecodeFn(template: _, env:, home_object:, fields_init:, unit:, birth:) -> {
      let acc = push_optional_handle(home_object, [unit.realm, ..acc])
      let acc = push_optional_handle(fields_init, acc)
      let acc = push_birth_refs(birth, acc)
      push_refs(env, acc)
    }
    NativeFn(token:, name: _, length: _, constructible: _, birth: _) ->
      push_refs(token, acc)
    BoundFn(target:, bound_this:, bound_args:, ..) -> {
      let acc = push_refs(bound_this, [target, ..acc])
      list.fold(bound_args, acc, fn(a, v) { push_refs(v, a) })
    }
    HostObj(payload:) -> push_refs(payload, acc)
    ErrorObj(stack: _) -> acc
    MapObj(entries:) ->
      ordered_entries.fold(entries, acc, fn(a, k, v) {
        push_refs(v, push_refs(k, a))
      })
    SetObj(entries:) ->
      ordered_entries.fold(entries, acc, fn(a, k, _) { push_refs(k, a) })
    WeakMapObj(entries:) ->
      dict.fold(entries, acc, fn(a, _, v) { push_refs(v, a) })
    WeakSetObj(entries: _) -> acc
    DateObj(time: _) -> acc
    RegExpObj(source: _, flags: _, compiled: _) -> acc
    ArrayBufferObj(storage: _) -> acc
    TypedArrayObj(buffer:, elem_kind: _, byte_offset: _, length: _) -> [
      buffer,
      ..acc
    ]
    DataViewObj(buffer:, byte_offset: _, byte_length: _) -> [buffer, ..acc]
    RawJsonObj(raw: _) -> acc
    ModuleNamespace(exports:) ->
      dict.fold(exports, acc, fn(a, _, h) { [h, ..a] })
    ProxyObj(target:, handler:, revoked: _) -> [target, handler, ..acc]
    ArrayIterator(target:, index: _, kind: _) -> [target, ..acc]
    MapIterator(target:, index: _, kind: _) -> [target, ..acc]
    SetIterator(target:, index: _, kind: _) -> [target, ..acc]
    StringIterator(source: _, index: _) -> acc
    RegExpStringIterator(subject: _, step:) ->
      case step {
        types.MatchByExec(matcher:, global: _) -> [matcher, ..acc]
        types.MatchFrom(matcher: SObject(proto:, ..), ..) ->
          push_optional_handle(proto, acc)
        types.MatchFrom(..) | types.MatchesDone -> acc
      }
    PromiseObj(state:, is_handled: _) -> push_promise_state_refs(state, acc)
    GeneratorObj(body:) -> push_body_refs(body, acc)
    AsyncGeneratorObj(data:) -> [data, ..acc]
    AsyncFromSyncIterator(sync_rec:) -> [sync_rec, ..acc]
    IteratorHelperObj(gen_state: _, body:) -> push_refs(body, acc)
    WrapForValidIteratorObj(record:) -> push_refs(record, acc)
    IntlObj(data: _, bound:) -> push_optional_handle(bound, acc)
    TemporalObj(data: _) -> acc
    DisposableStackObj(async: _, state: types.Pending(capability:)) -> [
      capability,
      ..acc
    ]
    DisposableStackObj(async: _, state: types.Disposed) -> acc
    FinalizationRegistryObj(callback:, registrations:) ->
      list.fold(registrations, push_refs(callback, acc), fn(a, r) {
        push_refs(r.held, a)
      })
    WeakRefObj(target: _) -> acc
    types.ShadowRealmObj(realm:) -> [realm, ..acc]
    types.RealmObj(realm:) -> push_refs(realm, acc)
  }
}

fn push_elements_refs(elems: JsElements, acc: List(Handle)) -> List(Handle) {
  case elems {
    NoElements -> acc
    Dense(arr) ->
      tree_array.sparse_fold(fn(_, v, a) { push_refs(v, a) }, acc, arr)
    types.Shifted(slots:, ..) ->
      tree_array.sparse_fold(fn(_, v, a) { push_refs(v, a) }, acc, slots)
    Sparse(d) -> push_refs(d, acc)
  }
}

fn push_promise_state_refs(
  state: PromiseState,
  acc: List(Handle),
) -> List(Handle) {
  case state {
    PromisePending(reactions:, turn: _) ->
      list.fold(reactions, acc, push_reaction_refs)
    PromiseFulfilled(v) -> push_refs(v, acc)
    PromiseRejected(v) -> push_refs(v, acc)
  }
}

fn push_reaction_refs(acc: List(Handle), r: PromiseReaction) -> List(Handle) {
  case r {
    PromiseReaction(
      on_fulfill:,
      on_reject:,
      child_resolve:,
      child_reject:,
      snapshot:,
    ) -> {
      let acc = push_reaction_handler_refs(on_fulfill, acc)
      let acc = push_reaction_handler_refs(on_reject, acc)
      push_refs(
        snapshot,
        push_refs(child_reject, push_refs(child_resolve, acc)),
      )
    }
    ThenReaction(fun:, child:)
    | CatchReaction(fun:, child:)
    | FinallyReaction(fun:, child:)
    | AfterwardsReaction(fulfills: _, value: fun, child:) ->
      push_refs(fun, push_refs(child, acc))
    PassReaction(target:) -> push_refs(target, acc)
    GatherReaction(into:, index: _) -> [into, ..acc]
    LoopReaction(context:, done: _, snapshot:) ->
      push_refs(snapshot, [context, ..acc])
    LoopValueReaction(context:, done: _, iterator:, snapshot:) ->
      push_refs(iterator, push_refs(snapshot, [context, ..acc]))
  }
}

fn push_reaction_handler_refs(
  h: ReactionHandler,
  acc: List(Handle),
) -> List(Handle) {
  case h {
    Handler(fun:) -> push_refs(fun, acc)
    GatherValue(into:, index: _) | GatherReason(into:, index: _) -> [
      into,
      ..acc
    ]
    IdentityPassThrough | ThrowerPassThrough -> acc
  }
}

fn push_optional_handle(oh: Option(Handle), acc: List(Handle)) -> List(Handle) {
  case oh {
    Some(h) -> [h, ..acc]
    None -> acc
  }
}

fn push_birth_refs(birth: types.FnBirth, acc: List(Handle)) -> List(Handle) {
  case birth {
    types.BirthPending(prototype_parent:) ->
      push_optional_handle(prototype_parent, acc)
    types.BirthSettled -> acc
  }
}

// turn boundary only, call_depth 0; called by name from arc_aot_run_ffi
pub fn maybe_collect(st: Agent) -> Agent {
  // deeper, these are jobs run from a job that isn't over
  use <- bool.guard(st.call_depth != 0, st)
  let st = case st.store.meta.held_for_job {
    NothingHeld -> st
    HeldForJob(..) -> end_job(st)
  }
  case is_wanted(st) {
    True -> collect_between_turns(st)
    False -> st
  }
}

fn collect_between_turns(st: Agent) -> Agent {
  let st = collect_some(st, []) |> resting_code.let_go |> forget_dead_units([])
  rt_store.collected()
  st
}

/// `maybe_collect` where the host's turn is over. Nobody knows when the next one
/// comes, and until then a small engine would be mostly what its turns left
pub fn collect_at_rest(st: Agent) -> Agent {
  case st.call_depth == 0 && is_wanted_at_rest(st) {
    True -> collect_between_turns(end_job(st))
    False -> st
  }
}

/// whether `collect_at_rest` would collect
pub fn is_wanted_at_rest(st: Agent) -> Bool {
  let meta = st.store.meta
  let made = st.next_id - meta.young_start
  is_wanted(st)
  || made >= many_at_rest
  && made * 4 >= meta.live_count - meta.kept.count
}

const many_at_rest = 512

/// §9.12 AddToKeptObjects
pub fn hold_for_job(st: Agent, target: JsVal) -> Agent {
  let meta = st.store.meta
  let hold = fn(ids, fresh) {
    let held_for_job = HeldForJob(ids:, fresh:)
    rt_store.with_meta(st, types.StoreMeta(..meta, held_for_job:))
  }
  case classify(target), meta.held_for_job {
    KHandle(id), NothingHeld -> hold(with_mark(id, no_marks()), [id])
    KHandle(id), HeldForJob(ids:, fresh:) ->
      case is_marked(handle_id(id), ids) {
        True -> st
        False -> hold(with_mark(id, ids), [id, ..fresh])
      }
    _, _ -> st
  }
}

@external(erlang, "maps", "new")
fn no_marks() -> arena.Marks

@external(erlang, "arc_rt_gc_ffi", "with_mark")
fn with_mark(id: Handle, marks: arena.Marks) -> arena.Marks

@external(erlang, "arc_rt_gc_ffi", "push_marked")
fn push_marked(marks: arena.Marks, acc: List(Handle)) -> List(Handle)

/// §9.11 ClearKeptObjects
pub fn end_job(st: Agent) -> Agent {
  let meta = types.StoreMeta(..st.store.meta, held_for_job: NothingHeld)
  rt_store.with_meta(st, meta)
}

fn held_aged(held: HeldForJob) -> HeldForJob {
  case held {
    NothingHeld -> NothingHeld
    HeldForJob(ids:, ..) -> HeldForJob(ids:, fresh: [])
  }
}

pub fn is_due(st: Agent) -> Bool {
  st.next_id >= st.gc_at
}

/// whether enough was made for a gc, or one was asked for. One in a run leaves
/// what was made before the run, so what was asked for is still to come
pub fn is_wanted(st: Agent) -> Bool {
  is_due(st) || st.store.meta.minors_since_major >= always_major
}

/// a gc at the next point where one can run, and a full one before the next turn, which
/// gives the memory back too
pub fn collect_soon(st: Agent) -> Agent {
  let store = st.store
  let meta =
    types.StoreMeta(
      ..store.meta,
      minors_since_major: store.meta.run_major_minors + always_major,
    )
  Agent(..st, gc_at: 0, store: Store(..store, meta:))
}

const always_major = 1_000_000_000

// whether `collect_soon` was called since the last major gc, and if so the process's
// own one comes after this
fn free_if_asked(minors: Int) -> Bool {
  use <- bool.guard(minors < always_major, False)
  rt_store.free_after()
  True
}

/// how many cells may be made between collections
pub fn set_threshold(st: Agent, gc_threshold: Int) -> Agent {
  let meta = st.store.meta
  Agent(
    ..st,
    gc_at: st.gc_at - meta.gc_threshold + gc_threshold,
    store: Store(..st.store, meta: types.StoreMeta(..meta, gc_threshold:)),
  )
}

/// keeps every object in `held`, which can be any term. Gives those that nothing
/// else pins, for `release_roots`
pub fn hold_roots(st: Agent, held: a) -> #(List(Handle), Agent) {
  let pinned = st.store.roots.pinned
  let ids =
    push_refs(held, [])
    |> list.filter(fn(id) { !set.contains(pinned, id) })
  // one that is there twice is pinned and let go twice, which is as good as once
  #(ids, rt_store.pin_ids(st, ids))
}

pub fn release_roots(st: Agent, ids: List(Handle)) -> Agent {
  rt_store.unpin_ids(st, ids)
}

/// how many cells a run that something waits for makes before it may collect.
/// Fewer would have short callbacks walk again and again what they can't free
pub const nested_room = 4096

// what a run that nothing waits for says it began at, so that it has the room
const unwaited = -4096

/// Where a run that starts now began: at next_id, or before all ids if nothing
/// waits for it. Gleam code that waits for a run may hold any cell there was when
/// the run began, where no collection sees it, so a run frees only those made
/// since.
pub fn began(st: Agent) -> Int {
  case st.call_depth {
    0 -> unwaited
    _ -> st.next_id
  }
}

/// Whether a run that has made enough, or so much that is big, may collect. What
/// is big lowers gc_at, so gc_at far below where the run began tells of that
pub fn is_due_in_run(st: Agent, began: Int) -> Bool {
  is_due(st)
  && { st.next_id - began >= nested_room || began - st.gc_at >= nested_room }
}

/// for code that has the heap to itself for a while
pub type Lent {
  /// `agent` is without the cells, so that it doesn't keep old ones. `due` is the
  /// first next_id with which a gc is due in the run, as long as nothing big is made
  Lent(agent: Agent, cells: Arena(Cell), next_id: Int, due: Int)
}

@external(erlang, "arc_rt_gc_ffi", "lend")
pub fn lend(st: Agent, began: Int) -> Lent

// how many cells there have to be for a minor gc in a run that waited for another
const least_fresh = 256

// how many cells later such a run is to ask again
const put_off_by = 16

// that many cells stand for 64 KB of text, so this many times lose sight of 8 MB
const most_put_off = 128

/// A run is due again each time one that it waited for ends after a gc, as what
/// it made before that one may be dead by now. Only a major gc frees that, though,
/// and with thousands of calls of async functions in each other that is a minor
/// gc for nothing in each. So where little is new this gives the agent with its
/// next gc put off. What is big and lowered gc_at is forgotten then, so that it
/// can't go on and on
pub fn put_off(st: Agent, began: Int) -> Option(Agent) {
  let meta = st.store.meta
  let from = int.max(began, meta.young_start)
  let fresh = st.next_id - from
  let is_little =
    began >= 0
    && fresh < least_fresh
    && meta.times_put_off < most_put_off
    && st.next_id - st.gc_at <= fresh
  use <- bool.guard(!is_little || is_run_major_due(meta, began), None)
  let times_put_off = meta.times_put_off + 1
  let st = rt_store.with_meta(st, types.StoreMeta(..meta, times_put_off:))
  Some(Agent(..st, gc_at: st.next_id + put_off_by))
}

/// for the run that extra_roots are of
pub fn collect_in_run(
  st: Agent,
  extra_roots: List(Handle),
  began: Int,
) -> Agent {
  case began < 0 {
    True -> collect_some(st, extra_roots)
    False -> {
      let meta = st.store.meta
      let asked = free_if_asked(meta.minors_since_major - meta.run_major_minors)
      case asked || is_run_major_wanted(meta, began) {
        True -> collect_run(st, extra_roots, began)
        False -> collect_run_minor(st, extra_roots, began)
      }
    }
  }
}

fn is_run_major_due(meta: StoreMeta, began: Int) -> Bool {
  let live = int.max(meta.major_live, meta.run_major_live)
  let minors = meta.minors_since_major - meta.run_major_minors
  // what the last one left alone, as it was made before its run
  let passed_over = meta.run_major_began - began
  began < meta.young_start
  && {
    is_major_due(meta, live, minors)
    || passed_over >= int.max(2 * meta.gc_threshold, live / 2)
  }
}

fn is_run_major_wanted(meta: StoreMeta, began: Int) -> Bool {
  let piled_up = rt_store.binaries_piled_up()
  piled_up && began < meta.young_start || is_run_major_due(meta, began)
}

fn collect_run_minor(
  st: Agent,
  extra_roots: List(Handle),
  began: Int,
) -> Agent {
  collect_minor(st, extra_roots, int.max(began, st.store.meta.young_start))
}

/// How a builtin that calls back again and again collects between two calls,
/// for callbacks that each make too little to collect by themselves
pub opaque type Watch {
  // next_at is when to look again, and seen how many values were held at the last
  // collection
  Watch(began: Int, next_at: Int, gc_at: Int, due_at: Int, seen: Int)
}

/// from before the first call
pub fn watch(st: Agent) -> Watch {
  let due_at = int.max(st.gc_at, st.next_id + nested_room)
  Watch(began: st.next_id, next_at: due_at, gc_at: st.gc_at, due_at:, seen: 0)
}

/// the id from which on between_calls has something to do
pub fn next_at(watch: Watch) -> Int {
  watch.next_at
}

/// Between two calls, collects if that is due. `held` is all that the builtin got
/// since the watch began and still wants, the newest first, and `count` at least
/// how many values it has held so far.
/// It's then still due for what waits for the builtin
@external(erlang, "arc_rt_gc_ffi", "between_calls")
pub fn between_calls(
  st: Agent,
  watch: Watch,
  held held: List(JsVal),
  count count: Int,
) -> #(Watch, Agent)

/// for when the ids have got to where the watch is due, or gc_at isn't what it was.
/// Called by name from arc_rt_gc_ffi
pub fn between_calls_when_near(
  st: Agent,
  watch: Watch,
  held: List(JsVal),
  count: Int,
) -> #(Watch, Agent) {
  // what is big lowers gc_at
  let due_at = watch.due_at - int.max(0, watch.gc_at - st.gc_at)
  case st.next_id < due_at {
    True -> look_later(st, Watch(..watch, due_at:))
    False -> collect_between(st, watch, held, count)
  }
}

// What waits for the builtin may be due long before the builtin is. The next call
// would take that for its own if gc_at fell far behind, see is_due_in_run
fn look_later(st: Agent, watch: Watch) -> #(Watch, Agent) {
  let gc_at = int.max(st.gc_at, st.next_id)
  let next_at = int.min(watch.due_at, gc_at + nested_room / 2)
  #(Watch(..watch, next_at:, gc_at:), Agent(..st, gc_at:))
}

fn collect_between(
  st: Agent,
  watch: Watch,
  held: List(JsVal),
  count: Int,
) -> #(Watch, Agent) {
  let Watch(began:, seen:, ..) = watch
  let after = case is_run_major_wanted(st.store.meta, began) {
    True -> collect_run(st, handles(held), began)
    False ->
      collect_run_minor(st, handles(list.take(held, count - seen)), began)
  }
  let due_at = after.gc_at
  Agent(..after, gc_at: st.gc_at)
  |> look_later(Watch(..watch, due_at:, seen: count))
}

fn handles(held: List(JsVal)) -> List(Handle) {
  list.fold(held, [], fn(acc, v) { push_refs(v, acc) })
}

// majors keep the old full-gc schedule, minors run in between
pub const minors_per_major: Int = 32

pub fn collect_some(st: Agent, extra_roots: List(Handle)) -> Agent {
  let meta = st.store.meta
  let due =
    rt_store.binaries_piled_up()
    || free_if_asked(meta.minors_since_major)
    || is_major_due(meta, meta.major_live, meta.minors_since_major)
  case meta.young_start > 0 && !due {
    True -> collect_minor(st, extra_roots, meta.young_start)
    False -> collect(st, extra_roots)
  }
}

// given live_count after the last one and the minors since
fn is_major_due(meta: StoreMeta, live: Int, minors: Int) -> Bool {
  let floor = live / 2
  meta.live_count - live >= int.max(2 * meta.gc_threshold, floor)
  || minors * meta.gc_threshold
  >= int.max(minors_per_major * meta.gc_threshold, floor)
}

// a full gc; when cells are kept for good it walks only the ids above them
pub fn collect(st: Agent, extra_roots: List(Handle)) -> Agent {
  case st.store.meta.kept.below {
    0 -> collect_all(st, extra_roots)
    _ -> collect_above_kept(st, extra_roots, st.store.meta.kept)
  }
}

/// Everything alive now is kept for good. Later full gcs leave it alone and
/// walk only what was made since.
pub fn keep_all(st: Agent) -> Agent {
  let st = collect_all(st, [])
  let meta = st.store.meta
  let push_weak = fn(id, cell, acc) {
    case is_weak_cell(cell) {
      True -> [id, ..acc]
      False -> acc
    }
  }
  let kept =
    Kept(
      below: st.next_id,
      cells: st.cells,
      weak_ids: arena.fold(push_weak, [], st.cells),
      count: meta.live_count,
      pins: set.size(st.store.roots.pinned),
      shapes: st.store.next_shape,
    )
  rt_store.with_meta(st, types.StoreMeta(..meta, kept:))
}

fn collect_all(st: Agent, extra_roots: List(Handle)) -> Agent {
  let nothing =
    Kept(below: 0, cells: st.cells, weak_ids: [], count: 0, pins: 0, shapes: 0)
  collect_above_kept(st, extra_roots, nothing)
}

// no renumbering, dead ids dropped, next_id falls past highest survivor
fn collect_above_kept(
  st: Agent,
  extra_roots: List(Handle),
  kept: Kept,
) -> Agent {
  let st = drop_handled_rejections(st) |> rt_store.save_realm
  let store = st.store
  let meta = store.meta
  let Kept(below:, cells: before, weak_ids:, count:, ..) = kept
  let Above(cells:, survivors:, next_id:, cleanups:, ..) =
    collect_above(
      st,
      extra_roots,
      job_queue_to_list,
      below,
      before,
      weak_ids,
      True,
      Some,
    )
  let live_count = count + survivors
  let #(shapes, shapes_rested) = rest_shapes(store, cells, kept, live_count)
  let #(threaded_before, ran_before) = still_kept(meta)
  Agent(
    ..st,
    cells:,
    next_id:,
    regexp_statics: living_statics(st, cells),
    gc_at: next_id + meta.gc_threshold,
    store: Store(
      ..store,
      callees: keep_callees(store.callees, cells),
      shapes:,
      roots: roots_seen(st),
      ics: dict.filter(store.ics, fn(_, entry) { is_read_ic(entry) }),
      plain_write_protos: dict.new(),
      microtasks: list.fold(
        cleanups,
        job_queue_aged(store.microtasks),
        job_queue_push,
      ),
      meta: types.StoreMeta(
        ..meta,
        live_count:,
        realms: list.filter(meta.realms, is_cell(_, cells)),
        old_gen: cells,
        young_start: next_id,
        major_live: live_count,
        minors_since_major: 0,
        run_major_live: 0,
        run_major_minors: 0,
        run_major_began: 0,
        times_put_off: 0,
        plain_index_protos: dict.new(),
        threaded: dict.new(),
        threaded_before:,
        ran_once: dict.new(),
        ran_before:,
        thread_keys: dict.new(),
        draft_runs: dict.new(),
        names_met: dict.new(),
        checked_subject: types.mk_string(""),
        held_for_job: held_aged(meta.held_for_job),
        shapes_rested:,
      ),
    ),
  )
}

fn is_cell(h: Handle, cells: Arena(Cell)) -> Bool {
  arena.get_option(handle_id(h), cells) |> option.is_some
}

// without those of realms that are gone, whose ids others may get
fn living_statics(st: Agent, cells: Arena(Cell)) -> types.LegacyStatics {
  let last = st.regexp_statics
  let is_living = fn(constructor) { is_cell(handle_at(constructor), cells) }
  let others = dict.filter(last.others, fn(id, _) { is_living(id) })
  use <- bool.guard(
    is_living(last.constructor),
    types.LegacyStatics(..last, others:),
  )
  let running = handle_id(st.realm.regexp.constructor)
  let now =
    dict.get(others, running)
    |> result.lazy_unwrap(fn() { types.no_legacy_statics(running) })
  types.LegacyStatics(..now, others: dict.delete(others, running))
}

// finding the shapes that objects have goes through every cell, so there have to
// be this many new ones first, and one for this many cells. That also bounds how
// often it happens, as a program gets only so many
const least_new_shapes = 16

const cells_per_new_shape = 256

fn rest_shapes(
  store: types.Store,
  cells: Arena(Cell),
  kept: Kept,
  live_count: Int,
) -> #(Dict(Int, types.ShapeDesc), Int) {
  let Kept(below:, cells: before, shapes: first, ..) = kept
  let rested = store.meta.shapes_rested
  let enough = int.max(least_new_shapes, live_count / cells_per_new_shape)
  use <- bool.guard(store.next_shape - rested < enough, #(store.shapes, rested))
  #(rest(store.shapes, first, cells, below, before), store.next_shape)
}

@external(erlang, "arc_rt_shapes_ffi", "rest")
fn rest(
  shapes: Dict(Int, types.ShapeDesc),
  first: Int,
  cells: Arena(Cell),
  below: Int,
  before: Arena(Cell),
) -> Dict(Int, types.ShapeDesc)

// looking for dead units goes through every cell, so there has to be about as
// much new as there was left the last time, and at least this many bytes
const least_new_units = 1_000_000

const origin_bytes = 72

/// Lets go of the syntax and the origin of each unit that nothing can run a
/// function of any more, and of what was compiled from it. `running` names the
/// units of the frames that run now. Does nothing unless a full gc just ended and
/// there is much that is new.
pub fn forget_dead_units(st: Agent, running: List(Int)) -> Agent {
  let meta = st.store.meta
  let size = units_size(meta.unit_syntax, meta.unit_origins)
  use <- bool.guard(
    meta.minors_since_major > 0 || size < 2 * meta.units_kept + least_new_units,
    st,
  )
  let live = {
    use live, _, cell <- fold_cells(st.cells, set.from_list(running))
    case cell {
      SClosure(unit:, ..)
      | SObject(kind: BytecodeFn(unit:, ..), ..)
      | SGenerator(body: BodyWaits(SuspendedFrame(unit:, ..)), ..)
      | SObject(kind: GeneratorObj(BodyWaits(SuspendedFrame(unit:, ..))), ..)
      | SAsyncGen(resume: SuspendedFrame(unit:, ..), ..)
      | SAsyncContext(resume: SuspendedFrame(unit:, ..), ..) ->
        set.insert(live, unit.id)
      // its text is written when something asks for it
      SObject(kind: ErrorObj(stack: types.Stack(frames:, ..)), ..) ->
        list.fold(frames, live, fn(live, frame) {
          case frame {
            types.FrameInfo(unit_id:, ..) -> set.insert(live, unit_id)
            types.Unlisted(..) -> live
          }
        })
      _ -> live
    }
  }
  let unit_syntax =
    dict.filter(meta.unit_syntax, fn(unit, _) { set.contains(live, unit) })
  let lazy_code =
    dict.filter(meta.lazy_code, fn(key, _) { dict.has_key(unit_syntax, key.0) })
  // a host may hold a module that it has yet to run, which no cell shows
  let unit_origins =
    dict.filter(meta.unit_origins, fn(unit, origin) {
      origin.name != types.eval_unit_name || set.contains(live, unit)
    })
  rt_store.with_meta(
    st,
    types.StoreMeta(
      ..meta,
      unit_syntax:,
      unit_origins:,
      lazy_code:,
      units_kept: units_size(unit_syntax, unit_origins),
    ),
  )
}

fn fold_cells(cells: Arena(Cell), initial: a, f: fn(a, Int, Cell) -> a) -> a {
  arena.fold(fn(id, cell, acc) { f(acc, id, cell) }, initial, cells)
}

fn units_size(
  syntax: Dict(Int, BitArray),
  origins: Dict(Int, types.UnitOrigin),
) -> Int {
  use size, _, packed <- dict.fold(syntax, origin_bytes * dict.size(origins))
  size + bit_array.byte_size(packed)
}

@external(erlang, "arc_rt_callees_ffi", "keep")
fn keep_callees(callees: Callees, cells: Arena(Cell)) -> Callees

fn drop_handled_rejections(st: Agent) -> Agent {
  let meta = st.store.meta
  let unhandled_rejections = {
    use rejection <- list.filter(meta.unhandled_rejections)
    case arena.get_option(handle_id(rejection.promise), st.cells) {
      Some(SPromise(stage: types.StageRejected, ..)) -> True
      Some(SObject(kind: PromiseObj(is_handled:, ..), ..)) -> !is_handled
      _ -> False
    }
  }
  rt_store.with_meta(st, types.StoreMeta(..meta, unhandled_rejections:))
}

// frees only ids from w up, which is young_start or later. Older cells reach
// those only if written or made since the last gc
fn collect_minor(st: Agent, extra_roots: List(Handle), w: Int) -> Agent {
  let st = rt_store.save_realm(st)
  let store = st.store
  let meta = store.meta
  let Above(cells:, survivors:, walked:, cleanups:, ..) =
    collect_above(
      st,
      extra_roots,
      // a job never changes, so an old one holds only old cells
      job_queue_fresh,
      w,
      meta.old_gen,
      // what an old one points at is old, or was just found by its change
      [],
      False,
      fn(_) { None },
    )
  // the next one will likely walk as much, so as much has to be made first
  let thresholds = int.max(1, walked / { 2 * meta.gc_threshold })
  Agent(
    ..st,
    cells:,
    gc_at: st.next_id + thresholds * meta.gc_threshold,
    store: Store(
      ..store,
      roots: roots_seen(st),
      microtasks: list.fold(
        cleanups,
        job_queue_aged(store.microtasks),
        job_queue_push,
      ),
      meta: types.StoreMeta(
        ..meta,
        live_count: meta.live_count + w - meta.young_start + survivors,
        realms: list.filter(meta.realms, is_cell(_, cells)),
        old_gen: cells,
        young_start: st.next_id,
        minors_since_major: meta.minors_since_major + thresholds,
        times_put_off: 0,
        ran_once: dict.new(),
        ran_before: ran(meta),
        checked_subject: types.mk_string(""),
        held_for_job: held_aged(meta.held_for_job),
      ),
    ),
  )
}

/// the ids of functions that are gone stay in here, and a program that evals in
/// a loop never stops making them. So past this many it starts over, and then a
/// function that ran once counts as new again
const most_ran_before = 4096

fn ran(meta: types.StoreMeta) -> Dict(Int, Int) {
  let before = case dict.size(meta.ran_before) > most_ran_before {
    True -> dict.new()
    False -> meta.ran_before
  }
  use ids, id, _ <- dict.fold(meta.ran_once, before)
  dict.insert(ids, id, 0)
}

/// code that had to be built again may have to be once more, as when each call of
/// a function makes the same many closures anew and runs every one a few times.
/// So from then on it only goes at the last of this many full gcs in a row that
/// nothing asked for it in
const gcs_unused = resting_code.gcs_unused

/// what is built already of the functions that still run as drafts
@external(erlang, "arc_interp_thread_ffi", "waiting_code")
fn waiting_code(draft_runs: Dict(Int, DraftRun)) -> Dict(Int, FuncTemplate)

/// the code that a full gc leaves for the next one to look at, and what it says
/// of the code it drops
fn still_kept(
  meta: types.StoreMeta,
) -> #(Dict(Int, FuncTemplate), Dict(Int, Int)) {
  let threaded = dict.merge(meta.threaded, waiting_code(meta.draft_runs))
  use #(kept, before) as acc, id, code <- dict.fold(meta.threaded_before, #(
    threaded,
    ran(meta),
  ))
  case dict.has_key(threaded, id), dict.get(before, id) {
    True, Ok(left) if left > 0 && left < gcs_unused -> #(
      kept,
      dict.insert(before, id, gcs_unused),
    )
    True, _ -> acc
    False, Ok(left) if left > 1 -> #(
      dict.insert(kept, id, code),
      dict.insert(before, id, left - 1),
    )
    False, _ -> #(kept, dict.insert(before, id, gcs_unused))
  }
}

// A major gc of what a run has made since next_id was `began`. Any older cell may
// be alive, so it walks all of those but the kept ones, and since a major of the
// outermost run may yet free them, ids are not handed out again
fn collect_run(st: Agent, extra_roots: List(Handle), began: Int) -> Agent {
  let st = rt_store.save_realm(st)
  let store = st.store
  let meta = store.meta
  let before = case meta.kept.below {
    0 -> arena.new()
    _ -> meta.kept.cells
  }
  let Above(cells:, survivors:, older:, cleanups:, ..) =
    collect_above(
      st,
      extra_roots,
      job_queue_to_list,
      began,
      before,
      meta.kept.weak_ids,
      True,
      fn(_) { None },
    )
  let live_count = meta.kept.count + older + survivors
  Agent(
    ..st,
    cells:,
    gc_at: st.next_id + meta.gc_threshold,
    store: Store(
      ..store,
      roots: roots_seen(st),
      microtasks: list.fold(
        cleanups,
        job_queue_aged(store.microtasks),
        job_queue_push,
      ),
      meta: types.StoreMeta(
        ..meta,
        live_count:,
        realms: list.filter(meta.realms, is_cell(_, cells)),
        old_gen: cells,
        young_start: st.next_id,
        minors_since_major: meta.minors_since_major + 1,
        run_major_live: live_count,
        run_major_minors: meta.minors_since_major + 1,
        run_major_began: began,
        times_put_off: 0,
        threaded: dict.new(),
        threaded_before: meta.threaded,
        ran_once: dict.new(),
        ran_before: ran(meta),
        checked_subject: types.mk_string(""),
        held_for_job: held_aged(meta.held_for_job),
      ),
    ),
  )
}

type Above {
  Above(
    cells: Arena(Cell),
    survivors: Int,
    // how many cells below w differ from before
    older: Int,
    next_id: Int,
    // how much had to be gone through to find the roots
    walked: Int,
    cleanups: List(Job),
  )
}

// a gc of the ids from w up; cells below w reach them only where they differ
// from `before`. In a full one a weak map's value lives only if its key does,
// and every weak container loses its dead entries
fn collect_above(
  st: Agent,
  extra_roots: List(Handle),
  jobs: fn(JobQueue) -> List(Job),
  w: Int,
  before: Arena(Cell),
  weak: List(Int),
  full: Bool,
  // where ids are handed out from next, given one past the highest survivor
  restart: fn(Int) -> Option(Int),
) -> Above {
  let cells = st.cells
  let roots =
    list.fold(extra_roots, roots_with(st, jobs, full:), fn(a, h) { [h, ..a] })
  let held = case full {
    // less the pins from before keeping, which every engine has
    True ->
      list.length(roots)
      - int.min(st.store.meta.kept.pins, set.size(st.store.roots.pinned))
    False -> list.length(roots)
  }
  let older = arena.diff_below(w, before, cells)
  let #(roots, weak) = {
    use #(acc, weak), id <- list.fold(older, #(roots, weak))
    case arena.get_option(id, cells), arena.get_option(id, before) {
      Some(cell), Some(before) if full -> #(
        diff_cells(without_weak(before), without_weak(cell), acc),
        weak,
      )
      Some(cell), Some(before) -> #(diff_cells(before, cell, acc), weak)
      Some(cell), None if full -> #(
        cell_refs(without_weak(cell), acc),
        case is_weak_cell(cell) {
          True -> [id, ..weak]
          False -> weak
        },
      )
      Some(cell), None -> #(cell_refs(cell, acc), weak)
      None, _ -> #(acc, weak)
    }
  }
  let walked = held + diffed(roots)
  let #(live, survivors, weak, past) = case full {
    True -> mark_by_key(cells, roots, w, weak)
    False -> mark(cells, roots, w, weak)
  }
  let is_live = fn(id) { id < w || is_marked(id, live) }
  // a bigint that a cell keeps can look like an id that was never handed out
  let next_id =
    restart(int.min(past, st.next_id))
    |> option.unwrap(st.next_id)
    |> int.max(st.store.meta.boxes_known)
  let kept = arena.keep_marked(w, st.next_id, live, next_id, cells)
  // ids are never reused, so stale weak keys only cost memory until a major
  let #(kept, cleanups) = {
    use #(kept, cleanups) as unchanged, id <- list.fold(weak, #(kept, []))
    case arena.get_option(id, kept) {
      Some(cell) ->
        case full || holds_weak_targets(cell) {
          // most often nothing died
          True ->
            case prune_weak_cell(cell, w, live) {
              pruned if pruned == cell -> unchanged
              pruned -> #(
                arena.set(id, pruned, kept),
                push_cleanups(cell, is_live, cleanups),
              )
            }
          False -> unchanged
        }
      None -> unchanged
    }
  }
  Above(
    cells: kept,
    survivors:,
    older: list.length(older),
    next_id:,
    walked:,
    cleanups:,
  )
}

// how much diff_cells says it went through
@external(erlang, "arc_rt_gc_ffi", "diffed")
fn diffed(roots: List(Handle)) -> Int

// the last registered is the first in the list
fn push_cleanups(
  cell: Cell,
  is_live: fn(Int) -> Bool,
  cleanups: List(Job),
) -> List(Job) {
  case cell {
    SObject(kind: FinalizationRegistryObj(callback:, registrations:), ..) -> {
      use cleanups, r <- list.fold(registrations, cleanups)
      case weak_live(r.target, is_live) {
        Some(_) -> cleanups
        None -> [CleanupJob(callback:, held: r.held), ..cleanups]
      }
    }
    _ -> cleanups
  }
}

fn holds_weak_targets(cell: Cell) -> Bool {
  case cell {
    SObject(kind: WeakRefObj(..), ..)
    | SObject(kind: FinalizationRegistryObj(..), ..) -> True
    _ -> False
  }
}

// called by name from arc_rt_gc_ffi
pub fn is_weak_cell(cell: Cell) -> Bool {
  case cell {
    SObject(kind: WeakMapObj(..), ..)
    | SObject(kind: WeakSetObj(..), ..)
    | SObject(kind: FinalizationRegistryObj(..), ..)
    | SObject(kind: WeakRefObj(..), ..) -> True
    _ -> False
  }
}

/// what a cell keeps alive by itself. Called by name from arc_rt_gc_ffi
pub fn without_weak(cell: Cell) -> Cell {
  case cell {
    SObject(kind: WeakMapObj(..), ..) ->
      SObject(..cell, kind: WeakMapObj(entries: dict.new()))
    SObject(kind: WeakSetObj(..), ..) ->
      SObject(..cell, kind: WeakSetObj(entries: dict.new()))
    SObject(kind: WeakRefObj(..), ..) ->
      SObject(..cell, kind: WeakRefObj(target: None))
    SObject(kind: FinalizationRegistryObj(callback:, registrations:), ..) -> {
      let registrations = {
        use r <- list.map(registrations)
        Registration(..r, target: types.mk_undefined(), unregister_token: None)
      }
      SObject(..cell, kind: FinalizationRegistryObj(callback:, registrations:))
    }
    _ -> cell
  }
}

// call ics name cell ids that sweep hands out again
fn is_read_ic(entry: IcEntry) -> Bool {
  case entry {
    IcRead(..) | IcOff -> True
    // evaluated code mints literal sites without end, and a refill is cheap
    IcLiteral(..) -> False
    IcCall(..) | IcInit(..) | IcGlobal(..) -> False
  }
}

// the live ids from w up, what they weigh, the weak containers among them
// added to weak, and one past the highest
@external(erlang, "arc_rt_gc_ffi", "mark")
fn mark(
  cells: Arena(Cell),
  roots: List(Handle),
  w: Int,
  weak: List(Int),
) -> #(arena.Marks, Int, List(Int), Int)

// the same, with the values of weak maps only where the key is live. Weak names
// the weak containers below w
@external(erlang, "arc_rt_gc_ffi", "mark_by_key")
fn mark_by_key(
  cells: Arena(Cell),
  roots: List(Handle),
  w: Int,
  weak: List(Int),
) -> #(arena.Marks, Int, List(Int), Int)

@external(erlang, "arc_rt_gc_ffi", "is_marked")
fn is_marked(id: Int, marks: arena.Marks) -> Bool

// drop weak entries and registrations whose target died
fn prune_weak_cell(cell: Cell, w: Int, marks: arena.Marks) -> Cell {
  let is_live = fn(id) { id < w || is_marked(id, marks) }
  case cell {
    SObject(kind: WeakMapObj(entries:), ..) ->
      SObject(..cell, kind: WeakMapObj(live_entries(entries, w, marks)))
    SObject(kind: WeakSetObj(entries:), ..) ->
      SObject(..cell, kind: WeakSetObj(live_entries(entries, w, marks)))
    SObject(kind: FinalizationRegistryObj(callback:, registrations:), ..) -> {
      let registrations =
        list.filter(registrations, fn(r) {
          option.is_some(weak_live(r.target, is_live))
        })
        |> list.map(fn(r) {
          Registration(
            ..r,
            unregister_token: option.then(r.unregister_token, weak_live(
              _,
              is_live,
            )),
          )
        })
      SObject(..cell, kind: FinalizationRegistryObj(callback:, registrations:))
    }
    SObject(kind: WeakRefObj(target:), ..) ->
      SObject(
        ..cell,
        kind: WeakRefObj(target: option.then(target, weak_live(_, is_live))),
      )
    _ -> cell
  }
}

// an entry goes with its key
@external(erlang, "arc_rt_gc_ffi", "live_entries")
fn live_entries(
  entries: Dict(JsVal, v),
  w: Int,
  marks: arena.Marks,
) -> Dict(JsVal, v)

fn weak_live(v: JsVal, is_live: fn(Int) -> Bool) -> Option(JsVal) {
  case classify(v) {
    KHandle(h) ->
      case is_live(handle_id(h)) {
        True -> Some(v)
        False -> None
      }
    _ -> Some(v)
  }
}

pub fn alloc_since_gc(st: Agent) -> Int {
  st.next_id - st.store.meta.young_start
}

pub type GcStats {
  GcStats(live_count: Int, next_id: Int, alloc_since_gc: Int)
}

pub fn stats(st: Agent) -> GcStats {
  GcStats(
    live_count: arena.count(st.cells),
    next_id: st.next_id,
    alloc_since_gc: alloc_since_gc(st),
  )
}

pub fn is_live(st: Agent, h: Handle) -> Bool {
  option.is_some(arena.get_option(handle_id(h), st.cells))
}
