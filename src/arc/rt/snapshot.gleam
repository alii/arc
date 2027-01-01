import arc/host_hooks.{type HostHooks}
import arc/rt/arena
import arc/rt/builtins as rt_builtins
import arc/rt/bytecode
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Cell, type Handle, type Job, type LegacyStatics, type Realm,
  type ShapeDesc, type UnitOrigin, type UnitText, Agent, BytecodeFn, CompiledFn,
  Handle, HostJob, NativeFn, NotCompiled, ReactionJob, RegExpConstructor,
  RegExpN, RegExpObj, ResolveThenableJob, ResumeCompiled, ResumeFrame,
  SAsyncContext, SAsyncGen, SBox, SDisposeCapability, SGather, SGenerator,
  SObject, SShapedObject, Store,
}
import gleam/dict.{type Dict}
import gleam/list
import gleam/option.{None}
import gleam/result
import gleam/set.{type Set}

// bump on any change to the image or runtime records
pub const abi_version = 26

pub type SnapshotError {
  SnapshotContainsCompiledCode(handle: Handle)
  SnapshotContainsHostJob
  SnapshotContainsWaiter
}

pub type DeserializeError {
  MalformedBinary
  IncompatibleSnapshot
}

type StoreImage {
  StoreImage(
    cells: Dict(Int, Cell),
    next_id: Int,
    pinned_roots: Set(Int),
    gc_at: Int,
    gc_threshold: Int,
    prop_seq: Int,
    next_private_id: Int,
    next_symbol_id: Int,
    microtasks: List(Job),
    unhandled_rejections: List(Int),
    shapes: Dict(Int, ShapeDesc),
    next_shape: Int,
    next_unit_id: Int,
    next_template_id: Int,
    unit_texts: Dict(Int, UnitText),
    regexp_statics: Dict(Int, LegacyStatics),
    unit_origins: Dict(Int, UnitOrigin),
  )
}

type RealmImage {
  RealmImage(
    current: Realm,
    realms: Dict(Int, Realm),
    template_objects: Dict(String, Handle),
  )
}

@external(erlang, "arc_rt_snapshot_ffi", "encode")
fn encode(version: Int, store: StoreImage, realms: RealmImage) -> BitArray

@external(erlang, "arc_rt_snapshot_ffi", "decode")
fn decode(
  version: Int,
  data: BitArray,
) -> Result(#(StoreImage, RealmImage), DeserializeError)

pub fn serialize(st: Agent) -> Result(BitArray, SnapshotError) {
  let Agent(
    cells:,
    next_id:,
    gc_at:,
    prop_seq:,
    call_depth: _,
    frames: _,
    realm:,
    store:,
    callees: _,
    globals: _,
  ) = st
  let Store(
    regexp_statics:,
    shapes:,
    next_shape:,
    ics: _,
    plain_write_protos: _,
    global_epoch: _,
    ops: _,
    microtasks:,
    pinned_roots:,
    meta: types.StoreMeta(
      gc_threshold:,
      live_count: _,
      next_private_id:,
      next_symbol_id:,
      next_unit_id:,
      unhandled_rejections:,
      old_gen: _,
      young_start: _,
      major_live: _,
      minors_since_major: _,
      plain_index_protos: _,
      async_context_mapping: _,
      lazy_code: _,
      threaded: _,
      threaded_before: _,
      thread_keys: _,
      draft_runs: _,
      hooks: _,
      next_template_id:,
      unit_texts:,
      unit_origins:,
      kept: _,
      template_objects:,
      host_fns: _,
      realms:,
      import_hook: _,
      waiters:,
      tz_zones: _,
      checked_subject: _,
      json_keys: _,
    ),
  ) = store
  use Nil <- result.try(case waiters {
    [] -> Ok(Nil)
    [_, ..] -> Error(SnapshotContainsWaiter)
  })
  let microtasks = types.job_queue_to_list(microtasks)
  let cells =
    arena.fold(
      fn(id, cell, acc) {
        dict.insert(acc, id, drop_regexp_matcher(cell) |> drop_threaded_code)
      },
      dict.new(),
      cells,
    )
  use Nil <- result.try(check_cells(cells))
  use Nil <- result.try(check_jobs(microtasks))
  let store =
    StoreImage(
      cells:,
      next_id:,
      pinned_roots:,
      gc_at:,
      gc_threshold:,
      prop_seq:,
      next_private_id:,
      next_symbol_id:,
      microtasks:,
      unhandled_rejections:,
      shapes:,
      next_shape:,
      next_unit_id:,
      next_template_id:,
      unit_texts:,
      regexp_statics:,
      unit_origins:,
    )
  let realms = RealmImage(current: realm, realms:, template_objects:)
  Ok(encode(abi_version, store, realms))
}

pub fn deserialize(
  data: BitArray,
  hooks: HostHooks,
) -> Result(Agent, DeserializeError) {
  use #(store, realms) <- result.map(decode(abi_version, data))
  restore(store, realms, hooks) |> rt_builtins.seed_ops
}

fn restore(image: StoreImage, realms: RealmImage, hooks: HostHooks) -> Agent {
  let RealmImage(current: realm, realms:, template_objects:) = realms
  let StoreImage(
    cells:,
    next_id:,
    pinned_roots:,
    gc_at:,
    gc_threshold:,
    prop_seq:,
    next_private_id:,
    next_symbol_id:,
    microtasks:,
    unhandled_rejections:,
    shapes:,
    next_shape:,
    next_unit_id:,
    next_template_id:,
    unit_texts:,
    regexp_statics:,
    unit_origins:,
  ) = image
  let fresh = rt_store.new(hooks)
  let store =
    Store(
      ..fresh,
      regexp_statics:,
      shapes:,
      next_shape:,
      microtasks: list.fold(
        microtasks,
        types.job_queue_new(),
        types.job_queue_push,
      ),
      pinned_roots:,
      meta: types.StoreMeta(
        ..fresh.meta,
        gc_threshold:,
        next_private_id:,
        next_symbol_id:,
        next_unit_id:,
        next_template_id:,
        unhandled_rejections:,
        unit_texts:,
        unit_origins:,
        template_objects:,
        realms:,
      ),
    )
  Agent(
    cells: dict.fold(cells, arena.new(), fn(acc, id, cell) {
      arena.set(id, cell, acc)
    }),
    next_id:,
    gc_at:,
    prop_seq:,
    call_depth: 0,
    frames: [],
    realm:,
    store:,
    callees: rt_store.no_callees(),
    globals: dict.new(),
  )
}

fn check_cells(cells: Dict(Int, Cell)) -> Result(Nil, SnapshotError) {
  dict.fold(cells, Ok(Nil), fn(found, id, cell) {
    case found, holds_compiled_code(cell) {
      Ok(Nil), True -> Error(SnapshotContainsCompiledCode(Handle(id)))
      _, _ -> found
    }
  })
}

fn holds_compiled_code(cell: Cell) -> Bool {
  case cell {
    SObject(kind: CompiledFn(..), ..) -> True
    SGenerator(resume: ResumeCompiled(..), ..)
    | SAsyncGen(resume: ResumeCompiled(..), ..)
    | SAsyncContext(resume: ResumeCompiled(..), ..) -> True
    SGenerator(resume: ResumeFrame(..), ..)
    | SAsyncGen(resume: ResumeFrame(..), ..)
    | SAsyncContext(resume: ResumeFrame(..), ..) -> False
    SObject(..)
    | SBox(..)
    | SShapedObject(..)
    | SDisposeCapability(..)
    | SGather(..) -> False
  }
}

// compiled re pattern is otp-release specific
fn drop_regexp_matcher(cell: Cell) -> Cell {
  case cell {
    SObject(kind: RegExpObj(..) as kind, ..) ->
      SObject(..cell, kind: RegExpObj(..kind, compiled: NotCompiled))
    SObject(
      kind: NativeFn(token: RegExpN(RegExpConstructor(..)), ..) as kind,
      ..,
    ) ->
      SObject(
        ..cell,
        kind: NativeFn(
          ..kind,
          token: RegExpN(RegExpConstructor(
            proto_props: None,
            compiled: dict.new(),
          )),
        ),
      )
    _ -> cell
  }
}

// closures don't outlive the module they were made in
fn drop_threaded_code(cell: Cell) -> Cell {
  case cell {
    SObject(kind: BytecodeFn(template:, ..) as kind, ..) ->
      SObject(
        ..cell,
        kind: BytecodeFn(..kind, template: bytecode.unthreaded(template)),
      )
    SGenerator(resume:, ..) ->
      SGenerator(..cell, resume: unthreaded_resume(resume))
    SAsyncGen(resume:, ..) ->
      SAsyncGen(..cell, resume: unthreaded_resume(resume))
    SAsyncContext(resume:, ..) ->
      SAsyncContext(..cell, resume: unthreaded_resume(resume))
    _ -> cell
  }
}

fn unthreaded_resume(resume: types.Resume) -> types.Resume {
  case resume {
    ResumeFrame(frame:) ->
      ResumeFrame(
        bytecode.SuspendedFrame(
          ..frame,
          template: bytecode.unthreaded(frame.template),
        ),
      )
    ResumeCompiled(..) -> resume
  }
}

fn check_jobs(jobs: List(Job)) -> Result(Nil, SnapshotError) {
  let has_host_job =
    list.any(jobs, fn(job) {
      case job {
        HostJob(..) -> True
        ReactionJob(..) | ResolveThenableJob(..) | types.AdoptJob(..) -> False
      }
    })
  case has_host_job {
    True -> Error(SnapshotContainsHostJob)
    False -> Ok(Nil)
  }
}
