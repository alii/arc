import arc/host_hooks.{type HostHooks}
import arc/rt/arena.{type Arena}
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

pub type SnapshotError {
  SnapshotContainsCompiledCode(handle: Handle)
  SnapshotContainsHostJob
  SnapshotContainsWaiter
}

pub type DeserializeError {
  MalformedBinary
  /// another build of arc saved it, or one whose builtins were not the same
  IncompatibleSnapshot
}

type Image {
  Image(
    pinned_roots: Set(Int),
    gc_at: Int,
    gc_threshold: Int,
    prop_seq: Int,
    next_private_id: Int,
    next_symbol_id: Int,
    microtasks: List(Job),
    unhandled_rejections: List(types.Rejection),
    next_shape: Int,
    next_unit_id: Int,
    next_template_id: Int,
    unit_texts: Dict(Int, UnitText),
    regexp_statics: Dict(Int, LegacyStatics),
    realm: Realm,
    unit_origins: Dict(Int, UnitOrigin),
    realms: Dict(Int, Realm),
    template_objects: Dict(String, Handle),
  )
}

// cells, next_id, shapes and the image. The cells of a saved agent are only
// those a new one doesn't have just so
type Parts(cells) =
  #(cells, Int, Dict(Int, ShapeDesc), Image)

/// tells this build of arc from others by the code of all its modules. It reads
/// the files of those that aren't loaded
@external(erlang, "arc_rt_snapshot_ffi", "build")
pub fn this_build() -> BitArray

@external(erlang, "arc_rt_snapshot_ffi", "encode")
fn encode(
  build: BitArray,
  start: Parts(Arena(Cell)),
  saved: Parts(List(#(Int, Cell))),
) -> BitArray

@external(erlang, "arc_rt_snapshot_ffi", "decode")
fn decode(
  build: BitArray,
  start: Parts(Arena(Cell)),
  data: BitArray,
) -> Result(Parts(Arena(Cell)), DeserializeError)

pub fn serialize(st: Agent) -> Result(BitArray, SnapshotError) {
  apart_from(rt_builtins.new_agent(st.store.meta.hooks), st, this_build())
}

/// with the builtins in it too, so that loading it makes none
pub fn serialize_with_builtins(
  st: Agent,
  build: BitArray,
) -> Result(BitArray, SnapshotError) {
  apart_from(without_builtins(st.store.meta.hooks), st, build)
}

fn without_builtins(hooks: HostHooks) -> Agent {
  rt_store.new_agent(hooks) |> rt_builtins.seed_ops
}

fn apart_from(
  start: Agent,
  st: Agent,
  build: BitArray,
) -> Result(BitArray, SnapshotError) {
  let cells =
    list.map(arena.changes(start.next_id, start.cells, st.cells), fn(changed) {
      let #(id, cell) = changed
      #(id, drop_regexp_matcher(cell) |> drop_threaded_code)
    })
  let image = image(st)
  use Nil <- result.try(case st.store.meta.waiters {
    [] -> Ok(Nil)
    [_, ..] -> Error(SnapshotContainsWaiter)
  })
  use Nil <- result.try(check_cells(cells))
  use Nil <- result.map(check_jobs(image.microtasks))
  encode(build, parts(start), #(cells, st.next_id, st.store.shapes, image))
}

fn parts(st: Agent) -> Parts(Arena(Cell)) {
  #(st.cells, st.next_id, st.store.shapes, image(st))
}

fn image(st: Agent) -> Image {
  let Agent(
    cells: _,
    next_id: _,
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
    shapes: _,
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
      ran_once: _,
      ran_before: _,
      thread_keys: _,
      draft_runs: _,
      hooks: _,
      next_template_id:,
      unit_texts:,
      units_kept: _,
      unit_origins:,
      kept: _,
      template_objects:,
      host_fns: _,
      realms:,
      import_hook: _,
      waiters: _,
      tz_zones: _,
      date_formatters: _,
      checked_subject: _,
      json_keys: _,
      run_major_live: _,
      run_major_minors: _,
      run_major_began: _,
      held_for_job: _,
    ),
  ) = store
  Image(
    pinned_roots:,
    gc_at:,
    gc_threshold:,
    prop_seq:,
    next_private_id:,
    next_symbol_id:,
    microtasks: types.job_queue_to_list(microtasks),
    unhandled_rejections:,
    next_shape:,
    next_unit_id:,
    next_template_id:,
    unit_texts:,
    unit_origins:,
    regexp_statics:,
    realm:,
    realms:,
    template_objects:,
  )
}

pub fn deserialize(
  data: BitArray,
  hooks: HostHooks,
) -> Result(Agent, DeserializeError) {
  onto(rt_builtins.new_agent(hooks), data, this_build())
}

pub fn deserialize_with_builtins(
  data: BitArray,
  hooks: HostHooks,
  build: BitArray,
) -> Result(Agent, DeserializeError) {
  onto(without_builtins(hooks), data, build)
}

fn onto(
  start: Agent,
  data: BitArray,
  build: BitArray,
) -> Result(Agent, DeserializeError) {
  use restored <- result.map(decode(build, parts(start), data))
  restore(start, restored)
}

// as far as the collector knows, all that was saved was just made
fn restore(start: Agent, restored: Parts(Arena(Cell))) -> Agent {
  let #(cells, next_id, shapes, image) = restored
  let Image(
    pinned_roots:,
    gc_at:,
    gc_threshold:,
    prop_seq:,
    next_private_id:,
    next_symbol_id:,
    microtasks:,
    unhandled_rejections:,
    next_shape:,
    next_unit_id:,
    next_template_id:,
    unit_texts:,
    regexp_statics:,
    realm:,
    realms:,
    template_objects:,
    unit_origins:,
  ) = image
  let store =
    Store(
      ..start.store,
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
        ..start.store.meta,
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
  Agent(..start, cells:, next_id:, gc_at:, prop_seq:, realm:, store:)
}

fn check_cells(cells: List(#(Int, Cell))) -> Result(Nil, SnapshotError) {
  use #(id, cell) <- list.try_each(cells)
  case holds_compiled_code(cell) {
    True -> Error(SnapshotContainsCompiledCode(Handle(id)))
    False -> Ok(Nil)
  }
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
        ReactionJob(..)
        | ResolveThenableJob(..)
        | types.AdoptJob(..)
        | types.CleanupJob(..) -> False
      }
    })
  case has_host_job {
    True -> Error(SnapshotContainsHostJob)
    False -> Ok(Nil)
  }
}
