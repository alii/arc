import arc/bytecode/error_kind.{RangeError}
import arc/bytecode/names
import arc/host_hooks.{type HostHooks}
import arc/rt/arena
import arc/rt/limits
import arc/rt/prop_map
import arc/rt/types.{
  type Agent, type Callees, type Cell, type Handle, type JsOps, type JsVal,
  type Property, type Realm, type Store, type StoreMeta, type Unit,
  type UnitOrigin, Agent, DataProperty, JsOps, RealmObj, Roots, SBox, SObject,
  Store, StoreMeta, Unit, handle_at, handle_id,
}
import gleam/bool
import gleam/dict
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/set

// young generation size in cells between minor gcs
const gc_threshold = 2048

/// an agent with an empty heap and no realm yet
pub fn new_agent(hooks: HostHooks) -> Agent {
  Agent(
    cells: arena.new(),
    next_id: arena.first_id,
    gc_at: arena.first_id + gc_threshold,
    // past the constant birth seqs
    prop_seq: 3,
    call_depth: 0,
    frames: [],
    realm: types.unset_realm(),
    store: new(hooks),
    regexp_statics: types.no_legacy_statics(-1),
    globals: dict.new(),
  )
}

@external(erlang, "arc_rt_store_ffi", "iter_result_shape")
fn iter_result_shape() -> types.HeldShape

// §7.4.16 createiteratorresultobject
@external(erlang, "arc_rt_store_ffi", "new_iter_result")
pub fn new_iter_result(st: Agent, value: JsVal, done: JsVal) -> #(Handle, Agent)

// §7.3.18 createarrayfromlist
@external(erlang, "arc_rt_store_ffi", "new_array")
pub fn new_array(st: Agent, elems: List(JsVal)) -> #(JsVal, Agent)

/// gives the process a heap worth running code in, for as long as `run` takes
pub fn with_room(st: Agent, run: fn() -> a) -> a {
  in_room(st.store.meta.hooks.collect_when_idle, run)
}

@external(erlang, "arc_rt_store_ffi", "with_room")
fn in_room(collect_after: Bool, run: fn() -> a) -> a

/// for after each collection in such a run, when nothing holds the agent from before
@external(erlang, "arc_rt_store_ffi", "collected")
pub fn collected() -> Nil

/// For before each collection in such a run: has the process's own collections stay cheap
/// while it keeps long strings and buffers. Also says whether so much more of them
/// gathered since the last look that only a major gc may free it
@external(erlang, "arc_rt_store_ffi", "binaries_piled_up")
pub fn binaries_piled_up() -> Bool

/// For before a major gc in such a run: the process's own full one follows it, which is
/// what gives memory back
@external(erlang, "arc_rt_store_ffi", "free_after")
pub fn free_after() -> Nil

/// what literals make is filed after this shape, apart from what follows a shape key
/// by key, of which there may only be so many
pub const before_literals = 3

/// what the embedder's own objects have that js sees nothing of, see
/// `arc/host.opaque_head`
pub const opaque_shape = 4

fn empty_shape(id: Int) -> types.ShapeDesc {
  types.ShapeDesc(
    slot_count: 0,
    held: types.held_shape(id, dict.new()),
    transitions: dict.new(),
    keys: [],
    copies: True,
    names: None,
  )
}

pub fn new(hooks: HostHooks) -> Store {
  Store(
    callees: no_callees(),
    // 0 is where `new` receivers start, 1 where `{}` starts, 2 is an iterator
    // result's, and no object has the last
    shapes: dict.from_list([
      #(0, empty_shape(0)),
      #(1, empty_shape(1)),
      #(
        2,
        types.ShapeDesc(
          slot_count: 2,
          held: iter_result_shape(),
          transitions: dict.new(),
          keys: [names.done, names.value],
          copies: True,
          names: None,
        ),
      ),
      #(before_literals, empty_shape(before_literals)),
      #(
        opaque_shape,
        types.ShapeDesc(..empty_shape(opaque_shape), copies: False),
      ),
    ]),
    next_shape: 5,
    ics: dict.new(),
    plain_write_protos: dict.new(),
    global_epoch: 0,
    ops: unseeded_ops(),
    microtasks: types.job_queue_new(),
    roots: Roots(pinned: set.new(), fresh: set.new(), host: [], seen: None),
    meta: StoreMeta(
      gc_threshold:,
      live_count: 0,
      next_private_id: 0,
      next_symbol_id: 0,
      next_unit_id: 0,
      unhandled_rejections: [],
      old_gen: arena.new(),
      young_start: arena.first_id,
      major_live: 0,
      minors_since_major: 0,
      plain_index_protos: dict.new(),
      async_context_mapping: types.mk_undefined(),
      lazy_code: dict.new(),
      threaded: dict.new(),
      threaded_before: dict.new(),
      ran_once: dict.new(),
      ran_before: dict.new(),
      thread_keys: dict.new(),
      draft_runs: dict.new(),
      names_met: dict.new(),
      hooks:,
      next_template_id: 1,
      unit_syntax: dict.new(),
      units_kept: 0,
      unit_origins: dict.new(),
      kept: types.Kept(
        below: 0,
        cells: arena.new(),
        weak_ids: [],
        count: 0,
        pins: 0,
        shapes: 0,
      ),
      host_fns: dict.new(),
      realms: [],
      import_hook: None,
      waiters: [],
      tz_zones: dict.new(),
      formatters: types.Formatters(dates: [], made: []),
      checked_subject: types.mk_string(""),
      json_keys: dict.new(),
      run_major_live: 0,
      run_major_minors: 0,
      run_major_began: 0,
      times_put_off: 0,
      boxes_known: 0,
      held_for_job: types.NothingHeld,
      shapes_rested: 0,
    ),
  )
}

@external(erlang, "arc_rt_callees_ffi", "new")
pub fn no_callees() -> Callees

pub fn with_hooks(st: Agent, hooks: HostHooks) -> Agent {
  let store = st.store
  Agent(..st, store: Store(..store, meta: StoreMeta(..store.meta, hooks:)))
}

fn unseeded_ops() -> JsOps {
  JsOps(
    get_prop: fn(_, _, _) { unseeded() },
    call: fn(_, _, _, _) { unseeded() },
    to_object: fn(_, _) { unseeded() },
    new_error: fn(_, _, _) { unseeded() },
    eval_hook: fn(_, _, _) { unseeded() },
    call_bytecode: fn(_, _, _, _, _) { unseeded() },
    prepare_call: fn(_, _, _, _) { unseeded() },
    sorted: fn(_, _, _) { unseeded() },
    settle: fn(_, _) { unseeded() },
    construct_bytecode: fn(_, _, _, _) { unseeded() },
    resume_frame: fn(_, _, _) { unseeded() },
    resume_async: fn(_, _, _, _, _) { unseeded() },
    resume_asyncgen: fn(_, _, _, _) { unseeded() },
    take_from_generator: fn(_, _, _, _, _, _, _, _) { unseeded() },
    resume_turns: fn(_) { unseeded() },
  )
}

// named fn so each stub gets its own type
fn unseeded() -> a {
  panic as "JsOps unseeded — init_realm fills"
}

@external(erlang, "arc_rt_store_ffi", "cell_new")
pub fn cell_new(st: Agent, cell: Cell) -> #(Handle, Agent)

pub fn cell_new_with(
  st: Agent,
  seqs: Int,
  build: fn(Int) -> Cell,
) -> #(Handle, Agent) {
  let id = st.next_id
  let cells = arena.set(id, build(st.prop_seq), st.cells)
  #(
    handle_at(id),
    Agent(..st, cells:, next_id: id + 1, prop_seq: st.prop_seq + seqs),
  )
}

pub fn cell_new_pair(
  st: Agent,
  build: fn(Handle, Handle) -> #(Cell, Cell),
) -> #(Handle, Handle, Agent) {
  let id = st.next_id
  let a = handle_at(id)
  let b = handle_at(id + 1)
  let #(cell_a, cell_b) = build(a, b)
  let cells = arena.set(id + 1, cell_b, arena.set(id, cell_a, st.cells))
  #(a, b, Agent(..st, cells:, next_id: id + 2))
}

@external(erlang, "arc_rt_store_ffi", "cell_get")
pub fn cell_get(st: Agent, h: Handle) -> Cell

/// cell_get for a callee: a function in bytecode, changed or not, is an SClosure
/// of what calling it takes
@external(erlang, "arc_rt_store_ffi", "callee_get")
pub fn callee_get(st: Agent, h: Handle) -> Cell

/// a cell as the heap keeps it. Only what nothing has changed since it was made
/// is an SClosure, an SArray or an SArguments there, and a shaped object is a
/// tuple that is no Cell
@external(erlang, "arc_rt_store_ffi", "cell_kept")
pub fn cell_kept(st: Agent, h: Handle) -> Cell

/// what cell_get gives for a cell taken from the arena itself
@external(erlang, "arc_rt_store_ffi", "opened")
pub fn opened(cell: Cell) -> Cell

@external(erlang, "arc_rt_store_ffi", "cell_set")
pub fn cell_set(st: Agent, h: Handle, cell: Cell) -> Agent

// boxes must be sbox so gc traces them
pub fn box_new(st: Agent, value: JsVal) -> #(Handle, Agent) {
  cell_new(st, SBox(value))
}

@external(erlang, "arc_rt_store_ffi", "box_get")
pub fn box_get(st: Agent, h: Handle) -> JsVal

@external(erlang, "arc_rt_store_ffi", "box_set")
pub fn box_set(st: Agent, h: Handle, value: JsVal) -> Agent

pub fn cell_update(st: Agent, h: Handle, f: fn(Cell) -> Cell) -> Agent {
  cell_set(st, h, f(cell_get(st, h)))
}

/// the same for a function that only gets other code
pub fn code_update(st: Agent, h: Handle, f: fn(Cell) -> Cell) -> Agent {
  code_set(st, h, f(cell_get(st, h)))
}

@external(erlang, "arc_rt_store_ffi", "code_set")
fn code_set(st: Agent, h: Handle, cell: Cell) -> Agent

/// the realm that a handle is the id of, if that is still alive. What the running
/// one has is in the agent
pub fn realm_at(st: Agent, id: Handle) -> Option(Realm) {
  case arena.get_option(handle_id(id), st.cells) {
    Some(SObject(kind: RealmObj(realm:), ..)) -> Some(realm)
    _ -> None
  }
}

/// all realms, with what the running one has as it is now
pub fn realms(st: Agent) -> List(Realm) {
  use realm <- list.filter_map(st.store.meta.realms)
  case realm == st.realm.id {
    True -> Ok(st.realm)
    False -> realm_at(st, realm) |> option.to_result(Nil)
  }
}

/// puts what the running realm has now where the others find it
pub fn save_realm(st: Agent) -> Agent {
  let realm = st.realm
  case realm_at(st, realm.id) {
    Some(saved) if saved == realm -> st
    Some(_) -> cell_set(st, realm.id, realm_cell(realm))
    // it's still being made
    None -> st
  }
}

pub fn realm_cell(realm: Realm) -> Cell {
  types.plain_object(RealmObj(realm:), None, prop_map.new())
}

pub fn cell_free(st: Agent, h: Handle) -> Agent {
  Agent(..st, cells: arena.free(handle_id(h), st.cells))
}

pub fn pin_root(st: Agent, h: Handle) -> Agent {
  pin_ids(st, [h])
}

pub fn pin_ids(st: Agent, ids: List(Handle)) -> Agent {
  use <- bool.guard(ids == [], st)
  let store = st.store
  let Roots(pinned:, fresh:, ..) = store.roots
  let pinned = list.fold(ids, pinned, set.insert)
  let fresh =
    list.filter(ids, fn(h) { handle_id(h) >= store.meta.young_start })
    |> list.fold(fresh, set.insert)
  Agent(
    ..st,
    store: Store(..store, roots: Roots(..store.roots, pinned:, fresh:)),
  )
}

pub fn unpin_ids(st: Agent, ids: List(Handle)) -> Agent {
  use <- bool.guard(ids == [], st)
  let store = st.store
  let Roots(pinned:, fresh:, ..) = store.roots
  let pinned = list.fold(ids, pinned, set.delete)
  let fresh = list.fold(ids, fresh, set.delete)
  Agent(
    ..st,
    store: Store(..store, roots: Roots(..store.roots, pinned:, fresh:)),
  )
}

pub fn next_prop_seq(st: Agent) -> #(Int, Agent) {
  #(st.prop_seq, Agent(..st, prop_seq: st.prop_seq + 1))
}

// spelled out rather than built with types.*_property, so each property takes one call
pub fn frozen_property(st: Agent, value: JsVal) -> #(Property, Agent) {
  let #(seq, st) = next_prop_seq(st)
  let prop =
    DataProperty(
      value:,
      writable: False,
      enumerable: False,
      configurable: False,
      seq:,
    )
  #(prop, st)
}

pub fn plain_property(st: Agent, value: JsVal) -> #(Property, Agent) {
  let #(seq, st) = next_prop_seq(st)
  let prop =
    DataProperty(
      value:,
      writable: True,
      enumerable: True,
      configurable: True,
      seq:,
    )
  #(prop, st)
}

pub fn builtin_property(st: Agent, value: JsVal) -> #(Property, Agent) {
  let #(seq, st) = next_prop_seq(st)
  let prop =
    DataProperty(
      value:,
      writable: True,
      enumerable: False,
      configurable: True,
      seq:,
    )
  #(prop, st)
}

pub fn next_private_id(st: Agent) -> #(Int, Agent) {
  let meta = st.store.meta
  #(
    meta.next_private_id,
    with_meta(st, StoreMeta(..meta, next_private_id: meta.next_private_id + 1)),
  )
}

pub fn next_symbol_id(st: Agent) -> #(Int, Agent) {
  let meta = st.store.meta
  #(
    meta.next_symbol_id,
    with_meta(st, StoreMeta(..meta, next_symbol_id: meta.next_symbol_id + 1)),
  )
}

/// the id the next unit to run will be given
pub fn upcoming_unit_id(st: Agent) -> Int {
  st.store.meta.next_unit_id
}

/// the unit as code of it that runs in the agent's current realm has it
pub fn unit_here(st: Agent, unit: Unit) -> Unit {
  case unit.realm == st.realm.id {
    True -> unit
    False -> Unit(..unit, realm: st.realm.id, shared: st.realm.shared)
  }
}

/// a unit to run in the agent's current realm
pub fn next_unit(st: Agent) -> #(Unit, Agent) {
  let meta = st.store.meta
  #(
    Unit(id: meta.next_unit_id, realm: st.realm.id, shared: st.realm.shared),
    with_meta(st, StoreMeta(..meta, next_unit_id: meta.next_unit_id + 1)),
  )
}

pub fn set_unit_origin(st: Agent, unit_id: Int, origin: UnitOrigin) -> Agent {
  let meta = st.store.meta
  let unit_origins = dict.insert(meta.unit_origins, unit_id, origin)
  with_meta(st, StoreMeta(..meta, unit_origins:))
}

pub fn unit_origin(st: Agent, unit_id: Int) -> Option(UnitOrigin) {
  dict.get(st.store.meta.unit_origins, unit_id) |> option.from_result
}

pub fn with_meta(st: Agent, meta: StoreMeta) -> Agent {
  Agent(..st, store: Store(..st.store, meta:))
}

pub fn enter_call(st: Agent) -> Agent {
  case st.call_depth >= limits.max_call_depth {
    True -> stack_overflow(st)
    False -> Agent(..st, call_depth: st.call_depth + 1)
  }
}

pub fn stack_overflow(st: Agent) -> a {
  let #(e, st) =
    st.store.ops.new_error(st, RangeError, "Maximum call stack size exceeded")
  throw(st, e)
}

pub fn leave_call(st: Agent) -> Agent {
  Agent(..st, call_depth: st.call_depth - 1)
}

@external(erlang, "arc_rt_store_ffi", "throw")
pub fn throw(st: Agent, err_val: JsVal) -> a

@external(erlang, "arc_rt_store_ffi", "is_handle")
pub fn is_handle(v: JsVal) -> Bool
