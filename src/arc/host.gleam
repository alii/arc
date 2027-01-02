// helpers for writing host functions, with validators modelled on node's

import arc/bytecode/error_kind.{type ErrorKind, RangeError, TypeError}
import arc/bytecode/key
import arc/internal/unsafe
import arc/rt/async as rt_async
import arc/rt/buffer as rt_buffer
import arc/rt/builtins/common
import arc/rt/builtins/helpers
import arc/rt/builtins/realm_ops
import arc/rt/call.{NormalCompletion, ThrowCompletion} as rt_call
import arc/rt/gc as rt_gc
import arc/rt/integrity.{type Integrity}
import arc/rt/obj as rt_obj
import arc/rt/prop_map
import arc/rt/store as rt_store
import arc/rt/typed_array_bytes
import arc/rt/types.{
  type Agent, type EvalKind, type Handle, type HostTerm, type JsVal,
  type Property, type UnitOrigin, ArrayBufferObj, Bytes, DataViewObj,
  FunctionBody, HostFnEntry, HostJob, HostObj, JFloat, JInt, KBool, KHandle,
  KNum, KStr, NoElements, OriginEval, PromiseObj, SObject, TypedArrayObj,
  WeakMapObj, classify, mk_object, mk_undefined,
}
import arc/rt/val as rt_val
import gleam/bool
import gleam/dict.{type Dict}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}

/// fixes the payload type, so a read under another brand gives none
pub opaque type Brand(host) {
  Brand(id: Int)
}

/// mint once per embedding
pub fn new_brand() -> Brand(host) {
  Brand(id: unique_integer([Positive]))
}

type UniqueIntegerOption {
  Positive
}

@external(erlang, "erlang", "unique_integer")
fn unique_integer(options: List(UniqueIntegerOption)) -> Int

/// new_target is undefined under a plain call
pub type Context(host) {
  Context(agent: Agent, new_target: JsVal, brand: Brand(host))
}

pub type HostFn(host) =
  fn(Context(host), List(JsVal), JsVal) ->
    #(Result(JsVal, JsVal), Context(host))

/// a named host function of a namespace or class
pub type HostMethod(host) {
  HostMethod(name: String, arity: Int, call: HostFn(host))
}

pub fn from_agent(st: Agent, brand: Brand(host)) -> Context(host) {
  Context(agent: st, new_target: mk_undefined(), brand:)
}

pub fn new_target(ctx: Context(host)) -> JsVal {
  ctx.new_target
}

pub fn with_context(
  st: Agent,
  brand: Brand(host),
  body: fn(Context(host)) -> #(a, Context(host)),
) -> #(a, Agent) {
  let #(result, Context(agent: st, ..)) = body(from_agent(st, brand))
  #(result, rt_async.drain(st))
}

/// missing args are undefined
pub const first_arg = helpers.first_arg_or_undefined

pub const arg_at = helpers.arg_at

pub fn type_error(
  ctx: Context(host),
  msg: String,
) -> #(Result(JsVal, JsVal), Context(host)) {
  throw_new(ctx, TypeError, msg)
}

pub fn range_error(
  ctx: Context(host),
  msg: String,
) -> #(Result(JsVal, JsVal), Context(host)) {
  throw_new(ctx, RangeError, msg)
}

fn throw_new(
  ctx: Context(host),
  kind: ErrorKind,
  msg: String,
) -> #(Result(JsVal, JsVal), Context(host)) {
  let st = ctx.agent
  let #(err, st) = rt_val.new_error(st, kind, msg)
  #(Error(err), Context(..ctx, agent: st))
}

pub fn validate_string(
  ctx: Context(host),
  val: JsVal,
  name: String,
  cont: fn(String, Context(host)) -> #(Result(JsVal, JsVal), Context(host)),
) -> #(Result(JsVal, JsVal), Context(host)) {
  case classify(val) {
    KStr(text) -> cont(text, ctx)
    _ -> invalid_arg_type(ctx, name, "string", val)
  }
}

/// passes the value through; use try_call for one-shot calls
pub fn validate_function(
  ctx: Context(host),
  val: JsVal,
  name: String,
  cont: fn(JsVal, Context(host)) -> #(Result(JsVal, JsVal), Context(host)),
) -> #(Result(JsVal, JsVal), Context(host)) {
  case rt_val.is_callable(ctx.agent, val) {
    True -> cont(val, ctx)
    False -> invalid_arg_type(ctx, name, "function", val)
  }
}

/// error is the thrown value
pub fn call(
  ctx: Context(host),
  callee: JsVal,
  this_val: JsVal,
  args: List(JsVal),
) -> #(Result(JsVal, JsVal), Context(host)) {
  let #(completion, st) = rt_call.try_call(ctx.agent, callee, this_val, args)
  let ctx = Context(..ctx, agent: st)
  case completion {
    NormalCompletion(v) -> #(Ok(v), ctx)
    ThrowCompletion(thrown) -> #(Error(thrown), ctx)
  }
}

/// run a script and give the value of its last expression. `origin` is where
/// it came from. Error is the thrown value, a syntax error among them
pub fn eval(
  ctx: Context(host),
  source: String,
  origin: UnitOrigin,
) -> #(Result(JsVal, JsVal), Context(host)) {
  run_text(ctx, source, OriginEval(origin:))
}

/// make a function with these parameters whose body is `source`, without a copy
/// of it that has the function's own text around it. Lines count from the
/// start of `source`
pub fn compile_function(
  ctx: Context(host),
  source: String,
  parameters: List(String),
  origin: UnitOrigin,
) -> #(Result(JsVal, JsVal), Context(host)) {
  run_text(ctx, source, FunctionBody(origin:, parameters:))
}

fn run_text(
  ctx: Context(host),
  source: String,
  kind: EvalKind,
) -> #(Result(JsVal, JsVal), Context(host)) {
  let #(completion, st) = {
    use st <- rt_call.try_run(ctx.agent)
    st.store.ops.eval_hook(st, source, kind)
  }
  let ctx = Context(..ctx, agent: st)
  case completion {
    NormalCompletion(v) -> #(Ok(v), ctx)
    ThrowCompletion(thrown) -> #(Error(thrown), ctx)
  }
}

pub fn try_call(
  ctx: Context(host),
  callee: JsVal,
  name: String,
  this_val: JsVal,
  args: List(JsVal),
  cont: fn(JsVal, Context(host)) -> #(Result(JsVal, JsVal), Context(host)),
) -> #(Result(JsVal, JsVal), Context(host)) {
  case rt_val.is_callable(ctx.agent, callee) {
    False -> invalid_arg_type(ctx, name, "function", callee)
    True -> {
      let #(result, ctx) = call(ctx, callee, this_val, args)
      case result {
        Ok(v) -> cont(v, ctx)
        Error(thrown) -> #(Error(thrown), ctx)
      }
    }
  }
}

/// typeerror if not a number, rangeerror if not integral or out of range
pub fn validate_integer(
  ctx: Context(host),
  val: JsVal,
  name: String,
  min: Int,
  max: Int,
  cont: fn(Int, Context(host)) -> #(Result(JsVal, JsVal), Context(host)),
) -> #(Result(JsVal, JsVal), Context(host)) {
  case classify(val) {
    KNum(JInt(i)) -> check_range(ctx, name, i, min, max, cont)
    KNum(JFloat(f) as n) ->
      case rt_val.integral_int(f) {
        Some(i) -> check_range(ctx, name, i, min, max, cont)
        None -> not_an_integer(ctx, name, rt_val.jsnum_to_string(n))
      }
    // nan / infinity
    KNum(n) -> not_an_integer(ctx, name, rt_val.jsnum_to_string(n))
    _ -> invalid_arg_type(ctx, name, "integer", val)
  }
}

fn check_range(
  ctx: Context(host),
  name: String,
  i: Int,
  min: Int,
  max: Int,
  cont: fn(Int, Context(host)) -> #(Result(JsVal, JsVal), Context(host)),
) -> #(Result(JsVal, JsVal), Context(host)) {
  case i >= min && i <= max {
    True -> cont(i, ctx)
    False ->
      range_error(
        ctx,
        "The value of \""
          <> name
          <> "\" is out of range. It must be >= "
          <> int.to_string(min)
          <> " and <= "
          <> int.to_string(max)
          <> ". Received "
          <> int.to_string(i),
      )
  }
}

pub fn validate_boolean(
  ctx: Context(host),
  val: JsVal,
  name: String,
  cont: fn(Bool, Context(host)) -> #(Result(JsVal, JsVal), Context(host)),
) -> #(Result(JsVal, JsVal), Context(host)) {
  case classify(val) {
    KBool(b) -> cont(b, ctx)
    _ -> invalid_arg_type(ctx, name, "boolean", val)
  }
}

pub type ResumeOutcome {
  Resumed
  AlreadySettled
  StaleTicket
}

/// root is a private pinned cell that is never handed out
pub opaque type Ticket {
  Ticket(promise: Handle, root: Handle)
}

type TicketRoot {
  TicketRoot(promise: Handle)
}

/// makes a pending promise and the ticket to resume it with later
pub fn suspend(ctx: Context(host)) -> #(JsVal, Ticket, Context(host)) {
  let #(promise, st) = rt_async.new_promise(ctx.agent)
  let root_cell =
    host_cell(
      tag(ticket_brand(), TicketRoot(promise:)),
      None,
      extensible: integrity.False,
    )
  let #(root, st) = rt_store.cell_new(st, root_cell)
  let st = rt_store.pin_root(st, root)
  #(mk_object(promise), Ticket(promise:, root:), Context(..ctx, agent: st))
}

/// queues the settlement as a microtask and drops the ticket root
pub fn resume(
  ctx: Context(host),
  ticket: Ticket,
  outcome: Result(JsVal, JsVal),
) -> #(ResumeOutcome, Context(host)) {
  let Ticket(promise:, root:) = ticket
  case ticket_state(ctx.agent, ticket) {
    Stale -> #(StaleTicket, ctx)
    Spent -> #(AlreadySettled, ctx)
    Live -> {
      let st = rt_gc.release_roots(ctx.agent, [root])
      let st = rt_store.cell_free(st, root)
      let settle = fn(st) {
        case outcome {
          Ok(value) -> rt_async.promise_resolve(st, promise, value)
          Error(reason) -> rt_async.promise_reject(st, promise, reason)
        }
      }
      let st = rt_async.enqueue_job(st, HostJob(run: settle))
      #(Resumed, Context(..ctx, agent: st))
    }
  }
}

/// what queueMicrotask does: calls `callback` with nothing after the jobs that
/// are already waiting, in the async context of now
pub fn queue_microtask(ctx: Context(host), callback: JsVal) -> Context(host) {
  Context(..ctx, agent: rt_async.queue_call(ctx.agent, callback))
}

type TicketState {
  // root cell still names the promise
  Live
  // resumed before, but the promise is still on this agent
  Spent
  Stale
}

fn ticket_state(st: Agent, ticket: Ticket) -> TicketState {
  let Ticket(promise:, root:) = ticket
  use <- bool.guard(is_ticket_root(st, root, promise), Live)
  let spent = rt_gc.is_live(st, promise) && is_promise(st, promise)
  use <- bool.guard(spent, Spent)
  Stale
}

fn is_ticket_root(st: Agent, root: Handle, promise: Handle) -> Bool {
  use <- bool.guard(!rt_gc.is_live(st, root), False)
  case rt_store.cell_get(st, root) {
    SObject(kind: HostObj(payload:), ..) ->
      payload == tag(ticket_brand(), TicketRoot(promise:))
    _ -> False
  }
}

// new_brand ids are positive so 0 is never an embedder brand
fn ticket_brand() -> Brand(TicketRoot) {
  Brand(id: 0)
}

fn is_promise(st: Agent, h: Handle) -> Bool {
  case rt_store.cell_get(st, h) {
    SObject(kind: PromiseObj(..), ..) -> True
    _ -> False
  }
}

/// the value carried across promise jobs and awaits, undefined until set
///
/// a then or await made now runs its continuation with this value current
pub fn async_context(ctx: Context(host)) -> JsVal {
  rt_async.async_context(ctx.agent)
}

/// returns the value it replaced, to put back when the scope ends
pub fn swap_async_context(
  ctx: Context(host),
  mapping: JsVal,
) -> #(JsVal, Context(host)) {
  let previous = rt_async.async_context(ctx.agent)
  let st = rt_async.set_async_context(ctx.agent, mapping)
  #(previous, Context(..ctx, agent: st))
}

pub fn array(
  ctx: Context(host),
  values: List(JsVal),
) -> #(JsVal, Context(host)) {
  let st = ctx.agent
  let #(h, st) = common.alloc_array(st, values, st.realm.array.prototype)
  #(mk_object(h), Context(..ctx, agent: st))
}

pub fn object(
  ctx: Context(host),
  props: List(#(String, JsVal)),
) -> #(JsVal, Context(host)) {
  let st = ctx.agent
  let #(h, st) = common.alloc_plain_object(st, props)
  #(mk_object(h), Context(..ctx, agent: st))
}

// the one place payload types are erased; nothing reads value unless the
// brand matches
type Tagged(host) {
  Tagged(brand: Int, value: host)
}

fn erase(tagged: Tagged(host)) -> HostTerm {
  unsafe.coerce(tagged)
}

fn unerase(term: HostTerm) -> Tagged(host) {
  unsafe.coerce(term)
}

fn tag(brand: Brand(host), value: host) -> HostTerm {
  erase(Tagged(brand: brand.id, value:))
}

fn untag(brand: Brand(host), term: HostTerm) -> Option(host) {
  let Tagged(brand: id, value:) = unerase(term)
  case id == brand.id {
    True -> Some(value)
    False -> None
  }
}

fn host_cell(
  payload: HostTerm,
  proto: Option(Handle),
  extensible extensible: Integrity,
) -> types.Cell {
  SObject(
    kind: HostObj(payload:),
    proto:,
    props: prop_map.new(),
    elements: NoElements,
    extensible:,
  )
}

/// a new ArrayBuffer holding these bytes
pub fn array_buffer(
  ctx: Context(host),
  bytes: BitArray,
) -> #(JsVal, Context(host)) {
  let st = ctx.agent
  let #(h, st) =
    realm_ops.alloc_array_buffer(st, Bytes(bytes:, max_byte_length: None))
  #(mk_object(h), Context(..ctx, agent: st))
}

/// the bytes an ArrayBuffer, typed array or DataView covers right now
///
/// none for any other value, and for a detached or out of bounds one
pub fn bytes(ctx: Context(host), val: JsVal) -> Option(BitArray) {
  let st = ctx.agent
  use h <- option.then(rt_val.handle_of(val))
  case rt_store.cell_get(st, h) {
    SObject(kind: ArrayBufferObj(..), ..) -> rt_buffer.bytes(st, h)
    SObject(kind: TypedArrayObj(buffer:, elem_kind:, byte_offset:, length:), ..) -> {
      use view <- option.then(rt_buffer.live_view(
        st,
        rt_buffer.View(buffer:, elem_kind:, byte_offset:, length:),
      ))
      let size =
        rt_buffer.view_len(view) * typed_array_bytes.elem_size(elem_kind)
      rt_buffer.read_region(st, buffer, byte_offset, size)
    }
    SObject(kind: DataViewObj(buffer:, byte_offset:, byte_length:), ..) -> {
      use storage <- option.then(rt_buffer.storage(st, buffer))
      let size =
        option.unwrap(
          byte_length,
          rt_buffer.storage_byte_size(storage) - byte_offset,
        )
      rt_buffer.storage_read_region(storage, byte_offset, size)
    }
    _ -> None
  }
}

/// a deep copy of an object as structuredClone makes it, if that is plain data
/// all the way down: objects, arrays, maps, sets, dates, buffers and typed arrays.
/// None if anything else is in it, or one of the keys of `apart`, a WeakMap
pub fn clone_data(
  ctx: Context(host),
  val: JsVal,
  apart apart: JsVal,
) -> Option(#(JsVal, Context(host))) {
  use h <- option.then(rt_val.handle_of(apart))
  case rt_store.cell_get(ctx.agent, h) {
    SObject(kind: WeakMapObj(entries:), ..) ->
      case clone_plain(ctx.agent, val, entries) {
        Cloned(copy, agent) -> Some(#(copy, Context(..ctx, agent:)))
        NotPlain -> None
      }
    _ -> None
  }
}

type Cloned {
  Cloned(copy: JsVal, agent: Agent)
  NotPlain
}

@external(erlang, "arc_rt_cloning_ffi", "clone")
fn clone_plain(st: Agent, val: JsVal, apart: Dict(JsVal, JsVal)) -> Cloned

/// how typed arrays go into v8's format, which leaves them to the embedder
pub type HostViews {
  /// nothing in there may be one
  NoViews
  /// node's numbers for their kinds, with `before` ahead of each. `buffer` is the
  /// prototype of node's Buffer, which has a number of its own
  NumberedViews(before: BitArray, buffer: JsVal)
}

pub type V8Bytes {
  /// `objects` are those that later bytes can name by number
  V8Bytes(bytes: BitArray, objects: List(JsVal))
}

/// v8's format for a value that is plain data all the way down, as v8.serialize has it.
/// `offset` bytes come before these. None if anything else is in it, such as an object
/// that inherits from one of `apart`
pub fn to_v8_bytes(
  ctx: Context(host),
  val: JsVal,
  offset offset: Int,
  views views: HostViews,
  apart apart: List(JsVal),
) -> Option(V8Bytes) {
  let apart =
    list.filter_map(apart, fn(v) { option.to_result(rt_val.handle_of(v), Nil) })
  case write_v8(ctx.agent, val, offset, numbered(views), apart) {
    Written(bytes, objects) -> Some(V8Bytes(bytes, objects))
    NotWritten -> None
  }
}

pub type FromV8 {
  /// `left` bytes come after the value, and `objects` are those that they can name
  FromV8(value: JsVal, left: Int, objects: List(JsVal))
}

/// the value at `offset` of the bytes that a typed array covers. None if it is more than
/// plain data, or the bytes aren't well formed
pub fn from_v8_bytes(
  ctx: Context(host),
  source: JsVal,
  offset offset: Int,
  views views: HostViews,
) -> Option(#(FromV8, Context(host))) {
  use handle <- option.then(rt_val.handle_of(source))
  use bytes <- option.then(bytes(ctx, source))
  case read_v8(ctx.agent, bytes, offset, handle, numbered(views)) {
    Read(value, left, objects, agent) ->
      Some(#(FromV8(value, left, objects), Context(..ctx, agent:)))
    NotRead -> None
  }
}

fn numbered(views: HostViews) -> Option(#(BitArray, Handle)) {
  case views {
    NoViews -> None
    NumberedViews(before:, buffer:) -> {
      use buffer <- option.map(rt_val.handle_of(buffer))
      #(before, buffer)
    }
  }
}

type Written {
  Written(bytes: BitArray, objects: List(JsVal))
  NotWritten
}

@external(erlang, "arc_rt_v8_format_ffi", "write")
fn write_v8(
  st: Agent,
  val: JsVal,
  offset: Int,
  views: Option(#(BitArray, Handle)),
  apart: List(Handle),
) -> Written

type Read {
  Read(value: JsVal, left: Int, objects: List(JsVal), agent: Agent)
  NotRead
}

@external(erlang, "arc_rt_v8_format_ffi", "read")
fn read_v8(
  st: Agent,
  bytes: BitArray,
  offset: Int,
  source: Handle,
  views: Option(#(BitArray, Handle)),
) -> Read

/// an opaque embedder object; the gc traces handles inside value
pub fn alloc_host_object(
  ctx: Context(host),
  value: host,
  prototype: Option(Handle),
) -> #(JsVal, Context(host)) {
  let #(h, st) =
    rt_store.cell_new(
      ctx.agent,
      host_cell(tag(ctx.brand, value), prototype, extensible: integrity.True),
    )
  #(mk_object(h), Context(..ctx, agent: st))
}

/// The first part of the cell of an opaque object, which js can only hand around:
/// it has no properties and no prototype, and whatever would change it throws. The
/// embedder makes and reads these cells itself, in the heap of the agent, as a tuple
/// of this, `None`, and then any values. The gc follows those but for what is in
/// `Untraced`. A tree array may be there only as the last value
pub type Opaque(a)

/// `what` is for the embedder to know such an object by, and the gc leaves it alone.
/// The objects share it, so have only one for all that are alike
@external(erlang, "arc_rt_shapes_ffi", "opaque_head")
pub fn opaque_head(what: a) -> Opaque(a)

/// A part of a host object's value that the gc leaves alone. It must hold no js
/// values. It's for what would take long to go through, above all functions that
/// hold other functions
pub type Untraced(a) {
  Untraced(value: a)
}

/// none if not a host object or written under another brand
pub fn read_host(ctx: Context(host), val: JsVal) -> Option(host) {
  use h <- option.then(rt_val.handle_of(val))
  case rt_store.cell_get(ctx.agent, h) {
    SObject(kind: HostObj(payload:), ..) -> untag(ctx.brand, payload)
    _ -> None
  }
}

/// gives a host object of this brand another value
pub fn write_host(
  ctx: Context(host),
  val: JsVal,
  value: host,
) -> Context(host) {
  let assert KHandle(h) = classify(val) as "write_host: not a host object"
  let agent = {
    use cell <- rt_store.cell_update(ctx.agent, h)
    let assert SObject(kind: HostObj(payload:), ..) = cell
      as "write_host: not a host object"
    let assert Some(_) = untag(ctx.brand, payload)
      as "write_host: another brand's object"
    SObject(..cell, kind: HostObj(payload: tag(ctx.brand, value)))
  }
  Context(..ctx, agent:)
}

/// mint a rooted native function without installing it
///
/// host functions are never freed, nor is anything their closures hold, so
/// make them once at startup. Making one per request or message leaks
pub fn function(
  ctx: Context(host),
  name: String,
  arity: Int,
  impl: HostFn(host),
) -> #(JsVal, Context(host)) {
  let #(id, st) = register(ctx.agent, ctx.brand, impl)
  let #(h, st) =
    common.alloc_rooted_native_fn(
      st,
      st.realm.function.prototype,
      types.HostFn(id),
      name,
      arity,
    )
  #(mk_object(h), Context(..ctx, agent: st))
}

pub fn define_fn(
  ctx: Context(host),
  name: String,
  arity: Int,
  impl: HostFn(host),
) -> Context(host) {
  let #(f, ctx) = function(ctx, name, arity, impl)
  define_global(ctx, name, f)
}

/// writable, configurable and non-enumerable, like builtin globals
pub fn define_global(
  ctx: Context(host),
  name: String,
  val: JsVal,
) -> Context(host) {
  let st = ctx.agent
  let #(_created, st) =
    rt_obj.define_own_data(
      st,
      st.realm.global_object,
      key.canonical(name),
      val,
      writable: True,
      enumerable: False,
      configurable: True,
    )
  Context(..ctx, agent: st)
}

pub fn define_namespace(
  ctx: Context(host),
  name: String,
  methods: List(HostMethod(host)),
) -> Context(host) {
  let st = ctx.agent
  let #(props, st) = alloc_host_methods(st, ctx.brand, methods)
  let #(ns, st) =
    common.init_namespace(st, st.realm.object.prototype, name, props)
  define_global(Context(..ctx, agent: st), name, mk_object(ns))
}

/// constructible and extendable; the instance gets new_target's prototype
///
/// like every host function it is never freed, so make it once at startup
pub fn class(
  ctx: Context(host),
  name: String,
  arity: Int,
  constructor: HostFn(host),
  methods: List(HostMethod(host)),
  statics: List(HostMethod(host)),
) -> #(JsVal, Context(host)) {
  let st = ctx.agent
  let realm = st.realm
  let #(proto_props, st) = alloc_host_methods(st, ctx.brand, methods)
  let #(static_props, st) = alloc_host_methods(st, ctx.brand, statics)
  let #(id, st) = register(st, ctx.brand, constructor)
  let #(pair, st) =
    common.init_type(
      st,
      realm.object.prototype,
      realm.function.prototype,
      proto_props,
      fn(_proto) { types.HostFn(id) },
      name,
      arity,
      static_props,
    )
  #(mk_object(pair.constructor), Context(..ctx, agent: st))
}

/// puts functions in the place of those that `function` made, in the order that
/// it made them in, from the one at `from`. An engine from a snapshot has none
/// until then, since a snapshot can't hold an embedder's code
pub fn replace_functions(
  ctx: Context(host),
  from from: Int,
  with impls: List(HostFn(host)),
) -> Context(host) {
  let st = {
    use st, impl, index <- list.index_fold(impls, ctx.agent)
    with_function(st, from + index, entry(ctx.brand, impl))
  }
  Context(..ctx, agent: st)
}

/// how many functions `function` has made
pub fn function_count(ctx: Context(host)) -> Int {
  dict.size(ctx.agent.store.meta.host_fns)
}

fn entry(brand: Brand(host), impl: HostFn(host)) -> types.HostFnEntry {
  use st, args, this, new_target <- HostFnEntry
  let #(result, Context(agent: st, ..)) =
    impl(Context(agent: st, new_target:, brand:), args, this)
  #(result, st)
}

// the only writer of host_fns
fn with_function(st: Agent, id: Int, entry: types.HostFnEntry) -> Agent {
  let store = st.store
  let host_fns = dict.insert(store.meta.host_fns, id, entry)
  // none of them goes, so a gc needn't look into each again
  let host = rt_gc.push_refs(entry, store.roots.host)
  let store =
    types.Store(
      ..store,
      roots: types.Roots(..store.roots, host:),
      meta: types.StoreMeta(..store.meta, host_fns:),
    )
  types.Agent(..st, store:)
}

// ids are dense in registration order
fn register(
  st: Agent,
  brand: Brand(host),
  impl: HostFn(host),
) -> #(Int, Agent) {
  let id = dict.size(st.store.meta.host_fns)
  #(id, with_function(st, id, entry(brand, impl)))
}

fn alloc_host_methods(
  st: Agent,
  brand: Brand(host),
  specs: List(HostMethod(host)),
) -> #(List(#(String, Property)), Agent) {
  let #(props, st) =
    list.fold(specs, #([], st), fn(acc, spec) {
      let #(props, st) = acc
      let HostMethod(name:, arity:, call: impl) = spec
      let #(id, st) = register(st, brand, impl)
      let #(h, st) =
        common.alloc_rooted_native_fn(
          st,
          st.realm.function.prototype,
          types.HostFn(id),
          name,
          arity,
        )
      let #(prop, st) = rt_store.builtin_property(st, mk_object(h))
      #([#(name, prop), ..props], st)
    })
  #(list.reverse(props), st)
}

fn not_an_integer(
  ctx: Context(host),
  name: String,
  received: String,
) -> #(Result(JsVal, JsVal), Context(host)) {
  range_error(
    ctx,
    "The value of \""
      <> name
      <> "\" is out of range. It must be an integer. Received "
      <> received,
  )
}

fn invalid_arg_type(
  ctx: Context(host),
  name: String,
  expected: String,
  received: JsVal,
) -> #(Result(JsVal, JsVal), Context(host)) {
  let actual = rt_val.type_of(ctx.agent, received)
  type_error(
    ctx,
    "The \""
      <> name
      <> "\" argument must be of type "
      <> expected
      <> ". Received type "
      <> actual,
  )
}
