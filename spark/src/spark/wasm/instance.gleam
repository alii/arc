//// what WebAssembly code works with in the heap: memories, tables, globals, tags
//// and the instances themselves. Each is a host object, which `webassembly.js`
//// puts inside the object that programs see
////
//// Running code has copies of all that it can change. `enter` makes them, and
//// `leave` puts them back before anything else can look

import arc/host.{type Context, type Untraced, Context, Untraced}
import arc/internal/tree_array.{type TreeArray}
import arc/internal/tuple_array.{type TupleArray}
import arc/rt/buffer as rt_buffer
import arc/rt/builtins/realm_ops
import arc/rt/call.{NormalCompletion, ThrowCompletion} as rt_call
import arc/rt/lang
import arc/rt/types.{
  type BufferBlock, type Handle, type JsNum, type JsVal, ArrayBufferObj, Bytes,
  Chunked, Detached, JFloat, LocalBlock, Shared, mk_bigint, mk_bool,
  mk_int, mk_null, mk_number, mk_object, mk_string, mk_undefined,
}
import arc/rt/val as rt_val
import gleam/bit_array
import gleam/bool
import gleam/dict.{type Dict}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/set.{type Set}
import spark/wasm/code.{type Value}
import spark/wasm/lower
import spark/wasm/module.{
  type FuncType, type GlobalType, type Limits, type Module, type TableType,
  type ValueType,
}

pub type Item {
  ModuleItem(compiled: Untraced(Compiled))
  MemoryItem(buffer: JsVal, limits: Limits)
  TableItem(type_: TableType, entries: TreeArray(Value))
  GlobalItem(type_: GlobalType, value: Value)
  TagItem(type_: FuncType)
  FunctionItem(reference: Reference)
  ExceptionItem(Exception)
  InstanceItem(Instance)
  /// calls that wait for a promise, and the values that they hold
  StackItem(
    frames: Untraced(Frames),
    held: List(Value),
    /// of the function that gave the promise, and the one that js called
    awaited: FuncType,
    type_: FuncType,
    instance: JsVal,
  )
  HooksItem(Hooks)
}

/// the js functions that make and know the objects that programs see
pub type Hooks {
  Hooks(
    /// for a FunctionItem, its name and how many parameters it has
    function: JsVal,
    /// gives the FunctionItem of a js function, if it has one
    item_of: JsVal,
    /// for an ExceptionItem
    exception: JsVal,
    /// gives the ExceptionItem of what js threw, if it has one, or true if no code can
    /// catch it
    exception_of: JsVal,
    /// for the name of a trap
    error: JsVal,
    /// the tag of everything else that js throws
    js_tag: JsVal,
  )
}

pub type Compiled {
  Compiled(module: Module, bytes: BitArray, declared: Set(Int))
}

/// something thrown, and what js sees of it if it came from there
pub type Exception {
  Exception(
    tag: JsVal,
    type_: FuncType,
    values: List(Value),
    thrown: Option(JsVal),
  )
}

/// a function of an instance
pub type Reference {
  Reference(type_: FuncType, instance: JsVal, index: Int)
}

pub type Function {
  JsFunction(function: JsVal, type_: FuncType, is_suspending: Bool)
  WasmFunction(reference: Reference)
}

pub type Instance {
  Instance(
    compiled: Untraced(Compiled),
    hooks: Hooks,
    /// those that are imported
    functions: TupleArray(Function),
    memory: Option(JsVal),
    tables: List(JsVal),
    /// by index, the globals that others can see too
    shared: List(#(Int, JsVal)),
    tags: TupleArray(JsVal),
    /// the js functions made so far
    made: Dict(Int, JsVal),
    own: Own,
  )
}

/// what only the instance's own code changes
pub type Own {
  Own(
    codes: Untraced(TupleArray(Code)),
    globals: TupleArray(Value),
    dropped: List(Dropped),
  )
}

pub type Dropped {
  DroppedData(Int)
  DroppedElements(Int)
}

/// a function as Erlang functions, or why there are none yet
pub type Code {
  NotMade
  Imported
}

pub type Frames

/// what a memory is while code runs, see spark_wasm_memory_ffi
pub type Blocks =
  TreeArray(BufferBlock)

/// the state of running code in `spark_wasm.hrl`
pub type State

pub type Parts {
  Parts(
    blocks: Blocks,
    is_written: Bool,
    size: Int,
    globals: TupleArray(Value),
    tables: TupleArray(TreeArray(Value)),
    codes: TupleArray(Code),
    dropped: List(Dropped),
    entered: Entered,
    context: Context(Item),
  )
}

/// which instance runs, and what it had when that began
pub type Entered {
  Entered(
    at: JsVal,
    instance: Instance,
    tables: TupleArray(TreeArray(Value)),
    can_suspend: Bool,
  )
}

@external(erlang, "spark_wasm_ffi", "state")
fn state(parts: Parts) -> State

/// with the memory's blocks as arc has them again
@external(erlang, "spark_wasm_ffi", "parts")
fn parts(state: State) -> Parts

@external(erlang, "erts_debug", "same")
fn is_same(a: a, b: a) -> Bool

@external(erlang, "arc_rt_buffer_ffi", "split")
fn split(bytes: BitArray) -> Blocks

pub fn read(ctx: Context(Item), item: JsVal) -> Item {
  let assert Some(item) = host.read_host(ctx, item) as "not part of WebAssembly"
  item
}

pub fn instance(ctx: Context(Item), at: JsVal) -> Instance {
  let assert InstanceItem(instance) = read(ctx, at) as "not an instance"
  instance
}

pub fn enter(
  ctx: Context(Item),
  at: JsVal,
  can_suspend can_suspend: Bool,
) -> State {
  let instance = instance(ctx, at)
  let Own(codes:, globals:, dropped:) = instance.own
  let #(blocks, size, ctx) = case instance.memory {
    Some(memory) -> memory_blocks(ctx, memory)
    None -> #(tree_array.new(), 0, ctx)
  }
  let globals =
    list.fold(instance.shared, globals, fn(globals, shared) {
      let assert GlobalItem(value:, ..) = read(ctx, shared.1)
      tuple_array.set_unchecked(shared.0, value, globals)
    })
  let tables =
    list.map(instance.tables, entries(ctx, _)) |> tuple_array.from_list
  state(Parts(
    blocks:,
    is_written: False,
    size:,
    globals:,
    tables:,
    codes: codes.value,
    dropped:,
    entered: Entered(at:, instance:, tables:, can_suspend:),
    context: ctx,
  ))
}

/// what others see is as the code left it from here on
pub fn leave(state: State) -> Context(Item) {
  let Parts(
    blocks:,
    is_written:,
    size:,
    globals:,
    tables:,
    codes:,
    dropped:,
    entered:,
    context: ctx,
  ) = parts(state)
  let ctx = case is_written, entered.instance.memory {
    True, Some(memory) -> with_blocks(ctx, memory, blocks, size)
    _, _ -> ctx
  }
  let ctx =
    list.index_fold(entered.instance.tables, ctx, fn(ctx, table, index) {
      let entries = tuple_array.get_unchecked(index, tables)
      let before = tuple_array.get_unchecked(index, entered.tables)
      case is_same(entries, before) {
        True -> ctx
        False -> with_entries(ctx, table, entries)
      }
    })
  let ctx =
    list.fold(entered.instance.shared, ctx, fn(ctx, shared) {
      let assert GlobalItem(type_:, value:) = read(ctx, shared.1)
      let now = tuple_array.get_unchecked(shared.0, globals)
      case is_same(now, value) {
        True -> ctx
        False -> host.write_host(ctx, shared.1, GlobalItem(type_:, value: now))
      }
    })
  let own = entered.instance.own
  let is_as_before =
    is_same(codes, own.codes.value)
    && is_same(globals, own.globals)
    && is_same(dropped, own.dropped)
  case is_as_before {
    True -> ctx
    False -> {
      let own = Own(codes: Untraced(codes), globals:, dropped:)
      // a function of it may have been made for js in between
      let instance = Instance(..instance(ctx, entered.at), own:)
      host.write_host(ctx, entered.at, InstanceItem(instance))
    }
  }
}

fn entries(ctx: Context(Item), table: JsVal) -> TreeArray(Value) {
  let assert TableItem(entries:, ..) = read(ctx, table)
  entries
}

pub fn with_entries(
  ctx: Context(Item),
  table: JsVal,
  entries: TreeArray(Value),
) -> Context(Item) {
  let assert TableItem(type_:, ..) = read(ctx, table)
  host.write_host(ctx, table, TableItem(type_:, entries:))
}

/// with this many entries, which are all that value
pub fn new_table(
  ctx: Context(Item),
  type_: TableType,
  size: Int,
  value: Value,
) -> #(JsVal, Context(Item)) {
  let assert Ok(entries) = grown(tree_array.new(), size, value, size)
  host.alloc_host_object(ctx, TableItem(type_:, entries:), None)
}

/// with so many more entries, unless that's more than `most`
@external(erlang, "spark_wasm_ffi", "grown_table")
pub fn grown(
  entries: TreeArray(Value),
  by: Int,
  value: Value,
  most: Int,
) -> Result(TreeArray(Value), Nil)

// --- memory

pub fn memory_size(ctx: Context(Item), memory: JsVal) -> Int {
  rt_buffer.live_byte_size(ctx.agent, buffer_of(ctx, memory))
}

fn buffer_of(ctx: Context(Item), memory: JsVal) -> Handle {
  let assert MemoryItem(buffer:, ..) = read(ctx, memory)
  let assert Some(buffer) = rt_val.handle_of(buffer)
  buffer
}

fn memory_blocks(
  ctx: Context(Item),
  memory: JsVal,
) -> #(Blocks, Int, Context(Item)) {
  let buffer = buffer_of(ctx, memory)
  let assert Some(storage) = rt_buffer.storage(ctx.agent, buffer)
  let held = case storage {
    Shared(block: LocalBlock(held:), ..) -> held
    _ -> storage
  }
  case held {
    Chunked(pieces:, byte_length:, ..) -> #(pieces, byte_length, ctx)
    Bytes(bytes: <<>>, ..) | Detached(..) -> #(tree_array.new(), 0, ctx)
    Bytes(bytes:, ..) -> {
      let blocks = split(bytes)
      let size = bit_array.byte_size(bytes)
      #(blocks, size, with_blocks(ctx, memory, blocks, size))
    }
    _ -> panic as "the memory is another thread's too"
  }
}

fn with_blocks(
  ctx: Context(Item),
  memory: JsVal,
  blocks: Blocks,
  size: Int,
) -> Context(Item) {
  let buffer = buffer_of(ctx, memory)
  let assert Some(storage) = rt_buffer.storage(ctx.agent, buffer)
  let held = storage_of(blocks, size, _)
  let storage = case storage {
    Shared(max_byte_length:, ..) ->
      Shared(block: LocalBlock(held: held(max_byte_length)), max_byte_length:)
    _ -> held(rt_buffer.storage_max_byte_length(storage))
  }
  Context(..ctx, agent: rt_buffer.set_storage(ctx.agent, buffer, storage))
}

/// Makes the memory this many pages longer, in a new ArrayBuffer unless it's one
/// that can be resized. Gives how many there were
pub fn grow_memory(
  ctx: Context(Item),
  memory: JsVal,
  by: Int,
) -> #(Option(Int), Context(Item)) {
  let assert MemoryItem(limits:, ..) = read(ctx, memory)
  let #(blocks, size, ctx) = memory_blocks(ctx, memory)
  let before = size / page
  let most = int.min(option.unwrap(limits.max, most_pages), most_pages)
  use <- bool.guard(before + by > most, #(None, ctx))
  let blocks = with_zeros(blocks, by * page)
  let size = size + by * page
  let buffer = buffer_of(ctx, memory)
  let assert Some(storage) = rt_buffer.storage(ctx.agent, buffer)
  let ctx = case rt_buffer.storage_max_byte_length(storage), storage {
    Some(_), _ -> with_blocks(ctx, memory, blocks, size)
    None, Shared(..) -> {
      let held = Chunked(pieces: blocks, byte_length: size, max_byte_length: None)
      let storage = Shared(block: LocalBlock(held:), max_byte_length: None)
      with_new_buffer(ctx, memory, storage)
    }
    None, _ ->
      with_new_buffer(ctx, memory, storage_of(blocks, size, None))
  }
  #(Some(before), ctx)
}

pub const page = 65_536

pub const most_pages = 65_536

fn storage_of(
  blocks: Blocks,
  size: Int,
  max_byte_length: Option(Int),
) -> types.BufferStorage {
  case size {
    0 -> Bytes(bytes: <<>>, max_byte_length:)
    _ -> Chunked(pieces: blocks, byte_length: size, max_byte_length:)
  }
}

/// the buffer there was is detached, unless other threads can have it too
fn with_new_buffer(
  ctx: Context(Item),
  memory: JsVal,
  storage: types.BufferStorage,
) -> Context(Item) {
  let assert MemoryItem(limits:, ..) = read(ctx, memory)
  let old = buffer_of(ctx, memory)
  let agent = case storage {
    Shared(..) -> ctx.agent
    _ ->
      rt_buffer.set_storage(ctx.agent, old, Detached(max_byte_length: None))
  }
  let #(buffer, ctx) = new_buffer(Context(..ctx, agent:), storage)
  host.write_host(ctx, memory, MemoryItem(buffer:, limits:))
}

fn new_buffer(
  ctx: Context(Item),
  storage: types.BufferStorage,
) -> #(JsVal, Context(Item)) {
  let st = ctx.agent
  let prototype = case storage {
    Shared(..) -> st.realm.shared_array_buffer.prototype
    _ -> st.realm.array_buffer.prototype
  }
  let #(handle, agent) =
    realm_ops.alloc_object(st, ArrayBufferObj(storage:), prototype)
  #(mk_object(handle), Context(..ctx, agent:))
}

pub fn new_memory(
  ctx: Context(Item),
  limits: Limits,
) -> #(JsVal, Context(Item)) {
  let size = limits.min * page
  let storage = case limits.is_shared {
    False -> storage_of(zeros(size), size, None)
    True -> {
      let max_byte_length = None
      let held = storage_of(zeros(size), size, max_byte_length)
      Shared(block: LocalBlock(held:), max_byte_length:)
    }
  }
  let #(buffer, ctx) = new_buffer(ctx, storage)
  host.alloc_host_object(ctx, MemoryItem(buffer:, limits:), None)
}

/// the same bytes in an ArrayBuffer that can, or can't, be resized
pub fn with_resizable(
  ctx: Context(Item),
  memory: JsVal,
  is_resizable: Bool,
) -> Context(Item) {
  let assert MemoryItem(limits:, ..) = read(ctx, memory)
  let #(blocks, size, ctx) = memory_blocks(ctx, memory)
  let max = case is_resizable {
    True -> option.map(limits.max, fn(max) { max * page })
    False -> None
  }
  with_new_buffer(ctx, memory, storage_of(blocks, size, max))
}

@external(erlang, "arc_rt_buffer_ffi", "zeros")
fn zeros(size: Int) -> Blocks

@external(erlang, "spark_wasm_memory_ffi", "with_zeros")
fn with_zeros(blocks: Blocks, size: Int) -> Blocks

/// called by name from spark_wasm_ffi, like all of those below that have a state
/// or Entered
pub fn grow_running(state: State, by: Int) -> #(Value, State) {
  let entered = parts(state).entered
  let assert Some(memory) = entered.instance.memory
  let #(before, ctx) = grow_memory(leave(state), memory, by)
  let value = case before, read(ctx, memory) {
    Some(before), _ -> integer(before)
    None, MemoryItem(limits: module.Limits(is_64: True, ..), ..) -> integer(-1)
    None, _ -> integer(0xffffffff)
  }
  #(value, enter(ctx, entered.at, can_suspend: entered.can_suspend))
}

// --- what the running code asks about its instance

pub fn module(entered: Entered) -> Module {
  entered.instance.compiled.value.module
}

/// what `spark_wasm_code_ffi` makes a function of
pub fn function_code(entered: Entered, index: Int) -> code.Function {
  let Compiled(module:, declared:, ..) = entered.instance.compiled.value
  let imported = tuple_array.size(entered.instance.functions)
  // it was fine when the module was made
  let assert Ok(function) = lower.function(module, declared, index - imported)
  function
}

pub fn data(entered: Entered, index: Int) -> BitArray {
  tuple_array.get_unchecked(index, module(entered).data).bytes
}

pub type ElementValues {
  Functions(indices: List(Int))
  Expressions(List(code.Expression))
}

pub fn elements(entered: Entered, index: Int) -> ElementValues {
  let module = module(entered)
  let segment = tuple_array.get_unchecked(index, module.elements)
  case segment.items {
    module.Functions(indices) -> Functions(indices:)
    module.Expressions(codes) ->
      Expressions(list.map(codes, constant(module, _, segment.type_)))
  }
}

pub fn constant(
  module: Module,
  code: module.Code,
  type_: ValueType,
) -> code.Expression {
  let globals = tuple_array.size(module.globals)
  let assert Ok(value) = lower.constant(module, code, type_, globals)
  value
}

pub fn reference(entered: Entered, index: Int) -> Reference {
  reference_in(entered.instance, entered.at, index)
}

pub fn reference_in(instance: Instance, at: JsVal, index: Int) -> Reference {
  case tuple_array.get(index, instance.functions) {
    Some(WasmFunction(reference:)) -> reference
    Some(JsFunction(..)) | None -> {
      let functions = instance.compiled.value.module.functions
      let type_ = tuple_array.get_unchecked(index, functions)
      Reference(type_:, instance: at, index:)
    }
  }
}

pub fn imported(entered: Entered, index: Int) -> Function {
  tuple_array.get_unchecked(index, entered.instance.functions)
}

pub fn tag(entered: Entered, index: Int) -> JsVal {
  tuple_array.get_unchecked(index, entered.instance.tags)
}

pub fn exception(
  entered: Entered,
  index: Int,
  values: List(Value),
) -> Exception {
  let type_ = tuple_array.get_unchecked(index, module(entered).tags)
  Exception(tag: tag(entered, index), type_:, values:, thrown: None)
}

fn table_type(ctx: Context(Item), entered: Entered, index: Int) -> TableType {
  let assert Ok(table) = list.first(list.drop(entered.instance.tables, index))
  let assert TableItem(type_:, ..) = read(ctx, table)
  type_
}

pub fn most_entries(ctx: Context(Item), entered: Entered, index: Int) -> Int {
  option.unwrap(table_type(ctx, entered, index).limits.max, 0xffffffff)
}

pub fn no_room_in_table(
  ctx: Context(Item),
  entered: Entered,
  index: Int,
) -> Value {
  case table_type(ctx, entered, index).limits.is_64 {
    True -> integer(-1)
    False -> integer(0xffffffff)
  }
}

/// another instance's code goes on
pub fn switch(state: State, at: JsVal) -> State {
  let can_suspend = parts(state).entered.can_suspend
  enter(leave(state), at, can_suspend:)
}

// --- calling js

pub fn call_js(
  state: State,
  function: JsVal,
  type_: FuncType,
  arguments: List(Value),
) -> #(Result(List(Value), Exception), State) {
  let entered = parts(state).entered
  let hooks = entered.instance.hooks
  let #(result, ctx) =
    called(leave(state), hooks, function, type_, arguments)
  let #(result, ctx) = case result {
    Ok(result) -> results_to_wasm(ctx, hooks, type_, result)
    Error(thrown) -> #(Error(thrown), ctx)
  }
  let #(result, ctx) = or_exception(ctx, hooks, result)
  #(result, enter(ctx, entered.at, can_suspend: entered.can_suspend))
}

fn called(
  ctx: Context(Item),
  hooks: Hooks,
  function: JsVal,
  type_: FuncType,
  arguments: List(Value),
) -> #(Result(JsVal, JsVal), Context(Item)) {
  use <- bool.lazy_guard(!crosses(type_), fn() { incompatible(ctx) })
  let #(arguments, ctx) = all_to_js(ctx, hooks, type_.params, arguments)
  host.call(ctx, function, mk_undefined(), arguments)
}

fn or_exception(
  ctx: Context(Item),
  hooks: Hooks,
  result: Result(a, JsVal),
) -> #(Result(a, Exception), Context(Item)) {
  case result {
    Ok(value) -> #(Ok(value), ctx)
    Error(thrown) -> {
      let #(exception, ctx) = caught(ctx, hooks, thrown)
      #(Error(exception), ctx)
    }
  }
}

pub type Suspending {
  /// it gave no promise
  Ready(List(Value))
  Failed(Exception)
  Waiting(promise: JsVal)
  CannotWait
}

pub fn call_suspending(
  state: State,
  function: JsVal,
  type_: FuncType,
  arguments: List(Value),
) -> #(Suspending, State) {
  let entered = parts(state).entered
  let hooks = entered.instance.hooks
  use <- bool.guard(!entered.can_suspend, #(CannotWait, state))
  let #(result, ctx) =
    called(leave(state), hooks, function, type_, arguments)
  let #(answer, ctx) = case result {
    Ok(result) ->
      case rt_val.handle_of(result) {
        // a promise, or another object that may have a `then`
        Some(_) -> #(Waiting(result), ctx)
        None -> {
          let #(result, ctx) = results_to_wasm(ctx, hooks, type_, result)
          let #(result, ctx) = or_exception(ctx, hooks, result)
          case result {
            Ok(values) -> #(Ready(values), ctx)
            Error(exception) -> #(Failed(exception), ctx)
          }
        }
      }
    Error(thrown) -> {
      let #(exception, ctx) = caught(ctx, hooks, thrown)
      #(Failed(exception), ctx)
    }
  }
  #(answer, enter(ctx, entered.at, can_suspend: True))
}

/// what js threw, as the code sees it
pub fn caught(
  ctx: Context(Item),
  hooks: Hooks,
  thrown: JsVal,
) -> #(Exception, Context(Item)) {
  let #(item, ctx) = asked(ctx, hooks.exception_of, [thrown])
  case host.read_host(ctx, item) {
    Some(ExceptionItem(exception)) -> #(
      Exception(..exception, thrown: Some(thrown)),
      ctx,
    )
    _ -> {
      // nothing has the tag of what can't be caught
      let tag = case item == mk_bool(True) {
        True -> mk_undefined()
        False -> hooks.js_tag
      }
      let type_ = module.FuncType(params: [module.extern_ref], results: [])
      let values = [from_js(thrown)]
      #(Exception(tag:, type_:, values:, thrown: Some(thrown)), ctx)
    }
  }
}

/// what js sees thrown
pub fn to_throw(
  ctx: Context(Item),
  hooks: Hooks,
  exception: Exception,
) -> #(JsVal, Context(Item)) {
  case exception {
    Exception(thrown: Some(thrown), ..) -> #(thrown, ctx)
    Exception(tag:, values: [value], ..) if tag == hooks.js_tag -> #(
      as_js(value),
      ctx,
    )
    _ -> {
      let #(item, ctx) =
        host.alloc_host_object(ctx, ExceptionItem(exception), None)
      asked(ctx, hooks.exception, [item])
    }
  }
}

// the hooks don't throw
fn asked(
  ctx: Context(Item),
  hook: JsVal,
  arguments: List(JsVal),
) -> #(JsVal, Context(Item)) {
  let assert #(Ok(answer), ctx) =
    host.call(ctx, hook, mk_undefined(), arguments)
  #(answer, ctx)
}

pub fn error(
  ctx: Context(Item),
  hooks: Hooks,
  name: String,
) -> #(JsVal, Context(Item)) {
  asked(ctx, hooks.error, [mk_string(name)])
}

// --- values

@external(erlang, "spark_wasm_numbers_ffi", "integer")
fn integer(value: Int) -> Value

@external(erlang, "spark_wasm_numbers_ffi", "integer")
fn as_integer(value: Value) -> Int

@external(erlang, "spark_wasm_numbers_ffi", "integer")
fn from_js(value: JsVal) -> Value

@external(erlang, "spark_wasm_numbers_ffi", "integer")
fn as_js(value: Value) -> JsVal

@external(erlang, "spark_wasm_numbers_ffi", "integer")
fn from_reference(value: Reference) -> Value

@external(erlang, "spark_wasm_numbers_ffi", "integer")
fn as_reference(value: Value) -> Reference

@external(erlang, "spark_wasm_numbers_ffi", "null")
pub fn null() -> Value

@external(erlang, "spark_wasm_numbers_ffi", "from_js_number")
fn from_number(value: JsNum) -> Value

@external(erlang, "spark_wasm_numbers_ffi", "to_js_number")
fn as_number(value: Value) -> JsNum

@external(erlang, "spark_wasm_numbers_ffi", "round_f32")
fn round_f32(value: Value) -> Value

/// what a variable of this type starts with
pub fn default(type_: ValueType) -> Value {
  case type_ {
    module.I32 | module.I64 -> integer(0)
    module.F32 | module.F64 -> from_number(JFloat(0.0))
    module.Ref(..) -> null()
  }
}

/// whether js can call functions of this type, and be called as one
fn crosses(type_: FuncType) -> Bool {
  let is_exception = fn(type_) {
    case type_ {
      module.Ref(heap: module.AnyExn, ..) | module.Ref(heap: module.NoExn, ..) ->
        True
      _ -> False
    }
  }
  !list.any(type_.params, is_exception)
  && !list.any(type_.results, is_exception)
}

const is_incompatible = "type incompatibility when transforming from/to JS"

fn incompatible(
  ctx: Context(Item),
) -> #(Result(a, JsVal), Context(Item)) {
  let #(error, ctx) = host.type_error(ctx, is_incompatible)
  let assert Error(error) = error
  #(Error(error), ctx)
}

pub fn to_js(
  ctx: Context(Item),
  hooks: Hooks,
  type_: ValueType,
  value: Value,
) -> #(JsVal, Context(Item)) {
  case type_ {
    module.I32 -> #(mk_int(signed(as_integer(value))), ctx)
    module.I64 -> #(mk_bigint(as_integer(value)), ctx)
    module.F32 | module.F64 -> #(mk_number(as_number(value)), ctx)
    module.Ref(heap: module.AnyExtern, ..)
    | module.Ref(heap: module.NoExtern, ..) -> #(as_js(value), ctx)
    module.Ref(..) ->
      case value == null() {
        True -> #(mk_null(), ctx)
        False -> js_function(ctx, hooks, as_reference(value))
      }
  }
}

fn signed(value: Int) -> Int {
  case value >= 0x80000000 {
    True -> value - 0x100000000
    False -> value
  }
}

fn all_to_js(
  ctx: Context(Item),
  hooks: Hooks,
  types: List(ValueType),
  values: List(Value),
) -> #(List(JsVal), Context(Item)) {
  case types, values {
    [type_, ..types], [value, ..values] -> {
      let #(value, ctx) = to_js(ctx, hooks, type_, value)
      let #(values, ctx) = all_to_js(ctx, hooks, types, values)
      #([value, ..values], ctx)
    }
    _, _ -> #([], ctx)
  }
}

pub fn results_to_js(
  ctx: Context(Item),
  hooks: Hooks,
  type_: FuncType,
  values: List(Value),
) -> #(JsVal, Context(Item)) {
  case all_to_js(ctx, hooks, type_.results, values) {
    #([], ctx) -> #(mk_undefined(), ctx)
    #([value], ctx) -> #(value, ctx)
    #(values, ctx) -> host.array(ctx, values)
  }
}

/// the function that js sees, always the same one
pub fn js_function(
  ctx: Context(Item),
  hooks: Hooks,
  reference: Reference,
) -> #(JsVal, Context(Item)) {
  let Reference(type_:, instance: at, index:) = reference
  let made = instance(ctx, at).made
  case dict.get(made, index) {
    Ok(function) -> #(function, ctx)
    Error(Nil) -> {
      let #(item, ctx) =
        host.alloc_host_object(ctx, FunctionItem(reference), None)
      let name = mk_string(int.to_string(index))
      let arity = mk_int(list.length(type_.params))
      let #(function, ctx) = asked(ctx, hooks.function, [item, name, arity])
      let instance = instance(ctx, at)
      let made = dict.insert(instance.made, index, function)
      let item = InstanceItem(Instance(..instance, made:))
      #(function, host.write_host(ctx, at, item))
    }
  }
}

pub fn to_wasm(
  ctx: Context(Item),
  hooks: Hooks,
  type_: ValueType,
  value: JsVal,
) -> #(Result(Value, JsVal), Context(Item)) {
  use ctx <- running(ctx)
  converted(ctx, hooks, type_, value)
}

/// those that are missing are undefined, and more than there are types are let go
pub fn all_to_wasm(
  ctx: Context(Item),
  hooks: Hooks,
  types: List(ValueType),
  values: List(JsVal),
) -> #(Result(List(Value), JsVal), Context(Item)) {
  use ctx <- running(ctx)
  all_converted(ctx, hooks, types, values)
}

fn results_to_wasm(
  ctx: Context(Item),
  hooks: Hooks,
  type_: FuncType,
  result: JsVal,
) -> #(Result(List(Value), JsVal), Context(Item)) {
  case type_.results {
    [] -> #(Ok([]), ctx)
    [type_] -> {
      use ctx <- running(ctx)
      let #(value, ctx) = converted(ctx, hooks, type_, result)
      #([value], ctx)
    }
    types -> {
      use ctx <- running(ctx)
      let #(values, agent) = lang.spread_into_list(ctx.agent, [], result)
      case list.length(values) == list.length(types) {
        True -> all_converted(Context(..ctx, agent:), hooks, types, values)
        False ->
          rt_val.throw_type_error(agent, "multi-return length mismatch")
      }
    }
  }
}

/// gives what js throws in it
fn running(
  ctx: Context(Item),
  body: fn(Context(Item)) -> #(a, Context(Item)),
) -> #(Result(a, JsVal), Context(Item)) {
  let #(completion, agent) = {
    use agent <- rt_call.try_run(ctx.agent)
    let #(value, ctx) = body(Context(..ctx, agent:))
    #(value, ctx.agent)
  }
  let ctx = Context(..ctx, agent:)
  case completion {
    NormalCompletion(value) -> #(Ok(value), ctx)
    ThrowCompletion(thrown) -> #(Error(thrown), ctx)
  }
}

fn all_converted(
  ctx: Context(Item),
  hooks: Hooks,
  types: List(ValueType),
  values: List(JsVal),
) -> #(List(Value), Context(Item)) {
  case types {
    [] -> #([], ctx)
    [type_, ..types] -> {
      let #(value, values) = case values {
        [value, ..values] -> #(value, values)
        [] -> #(mk_undefined(), [])
      }
      let #(value, ctx) = converted(ctx, hooks, type_, value)
      let #(values, ctx) = all_converted(ctx, hooks, types, values)
      #([value, ..values], ctx)
    }
  }
}

fn converted(
  ctx: Context(Item),
  hooks: Hooks,
  type_: ValueType,
  value: JsVal,
) -> #(Value, Context(Item)) {
  case type_ {
    module.I32 -> {
      let #(number, agent) = rt_val.to_uint32(ctx.agent, value)
      #(integer(number), Context(..ctx, agent:))
    }
    module.I64 -> {
      let #(number, agent) = rt_val.to_bigint(ctx.agent, value)
      #(wrapped_64(number), Context(..ctx, agent:))
    }
    module.F32 -> {
      let #(number, agent) = rt_val.to_number(ctx.agent, value)
      #(round_f32(from_number(number)), Context(..ctx, agent:))
    }
    module.F64 -> {
      let #(number, agent) = rt_val.to_number(ctx.agent, value)
      #(from_number(number), Context(..ctx, agent:))
    }
    module.Ref(nullable:, heap:) ->
      case value == mk_null() {
        True if nullable -> #(null(), ctx)
        True -> cannot_cross(ctx)
        False -> referred(ctx, hooks, heap, value)
      }
  }
}

fn cannot_cross(ctx: Context(Item)) -> a {
  rt_val.throw_type_error(ctx.agent, is_incompatible)
}

fn referred(
  ctx: Context(Item),
  hooks: Hooks,
  heap: module.HeapType,
  value: JsVal,
) -> #(Value, Context(Item)) {
  case heap {
    module.AnyExtern -> #(from_js(value), ctx)
    module.AnyFunc | module.FuncOf(_) -> {
      let #(item, ctx) = asked(ctx, hooks.item_of, [value])
      case host.read_host(ctx, item), heap {
        Some(FunctionItem(reference)), module.FuncOf(type_)
          if reference.type_ != type_
        -> cannot_cross(ctx)
        Some(FunctionItem(reference)), _ -> #(from_reference(reference), ctx)
        _, _ -> cannot_cross(ctx)
      }
    }
    module.NoFunc | module.NoExtern | module.NoExn | module.AnyExn ->
      cannot_cross(ctx)
  }
}

@external(erlang, "spark_wasm_numbers_ffi", "wrapped_64")
fn wrapped_64(value: Int) -> Value

// --- calls from js

pub type Outcome {
  Done(state: State, values: List(Value))
  Thrown(state: State, exception: Exception)
  Trapped(state: State, name: String)
  Suspended(
    state: State,
    promise: JsVal,
    type_: FuncType,
    frames: Frames,
    held: List(Value),
  )
}

@external(erlang, "spark_wasm_ffi", "call")
fn run(index: Int, arguments: List(Value), state: State) -> Outcome

/// of any instance, whichever the state is for
@external(erlang, "spark_wasm_ffi", "run_reference")
pub fn run_reference(
  reference: Reference,
  arguments: List(Value),
  state: State,
) -> Outcome

@external(erlang, "spark_wasm_ffi", "resume")
fn resume_with(values: List(Value), frames: Frames, state: State) -> Outcome

@external(erlang, "spark_wasm_ffi", "resume_with_error")
fn resume_thrown(exception: Exception, frames: Frames, state: State) -> Outcome

pub type Called {
  Returned(JsVal)
  /// call `resume` with the item when the promise is settled
  WaitsFor(promise: JsVal, item: JsVal)
}

pub fn call(
  ctx: Context(Item),
  hooks: Hooks,
  reference: Reference,
  arguments: List(JsVal),
  can_suspend can_suspend: Bool,
) -> #(Result(Called, JsVal), Context(Item)) {
  let Reference(type_:, instance:, index:) = reference
  use <- bool.lazy_guard(!crosses(type_), fn() { incompatible(ctx) })
  case all_to_wasm(ctx, hooks, type_.params, arguments) {
    #(Error(thrown), ctx) -> #(Error(thrown), ctx)
    #(Ok(arguments), ctx) ->
      enter(ctx, instance, can_suspend:)
      |> run(index, arguments, _)
      |> outcome(hooks, type_)
  }
}

pub fn resume(
  ctx: Context(Item),
  hooks: Hooks,
  stack: JsVal,
  result: Result(JsVal, JsVal),
) -> #(Result(Called, JsVal), Context(Item)) {
  let assert StackItem(frames:, held: _, awaited:, type_:, instance: at) =
    read(ctx, stack)
  let #(values, ctx) = case result {
    Ok(result) -> results_to_wasm(ctx, hooks, awaited, result)
    Error(thrown) -> #(Error(thrown), ctx)
  }
  let #(values, ctx) = or_exception(ctx, hooks, values)
  let state = enter(ctx, at, can_suspend: True)
  case values {
    Ok(values) -> resume_with(values, frames.value, state)
    Error(exception) -> resume_thrown(exception, frames.value, state)
  }
  |> outcome(hooks, type_)
}

/// what js gets of a call
pub fn outcome(
  outcome: Outcome,
  hooks: Hooks,
  type_: FuncType,
) -> #(Result(Called, JsVal), Context(Item)) {
  let ctx = leave(outcome.state)
  case outcome {
    Done(values:, ..) -> {
      let #(result, ctx) = results_to_js(ctx, hooks, type_, values)
      #(Ok(Returned(result)), ctx)
    }
    Thrown(exception:, ..) -> {
      let #(thrown, ctx) = to_throw(ctx, hooks, exception)
      #(Error(thrown), ctx)
    }
    Trapped(name:, ..) -> {
      let #(thrown, ctx) = error(ctx, hooks, name)
      #(Error(thrown), ctx)
    }
    Suspended(promise:, type_: awaited, frames:, held:, state:) -> {
      let instance = parts(state).entered.at
      let frames = Untraced(frames)
      let #(item, ctx) =
        StackItem(frames:, held:, awaited:, type_:, instance:)
        |> host.alloc_host_object(ctx, _, None)
      #(Ok(WaitsFor(promise:, item:)), ctx)
    }
  }
}
