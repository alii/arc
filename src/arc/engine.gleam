import arc/compiler
import arc/compiler/compile_task
import arc/compiler/scope_builder
import arc/hints.{type Hints}
import arc/host
import arc/host_hooks
import arc/interp/entry
import arc/interp/safepoint
import arc/module
import arc/module/loader
import arc/parser
import arc/parser/ast
import arc/parser/packed_syntax
import arc/rt/async.{type Drain} as rt_async
import arc/rt/builtins as rt_builtins
import arc/rt/bytecode
import arc/rt/call.{type Completion, NormalCompletion, ThrowCompletion} as rt_call
import arc/rt/gc as rt_gc
import arc/rt/inspect as rt_inspect
import arc/rt/resting_code
import arc/rt/snapshot
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Handle, type JsVal, type Realm, type UnitOrigin, KHandle,
  UnitOrigin, mk_object,
}
import gleam/dict.{type Dict}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set.{type Set}
import gleam/string

pub opaque type Engine(host) {
  Engine(
    agent: Agent,
    brand: host.Brand(host),
    host_modules: Dict(String, module.HostModule),
  )
}

pub type EvalError(host) {
  ParseError(parser.ParseError)
  CompileError(compiler.CompileError)
  ModuleCompileError(module.CompileBundleError)
  ModuleError(error: module.ModuleError, engine: Engine(host))
}

pub type Outcome {
  Returned(value: JsVal)
  Threw(error: JsVal)
}

/// when a script's functions are compiled
pub type FunctionCompile {
  /// all of them when the script loads
  AtLoad
  /// each on its first call, except the ones the hints name, which compile
  /// when the script loads. Use it for a large script that runs little of
  /// its code. `learned_hints` gives you the hints
  OnFirstCall(except: Hints)
}

/// what `String(f)` gives for a script's functions
pub type FunctionText {
  /// their text, as the spec has it, for which the engine keeps the script's
  TextShown
  /// what it gives for builtins, `function f() { [native code] }`
  TextHidden
}

/// one script this engine has evaluated
pub opaque type Script {
  Script(unit_id: Int, fingerprint: #(Int, Int), compiled_at_load: Set(Int))
}

pub opaque type Namespace {
  Namespace(handle: Handle)
}

pub type EvaluatedModule {
  ModuleReturned(value: JsVal, namespace: Namespace)
  ModuleThrew(error: JsVal)
}

/// An engine keeps script text and long strings as off-heap binaries. Once a
/// BEAM process holds more of those than its `min_bin_vheap_size`, every other
/// collection it does is a full one. Raise it with `erlang:process_flag` in
/// the process that runs the engine.
///
/// While it runs code, an engine raises its process's `min_heap_size` to
/// about 370KB, and puts it back after. Then it also collects the process's
/// garbage if there is much, no message waits and it last did so some time ago,
/// since a process that waits keeps its heap as it is. The builtins are made
/// once for the whole VM and kept in `persistent_term`, where every engine
/// shares them.
pub fn new() -> Engine(host) {
  new_with_hooks(host_hooks.default())
}

/// `new`, for a host that decides what the engine sees of the machine.
/// `host_hooks.default` finds the machine's time zone, so don't build on it to
/// keep an engine from reading anything
pub fn new_with_hooks(hooks: host_hooks.HostHooks) -> Engine(host) {
  from_agent(rt_builtins.new_agent(hooks))
}

/// Keeps everything that is alive now for good, so later garbage collections
/// leave it alone and walk only what was made since. Call it once the code
/// every user of this engine shares has been loaded, before handing the engine
/// on.
/// Nothing kept is ever freed, and a snapshot does not carry the mark.
pub fn keep_forever(engine: Engine(host)) -> Engine(host) {
  Engine(..engine, agent: rt_gc.keep_all(engine.agent))
}

/// `keep_forever`, and moves what is kept to memory that no process owns.
/// Engines made from this one, in any process, all use the one copy. Garbage
/// collections never go through it, and sending such an engine to another
/// process costs next to nothing.
///
/// It stays there until another engine is shared as the same `name`, which makes
/// the vm look through every process for what still uses the old one. So do
/// this once for each engine that many others start from, and not for each of
/// those.
pub fn share(engine: Engine(host), name: String) -> Engine(host) {
  keep_forever(engine) |> shared(name, _)
}

@external(erlang, "arc_rt_store_ffi", "shared_as")
fn shared(name: String, engine: Engine(host)) -> Engine(host)

/// Runs a full garbage collection now, of the engine and then of the process.
/// The engine collects by itself while code runs, and sometimes that is a slow
/// full collection. If you know the engine has gone quiet, call this so the next
/// full one doesn't land in the middle of later work, and so that the process
/// waits with no more memory than it needs. It costs nothing when hardly
/// anything was made since the last full collection.
pub fn collect_garbage(engine: Engine(host)) -> Engine(host) {
  let meta = engine.agent.store.meta
  case meta.minors_since_major == 0 && dict.is_empty(meta.ran_once) {
    True -> engine
    False ->
      without_garbage(
        Engine(
          ..engine,
          agent: rt_gc.end_job(engine.agent)
            |> rt_gc.collect([])
            |> resting_code.let_go
            |> rt_gc.forget_dead_units([]),
        ),
      )
  }
}

/// collects the process, where nothing else may hold the engine as it was
@external(erlang, "arc_rt_store_ffi", "without_garbage")
fn without_garbage(engine: Engine(host)) -> Engine(host)

fn from_agent(st: Agent) -> Engine(host) {
  Engine(
    agent: entry.link(st),
    brand: host.new_brand(),
    host_modules: dict.new(),
  )
}

pub fn with_host_hooks(
  engine: Engine(host),
  hooks: host_hooks.HostHooks,
) -> Engine(host) {
  Engine(..engine, agent: rt_store.with_hooks(engine.agent, hooks))
}

fn host_context(engine: Engine(host)) -> host.Context(host) {
  host.from_agent(engine.agent, engine.brand)
}

fn adopt(engine: Engine(host), ctx: host.Context(host)) -> Engine(host) {
  Engine(..engine, agent: ctx.agent)
}

pub fn define_fn(
  engine: Engine(host),
  name: String,
  arity: Int,
  impl: host.HostFn(host),
) -> Engine(host) {
  adopt(engine, host.define_fn(host_context(engine), name, arity, impl))
}

pub fn define_namespace(
  engine: Engine(host),
  name: String,
  methods: List(host.HostMethod(host)),
) -> Engine(host) {
  adopt(engine, host.define_namespace(host_context(engine), name, methods))
}

pub fn define_global(
  engine: Engine(host),
  name: String,
  val: JsVal,
) -> Engine(host) {
  adopt(engine, host.define_global(host_context(engine), name, val))
}

/// mint a native function without installing it as a global
///
/// host functions are never freed, so make them once at startup
pub fn host_fn(
  engine: Engine(host),
  name: String,
  arity: Int,
  impl: host.HostFn(host),
) -> #(JsVal, Engine(host)) {
  let #(f, ctx) = host.function(host_context(engine), name, arity, impl)
  #(f, adopt(engine, ctx))
}

/// build a constructible class without installing it
///
/// like every host function it is never freed, so make it once at startup
pub fn host_class(
  engine: Engine(host),
  name: String,
  arity: Int,
  constructor: host.HostFn(host),
  methods: List(host.HostMethod(host)),
  statics: List(host.HostMethod(host)),
) -> #(JsVal, Engine(host)) {
  let #(ctor, ctx) =
    host.class(host_context(engine), name, arity, constructor, methods, statics)
  #(ctor, adopt(engine, ctx))
}

/// run host code against the engine, then end the turn
pub fn with_context(
  engine: Engine(host),
  body: fn(host.Context(host)) -> #(a, host.Context(host)),
) -> #(a, Engine(host)) {
  in_turn(engine, body, None)
}

pub fn with_context_with(
  engine: Engine(host),
  body: fn(host.Context(host)) -> #(a, host.Context(host)),
  drain: Drain,
) -> #(a, Engine(host)) {
  in_turn(engine, body, Some(drain))
}

fn in_turn(
  engine: Engine(host),
  body: fn(host.Context(host)) -> #(a, host.Context(host)),
  drain: Option(Drain),
) -> #(a, Engine(host)) {
  let #(result, ctx) = body(host_context(engine))
  #(result, end_turn(engine, ctx.agent, result, drain))
}

// with no drain of the host's own, a turn that left nothing to do is over
fn end_turn(
  engine: Engine(host),
  st: Agent,
  result: a,
  drain: Option(Drain),
) -> Engine(host) {
  let st = case drain {
    Some(drain) -> safepoint.finish_turn(st, result, drain)
    None ->
      case rt_async.is_at_rest(st) {
        True -> st
        False -> safepoint.finish_turn(st, result, rt_async.drain)
      }
  }
  Engine(..engine, agent: st)
}

pub fn register_host_module(
  engine: Engine(host),
  specifier: String,
  exports: List(#(String, JsVal)),
) -> Engine(host) {
  let st =
    list.fold(exports, engine.agent, fn(st, export) {
      case types.classify(export.1) {
        KHandle(h) -> rt_store.pin_root(st, h)
        _ -> st
      }
    })
  Engine(
    ..engine,
    agent: st,
    host_modules: dict.insert(
      engine.host_modules,
      specifier,
      module.HostModule(exports:),
    ),
  )
}

fn settle(
  engine: Engine(host),
  completion: Completion(JsVal),
  st: Agent,
  drain: Option(Drain),
) -> #(Outcome, Engine(host)) {
  let outcome = case completion {
    NormalCompletion(v) -> Returned(v)
    ThrowCompletion(e) -> Threw(e)
  }
  #(outcome, end_turn(engine, st, outcome, drain))
}

/// A script from this many bytes up is most often a bundle, of which a program
/// runs a small part. Of a smaller one it tends to run most functions, and then
/// reading their text twice costs more than it saves
const lazy_from_bytes = 65_536

/// §16.1.6 run a script then drain microtasks
///
/// The functions of a big script are compiled when they are first called. Use
/// `eval_script` to choose.
pub fn eval(
  engine: Engine(host),
  source: String,
) -> Result(#(Outcome, Engine(host)), EvalError(host)) {
  let compile_now = functions_to_compile_now(source)
  run_script(engine, source, None, compile_now, TextShown, None)
}

/// `drain` must run the microtasks and any embedder loop
pub fn eval_with(
  engine: Engine(host),
  source: String,
  drain: Drain,
) -> Result(#(Outcome, Engine(host)), EvalError(host)) {
  let compile_now = functions_to_compile_now(source)
  run_script(engine, source, None, compile_now, TextShown, Some(drain))
}

// none of a big script's, or None for all
fn functions_to_compile_now(source: String) -> Option(Set(Int)) {
  case string.byte_size(source) >= lazy_from_bytes {
    True -> Some(set.new())
    False -> None
  }
}

/// like eval_with, but you choose what stack traces call the script and when
/// its functions are compiled. Pass the returned Script to `learned_hints`
pub fn eval_script(
  engine: Engine(host),
  source: String,
  called name: String,
  compile_functions functions: FunctionCompile,
  function_text function_text: FunctionText,
  drain drain: Drain,
) -> Result(#(Outcome, Script, Engine(host)), EvalError(host)) {
  let fingerprint = hints.fingerprint(source)
  let compile_now = case functions {
    AtLoad -> None
    OnFirstCall(except:) -> Some(hints.starts_for(except, fingerprint))
  }
  let unit_id = rt_store.upcoming_unit_id(engine.agent)
  use #(outcome, engine) <- result.map(run_script(
    engine,
    source,
    Some(UnitOrigin(name:, first_line: 1, referrer: name)),
    compile_now,
    function_text,
    Some(drain),
  ))
  let compiled_at_load = option.unwrap(compile_now, set.new())
  #(outcome, Script(unit_id:, fingerprint:, compiled_at_load:), engine)
}

fn run_script(
  engine: Engine(host),
  source: String,
  origin: Option(UnitOrigin),
  // where the functions start that don't wait for their first calls, or None
  // if none waits
  compile_now: Option(Set(Int)),
  function_text: FunctionText,
  drain: Option(Drain),
) -> Result(#(Outcome, Engine(host)), EvalError(host)) {
  use <- rt_store.with_room(engine.agent)
  let parse = case compile_now {
    None -> parser.parse_script
    Some(compile_now) -> parser.parse_script_lazily(_, compile_now:)
  }
  use template <- result.map(
    {
      use <- compile_task.run(
        string.byte_size(source),
        lazy: option.is_some(compile_now),
      )
      use #(body, scopes) <- result.try(
        parse(source) |> result.map_error(ParseError),
      )
      let scopes = case function_text {
        TextShown -> scopes
        TextHidden -> scope_builder.without_text(scopes)
      }
      compiler.compile_script(body, scopes) |> result.map_error(CompileError)
    }
    |> result.map(bytecode.shared),
  )
  let #(completion, st) = entry.run_script_from(engine.agent, template, origin)
  settle(engine, completion, st, drain)
}

/// The hints `script` was loaded with, plus every function of it this engine
/// has compiled on a first call since. Load the same source with them next
/// time and those functions compile at load, in the engine you then make
/// everything else from. The rest wait for their first calls.
///
/// An engine made from the one that evaluated the script, such as a
/// deserialized copy, reports what it has compiled itself.
pub fn learned_hints(engine: Engine(host), script: Script) -> Hints {
  let meta = engine.agent.store.meta
  let packed =
    option.from_result(dict.get(meta.unit_sources, script.unit_id))
    |> option.then(fn(source) { source.packed })
  let compiled = case packed {
    None -> []
    Some(packed) ->
      dict.keys(meta.lazy_code)
      |> list.filter(fn(key) { key.0 == script.unit_id })
      |> list.map(fn(key) { ast.span_start(packed_syntax.text(packed, key.1)) })
  }
  hints.learned(
    script.fingerprint,
    set.union(script.compiled_at_load, set.from_list(compiled)),
  )
}

/// a drain that hands the engine to an embedder loop, which must itself run
/// the microtasks
pub fn drain_with(
  engine: Engine(host),
  loop: fn(Engine(host)) -> Engine(host),
) -> Drain {
  fn(st) { loop(Engine(..engine, agent: st)).agent }
}

/// a top-level throw is Ok(ModuleThrew), not Error
pub fn eval_module(
  engine: Engine(host),
  specifier: String,
  source: String,
  resolve: loader.ResolveFn,
  load: loader.LoadFn,
) -> Result(#(EvaluatedModule, Engine(host)), EvalError(host)) {
  eval_module_with(engine, specifier, source, resolve, load, rt_async.drain)
}

pub fn eval_module_with(
  engine: Engine(host),
  specifier: String,
  source: String,
  resolve: loader.ResolveFn,
  load: loader.LoadFn,
  drain: Drain,
) -> Result(#(EvaluatedModule, Engine(host)), EvalError(host)) {
  use <- rt_store.with_room(engine.agent)
  use bundle <- result.try(
    module.compile_bundle_with_hosts(
      specifier,
      source,
      resolve,
      load,
      engine.host_modules,
    )
    |> result.map_error(ModuleCompileError),
  )
  let #(res, st) = module.evaluate_bundle(engine.agent, bundle, drain)
  let engine = Engine(..engine, agent: st)
  case res {
    Ok(module.EvaluatedBundle(value:, namespace:)) ->
      Ok(#(ModuleReturned(value:, namespace: Namespace(namespace)), engine))
    Error(module.EvaluationError(value: thrown)) ->
      Ok(#(ModuleThrew(error: thrown), engine))
    Error(err) -> Error(ModuleError(error: err, engine:))
  }
}

/// none if the export is missing or still in its temporal dead zone
pub fn read_export(
  engine: Engine(host),
  namespace: Namespace,
  name: String,
) -> Option(JsVal) {
  module.read_export(engine.agent, mk_object(namespace.handle), name)
}

pub opaque type Repl(host) {
  Repl(engine: Engine(host))
}

pub fn repl(engine: Engine(host)) -> Repl(host) {
  Repl(engine:)
}

pub fn repl_engine(repl: Repl(host)) -> Engine(host) {
  repl.engine
}

pub fn repl_eval(
  repl: Repl(host),
  source: String,
) -> Result(#(Outcome, Repl(host)), EvalError(host)) {
  use #(body, scopes) <- result.try(
    parser.parse_script(source) |> result.map_error(ParseError),
  )
  use template <- result.map(
    compiler.compile_repl(body, scopes)
    |> result.map_error(CompileError)
    |> result.map(bytecode.shared),
  )
  let engine = repl.engine
  let #(completion, st) = entry.run_script(engine.agent, template)
  let #(outcome, engine) = settle(engine, completion, st, None)
  #(outcome, Repl(engine:))
}

pub fn call(
  engine: Engine(host),
  callee: JsVal,
  this: JsVal,
  args: List(JsVal),
) -> #(Outcome, Engine(host)) {
  use <- rt_store.with_room(engine.agent)
  let #(completion, st) = rt_call.try_call(engine.agent, callee, this, args)
  settle(engine, completion, st, None)
}

pub fn call_with(
  engine: Engine(host),
  callee: JsVal,
  this: JsVal,
  args: List(JsVal),
  drain: Drain,
) -> #(Outcome, Engine(host)) {
  let #(completion, st) = {
    use <- rt_store.with_room(engine.agent)
    rt_call.try_call(engine.agent, callee, this, args)
  }
  settle(engine, completion, st, Some(drain))
}

/// leaves out host fns, hooks and host modules. Only the very same build of arc
/// loads it again
pub fn serialize(
  engine: Engine(host),
) -> Result(BitArray, snapshot.SnapshotError) {
  snapshot.serialize(engine.agent)
}

/// re-register host fns in the original order afterwards
pub fn deserialize(
  data: BitArray,
) -> Result(Engine(host), snapshot.DeserializeError) {
  deserialize_with_hooks(data, host_hooks.default())
}

/// `deserialize`, for a host that made its engine by `new_with_hooks`
pub fn deserialize_with_hooks(
  data: BitArray,
  hooks: host_hooks.HostHooks,
) -> Result(Engine(host), snapshot.DeserializeError) {
  snapshot.deserialize(data, hooks)
  |> result.map(from_agent)
}

/// `serialize`, with the builtins saved as well. It takes half a megabyte more,
/// and loading it is faster as it makes no builtins. Only the same build of arc
/// can load it, and `build` is what the host tells builds apart by. Without one,
/// `snapshot.this_build` reads arc's files for it, as `serialize` does
pub fn serialize_with_builtins(
  engine: Engine(host),
  build build: BitArray,
) -> Result(BitArray, snapshot.SnapshotError) {
  snapshot.serialize_with_builtins(engine.agent, build)
}

/// loads what `serialize_with_builtins` saved for the same `build`
pub fn deserialize_with_builtins(
  data: BitArray,
  hooks: host_hooks.HostHooks,
  build build: BitArray,
) -> Result(Engine(host), snapshot.DeserializeError) {
  snapshot.deserialize_with_builtins(data, hooks, build)
  |> result.map(from_agent)
}

pub fn inspect(engine: Engine(host), value: JsVal) -> String {
  rt_inspect.describe(engine.agent, value)
}

pub fn format_error(engine: Engine(host), error: JsVal) -> String {
  rt_inspect.format_error(engine.agent, error)
}

/// debug view of the raw store cell
pub fn dump_object(engine: Engine(host), val: JsVal) -> Option(String) {
  case types.classify(val) {
    KHandle(h) ->
      case rt_gc.is_live(engine.agent, h) {
        True -> Some(string.inspect(rt_store.cell_get(engine.agent, h)))
        False -> Some("<collected>")
      }
    _ -> None
  }
}

/// the agent every arc/rt operation takes
pub fn agent(engine: Engine(host)) -> Agent {
  engine.agent
}

pub fn realm(engine: Engine(host)) -> Realm {
  engine.agent.realm
}

pub fn global(engine: Engine(host)) -> Handle {
  engine.agent.realm.global_object
}

pub fn host_hooks(engine: Engine(host)) -> host_hooks.HostHooks {
  engine.agent.store.meta.hooks
}

pub fn eval_error_message(err: EvalError(host)) -> String {
  case err {
    ParseError(e) -> parser.error_to_string(e)
    CompileError(e) -> compiler.error_message(e)
    ModuleCompileError(e) -> module.format_compile_bundle_error(e)
    ModuleError(error:, engine:) ->
      module.error_phase(error) <> module.error_message(engine.agent, error)
  }
}
