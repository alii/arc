import arc/bytecode/key
import arc/engine.{
  type Engine, type EvalError, type FunctionCompile, type Outcome, type Script,
  Returned, Threw,
}
import arc/host
import arc/host_hooks.{
  DebugLevel, ErrorLevel, HostHooks, InfoLevel, LogLevel, WarnLevel,
}
import arc/module/file_loader
import arc/module/loader
import arc/rt/async as rt_async
import arc/rt/call.{NormalCompletion, ThrowCompletion} as rt_call
import arc/rt/gc as rt_gc
import arc/rt/inspect as rt_inspect
import arc/rt/obj as rt_obj
import arc/rt/snapshot
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type JsVal, JFloat, JInt, KBool, KNum, KUndef, classify, mk_bool,
  mk_int, mk_string, mk_undefined,
}
import arc/rt/val as rt_val
import arc/time_zone
import gleam/bit_array
import gleam/bool
import gleam/dict.{type Dict}
import gleam/float
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string
import spark/async_hooks
import spark/builtin.{type Builtin, Builtin}
import spark/facts.{type Facts}
import spark/inspect_natives
import spark/io.{
  type Answer, type Failure, type Io, type ReplySlip, type Want, AboutMachine,
  Failure, Io,
}
import spark/js
import spark/natives
import spark/split

/// an engine plus a registry of builtin modules
///
/// spark is sans-io, so nothing here waits, sleeps, or touches files, sockets
/// or the mailbox. Scripts reach the outside only through the `Io` passed to
/// start, and the embedder's loop drives timers with `turn`
pub opaque type Runtime(host) {
  Runtime(
    engine: Engine(host),
    core: Core,
    // specifier to export names
    builtins: Dict(String, List(String)),
    io: Io,
  )
}

type Core {
  Core(
    register: JsVal,
    load: JsVal,
    start: JsVal,
    require: JsVal,
    install_globals: JsVal,
    run_commonjs: JsVal,
    run_main: JsVal,
    run_tick: JsVal,
    step: JsVal,
    wait: JsVal,
    alive: JsVal,
    uncaught: JsVal,
    rejected: JsVal,
    die: JsVal,
    before_exit: JsVal,
    exit: JsVal,
    signal: JsVal,
  )
}

pub type StartError {
  BootstrapFailed(message: String)
  BuiltinFailed(specifier: String, message: String)
  /// a builtin names a dependency that was not passed to start
  MissingDependency(specifier: String, dependency: String)
  DuplicateBuiltin(specifier: String)
}

/// what the embedder's loop should do next
pub type Next {
  /// nothing is left to wait for
  Finished
  /// a timer is due in this many ms; call `turn` again then
  WakeIn(ms: Int)
  /// there's nothing to do until a want is answered, and the program isn't over
  /// before then
  Waiting
}

const runtime_specifier = "spark:runtime"

const core_specifiers = ["spark:loop", "spark:errors", "spark:internal"]

/// builtins that are set up and wait for a program
///
/// of its host it knows only what the Machine facts say, so one of these can be
/// made once, and every runtime started from it skips the compiling and the
/// setting up
pub opaque type Prepared(host) {
  Prepared(
    engine: Engine(host),
    core: Core,
    builtins: List(Builtin(host)),
    // where the engine's table of host functions has the first of spark's
    first_function: Int,
  )
}

// what nearly every program uses, if the embedder has it. These may ask for
// nothing but AboutMachine before the program starts
const loaded_ahead = ["node:module", "node:process", "node:console", "node:fs"]

type Saved {
  Saved(core: Core, specifiers: List(String), first_function: Int)
}

@external(erlang, "erlang", "term_to_binary")
fn pack(saved: Saved) -> BitArray

@external(erlang, "erlang", "binary_to_term")
fn unpack(data: BitArray) -> Saved

/// a Prepared as bytes, which `load` reads back much faster than `prepare`
/// makes a new one. `build` is what the host tells builds of spark and arc apart
/// by
pub fn save(
  prepared: Prepared(host),
  build build: BitArray,
) -> Result(BitArray, snapshot.SnapshotError) {
  let Prepared(engine:, core:, builtins:, first_function:) = prepared
  use image <- result.map(engine.serialize_with_builtins(engine, build:))
  let saved =
    pack(Saved(core:, specifiers: specifiers(builtins), first_function:))
  <<bit_array.byte_size(saved):32, saved:bits, image:bits>>
}

/// `data` has to come from `save` in the very same build of spark and arc, which
/// only `build` shows, and the builtins have to be the same as well. As with any
/// erlang term, never load what someone else could have written
pub fn load(
  data: BitArray,
  builtins: List(Builtin(host)),
  build build: BitArray,
) -> Result(Prepared(host), snapshot.DeserializeError) {
  let assert <<size:32, saved:bytes-size(size), image:bits>> = data
  let Saved(core:, specifiers: prepared, first_function:) = unpack(saved)
  let assert True = prepared == specifiers(builtins)
    as "spark.load takes the builtins that were prepared"
  use engine <- result.map(engine.deserialize_with_builtins(
    image,
    host_hooks.none(),
    build:,
  ))
  Prepared(engine:, core:, builtins:, first_function:)
}

/// the same with its engine shared, see `engine.share`. Runtimes started from it
/// then all use the one copy of what they have in common
pub fn share(prepared: Prepared(host), name: String) -> Prepared(host) {
  Prepared(..prepared, engine: engine.share(prepared.engine, name))
}

/// compiles the js of these builtins and sets them up, as far as that goes
/// without a program. `machine` is the Machine facts, and the host is asked for
/// nothing: a builtin that asks for anything else while it loads can't be
/// prepared, and ends this with a panic
pub fn prepare(
  eng: Engine(host),
  builtins: List(Builtin(host)),
  machine: Facts,
) -> Result(Prepared(host), StartError) {
  use Nil <- result.try(check(builtins))
  let first_function = function_count(eng)
  use #(bootstrap, eng) <- result.try(compile_bootstrap(eng))
  use #(factories, eng) <- result.try(compile_sources(eng, with_own(builtins)))
  let io = only_the_machine(machine)
  use rt <- result.try(boot(without_host(eng), bootstrap, io))
  use rt <- result.try(set_up(rt, builtins, factories))
  use rt <- result.try(
    list.filter(builtins, fn(builtin) {
      list.contains(loaded_ahead, builtin.specifier)
    })
    |> list.try_fold(rt, fn(rt, builtin) {
      setup_call(rt, builtin, rt.core.load, [mk_string(builtin.specifier)])
    }),
  )
  let made = function_count(rt.engine) - first_function
  case made == list.length(host_functions(builtins, io)) {
    True ->
      Ok(Prepared(
        engine: engine.collect_garbage(rt.engine),
        core: rt.core,
        builtins:,
        first_function:,
      ))
    False ->
      Error(BootstrapFailed(
        "a builtin made host functions as it loaded, which a start can't replace",
      ))
  }
}

/// `start`, from builtins that are already set up
pub fn start_prepared(
  prepared: Prepared(host),
  io: Io,
) -> Result(Runtime(host), StartError) {
  let Prepared(engine:, core:, builtins:, first_function:) = prepared
  let #(Nil, engine) =
    engine.with_context(ask_host(engine, io), fn(ctx) {
      let functions = host_functions(builtins, io)
      #(Nil, host.replace_functions(ctx, from: first_function, with: functions))
    })
  begin(Runtime(
    engine: with_require(engine, core),
    core:,
    builtins: exports(builtins),
    io:,
  ))
}

fn function_count(eng: Engine(host)) -> Int {
  let #(count, _eng) =
    engine.with_context(eng, fn(ctx) { #(host.function_count(ctx), ctx) })
  count
}

// every host function that boot and set_up make, in the order they make them in
fn host_functions(
  builtins: List(Builtin(host)),
  io: Io,
) -> List(host.HostFn(host)) {
  let natives = {
    use builtin <- list.flat_map(with_own(builtins))
    use native <- list.map(builtin.natives(io))
    native.call
  }
  [enqueue_microtask, lazy_getter, ..natives]
}

// there is no program yet that an answer could be for, and one that was given
// now would be every later program's
fn only_the_machine(machine: Facts) -> Io {
  Io(
    now: fn(want) {
      case want {
        AboutMachine -> Ok(io.Facts(machine))
        _ -> too_early(want)
      }
    },
    later: fn(want, _slip) { too_early(want) },
  )
}

fn too_early(want: Want) -> a {
  panic as {
    "spark.prepare can't answer "
    <> string.inspect(want)
    <> ", which a builtin asked for as it loaded"
  }
}

// each builtin's factory by its specifier
fn compile_sources(
  eng: Engine(host),
  builtins: List(Builtin(host)),
) -> Result(#(Dict(String, JsVal), Engine(host)), StartError) {
  use #(factories, eng), Builtin(specifier:, source:, ..) <- list.try_fold(
    builtins,
    #(dict.new(), eng),
  )
  use #(factory, eng) <- result.map(compile_function(
    eng,
    specifier,
    "(function (exports, require, module, native) {\n" <> source() <> "\n})",
  ))
  #(dict.insert(factories, specifier, factory), eng)
}

fn compile_bootstrap(
  eng: Engine(host),
) -> Result(#(JsVal, Engine(host)), StartError) {
  compile_function(eng, "spark:bootstrap", js.bootstrap())
}

// source is one function expression, and the engine keeps the function alive
fn compile_function(
  eng: Engine(host),
  name: String,
  source: String,
) -> Result(#(JsVal, Engine(host)), StartError) {
  // every runtime starts from what this makes, so a function compiled here is
  // one that no runtime has to compile
  let evaluated =
    engine.eval_script(
      eng,
      source,
      called: name,
      compile_functions: engine.AtLoad,
      drain: rt_async.drain,
    )
  case evaluated {
    Ok(#(Returned(function), _script, eng)) -> {
      let #(Nil, eng) =
        engine.with_context(eng, fn(ctx) {
          let st = case rt_val.handle_of(function) {
            Some(handle) -> rt_store.pin_root(ctx.agent, handle)
            None -> ctx.agent
          }
          #(Nil, host.Context(..ctx, agent: st))
        })
      Ok(#(function, eng))
    }
    Ok(#(Threw(thrown), _script, eng)) ->
      Error(BootstrapFailed(engine.format_error(eng, thrown)))
    Error(err) -> Error(BootstrapFailed(engine.eval_error_message(err)))
  }
}

/// an engine plus exactly these builtins, with all their io going through `io`,
/// and the engine's own: its clocks, time zone, random numbers and output. To
/// have it read nothing before that either, make it with
/// `engine.new_with_hooks(host_hooks.none())`
///
/// a builtin never brings another one with it, so a dependency that isn't in
/// the list is a MissingDependency error
pub fn start(
  eng: Engine(host),
  builtins: List(Builtin(host)),
  io: Io,
) -> Result(Runtime(host), StartError) {
  use Nil <- result.try(check(builtins))
  use #(bootstrap, eng) <- result.try(compile_bootstrap(eng))
  use rt <- result.try(boot(ask_host(eng, io), bootstrap, io))
  use rt <- result.try(begin(rt))
  // each source compiles when something first requires it
  set_up(rt, builtins, dict.new())
}

// from here on js may ask the host about the program
fn begin(rt: Runtime(host)) -> Result(Runtime(host), StartError) {
  let hooks = engine.host_hooks(rt.engine)
  let now = [
    mk_int(hooks.monotonic_now()),
    mk_int(hooks.wall_clock_ms()),
  ]
  case
    engine.call_with(rt.engine, rt.core.start, mk_undefined(), now, drain(rt))
  {
    #(Returned(_), eng) -> Ok(Runtime(..rt, engine: eng))
    #(Threw(thrown), eng) ->
      Error(BootstrapFailed(engine.format_error(eng, thrown)))
  }
}

fn set_up(
  rt: Runtime(host),
  builtins: List(Builtin(host)),
  factories: Dict(String, JsVal),
) -> Result(Runtime(host), StartError) {
  let register = fn(rt, builtin, hidden) {
    register(rt, builtin, factories, hidden:)
  }
  use rt <- result.try(register(rt, errors_builtin(), True))
  use rt <- result.try(register(rt, internal_builtin(), True))
  use rt <- result.try(
    list.try_fold(builtins, rt, fn(rt, builtin) { register(rt, builtin, False) }),
  )
  use rt <- result.map(list.try_fold(builtins, rt, install_globals))
  Runtime(..rt, builtins: exports(builtins))
}

fn exports(builtins: List(Builtin(host))) -> Dict(String, List(String)) {
  list.map(builtins, fn(builtin) { #(builtin.specifier, builtin.exports) })
  |> dict.from_list
}

fn specifiers(builtins: List(Builtin(host))) -> List(String) {
  list.map(builtins, fn(builtin) { builtin.specifier })
}

// in the order that they are registered in
fn with_own(builtins: List(Builtin(host))) -> List(Builtin(host)) {
  [errors_builtin(), internal_builtin(), ..builtins]
}

// node-style errors for the bundled js. Only builtins can require it
fn errors_builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:errors",
    source: js.errors,
    natives: fn(_io) { [] },
    dependencies: ["spark:internal"],
    optional: [],
    exports: [],
    globals: [],
  )
}

// node's own internals (errors, validators, util, inspect) for the modules
// ported from node. Only builtins can require it, and it loads on first use
fn internal_builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:internal",
    source: js.internal,
    natives: fn(io) {
      list.flatten([
        inspect_natives.natives(),
        async_hooks.context_natives(),
        natives.kind_of(io),
      ])
    },
    dependencies: ["spark:loop"],
    optional: [
      "node:process", "node:buffer", "node:path", "node:url", "node:os",
      "node:vm", "spark:dom_events", "spark:domexception", "spark:minimatch",
    ],
    exports: [],
    globals: [],
  )
}

fn check(builtins: List(Builtin(host))) -> Result(Nil, StartError) {
  let specifiers = specifiers(builtins)
  use Nil <- result.try(case duplicate(specifiers) {
    Some(specifier) -> Error(DuplicateBuiltin(specifier:))
    None -> Ok(Nil)
  })
  let known = list.append(core_specifiers, specifiers)
  list.try_each(builtins, fn(builtin) {
    list.try_each(builtin.dependencies, fn(dependency) {
      case list.contains(known, dependency) {
        True -> Ok(Nil)
        False ->
          Error(MissingDependency(specifier: builtin.specifier, dependency:))
      }
    })
  })
}

fn duplicate(specifiers: List(String)) -> Option(String) {
  case specifiers {
    [] -> None
    [first, ..rest] ->
      case list.contains(rest, first) {
        True -> Some(first)
        False -> duplicate(rest)
      }
  }
}

fn enqueue_microtask(
  ctx: host.Context(host),
  args: List(JsVal),
  _this: JsVal,
) -> #(Result(JsVal, JsVal), host.Context(host)) {
  #(Ok(mk_undefined()), host.queue_microtask(ctx, host.first_arg(args)))
}

fn lazy_getter(
  ctx: host.Context(host),
  args: List(JsVal),
  _this: JsVal,
) -> #(Result(JsVal, JsVal), host.Context(host)) {
  let #(getter, ctx) = host.lazy_getter(ctx, host.first_arg(args))
  #(Ok(getter), ctx)
}

fn boot(
  eng: Engine(host),
  bootstrap: JsVal,
  io: Io,
) -> Result(Runtime(host), StartError) {
  let #(args, eng) =
    engine.with_context(eng, fn(ctx) {
      let #(enqueue, ctx) =
        host.function(ctx, "enqueueMicrotask", 1, enqueue_microtask)
      let #(lazy, ctx) = host.function(ctx, "lazyGetter", 1, lazy_getter)
      #([enqueue, lazy], ctx)
    })
  use #(core, eng) <- result.map(
    case engine.call(eng, bootstrap, mk_undefined(), args) {
      #(Returned(core), eng) -> Ok(#(core, eng))
      #(Threw(thrown), eng) ->
        Error(BootstrapFailed(engine.format_error(eng, thrown)))
    },
  )
  let #(core, eng) =
    engine.with_context(eng, fn(ctx) {
      let st = case rt_val.handle_of(core) {
        Some(handle) -> rt_store.pin_root(ctx.agent, handle)
        None -> ctx.agent
      }
      let get = fn(st, name) { rt_obj.get_prop(st, core, key.canonical(name)) }
      let #(register, st) = get(st, "register")
      let #(load, st) = get(st, "load")
      let #(start, st) = get(st, "start")
      let #(require, st) = get(st, "require")
      let #(install_globals, st) = get(st, "installGlobals")
      let #(run_commonjs, st) = get(st, "runCommonJs")
      let #(run_main, st) = get(st, "runMain")
      let #(run_tick, st) = get(st, "runTick")
      let #(step, st) = get(st, "step")
      let #(wait, st) = get(st, "wait")
      let #(alive, st) = get(st, "alive")
      let #(uncaught, st) = get(st, "uncaught")
      let #(rejected, st) = get(st, "rejected")
      let #(die, st) = get(st, "die")
      let #(before_exit, st) = get(st, "beforeExit")
      let #(exit, st) = get(st, "exit")
      let #(signal, st) = get(st, "signal")
      let core =
        Core(
          register:,
          load:,
          start:,
          require:,
          install_globals:,
          run_commonjs:,
          run_main:,
          run_tick:,
          step:,
          wait:,
          alive:,
          uncaught:,
          rejected:,
          die:,
          before_exit:,
          exit:,
          signal:,
        )
      #(core, host.Context(..ctx, agent: st))
    })
  Runtime(engine: with_require(eng, core), core:, builtins: dict.new(), io:)
}

// how the shims of the builtins that es modules import get at them
fn with_require(eng: Engine(host), core: Core) -> Engine(host) {
  engine.register_host_module(eng, runtime_specifier, [
    #("require", core.require),
  ])
}

// until a program starts there are no clocks or random numbers either, and a
// module that reads one as it loads would give every program the same
fn without_host(eng: Engine(host)) -> Engine(host) {
  engine.with_host_hooks(
    eng,
    HostHooks(
      ..host_hooks.none(),
      can_block: engine.host_hooks(eng).can_block,
      monotonic_now: fn() { too_early(io.Clock) },
      wall_clock_ms: fn() { too_early(io.TimeOfDay) },
      random: fn() { too_early(io.AnyFraction) },
    ),
  )
}

// the engine reads and writes through `Io` too, whatever hooks it came with.
// Whether Atomics.wait may block stays as the embedder made it
fn ask_host(eng: Engine(host), io: Io) -> Engine(host) {
  let write = fn(stream, line) {
    // there's nowhere left to say that this failed
    let _written = io.now(io.Write(stream, bit_array.from_string(line <> "\n")))
    Nil
  }
  let number = fn(want) {
    case io.now(want) {
      Ok(io.Number(n)) -> n
      // a clock that the host doesn't have stands still
      Ok(_) | Error(Failure(_)) -> 0
    }
  }
  let hooks =
    HostHooks(
      can_block: engine.host_hooks(eng).can_block,
      sleep_ms: fn(_ms) { Nil },
      // that would ask the machine for the time, not the host
      collect_when_idle: False,
      monotonic_now: fn() { number(io.Clock) / 1_000_000 },
      wall_clock_ms: fn() { number(io.TimeOfDay) },
      time_zone: case io.now(io.LocalTimeZone) {
        Ok(io.Zone(zone)) -> zone
        Ok(_) | Error(Failure(_)) -> time_zone.utc_time_zone()
      },
      load_time_zone: fn(name) {
        case io.now(io.TimeZoneRules(name)) {
          Ok(io.ZoneRules(rules)) -> rules
          Ok(answer) -> Error(time_zone.Unreadable(string.inspect(answer)))
          Error(Failure(code:)) -> Error(time_zone.Unreadable(code))
        }
      },
      time_zone_ids: fn() {
        case io.now(io.TimeZoneNames) {
          Ok(io.Names(names)) -> names
          Ok(_) | Error(Failure(_)) -> []
        }
      },
      random: fn() {
        case io.now(io.AnyFraction) {
          Ok(io.Fraction(fraction)) -> fraction
          Ok(_) | Error(Failure(_)) -> 0.0
        }
      },
      report_uncaught: write(io.Stderr, _),
      print: fn(level, line) {
        case level {
          LogLevel | InfoLevel | DebugLevel -> write(io.Stdout, line)
          WarnLevel | ErrorLevel -> write(io.Stderr, line)
        }
      },
    )
  engine.with_host_hooks(eng, hooks)
}

// nothing runs yet; the source is compiled on first require
fn register(
  rt: Runtime(host),
  builtin: Builtin(host),
  factories: Dict(String, JsVal),
  hidden hidden: Bool,
) -> Result(Runtime(host), StartError) {
  let #(source, factory) = case dict.get(factories, builtin.specifier) {
    Ok(factory) -> #(mk_undefined(), factory)
    Error(Nil) -> #(mk_string(builtin.source()), mk_undefined())
  }
  let #(args, eng) =
    engine.with_context(rt.engine, fn(ctx) {
      let #(natives, ctx) =
        list.fold(builtin.natives(rt.io), #([], ctx), fn(acc, native) {
          let #(natives, ctx) = acc
          let host.HostMethod(name:, arity:, call:) = native
          let #(function, ctx) = host.function(ctx, name, arity, call)
          #([#(name, function), ..natives], ctx)
        })
      let #(natives, ctx) = host.object(ctx, list.reverse(natives))
      let #(dependencies, ctx) =
        host.array(
          ctx,
          list.map(
            list.append(builtin.dependencies, builtin.optional),
            mk_string,
          ),
        )
      #(
        [
          mk_string(builtin.specifier),
          source,
          natives,
          dependencies,
          mk_bool(hidden),
          factory,
        ],
        ctx,
      )
    })
  let rt = Runtime(..rt, engine: eng)
  setup_call(rt, builtin, rt.core.register, args)
}

fn install_globals(
  rt: Runtime(host),
  builtin: Builtin(host),
) -> Result(Runtime(host), StartError) {
  case builtin.globals {
    [] -> Ok(rt)
    [_, ..] -> {
      let #(globals, eng) =
        engine.with_context(rt.engine, fn(ctx) {
          host.array(ctx, list.map(builtin.globals, mk_string))
        })
      setup_call(Runtime(..rt, engine: eng), builtin, rt.core.install_globals, [
        mk_string(builtin.specifier),
        globals,
      ])
    }
  }
}

fn setup_call(
  rt: Runtime(host),
  builtin: Builtin(host),
  callee: JsVal,
  args: List(JsVal),
) -> Result(Runtime(host), StartError) {
  case engine.call_with(rt.engine, callee, mk_undefined(), args, drain(rt)) {
    #(Returned(_), eng) -> Ok(Runtime(..rt, engine: eng))
    #(Threw(thrown), eng) ->
      Error(BuiltinFailed(
        specifier: builtin.specifier,
        message: engine.format_error(eng, thrown),
      ))
  }
}

pub fn engine(rt: Runtime(host)) -> Engine(host) {
  rt.engine
}

/// Keeps everything loaded so far for good, see `engine.keep_forever`.
pub fn keep_forever(rt: Runtime(host)) -> Runtime(host) {
  Runtime(..rt, engine: engine.keep_forever(rt.engine))
}

/// Runs a full garbage collection now, see `engine.collect_garbage`. Use it
/// when there's nothing left to do but wait.
pub fn collect_garbage(rt: Runtime(host)) -> Runtime(host) {
  Runtime(..rt, engine: engine.collect_garbage(rt.engine))
}

/// the require scripts see
pub fn require_function(rt: Runtime(host)) -> JsVal {
  rt.core.require
}

/// run every timer and immediate that is due now, with microtasks between
/// them, then say what to wait for. It never waits itself
pub fn turn(rt: Runtime(host)) -> #(Next, Runtime(host)) {
  let #(ran, rt) = ask(rt, rt.core.step)
  case classify(ran) {
    KBool(False) -> {
      let #(alive, rt) = ask(rt, rt.core.alive)
      let #(wait, rt) = ask(rt, rt.core.wait)
      case classify(alive), wait_ms(wait) {
        KBool(True), Some(ms) -> #(WakeIn(ms:), rt)
        KBool(True), None -> #(Waiting, rt)
        _, _ -> #(Finished, rt)
      }
    }
    _ -> turn(rt)
  }
}

// runs at the end of every call into js: all queued ticks, then all promise
// jobs, repeating until a pass runs no tick, then the rejections nobody
// handled. This is node's order
fn drain(rt: Runtime(host)) -> rt_async.Drain {
  let core = rt.core
  fn(st) { run_ticks(st, core) }
}

fn run_ticks(st: Agent, core: Core) -> Agent {
  let collected_at = st.next_id - rt_gc.alloc_since_gc(st)
  let #(ticks, st) = each_tick(st, core, collected_at, False)
  use <- bool.guard(ticks == Held, st)
  let st = {
    use st, thrown <- rt_async.drain_only(st)
    uncaught_in(st, core, thrown, holds: False)
  }
  use <- bool.lazy_guard(ticks == Ran, fn() { run_ticks(st, core) })
  case rt_async.take_unhandled(st) {
    #([], st) -> st
    #(rejections, st) ->
      list.fold(rejections, st, fn(st, rejection) {
        rejected(st, core, rejection)
      })
      |> run_ticks(core)
  }
}

// how many cells ticks may make between collections. The first collection walks
// all of spark's own js, which a short program should not pay for. With more room
// than this the ticks start to collect for themselves, which frees nothing of what
// the ticks before them left
const tick_room = 5000

type Ticks {
  NoTicks
  Ran
  // the rest has to wait
  Held
}

// collected_at is where the last collection between ticks was
fn each_tick(
  st: Agent,
  core: Core,
  collected_at: Int,
  ran: Bool,
) -> #(Ticks, Agent) {
  let is_time = st.next_id - collected_at >= tick_room
  use <- bool.lazy_guard(is_time, fn() {
    each_tick(rt_gc.maybe_collect(st), core, st.next_id, ran)
  })
  case rt_call.try_call(st, core.run_tick, mk_undefined(), []) {
    #(NormalCompletion(more), st) ->
      case classify(more) {
        KBool(False) if ran -> #(Ran, st)
        KBool(False) -> #(NoTicks, st)
        KUndef -> #(Held, st)
        _ -> each_tick(st, core, collected_at, True)
      }
    #(ThrowCompletion(thrown), st) ->
      each_tick(
        uncaught_in(st, core, thrown, holds: True),
        core,
        collected_at,
        True,
      )
  }
}

// asks node:process about an error nobody caught, then reports it and ends
// the program if no listener took it. `holds` is whether what's queued waits for
// the loop's next callback then
fn uncaught_in(
  st: Agent,
  core: Core,
  thrown: JsVal,
  holds holds: Bool,
) -> Agent {
  rt_call.try_call(st, core.uncaught, mk_undefined(), [
    thrown,
    mk_bool(False),
    mk_bool(holds),
  ])
  |> end_unless_taken(core, "Uncaught ")
  |> rt_async.set_async_context(mk_undefined())
}

fn rejected(st: Agent, core: Core, rejection: rt_async.Unhandled) -> Agent {
  let rt_async.Unhandled(promise:, reason:, context:) = rejection
  rt_async.set_async_context(st, context)
  |> rt_call.try_call(core.rejected, mk_undefined(), [promise, reason])
  |> end_unless_taken(core, "Uncaught (in promise) ")
  |> rt_async.set_async_context(mk_undefined())
}

// the answer is undefined, or an array of the error left over, an exit code and
// whether node:process has already written the error to stderr
fn end_unless_taken(
  answer: #(rt_call.Completion(JsVal), Agent),
  core: Core,
  prefix: String,
) -> Agent {
  case answer {
    #(NormalCompletion(left), st) ->
      case classify(left) {
        KUndef -> st
        _ -> {
          let #(thrown, st) = rt_obj.get_prop(st, left, element(0))
          let #(code, st) = rt_obj.get_prop(st, left, element(1))
          let #(reported, st) = rt_obj.get_prop(st, left, element(2))
          case classify(reported) {
            KBool(True) -> die(st, core, code)
            _ -> end(st, core, prefix, thrown, code)
          }
        }
      }
    #(ThrowCompletion(thrown), st) ->
      end(st, core, "Uncaught ", thrown, mk_undefined())
  }
}

fn element(index: Int) {
  key.canonical(int.to_string(index))
}

fn end(
  st: Agent,
  core: Core,
  prefix: String,
  thrown: JsVal,
  code: JsVal,
) -> Agent {
  st.store.meta.hooks.report_uncaught(
    prefix <> rt_inspect.format_error(st, thrown),
  )
  die(st, core, code)
}

// only returns if the embedder can't end the program
fn die(st: Agent, core: Core, code: JsVal) -> Agent {
  rt_call.try_call(st, core.die, mk_undefined(), [code]).1
}

/// what to do with an error the program's own script threw, as with any other
/// nobody caught: `process.on("uncaughtException")` listeners get it first,
/// and without one it's reported and the program ends
pub fn uncaught(rt: Runtime(host), thrown: JsVal) -> Runtime(host) {
  let #(Nil, eng) =
    engine.with_context_with(
      rt.engine,
      fn(ctx) {
        let agent = uncaught_in(ctx.agent, rt.core, thrown, holds: False)
        #(Nil, host.Context(..ctx, agent:))
      },
      drain(rt),
    )
  Runtime(..rt, engine: eng)
}

/// Sends the program a signal, by its number: 2 is SIGINT, which Ctrl-C stands
/// for. Listeners such as `process.on("SIGINT")` run in the turns that follow.
///
/// False if the program has none for this signal, and then nothing happens. An
/// operating system would end most programs here, but that's for you to decide.
/// Spark never looks at the signals that the erlang vm itself gets, so pass on
/// those that your programs are meant to have, to as many of them as you like
pub fn signal(rt: Runtime(host), signal: Int) -> #(Bool, Runtime(host)) {
  let #(heard, rt) = ask_with(rt, rt.core.signal, [mk_int(signal)], drain(rt))
  #(classify(heard) == KBool(True), rt)
}

/// call this once when `turn` answers Finished and no want is waiting for an
/// answer. True if its listeners started more work: then turn again, but if not
/// the program is over, even with a timer due that holds nothing up
pub fn before_exit(rt: Runtime(host)) -> #(Bool, Runtime(host)) {
  let #(_undefined, rt) = ask(rt, rt.core.before_exit)
  let #(alive, rt) = ask(rt, rt.core.alive)
  #(classify(alive) == KBool(True), rt)
}

/// tells the program it's over and returns the exit code it asked for
pub fn exit(rt: Runtime(host)) -> #(Int, Runtime(host)) {
  let drain = drain(rt)
  let #(code, rt) =
    ask_with(rt, rt.core.exit, [], fn(st) {
      drain(rt_async.without_cleanup(st))
    })
  case classify(code) {
    KNum(JInt(code)) -> #(code, rt)
    _ -> #(1, rt)
  }
}

fn wait_ms(wait: JsVal) -> Option(Int) {
  case classify(wait) {
    KNum(JInt(ms)) if ms >= 0 -> Some(ms)
    KNum(JFloat(ms)) if ms >=. 0.0 -> Some(float.truncate(float.ceiling(ms)))
    _ -> None
  }
}

// like node, tells process about an error before any tick or promise job runs
fn ask(rt: Runtime(host), source: JsVal) -> #(JsVal, Runtime(host)) {
  ask_with(rt, source, [], drain(rt))
}

fn ask_with(
  rt: Runtime(host),
  source: JsVal,
  args: List(JsVal),
  drain: rt_async.Drain,
) -> #(JsVal, Runtime(host)) {
  let #(answer, eng) =
    engine.with_context_with(
      rt.engine,
      fn(ctx) {
        let #(answer, agent) = case
          rt_call.try_call(ctx.agent, source, mk_undefined(), args)
        {
          #(NormalCompletion(value), st) -> #(value, st)
          #(ThrowCompletion(thrown), st) -> #(
            mk_undefined(),
            uncaught_in(st, rt.core, thrown, holds: True),
          )
        }
        #(answer, host.Context(..ctx, agent:))
      },
      drain,
    )
  #(answer, Runtime(..rt, engine: eng))
}

/// answer one want that went through the `later` door, then run every
/// microtask that follows from it before returning
///
/// a slip is answered once; a second answer changes nothing and comes back
/// as AlreadySettled
pub fn answer(
  rt: Runtime(host),
  slip: ReplySlip,
  result: Result(Answer, Failure),
) -> #(host.ResumeOutcome, Runtime(host)) {
  let #(outcome, eng) =
    engine.with_context_with(
      rt.engine,
      fn(ctx) { io.settle(slip, ctx, result) },
      drain(rt),
    )
  #(outcome, Runtime(..rt, engine: eng))
}

/// run a script and its microtasks; timers wait for `turn`
pub fn eval(
  rt: Runtime(host),
  source: String,
) -> Result(#(Outcome, Runtime(host)), EvalError(host)) {
  use #(outcome, eng) <- result.map(engine.eval_with(
    rt.engine,
    source,
    drain(rt),
  ))
  #(outcome, Runtime(..rt, engine: eng))
}

/// eval, but you choose what stack traces call the script, and when its
/// functions are compiled. This helps
/// a large script where little of the code runs. Afterwards,
/// `engine.learned_hints(engine(rt), script)` says what to compile at load
/// next time
pub fn eval_script(
  rt: Runtime(host),
  source: String,
  called name: String,
  compile_functions functions: FunctionCompile,
) -> Result(#(Outcome, Script, Runtime(host)), EvalError(host)) {
  use #(outcome, script, eng) <- result.map(engine.eval_script(
    rt.engine,
    source,
    called: name,
    compile_functions: functions,
    drain: drain(rt),
  ))
  #(outcome, script, Runtime(..rt, engine: eng))
}

/// call a js function and run its microtasks
pub fn call(
  rt: Runtime(host),
  callee: JsVal,
  this: JsVal,
  args: List(JsVal),
) -> #(Outcome, Runtime(host)) {
  let #(outcome, eng) =
    engine.call_with(rt.engine, callee, this, args, drain(rt))
  #(outcome, Runtime(..rt, engine: eng))
}

/// run source as a commonjs module; returns its module.exports
pub fn eval_commonjs(
  rt: Runtime(host),
  filename: String,
  source: String,
) -> #(Outcome, Runtime(host)) {
  call(rt, rt.core.run_commonjs, mk_undefined(), [
    mk_string(filename),
    mk_string(dirname(filename)),
    mk_string(source),
  ])
}

/// run what the process' argv and options ask for, as node would: the file
/// they name, the code after `--eval`, or a script on stdin. This takes
/// node:module, which finds and reads the files. If it throws, that's as
/// `uncaught` says
pub fn run_main(rt: Runtime(host)) -> Runtime(host) {
  ask(rt, rt.core.run_main).1
}

/// run an es module whose imports may name builtins, or files by their path
///
/// a module is not done until its top-level awaits settle, so the embedder's
/// loop (turn, wait, answer) is passed in and runs while they are pending
pub fn eval_module(
  rt: Runtime(host),
  specifier: String,
  source: String,
  loop: fn(Runtime(host)) -> Runtime(host),
) -> Result(#(engine.EvaluatedModule, Runtime(host)), EvalError(host)) {
  let builtins = rt.builtins
  let resolve = fn(raw, referrer) {
    case builtin_specifier(builtins, raw) {
      Some(found) -> Ok(found)
      None -> file_loader.file_resolve(raw, referrer)
    }
  }
  let load = fn(resolved, attributes) {
    case dict.get(builtins, resolved) {
      Ok(exports) -> Ok(loader.SourceText(import_shim(resolved, exports)))
      Error(Nil) -> {
        use bytes <- result.try(read_module(rt.io, resolved))
        file_loader.source_of(bytes, attributes)
      }
    }
  }
  let ticks = drain(rt)
  let drain =
    engine.drain_with(rt.engine, fn(eng) {
      let #(Nil, eng) =
        engine.with_context_with(eng, fn(ctx) { #(Nil, ctx) }, ticks)
      loop(Runtime(..rt, engine: eng)).engine
    })
  use #(evaluated, eng) <- result.map(engine.eval_module_with(
    rt.engine,
    specifier,
    source,
    resolve,
    load,
    drain,
  ))
  #(evaluated, Runtime(..rt, engine: eng))
}

fn read_module(io: Io, path: String) -> Result(BitArray, loader.LoadError) {
  case io.now(io.ReadFile(path:)) {
    Ok(io.Bytes(bytes)) -> Ok(bytes)
    Ok(answer) -> Error(loader.ReadFailed(string.inspect(answer)))
    Error(Failure(code: "ENOENT")) -> Error(loader.LoadNotFound)
    Error(Failure(code:)) -> Error(loader.ReadFailed(code))
  }
}

fn builtin_specifier(
  builtins: Dict(String, List(String)),
  raw: String,
) -> Option(String) {
  let prefixed = "node:" <> raw
  case raw == runtime_specifier || dict.has_key(builtins, raw) {
    True -> Some(raw)
    False ->
      case dict.has_key(builtins, prefixed) {
        True -> Some(prefixed)
        False -> None
      }
  }
}

fn import_shim(specifier: String, exports: List(String)) -> String {
  let named =
    list.map(exports, fn(name) {
      "export const " <> name <> " = builtin." <> name <> ";\n"
    })
  "import { require } from \""
  <> runtime_specifier
  <> "\";\nconst builtin = require(\""
  <> specifier
  <> "\");\nexport default builtin;\n"
  <> string.concat(named)
}

fn dirname(path: String) -> String {
  case split.at_each(path, "/") |> list.reverse {
    [_file, ..rest] if rest != [] -> string.join(list.reverse(rest), "/")
    _ -> "."
  }
}

pub fn start_error_message(err: StartError) -> String {
  case err {
    BootstrapFailed(message:) -> "spark: bootstrap failed: " <> message
    BuiltinFailed(specifier:, message:) ->
      "spark: builtin " <> specifier <> " failed: " <> message
    MissingDependency(specifier:, dependency:) ->
      "spark: builtin "
      <> specifier
      <> " needs "
      <> dependency
      <> ", which was not passed to start"
    DuplicateBuiltin(specifier:) ->
      "spark: builtin " <> specifier <> " was passed twice"
  }
}
