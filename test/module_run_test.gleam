import arc/bytecode/opcode
import arc/compiler
import arc/internal/tuple_array
import arc/interp/entry
import arc/module
import arc/module/dynamic_import
import arc/module/graph
import arc/module/import_hook
import arc/module/loader
import arc/module/registry
import arc/module/specifier
import arc/parser
import arc/rt/async as rt_async
import arc/rt/builtins as rt_builtins
import arc/rt/call.{NormalCompletion}
import arc/rt/gc as rt_gc
import arc/rt/inspect as rt_inspect
import arc/rt/types.{
  type Agent, type JsVal, JInt, KNum, KStr, PromiseFulfilled, PromisePending,
  PromiseRejected, UnitOrigin, classify, mk_object,
}
import gleam/dict
import gleam/list
import gleam/option.{None, Some}
import gleam/result
import gleam/set
import gleam/string
import rt_helpers

fn agent() -> Agent {
  rt_builtins.new_agent(rt_helpers.quiet_hooks()) |> entry.link
}

fn small_gc_agent() -> Agent {
  let st = agent() |> rt_gc.collect([])
  rt_gc.set_threshold(st, 64)
}

fn churning_module(tag: String) -> String {
  "function churn() { let a = []; for (let i = 0; i < 300; i++) a.push({ i }); return a.length }
   export const v = '"
  <> tag
  <> "' + churn() + churn();"
}

fn files(table: List(#(String, String))) -> #(loader.ResolveFn, loader.LoadFn) {
  let sources = dict.from_list(table)
  #(fn(raw, _referrer) { Ok(raw) }, fn(resolved, attributes) {
    use text <- result.try(
      dict.get(sources, resolved) |> result_or(loader.LoadNotFound),
    )
    case loader.module_type(attributes) {
      None -> Ok(loader.SourceText(text))
      Some("json") -> Ok(loader.JsonSource(text))
      Some("text") -> Ok(loader.TextSource(text))
      Some(other) -> Error(loader.UnsupportedModuleType(other))
    }
  })
}

fn result_or(r: Result(a, Nil), e: e) -> Result(a, e) {
  case r {
    Ok(v) -> Ok(v)
    Error(Nil) -> Error(e)
  }
}

fn evaluate(
  table: List(#(String, String)),
  drain: rt_async.Drain,
) -> #(Result(module.EvaluatedBundle, module.ModuleError), Agent) {
  let assert [#(entry_spec, entry_source), ..] = table
  let #(resolve, load) = files(table)
  let assert Ok(bundle) =
    module.compile_bundle(entry_spec, entry_source, resolve, load)
  module.evaluate_bundle(agent(), bundle, drain)
}

fn export(st: Agent, evaluated: module.EvaluatedBundle, name: String) -> JsVal {
  let assert Some(v) =
    module.read_export(st, mk_object(evaluated.namespace), name)
    as { "export " <> name <> " missing or uninitialized" }
  v
}

pub fn imported_binding_is_read_through_the_live_cell_test() {
  let assert #(Ok(evaluated), st) =
    evaluate(
      [
        #(
          "/main.js",
          "import { x, bump } from '/dep.js'; bump(); export const y = x + 1;",
        ),
        #("/dep.js", "export let x = 40; export function bump() { x = x + 1 }"),
      ],
      rt_async.drain,
    )
  assert classify(export(st, evaluated, "y")) == KNum(JInt(42))
}

pub fn template_objects_are_per_module_test() {
  let assert #(Ok(evaluated), st) =
    evaluate(
      [
        #(
          "/main.js",
          "import { id, dep, site } from '/dep.js';
           const mine = id`main`;
           export const r = [mine.raw[0], dep.raw[0], mine !== dep, site() === site(), site() !== mine].join();",
        ),
        #(
          "/dep.js",
          "export function id(s) { return s }
           export function site() { return id`s` }
           export const dep = id`dep`;",
        ),
      ],
      rt_async.drain,
    )
  assert classify(export(st, evaluated, "r")) == KStr("main,dep,true,true,true")
}

pub fn cyclic_function_imports_are_callable_test() {
  let assert #(Ok(evaluated), st) =
    evaluate(
      [
        #(
          "/a.js",
          "import { b } from '/b.js'; export function a() { return 'a' }; export const r = b();",
        ),
        #(
          "/b.js",
          "import { a } from '/a.js'; export function b() { return a() + 'b' }",
        ),
      ],
      rt_async.drain,
    )
  assert classify(export(st, evaluated, "r")) == KStr("ab")
}

pub fn namespace_import_sees_the_module_object_test() {
  let assert #(Ok(evaluated), st) =
    evaluate(
      [
        #(
          "/main.js",
          "import * as ns from '/dep.js'; export const keys = Object.keys(ns).join(); export const tag = Object.prototype.toString.call(ns);",
        ),
        #("/dep.js", "export const b = 2; export const a = 1;"),
      ],
      rt_async.drain,
    )
  assert classify(export(st, evaluated, "keys")) == KStr("a,b")
  assert classify(export(st, evaluated, "tag")) == KStr("[object Module]")
}

pub fn json_module_default_export_test() {
  let assert #(Ok(evaluated), st) =
    evaluate(
      [
        #(
          "/main.js",
          "import data from '/data.json' with { type: 'json' };
           import * as ns from '/data.json' with { type: 'json' };
           export const r = data.x + ':' + Object.keys(ns) + ':' + (ns.default === data);",
        ),
        #("/data.json", "{ \"x\": 7 }"),
      ],
      rt_async.drain,
    )
  assert classify(export(st, evaluated, "r")) == KStr("7:default:true")
}

pub fn the_type_attribute_makes_a_distinct_module_test() {
  let assert #(Ok(evaluated), st) =
    evaluate(
      [
        #(
          "/main.js",
          "import js from '/m.js';
           import text from '/m.js' with { type: 'text' };
           export const r = js + ':' + typeof text + ':' + text.length;",
        ),
        #("/m.js", "export default 'js'"),
      ],
      rt_async.drain,
    )
  assert classify(export(st, evaluated, "r")) == KStr("js:string:19")
}

pub fn invalid_json_module_fails_to_load_test() {
  let #(resolve, load) = files([#("/bad.json", "{ nope }")])
  let assert Error(module.GraphError(graph.JsonParseFailed(..))) =
    module.compile_bundle(
      "/main.js",
      "import d from '/bad.json' with { type: 'json' };",
      resolve,
      load,
    )
}

pub fn unsupported_import_attribute_is_a_graph_error_test() {
  let #(resolve, load) = files([#("/m.js", "")])
  let assert Error(module.GraphError(graph.UnsupportedImportAttribute(key:, ..))) =
    module.compile_bundle(
      "/main.js",
      "import x from '/m.js' with { flavor: 'x' };",
      resolve,
      load,
    )
  assert key == "flavor"
}

pub fn a_thrown_body_is_an_evaluation_error_test() {
  let assert #(Error(module.EvaluationError(thrown)), st) =
    evaluate([#("/main.js", "throw new TypeError('nope')")], rt_async.drain)
  assert rt_inspect.format_error(st, thrown)
    |> string.starts_with("TypeError: nope")
  let assert Some(_) = registry.read_module_error(st, "/main.js")
}

pub fn top_level_await_settles_through_the_drain_test() {
  let assert #(Ok(evaluated), st) =
    evaluate(
      [
        #(
          "/main.js",
          "import { slow } from '/dep.js'; export const v = (await slow()) + (await 2);",
        ),
        #("/dep.js", "export async function slow() { await null; return 40 }"),
      ],
      rt_async.drain,
    )
  assert classify(export(st, evaluated, "v")) == KNum(JInt(42))
  assert registry.read_module_status(st, "/main.js") == Some(registry.Evaluated)
}

pub fn a_rejected_top_level_await_is_an_evaluation_error_test() {
  let assert #(Error(module.EvaluationError(thrown)), st) =
    evaluate(
      [#("/main.js", "await Promise.reject(new RangeError('late'))")],
      rt_async.drain,
    )
  assert rt_inspect.format_error(st, thrown)
    |> string.starts_with("RangeError: late")
}

pub fn top_level_await_without_a_drain_is_pending_test() {
  let #(resolve, load) = files([])
  let assert Ok(bundle) =
    module.compile_bundle(
      "/main.js",
      "export const v = await 7;",
      resolve,
      load,
    )
  let assert #(Ok(linked), st) = module.link_for_evaluation(agent(), bundle)
  let assert #(_, Error(module.EvaluationPending(promise)), st) =
    module.evaluate_linked_tracking(st, linked, rt_async.no_drain, set.new())
  let assert PromisePending(..) = rt_async.promise_data(st, promise).state
  assert registry.read_module_status(st, "/main.js")
    == Some(registry.Evaluating)
  let st = rt_async.drain(st)
  let assert PromiseFulfilled(_) = rt_async.promise_data(st, promise).state
  let ns = mk_object(module.entry_namespace_of(st, linked))
  let assert Some(v) = module.read_export(st, ns, "v")
  assert classify(v) == KNum(JInt(7))
}

pub fn a_never_settling_await_is_reported_test() {
  let assert #(Error(module.EvaluationError(thrown)), st) =
    evaluate([#("/main.js", "await new Promise(() => {})")], rt_async.drain)
  assert rt_inspect.format_error(st, thrown)
    |> string.contains("top-level await promise never settled")
}

fn run_script(st: Agent, source: String) -> Agent {
  let assert Ok(#(body, scopes)) = parser.parse_script(source)
  let assert Ok(template) = compiler.compile_script(body, scopes)
  let assert #(NormalCompletion(_), st) = entry.run_script(st, template)
  rt_async.drain(st)
}

fn global_string(st: Agent, name: String) -> String {
  let #(v, st) = rt_helpers.global(st, name)
  case classify(v) {
    KStr(s) -> s
    _ -> panic as { name <> " = " <> rt_inspect.describe(st, v) }
  }
}

pub fn dynamic_import_from_a_script_test() {
  let #(resolve, load) =
    files([
      #(
        "/lib.js",
        "import { n } from '/dep.js'; export const v = 'lib' + n; export default 1;",
      ),
      #("/dep.js", "export const n = 2;"),
    ])
  let st = import_hook.install(agent(), "/main.js", resolve, load)
  let st =
    run_script(
      st,
      "var out = 'unset';
       import('/lib.js').then(ns => { out = ns.v + ':' + ns.default + ':' + Object.keys(ns).join() })
         .catch(e => { out = 'rejected ' + e })",
    )
  assert global_string(st, "out") == "lib2:1:default,v"
  let st =
    run_script(
      st,
      "var same = 'unset';
       Promise.all([import('/lib.js'), import('/lib.js')]).then(([a, b]) => { same = String(a === b) })",
    )
  assert global_string(st, "same") == "true"
}

pub fn dynamic_import_with_a_type_attribute_test() {
  let #(resolve, load) = files([#("/data.json", "{ \"x\": [1, 2] }")])
  let st = import_hook.install(agent(), "/main.js", resolve, load)
  let st =
    run_script(
      st,
      "var out = 'unset', same = 'unset', untyped = 'unset';
       var json = { with: { type: 'json' } };
       import('/data.json', json).then(ns => { out = String(ns.default.x) });
       Promise.all([import('/data.json', json), import('/data.json', json)])
         .then(([a, b]) => { same = String(a === b) });
       import('/data.json').catch(e => { untyped = e.constructor.name });
       ",
    )
  assert global_string(st, "out") == "1,2"
  assert global_string(st, "same") == "true"
  assert global_string(st, "untyped") == "SyntaxError"
}

pub fn dynamic_import_of_a_throwing_module_rejects_every_time_test() {
  let #(resolve, load) = files([#("/bad.js", "throw new Error('boom')")])
  let st = import_hook.install(agent(), "/main.js", resolve, load)
  let st =
    run_script(
      st,
      "var first = 'unset', second = 'unset';
       import('/bad.js').catch(e => { first = e.message })
         .then(() => import('/bad.js')).catch(e => { second = e.message })",
    )
  assert global_string(st, "first") == "boom"
  assert global_string(st, "second") == "boom"
}

pub fn dynamic_import_of_a_top_level_await_module_test() {
  let #(resolve, load) =
    files([#("/tla.js", "export const v = await Promise.resolve('waited');")])
  let st = import_hook.install(agent(), "/main.js", resolve, load)
  let st =
    run_script(
      st,
      "var out = 'unset'; import('/tla.js').then(ns => { out = ns.v })",
    )
  assert global_string(st, "out") == "waited"
  assert registry.read_pending_promise(st, "/tla.js") == option.None
  assert registry.read_module_status(st, "/tla.js") == Some(registry.Evaluated)
}

pub fn nested_dynamic_import_resolves_against_the_importing_module_test() {
  let load = fn(resolved, _attributes) {
    case resolved {
      "/dir/outer.js" ->
        Ok(loader.SourceText("export const inner = import('./inner.js');"))
      "/dir/inner.js" -> Ok(loader.SourceText("export const where = 'inner';"))
      _ -> Error(loader.LoadNotFound)
    }
  }
  let resolve = fn(raw: String, referrer: String) {
    rt_helpers.record(#(raw, referrer))
    case raw, referrer {
      "./outer.js", "/main.js" -> Ok("/dir/outer.js")
      "./inner.js", "/dir/outer.js" -> Ok("/dir/inner.js")
      _, _ -> Error(loader.ResolveNotFound)
    }
  }
  let st = import_hook.install(agent(), "/main.js", resolve, load)
  let st =
    run_script(
      st,
      "var out = 'unset';
       import('./outer.js').then(ns => ns.inner).then(ns => { out = ns.where })
         .catch(e => { out = 'rejected ' + e })",
    )
  assert global_string(st, "out") == "inner"
  let requests: List(#(String, String)) = rt_helpers.recorded()
  assert list.contains(requests, #("./inner.js", "/dir/outer.js"))
}

pub fn import_defer_links_without_evaluating_test() {
  let #(resolve, load) =
    files([#("/lazy.js", "globalThis.ran = 'yes'; export const v = 1;")])
  let st = import_hook.install(agent(), "/main.js", resolve, load)
  let st =
    run_script(
      st,
      "var ran = 'no', before = 'unset', v = 'unset', after = 'unset';
       import.defer('/lazy.js').then(ns => { before = ran; v = String(ns.v); after = ran })",
    )
  assert global_string(st, "before") == "no"
  assert global_string(st, "v") == "1"
  assert global_string(st, "after") == "yes"
}

pub fn import_defer_with_a_type_attribute_test() {
  let #(resolve, load) = files([#("/data.json", "{ \"x\": 3 }")])
  let st = import_hook.install(agent(), "/main.js", resolve, load)
  let st =
    run_script(
      st,
      "var out = 'unset', untyped = 'unset', bad = 'unset', sync = 'unset';
       import.defer('/data.json', { with: { type: 'json' } },)
         .then(ns => { out = ns[Symbol.toStringTag] + ':' + ns.default.x });
       import.defer('/data.json').catch(e => { untyped = e.constructor.name });
       import.defer('/data.json', { with: { as: 'json' } }).catch(e => { bad = e.constructor.name });
       try { import.defer('/data.json', (() => { throw 'thrown' })()) } catch (e) { sync = e }
       ",
    )
  assert global_string(st, "out") == "Deferred Module:3"
  assert global_string(st, "untyped") == "SyntaxError"
  assert global_string(st, "bad") == "TypeError"
  assert global_string(st, "sync") == "thrown"
}

// a host may serve source text for a typed request; its imports resolve by path
pub fn typed_source_module_resolves_imports_against_its_path_test() {
  let load = fn(resolved, attributes) {
    case resolved, loader.module_type(attributes) {
      "/dir/gen.js", Some("macro") ->
        Ok(loader.SourceText("export { where } from './sib.js';"))
      "/dir/sib.js", None ->
        Ok(loader.SourceText("export const where = 'sib';"))
      _, _ -> Error(loader.LoadNotFound)
    }
  }
  let resolve = fn(raw: String, referrer: String) {
    case raw, referrer {
      "./dir/gen.js", "/main.js" -> Ok("/dir/gen.js")
      "./sib.js", "/dir/gen.js" -> Ok("/dir/sib.js")
      _, _ -> Error(loader.ResolveNotFound)
    }
  }
  let assert Ok(bundle) =
    module.compile_bundle(
      "/main.js",
      "export { where } from './dir/gen.js' with { type: 'macro' };",
      resolve,
      load,
    )
  let assert #(Ok(evaluated), st) =
    module.evaluate_bundle(agent(), bundle, rt_async.drain)
  assert classify(export(st, evaluated, "where")) == KStr("sib")
}

pub fn dynamic_import_after_top_level_await_keeps_the_module_referrer_test() {
  let load = fn(resolved, _attributes) {
    case resolved {
      "/dir/dep.js" ->
        Ok(loader.SourceText("await null; export const p = import('./sib.js');"))
      "/dir/sib.js" -> Ok(loader.SourceText("export const where = 'sib';"))
      _ -> Error(loader.LoadNotFound)
    }
  }
  let resolve = fn(raw: String, referrer: String) {
    rt_helpers.record(#(raw, referrer))
    case raw, referrer {
      "./dir/dep.js", "/main.js" -> Ok("/dir/dep.js")
      "./sib.js", "/dir/dep.js" -> Ok("/dir/sib.js")
      _, _ -> Error(loader.ResolveNotFound)
    }
  }
  let st = import_hook.install(agent(), "/main.js", resolve, load)
  let assert Ok(bundle) =
    module.compile_bundle(
      "/main.js",
      "import { p } from './dir/dep.js';
       export let out = 'unset';
       p.then(ns => { out = ns.where }, e => { out = 'rejected ' + e });",
      resolve,
      load,
    )
  let assert #(Ok(evaluated), st) =
    import_hook.evaluate_bundle_with_registry(st, bundle, rt_async.drain)
  let st = rt_async.drain(st)
  assert classify(export(st, evaluated, "out")) == KStr("sib")
  let requests: List(#(String, String)) = rt_helpers.recorded()
  assert list.contains(requests, #("./sib.js", "/dir/dep.js"))
}

pub fn dynamic_import_survives_a_non_extensible_global_test() {
  let #(resolve, load) = files([#("/lib.js", "export const v = 'lib';")])
  let st = import_hook.install(agent(), "/main.js", resolve, load)
  let st =
    run_script(
      st,
      "var out = 'unset';
       Object.preventExtensions(globalThis);
       import('/lib.js').then(ns => { out = ns.v }, e => { out = 'rejected ' + e })",
    )
  assert global_string(st, "out") == "lib"
}

pub fn static_module_survives_a_frozen_global_test() {
  let st = run_script(agent(), "Object.freeze(globalThis)")
  let #(resolve, load) = files([])
  let assert Ok(bundle) =
    module.compile_bundle("/main.js", "export const v = 1;", resolve, load)
  let assert #(Ok(evaluated), st) =
    module.evaluate_bundle(st, bundle, rt_async.drain)
  assert classify(export(st, evaluated, "v")) == KNum(JInt(1))
}

// the import job must keep its capability alive across gc
pub fn dynamic_import_survives_collection_during_the_body_test() {
  let #(resolve, load) = files([#("/lib.js", churning_module("lib"))])
  let st = import_hook.install(small_gc_agent(), "/main.js", resolve, load)
  let st =
    run_script(
      st,
      "var out = 'unset';
       import('/lib.js').then(ns => { out = ns.v }, e => { out = 'rejected ' + e })",
    )
  assert global_string(st, "out") == "lib300300"
}

pub fn dynamic_import_of_a_tla_module_survives_collection_test() {
  let #(resolve, load) =
    files([#("/tla.js", churning_module("tla") <> "\nawait null;")])
  let st = import_hook.install(small_gc_agent(), "/main.js", resolve, load)
  let st =
    run_script(
      st,
      "var out = 'unset';
       import('/tla.js').then(ns => { out = ns.v }, e => { out = 'rejected ' + e })",
    )
  assert global_string(st, "out") == "tla300300"
}

pub fn import_defer_with_an_async_dep_survives_collection_test() {
  let #(resolve, load) =
    files([
      #(
        "/lazy.js",
        "import { v as d } from '/dep.js'; export const v = 'lazy:' + d;",
      ),
      #("/dep.js", churning_module("dep") <> "\nawait null;"),
    ])
  let st = import_hook.install(small_gc_agent(), "/main.js", resolve, load)
  let st =
    run_script(
      st,
      "var v = 'unset';
       import.defer('/lazy.js').then(ns => { v = String(ns.v) }, e => { v = 'rejected ' + e })",
    )
  assert global_string(st, "v") == "lazy:dep300300"
}

pub fn rejected_import_promise_reports_nothing_uncaught_test() {
  let st = agent()
  let #(p, st) =
    dynamic_import.import_call(
      st,
      None,
      types.mk_string("/x.js"),
      types.mk_undefined(),
    )
  let st = rt_helpers.end_turn(st, [p])
  let assert Some(h) = rt_async.as_promise(st, p)
  let assert PromiseRejected(_) = rt_async.promise_data(st, h).state
}

fn alone(name: String, source: String) -> module.CompiledModule {
  let origin = UnitOrigin(name:, first_line: 1, referrer: name)
  let assert Ok(#(compiled, requests)) =
    module.compile_alone(specifier.resolved(name), origin, source)
  // every request in these tests names its module outright
  list.map(requests, fn(request) {
    #(
      request,
      specifier.resolved(specifier.raw_text(request.request.specifier)),
    )
  })
  |> module.joined(compiled, _)
}

pub fn a_host_can_run_linked_modules_in_its_own_order_test() {
  let modules =
    list.map(
      [
        #("/main.js", "import { v } from '/dep.js';\nexport const got = v;"),
        #(
          "/dep.js",
          "export let v = 'early';\nconst wait = Promise.resolve();\nawait wait;\nv = 'late';",
        ),
      ],
      fn(file) { #(file.0, module.SourceModule(alone(file.0, file.1))) },
    )
  let bundle =
    module.ModuleBundle(entry: "/main.js", modules: dict.from_list(modules))
  let assert #(Ok(linked), st) = module.link_for_evaluation(agent(), bundle)
  let bodies = module.bodies(linked)
  let assert Ok(main) = dict.get(bodies, "/main.js")
  let assert Ok(dep) = dict.get(bodies, "/dep.js")

  let assert #(module.BodyPending(promise:, waiting:), st) =
    module.run_body(st, dep, rt_async.no_drain)
  assert module.waiting_line(st, waiting) == Some(3)
  let st = rt_async.drain(st)
  assert module.waiting_line(st, waiting) == None
  let assert PromiseFulfilled(_) = rt_async.promise_data(st, promise).state

  let assert #(module.BodyReturned(_), st) =
    module.run_body(st, main, rt_async.no_drain)
  let namespace = mk_object(module.entry_namespace_of(st, linked))
  let assert Some(got) = module.read_export(st, namespace, "got")
  assert classify(got) == KStr("late")
}

pub fn import_source_binds_what_the_host_joins_it_with_test() {
  let origin = UnitOrigin(name: "/main.js", first_line: 1, referrer: "/main.js")
  let source =
    "import source dep from '/dep.js';\nimport { v } from '/dep.js';\nexport { dep };\nexport const got = dep + v;"
  let assert Ok(#(compiled, [of_source, of_module])) =
    module.compile_alone(specifier.resolved("/main.js"), origin, source)
  assert specifier.is_source(of_source.request)
  assert !specifier.is_source(of_module.request)
  let main =
    module.joined(compiled, [
      #(of_source, specifier.resolved("source of /dep.js")),
      #(of_module, specifier.resolved("/dep.js")),
    ])
  let host = fn(name, value) {
    module.SyntheticModule(module.HostModule([#(name, types.mk_string(value))]))
  }
  let bundle =
    module.ModuleBundle(
      entry: "/main.js",
      modules: dict.from_list([
        #("/main.js", module.SourceModule(main)),
        #("/dep.js", host("v", " ran")),
        #("source of /dep.js", host("default", "text")),
      ]),
    )
  let assert #(Ok(linked), st) = module.link_for_evaluation(agent(), bundle)
  let assert Ok(body) = dict.get(module.bodies(linked), "/main.js")
  let assert #(module.BodyReturned(_), st) =
    module.run_body(st, body, rt_async.no_drain)
  let namespace = mk_object(module.entry_namespace_of(st, linked))
  let assert Some(got) = module.read_export(st, namespace, "got")
  assert classify(got) == KStr("text ran")
  let assert Some(dep) = module.read_export(st, namespace, "dep")
  assert classify(dep) == KStr("text")
}

pub fn a_module_that_threw_is_named_in_the_stack_test() {
  let assert #(Ok(linked), st) =
    module.link_for_evaluation(
      agent(),
      module.ModuleBundle(
        entry: "/bad.js",
        modules: dict.from_list([
          #(
            "/bad.js",
            module.SourceModule(alone(
              "/bad.js",
              "const fail = () => {\n  throw new Error('no');\n};\nfail();",
            )),
          ),
        ]),
      ),
    )
  let assert Ok(body) = dict.get(module.bodies(linked), "/bad.js")
  let assert #(module.BodyThrew(thrown), st) =
    module.run_body(st, body, rt_async.no_drain)
  assert string.starts_with(
    rt_inspect.format_error(st, thrown),
    "Error: no\n    at fail (/bad.js:2)\n    at /bad.js:4",
  )
}

pub fn import_meta_is_one_empty_object_unless_the_host_says_more_test() {
  let source =
    "const same = () => import.meta;
     export const v = String([same() === import.meta, Object.getPrototypeOf(import.meta), Object.keys(import.meta).length]);"
  use source <- list.each([source, long(source)])
  let #(resolve, load) = loader.no_imports()
  let assert Ok(bundle) =
    module.compile_bundle("/main.js", source, resolve, load)
  let assert #(Ok(evaluated), st) =
    module.evaluate_bundle(agent(), bundle, rt_async.no_drain)
  assert classify(export(st, evaluated, "v")) == KStr("true,,0")
}

// more text than a module may have and still be compiled whole
fn long(source: String) -> String {
  source <> "\n//" <> string.repeat(" and more", 500)
}

fn waiting_functions(compiled: module.CompiledModule) -> Int {
  use op <- list.count(tuple_array.to_list(compiled.template.bytecode))
  case op {
    opcode.MakeLazyClosure(..) -> True
    _ -> False
  }
}

pub fn the_functions_of_a_long_module_wait_for_their_first_calls_test() {
  let source =
    "export function used(a) { /* long enough to be worth leaving for later */ return a; }
     export const unused = (a) => { /* long enough to be worth leaving for later */ return a; };"
  assert waiting_functions(alone("/short.js", source)) == 0
  assert waiting_functions(alone("/long.js", long(source))) == 2
}

pub fn a_waiting_function_is_callable_before_its_module_runs_test() {
  let assert #(Ok(evaluated), st) =
    evaluate(
      [
        #(
          "/a.js",
          long(
            "import { early } from '/b.js'; import { n } from '/n.js';
             export let count = 0;
             export function a(by) { const add = () => { count += by; return [count, n]; }; return add(); }
             export class C { #v = 1; get v() { const read = () => { /* long enough to wait */ return this.#v + count; }; return read(); } }
             export const r = [...early, ...a(2), new C().v].join();",
          ),
        ),
        #(
          "/b.js",
          "import { a } from '/a.js';
           export let early; try { early = a(1); } catch (e) { early = [e.name]; }",
        ),
        #("/n.js", "export const n = 'n';"),
      ],
      rt_async.drain,
    )
  // count is not there yet for the first call
  assert classify(export(st, evaluated, "r")) == KStr("ReferenceError,2,n,3")
}

pub fn a_waiting_function_has_its_text_after_collections_test() {
  let #(resolve, load) =
    files([
      #(
        "/main.js",
        "import { later } from '/dep.js'; export const r = later();",
      ),
      #(
        "/dep.js",
        long(churning_module("x"))
          <> "\nexport const later = () => { /* long enough to be worth leaving for later */ return v; };",
      ),
    ])
  let assert Ok(source) = load("/main.js", [])
  let assert loader.SourceText(source) = source
  let assert Ok(bundle) =
    module.compile_bundle("/main.js", source, resolve, load)
  let assert #(Ok(evaluated), st) =
    module.evaluate_bundle(small_gc_agent(), bundle, rt_async.drain)
  assert classify(export(st, evaluated, "r")) == KStr("x300300")
}

pub fn a_long_module_s_lines_and_syntax_errors_stay_the_same_test() {
  let source =
    "export function bad() {\n  /* long enough to be worth leaving for later */\n  throw new Error('no');\n}\nbad();"
  let assert #(Error(module.EvaluationError(thrown)), st) =
    evaluate([#("/bad.js", long(source))], rt_async.drain)
  assert string.starts_with(
    rt_inspect.format_error(st, thrown),
    "Error: no\n    at bad (/bad.js:3)\n    at /bad.js:5",
  )
  let #(resolve, load) = loader.no_imports()
  let broken =
    "function f() { /* long enough to be left for later */ let a; let a; }"
  let message = fn(source) {
    let assert Error(error) =
      module.compile_bundle("/m.js", source, resolve, load)
    module.format_compile_bundle_error(error)
  }
  assert message(long(broken)) == message(broken)
}
