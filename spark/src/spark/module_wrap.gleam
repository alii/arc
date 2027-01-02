import arc/bytecode/error_kind.{SyntaxError}
import arc/host.{type Context, type HostMethod, HostMethod}
import arc/module
import arc/module/graph
import arc/module/specifier
import arc/module/summary
import arc/parser
import arc/rt/async as rt_async
import arc/rt/js_string
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Handle, type JsVal, HostFnEntry, KStr, ModuleNamespace,
  SObject, UnitOrigin, classify, mk_bool, mk_int, mk_object, mk_string,
  mk_undefined,
}
import arc/rt/val as rt_val
import gleam/bit_array
import gleam/dict
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string
import spark/builtin.{type Builtin, Builtin}
import spark/js
import spark/natives.{in_realm, text, texts, whole}
import spark/syntax.{AsFunctionBody, AsModule, AsScript}

/// what node's loader of es modules stands on: single modules that arc
/// compiles, links and runs when node says so
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:module_wrap",
    source: js.module_wrap,
    natives: fn(_io) { natives(host.new_brand()) },
    dependencies: ["spark:internal", "node:path", "node:buffer"],
    optional: [],
    exports: [],
    globals: [],
  )
}

// what a js object that stands for a module holds
type Held {
  Compiled(module: module.CompiledModule, requests: List(summary.ModuleRequest))
  Ready(body: module.Body)
  /// a body that ran up to a top-level await
  Waiting(at: Handle)
}

fn natives(brand: host.Brand(Held)) -> List(HostMethod(host)) {
  [
    // a key of its own, what stack traces call it and its first line, its source
    // and the realm it's for
    HostMethod("compile", 5, fn(ctx, args, _this) {
      use key, ctx <- text(ctx, args, 0)
      use name, ctx <- text(ctx, args, 1)
      use first_line, ctx <- whole(ctx, args, 2)
      use source, ctx <- text(ctx, args, 3)
      use realm, ctx <- whole(ctx, args, 4)
      let origin = UnitOrigin(name:, first_line:, referrer: key)
      case module.compile_alone(specifier.resolved(key), origin, source) {
        Error(error) -> {
          use agent <- in_realm(ctx, realm)
          syntax_error(agent, error)
        }
        Ok(#(compiled, requests)) -> {
          let #(held, ctx) = hold(ctx, brand, Compiled(compiled, requests))
          let #(meta, asked) = list.partition(requests, is_meta)
          let #(asked, ctx) = arrays(ctx, asked, request_values)
          let tla = mk_bool(compiled.has_tla)
          let #(all, ctx) =
            host.array(ctx, [held, tla, mk_bool(meta != []), asked])
          #(Ok(all), ctx)
        }
      }
    }),
    // the realm they're for, then four values for each module of a graph: its
    // key, then either what compile gave, the names a synthetic module exports or
    // the namespace of one that is linked already, then the keys of the modules
    // it asks for, and import.meta. Gives back each one's namespace and what
    // `run` takes
    HostMethod("link", 1, fn(ctx, args, _this) {
      use realm, ctx <- whole(ctx, args, 0)
      let evaluate = host.arg_at(args, 1)
      let modules = list.drop(args, 2)
      case parts(ctx, brand, modules, []) {
        None -> host.type_error(ctx, "not a module")
        Some(parts) -> {
          use agent <- in_realm(ctx, realm)
          let #(result, ctx) =
            link(host.Context(..ctx, agent:), brand, parts, evaluate)
          #(result, ctx.agent)
        }
      }
    }),
    // runs a module in a realm. If it waits at a top-level await, gives a promise
    // and what `line` takes
    HostMethod("run", 2, fn(ctx, args, _this) {
      use realm, ctx <- whole(ctx, args, 1)
      case held(ctx, brand, host.arg_at(args, 0)) {
        Some(Ready(body:)) -> {
          let #(outcome, ctx) = {
            use agent <- in_realm(ctx, realm)
            module.run_body(agent, body, rt_async.no_drain)
          }
          case outcome {
            module.BodyReturned(_) -> #(Ok(mk_undefined()), ctx)
            module.BodyThrew(thrown) -> #(Error(thrown), ctx)
            module.BodyPending(promise:, waiting:) -> {
              let #(waiting, ctx) = hold(ctx, brand, Waiting(at: waiting))
              let #(both, ctx) = host.array(ctx, [mk_object(promise), waiting])
              #(Ok(both), ctx)
            }
          }
        }
        Some(Compiled(..)) | Some(Waiting(..)) | None ->
          host.type_error(ctx, "not a linked module")
      }
    }),
    // the line of the await where it waits, if it still does
    HostMethod("line", 1, fn(ctx, args, _this) {
      let line = case held(ctx, brand, host.arg_at(args, 0)) {
        Some(Waiting(at:)) -> module.waiting_line(ctx.agent, at)
        Some(Compiled(..)) | Some(Ready(..)) | None -> None
      }
      #(Ok(option.map(line, mk_int) |> option.unwrap(mk_undefined())), ctx)
    }),
    // the number of the realm that asks
    HostMethod("realm", 0, fn(ctx, _args, _this) {
      #(Ok(mk_int(ctx.agent.realm.id)), ctx)
    }),
    // where the first thing is that makes a source invalid: its line and how
    // far into that it is, both from 0. Nothing if it's valid. After the source
    // come what it was to be and the names of a function's parameters
    HostMethod("mistake", 3, fn(ctx, args, _this) {
      use source, ctx <- text(ctx, args, 0)
      use goal, ctx <- text(ctx, args, 1)
      use parameters, ctx <- texts(ctx, args, 2)
      let goal = case goal {
        "module" -> AsModule
        "function" -> AsFunctionBody(parameters)
        _ -> AsScript
      }
      case syntax.first_error(source, goal) {
        None -> #(Ok(mk_undefined()), ctx)
        Some(error) -> {
          let before =
            bit_array.from_string(source)
            |> bit_array.slice(0, error.pos)
            |> result.try(bit_array.to_string)
            |> result.unwrap("")
          let lines = string.split(before, "\n")
          let column = list.last(lines) |> result.unwrap("")
          let #(place, ctx) =
            host.array(ctx, [
              mk_int(list.length(lines) - 1),
              mk_int(js_string.length(mk_string(column))),
            ])
          #(Ok(place), ctx)
        }
      }
    }),
    HostMethod("setExport", 3, fn(ctx, args, _this) {
      use name, ctx <- text(ctx, args, 1)
      let box =
        namespace(ctx, host.arg_at(args, 0))
        |> option.then(fn(found) {
          dict.get(found.1, name) |> option.from_result
        })
      case box {
        None -> host.type_error(ctx, "no such export")
        Some(box) -> {
          let agent = rt_store.box_set(ctx.agent, box, host.arg_at(args, 2))
          #(Ok(mk_undefined()), host.Context(..ctx, agent:))
        }
      }
    }),
    // what import() calls, with the realm it's in, the specifier, who asks, the phase, two values
    // that only an import.defer has, and the attributes' names and values. It
    // gives a promise
    HostMethod("onImport", 1, fn(ctx, args, _this) {
      let callback = host.arg_at(args, 0)
      let hook =
        HostFnEntry(call: fn(agent, args, this, _new_target) {
          let #(result, ctx) =
            host.from_agent(agent, brand)
            |> host.call(callback, this, [mk_int(agent.realm.id), ..args])
          #(result, ctx.agent)
        })
      let agent = ctx.agent
      let agent =
        types.StoreMeta(..agent.store.meta, import_hook: Some(hook))
        |> rt_store.with_meta(agent, _)
      #(Ok(mk_undefined()), host.Context(..ctx, agent:))
    }),
    // runs a script. Its name is what stack traces call it, and what import()
    // in it asks for modules as
    HostMethod("evaluate", 2, fn(ctx, args, _this) {
      use source, ctx <- text(ctx, args, 0)
      use name, ctx <- text(ctx, args, 1)
      host.eval(ctx, source, UnitOrigin(name:, first_line: 1, referrer: name))
    }),
    // makes a function out of the text of its body, a name as for evaluate, and
    // the names of its parameters
    HostMethod("compileFunction", 3, fn(ctx, args, _this) {
      use source, ctx <- text(ctx, args, 0)
      use name, ctx <- text(ctx, args, 1)
      use parameters, ctx <- texts(ctx, args, 2)
      let origin = UnitOrigin(name:, first_line: 1, referrer: name)
      host.compile_function(ctx, source, parameters, origin)
    }),
  ]
}

fn syntax_error(
  agent: Agent,
  error: module.CompileBundleError,
) -> #(Result(JsVal, JsVal), Agent) {
  let message = case error {
    module.GraphError(graph.ParseFailed(error:, ..)) ->
      parser.error_to_string(error)
    _ -> module.compile_bundle_error_message(error)
  }
  let #(error, agent) = rt_val.new_error(agent, SyntaxError, message)
  #(Error(error), agent)
}

fn is_meta(request: summary.ModuleRequest) -> Bool {
  specifier.raw_text(request.request.specifier) == summary.import_meta
}

// what it asks for, how, and its attributes' names and values
fn request_values(request: summary.ModuleRequest) -> List(JsVal) {
  let phase = case request.phase, specifier.is_source(request.request) {
    _, True -> "source"
    summary.Evaluation, False -> "evaluation"
    summary.Deferred, False -> "defer"
  }
  let attributes =
    list.flat_map(request.request.attributes, fn(attribute) {
      [mk_string(attribute.key), mk_string(attribute.value)]
    })
  let specifier = specifier.raw_text(request.request.specifier)
  [mk_string(specifier), mk_string(phase), ..attributes]
}

fn arrays(
  ctx: Context(host),
  items: List(a),
  values: fn(a) -> List(JsVal),
) -> #(JsVal, Context(host)) {
  let #(ctx, items) =
    list.map_fold(items, ctx, fn(ctx, item) {
      let #(array, ctx) = host.array(ctx, values(item))
      #(ctx, array)
    })
  host.array(ctx, items)
}

fn hold(
  ctx: Context(host),
  brand: host.Brand(Held),
  value: Held,
) -> #(JsVal, Context(host)) {
  let #(object, held) =
    host.from_agent(ctx.agent, brand) |> host.alloc_host_object(value, None)
  #(object, host.Context(..ctx, agent: held.agent))
}

fn held(
  ctx: Context(host),
  brand: host.Brand(Held),
  value: JsVal,
) -> Option(Held) {
  host.from_agent(ctx.agent, brand) |> host.read_host(value)
}

fn namespace(
  ctx: Context(host),
  value: JsVal,
) -> Option(#(Handle, dict.Dict(String, Handle))) {
  use handle <- option.then(rt_val.handle_of(value))
  case rt_store.cell_get(ctx.agent, handle) {
    SObject(kind: ModuleNamespace(exports:), ..) -> Some(#(handle, exports))
    _ -> None
  }
}

// one module of a graph that is about to be linked
type Part {
  Source(
    key: String,
    compiled: module.CompiledModule,
    meta: List(#(String, module.BundleModule)),
  )
  Synthetic(key: String, names: List(String))
  Linked(
    key: String,
    namespace: Handle,
    deferred: Option(Handle),
    names: List(String),
  )
}

fn parts(
  ctx: Context(host),
  brand: host.Brand(Held),
  args: List(JsVal),
  found: List(Part),
) -> Option(List(Part)) {
  case args {
    [] -> Some(list.reverse(found))
    [key, what, asked, meta, deferred, ..rest] -> {
      use part <- option.then(part(ctx, brand, key, what, asked, meta, deferred))
      parts(ctx, brand, rest, [part, ..found])
    }
    _ -> None
  }
}

fn part(
  ctx: Context(host),
  brand: host.Brand(Held),
  key: JsVal,
  what: JsVal,
  asked: JsVal,
  meta: JsVal,
  deferred: JsVal,
) -> Option(Part) {
  use key <- option.then(string(key))
  use asked <- option.then(string(asked))
  use <- option.lazy_or(
    string(what)
    |> option.map(fn(names) { Synthetic(key:, names: natives.ended(names)) }),
  )
  use <- option.lazy_or(
    namespace(ctx, what)
    |> option.map(fn(found) {
      let deferred = rt_val.handle_of(deferred)
      Linked(key:, namespace: found.0, deferred:, names: dict.keys(found.1))
    }),
  )
  case held(ctx, brand, what) {
    Some(Compiled(module:, requests:)) -> {
      let meta_key = summary.import_meta <> ":" <> key
      let #(metas, others) = list.partition(requests, is_meta)
      let edges =
        list.map(metas, fn(request) { #(request, meta_key) })
        |> list.append(list.zip(others, natives.ended(asked)))
        |> list.map(fn(edge) { #(edge.0, specifier.resolved(edge.1)) })
      let meta = case metas {
        [] -> []
        _ -> [#(meta_key, synthetic([#("default", meta)]))]
      }
      Some(Source(key:, compiled: module.joined(module, edges), meta:))
    }
    Some(Ready(..)) | Some(Waiting(..)) | None -> None
  }
}

fn string(value: JsVal) -> Option(String) {
  case classify(value) {
    KStr(text) -> Some(text)
    _ -> None
  }
}

fn synthetic(exports: List(#(String, JsVal))) -> module.BundleModule {
  module.SyntheticModule(module.HostModule(exports:))
}

fn link(
  ctx: Context(host),
  brand: host.Brand(Held),
  parts: List(Part),
  evaluate: JsVal,
) -> #(Result(JsVal, JsVal), Context(host)) {
  let undefined = list.map(_, fn(name) { #(name, mk_undefined()) })
  let modules =
    list.flat_map(parts, fn(part) {
      case part {
        Source(key:, compiled:, meta:) -> [
          #(key, module.SourceModule(compiled)),
          ..meta
        ]
        Synthetic(key:, names:) | Linked(key:, names:, ..) -> [
          #(key, synthetic(undefined(names))),
        ]
      }
    })
  let linked =
    list.filter_map(parts, fn(part) {
      case part {
        Linked(key:, namespace:, ..) -> Ok(#(key, namespace))
        _ -> Error(Nil)
      }
    })
  let deferred =
    list.filter_map(parts, fn(part) {
      case part {
        Linked(key:, deferred: Some(deferred), ..) -> Ok(#(key, deferred))
        _ -> Error(Nil)
      }
    })
  let evaluate = fn(agent, key) {
    let #(result, ctx) =
      host.from_agent(agent, brand)
      |> host.call(evaluate, mk_undefined(), [mk_string(key)])
    case result {
      Ok(_) -> ctx.agent
      Error(thrown) -> rt_store.throw(ctx.agent, thrown)
    }
  }
  let bundle = module.ModuleBundle(entry: "", modules: dict.from_list(modules))
  let #(result, agent) =
    module.link_for_evaluation_reusing(
      ctx.agent,
      bundle,
      dict.from_list(linked),
      dict.from_list(deferred),
      Some(evaluate),
    )
  let ctx = host.Context(..ctx, agent:)
  case result {
    Error(thrown) -> #(Error(thrown), ctx)
    Ok(bundle) -> {
      let object = fn(found, key) {
        dict.get(found, key)
        |> result.map(mk_object)
        |> result.unwrap(mk_undefined())
      }
      let namespaces =
        dict.from_list(module.linked_namespaces(ctx.agent, bundle))
      let deferred =
        dict.from_list(module.linked_deferred_namespaces(ctx.agent, bundle))
      let bodies = module.bodies(bundle)
      let #(ctx, values) =
        list.map_fold(parts, ctx, fn(ctx, part) {
          let namespace = object(namespaces, part.key)
          let deferred = object(deferred, part.key)
          case part, dict.get(bodies, part.key) {
            Source(..), Ok(body) -> {
              let #(body, ctx) = hold(ctx, brand, Ready(body:))
              #(ctx, [namespace, body, deferred])
            }
            _, _ -> #(ctx, [namespace, mk_undefined(), deferred])
          }
        })
      let #(array, ctx) = host.array(ctx, list.flatten(values))
      #(Ok(array), ctx)
    }
  }
}
