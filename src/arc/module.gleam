import arc/bytecode/error_kind.{SyntaxError, TypeError}
import arc/bytecode/key.{named}
import arc/bytecode/opcode
import arc/compiler.{type ExportSeed}
import arc/internal/tuple_array.{type TupleArray}
import arc/interp/entry
import arc/interp/frames
import arc/interp/lazy
import arc/interp/safepoint
import arc/interp/state.{type State, Frame, Outermost, State}
import arc/module/graph
import arc/module/linkable
import arc/module/loader.{type ModuleSource}
import arc/module/registry
import arc/module/specifier
import arc/module/summary
import arc/parser
import arc/rt/async.{type Drain} as rt_async
import arc/rt/builtins/json
import arc/rt/builtins/reflect as b_reflect
import arc/rt/builtins/uint8_codec
import arc/rt/bytecode.{type FuncTemplate}
import arc/rt/call as rt_call
import arc/rt/closure as rt_closure
import arc/rt/gc as rt_gc
import arc/rt/inspect as rt_inspect
import arc/rt/integrity
import arc/rt/obj as rt_obj
import arc/rt/prop_map
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Handle, type JsVal, type ReflectNative, type UnitOrigin,
  Immutable, KHandle, KStr, KTdz, ModuleNamespace, NoElements, PromiseFulfilled,
  PromisePending, PromiseRejected, ProxyObj, ReflectDefineProperty,
  ReflectDeleteProperty, ReflectGet, ReflectGetOwnPropertyDescriptor, ReflectHas,
  ReflectOwnKeys, SAsyncContext, SBox, SObject, StepAwait, StepReturn, StepThrow,
  StepYield, StringKey, UnitOrigin, classify, mk_object, mk_string, mk_tdz,
  mk_undefined,
}
import arc/rt/val as rt_val
import gleam/bool
import gleam/dict.{type Dict}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set.{type Set}
import gleam/string

pub type CompiledModule {
  CompiledModule(
    specifier: specifier.Resolved,
    origin: UnitOrigin,
    template: FuncTemplate,
    // what the functions left for their first calls compile from
    text: Option(types.UnitText),
    import_bindings: List(#(specifier.Request, List(summary.ImportBinding))),
    export_entries: List(summary.ExportEntry),
    export_names: Dict(String, Int),
    specifier_map: specifier.SpecifierMap,
    requested_modules: List(RequestedModule),
    export_seeds: Dict(String, ExportSeed),
    hoisted_funcs: List(#(String, opcode.Op)),
    has_tla: Bool,
  )
}

pub type RequestedModule {
  RequestedModule(specifier: specifier.Resolved, phase: summary.Phase)
}

pub type HostModule {
  HostModule(exports: List(#(String, JsVal)))
}

pub type BundleModule {
  SourceModule(compiled: CompiledModule)
  SyntheticModule(host: HostModule)
  // createdefaultexportsyntheticmodule: the only export is default
  DefaultExportModule(
    specifier: specifier.Resolved,
    default_export: graph.DefaultExport,
  )
}

pub type ModuleBundle {
  ModuleBundle(entry: String, modules: Dict(String, BundleModule))
}

fn with_source_module(
  bundle_module: BundleModule,
  default: a,
  k: fn(CompiledModule) -> a,
) -> a {
  case bundle_module {
    SourceModule(compiled) -> k(compiled)
    SyntheticModule(_) | DefaultExportModule(..) -> default
  }
}

pub fn source_specifiers(bundle: ModuleBundle) -> List(String) {
  use acc, spec, bundle_module <- dict.fold(bundle.modules, [])
  use _compiled <- with_source_module(bundle_module, acc)
  [spec, ..acc]
}

pub type CompileBundleError {
  GraphError(error: graph.GraphError)
  CompileError(specifier: String, error: compiler.CompileError)
}

pub type ModuleError {
  NotInBundle(specifier: String)
  EvaluationError(value: JsVal)
  EvaluationPending(promise: Handle)
}

const tla_never_settled_message =
  "module evaluation never completed: top-level await promise never settled"

pub fn compile_bundle_error_message(err: CompileBundleError) -> String {
  case err {
    GraphError(error: graph.ParseFailed(resolved, parse_error)) ->
      "SyntaxError in "
      <> specifier.describe(resolved)
      <> ": "
      <> parser.error_to_string(parse_error)
    GraphError(error: graph.JsonParseFailed(resolved, message)) ->
      "SyntaxError in " <> specifier.describe(resolved) <> ": " <> message
    GraphError(error: graph.UnsupportedImportAttribute(raw, referrer, key)) ->
      "Import attribute '"
      <> key
      <> "' is not supported, importing '"
      <> specifier.raw_text(raw)
      <> "' from "
      <> specifier.describe(referrer)
    GraphError(error: graph.ResolveFailed(raw, referrer, error)) ->
      loader.resolve_failure_message(
        specifier.raw_text(raw),
        specifier.resolved_path(referrer),
        error,
      )
    GraphError(error: graph.LoadFailed(resolved, error)) ->
      loader.load_failure_message(resolved, error)
    GraphError(error: graph.SourcePhaseUnsupported(resolved)) ->
      specifier.describe(resolved)
      <> ": source phase imports ('import source') are not supported"
    CompileError(specifier:, error:) ->
      compiler.error_message(error) <> " in '" <> specifier <> "'"
  }
}

pub fn format_compile_bundle_error(err: CompileBundleError) -> String {
  let phase = case err {
    GraphError(error: graph.ParseFailed(..))
    | GraphError(error: graph.JsonParseFailed(..)) -> ""
    GraphError(error: graph.ResolveFailed(..))
    | GraphError(error: graph.LoadFailed(..))
    | GraphError(error: graph.UnsupportedImportAttribute(..)) ->
      "ResolutionError: "
    GraphError(error: graph.SourcePhaseUnsupported(..)) -> "LinkError: "
    CompileError(..) -> "CompileError: "
  }
  phase <> compile_bundle_error_message(err)
}

pub fn error_phase(err: ModuleError) -> String {
  case err {
    NotInBundle(..) -> "ResolutionError: "
    EvaluationError(..) | EvaluationPending(..) -> ""
  }
}

pub fn error_message(st: Agent, err: ModuleError) -> String {
  case err {
    NotInBundle(specifier:) ->
      "Module '" <> specifier <> "' not found in bundle"
    EvaluationError(value:) -> "Uncaught " <> rt_inspect.format_error(st, value)
    EvaluationPending(promise: _) -> tla_never_settled_message
  }
}

type LinkInvariantBroken {
  UnresolvedDependency(request: specifier.Request)
  ModuleNotLinked(specifier: String)
  MissingExportBox(dep: String, name: String)
  MissingDeferredBox(dep: String)
  PreexistingNotANamespace(specifier: String, namespace: Handle)
  NamespaceBoxCorrupt(specifier: String)
}

fn link_invariant_message(broken: LinkInvariantBroken) -> String {
  "arc/module: linker invariant broken: " <> string.inspect(broken)
}

fn assert_link_invariant(result: Result(a, LinkInvariantBroken)) -> a {
  case result {
    Ok(v) -> v
    Error(broken) -> panic as link_invariant_message(broken)
  }
}

pub type EvaluatedBundle {
  EvaluatedBundle(value: JsVal, namespace: Handle)
}

pub fn compile_bundle(
  entry_specifier: String,
  entry_source: String,
  resolve: loader.ResolveFn,
  load: loader.LoadFn,
) -> Result(ModuleBundle, CompileBundleError) {
  compile_bundle_with_hosts(
    entry_specifier,
    entry_source,
    resolve,
    load,
    dict.new(),
  )
}

pub fn compile_bundle_with_hosts(
  entry_specifier: String,
  entry_source: String,
  resolve: loader.ResolveFn,
  load: loader.LoadFn,
  host_modules: Dict(String, HostModule),
) -> Result(ModuleBundle, CompileBundleError) {
  compile_graph(
    specifier.resolved(entry_specifier),
    loader.SourceText(entry_source),
    resolve,
    load,
    host_modules,
  )
}

// entry carries the attributes entry_source was loaded with
pub fn compile_loaded_bundle(
  entry: specifier.Resolved,
  entry_source: ModuleSource,
  resolve: loader.ResolveFn,
  load: loader.LoadFn,
) -> Result(ModuleBundle, CompileBundleError) {
  compile_graph(entry, entry_source, resolve, load, dict.new())
}

fn compile_graph(
  entry: specifier.Resolved,
  entry_source: ModuleSource,
  resolve: loader.ResolveFn,
  load: loader.LoadFn,
  host_modules: Dict(String, HostModule),
) -> Result(ModuleBundle, CompileBundleError) {
  let resolve_request = fn(request: summary.ModuleRequest, referrer) {
    resolve(
      specifier.raw_text(request.request.specifier),
      specifier.resolved_path(referrer),
    )
  }
  let load_source = fn(resolved) {
    load(
      specifier.resolved_path(resolved),
      specifier.resolved_attributes(resolved),
    )
  }
  // host modules are registered without attributes
  let is_host = fn(resolved) {
    specifier.resolved_attributes(resolved) == []
    && dict.has_key(host_modules, specifier.resolved_path(resolved))
  }
  use source_graph <- result.try(
    graph.load(entry, entry_source, resolve_request, load_source, is_host)
    |> result.map_error(GraphError),
  )
  let with_hosts =
    dict.map_values(host_modules, fn(_spec, hm) { SyntheticModule(hm) })
  use modules <- result.map(
    dict.fold(source_graph.modules, Ok(with_hosts), fn(acc, resolved, node) {
      use modules <- result.try(acc)
      use bundle_module <- result.map(case node {
        graph.SourceTextModule(module) ->
          compile_source_module(module) |> result.map(SourceModule)
        graph.DefaultExportModule(default_export) ->
          Ok(DefaultExportModule(specifier: resolved, default_export:))
      })
      dict.insert(modules, specifier.registry_key(resolved), bundle_module)
    }),
  )
  ModuleBundle(entry: specifier.registry_key(entry), modules:)
}

/// one module by itself, and what it asks for. `joined` says which modules
/// those are
pub fn compile_alone(
  specifier: specifier.Resolved,
  origin: UnitOrigin,
  source: String,
) -> Result(#(CompiledModule, List(summary.ModuleRequest)), CompileBundleError) {
  use parsed <- result.try(
    graph.parse(specifier, source) |> result.map_error(GraphError),
  )
  use compiled <- result.map(
    compile_source_module(graph.SourceModule(parsed:, edges: [])),
  )
  #(CompiledModule(..compiled, origin:), parsed.summary.requested)
}

pub fn joined(
  compiled: CompiledModule,
  edges: List(#(summary.ModuleRequest, specifier.Resolved)),
) -> CompiledModule {
  CompiledModule(
    ..compiled,
    specifier_map: graph.edge_map(edges),
    requested_modules: list.map(edges, requested_module),
  )
}

fn requested_module(
  edge: #(summary.ModuleRequest, specifier.Resolved),
) -> RequestedModule {
  RequestedModule(specifier: edge.1, phase: { edge.0 }.phase)
}

fn compile_source_module(
  node: graph.SourceModule,
) -> Result(CompiledModule, CompileBundleError) {
  let graph.SourceModule(
    parsed: graph.ParsedModule(
      specifier: resolved,
      summary: module_summary,
      body:,
    ),
    edges:,
  ) = node
  use body <- result.map(
    body
    |> result.map_error(fn(error) {
      CompileError(specifier: specifier.resolved_path(resolved), error:)
    }),
  )
  let path = specifier.resolved_path(resolved)
  CompiledModule(
    specifier: resolved,
    origin: UnitOrigin(name: path, first_line: 1, referrer: path),
    template: bytecode.shared(body.template),
    text: option.map(body.text, types.UnitText(bytes: _, is_module: True)),
    import_bindings: module_summary.imports,
    export_entries: module_summary.exports,
    export_names: body.export_names,
    specifier_map: graph.edge_map(edges),
    requested_modules: list.map(edges, requested_module),
    export_seeds: body.export_seeds,
    hoisted_funcs: body.hoisted_funcs,
    has_tla: body.has_tla,
  )
}

fn seed_value(seed: ExportSeed) -> JsVal {
  case seed {
    compiler.SeedUndefined -> mk_undefined()
    compiler.SeedUninitialized -> mk_tdz()
  }
}

// host modules are registered without attributes
fn identity_of(
  spec: String,
  bundle_module: BundleModule,
) -> specifier.Resolved {
  case bundle_module {
    SourceModule(compiled) -> compiled.specifier
    DefaultExportModule(specifier:, ..) -> specifier
    SyntheticModule(_) -> specifier.resolved(spec)
  }
}

fn linkable_of_bundle(bundle: ModuleBundle) -> linkable.LinkableGraph {
  use acc, spec, bundle_module <- dict.fold(bundle.modules, dict.new())
  let linkable = case bundle_module {
    SourceModule(m) ->
      linkable.module_of(m.import_bindings, m.export_entries, m.specifier_map)
      |> result.map_error(UnresolvedDependency)
      |> assert_link_invariant
    SyntheticModule(hm) -> leaf_linkable(list.map(hm.exports, fn(e) { e.0 }))
    DefaultExportModule(..) -> leaf_linkable(["default"])
  }
  dict.insert(acc, identity_of(spec, bundle_module), linkable)
}

fn leaf_linkable(export_names: List(String)) -> linkable.LinkableModule {
  linkable.LinkableModule(
    import_bindings: [],
    export_entries: list.map(export_names, fn(name) {
      linkable.LocalExport(export_name: name, local_name: name)
    }),
    star_exports: [],
  )
}

pub type LinkedModule {
  LinkedModule(
    local_boxes: Dict(String, Handle),
    exports: Dict(String, Handle),
    namespace_box: Handle,
    unit_id: Int,
  )
}

pub type Linked {
  Linked(
    modules: Dict(String, LinkedModule),
    deferred_boxes: Dict(String, Handle),
  )
}

type RunStatus {
  Evaluating
  Evaluated
  Failed(value: JsVal)
}

type GraphEvaluation {
  GraphEvaluation(agent: Agent, modules: Dict(String, RunStatus))
}

fn evaluated_specifiers(evaluation: GraphEvaluation) -> Set(String) {
  use acc, spec, status <- dict.fold(evaluation.modules, set.new())
  case status {
    Evaluated -> set.insert(acc, spec)
    Evaluating | Failed(_) -> acc
  }
}

fn run_status_of(
  evaluation: GraphEvaluation,
  specifier: String,
) -> Option(RunStatus) {
  use <- option.lazy_or(
    dict.get(evaluation.modules, specifier) |> option.from_result,
  )
  use <- option.lazy_or(
    registry.read_module_error(evaluation.agent, specifier)
    |> option.map(Failed),
  )
  case registry.read_module_status(evaluation.agent, specifier) {
    Some(registry.Evaluated) -> Some(Evaluated)
    Some(registry.Evaluating) -> Some(Evaluating)
    None -> None
  }
}

fn set_run_status(
  evaluation: GraphEvaluation,
  specifier: String,
  status: RunStatus,
) -> GraphEvaluation {
  GraphEvaluation(
    ..evaluation,
    modules: dict.insert(evaluation.modules, specifier, status),
  )
}

fn with_agent(evaluation: GraphEvaluation, st: Agent) -> GraphEvaluation {
  GraphEvaluation(..evaluation, agent: st)
}

fn try_fold_state(
  items: List(i),
  s: s,
  initial: a,
  f: fn(s, a, i) -> #(Result(a, e), s),
) -> #(Result(a, e), s) {
  use acc, item <- list.fold(items, #(Ok(initial), s))
  case acc {
    #(Error(_), _) -> acc
    #(Ok(v), s) -> f(s, v, item)
  }
}

pub type LinkedBundle {
  LinkedBundle(bundle: ModuleBundle, linked: Linked)
}

pub fn entry_namespace_of(st: Agent, linked_bundle: LinkedBundle) -> Handle {
  entry_namespace(st, linked_bundle.linked, linked_bundle.bundle.entry)
}

// the error is the thrown syntaxerror
pub fn link_for_evaluation(
  st: Agent,
  bundle: ModuleBundle,
) -> #(Result(LinkedBundle, JsVal), Agent) {
  link_for_evaluation_reusing(st, bundle, dict.new(), dict.new(), None)
}

/// `evaluate_deferred` is for a host that evaluates modules itself. It gets the
/// specifier of a module that was imported with `defer` and throws into the agent
/// if that fails
pub fn link_for_evaluation_reusing(
  st: Agent,
  bundle: ModuleBundle,
  preexisting: Dict(String, Handle),
  preexisting_deferred: Dict(String, Handle),
  evaluate_deferred: Option(fn(Agent, String) -> Agent),
) -> #(Result(LinkedBundle, JsVal), Agent) {
  let lg = linkable_of_bundle(bundle)
  case linkable.validate(lg) {
    Error(link_error) -> {
      let #(err, st) =
        rt_val.new_error(st, SyntaxError, linkable.error_message(link_error))
      #(Error(err), st)
    }
    Ok(Nil) -> {
      let pre =
        dict.fold(preexisting, dict.new(), fn(acc, spec, ns) {
          case rt_store.cell_get(st, ns) {
            SObject(kind: ModuleNamespace(exports:), ..) ->
              dict.insert(acc, spec, ReusedNamespace(ns, exports))
            _ ->
              assert_link_invariant(Error(PreexistingNotANamespace(spec, ns)))
          }
        })
      case stale_reused_export(bundle, lg, pre) {
        Some(#(spec, name)) -> {
          let #(err, st) =
            rt_val.new_error(
              st,
              SyntaxError,
              stale_reused_export_message(spec, name),
            )
          #(Error(err), st)
        }
        None -> {
          let #(linked, deferred_to_fill, st) =
            build_linked(st, bundle, pre, preexisting_deferred)
          let evaluate =
            option.unwrap(evaluate_deferred, fn(st, spec) {
              ensure_deferred_evaluated(st, bundle, linked, spec)
            })
          let st =
            list.fold(deferred_to_fill, st, fn(st, pair) {
              let #(spec, proxy) = pair
              fill_deferred_namespace(st, linked, spec, proxy, evaluate)
            })
          let st =
            instantiate_hoisted_functions(
              st,
              bundle,
              linked,
              set.from_list(dict.keys(pre)),
            )
          #(Ok(LinkedBundle(bundle:, linked:)), st)
        }
      }
    }
  }
}

fn evaluate_linked(
  st: Agent,
  linked_bundle: LinkedBundle,
  drain: Drain,
) -> #(Result(EvaluatedBundle, ModuleError), Agent) {
  let #(_evaluated, res, st) =
    evaluate_linked_tracking(st, linked_bundle, drain, set.new())
  case res {
    Error(EvaluationPending(promise: _)) -> {
      let #(err, st) =
        rt_val.new_error(st, TypeError, tla_never_settled_message)
      #(Error(EvaluationError(value: err)), st)
    }
    other -> #(other, st)
  }
}

pub fn evaluate_linked_tracking(
  st: Agent,
  linked_bundle: LinkedBundle,
  drain: Drain,
  already_instantiated: Set(String),
) -> #(Set(String), Result(EvaluatedBundle, ModuleError), Agent) {
  let LinkedBundle(bundle:, linked:) = linked_bundle
  let modules =
    set.fold(already_instantiated, dict.new(), fn(acc, spec) {
      dict.insert(acc, spec, Evaluated)
    })
  let evaluation = GraphEvaluation(agent: st, modules:)
  let #(res, evaluation) =
    evaluate_if_needed(bundle, linked, evaluation, bundle.entry, drain)
  let res = {
    use value <- result.map(res)
    EvaluatedBundle(
      value:,
      namespace: entry_namespace(evaluation.agent, linked, bundle.entry),
    )
  }
  #(evaluated_specifiers(evaluation), res, evaluation.agent)
}

fn read_namespace_box(
  st: Agent,
  spec: String,
  box: Handle,
) -> Result(Handle, LinkInvariantBroken) {
  case rt_store.cell_get(st, box) {
    SBox(value:) ->
      case classify(value) {
        KHandle(ns) -> Ok(ns)
        _ -> Error(NamespaceBoxCorrupt(specifier: spec))
      }
    _ -> Error(NamespaceBoxCorrupt(specifier: spec))
  }
}

fn read_box_dict(
  st: Agent,
  boxes: Dict(String, Handle),
) -> List(#(String, Handle)) {
  use acc, spec, box <- dict.fold(boxes, [])
  let ns = read_namespace_box(st, spec, box) |> assert_link_invariant
  [#(spec, ns), ..acc]
}

pub fn linked_namespaces(
  st: Agent,
  linked_bundle: LinkedBundle,
) -> List(#(String, Handle)) {
  use acc, spec, lm <- dict.fold(linked_bundle.linked.modules, [])
  let ns =
    read_namespace_box(st, spec, lm.namespace_box) |> assert_link_invariant
  [#(spec, ns), ..acc]
}

pub fn linked_deferred_namespaces(
  st: Agent,
  linked_bundle: LinkedBundle,
) -> List(#(String, Handle)) {
  read_box_dict(st, linked_bundle.linked.deferred_boxes)
}

pub type DeferredNamespaceError {
  DeferredSpecifierNotInBundle(specifier: String)
}

pub fn get_or_create_deferred_namespace(
  st: Agent,
  linked_bundle: LinkedBundle,
  spec: String,
) -> #(Result(Handle, DeferredNamespaceError), Agent) {
  let LinkedBundle(bundle:, linked:) = linked_bundle
  use <- bool.lazy_guard(!dict.has_key(bundle.modules, spec), fn() {
    #(Error(DeferredSpecifierNotInBundle(specifier: spec)), st)
  })
  case dict.get(linked.deferred_boxes, spec) {
    Ok(box) -> #(
      Ok(read_namespace_box(st, spec, box) |> assert_link_invariant),
      st,
    )
    Error(Nil) -> {
      let #(proxy, st) = reserve_cell(st)
      let st =
        fill_deferred_namespace(st, linked, spec, proxy, fn(st, spec) {
          ensure_deferred_evaluated(st, bundle, linked, spec)
        })
      #(Ok(proxy), st)
    }
  }
}

pub fn evaluate_bundle(
  st: Agent,
  bundle: ModuleBundle,
  drain: Drain,
) -> #(Result(EvaluatedBundle, ModuleError), Agent) {
  use <- rt_store.with_room
  case link_for_evaluation(st, bundle) {
    #(Error(err), st) -> #(Error(EvaluationError(err)), st)
    #(Ok(linked_bundle), st) -> evaluate_linked(st, linked_bundle, drain)
  }
}

fn entry_namespace(st: Agent, linked: Linked, entry: String) -> Handle {
  let lm =
    dict.get(linked.modules, entry)
    |> result.replace_error(ModuleNotLinked(entry))
    |> assert_link_invariant
  read_namespace_box(st, entry, lm.namespace_box) |> assert_link_invariant
}

pub fn read_export(st: Agent, namespace: JsVal, name: String) -> Option(JsVal) {
  use ns <- option.then(case classify(namespace) {
    KHandle(h) -> Some(h)
    _ -> None
  })
  use exports <- option.then(case rt_store.cell_get(st, ns) {
    SObject(kind: ModuleNamespace(exports:), ..) -> Some(exports)
    _ -> None
  })
  use box <- option.then(dict.get(exports, name) |> option.from_result)
  case rt_store.cell_get(st, box) {
    SBox(value:) ->
      case classify(value) {
        KTdz -> None
        _ -> Some(value)
      }
    _ -> None
  }
}

fn evaluate_if_needed(
  bundle: ModuleBundle,
  linked: Linked,
  evaluation: GraphEvaluation,
  specifier: String,
  drain: Drain,
) -> #(Result(JsVal, ModuleError), GraphEvaluation) {
  case dict.get(bundle.modules, specifier) {
    Error(Nil) -> #(Error(NotInBundle(specifier:)), evaluation)
    // synthetic evaluate only publishes already-seeded bindings
    Ok(SyntheticModule(_)) | Ok(DefaultExportModule(..)) -> {
      let st =
        registry.write_module_status(
          evaluation.agent,
          specifier,
          registry.Evaluated,
        )
      let evaluation =
        with_agent(evaluation, st) |> set_run_status(specifier, Evaluated)
      #(Ok(mk_undefined()), evaluation)
    }
    Ok(SourceModule(compiled)) ->
      case run_status_of(evaluation, specifier) {
        Some(Evaluated) -> #(Ok(mk_undefined()), evaluation)
        Some(Failed(err)) -> #(Error(EvaluationError(err)), evaluation)
        // circular dependency
        Some(Evaluating) -> #(Ok(mk_undefined()), evaluation)
        None ->
          evaluate_with_deps(
            bundle,
            linked,
            evaluation,
            specifier,
            compiled,
            drain,
          )
      }
  }
}

fn evaluate_with_deps(
  bundle: ModuleBundle,
  linked: Linked,
  evaluation: GraphEvaluation,
  spec: String,
  compiled: CompiledModule,
  drain: Drain,
) -> #(Result(JsVal, ModuleError), GraphEvaluation) {
  let evaluation = set_run_status(evaluation, spec, Evaluating)

  let #(dep_result, evaluation) = {
    use evaluation, Nil, RequestedModule(resolved_dep, phase) <- try_fold_state(
      compiled.requested_modules,
      evaluation,
      Nil,
    )
    let dep_specifier = specifier.registry_key(resolved_dep)
    let to_evaluate = case phase {
      summary.Evaluation -> [dep_specifier]
      summary.Deferred -> {
        let #(deps, _seen) =
          gather_async_transitive_deps(
            bundle,
            evaluation,
            dep_specifier,
            set.new(),
          )
        deps
      }
    }
    use evaluation, Nil, dep <- try_fold_state(to_evaluate, evaluation, Nil)
    let #(r, evaluation) =
      evaluate_if_needed(bundle, linked, evaluation, dep, drain)
    #(result.replace(r, Nil), evaluation)
  }

  case dep_result {
    // a pending tla is not a failure, so don't cache it
    Error(EvaluationPending(promise: _) as err) -> #(Error(err), evaluation)
    Error(err) -> {
      let #(error_val, st) = case err {
        EvaluationError(value: v) -> #(v, evaluation.agent)
        NotInBundle(..) | EvaluationPending(..) ->
          rt_val.new_error(
            evaluation.agent,
            TypeError,
            error_message(evaluation.agent, err),
          )
      }
      let st = registry.write_module_error(st, spec, error_val)
      let evaluation =
        with_agent(evaluation, st)
        |> set_run_status(spec, Failed(error_val))
      #(Error(err), evaluation)
    }
    Ok(Nil) -> {
      let st =
        registry.write_module_status(
          evaluation.agent,
          spec,
          registry.Evaluating,
        )
      let #(outcome, st) = run_body(st, body_of(linked, compiled), drain)
      case outcome {
        BodyThrew(thrown) -> {
          let st =
            st
            |> registry.clear_module_status(spec)
            |> registry.write_module_error(spec, thrown)
          let evaluation =
            with_agent(evaluation, st)
            |> set_run_status(spec, Failed(thrown))
          #(Error(EvaluationError(thrown)), evaluation)
        }
        BodyReturned(v) -> {
          let st = registry.write_module_status(st, spec, registry.Evaluated)
          let evaluation =
            with_agent(evaluation, st) |> set_run_status(spec, Evaluated)
          #(Ok(v), evaluation)
        }
        BodyPending(promise:, ..) -> #(
          Error(EvaluationPending(promise:)),
          with_agent(evaluation, st),
        )
      }
    }
  }
}

/// a linked module's own code, ready to run
pub opaque type Body {
  Body(compiled: CompiledModule, unit_id: Int, seeds: List(#(Int, JsVal)))
}

pub type BodyOutcome {
  BodyReturned(JsVal)
  BodyThrew(JsVal)
  /// it waits at a top-level await, and settles this promise when it's over.
  /// `waiting_line` takes `waiting`
  BodyPending(promise: Handle, waiting: Handle)
}

/// the line of the top-level await where a body is right now, or None if it
/// has ended
pub fn waiting_line(st: Agent, waiting: Handle) -> Option(Int) {
  case rt_store.cell_get(st, waiting) {
    SAsyncContext(resume: types.ResumeFrame(frame:), promise:) ->
      case rt_async.promise_data(st, promise).state {
        PromisePending(..) -> Some(frames.suspended_line(frame))
        PromiseFulfilled(_) | PromiseRejected(_) -> None
      }
    _ -> None
  }
}

/// the code of each source module, for a host that decides itself when to run
/// what
pub fn bodies(linked_bundle: LinkedBundle) -> Dict(String, Body) {
  use acc, spec, bundle_module <- dict.fold(
    linked_bundle.bundle.modules,
    dict.new(),
  )
  use compiled <- with_source_module(bundle_module, acc)
  dict.insert(acc, spec, body_of(linked_bundle.linked, compiled))
}

fn body_of(linked: Linked, compiled: CompiledModule) -> Body {
  let lm = linked_module(linked, compiled)
  let seeds =
    import_seeds(linked, compiled.specifier_map, compiled.import_bindings)
    |> assert_link_invariant
    |> list.append(own_export_seeds(lm, compiled))
  Body(compiled:, unit_id: lm.unit_id, seeds:)
}

fn module_locals(
  template: FuncTemplate,
  seeds: List(#(Int, JsVal)),
) -> TupleArray(JsVal) {
  list.fold(
    seeds,
    tuple_array.repeat(mk_undefined(), template.local_count),
    fn(acc, seed) { tuple_array.set_unchecked(seed.0, seed.1, acc) },
  )
}

fn module_activation(
  st: Agent,
  template: FuncTemplate,
  unit_id: Int,
  seeds: List(#(Int, JsVal)),
) -> State {
  State(
    agent: st,
    pc: 1,
    stack: [],
    locals: module_locals(template, seeds),
    frame: Frame(
      func: template,
      unit_id:,
      return_to: Outermost,
      began: rt_gc.began(st),
      depth: st.call_depth,
      try_stack: [],
      call_args: [],
      eval_env: None,
      realm: st.realm.id,
    ),
  )
}

pub fn run_body(st: Agent, body: Body, drain: Drain) -> #(BodyOutcome, Agent) {
  let Body(compiled:, unit_id:, seeds:) = body
  let st = keep_text(st, compiled, unit_id)
  let #(step, st) =
    entry.run_turn(module_activation(st, compiled.template, unit_id, seeds))
  case step {
    StepReturn(v) -> #(BodyReturned(v), safepoint.finish_turn(st, [v], drain))
    StepThrow(e) -> #(BodyThrew(e), safepoint.finish_turn(st, [e], drain))
    StepAwait(awaited, resume) -> {
      let spec = specifier.registry_key(compiled.specifier)
      drive_top_level_await(st, spec, awaited, resume, drain)
    }
    StepYield(..) -> {
      let #(err, st) =
        rt_val.new_error(st, TypeError, "InternalError: module body yielded")
      #(BodyThrew(err), safepoint.finish_turn(st, [err], drain))
    }
  }
}

// §16.2.1.5.3.4 execute async module
fn drive_top_level_await(
  st: Agent,
  spec: String,
  awaited: JsVal,
  resume: types.Resume,
  drain: Drain,
) -> #(BodyOutcome, Agent) {
  let #(promise, st) = rt_async.new_promise(st)
  // pin it because gleam holds it across drains
  let st = rt_store.pin_root(st, promise)
  // this also marks it handled, because the host inspects it below
  let st = settle_status_in_reaction(st, spec, promise)
  let #(ctx, st) = rt_store.cell_new(st, SAsyncContext(resume:, promise:))
  let st = rt_store.pin_root(st, ctx)
  let st = rt_async.await(st, ctx, awaited)
  let st = safepoint.finish_turn(st, [], drain)
  case rt_async.promise_data(st, promise) {
    rt_async.PromiseRecord(state: PromiseFulfilled(v), ..) -> #(
      BodyReturned(v),
      st,
    )
    rt_async.PromiseRecord(state: PromiseRejected(reason), ..) -> #(
      BodyThrew(reason),
      st,
    )
    rt_async.PromiseRecord(state: PromisePending(..), ..) -> #(
      BodyPending(promise:, waiting: ctx),
      st,
    )
  }
}

// asyncmoduleexecutionfulfilled/rejected, where the status settles in that job
fn settle_status_in_reaction(
  st: Agent,
  spec: String,
  promise: Handle,
) -> Agent {
  let #(on_fulfilled, st) = {
    use st, _args <- rt_call.new_builtin_function(
      st,
      "%AsyncModuleExecutionFulfilled%",
      0,
    )
    #(
      mk_undefined(),
      registry.write_module_status(st, spec, registry.Evaluated),
    )
  }
  let #(on_rejected, st) = {
    use st, args <- rt_call.new_builtin_function(
      st,
      "%AsyncModuleExecutionRejected%",
      1,
    )
    let reason = list.first(args) |> result.unwrap(mk_undefined())
    let st =
      st
      |> registry.clear_module_status(spec)
      |> registry.write_module_error(spec, reason)
    #(mk_undefined(), st)
  }
  rt_async.perform_then(
    st,
    promise,
    mk_object(on_fulfilled),
    mk_object(on_rejected),
    mk_undefined(),
    mk_undefined(),
  )
}

// pinned because gleam holds binding boxes
fn alloc_box(st: Agent, val: JsVal) -> #(Handle, Agent) {
  let #(box, st) = rt_store.box_new(st, val)
  #(box, rt_store.pin_root(st, box))
}

fn reserve_cell(st: Agent) -> #(Handle, Agent) {
  alloc_box(st, mk_undefined())
}

fn reserve_ns_boxes(
  st: Agent,
  specs: List(String),
  preexisting: fn(String) -> Result(Handle, Nil),
) -> #(Dict(String, Handle), List(#(String, Handle)), Agent) {
  use #(boxes, fresh, st), spec <- list.fold(specs, #(dict.new(), [], st))
  case preexisting(spec) {
    Ok(existing) -> {
      let #(box, st) = alloc_box(st, mk_object(existing))
      #(dict.insert(boxes, spec, box), fresh, st)
    }
    Error(Nil) -> {
      let #(obj, st) = reserve_cell(st)
      let #(box, st) = alloc_box(st, mk_object(obj))
      #(dict.insert(boxes, spec, box), [#(spec, obj), ..fresh], st)
    }
  }
}

// a namespace object kept from an earlier load of the same specifier
type ReusedNamespace {
  ReusedNamespace(namespace: Handle, exports: Dict(String, Handle))
}

// a proxy trap on a deferred namespace that forwards to reflect
type DeferredTrap {
  DeferredTrap(
    name: String,
    arity: Int,
    native: ReflectNative,
    always_triggers: Bool,
  )
}

fn build_linked(
  st: Agent,
  bundle: ModuleBundle,
  preexisting: Dict(String, ReusedNamespace),
  preexisting_deferred: Dict(String, Handle),
) -> #(Linked, List(#(String, Handle)), Agent) {
  let #(local_boxes, st) = preallocate_local_boxes(st, bundle, preexisting)
  let specs = dict.keys(bundle.modules)
  let #(namespace_boxes, ns_to_fill, st) =
    reserve_ns_boxes(st, specs, fn(spec) {
      dict.get(preexisting, spec) |> result.map(fn(p) { p.namespace })
    })
  let #(deferred_boxes, deferred_to_fill, st) =
    reserve_ns_boxes(st, needed_deferred_specs(bundle), dict.get(
      preexisting_deferred,
      _,
    ))
  let lg = linkable_of_bundle(bundle)
  let exports =
    dict.fold(bundle.modules, dict.new(), fn(all, spec, bundle_module) {
      case dict.get(preexisting, spec) {
        Ok(ReusedNamespace(exports: existing_exports, ..)) ->
          dict.insert(all, spec, existing_exports)
        Error(Nil) -> {
          let key = identity_of(spec, bundle_module)
          let map =
            linkable.exported_names(lg, key)
            |> list.fold(dict.new(), fn(map, name) {
              case linkable.resolve_export(lg, key, name) {
                // §16.2.1.6.3 ambiguous star names are not exported
                linkable.Unresolvable | linkable.Ambiguous -> map
                linkable.ResolvedTo(owner, binding) ->
                  dict.get(local_boxes, specifier.registry_key(owner))
                  |> result.try(dict.get(_, binding))
                  |> result.replace_error(MissingExportBox(
                    specifier.registry_key(owner),
                    binding,
                  ))
                  |> assert_link_invariant
                  |> dict.insert(map, name, _)
                linkable.ResolvedNamespace(target) -> {
                  let assert Ok(box) =
                    dict.get(namespace_boxes, specifier.registry_key(target))
                  dict.insert(map, name, box)
                }
                linkable.ResolvedDeferredNamespace(target) ->
                  dict.get(deferred_boxes, specifier.registry_key(target))
                  |> result.replace_error(
                    MissingDeferredBox(specifier.registry_key(target)),
                  )
                  |> assert_link_invariant
                  |> dict.insert(map, name, _)
              }
            })
          dict.insert(all, spec, map)
        }
      }
    })
  let st =
    list.fold(ns_to_fill, st, fn(st, pair) {
      let #(spec, obj) = pair
      let assert Ok(exp) = dict.get(exports, spec)
      rt_store.cell_set(st, obj, rt_obj.module_namespace_cell(exp, "Module"))
    })
  let #(modules, st) =
    list.fold(specs, #(dict.new(), st), fn(acc, spec) {
      let #(modules, st) = acc
      let assert Ok(lb) = dict.get(local_boxes, spec)
      let assert Ok(exp) = dict.get(exports, spec)
      let assert Ok(ns_box) = dict.get(namespace_boxes, spec)
      let #(unit_id, st) = rt_store.next_unit_id(st)
      let st = case dict.get(bundle.modules, spec) {
        Ok(SourceModule(compiled)) ->
          rt_store.set_unit_origin(st, unit_id, compiled.origin)
        _ -> st
      }
      let lm =
        LinkedModule(
          local_boxes: lb,
          exports: exp,
          namespace_box: ns_box,
          unit_id:,
        )
      #(dict.insert(modules, spec, lm), st)
    })
  #(Linked(modules:, deferred_boxes:), deferred_to_fill, st)
}

// GatherAsynchronousTransitiveDependencies
fn gather_async_transitive_deps(
  bundle: ModuleBundle,
  evaluation: GraphEvaluation,
  spec: String,
  seen: Set(String),
) -> #(List(String), Set(String)) {
  use <- bool.guard(set.contains(seen, spec), #([], seen))
  let seen = set.insert(seen, spec)
  let already_started = case dict.get(evaluation.modules, spec) {
    Ok(Evaluated) | Ok(Evaluating) -> True
    Ok(Failed(_)) | Error(Nil) ->
      registry.read_module_status(evaluation.agent, spec) != None
  }
  use <- bool.guard(already_started, #([], seen))
  case dict.get(bundle.modules, spec) {
    Error(Nil) | Ok(SyntheticModule(_)) | Ok(DefaultExportModule(..)) -> #(
      [],
      seen,
    )
    Ok(SourceModule(m)) ->
      case m.has_tla {
        True -> #([spec], seen)
        False ->
          list.fold(m.requested_modules, #([], seen), fn(acc, request) {
            let #(found, seen) = acc
            let #(more, seen) =
              gather_async_transitive_deps(
                bundle,
                evaluation,
                specifier.registry_key(request.specifier),
                seen,
              )
            #(list.append(found, more), seen)
          })
      }
  }
}

pub fn evaluate_async_transitive_deps(
  st: Agent,
  linked_bundle: LinkedBundle,
  drain: Drain,
) -> #(Result(List(#(String, Handle)), ModuleError), Agent) {
  let LinkedBundle(bundle:, linked:) = linked_bundle
  let evaluation = GraphEvaluation(agent: st, modules: dict.new())
  let #(to_evaluate, _seen) =
    gather_async_transitive_deps(bundle, evaluation, bundle.entry, set.new())
  let #(res, evaluation) = {
    use evaluation, pendings, dep <- try_fold_state(to_evaluate, evaluation, [])
    case evaluate_if_needed(bundle, linked, evaluation, dep, drain) {
      #(Ok(_), evaluation) -> #(Ok(pendings), evaluation)
      #(Error(EvaluationPending(promise:)), evaluation) -> #(
        Ok([#(dep, promise), ..pendings]),
        evaluation,
      )
      #(Error(err), evaluation) -> #(Error(err), evaluation)
    }
  }
  #(result.map(res, list.reverse), evaluation.agent)
}

fn needed_deferred_specs(bundle: ModuleBundle) -> List(String) {
  dict.fold(bundle.modules, [], fn(acc, _spec, bundle_module) {
    use m <- with_source_module(bundle_module, acc)
    list.fold(m.import_bindings, acc, fn(acc, entry) {
      let #(request, bindings) = entry
      let is_deferred =
        list.any(bindings, fn(binding) {
          case binding {
            summary.NamespaceImport(phase: summary.Deferred, ..) -> True
            _ -> False
          }
        })
      use <- bool.guard(!is_deferred, acc)
      let dep =
        specifier.lookup(m.specifier_map, request)
        |> option.to_result(UnresolvedDependency(request))
        |> assert_link_invariant
      [specifier.registry_key(dep), ..acc]
    })
  })
  |> list.unique
}

// §16.2.1.6.4 step 9, so exported functions can be called before bodies run
fn instantiate_hoisted_functions(
  st: Agent,
  bundle: ModuleBundle,
  linked: Linked,
  already_instantiated: Set(String),
) -> Agent {
  dict.fold(bundle.modules, st, fn(st, spec, bundle_module) {
    use compiled <- with_source_module(bundle_module, st)
    use <- bool.guard(set.contains(already_instantiated, spec), st)
    let lm = linked_module(linked, compiled)
    let Body(seeds:, ..) = body_of(linked, compiled)
    let locals = module_locals(compiled.template, seeds)
    let st = case compiled.hoisted_funcs {
      [] -> st
      _ -> keep_text(st, compiled, lm.unit_id)
    }
    list.fold(compiled.hoisted_funcs, st, fn(st, hf) {
      let #(name, make) = hf
      case dict.get(lm.local_boxes, name) {
        Error(Nil) -> st
        Ok(box) -> {
          let #(closure, st) =
            hoisted_closure(st, compiled.template, lm.unit_id, locals, make)
          rt_store.box_set(st, box, mk_object(closure))
        }
      }
    })
  })
}

fn hoisted_closure(
  st: Agent,
  template: FuncTemplate,
  unit_id: Int,
  locals: TupleArray(JsVal),
  make: opcode.Op,
) -> #(Handle, Agent) {
  case make {
    opcode.MakeLazyClosure(index, record) ->
      lazy.make_closure(st, template, unit_id, locals, index, record)
    opcode.MakeClosure(index) -> {
      let child = tuple_array.get_unchecked(index, template.functions)
      let captured =
        list.map(child.env_descriptors, tuple_array.get_unchecked(_, locals))
      rt_closure.new_bytecode_function(
        st,
        child,
        bytecode.env_for(child, captured),
        unit_id,
      )
    }
    _ -> panic as "arc/module: a hoisted function is not made by a closure op"
  }
}

// the text has to be there before a function of the module is called, which
// another module can do before the module itself runs
fn keep_text(st: Agent, compiled: CompiledModule, unit_id: Int) -> Agent {
  option.map(compiled.text, lazy.keep_unit_text(st, unit_id, _))
  |> option.unwrap(st)
}

fn stale_reused_export(
  bundle: ModuleBundle,
  lg: linkable.LinkableGraph,
  preexisting: Dict(String, ReusedNamespace),
) -> Option(#(String, String)) {
  dict.to_list(bundle.modules)
  |> list.find_map(fn(entry) {
    let #(spec, bundle_module) = entry
    case bundle_module, dict.get(preexisting, spec) {
      SourceModule(_), Ok(ReusedNamespace(exports: existing_exports, ..)) -> {
        let key = identity_of(spec, bundle_module)
        linkable.exported_names(lg, key)
        |> list.find_map(fn(name) {
          case linkable.resolve_export(lg, key, name) {
            linkable.Unresolvable | linkable.Ambiguous -> Error(Nil)
            linkable.ResolvedTo(..)
            | linkable.ResolvedNamespace(..)
            | linkable.ResolvedDeferredNamespace(..) ->
              case dict.has_key(existing_exports, name) {
                True -> Error(Nil)
                False -> Ok(#(spec, name))
              }
          }
        })
      }
      _, _ -> Error(Nil)
    }
  })
  |> option.from_result
}

fn stale_reused_export_message(specifier: String, name: String) -> String {
  "module '"
  <> specifier
  <> "' was re-loaded with an export '"
  <> name
  <> "' its already-instantiated namespace does not have: a loader must return "
  <> "the same source for a specifier it has already served"
}

fn preallocate_local_boxes(
  st: Agent,
  bundle: ModuleBundle,
  preexisting: Dict(String, ReusedNamespace),
) -> #(Dict(String, Dict(String, Handle)), Agent) {
  dict.fold(bundle.modules, #(dict.new(), st), fn(acc, spec, bundle_module) {
    let #(all, st) = acc
    let existing =
      dict.get(preexisting, spec)
      |> option.from_result
      |> option.map(fn(p) { p.exports })
    let #(boxes, st) = case bundle_module, existing {
      SourceModule(m), Some(existing_exports) -> #(
        list.fold(m.export_entries, dict.new(), fn(boxes, e) {
          case e {
            summary.LocalExport(export_name:, local_name:) ->
              dict.get(existing_exports, export_name)
              |> result.replace_error(MissingExportBox(spec, export_name))
              |> assert_link_invariant
              |> dict.insert(boxes, local_name, _)
            _ -> boxes
          }
        }),
        st,
      )
      SourceModule(m), None ->
        dict.fold(m.export_seeds, #(dict.new(), st), fn(a, local, seed) {
          let #(boxes, st) = a
          let #(box, st) = alloc_box(st, seed_value(seed))
          #(dict.insert(boxes, local, box), st)
        })
      SyntheticModule(hm), existing_exports ->
        list.fold(hm.exports, #(dict.new(), st), fn(a, export) {
          let #(boxes, st) = a
          let #(name, val) = export
          reuse_or_alloc_box(st, boxes, existing_exports, name, fn(st) {
            #(val, st)
          })
        })
      DefaultExportModule(default_export:, ..), existing_exports ->
        reuse_or_alloc_box(st, dict.new(), existing_exports, "default", fn(st) {
          default_export_value(st, default_export)
        })
    }
    #(dict.insert(all, spec, boxes), st)
  })
}

fn reuse_or_alloc_box(
  st: Agent,
  boxes: Dict(String, Handle),
  existing_exports: Option(Dict(String, Handle)),
  name: String,
  make: fn(Agent) -> #(JsVal, Agent),
) -> #(Dict(String, Handle), Agent) {
  let reused =
    option.then(existing_exports, fn(ex) {
      dict.get(ex, name) |> option.from_result
    })
  case reused {
    Some(box) -> #(dict.insert(boxes, name, box), st)
    None -> {
      let #(val, st) = make(st)
      let #(box, st) = alloc_box(st, val)
      #(dict.insert(boxes, name, box), st)
    }
  }
}

// the value setsyntheticexport("default") publishes
fn default_export_value(
  st: Agent,
  default_export: graph.DefaultExport,
) -> #(JsVal, Agent) {
  case default_export {
    graph.JsonExport(value:) -> json.module_value(st, value)
    graph.TextExport(text:) -> #(mk_string(text), st)
    graph.ImportMeta -> {
      let #(meta, st) = rt_obj.new_object(st, None)
      #(mk_object(meta), st)
    }
    graph.BytesExport(bytes:) ->
      uint8_codec.alloc_uint8_array(st, Immutable(bytes:))
  }
}

// fills a proxy whose traps evaluate the module and then forward
fn fill_deferred_namespace(
  st: Agent,
  linked: Linked,
  spec: String,
  proxy: Handle,
  evaluate: fn(Agent, String) -> Agent,
) -> Agent {
  let lm =
    dict.get(linked.modules, spec)
    |> result.replace_error(ModuleNotLinked(spec))
    |> assert_link_invariant
  let #(target, st) =
    rt_store.cell_new(
      st,
      rt_obj.module_namespace_cell(lm.exports, "Deferred Module"),
    )
  let #(handler, st) = rt_obj.new_object(st, Some(st.realm.object.prototype))
  let st =
    [
      DeferredTrap("get", 3, ReflectGet, always_triggers: False),
      DeferredTrap("has", 2, ReflectHas, always_triggers: False),
      DeferredTrap(
        "deleteProperty",
        2,
        ReflectDeleteProperty,
        always_triggers: False,
      ),
      DeferredTrap(
        "defineProperty",
        3,
        ReflectDefineProperty,
        always_triggers: False,
      ),
      DeferredTrap(
        "getOwnPropertyDescriptor",
        2,
        ReflectGetOwnPropertyDescriptor,
        always_triggers: False,
      ),
      DeferredTrap("ownKeys", 1, ReflectOwnKeys, always_triggers: True),
    ]
    |> list.fold(st, fn(st, t) {
      let #(fn_h, st) = alloc_deferred_trap(st, t, evaluate(_, spec))
      let #(_, st) =
        rt_obj.define_own_data(
          st,
          handler,
          StringKey(named(t.name)),
          mk_object(fn_h),
          writable: True,
          enumerable: True,
          configurable: True,
        )
      st
    })
  rt_store.cell_set(
    st,
    proxy,
    SObject(
      kind: ProxyObj(target:, handler:, revoked: False),
      proto: None,
      props: prop_map.new(),
      symbol_props: [],
      elements: NoElements,
      // private field checks read this directly
      extensible: integrity.False,
    ),
  )
}

fn alloc_deferred_trap(
  st: Agent,
  trap: DeferredTrap,
  evaluate: fn(Agent) -> Agent,
) -> #(Handle, Agent) {
  let DeferredTrap(name:, arity:, native:, always_triggers:) = trap
  use st, args <- rt_call.new_builtin_function(
    st,
    "%DeferredNamespace[" <> name <> "]%",
    arity,
  )
  let string_key = case args {
    [_, key, ..] ->
      case classify(key) {
        KStr(k) -> Some(k)
        _ -> None
      }
    _ -> None
  }
  let triggers =
    always_triggers
    || case string_key {
      Some(k) -> k != "then"
      None -> False
    }
  case triggers, native, string_key {
    // "then" is never observable via get
    False, ReflectGet, Some("then") -> #(mk_undefined(), st)
    False, _, _ -> b_reflect.dispatch(st, native, mk_undefined(), args)
    True, _, _ -> {
      let st = evaluate(st)
      b_reflect.dispatch(st, native, mk_undefined(), args)
    }
  }
}

// EnsureDeferredNamespaceEvaluation, which throws into the agent on failure
fn ensure_deferred_evaluated(
  st: Agent,
  bundle: ModuleBundle,
  linked: Linked,
  spec: String,
) -> Agent {
  use <- bool.guard(
    registry.read_module_status(st, spec) == Some(registry.Evaluated),
    st,
  )
  case registry.read_module_error(st, spec) {
    Some(err) -> rt_store.throw(st, err)
    None -> {
      let #(ready, _seen) =
        ready_for_sync_execution(st, bundle, spec, set.new())
      case ready {
        False ->
          rt_val.throw_type_error(
            st,
            "Cannot synchronously evaluate deferred module: '"
              <> spec
              <> "' is still evaluating or has an unevaluated async dependency",
          )
        True -> evaluate_deferred_subgraph(st, bundle, linked, spec)
      }
    }
  }
}

// ReadyForSyncExecution, counting deferred requests too
fn ready_for_sync_execution(
  st: Agent,
  bundle: ModuleBundle,
  spec: String,
  seen: Set(String),
) -> #(Bool, Set(String)) {
  use <- bool.guard(set.contains(seen, spec), #(True, seen))
  let seen = set.insert(seen, spec)
  case registry.read_module_status(st, spec) {
    Some(registry.Evaluated) -> #(True, seen)
    Some(registry.Evaluating) -> #(False, seen)
    None ->
      case dict.get(bundle.modules, spec) {
        Error(Nil) | Ok(SyntheticModule(_)) | Ok(DefaultExportModule(..)) -> #(
          True,
          seen,
        )
        Ok(SourceModule(m)) ->
          case m.has_tla {
            True -> #(False, seen)
            False ->
              list.fold(m.requested_modules, #(True, seen), fn(acc, request) {
                let #(ready, seen) = acc
                use <- bool.guard(!ready, acc)
                ready_for_sync_execution(
                  st,
                  bundle,
                  specifier.registry_key(request.specifier),
                  seen,
                )
              })
          }
      }
  }
}

// EvaluateSync, which never drains re-entrantly
fn evaluate_deferred_subgraph(
  st: Agent,
  bundle: ModuleBundle,
  linked: Linked,
  spec: String,
) -> Agent {
  let evaluation = GraphEvaluation(agent: st, modules: dict.new())
  case evaluate_if_needed(bundle, linked, evaluation, spec, rt_async.no_drain) {
    #(Ok(_), evaluation) -> evaluation.agent
    #(Error(EvaluationError(value:)), evaluation) ->
      rt_store.throw(evaluation.agent, value)
    #(Error(NotInBundle(..) as other), evaluation)
    | #(Error(EvaluationPending(..) as other), evaluation) ->
      rt_val.throw_type_error(
        evaluation.agent,
        "Failed to evaluate deferred module '"
          <> spec
          <> "': "
          <> error_message(evaluation.agent, other),
      )
  }
}

fn import_seeds(
  linked: Linked,
  specifier_map: specifier.SpecifierMap,
  import_bindings: List(#(specifier.Request, List(summary.ImportBinding))),
) -> Result(List(#(Int, JsVal)), LinkInvariantBroken) {
  use per_dep <- result.map(
    list.try_map(import_bindings, fn(entry) {
      let #(request, bindings) = entry
      use dep <- result.try(
        specifier.lookup(specifier_map, request)
        |> option.to_result(UnresolvedDependency(request)),
      )
      let dep = specifier.registry_key(dep)
      use lm <- result.try(
        dict.get(linked.modules, dep)
        |> result.replace_error(ModuleNotLinked(dep)),
      )
      list.try_map(bindings, fn(binding) {
        case binding {
          summary.NamedImport(imported:, ..) ->
            forward_box(lm.exports, dep, imported)
          summary.DefaultImport(..) -> forward_box(lm.exports, dep, "default")
          summary.NamespaceImport(phase: summary.Deferred, ..) ->
            dict.get(linked.deferred_boxes, dep)
            |> result.replace_error(MissingDeferredBox(dep))
            |> result.map(mk_object)
          summary.NamespaceImport(phase: summary.Evaluation, ..) ->
            Ok(mk_object(lm.namespace_box))
        }
      })
    }),
  )
  per_dep
  |> list.flatten
  |> list.index_map(fn(box, idx) { #(idx, box) })
}

fn forward_box(
  dep_exports: Dict(String, Handle),
  dep: String,
  name: String,
) -> Result(JsVal, LinkInvariantBroken) {
  dict.get(dep_exports, name)
  |> result.replace_error(MissingExportBox(dep, name))
  |> result.map(mk_object)
}

fn linked_module(linked: Linked, compiled: CompiledModule) -> LinkedModule {
  let spec = specifier.registry_key(compiled.specifier)
  dict.get(linked.modules, spec)
  |> result.replace_error(ModuleNotLinked(spec))
  |> assert_link_invariant
}

fn own_export_seeds(
  lm: LinkedModule,
  compiled: CompiledModule,
) -> List(#(Int, JsVal)) {
  let import_locals =
    summary.binding_local_names(compiled.import_bindings) |> set.from_list
  lm.local_boxes
  |> dict.to_list
  |> list.filter_map(fn(pair) {
    let #(local_name, box) = pair
    use <- bool.guard(set.contains(import_locals, local_name), Error(Nil))
    dict.get(compiled.export_names, local_name)
    |> result.map(fn(index) { #(index, mk_object(box)) })
  })
}
