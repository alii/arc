// §16.2.1.2 static import/export entries from the ast alone

import arc/compiler/scope_builder.{type ScopeBuilder}
import arc/module/specifier.{type Request, Request}
import arc/parser/ast
import gleam/bool
import gleam/list
import gleam/option.{type Option, None, Some}

pub type Phase {
  Evaluation
  Deferred
}

pub type ImportBinding {
  NamedImport(imported: String, local: String)
  DefaultImport(local: String)
  NamespaceImport(local: String, phase: Phase)
}

// the spec local name of an anonymous export default
pub const default_export_local_name = "*default*"

/// the binding that `import.meta` reads, which no program can declare
pub const import_meta = "import.meta"

pub type ExportEntry {
  LocalExport(export_name: String, local_name: String)
  ReExport(export_name: String, imported_name: String, request: Request)
  ReExportAll(request: Request)
  ReExportNamespace(export_name: String, request: Request)
}

pub type ModuleRequest {
  ModuleRequest(
    request: Request,
    // deferred only if every reference is import defer
    phase: Phase,
  )
}

pub type ModuleSummary {
  ModuleSummary(
    imports: List(#(Request, List(ImportBinding))),
    exports: List(ExportEntry),
    requested: List(ModuleRequest),
    has_source_phase: Bool,
  )
}

// in declaration order, which is the compiler's capture slot order
pub fn binding_local_names(
  imports: List(#(a, List(ImportBinding))),
) -> List(String) {
  list.flat_map(imports, fn(entry) {
    list.map(entry.1, fn(binding) {
      case binding {
        NamedImport(local:, ..) -> local
        DefaultImport(local:) -> local
        NamespaceImport(local:, ..) -> local
      }
    })
  })
}

/// a module that says `import.meta` imports the object from the host, as the
/// default export of a module called "import.meta"
pub fn of_module(
  items: List(ast.ModuleItem),
  scopes: ScopeBuilder,
) -> ModuleSummary {
  let summary = analyze(items)
  use <- bool.guard(!scope_builder.mentions(scopes, import_meta), summary)
  let request = Request(specifier: specifier.raw(import_meta), attributes: [])
  let binding = DefaultImport(local: import_meta)
  ModuleSummary(
    ..summary,
    imports: list.append(summary.imports, [#(request, [binding])]),
    requested: list.append(summary.requested, [
      ModuleRequest(request:, phase: Evaluation),
    ]),
  )
}

pub fn analyze(items: List(ast.ModuleItem)) -> ModuleSummary {
  let empty =
    ModuleSummary(
      imports: [],
      exports: [],
      requested: [],
      has_source_phase: False,
    )
  let acc = list.fold(items, empty, analyze_item)
  ModuleSummary(
    imports: list.reverse(acc.imports),
    exports: list.reverse(acc.exports),
    requested: merge_requests(list.reverse(acc.requested)),
    has_source_phase: acc.has_source_phase,
  )
}

fn analyze_item(acc: ModuleSummary, item: ast.ModuleItem) -> ModuleSummary {
  case item {
    ast.ImportDeclaration(specifiers:, source:, attributes:, phase:, ..) -> {
      let request_phase = case phase {
        ast.PhaseDefer -> Deferred
        ast.PhaseEvaluation | ast.PhaseSource -> Evaluation
      }
      let request = Request(specifier: specifier.raw(source), attributes:)
      ModuleSummary(
        imports: [
          #(request, declaration_bindings(specifiers, phase)),
          ..acc.imports
        ],
        exports: acc.exports,
        requested: [
          ModuleRequest(request:, phase: request_phase),
          ..acc.requested
        ],
        has_source_phase: acc.has_source_phase || phase == ast.PhaseSource,
      )
    }
    ast.StatementItem(_) -> acc
    ast.ExportDeclaration(..)
    | ast.ExportNamed(..)
    | ast.ExportDefaultDeclaration(..)
    | ast.ExportAllDeclaration(..) -> {
      let entries = export_entries(item)
      let exports =
        list.fold(entries, acc.exports, fn(exports, entry) {
          [entry, ..exports]
        })
      // §16.2.1.3: `export {} from "m"` still requested m
      let requested = case item {
        ast.ExportNamed(source: Some(source), attributes:, ..) -> [
          ModuleRequest(
            request: Request(specifier: specifier.raw(source), attributes:),
            phase: Evaluation,
          ),
          ..acc.requested
        ]
        ast.ExportNamed(source: None, ..)
        | ast.ExportDeclaration(..)
        | ast.ExportDefaultDeclaration(..)
        | ast.ExportAllDeclaration(..)
        | ast.ImportDeclaration(..)
        | ast.StatementItem(_) -> acc.requested
      }
      let requested =
        list.fold(entries, requested, fn(requested, entry) {
          case request_of_entry(entry) {
            Ok(request) -> [request, ..requested]
            Error(Nil) -> requested
          }
        })
      ModuleSummary(..acc, exports:, requested:)
    }
  }
}

fn request_of_entry(entry: ExportEntry) -> Result(ModuleRequest, Nil) {
  case entry {
    ReExport(request:, ..)
    | ReExportAll(request:)
    | ReExportNamespace(request:, ..) ->
      Ok(ModuleRequest(request:, phase: Evaluation))
    LocalExport(..) -> Error(Nil)
  }
}

// dedups by modulerequestsequal; the first eager request sets phase and
// position
fn merge_requests(requested: List(ModuleRequest)) -> List(ModuleRequest) {
  let merged: List(ModuleRequest) = []
  list.fold(requested, merged, fn(merged, request) {
    let seen =
      list.find(merged, fn(existing) { existing.request == request.request })
    case seen, request.phase {
      Error(Nil), _ -> list.append(merged, [request])
      Ok(ModuleRequest(phase: Evaluation, ..)), _ -> merged
      Ok(ModuleRequest(phase: Deferred, ..)), Deferred -> merged
      Ok(ModuleRequest(phase: Deferred, ..)), Evaluation ->
        list.append(
          list.filter(merged, fn(e) { e.request != request.request }),
          [request],
        )
    }
  })
}

fn declaration_bindings(
  specifiers: List(ast.ImportSpecifier),
  declaration_phase: ast.ImportPhase,
) -> List(ImportBinding) {
  let phase = case declaration_phase {
    ast.PhaseDefer -> Deferred
    ast.PhaseEvaluation | ast.PhaseSource -> Evaluation
  }
  list.map(specifiers, fn(spec) {
    case spec {
      ast.ImportNamedSpecifier(imported:, local:, ..) ->
        NamedImport(imported:, local:)
      ast.ImportDefaultSpecifier(local:, ..) -> DefaultImport(local:)
      ast.ImportNamespaceSpecifier(local:, ..) ->
        NamespaceImport(local:, phase:)
    }
  })
}

fn export_entries(item: ast.ModuleItem) -> List(ExportEntry) {
  case item {
    ast.ExportDeclaration(declaration:, ..) -> declaration_exports(declaration)
    ast.ExportNamed(specifiers:, source: None, ..) ->
      list.map(specifiers, fn(spec) {
        case spec {
          ast.ExportSpecifier(local:, exported:, ..) ->
            LocalExport(export_name: exported, local_name: local)
        }
      })
    // §16.2.3.7 named default decls bind their own name
    ast.ExportDefaultDeclaration(
      declaration: ast.FunctionExpression(
        name: Some(ast.NamedBinding(name:, ..)),
        ..,
      ),
      ..,
    ) -> [LocalExport(export_name: "default", local_name: name)]
    ast.ExportDefaultDeclaration(
      declaration: ast.ClassExpression(
        name: Some(ast.NamedBinding(name:, ..)),
        ..,
      ),
      ..,
    ) -> [LocalExport(export_name: "default", local_name: name)]
    ast.ExportDefaultDeclaration(..) -> [
      LocalExport(export_name: "default", local_name: default_export_local_name),
    ]
    ast.ExportNamed(specifiers:, source: Some(source), attributes:, ..) -> {
      let request = Request(specifier: specifier.raw(source), attributes:)
      list.map(specifiers, fn(spec) {
        case spec {
          ast.ExportSpecifier(local:, exported:, ..) ->
            ReExport(export_name: exported, imported_name: local, request:)
        }
      })
    }
    ast.ExportAllDeclaration(exported: Some(name), source:, attributes:, ..) -> [
      ReExportNamespace(
        export_name: name,
        request: Request(specifier: specifier.raw(source), attributes:),
      ),
    ]
    ast.ExportAllDeclaration(exported: None, source:, attributes:, ..) -> [
      ReExportAll(request: Request(
        specifier: specifier.raw(source),
        attributes:,
      )),
    ]
    ast.StatementItem(_) | ast.ImportDeclaration(..) -> []
  }
}

fn declaration_exports(declaration: ast.Declaration) -> List(ExportEntry) {
  case declaration {
    ast.DeclareVariable(declarations:, ..) ->
      list.flat_map(declarations, fn(decl) {
        ast.pattern_bound_names(decl.id) |> list.map(self_export)
      })
    ast.DeclareFunction(function:) -> binding_exports(function.name)
    ast.DeclareClass(name:, ..) -> binding_exports(name)
  }
}

fn binding_exports(name: Option(ast.NamedBinding)) -> List(ExportEntry) {
  ast.binding_name(name)
  |> option.map(fn(n) { [self_export(n)] })
  |> option.unwrap([])
}

fn self_export(name: String) -> ExportEntry {
  LocalExport(export_name: name, local_name: name)
}
