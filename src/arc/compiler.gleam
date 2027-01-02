import arc/bytecode/lazy.{type LazyFunction, LazyFunction}
import arc/bytecode/lexical.{type CodeKind, type LexicalSlots}
import arc/bytecode/opcode
import arc/bytecode/source_text.{type UnitSource, UnitSource}
import arc/compiler/ast_util
import arc/compiler/compile_task
import arc/compiler/emit
import arc/compiler/name_id.{type NameId}
import arc/compiler/scope.{CaptureBinding, CaptureSeed}
import arc/compiler/scope_analysis
import arc/compiler/scope_builder.{type ScopeBuilder}
import arc/compiler/template
import arc/module/summary
import arc/parser
import arc/parser/ast
import arc/parser/packed_syntax
import arc/rt/bytecode.{type FuncTemplate}
import gleam/bool
import gleam/dict.{type Dict}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set

pub type CompileError =
  emit.EmitError

/// compiles the one function `function` describes from the syntax its unit keeps
/// packed, and gives the same template a whole-unit compile would. The functions
/// inside it that the parser left for later wait for their own first calls
pub fn compile_function_alone(
  packed: BitArray,
  function: LazyFunction,
) -> Result(FuncTemplate, CompileError) {
  let LazyFunction(
    at:,
    parent_slots:,
    name:,
    free: seeds,
    holders:,
    lexical: packed_lexical,
    code_kind:,
    ..,
  ) = function
  let lexical_seeds = lazy.unpack_lexical(packed_lexical)
  let packed_syntax.Unpacked(form:, strict:, function: literal, free:, scopes:) =
    packed_syntax.unpack(packed, at)
  let unseeded =
    scope.AnalyzeOpts(
      ..scope.default_analyze_opts(),
      strict:,
      root_may_own_lexical: False,
    )
  // the syntax comes with the names it uses, and the record says which of them
  // the parent supplies and how
  let captures =
    list.zip(free, lazy.unpack_free(seeds))
    |> list.filter_map(fn(name) {
      option.map(name.1, fn(seed) { #(name.0, seed) }) |> option.to_result(Nil)
    })
  // any name does for what the evals of the functions around it declared, if code
  // can't write it
  let holders = {
    use n <- list.map(
      list.repeat(Nil, holders) |> list.index_map(fn(_, n) { n }),
    )
    "<holder" <> int.to_string(n) <> ">"
  }
  let captures =
    list.append(captures, {
      use name <- list.map(holders)
      #(
        name,
        CaptureSeed(
          boxed: True,
          once: False,
          declared_kind: CaptureBinding,
          within: 0,
        ),
      )
    })
  // parent_slots lists the names' slots first, then the lexical refs'
  let #(name_slots, lexical_slots) =
    list.split(parent_slots, list.length(captures))
  let opts =
    scope.AnalyzeOpts(
      ..unseeded,
      parent_names: dict.from_list(list.zip(
        list.map(captures, fn(capture) { capture.0 }),
        name_slots,
      )),
      parent_seeds: dict.from_list(captures),
      holders: {
        use name <- list.map(holders)
        scope.Holder(variable: name_id.of(name), of_with: False)
      },
      lexical_captures: dict.from_list(list.zip(
        list.map(lexical_seeds, fn(seed) { seed.0 }),
        lexical_slots,
      )),
      lexical_captures_boxed: {
        let boxed = fn(ref) {
          list.any(lexical_seeds, fn(seed) { seed.0 == ref && seed.1 })
        }
        lexical.LexicalRefs(
          this: boxed(lexical.ThisRef),
          active_func: boxed(lexical.ActiveFuncRef),
          home_object: boxed(lexical.HomeObjectRef),
          new_target: boxed(lexical.NewTargetRef),
        )
      },
    )
  let tree = scope_analysis.lay_out(scopes, opts)
  use child <- result.map(emit.function_alone(
    literal,
    tree,
    form,
    name,
    strict:,
    code_kind:,
  ))
  let root = scope.function_info(tree, scope.root_scope_id)
  template.of_function(child, tree, root)
}

pub fn error_message(err: CompileError) -> String {
  case err {
    emit.BreakOutsideLoop -> "break outside loop"
    emit.ContinueOutsideLoop -> "continue outside loop"
    emit.EarlySyntaxError(message:) -> message
    emit.UnsupportedFeature(feature:) -> "unsupported: " <> feature
    emit.NonMemberLValue -> internal_error("non-member lvalue")
    emit.AnonymousClassDeclaration ->
      internal_error("anonymous class declaration")
    emit.NonCompoundAssignOperator ->
      internal_error("non-compound operator in compound assignment")
    emit.MultiDeclaratorForHead ->
      internal_error("for-in/of head with multiple declarators")
    emit.AccessorInDestructuringPattern ->
      internal_error("accessor/method in destructuring assignment")
    emit.NonMemberDefaultTarget -> internal_error("keyed member default target")
    emit.BareSuperExpression -> internal_error("bare super expression")
    emit.BareSpreadElement -> internal_error("bare spread element")
    emit.InvalidUpdateTarget -> internal_error("invalid ++/-- target")
    emit.InvalidCompoundAssignTarget ->
      internal_error("invalid compound-assignment target")
    emit.NonGenericUnaryOperator ->
      internal_error("typeof/delete in generic unary expression")
  }
}

fn internal_error(context: String) -> String {
  "internal compiler error: " <> context
}

pub type DirectEvalCaller {
  DirectEvalCaller(
    // its names are seeded into capture slots 0..n-1 in their order
    place: opcode.EvalPlace,
    lexical: LexicalSlots,
    code_kind: CodeKind,
    is_strict: Bool,
  )
}

pub fn compile_script(
  body: List(ast.StmtWithLine),
  scopes: ScopeBuilder,
) -> Result(FuncTemplate, CompileError) {
  compile_top_level(
    body,
    scopes,
    scope.LocalLexical,
    deletable_global_vars: False,
  )
}

pub type CompiledModuleBody {
  CompiledModuleBody(
    template: FuncTemplate,
    // what its functions need of it later, if it has any
    source: Option(UnitSource),
    export_names: Dict(String, Int),
    // each with the op that makes its closure
    hoisted_funcs: List(#(String, opcode.Op)),
    export_seeds: Dict(String, ExportSeed),
    has_tla: Bool,
  )
}

pub type ExportSeed {
  SeedUndefined
  SeedUninitialized
}

// imports are boxed captures 0..n-1, and exports are always boxed so their
// bindings stay live
pub fn compile_module(
  items: List(ast.ModuleItem),
  scopes: ScopeBuilder,
  summary: summary.ModuleSummary,
) -> Result(CompiledModuleBody, CompileError) {
  let opts =
    scope.AnalyzeOpts(
      ..scope.default_analyze_opts(),
      top_lex: scope.LocalLexical,
      strict: True,
      parent_names: indexed_names(summary.binding_local_names(summary.imports)),
      linker_seeded_exports: set.from_list(local_export_names(summary.exports)),
    )
  let #(source, scopes) = take_source(scopes)
  compile_task.between_steps()
  let tree = scope_analysis.finalize(scopes, opts)
  use out <- result.map(emit.module(items, tree))
  let has_tla = {
    use op <- list.any(out.top.code)
    case op {
      opcode.IrFinal(opcode.Await) -> True
      _ -> False
    }
  }
  CompiledModuleBody(
    // one that awaits parks with raw locals, as every coroutine frame does
    template: template.of_unit(
      out.top,
      tree,
      evals_see_it: False,
      use_registers: !has_tla,
    ),
    source:,
    export_names: {
      let root = scope.get(tree, scope.root_scope_id)
      use names, scope.VisibleName(name:, slot:, ..) <- list.fold(
        scope.visible_names(root),
        dict.new(),
      )
      dict.insert(names, name, slot)
    },
    hoisted_funcs: out.hoisted_funcs,
    export_seeds: module_export_seeds(items, summary.exports),
    has_tla:,
  )
}

fn local_export_names(exports: List(summary.ExportEntry)) -> List(String) {
  list.filter_map(exports, fn(entry) {
    case entry {
      summary.LocalExport(local_name:, ..) -> Ok(local_name)
      _ -> Error(Nil)
    }
  })
}

// todo: anonymous export default function should seed undefined too
fn module_export_seeds(
  items: List(ast.ModuleItem),
  exports: List(summary.ExportEntry),
) -> Dict(String, ExportSeed) {
  let undef =
    ast_util.module_items_to_stmts(items)
    |> ast_util.var_scoped_names
    |> set.from_list
  local_export_names(exports)
  |> list.map(fn(name) {
    case set.contains(undef, name) {
      True -> #(name, SeedUndefined)
      False -> #(name, SeedUninitialized)
    }
  })
  |> dict.from_list
}

// top-level lexicals go in the global record so they persist
pub fn compile_repl(
  body: List(ast.StmtWithLine),
  scopes: ScopeBuilder,
) -> Result(FuncTemplate, CompileError) {
  compile_top_level(
    body,
    scopes,
    scope.GlobalLexical,
    deletable_global_vars: False,
  )
}

// indirect eval, where the globals it introduces can be deleted (§19.2.1.3)
pub fn compile_eval(
  body: List(ast.StmtWithLine),
  scopes: ScopeBuilder,
) -> Result(FuncTemplate, CompileError) {
  compile_top_level(
    body,
    scopes,
    scope.LocalLexical,
    deletable_global_vars: True,
  )
}

pub fn compile_eval_direct(
  body: List(ast.StmtWithLine),
  scopes: ScopeBuilder,
  caller: DirectEvalCaller,
) -> Result(FuncTemplate, CompileError) {
  let #(source, scopes) = take_source(scopes)
  let tree = scope_analysis.finalize(scopes, direct_eval_opts(caller, body))
  // §14.11.1 with is illegal when the caller makes the eval strict
  use <- bool.guard(
    caller.is_strict && contains_with(tree),
    Error(emit.EarlySyntaxError("'with' not allowed in strict mode")),
  )
  use out <- result.try(emit.eval_direct(
    body,
    tree,
    caller.is_strict,
    caller.place,
    caller.code_kind,
    keeps_source: option.map(source, opcode.KeepSource),
  ))
  // §19.2.1.1 evaldeclarationinstantiation step 3.d
  use Nil <- result.try(case out.is_strict {
    True -> Ok(Nil)
    False -> check_var_conflicts(body, caller)
  })
  Ok(template.of_unit(out, tree, evals_see_it: True, use_registers: True))
}

fn direct_eval_opts(
  caller: DirectEvalCaller,
  body: List(ast.StmtWithLine),
) -> scope.AnalyzeOpts {
  // finalize does not scan directives, so check the body too
  let strict = caller.is_strict || ast_util.has_use_strict_directive(body)
  let holders = {
    use holder <- list.map(caller.place.holders)
    scope.Holder(..holder, variable: name_id.of(callers(holder.variable)))
  }
  let variables = list.map(caller.place.holders, fn(holder) { holder.variable })
  let visible = {
    use variable <- list.map(caller.place.visible)
    let id = name_id.of(variable.name)
    case list.contains(variables, id) {
      True -> scope.VisibleName(..variable, name: callers(id))
      False -> variable
    }
  }
  let parent_names =
    indexed_names(list.map(visible, fn(variable) { variable.name }))
  let parent_seeds =
    list.map(visible, fn(variable) {
      let scope.VisibleName(name:, declared_kind:, within:, ..) = variable
      #(name, CaptureSeed(boxed: True, once: False, declared_kind:, within:))
    })
    |> dict.from_list
  // lexical box refs come after the names, one slot for each ref the caller has
  let lexical_captures = {
    use ref <- lexical.number_refs(from: list.length(caller.place.visible))
    option.is_some(lexical.slot_of(caller.lexical, ref))
  }
  let vars_go_to = case strict, eval_holder(holders) {
    False, Some(holder) -> scope.ToHolder(holder)
    _, _ -> scope.ToGlobal
  }
  scope.AnalyzeOpts(
    ..scope.default_analyze_opts(),
    top_lex: scope.LocalLexical,
    vars_go_to:,
    strict:,
    parent_names:,
    parent_seeds:,
    lexical_captures:,
    holders:,
  )
}

// a name that no scope of the eval gives a holder of its own
fn callers(holder: NameId) -> String {
  "^" <> name_id.text(holder)
}

// where the function that a sloppy direct eval is in has what its evals declare,
// none when the eval is in no function
fn eval_holder(holders: List(scope.Holder)) -> Option(scope.Holder) {
  list.find(holders, fn(holder) { !holder.of_with }) |> option.from_result
}

fn contains_with(tree: scope.ScopeTree) -> Bool {
  list.any(dict.values(tree.scopes), fn(s) { scope.is_with_kind(s.kind) })
}

fn compile_top_level(
  stmts: List(ast.StmtWithLine),
  scopes: ScopeBuilder,
  top_lex: scope.TopLevelLex,
  deletable_global_vars deletable_global_vars: Bool,
) -> Result(FuncTemplate, CompileError) {
  let opts = scope.AnalyzeOpts(..scope.default_analyze_opts(), top_lex:)
  let #(source, scopes) = take_source(scopes)
  compile_task.between_steps()
  let tree = scope_analysis.finalize(scopes, opts)
  use top <- result.map(emit.program(
    stmts,
    tree,
    deletable_global_vars:,
    keeps_source: option.map(source, opcode.KeepSource),
  ))
  template.of_unit(top, tree, evals_see_it: True, use_registers: True)
}

// What the functions need of the unit later, and the scopes without it. This
// comes ahead of compiling, which would hold on to the whole text otherwise
fn take_source(scopes: ScopeBuilder) -> #(Option(UnitSource), ScopeBuilder) {
  let scope_builder.Unit(packed:, text:, ..) as unit = scopes.unit
  let source = case packed, text {
    None, None -> None
    _, _ -> {
      use <- bool.guard(!scope_builder.has_functions(scopes), None)
      Some(UnitSource(packed:, text: option.map(text, source_text.keep)))
    }
  }
  let unit = scope_builder.Unit(..unit, packed: None, text: None)
  #(source, scope_builder.ScopeBuilder(..scopes, unit:))
}

fn indexed_names(names: List(String)) -> Dict(String, Int) {
  list.index_map(names, fn(n, i) { #(n, i) }) |> dict.from_list
}

// a var of a sloppy direct eval is the caller's, so nothing between the two may
// have a let of its name
fn check_var_conflicts(
  body: List(ast.StmtWithLine),
  caller: DirectEvalCaller,
) -> Result(Nil, CompileError) {
  let found =
    ast_util.var_scoped_names(body)
    |> list.find(list.contains(caller.place.no_vars, _))
  case found {
    Ok(name) ->
      Error(emit.EarlySyntaxError(
        "Identifier '" <> name <> "' has already been declared",
      ))
    Error(Nil) -> Ok(Nil)
  }
}

pub type SourceKind {
  ScriptSource
  ModuleSource
  ReplSource
}

pub type SourceError {
  Syntax(parser.ParseError)
  Compile(CompileError)
}

pub fn format_source_error(err: SourceError) -> String {
  case err {
    Syntax(parse_err) -> "SyntaxError: " <> parser.error_to_string(parse_err)
    Compile(compile_err) -> "compile error: " <> error_message(compile_err)
  }
}

pub fn compile_source(
  kind: SourceKind,
  source: String,
) -> Result(FuncTemplate, SourceError) {
  case kind {
    ScriptSource -> {
      use #(body, scopes) <- result.try(
        parser.parse_script(source) |> result.map_error(Syntax),
      )
      compile_script(body, scopes) |> result.map_error(Compile)
    }
    ReplSource -> {
      use #(body, scopes) <- result.try(
        parser.parse_script(source) |> result.map_error(Syntax),
      )
      compile_repl(body, scopes) |> result.map_error(Compile)
    }
    ModuleSource -> {
      use #(items, scopes) <- result.try(
        parser.parse_module(source) |> result.map_error(Syntax),
      )
      use compiled <- result.map(
        compile_module(items, scopes, summary.of_module(items, scopes))
        |> result.map_error(Compile),
      )
      compiled.template
    }
  }
}
