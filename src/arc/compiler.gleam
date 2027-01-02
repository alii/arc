import arc/bytecode/lazy.{type LazyFunction, LazyFunction}
import arc/bytecode/lexical.{type CodeKind, type LexicalSlots}
import arc/bytecode/line_table
import arc/bytecode/opcode
import arc/bytecode/packed_ops
import arc/compiler/assemble
import arc/compiler/ast_util
import arc/compiler/emit
import arc/compiler/grouped_locals
import arc/compiler/name_id.{type NameId}
import arc/compiler/registers
import arc/compiler/scope.{CaptureBinding, CaptureSeed}
import arc/compiler/scope_analysis
import arc/compiler/scope_builder
import arc/internal/tuple_array
import arc/module/summary
import arc/parser
import arc/parser/ast
import arc/parser/packed_syntax
import arc/rt/bytecode.{type FuncTemplate, FuncTemplate}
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
  function_template(child, tree, root)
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
  scopes: scope_builder.ScopeBuilder,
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
    // what the functions left for their first calls compile from, if any is
    packed: Option(BitArray),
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
  scopes: scope_builder.ScopeBuilder,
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
  // taken out here, so that the scopes can go once the tree is made
  let packed = scopes.unit.packed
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
    template: top_template(
      out.top,
      tree,
      evals_see_it: False,
      use_registers: !has_tla,
    ),
    packed:,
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
  scopes: scope_builder.ScopeBuilder,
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
  scopes: scope_builder.ScopeBuilder,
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
  scopes: scope_builder.ScopeBuilder,
  caller: DirectEvalCaller,
) -> Result(FuncTemplate, CompileError) {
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
  ))
  // §19.2.1.1 evaldeclarationinstantiation step 3.d
  use Nil <- result.try(case out.is_strict {
    True -> Ok(Nil)
    False -> check_var_conflicts(body, caller)
  })
  Ok(top_template(out, tree, evals_see_it: True, use_registers: True))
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
  scopes: scope_builder.ScopeBuilder,
  top_lex: scope.TopLevelLex,
  deletable_global_vars deletable_global_vars: Bool,
) -> Result(FuncTemplate, CompileError) {
  let opts = scope.AnalyzeOpts(..scope.default_analyze_opts(), top_lex:)
  // taken out here, so that the scopes can go once the tree is made
  let packed = scopes.unit.packed
  let tree = scope_analysis.finalize(scopes, opts)
  use top <- result.map(emit.program(
    stmts,
    tree,
    deletable_global_vars:,
    keeps_syntax: option.map(packed, opcode.KeepSyntax),
  ))
  top_template(top, tree, evals_see_it: True, use_registers: True)
}

fn top_template(
  top: emit.FunctionCode,
  tree: scope.ScopeTree,
  // whether the direct evals in it run as such
  evals_see_it evals_see_it: Bool,
  use_registers use_registers: Bool,
) -> FuncTemplate {
  let info = scope.function_info(tree, scope.root_scope_id)
  let has_direct_eval = evals_see_it && info.contains_direct_eval
  template_of(
    top,
    tree,
    info,
    [],
    has_direct_eval:,
    use_registers: use_registers && !has_direct_eval,
    trims: False,
  )
}

fn template_of(
  function: emit.FunctionCode,
  tree: scope.ScopeTree,
  info: scope.FunctionInfo,
  env_descriptors: List(Int),
  has_direct_eval has_direct_eval: Bool,
  use_registers use_registers: Bool,
  // whether calls are all that lay the frame out and look into it
  trims trims: Bool,
) -> FuncTemplate {
  let functions = list.map(function.children, child_template(_, tree, info))
  let nested_captures = function.nested_captures
  // where a slot went, if it is still a slot
  let moved = fn(slot) {
    case nested_captures {
      0 -> slot
      nested if slot < nested -> panic as "nested capture taken for a slot"
      nested -> slot - nested + 1
    }
  }
  let captured =
    list.map(functions, fn(child) { child.env_descriptors })
    |> list.append(function.lent)
    |> list.flatten
    |> list.filter(fn(slot) { slot >= nested_captures })
  let lexical = lexical.map_slots(info.lexical, moved)
  let lexical = case trims {
    True -> trimmed(lexical, function.lexical_read, list.map(captured, moved))
    False -> lexical
  }
  let index = fn(slot) { lexical.trimmed_slot(lexical, moved(slot)) }
  let grouped = {
    use <- bool.guard(!trims || !use_registers, None)
    let from =
      list.length(env_descriptors)
      + lexical.owned_slot_count(info.lexical)
      + function.arity
    grouped_locals.group(
      function.code,
      from:,
      before: index(from),
      count: function.local_count,
      captured:,
    )
  }
  let #(code, local_count, index) = case grouped {
    None -> #(function.code, index(function.local_count), index)
    Some(#(code, layout)) -> #(code, layout.local_count, fn(slot) {
      case slot < layout.from {
        True -> index(slot)
        False -> grouped_locals.placed(layout, slot)
      }
    })
  }
  let position = fn(slot) { index(slot) + 1 }
  let slots =
    assemble.Slots(
      nested: nested_captures,
      position: case grouped {
        None -> positions(lexical, nested_captures)
        Some(_) -> position
      },
      size: local_count,
    )
  let assemble.Assembled(ops:, lines:, uses:) = assemble.assemble(code, slots)
  let regs = case use_registers {
    True ->
      registers.assign_regs(uses, local_count, list.map(captured, position))
    False -> bytecode.NoRegs
  }
  FuncTemplate(
    name: function.name,
    arity: function.arity,
    length: function.length,
    local_count:,
    bytecode: packed_ops.from_list(ops),
    lines:,
    functions: tuple_array.from_list(functions),
    env_descriptors:,
    is_strict: function.is_strict,
    is_arrow: function.is_arrow,
    is_derived_constructor: function.is_derived_constructor,
    is_generator: function.is_generator,
    is_async: function.is_async,
    is_constructor: function.is_constructor,
    is_class_constructor: function.is_class_constructor,
    has_direct_eval:,
    lexical:,
    code_kind: function.code_kind,
    regs:,
    nested_captures:,
    code: tuple_array.from_list([]),
    id: 0,
  )
}

// where the frame has the slots behind the nested captures, counted from 1
fn positions(lexical: lexical.LexicalSlots, nested: Int) -> fn(Int) -> Int {
  let skipped = int.max(nested - 1, 0)
  let moved = fn(slot) {
    case slot < nested {
      True -> panic as "nested capture taken for a slot"
      False -> slot - skipped + 1
    }
  }
  case lexical {
    lexical.TrimmedLexicalSlots(base:, keeps_this:) -> {
      let last = base + 1
      let gone = case keeps_this {
        True -> lexical.owned_lexical_slot_count - 1
        False -> lexical.owned_lexical_slot_count
      }
      fn(slot) {
        case moved(slot) {
          at if at > last -> at - gone
          at -> at
        }
      }
    }
    _ -> moved
  }
}

// every call fills the lexical slots in, and most code never reads them
fn trimmed(
  slots: lexical.LexicalSlots,
  read: lexical.LexicalRefs,
  captured: List(Int),
) -> lexical.LexicalSlots {
  case slots {
    lexical.OwnedLexicalSlots(base:) -> {
      let needs = fn(ref) {
        lexical.refs_get(read, ref)
        || list.contains(captured, base + lexical.ref_offset(ref))
      }
      case
        needs(lexical.ActiveFuncRef)
        || needs(lexical.HomeObjectRef)
        || needs(lexical.NewTargetRef)
      {
        True -> slots
        False ->
          lexical.TrimmedLexicalSlots(base:, keeps_this: needs(lexical.ThisRef))
      }
    }
    _ -> slots
  }
}

fn indexed_names(names: List(String)) -> Dict(String, Int) {
  list.index_map(names, fn(n, i) { #(n, i) }) |> dict.from_list
}

fn child_template(
  child: emit.Child,
  tree: scope.ScopeTree,
  parent: scope.FunctionInfo,
) -> FuncTemplate {
  case child {
    emit.Waits(stub) -> stub_template(stub)
    emit.Compiled(function) -> function_template(function, tree, parent)
  }
}

fn function_template(
  function: emit.FunctionCode,
  tree: scope.ScopeTree,
  parent: scope.FunctionInfo,
) -> FuncTemplate {
  let info = scope.function_info(tree, function.scope_id)
  let env_descriptors =
    list.map(info.captures, fn(c) { c.parent_slot })
    |> list.append(scope.lexical_capture_parent_slots(info, parent))
  template_of(
    function,
    tree,
    info,
    env_descriptors,
    has_direct_eval: info.contains_direct_eval,
    use_registers: !info.eval_in_subtree,
    trims: !info.eval_in_subtree && !function.is_derived_constructor,
  )
}

// closures of a lazy function of one kind start with this template, whose
// body only compiles itself. Each holds env_size captures, the last being the
// function's record, then the four lexical slots, so the first call finds the
// function object there whatever the real layout is
fn stub_template(stub: emit.Stub) -> FuncTemplate {
  let emit.Stub(
    env_size:,
    is_strict:,
    is_arrow:,
    is_generator:,
    is_async:,
    is_constructor:,
    code_kind:,
  ) = stub
  FuncTemplate(
    name: None,
    arity: 0,
    length: 0,
    local_count: env_size + lexical.owned_lexical_slot_count,
    bytecode: packed_ops.from_list([
      opcode.CompileSelf,
      opcode.Return,
    ]),
    lines: line_table.from_list([0, 0]),
    functions: tuple_array.from_list([]),
    env_descriptors: [],
    is_strict:,
    is_arrow:,
    is_derived_constructor: False,
    is_generator:,
    is_async:,
    is_constructor:,
    is_class_constructor: False,
    has_direct_eval: False,
    lexical: lexical.OwnedLexicalSlots(base: env_size),
    code_kind:,
    regs: bytecode.NoRegs,
    nested_captures: 0,
    code: tuple_array.from_list([]),
    id: 0,
  )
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
