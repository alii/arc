import arc/bytecode/lazy.{type LazyFunction, LazyFunction}
import arc/bytecode/lexical.{type CodeKind, type LexicalSlots}
import arc/bytecode/line_table
import arc/bytecode/opcode
import arc/compiler/assemble
import arc/compiler/ast_util
import arc/compiler/emit
import arc/compiler/registers
import arc/compiler/scope
import arc/compiler/scope_analysis
import arc/compiler/scope_builder
import arc/internal/tuple_array
import arc/module/summary
import arc/parser
import arc/parser/ast
import arc/parser/places.{type Places}
import arc/rt/bytecode.{
  type EvalNameTable, type FuncTemplate, type VarEnvKind, EvalNameTable,
  FrameVarEnv, FuncTemplate, GlobalVarEnv,
}
import gleam/bool
import gleam/dict.{type Dict}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set.{type Set}

pub type CompileError =
  emit.EmitError

pub type AloneError {
  AloneParseError(parser.ParseError)
  AloneCompileError(CompileError)
}

/// compiles the one function `function` describes from the unit's text, and
/// gives the same template a whole-unit compile would. With `lazy`, the plain
/// functions inside it wait for their own first calls
pub fn compile_function_alone(
  bytes: BitArray,
  is_module is_module: Bool,
  function function: LazyFunction,
  // compile the plain functions inside it on their first calls
  lazy lazy: Bool,
) -> Result(FuncTemplate, AloneError) {
  let LazyFunction(
    source:,
    parent_slots:,
    name:,
    free:,
    lexical: packed_lexical,
    code_kind:,
    ..,
  ) = function
  let lexical_seeds = lazy.unpack_lexical(packed_lexical)
  let mode = case is_module {
    True -> parser.Module
    False -> parser.Script
  }
  use #(literal, scopes) <- result.try(
    parser.parse_function_at(bytes, mode, source, lazy:)
    |> result.map_error(AloneParseError),
  )
  let unseeded =
    scope.AnalyzeOpts(
      ..scope.default_analyze_opts(),
      strict: source.strict,
      root_may_own_lexical: False,
    )
  // its text gives the names it uses, and the stub kept which of them the
  // parent supplies and how
  let captures =
    list.zip(
      scope_analysis.lone_free_names(scopes, unseeded),
      lazy.unpack_free(free),
    )
    |> list.filter_map(fn(name) {
      option.map(name.1, fn(seed) { #(name.0, seed) }) |> option.to_result(Nil)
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
  let tree = scope_analysis.finalize(scopes, opts)
  use #(child, tree) <- result.map(
    emit.function_alone(
      literal,
      tree,
      source.form,
      name,
      strict: source.strict,
      code_kind:,
    )
    |> result.map_error(AloneCompileError),
  )
  compile_child(child, tree, scope.root_scope_id)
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
    // seeded into capture slots 0..n-1 in this order
    slot_names: List(String),
    lexical: LexicalSlots,
    code_kind: CodeKind,
    is_strict: Bool,
    var_env: VarEnvKind,
    param_scope_names: List(String),
    with_names: List(String),
    private_names: List(String),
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
    text: Option(BitArray),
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
  let text = text_for_later(scopes)
  let tree = scope_analysis.finalize(scopes, opts)
  use out <- result.map(emit.module(items, tree))
  let template = finish_top_level(out, lexical.ScriptCode, eval_var_env: None)
  let has_tla =
    tuple_array.to_list(template.bytecode)
    |> list.any(fn(op) { op == opcode.Await })
  CompiledModuleBody(
    template:,
    text:,
    export_names: scope.function_info(out.tree, scope.root_scope_id).slot_by_name,
    hoisted_funcs: out.module_hoisted_funcs,
    export_seeds: module_export_seeds(items, summary.exports),
    has_tla:,
  )
}

/// The source, if functions in it wait for their first call.
fn text_for_later(scopes: scope_builder.ScopeBuilder) -> Option(BitArray) {
  case scopes.any_waits {
    True -> Some(scopes.source)
    False -> None
  }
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
    caller.param_scope_names,
    caller.private_names,
  ))
  // §19.2.1.1 evaldeclarationinstantiation step 3.d
  use Nil <- result.try(case out.is_strict {
    True -> Ok(Nil)
    False -> check_param_scope_var_conflict(body, caller.param_scope_names)
  })
  Ok(finish_top_level(out, caller.code_kind, eval_var_env: Some(caller.var_env)))
}

fn direct_eval_opts(
  caller: DirectEvalCaller,
  body: List(ast.StmtWithLine),
) -> scope.AnalyzeOpts {
  // finalize does not scan directives, so check the body too
  let strict = caller.is_strict || ast_util.has_use_strict_directive(body)
  let parent_names = indexed_names(caller.slot_names)
  // lexical box refs come after the names, one slot for each ref the caller has
  let lexical_captures = {
    use ref <- lexical.number_refs(from: list.length(caller.slot_names))
    option.is_some(lexical.slot_of(caller.lexical, ref))
  }
  // every with holder must be one of caller.slot_names
  let with_stack =
    list.map(caller.with_names, fn(n) {
      let assert Ok(slot) = dict.get(parent_names, n)
        as "direct-eval caller's with-holder is not one of its local names"
      slot
    })
  let fallthrough = case strict || caller.var_env == GlobalVarEnv {
    True -> scope.ToGlobal
    False -> scope.ToEvalEnv
  }
  scope.AnalyzeOpts(
    ..scope.default_analyze_opts(),
    top_lex: scope.LocalLexical,
    fallthrough:,
    strict:,
    parent_names:,
    lexical_captures:,
    with_stack:,
  )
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
  let text = text_for_later(scopes)
  let tree = scope_analysis.finalize(scopes, opts)
  use out <- result.map(emit.program(stmts, tree, deletable_global_vars:))
  // functions left for later are compiled from the script's text, so the
  // script hands it over before anything else
  let out = case text {
    Some(source) ->
      emit.EmitOutput(..out, code: [
        opcode.IrFinal(opcode.KeepUnitText(source, is_module: False)),
        ..out.code
      ])
    None -> out
  }
  finish_top_level(out, lexical.ScriptCode, eval_var_env: Some(GlobalVarEnv))
}

fn finish_top_level(
  out: emit.EmitOutput,
  code_kind: CodeKind,
  eval_var_env eval_var_env: Option(VarEnvKind),
) -> FuncTemplate {
  let info = scope.function_info(out.tree, scope.root_scope_id)
  let functions = compile_children(out.children, out.tree, scope.root_scope_id)
  let local_names = case eval_var_env, info.contains_direct_eval {
    Some(var_env), True -> Some(eval_name_table(var_env, info))
    _, _ -> None
  }
  build_template(
    out.code,
    info,
    functions,
    [],
    local_names,
    is_strict: out.is_strict,
    code_kind:,
    // a module that awaits parks with raw locals, as every coroutine frame does
    use_registers: option.is_none(local_names)
      && !list.contains(out.code, opcode.IrFinal(opcode.Await)),
    trims: False,
    places: out.tree.places,
  )
}

fn eval_name_table(
  var_env: VarEnvKind,
  info: scope.FunctionInfo,
) -> EvalNameTable {
  EvalNameTable(var_env:, names: dict.to_list(info.slot_by_name))
}

fn build_template(
  code: List(opcode.IrOp),
  info: scope.FunctionInfo,
  functions: List(FuncTemplate),
  env_descriptors: List(Int),
  local_names: Option(EvalNameTable),
  is_strict is_strict: Bool,
  code_kind code_kind: CodeKind,
  use_registers use_registers: Bool,
  // whether calls are all that lay the frame out and look into it
  trims trims: Bool,
  places places: Places,
) -> FuncTemplate {
  let #(assemble.Assembled(bytecode:, lines:), nested_captures) = case
    local_names
  {
    // a direct eval finds its caller's variables by slot
    Some(_) -> #(assemble.assemble(code, places), 0)
    None -> assemble_nesting(code, list.length(info.captures), places)
  }
  // where a slot of the flat layout went, if it is still a slot
  let moved = fn(slot) {
    case nested_captures {
      0 -> slot
      nested -> slot - nested + 1
    }
  }
  let captured =
    set.union(captured_slots(functions), lazily_captured_slots(bytecode))
    |> set.filter(fn(slot) { slot >= nested_captures })
    |> set.map(moved)
  let ops = tuple_array.to_list(bytecode)
  let lexical = lexical.map_slots(info.lexical, moved)
  let lexical = case trims {
    True -> trimmed(lexical, ops, captured)
    False -> lexical
  }
  let position = fn(slot) { lexical.trimmed_slot(lexical, slot) + 1 }
  let bytecode =
    list.map(ops, opcode.to_positions(_, position)) |> tuple_array.from_list
  let regs = case use_registers {
    True -> registers.assign_regs(bytecode, set.map(captured, position))
    False -> bytecode.NoRegs
  }
  FuncTemplate(
    name: None,
    arity: 0,
    length: 0,
    local_count: lexical.trimmed_slot(lexical, moved(info.local_count)),
    bytecode:,
    lines:,
    functions: tuple_array.from_list(functions),
    env_descriptors:,
    is_strict:,
    is_arrow: False,
    is_derived_constructor: False,
    is_generator: False,
    is_async: False,
    is_constructor: False,
    is_class_constructor: False,
    local_names:,
    lexical:,
    code_kind:,
    regs:,
    nested_captures:,
    code: tuple_array.from_list([]),
    id: 0,
  )
}

// every call fills the lexical slots in, and most code never reads them
fn trimmed(
  slots: lexical.LexicalSlots,
  ops: List(opcode.Op),
  captured: Set(Int),
) -> lexical.LexicalSlots {
  case slots {
    lexical.OwnedLexicalSlots(base:) -> {
      let note = fn(read, slot) {
        case slot >= base && slot < base + lexical.owned_lexical_slot_count {
          True -> set.insert(read, slot)
          False -> read
        }
      }
      let read = {
        use read, op <- list.fold(ops, captured)
        case op {
          // the arguments object names the function
          opcode.CreateArguments(..) | opcode.ApplyArguments(..) ->
            set.insert(read, base + lexical.ref_offset(lexical.ActiveFuncRef))
          _ ->
            list.fold(opcode.pinned_slots(op), read, note)
            |> list.fold(opcode.slot_uses(op), _, fn(read, used) {
              note(read, used.0)
            })
        }
      }
      case list.any([1, 2, 3], fn(i) { set.contains(read, base + i) }) {
        True -> slots
        False ->
          lexical.TrimmedLexicalSlots(
            base:,
            keeps_this: set.contains(read, base),
          )
      }
    }
    _ -> slots
  }
}

// fewer captures than this stay spread over the frame's first slots
const fewest_nested_captures = 2

// every write to a local copies the whole frame and every call fills it in,
// so captures, which never change, live outside it in one tuple
fn assemble_nesting(
  code: List(opcode.IrOp),
  captures: Int,
  places: Places,
) -> #(assemble.Assembled, Int) {
  let flat = fn() { #(assemble.assemble(code, places), 0) }
  use <- bool.lazy_guard(captures < fewest_nested_captures, flat)
  // rewrite capture reads first so none gets fused into an op that wants a slot
  let assembled =
    list.map(code, fn(ir) {
      case ir {
        opcode.IrFinal(opcode.GetLocal(i)) if i < captures ->
          opcode.IrFinal(opcode.GetEnv(i))
        _ -> ir
      }
    })
    |> assemble.assemble(places)
  case
    tuple_array.to_list(assembled.bytecode)
    |> list.try_map(opcode.nest_captures(_, captures))
  {
    Ok(ops) -> #(
      assemble.Assembled(..assembled, bytecode: tuple_array.from_list(ops)),
      captures,
    )
    Error(Nil) -> flat()
  }
}

// a lazy closure's captures are named by its record, not by a child template
fn lazily_captured_slots(code: tuple_array.TupleArray(opcode.Op)) -> Set(Int) {
  use slots, op <- list.fold(tuple_array.to_list(code), set.new())
  case op {
    opcode.MakeLazyClosure(record:, ..) ->
      lazy.creation(record)
      |> result.map(fn(made) { list.fold(made.1, slots, set.insert) })
      |> result.unwrap(slots)
    _ -> slots
  }
}

fn captured_slots(children: List(FuncTemplate)) -> Set(Int) {
  list.flat_map(children, fn(t) { t.env_descriptors })
  |> set.from_list
}

fn indexed_names(names: List(String)) -> Dict(String, Int) {
  list.index_map(names, fn(n, i) { #(n, i) }) |> dict.from_list
}

fn compile_child(
  child: emit.CompiledChild,
  tree: scope.ScopeTree,
  parent_fn_scope: scope.ScopeId,
) -> FuncTemplate {
  use <- option.lazy_unwrap(
    option.map(child.lazy, fn(lazy) { stub_template(child, lazy.env_size) }),
  )
  let info = scope.function_info(tree, child.scope_id)
  let parent_info = scope.function_info(tree, parent_fn_scope)
  let env_descriptors =
    list.map(info.captures, fn(c) { c.parent_slot })
    |> list.append(scope.lexical_capture_parent_slots(info, parent_info))

  let local_names = case info.eval_in_subtree {
    True -> Some(eval_name_table(FrameVarEnv, info))
    False -> None
  }
  let functions = compile_children(child.functions, tree, child.scope_id)
  let template =
    build_template(
      child.code,
      info,
      functions,
      env_descriptors,
      local_names,
      is_strict: child.is_strict,
      code_kind: child.code_kind,
      use_registers: option.is_none(local_names),
      trims: option.is_none(local_names) && !child.is_derived_constructor,
      places: tree.places,
    )
  FuncTemplate(
    ..template,
    name: child.name,
    arity: child.arity,
    length: child.length,
    is_arrow: child.is_arrow,
    is_derived_constructor: child.is_derived_constructor,
    is_generator: child.is_generator,
    is_async: child.is_async,
    is_constructor: child.is_constructor,
    is_class_constructor: child.is_class_constructor,
  )
}

fn compile_children(
  children: List(emit.CompiledChild),
  tree: scope.ScopeTree,
  parent_fn_scope: scope.ScopeId,
) -> List(FuncTemplate) {
  list.map(children, compile_child(_, tree, parent_fn_scope))
}

// closures of a lazy function of one kind start with this template, whose
// body only compiles itself. Each holds env_size captures, the last being the
// function's record, then the four lexical slots, so the first call finds the
// function object there whatever the real layout is
fn stub_template(child: emit.CompiledChild, env_size: Int) -> FuncTemplate {
  FuncTemplate(
    name: None,
    arity: 0,
    length: 0,
    local_count: env_size + lexical.owned_lexical_slot_count,
    bytecode: tuple_array.from_list([
      opcode.CompileSelf,
      opcode.Return,
    ]),
    lines: line_table.none(),
    functions: tuple_array.from_list([]),
    env_descriptors: [],
    is_strict: child.is_strict,
    is_arrow: child.is_arrow,
    is_derived_constructor: False,
    is_generator: child.is_generator,
    is_async: child.is_async,
    is_constructor: child.is_constructor,
    is_class_constructor: False,
    local_names: None,
    lexical: lexical.OwnedLexicalSlots(base: env_size),
    code_kind: child.code_kind,
    regs: bytecode.NoRegs,
    nested_captures: 0,
    code: tuple_array.from_list([]),
    id: 0,
  )
}

fn check_param_scope_var_conflict(
  body: List(ast.StmtWithLine),
  param_scope_names: List(String),
) -> Result(Nil, CompileError) {
  use <- bool.guard(param_scope_names == [], Ok(Nil))
  let conflict =
    ast_util.var_scoped_names(body)
    |> list.find(list.contains(param_scope_names, _))
  case conflict {
    Ok(name) ->
      Error(emit.EarlySyntaxError(
        "variable '"
        <> name
        <> "' declared by direct eval conflicts with a parameter-scope binding",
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
