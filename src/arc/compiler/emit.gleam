import arc/bytecode/binop
import arc/bytecode/key
import arc/bytecode/lazy.{LazyFunction}
import arc/bytecode/lexical
import arc/bytecode/opcode.{
  type IrOp, type LabelId, CatchOnly, Finally, IrAsyncLoopTake,
  IrAsyncYieldStarResume, IrBinOp, IrDefineAccessor, IrDefineField,
  IrDefineMethod, IrDeleteField, IrFinal, IrGetField, IrGetFieldKeep, IrGosub,
  IrIterateView, IrJump, IrJumpIfFalse, IrJumpIfNotNullish, IrJumpIfNullish,
  IrJumpIfTrue, IrLabel, IrPushTry, IrPutField, IrSpread, IrSwitchOn,
  IrUnpackArray, IterCloseGuard,
}
import arc/compiler/ast_util
import arc/compiler/compile_task
import arc/compiler/const_fold
import arc/compiler/name_id
import arc/compiler/scope.{
  type BindingKind, type ScopeId, CaptureBinding, ConstBinding, FnNameBinding,
  GlobalLexical, LetBinding, LocalLexical, ParamBinding, ToGlobal, ToHolder,
  VarBinding, root_scope_id,
}
import arc/compiler/template.{type FunctionCode, type Stub, FunctionCode, Stub}
import arc/internal/bytes
import arc/internal/tree_array
import arc/module/summary
import arc/parser/ast
import arc/parser/regex
import arc/rt/bytecode.{type FuncTemplate}
import arc/rt/limits
import arc/rt/types.{
  type JsVal, mk_bigint, mk_bool, mk_null, mk_string, mk_tdz, mk_undefined,
}
import arc/rt/val as rt_val
import gleam/bool
import gleam/dict.{type Dict}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set.{type Set}

pub type ModuleCode {
  ModuleCode(
    top: FunctionCode,
    // the functions hoisted to its top, each with the op that makes its closure
    hoisted_funcs: List(#(String, opcode.Op)),
  )
}

type Frame {
  LoopFrame(
    break_target: LabelId,
    continue_target: LabelId,
    label: Option(String),
    // crossing a for-of loop pops its try and closes the iterator, and crossing
    // a for-in drops its keys
    iterator: LoopIter,
  )
  SwitchFrame(break_target: LabelId, label: Option(String))
  LabeledBlockFrame(break_target: LabelId, label: String)
  // never a target; crossing emits pop_try, finally gosub, drops
  BarrierFrame(pop_try: Int, label_finally: Option(LabelId), drop_count: Int)
  // a finally body, with its return address and slot to drop
  FinallyFrame(value: Option(FinallyValue))
}

// completion slots of a finally body and of what's around it. only a break or a
// continue out of the body has its value count
type FinallyValue {
  FinallyValue(inner: Int, outer: Int)
}

type LoopIter {
  NoIter
  // a for-in's keys are on the stack, and nothing has to hear that it's over
  Keys
  SyncIter
  AsyncIter
}

// an op copies the fields right in here, so all that changes less often is a
// level down
type Emitter {
  Emitter(
    code: List(IrOp),
    // 0 when unknown, reset at every label
    line: Int,
    next_label: Int,
    // let slots already initialized, others get tdz-checked stores
    initialized: Set(Int),
    place: Place,
    made: Made,
    function: Function,
  )
}

// where in the function's text the code is for
type Place {
  Place(
    scope: scope.Scope,
    // unentered child scope ids of the scope, source order
    scope_cursor: List(ScopeId),
    // true directly inside a block, where function decls are annex b candidates
    in_block: Bool,
    frame_stack: List(Frame),
    pending_label: Option(String),
    // scratch slot tracking the §14 completion value in tail position
    completion_var: Option(Int),
  )
}

// what the code so far has asked for
type Made {
  Made(
    // newest first
    children: List(FuncTemplate),
    next_child: Int,
    // the child each kind of lazy function shares
    stub_indices: Dict(Stub, Int),
    lent: List(List(Int)),
    // child function scope ids in emission order, taken one at a time
    child_fn_cursor: List(ScopeId),
    references_arguments: Bool,
    // false while arguments only appears as f.apply(t, arguments)
    arguments_escape: Bool,
    // with the scratch slots, which come after the named ones
    local_count: Int,
    free_ref_slots: List(Int),
    lexical_read: lexical.LexicalRefs,
  )
}

// what holds all through a function, or at least a class body
type Function {
  Function(
    // GlobalLexical only for the repl program emitter
    tree: scope.ScopeTree,
    info: scope.FunctionInfo,
    // scope-chain walks stop here, never reading the parent frame
    fn_scope: ScopeId,
    // captures below this are not in slots but together in a tuple
    nested_captures: Int,
    strict: Bool,
    is_async: Bool,
    is_generator: Bool,
    is_arrow: Bool,
    code_kind: lexical.CodeKind,
    field_init: FieldInitMode,
    // true only for eval units (§19.2.1.3 passes D = true)
    deletable_global_vars: Bool,
    // synthesized derived default ctor: its super(...args) must not iterate
    in_implicit_derived_ctor: Bool,
    // §19.2.1.3 the names that no var of a direct eval here may have, other than
    // the lets and consts of this function
    no_eval_vars: List(String),
    // §B.3.4 such a var goes past the catch parameters around the eval: for each,
    // the variable of its name that the function has outside the catch, if any
    catch_params: List(#(String, Option(scope.Binding))),
    private_env: List(String),
  )
}

type FieldInitMode {
  NoFieldInit
  FieldInitAtStart(how: FieldInits)
  FieldInitAfterSuper(how: FieldInits)
}

// how a constructor gives an object its fields
type FieldInits {
  // through the function bound to <class_fields_init>
  ByCall
  // the same, where there might be none
  ByCallIfAny
  // by itself, when no field's value has a scope to care about
  InPlace(inits: List(FieldInit))
}

// §7.3.32 fields define own properties, never invoke setters
type FieldInit {
  PrivateMethodInit(name: String, closure_const: String, kind: ast.MethodKind)
  PrivateFieldInit(name: String, init: ast.Expression)
  NamedFieldInit(name: String, init: ast.Expression)
  NumericFieldInit(value: ast.LiteralNumber, init: ast.Expression)
  // key evaluated once at class definition into key_const
  ComputedFieldInit(key_const: String, init: ast.Expression)
  BigIntFieldInit(value: Int, init: ast.Expression)
  // static block lowered to an arrow iife for its own var env
  StaticBlockInit(body: List(ast.StmtWithLine))
}

type FnBody {
  StmtsBody(stmts: List(ast.StmtWithLine))
  FieldInitsBody(inits: List(FieldInit))
}

const class_fields_init = ast_util.class_fields_init

// all but the two string variants are engine bugs, not user errors
pub type EmitError {
  BreakOutsideLoop
  ContinueOutsideLoop
  EarlySyntaxError(message: String)
  UnsupportedFeature(feature: String)
  NonMemberLValue
  AnonymousClassDeclaration
  NonCompoundAssignOperator
  MultiDeclaratorForHead
  AccessorInDestructuringPattern
  NonMemberDefaultTarget
  BareSuperExpression
  BareSpreadElement
  InvalidUpdateTarget
  InvalidCompoundAssignTarget
  NonGenericUnaryOperator
}

pub fn program(
  stmts: List(ast.StmtWithLine),
  tree: scope.ScopeTree,
  deletable_global_vars deletable_global_vars: Bool,
  // hands over the syntax of the functions it leaves for later
  keeps_syntax keeps_syntax: Option(opcode.Op),
) -> Result(FunctionCode, EmitError) {
  let script_strict = ast_util.has_use_strict_directive(stmts)
  let function = top_function(tree)
  let e =
    new_emitter(
      Function(
        ..function,
        nested_captures: nested_captures(
          function.info,
          has_name_table: function.info.contains_direct_eval,
        ),
        strict: script_strict,
        deletable_global_vars:,
      ),
    )
  // those are compiled from it, so it is handed over before anything else
  let e = option.map(keeps_syntax, emit_op(e, _)) |> option.unwrap(e)
  emit_top_level_body(e, stmts, script_strict:, vars_to_global: True)
}

// §19.2.1.1 direct eval: caller strictness, params and private env are config
pub fn eval_direct(
  stmts: List(ast.StmtWithLine),
  tree: scope.ScopeTree,
  caller_is_strict caller_is_strict: Bool,
  place place: opcode.EvalPlace,
  code_kind code_kind: lexical.CodeKind,
) -> Result(FunctionCode, EmitError) {
  let script_strict =
    caller_is_strict || ast_util.has_use_strict_directive(stmts)
  let function = top_function(tree)
  let e =
    new_emitter(
      Function(
        ..function,
        nested_captures: nested_captures(
          function.info,
          has_name_table: function.info.contains_direct_eval,
        ),
        strict: script_strict,
        no_eval_vars: place.no_vars,
        catch_params: {
          let root = scope.get(tree, root_scope_id)
          use name <- list.map(place.catch_params)
          #(name, scope.find(root, scope.past_catch(name)))
        },
        private_env: place.private_names,
        deletable_global_vars: True,
        field_init: field_init_around(code_kind),
      ),
    )
  // no this prologue: direct eval uses the caller's boxed slots
  use top <- result.map(emit_top_level_body(
    e,
    stmts,
    script_strict:,
    vars_to_global: !script_strict,
  ))
  FunctionCode(..top, code_kind:)
}

/// emits one plain function as the only child of an otherwise empty root.
/// `name` comes from the code around it, which is the only place an anonymous
/// function gets one
pub fn function_alone(
  function: ast.FunctionLiteral,
  tree: scope.ScopeTree,
  form: scope.FnForm,
  name: Option(String),
  strict strict: Bool,
  code_kind code_kind: lexical.CodeKind,
) -> Result(FunctionCode, EmitError) {
  let ast.FunctionLiteral(
    name: written,
    params:,
    body:,
    is_generator:,
    is_async:,
  ) = function
  let shape = case form {
    scope.FnDeclaration -> FnDecl(is_generator:, is_async:)
    scope.FnExpression ->
      FnExpr(self_name: ast.binding_name(written), is_generator:, is_async:)
    scope.FnArrow -> Arrow(is_async:)
    scope.FnMethod -> Method(is_generator:, is_async:)
  }
  // an arrow takes its code kind from here; the others set their own
  let root =
    new_emitter(
      Function(
        ..top_function(tree),
        strict:,
        code_kind:,
        field_init: field_init_around(code_kind),
      ),
    )
  use #(child, _) <- result.map(compile_function_now(
    root,
    name,
    params,
    StmtsBody(body),
    shape:,
  ))
  child
}

pub fn module(
  items: List(ast.ModuleItem),
  tree: scope.ScopeTree,
) -> Result(ModuleCode, EmitError) {
  let stmts = ast_util.module_items_to_stmts(items)
  let has_module_using = ast_util.has_using_decl(stmts)
  let function = top_function(tree)
  let e =
    new_emitter(
      Function(
        ..function,
        nested_captures: nested_captures(function.info, has_name_table: False),
        strict: True,
      ),
    )
  let e = enter_root_scope(e)

  use #(hoisted_funcs, e) <- result.try(collect_hoisted_funcs(e, stmts))
  let e = emit_hoisted_funcs(e, hoisted_funcs)

  use e <- result.try(case has_module_using {
    False -> emit_stmts_tail(e, stmts)
    True -> emit_module_using_top(e, stmts)
  })

  Ok(ModuleCode(top: finish(e), hoisted_funcs:))
}

// every field but disposers and has_async is a scratch slot index
type UsingSlots {
  UsingSlots(
    error_slot: Int,
    has_error_slot: Int,
    disposers: List(Disposer),
    has_async: Bool,
    needs_await_slot: Int,
    has_awaited_slot: Int,
    call_result_slot: Int,
    call_returned_slot: Int,
  )
}

type Disposer {
  Disposer(slot: Int, is_async: Bool)
}

type UsingResource {
  UsingResource(
    line: Int,
    name: String,
    init: ast.Expression,
    disposer: Disposer,
  )
}

type UsingItem {
  PlainItem(stmt: ast.StmtWithLine)
  ResourceItem(resource: UsingResource)
}

// fresh_slot names so using scopes sharing a lexical scope never collide
fn build_using_slots(
  e: Emitter,
  stmts: List(ast.StmtWithLine),
) -> #(UsingSlots, List(UsingItem), Emitter) {
  let #(items_rev, e) =
    list.fold(stmts, #([], e), fn(acc, located) {
      let #(items, e) = acc
      case located.statement {
        ast.VariableDeclaration(kind: ast.Using, declarations:) ->
          lower_using_declarators(
            e,
            items,
            located.line,
            declarations,
            is_async: False,
          )
        ast.VariableDeclaration(kind: ast.AwaitUsing, declarations:) ->
          lower_using_declarators(
            e,
            items,
            located.line,
            declarations,
            is_async: True,
          )
        _ -> #([PlainItem(located), ..items], e)
      }
    })
  let items = list.reverse(items_rev)
  let disposers =
    list.filter_map(items, fn(item) {
      case item {
        ResourceItem(resource:) -> Ok(resource.disposer)
        PlainItem(_) -> Error(Nil)
      }
    })
  let #(slots, e) = make_using_slots(e, disposers)
  #(slots, items, e)
}

fn lower_using_declarators(
  e: Emitter,
  items: List(UsingItem),
  line: Int,
  declarations: List(ast.VariableDeclarator),
  is_async is_async: Bool,
) -> #(List(UsingItem), Emitter) {
  list.fold(declarations, #(items, e), fn(acc, decl) {
    let #(items, e) = acc
    let assert ast.IdentifierPattern(name, ..) = decl.id
    let assert Some(init) = decl.init
    let #(slot, e) = fresh_slot(e)
    let resource =
      UsingResource(line:, name:, init:, disposer: Disposer(slot:, is_async:))
    #([ResourceItem(resource), ..items], e)
  })
}

fn make_using_slots(
  e: Emitter,
  disposers: List(Disposer),
) -> #(UsingSlots, Emitter) {
  let has_async = list.any(disposers, fn(d) { d.is_async })
  let #(error_slot, e) = fresh_slot(e)
  let #(has_error_slot, e) = fresh_slot(e)
  let #(needs_await_slot, e) = fresh_slot(e)
  let #(has_awaited_slot, e) = fresh_slot(e)
  let #(call_result_slot, e) = fresh_slot(e)
  let #(call_returned_slot, e) = fresh_slot(e)
  #(
    UsingSlots(
      error_slot:,
      has_error_slot:,
      disposers:,
      has_async:,
      needs_await_slot:,
      has_awaited_slot:,
      call_result_slot:,
      call_returned_slot:,
    ),
    e,
  )
}

fn emit_using_prelude(e: Emitter, slots: UsingSlots) -> Emitter {
  let e = emit_store_const(e, slots.error_slot, mk_undefined())
  let e = emit_store_const(e, slots.has_error_slot, mk_bool(False))
  let e =
    list.fold(slots.disposers, e, fn(e, d) {
      emit_store_const(e, d.slot, mk_null())
    })
  case slots.has_async {
    False -> e
    True ->
      e
      |> emit_store_const(slots.needs_await_slot, mk_bool(False))
      |> emit_store_const(slots.has_awaited_slot, mk_bool(False))
      |> emit_store_const(slots.call_result_slot, mk_undefined())
      |> emit_store_const(slots.call_returned_slot, mk_bool(False))
  }
}

// each disposer registers right after its init; one IrLine per statement
fn emit_using_body(
  e: Emitter,
  items: List(UsingItem),
) -> Result(Emitter, EmitError) {
  use #(_last_line, e) <- result.map(
    list.try_fold(items, #(0, e), fn(acc, item) {
      let #(last_line, e) = acc
      case item {
        ResourceItem(resource:) -> {
          let e = case resource.line == last_line {
            True -> e
            False -> set_line(e, resource.line)
          }
          use e <- result.map(emit_using_resource(e, resource))
          #(resource.line, e)
        }
        PlainItem(located) -> {
          use e <- result.map(emit_stmt(
            set_line(e, located.line),
            located.statement,
          ))
          #(0, e)
        }
      }
    }),
  )
  e
}

fn emit_using_resource(
  e: Emitter,
  resource: UsingResource,
) -> Result(Emitter, EmitError) {
  let UsingResource(line: _, name:, init:, disposer:) = resource
  let e = declare_lex(e, name, is_const: True)
  use e <- result.map(emit_named_expr(e, init, name))
  e
  |> init_lex(name)
  |> emit_var_get(name)
  |> emit_op(opcode.GetDisposer(disposer.is_async))
  |> emit_scratch_put(disposer.slot)
}

// [thrown, ..] -> [..]: err = has_err ? SuppressedError(thrown, err) : thrown
fn emit_using_merge_error(e: Emitter, slots: UsingSlots) -> Emitter {
  let #(skip, e) = fresh_label(e)
  e
  |> emit_scratch_get(slots.has_error_slot)
  |> emit_ir(IrJumpIfFalse(skip))
  // [err, thrown, ..] -> [SuppressedError, ..]
  |> emit_scratch_get(slots.error_slot)
  |> emit_op(opcode.MakeSuppressed)
  |> emit_ir(IrLabel(skip))
  |> emit_scratch_put(slots.error_slot)
  |> push_const(mk_bool(True))
  |> emit_scratch_put(slots.has_error_slot)
}

fn emit_using_try_merge(
  e: Emitter,
  slots: UsingSlots,
  body: fn(Emitter) -> Emitter,
) -> Emitter {
  let #(catch_label, e) = fresh_label(e)
  let #(end_label, e) = fresh_label(e)
  e
  |> emit_ir(IrPushTry(catch_label, CatchOnly))
  |> body
  |> emit_op(opcode.PopTry)
  |> emit_ir(IrJump(end_label))
  |> emit_ir(IrLabel(catch_label))
  |> emit_using_merge_error(slots)
  |> emit_ir(IrLabel(end_label))
}

// await undefined once if needs_await and not yet awaited
fn emit_using_flush_pending(
  e: Emitter,
  slots: UsingSlots,
  reset reset: Bool,
) -> Emitter {
  let #(skip, e) = fresh_label(e)
  let e =
    e
    |> emit_scratch_get(slots.needs_await_slot)
    |> emit_ir(IrJumpIfFalse(skip))
    |> emit_scratch_get(slots.has_awaited_slot)
    |> emit_ir(IrJumpIfTrue(skip))
    |> push_const(mk_undefined())
    |> emit_op(opcode.Await)
    |> emit_op(opcode.Pop)
  let e = case reset {
    False -> e
    True ->
      e
      |> push_const(mk_bool(False))
      |> emit_scratch_put(slots.needs_await_slot)
  }
  emit_ir(e, IrLabel(skip))
}

// slot !== constant -> jump if false, stack-neutral
fn emit_jump_unless_strict_neq(
  e: Emitter,
  slot: Int,
  constant: JsVal,
  target: LabelId,
) -> Emitter {
  e
  |> emit_scratch_get(slot)
  |> push_const(constant)
  |> emit_ir(IrBinOp(binop.StrictNotEq))
  |> emit_ir(IrJumpIfFalse(target))
}

// if d != null: flush pending await, then try d() catch merge
fn emit_using_dispose_sync(
  e: Emitter,
  slots: UsingSlots,
  slot: Int,
) -> Emitter {
  let #(skip, e) = fresh_label(e)
  let e = emit_jump_unless_strict_neq(e, slot, mk_null(), skip)
  let e = emit_jump_unless_strict_neq(e, slot, mk_undefined(), skip)
  let e = case slots.has_async {
    False -> e
    True -> emit_using_flush_pending(e, slots, reset: True)
  }
  let e = {
    use e <- emit_using_try_merge(e, slots)
    e
    |> emit_scratch_get(slot)
    |> emit_op(opcode.Call(0))
    |> emit_op(opcode.Pop)
  }
  emit_ir(e, IrLabel(skip))
}

// null: skip; undefined: needs_await = true; else call, await, merge errors
fn emit_using_dispose_async(
  e: Emitter,
  slots: UsingSlots,
  slot: Int,
) -> Emitter {
  let #(skip, e) = fresh_label(e)
  let #(no_method, e) = fresh_label(e)
  let #(after_await, e) = fresh_label(e)
  let e = emit_jump_unless_strict_neq(e, slot, mk_null(), skip)
  let e = emit_jump_unless_strict_neq(e, slot, mk_undefined(), no_method)
  let e =
    e
    |> push_const(mk_bool(False))
    |> emit_scratch_put(slots.call_returned_slot)
  let e = {
    use e <- emit_using_try_merge(e, slots)
    e
    |> emit_scratch_get(slot)
    |> emit_op(opcode.Call(0))
    |> emit_scratch_put(slots.call_result_slot)
    |> push_const(mk_bool(True))
    |> emit_scratch_put(slots.call_returned_slot)
  }
  let e =
    e
    |> emit_scratch_get(slots.call_returned_slot)
    |> emit_ir(IrJumpIfFalse(after_await))
  let e = {
    use e <- emit_using_try_merge(e, slots)
    e
    |> emit_scratch_get(slots.call_result_slot)
    |> emit_op(opcode.Await)
    |> emit_op(opcode.Pop)
  }
  e
  |> push_const(mk_bool(True))
  |> emit_scratch_put(slots.has_awaited_slot)
  |> emit_ir(IrLabel(after_await))
  |> emit_ir(IrJump(skip))
  |> emit_ir(IrLabel(no_method))
  |> push_const(mk_bool(True))
  |> emit_scratch_put(slots.needs_await_slot)
  |> emit_ir(IrLabel(skip))
}

// dispose in reverse order, trailing await, then rethrow if has_err
fn emit_using_dispose(e: Emitter, slots: UsingSlots) -> Emitter {
  let e =
    list.fold(list.reverse(slots.disposers), e, fn(e, d) {
      case d.is_async {
        True -> emit_using_dispose_async(e, slots, d.slot)
        False -> emit_using_dispose_sync(e, slots, d.slot)
      }
    })
  let e = case slots.has_async {
    False -> e
    True -> emit_using_flush_pending(e, slots, reset: False)
  }
  let #(end, e) = fresh_label(e)
  e
  |> emit_scratch_get(slots.has_error_slot)
  |> emit_ir(IrJumpIfFalse(end))
  |> emit_scratch_get(slots.error_slot)
  |> emit_op(opcode.Throw)
  |> emit_ir(IrLabel(end))
}

// same scaffold as emit_try_catch_finally so jumps run disposal via gosub
fn emit_using_try_wrap(
  e: Emitter,
  slots: UsingSlots,
  emit_body: fn(Emitter) -> Result(Emitter, EmitError),
) -> Result(Emitter, EmitError) {
  use e, catch_label, _fin <- emit_try_catch_finally(e, emit_body, fn(e) {
    Ok(emit_using_dispose(e, slots))
  })
  Ok(emit_using_record_error(emit_ir(e, IrLabel(catch_label)), slots))
}

// [thrown, ..] -> [..]
fn emit_using_record_error(e: Emitter, slots: UsingSlots) -> Emitter {
  e
  |> emit_scratch_put(slots.error_slot)
  |> push_const(mk_bool(True))
  |> emit_scratch_put(slots.has_error_slot)
}

fn single_using_slots(
  e: Emitter,
  is_async is_async: Bool,
) -> #(UsingSlots, Int, Emitter) {
  let #(slot, e) = fresh_slot(e)
  let #(slots, e) = make_using_slots(e, [Disposer(slot:, is_async:)])
  #(slots, slot, e)
}

type ForOfUsing {
  ForOfUsing(name: String, is_async: Bool)
}

fn for_of_using_binding(left: ast.ForInit) -> Option(ForOfUsing) {
  case left {
    ast.ForInitDeclaration(
      kind:,
      declarations: [ast.VariableDeclarator(ast.IdentifierPattern(name, ..), _)],
    ) ->
      case kind {
        ast.Using -> Some(ForOfUsing(name:, is_async: False))
        ast.AwaitUsing -> Some(ForOfUsing(name:, is_async: True))
        ast.Var | ast.Let | ast.Const -> None
      }
    _ -> None
  }
}

// one-resource scope per iteration, disposal inside the for-of's F_body
fn emit_for_of_using_body(
  e: Emitter,
  binding: ForOfUsing,
  body: ast.Statement,
) -> Result(Emitter, EmitError) {
  let ForOfUsing(name:, is_async:) = binding
  let #(slots, slot, e) = single_using_slots(e, is_async)
  let e = emit_using_prelude(e, slots)
  use e <- emit_using_try_wrap(e, slots)
  let e = emit_var_get(e, name)
  let e = emit_op(e, opcode.GetDisposer(is_async))
  let e = emit_scratch_put(e, slot)
  emit_stmt(e, body)
}

// acquired once before the loop, disposed once after
fn emit_for_using_classic(
  e: Emitter,
  kind: ast.VariableKind,
  declarations: List(ast.VariableDeclarator),
  condition: Option(ast.Expression),
  update: Option(ast.Expression),
  body: ast.Statement,
) -> Result(Emitter, EmitError) {
  use e <- in_child_scope(e, in_block: e.place.in_block)
  // line 0: the enclosing emit_stmt already emitted the IrLine
  let head = [
    ast.StmtWithLine(0, ast.VariableDeclaration(kind:, declarations:)),
  ]
  let #(slots, items, e) = build_using_slots(e, head)
  let e = emit_using_prelude(e, slots)
  use e <- emit_using_try_wrap(e, slots)
  use e <- result.try(emit_using_body(e, items))
  emit_classic_loop(e, condition, update, body, [])
}

fn emit_classic_loop(
  e: Emitter,
  condition: Option(ast.Expression),
  update: Option(ast.Expression),
  body: ast.Statement,
  per_iter: List(String),
) -> Result(Emitter, EmitError) {
  let #(loop_start, e) = fresh_label(e)
  let #(loop_test, e) = fresh_label(e)
  let #(loop_continue, e) = fresh_label(e)
  let #(loop_end, e) = fresh_label(e)
  let e = push_loop(e, loop_end, loop_continue, NoIter)
  // bottom-tested loop; test duplicated as entry guard when cheap
  use e <- result.try(case condition {
    Some(cond) ->
      case safe_to_emit_twice(cond) {
        True -> emit_test(e, cond, jump_when: False, to: loop_end)
        False -> Ok(emit_ir(e, IrJump(loop_test)))
      }
    None -> Ok(e)
  })
  // the test comes before the body in source, so emit it now for its scopes
  // and move its code after the update
  let before_test = e.code
  use e <- result.try(case condition {
    Some(cond) -> {
      let e = Emitter(..e, code: [])
      let e = case safe_to_emit_twice(cond) {
        True -> e
        False -> emit_ir(e, IrLabel(loop_test))
      }
      emit_test(e, cond, jump_when: True, to: loop_start)
    }
    None -> Ok(emit_ir(Emitter(..e, code: []), IrJump(loop_start)))
  })
  let test_code = e.code
  let e = Emitter(..e, code: before_test)
  let e = emit_ir(e, IrLabel(loop_start))
  use e <- result.try(emit_stmt(e, body))
  let e = emit_ir(e, IrLabel(loop_continue))
  let e = list.fold(per_iter, e, emit_var_rebox)
  use e <- result.map(case update {
    Some(upd) -> emit_effect(e, upd)
    None -> Ok(e)
  })
  let e = Emitter(..e, code: list.append(test_code, e.code))
  let e = emit_ir(e, IrLabel(loop_end))
  pop_frame(e)
}

// no nested functions, templates or suspends
fn safe_to_emit_twice(expr: ast.Expression) -> Bool {
  case expr {
    ast.Identifier(..)
    | ast.NumberLiteral(..)
    | ast.BigIntLiteral(..)
    | ast.StringLiteral(..)
    | ast.BooleanLiteral(..)
    | ast.NullLiteral(..)
    | ast.UndefinedExpression(..)
    | ast.ThisExpression(..) -> True
    ast.ParenthesizedExpression(_, inner)
    | ast.UnaryExpression(_, _, inner)
    | ast.UpdateExpression(argument: inner, ..)
    | ast.MemberExpression(_, inner, ast.Dot(..)) -> safe_to_emit_twice(inner)
    ast.MemberExpression(_, obj, ast.Bracket(k))
    | ast.BinaryExpression(_, _, obj, k)
    | ast.LogicalExpression(_, _, obj, k)
    | ast.AssignmentExpression(_, _, obj, k) ->
      safe_to_emit_twice(obj) && safe_to_emit_twice(k)
    ast.ConditionalExpression(_, a, b, c) ->
      safe_to_emit_twice(a) && safe_to_emit_twice(b) && safe_to_emit_twice(c)
    ast.CallExpression(_, callee, args) ->
      safe_to_emit_twice(callee) && list.all(args, safe_to_emit_twice)
    _ -> False
  }
}

// scope-free try so exported bindings stay module-scoped
fn emit_module_using_top(
  e: Emitter,
  stmts: List(ast.StmtWithLine),
) -> Result(Emitter, EmitError) {
  let #(slots, items, e) = build_using_slots(e, stmts)
  let e = emit_using_prelude(e, slots)

  let #(catch_label, e) = fresh_label(e)
  let #(dispose_label, e) = fresh_label(e)

  let e = emit_ir(e, IrPushTry(catch_label, CatchOnly))
  let e = push_barrier(e, pop_try: 1, label_finally: None, drop: 0)
  use e <- result.map(emit_using_body(e, items))
  e
  |> pop_frame
  |> emit_op(opcode.PopTry)
  |> emit_ir(IrJump(dispose_label))
  |> emit_ir(IrLabel(catch_label))
  |> emit_using_record_error(slots)
  |> emit_ir(IrLabel(dispose_label))
  |> emit_using_dispose(slots)
  |> push_const(mk_undefined())
}

// vars_to_global is false only for strict direct eval (own var env)
fn emit_top_level_body(
  e: Emitter,
  stmts: List(ast.StmtWithLine),
  script_strict script_strict: Bool,
  vars_to_global vars_to_global: Bool,
) -> Result(FunctionCode, EmitError) {
  let e = enter_root_scope(e)
  let e = case vars_to_global {
    False -> e
    True ->
      e
      |> list.fold(ast_util.var_declared_names(stmts), _, emit_declare_var)
      |> list.fold(ast_util.top_level_function_names(stmts), _, emit_declare_fn)
  }
  // annex b §B.3.3: sloppy block function names get a var binding first
  let e = case script_strict {
    True -> e
    False ->
      e.function.info.annexb_candidates
      |> list.filter(fn(name) { !list.contains(e.function.no_eval_vars, name) })
      |> list.fold(e, emit_declare_var)
  }
  // §16.1.7 top-level let/const/class go to the global lexical record
  let e = case e.function.tree.top_lex {
    LocalLexical -> e
    GlobalLexical ->
      list.fold(ast_util.lexically_declared_names(stmts), e, fn(e, lex) {
        let #(name, is_const) = lex
        emit_op(e, opcode.DeclareGlobalLex(name, is_const))
      })
  }
  use #(hoisted_funcs, e) <- result.try(collect_hoisted_funcs(e, stmts))
  let e = emit_hoisted_funcs(e, hoisted_funcs)
  use e <- result.map(emit_stmts_tail(e, stmts))
  finish(e)
}

// what a super() means in code compiled apart from the constructor it is in
fn field_init_around(code_kind: lexical.CodeKind) -> FieldInitMode {
  case code_kind {
    lexical.DerivedCtorCode -> FieldInitAfterSuper(ByCallIfAny)
    lexical.ScriptCode
    | lexical.FunctionCode
    | lexical.MethodCode
    | lexical.FieldInitCode -> NoFieldInit
  }
}

fn top_function(tree: scope.ScopeTree) -> Function {
  Function(
    tree:,
    info: scope.function_info(tree, root_scope_id),
    fn_scope: root_scope_id,
    nested_captures: 0,
    strict: False,
    is_async: False,
    is_generator: False,
    is_arrow: False,
    code_kind: lexical.ScriptCode,
    field_init: NoFieldInit,
    deletable_global_vars: False,
    in_implicit_derived_ctor: False,
    no_eval_vars: [],
    catch_params: [],
    private_env: [],
  )
}

// fewer captures than this stay spread over the frame's first slots
const fewest_nested_captures = 2

// every write to a local copies the whole frame and every call fills it in,
// so captures, which never change, live outside it in one tuple. Not when a
// direct eval finds the variables by slot, with a table of their names
fn nested_captures(
  info: scope.FunctionInfo,
  has_name_table has_name_table: Bool,
) -> Int {
  let captures = list.length(info.captures)
  case has_name_table || captures < fewest_nested_captures {
    True -> 0
    False -> captures
  }
}

fn new_emitter(function: Function) -> Emitter {
  let scope = scope.get(function.tree, function.fn_scope)
  Emitter(
    code: [],
    line: 0,
    next_label: 0,
    initialized: set.new(),
    place: Place(
      scope:,
      scope_cursor: scope.blocks,
      in_block: False,
      frame_stack: [],
      pending_label: None,
      completion_var: None,
    ),
    made: Made(
      children: [],
      next_child: 0,
      stub_indices: dict.new(),
      lent: [],
      child_fn_cursor: function.info.functions,
      references_arguments: False,
      arguments_escape: False,
      local_count: function.info.local_count,
      free_ref_slots: [],
      lexical_read: lexical.no_lexical_refs,
    ),
    function:,
  )
}

// fn_scope check required: child emitters inherit top_lex
fn at_global_lex(e: Emitter) -> Bool {
  e.function.tree.top_lex == GlobalLexical
  && e.function.fn_scope == root_scope_id
  && !e.place.in_block
  && e.place.scope.id == e.function.fn_scope
}

type VarHome {
  HomeLocal(scope.Binding)
  HomeGlobal
  // with what the caller's other evals have declared
  HomeEvals(slot: Int)
}

// where a var of this unit goes, or anything that code right in the scope
// declares. What a direct eval's caller has itself is as good as the eval's own
fn var_home(e: Emitter, scope: scope.Scope, name: String) -> VarHome {
  let found = case dict.get(scope.visible, name_id.of(name)) {
    Ok(scope.Binding(kind: CaptureBinding, ..) as binding) ->
      list.key_find(e.function.catch_params, name)
      |> result.unwrap(Some(binding))
      |> option.to_result(Nil)
    found -> found
  }
  case found, e.function.info.vars_go_to {
    Ok(binding), ToGlobal -> HomeLocal(binding)
    Error(Nil), ToGlobal -> HomeGlobal
    _, ToHolder(holder) -> {
      // the caller's own names are in the holder, and those around it are not
      let #(_inside, around) =
        list.split_while(scope.holders, fn(h) { h != holder })
      let depth = list.length(around)
      case found {
        Ok(binding) if binding.within >= depth -> HomeLocal(binding)
        _ -> HomeEvals(slot: scope.holder_ref(scope, holder).slot)
      }
    }
  }
}

// the variable that a var of a direct eval in a catch is, when the function
// around both has one of that name already
fn var_past_catch(e: Emitter, name: String) -> Option(scope.Binding) {
  use <- option.lazy_unwrap(
    list.key_find(e.function.catch_params, name) |> option.from_result,
  )
  let scope.Scope(visible:, holders:, ..) = e.place.scope
  let depth =
    list.drop_while(holders, fn(holder) { holder.of_with }) |> list.length
  case dict.get(visible, name_id.of(name)) {
    Ok(binding) if depth > 0 && binding.within >= depth -> Some(binding)
    Ok(_) | Error(Nil) -> None
  }
}

// for a direct eval right in this scope
fn eval_place(e: Emitter) -> opcode.EvalPlace {
  let Function(no_eval_vars:, catch_params:, private_env:, ..) = e.function
  opcode.EvalPlace(
    visible: names_for_eval(e),
    holders: e.place.scope.holders,
    no_vars: list.append(lexical_names(e, e.place.scope), no_eval_vars),
    catch_params: list.map(catch_params, fn(param) { param.0 }),
    private_names: private_env,
  )
}

fn names_for_eval(e: Emitter) -> List(scope.VisibleName) {
  let hidden =
    list.filter_map(e.function.catch_params, fn(param) {
      let #(name, outside) = param
      use binding <- result.map(option.to_result(outside, Nil))
      scope.visible_name(scope.past_catch(name), binding)
    })
  let names = scope.visible_names(e.place.scope)
  use <- bool.guard(hidden == [], names)
  list.filter(names, fn(visible) {
    !list.any(hidden, fn(param) { param.name == visible.name })
  })
  |> list.append(hidden, _)
}

// the lets and consts from a scope up to the top of its function, hidden or not
fn lexical_names(e: Emitter, from: scope.Scope) -> List(String) {
  let own =
    list.filter_map(from.declares, fn(declaration) {
      case declaration.binding.kind {
        LetBinding | ConstBinding -> Ok(name_id.text(declaration.name))
        _ -> Error(Nil)
      }
    })
  case from.is_var_boundary, scope_parent_in_fn(e, from.id) {
    False, Some(parent) ->
      list.append(own, lexical_names(e, scope.get(e.function.tree, parent)))
    _, _ -> own
  }
}

// stops at the function root so walks never read the parent frame
fn scope_parent_in_fn(e: Emitter, id: ScopeId) -> Option(ScopeId) {
  case id == e.function.fn_scope {
    True -> None
    False -> scope.get(e.function.tree, id).parent
  }
}

type ScopeSave {
  ScopeSave(scope: scope.Scope, cursor: List(ScopeId), in_block: Bool)
}

// no ir marker, only the cursor moves; emits the child's binding prologue
fn enter_scope(e: Emitter, in_block in_block: Bool) -> #(ScopeSave, Emitter) {
  case e.place.scope_cursor {
    [child_id, ..parent_rest] -> {
      let save =
        ScopeSave(
          scope: e.place.scope,
          cursor: parent_rest,
          in_block: e.place.in_block,
        )
      let scope = scope.get(e.function.tree, child_id)
      let e =
        Emitter(
          ..e,
          place: Place(..e.place, scope:, scope_cursor: scope.blocks, in_block:),
        )
      #(save, emit_binding_prologue(e, scope))
    }
    // scope omitted by the analyzer: stay in place, no prologue, no cursor change
    [] -> {
      let save =
        ScopeSave(scope: e.place.scope, cursor: [], in_block: e.place.in_block)
      #(save, Emitter(..e, place: Place(..e.place, in_block:)))
    }
  }
}

fn leave_scope(e: Emitter, save: ScopeSave) -> Emitter {
  Emitter(
    ..e,
    place: Place(
      ..e.place,
      scope: save.scope,
      scope_cursor: save.cursor,
      in_block: save.in_block,
    ),
  )
}

fn in_child_scope(
  e: Emitter,
  in_block in_block: Bool,
  body body: fn(Emitter) -> Result(Emitter, EmitError),
) -> Result(Emitter, EmitError) {
  let #(save, e) = enter_scope(e, in_block:)
  use e <- result.map(body(e))
  leave_scope(e, save)
}

// only let/const/using heads have a scope; None makes leave a no-op
fn enter_for_scope(
  e: Emitter,
  has_lex_head has_lex_head: Bool,
) -> #(Option(ScopeSave), Emitter) {
  case has_lex_head {
    True -> {
      let #(save, e) = enter_scope(e, in_block: e.place.in_block)
      #(Some(save), e)
    }
    False -> #(None, e)
  }
}

fn leave_for_scope(e: Emitter, save: Option(ScopeSave)) -> Emitter {
  case save {
    Some(s) -> leave_scope(e, s)
    None -> e
  }
}

// root scope has no parent, so not via enter_scope
fn enter_root_scope(e: Emitter) -> Emitter {
  let e = emit_binding_prologue(e, e.place.scope)
  // inherited (captured) lexical slots are already boxed by the owner
  let info = e.function.info
  use e, ref <- list.fold(lexical.all_lexical_refs, e)
  case owned_boxed_lexical_slot(info, ref) {
    Some(slot) -> reads_lexical(e, ref) |> emit_op(opcode.BoxLocal(slot))
    None -> e
  }
}

fn owned_boxed_lexical_slot(
  info: scope.FunctionInfo,
  ref: lexical.LexicalRef,
) -> Option(Int) {
  let owned = !dict.has_key(info.lexical_captures, ref)
  let boxed = lexical.refs_get(info.lexical_boxed, ref)
  case owned && boxed {
    True -> lexical.slot_of(info.lexical, ref)
    False -> None
  }
}

// a scope boxing this many slots makes them with BoxLocals
const batch_boxing_min = 64

// var -> undef, let/const -> uninit, param/catch -> box only, capture -> nothing
fn emit_binding_prologue(e: Emitter, entered: scope.Scope) -> Emitter {
  // nothing can look at these before they are given a value. A boxed one may
  // be looked at by a closure made earlier
  let bindings = {
    use declaration <- list.filter(entered.declares)
    declaration.binding.boxed || !declaration.declared_before_use
  }
  let at_module_root =
    entered.id == root_scope_id && e.function.fn_scope == root_scope_id
  // the frame already pads root-scope vars with undefined
  let is_function_root = entered.id == e.function.fn_scope
  let bindings = case at_module_root {
    True ->
      list.filter(bindings, fn(declaration) {
        !set.contains(
          e.function.tree.linker_seeded_exports,
          name_id.text(declaration.name),
        )
      })
    False -> bindings
  }
  let bindings = list.map(bindings, fn(declaration) { declaration.binding })
  // an earlier block may have used, and initialized, the same slots
  let e =
    Emitter(
      ..e,
      initialized: set.drop(e.initialized, list.map(bindings, fn(b) { b.slot })),
    )
  let boxed = list.filter(bindings, fn(b) { b.boxed })
  case list.length(boxed) >= batch_boxing_min {
    True -> emit_batched_prologue(e, bindings, boxed, is_function_root)
    False -> emit_slotwise_prologue(e, bindings, is_function_root)
  }
}

// like the slotwise one, but a boxed let or const is born holding tdz
fn emit_batched_prologue(
  e: Emitter,
  bindings: List(scope.Binding),
  boxed: List(scope.Binding),
  is_function_root: Bool,
) -> Emitter {
  let e = {
    use e, b <- list.fold(bindings, e)
    case b.kind, b.boxed {
      VarBinding, _ if is_function_root -> e
      VarBinding, _ -> emit_store_const(e, b.slot, mk_undefined())
      LetBinding, False | ConstBinding, False ->
        emit_store_const(e, b.slot, mk_tdz())
      _, _ -> e
    }
  }
  let #(uninit, holding) =
    list.partition(boxed, fn(b) {
      case b.kind {
        LetBinding | ConstBinding | FnNameBinding -> True
        VarBinding | ParamBinding | CaptureBinding -> False
      }
    })
  e
  |> emit_boxes(list.map(holding, fn(b) { b.slot }), False)
  |> emit_boxes(list.map(uninit, fn(b) { b.slot }), True)
}

fn emit_boxes(e: Emitter, slots: List(Int), uninit: Bool) -> Emitter {
  case slots {
    [] -> e
    [_, ..] -> emit_op(e, opcode.BoxLocals(slots, uninit))
  }
}

fn emit_slotwise_prologue(
  e: Emitter,
  bindings: List(scope.Binding),
  is_function_root: Bool,
) -> Emitter {
  use e, b <- list.fold(bindings, e)
  let e = case b.kind {
    VarBinding if is_function_root -> e
    VarBinding -> emit_store_const(e, b.slot, mk_undefined())
    // the function that gives it its value comes next
    FnNameBinding if !b.boxed -> e
    LetBinding | ConstBinding | FnNameBinding ->
      emit_store_const(e, b.slot, mk_tdz())
    ParamBinding | CaptureBinding -> e
  }
  case b.kind, b.boxed {
    CaptureBinding, _ -> e
    _, True -> emit_op(e, opcode.BoxLocal(b.slot))
    _, False -> e
  }
}

// raw slot store, no tdz or const checks
fn emit_store_const(e: Emitter, slot: Int, val: JsVal) -> Emitter {
  e |> push_const(val) |> emit_op(opcode.PutLocal(slot))
}

fn emit_scratch_get(e: Emitter, slot: Int) -> Emitter {
  emit_op(e, opcode.GetLocal(slot))
}

fn emit_scratch_put(e: Emitter, slot: Int) -> Emitter {
  emit_op(e, opcode.PutLocal(slot))
}

fn is_annexb_blocked(e: Emitter, name: String) -> Bool {
  e.place.scope.annexb_blocked
  |> list.contains(name_id.of(name))
}

type AnnexBTarget {
  AnnexBLocal(target: scope.SlotRef)
  AnnexBFallthrough
  // defensive only, the analyzer already excludes these
  AnnexBBlocked
}

// annex b §B.3.2.6: copy the block function into the enclosing var binding
fn emit_annexb_promote(e: Emitter, name: String) -> Emitter {
  case annexb_find_source(e, e.place.scope.id, name) {
    None -> e
    Some(#(source, outside)) ->
      case annexb_find_target(e, outside, name) {
        AnnexBBlocked -> e
        AnnexBLocal(target) ->
          e
          |> emit_slot_get(scope.binding_ref(source))
          |> emit_slot_put(target)
        AnnexBFallthrough -> {
          let e = emit_slot_get(e, scope.binding_ref(source))
          case e.function.info.vars_go_to {
            ToGlobal -> emit_op(e, opcode.PutGlobal(key.named(name)))
            ToHolder(holder) -> {
              let slot = scope.holder_ref(e.place.scope, holder).slot
              emit_op(e, opcode.PutEvalVar(name, slot:))
            }
          }
        }
      }
  }
}

fn annexb_find_source(
  e: Emitter,
  from: ScopeId,
  name: String,
) -> Option(#(scope.Binding, Option(ScopeId))) {
  let node = scope.get(e.function.tree, from)
  case scope.find(node, name) {
    Some(b) -> Some(#(b, scope_parent_in_fn(e, from)))
    None ->
      case scope_parent_in_fn(e, from) {
        Some(parent) -> annexb_find_source(e, parent, name)
        None -> None
      }
  }
}

// catch params stepped over, let/const aborts, var receives, root falls through
fn annexb_find_target(
  e: Emitter,
  from: Option(ScopeId),
  name: String,
) -> AnnexBTarget {
  case from {
    None -> AnnexBFallthrough
    Some(id) -> {
      let node = scope.get(e.function.tree, id)
      case node.kind {
        // §B.3.4 simple catch params are var-transparent, step over
        scope.Catch -> annexb_find_target(e, scope_parent_in_fn(e, id), name)
        _ ->
          case scope.find(node, name) {
            Some(scope.Binding(kind: LetBinding, ..))
            | Some(scope.Binding(kind: ConstBinding, ..))
            | Some(scope.Binding(kind: FnNameBinding, ..)) -> AnnexBBlocked
            Some(scope.Binding(kind: CaptureBinding, ..)) ->
              case
                // §B.3.2.3 the caller's let keeps it from becoming a var
                list.contains(e.function.no_eval_vars, name),
                var_home(e, node, name)
              {
                True, _ -> AnnexBBlocked
                False, HomeLocal(b) -> AnnexBLocal(scope.binding_ref(b))
                False, HomeGlobal | False, HomeEvals(..) -> AnnexBFallthrough
              }
            Some(b) -> AnnexBLocal(scope.binding_ref(b))
            None -> annexb_find_target(e, scope_parent_in_fn(e, id), name)
          }
      }
    }
  }
}

fn emit_slot_get(e: Emitter, ref: scope.SlotRef) -> Emitter {
  case ref.boxed {
    True -> emit_op(e, opcode.GetBoxed(ref.slot))
    False if ref.slot < e.function.nested_captures ->
      emit_op(e, opcode.GetEnv(ref.slot))
    False -> emit_op(e, opcode.GetLocal(ref.slot))
  }
}

fn emit_slot_put(e: Emitter, ref: scope.SlotRef) -> Emitter {
  case ref.boxed {
    True -> emit_op(e, opcode.PutBoxed(ref.slot))
    False -> emit_op(e, opcode.PutLocal(ref.slot))
  }
}

// a top-level var, which for a sloppy direct eval is one of its caller's
fn emit_declare_var(e: Emitter, name: String) -> Emitter {
  let deletable = e.function.deletable_global_vars
  emit_declare(e, name, opcode.DeclareGlobalVar(name, deletable:))
}

fn emit_declare_fn(e: Emitter, name: String) -> Emitter {
  let deletable = e.function.deletable_global_vars
  emit_declare(e, name, opcode.DeclareGlobalFn(name, deletable:))
}

fn emit_declare(e: Emitter, name: String, global: opcode.Op) -> Emitter {
  case e.function.info.vars_go_to, var_home(e, e.place.scope, name) {
    ToGlobal, _ -> emit_op(e, global)
    ToHolder(_), HomeEvals(slot:) ->
      emit_op(e, opcode.DeclareEvalVar(name, slot:))
    ToHolder(_), HomeLocal(_) | ToHolder(_), HomeGlobal -> e
  }
}

fn declare_lex(e: Emitter, name: String, is_const is_const: Bool) -> Emitter {
  case at_global_lex(e) {
    True -> emit_op(e, opcode.DeclareGlobalLex(name, is_const))
    False -> e
  }
}

// init store bypassing tdz/const checks
fn init_lex(e: Emitter, name: String) -> Emitter {
  case at_global_lex(e) {
    True -> emit_op(e, opcode.InitGlobalLex(name))
    False -> emit_var_init(e, name)
  }
}

fn emit_ir(e: Emitter, op: IrOp) -> Emitter {
  case op {
    IrLabel(_) -> Emitter(..e, code: [op, ..e.code], line: 0)
    _ -> Emitter(..e, code: [op, ..e.code])
  }
}

fn emit_op(e: Emitter, op: opcode.Op) -> Emitter {
  emit_ir(e, IrFinal(op))
}

fn track_arguments_ref(e: Emitter, name: String) -> Emitter {
  case name_id.text_is_arguments(name) {
    True ->
      Emitter(
        ..e,
        made: Made(..e.made, references_arguments: True, arguments_escape: True),
      )
    False -> e
  }
}

type ApplyArgumentsForwarding {
  ApplyArgumentsForwarding(this_arg: ast.Expression, arguments_slot: Int)
}

// f.apply(t, arguments) reading the implicit binding: forward without materialising
fn apply_arguments_forwarding(
  e: Emitter,
  call: ast.Expression,
) -> Option(ApplyArgumentsForwarding) {
  let own_binding = case e.function.is_arrow, e.function.code_kind {
    False, lexical.FunctionCode | False, lexical.MethodCode -> True
    _, _ -> False
  }
  case call {
    ast.CallExpression(
      _,
      ast.MemberExpression(_, _, ast.Dot(name: "apply", ..)),
      [this_arg, ast.Identifier(name: "arguments", ..)],
    )
      if own_binding
    ->
      // only the implicit binding, not a param or let named arguments
      case this_arg, resolve(e, "arguments") {
        ast.SpreadElement(..), _ -> None
        _, scope.Plain(scope.Local(slot:, boxed: False, kind: VarBinding, ..))
        -> Some(ApplyArgumentsForwarding(this_arg:, arguments_slot: slot))
        _, _ -> None
      }
    _ -> None
  }
}

fn emit_var_get(e: Emitter, name: String) -> Emitter {
  let e = track_arguments_ref(e, name)
  let #(crossed, fallback) = split_with_chain(resolve(e, name))
  use e <- emit_with_chain(e, crossed, opcode.IrWithGetVar(name, _))
  emit_target_get(e, fallback)
}

// §13.3.6.2 leaves [f, this]: this is the with object if resolved through one
fn emit_var_get_as_callee(e: Emitter, name: String) -> Emitter {
  let e = track_arguments_ref(e, name)
  let #(crossed, fallback) = split_with_chain(resolve(e, name))
  let probe = fn(e, holder: scope.Crossed, done) {
    case holder.of_with {
      True ->
        emit_slot_get(e, holder.object)
        |> emit_ir(opcode.IrWithGetVarThis(name, done))
      // what an eval declared is called like any other variable
      False ->
        push_const(e, mk_undefined())
        |> emit_slot_get(holder.object)
        |> emit_ir(opcode.IrWithGetVar(name, done))
        |> emit_op(opcode.Pop)
    }
  }
  use e <- emit_probes(e, crossed, probe)
  let e = push_const(e, mk_undefined())
  emit_target_get(e, fallback)
}

fn emit_var_put(e: Emitter, name: String) -> Emitter {
  let e = track_arguments_ref(e, name)
  let #(crossed, fallback) = split_with_chain(resolve(e, name))
  use e <- emit_with_chain(e, crossed, opcode.IrWithPutVar(name, _))
  emit_target_put(e, fallback, name, after_read: False)
}

// init store, bypasses const/tdz checks, not an arguments reference
fn emit_var_init(e: Emitter, name: String) -> Emitter {
  case var_home(e, e.place.scope, name) {
    HomeLocal(scope.Binding(slot:, kind:, ..) as binding) ->
      case kind {
        // only a store to a let asks
        LetBinding -> Emitter(..e, initialized: set.insert(e.initialized, slot))
        _ -> e
      }
      |> emit_slot_put(scope.binding_ref(binding))
    HomeGlobal -> emit_op(e, opcode.PutGlobal(key.named(name)))
    HomeEvals(slot:) -> emit_op(e, opcode.PutEvalVar(name, slot:))
  }
}

// typeof a name that nothing has never throws (§13.5.3)
fn emit_var_typeof(e: Emitter, name: String) -> Emitter {
  let e = track_arguments_ref(e, name)
  let #(crossed, fallback) = split_with_chain(resolve(e, name))
  let typeof_fallback = fn(e: Emitter) {
    case fallback {
      scope.Local(..) -> emit_target_get(e, fallback) |> emit_op(opcode.TypeOf)
      scope.Global(name:) -> emit_op(e, opcode.TypeofGlobal(key.named(name)))
    }
  }
  case crossed {
    [] -> typeof_fallback(e)
    _ -> {
      let #(hit, e) = fresh_label(e)
      let #(end, e) = fresh_label(e)
      let e =
        list.fold(crossed, e, fn(e, holder) {
          e
          |> emit_slot_get(holder.object)
          |> emit_ir(opcode.IrWithGetVar(name, hit))
        })
      let e = typeof_fallback(e)
      let e = emit_ir(e, IrJump(end))
      let e = emit_ir(e, IrLabel(hit))
      let e = emit_op(e, opcode.TypeOf)
      emit_ir(e, IrLabel(end))
    }
  }
}

fn emit_var_delete(e: Emitter, name: String) -> Emitter {
  let e = track_arguments_ref(e, name)
  let #(crossed, fallback) = split_with_chain(resolve(e, name))
  use e <- emit_with_chain(e, crossed, opcode.IrWithDeleteVar(name, _))
  case fallback {
    scope.Local(..) -> push_const(e, mk_bool(False))
    scope.Global(name:) -> emit_op(e, opcode.DeleteGlobalVar(name))
  }
}

// resolved once by emit_var_ref_make so get/put never re-resolve after the rhs
type VarRef {
  VarRef(
    name: String,
    fallback: scope.BindingTarget,
    base_slot: Option(Int),
    read: Bool,
  )
}

// §13.15.2 1.a: resolve before the rhs; stash the with base in a scratch slot
fn emit_var_ref_make(e: Emitter, name: String) -> #(VarRef, Emitter) {
  let e = track_arguments_ref(e, name)
  let #(crossed, fallback) = split_with_chain(resolve(e, name))
  case crossed {
    [] -> #(VarRef(name:, fallback:, base_slot: None, read: False), e)
    _ -> {
      let #(slot, e) = acquire_ref_slot(e)
      let #(lref, e) = fresh_label(e)
      let e =
        list.fold(crossed, e, fn(e, holder) {
          e
          |> emit_slot_get(holder.object)
          |> emit_ir(opcode.IrWithMakeRef(name, lref))
        })
      // undefined base means take the static fallback
      let e = push_const(e, mk_undefined())
      let e = emit_ir(e, IrLabel(lref))
      #(
        VarRef(name:, fallback:, base_slot: Some(slot), read: False),
        emit_op(e, opcode.PutLocal(slot)),
      )
    }
  }
}

fn emit_var_ref_get(e: Emitter, ref: VarRef) -> Emitter {
  case ref.base_slot {
    None -> emit_target_get(e, ref.fallback)
    Some(slot) -> {
      let #(got, e) = fresh_label(e)
      let e = emit_op(e, opcode.GetLocal(slot))
      let e = emit_ir(e, opcode.IrWithGetRefValue(ref.name, got))
      let e = emit_target_get(e, ref.fallback)
      emit_ir(e, IrLabel(got))
    }
  }
}

fn emit_var_ref_put(e: Emitter, ref: VarRef) -> Emitter {
  case ref.base_slot {
    None -> emit_target_put(e, ref.fallback, ref.name, after_read: ref.read)
    Some(slot) -> {
      let free_ref_slots = [slot, ..e.made.free_ref_slots]
      let e = Emitter(..e, made: Made(..e.made, free_ref_slots:))
      let #(done, e) = fresh_label(e)
      let e = emit_op(e, opcode.GetLocal(slot))
      let e = emit_ir(e, opcode.IrWithPutRefValue(ref.name, done))
      let e = emit_target_put(e, ref.fallback, ref.name, after_read: ref.read)
      emit_ir(e, IrLabel(done))
    }
  }
}

// make ref -> body -> dup -> put; ref resolved once before body
fn with_identifier_write(
  e: Emitter,
  name: String,
  body: fn(Emitter) -> Result(Emitter, EmitError),
) -> Result(Emitter, EmitError) {
  let #(ref, e) = emit_var_ref_make(e, name)
  use e <- result.map(body(e))
  e |> emit_op(opcode.Dup) |> emit_var_ref_put(ref)
}

// the get goes through the same ref as the put
fn with_identifier_read_write(
  e: Emitter,
  name: String,
  body: fn(Emitter) -> Result(Emitter, EmitError),
) -> Result(Emitter, EmitError) {
  let #(ref, e) = emit_var_ref_make(e, name)
  let e = emit_var_ref_get(e, ref)
  use e <- result.map(body(e))
  e |> emit_op(opcode.Dup) |> emit_var_ref_put(VarRef(..ref, read: True))
}

// §14.7.4.2 per-iteration copy into a fresh box, no-op when unboxed
fn emit_var_rebox(e: Emitter, name: String) -> Emitter {
  let assert scope.Plain(target) = resolve(e, name)
    as "emit: a loop's own variable is outside of a holder"
  case target {
    scope.Local(slot:, boxed: True, ..) ->
      e
      |> emit_op(opcode.GetBoxed(slot))
      |> emit_op(opcode.PutLocal(slot))
      |> emit_op(opcode.BoxLocal(slot))
    _ -> e
  }
}

fn resolve(e: Emitter, name: String) -> scope.Resolution {
  scope.lookup(e.place.scope, name)
}

fn split_with_chain(
  res: scope.Resolution,
) -> #(List(scope.Crossed), scope.BindingTarget) {
  case res {
    scope.WithChain(crossed:, fallback:) -> #(crossed, fallback)
    scope.Plain(target) -> #([], target)
  }
}

fn emit_target_get(e: Emitter, res: scope.BindingTarget) -> Emitter {
  case res {
    scope.Local(slot:, boxed: True, once: True, kind: CaptureBinding, ..) ->
      emit_op(e, opcode.GetBoxedOnce(slot))
    scope.Local(slot:, boxed:, ..) ->
      emit_slot_get(e, scope.SlotRef(slot:, boxed:))
    scope.Global(name:) -> emit_op(e, opcode.GetGlobal(key.named(name)))
  }
}

// after_read: a get already ran, skip the tdz check
fn emit_target_put(
  e: Emitter,
  res: scope.BindingTarget,
  name: String,
  after_read after_read: Bool,
) -> Emitter {
  case res {
    scope.Global(name:) -> emit_op(e, opcode.PutGlobal(key.named(name)))
    scope.Local(slot:, boxed:, kind:, declared_kind:, ..) -> {
      let ref = scope.SlotRef(slot:, boxed:)
      case declared_kind, kind {
        // const always throws, but before its declaration it is the read that
        // does; nfe self-name throws only in strict, else drops
        ConstBinding, _ -> {
          let e = case after_read {
            True -> e
            False -> emit_slot_get(e, ref) |> emit_op(opcode.Pop)
          }
          emit_op(e, opcode.ThrowConstAssign(name))
        }
        FnNameBinding, _ ->
          case e.function.strict {
            True -> emit_op(e, opcode.ThrowConstAssign(name))
            False -> emit_op(e, opcode.Pop)
          }
        // capture may still be in tdz, so check unless a read just succeeded
        _, CaptureBinding ->
          case after_read {
            True -> emit_slot_put(e, ref)
            False -> emit_checked_put(e, ref)
          }
        // let not yet initialized linearly: the store may run during tdz
        _, LetBinding ->
          case after_read || set.contains(e.initialized, slot) {
            True -> emit_slot_put(e, ref)
            False -> emit_checked_put(e, ref)
          }
        _, _ -> emit_slot_put(e, ref)
      }
    }
  }
}

// tdz-checked store: read (throws on uninit), pop, then store
fn emit_checked_put(e: Emitter, ref: scope.SlotRef) -> Emitter {
  e
  |> emit_slot_get(ref)
  |> emit_op(opcode.Pop)
  |> emit_slot_put(ref)
}

// §14.11 probe each holder the search crosses innermost first, else fallback
fn emit_with_chain(
  e: Emitter,
  crossed: List(scope.Crossed),
  with_op: fn(LabelId) -> IrOp,
  fallback: fn(Emitter) -> Emitter,
) -> Emitter {
  let probe = fn(e, holder: scope.Crossed, done) {
    emit_slot_get(e, holder.object) |> emit_ir(with_op(done))
  }
  emit_probes(e, crossed, probe, fallback)
}

// `probe` goes to the label when the holder has the name
fn emit_probes(
  e: Emitter,
  crossed: List(scope.Crossed),
  probe: fn(Emitter, scope.Crossed, LabelId) -> Emitter,
  fallback: fn(Emitter) -> Emitter,
) -> Emitter {
  case crossed {
    [] -> fallback(e)
    _ -> {
      let #(done, e) = fresh_label(e)
      let e = list.fold(crossed, e, fn(e, holder) { probe(e, holder, done) })
      let e = fallback(e)
      emit_ir(e, IrLabel(done))
    }
  }
}

// reuse a freed scratch slot (lifo) or mint a new one
fn acquire_ref_slot(e: Emitter) -> #(Int, Emitter) {
  case e.made.free_ref_slots {
    [slot, ..rest] -> #(
      slot,
      Emitter(..e, made: Made(..e.made, free_ref_slots: rest)),
    )
    [] -> fresh_slot(e)
  }
}

fn push_const(e: Emitter, val: JsVal) -> Emitter {
  emit_op(e, opcode.PushConst(val))
}

// [a, b] -> [a op b]
fn emit_binary(e: Emitter, op: ast.BinaryOp) -> Emitter {
  case folded(e.code, op) {
    Some(code) -> Emitter(..e, code:)
    None -> emit_ir(e, IrBinOp(const_fold.translate_binop(op)))
  }
}

// with the two constants it ends in made into one
fn folded(code: List(IrOp), op: ast.BinaryOp) -> Option(List(IrOp)) {
  case code {
    [IrFinal(opcode.PushConst(b)), IrFinal(opcode.PushConst(a)), ..code] -> {
      use val <- option.map(const_fold.fold_binary(op, a, b))
      [IrFinal(opcode.PushConst(val)), ..code]
    }
    _ -> None
  }
}

fn push_text(e: Emitter, text: String) -> Emitter {
  push_const(e, mk_string(bytes.unshared(text)))
}

// a long slice of the source keeps all of it in memory, and the garbage collector
// counts all of it again for each slice in another process

// #x names use brand-checked private opcodes; [obj, ..] -> [val, ..]
fn emit_get_field(e: Emitter, name: String) -> Emitter {
  case name {
    "#" <> _ ->
      e
      |> emit_var_get(name)
      |> emit_op(opcode.GetPrivateFieldDyn)
    _ -> emit_ir(e, IrGetField(name))
  }
}

// [obj, ..] -> [val, obj, ..]
fn emit_get_field_keep(e: Emitter, name: String) -> Emitter {
  case name {
    "#" <> _ ->
      e
      |> emit_var_get(name)
      |> emit_op(opcode.GetPrivateFieldDynKeep)
    _ -> emit_ir(e, IrGetFieldKeep(name))
  }
}

// [val, obj, ..] -> [val, ..]
fn emit_put_field(e: Emitter, name: String) -> Emitter {
  case name {
    "#" <> _ ->
      e
      |> emit_var_get(name)
      |> emit_op(opcode.PutPrivateFieldDyn)
    _ -> emit_ir(e, IrPutField(name))
  }
}

fn fresh_label(e: Emitter) -> #(LabelId, Emitter) {
  let label = e.next_label
  #(opcode.LabelId(label), Emitter(..e, next_label: label + 1))
}

// anonymous slot past all named bindings, never captured
fn fresh_slot(e: Emitter) -> #(Int, Emitter) {
  let slot = e.made.local_count
  #(slot, Emitter(..e, made: Made(..e.made, local_count: slot + 1)))
}

fn completing(e: Emitter, completion_var: Option(Int)) -> Emitter {
  Emitter(..e, place: Place(..e.place, completion_var:))
}

fn push_frame(e: Emitter, frame: Frame) -> Emitter {
  let frame_stack = [frame, ..e.place.frame_stack]
  Emitter(..e, place: Place(..e.place, frame_stack:, pending_label: None))
}

// iterator loops: call after the body PushTry so the crossing PopTry lines up
fn push_loop(
  e: Emitter,
  break_target: LabelId,
  continue_target: LabelId,
  iterator: LoopIter,
) -> Emitter {
  push_frame(
    e,
    LoopFrame(
      break_target:,
      continue_target:,
      label: e.place.pending_label,
      iterator:,
    ),
  )
}

fn push_switch(e: Emitter, break_target: LabelId) -> Emitter {
  push_frame(e, SwitchFrame(break_target:, label: e.place.pending_label))
}

// not via push_frame: pending_label must survive a barrier
fn push_barrier(
  e: Emitter,
  pop_try pop_try: Int,
  label_finally label_finally: Option(LabelId),
  drop drop: Int,
) -> Emitter {
  let frame_stack = [
    BarrierFrame(pop_try:, label_finally:, drop_count: drop),
    ..e.place.frame_stack
  ]
  Emitter(..e, place: Place(..e.place, frame_stack:))
}

fn pop_frame(e: Emitter) -> Emitter {
  let assert [_, ..rest] = e.place.frame_stack
  Emitter(..e, place: Place(..e.place, frame_stack: rest))
}

fn repeat_ir(e: Emitter, op: IrOp, n: Int) -> Emitter {
  case n <= 0 {
    True -> e
    False -> repeat_ir(emit_ir(e, op), op, n - 1)
  }
}

// swap;pop n times: discards n slots under top of stack
fn emit_drop_under_top(e: Emitter, n: Int) -> Emitter {
  case n <= 0 {
    True -> e
    False ->
      emit_drop_under_top(
        e |> emit_op(opcode.Swap) |> emit_op(opcode.Pop),
        n - 1,
      )
  }
}

// dummy slot + gosub + drop, stack-neutral
fn emit_gosub_normal(e: Emitter, fin_label: LabelId) -> Emitter {
  e
  |> push_const(mk_undefined())
  |> emit_ir(IrGosub(fin_label))
  |> emit_op(opcode.Pop)
}

// subroutine entry stack: [retpc, slot, ..base]
fn emit_finally_subroutine(
  e: Emitter,
  throw_label: LabelId,
  fin_label: LabelId,
  emit_finally: fn(Emitter) -> Result(Emitter, EmitError),
) -> Result(Emitter, EmitError) {
  let e = emit_ir(e, IrLabel(throw_label))
  let e = emit_ir(e, IrGosub(fin_label))
  let e = emit_op(e, opcode.Throw)

  let e = emit_ir(e, IrLabel(fin_label))
  let saved_cv = e.place.completion_var
  let #(value, e) = case saved_cv {
    None -> #(None, e)
    Some(outer) -> {
      let #(inner, e) = fresh_slot(e)
      let e = emit_store_const(e, inner, mk_undefined())
      #(Some(FinallyValue(inner:, outer:)), e)
    }
  }
  let e = push_frame(e, FinallyFrame(value:))
  let e = completing(e, option.map(value, fn(value) { value.inner }))
  use e <- result.try(emit_finally(e))
  let e = completing(e, saved_cv)
  let e = pop_frame(e)
  Ok(emit_op(e, opcode.Ret))
}

// outer PushTry -> throw, inner -> catch; emit_catch emits its own label
fn emit_try_catch_finally(
  e: Emitter,
  emit_body: fn(Emitter) -> Result(Emitter, EmitError),
  emit_finally: fn(Emitter) -> Result(Emitter, EmitError),
  emit_catch: fn(Emitter, LabelId, LabelId) -> Result(Emitter, EmitError),
) -> Result(Emitter, EmitError) {
  let #(throw_label, e) = fresh_label(e)
  let #(catch_label, e) = fresh_label(e)
  let #(fin_label, e) = fresh_label(e)
  let #(end_label, e) = fresh_label(e)

  let e = emit_ir(e, IrPushTry(throw_label, Finally(fin_label)))
  let e = emit_ir(e, IrPushTry(catch_label, CatchOnly))
  let e = push_barrier(e, pop_try: 2, label_finally: Some(fin_label), drop: 0)
  use e <- result.try(emit_body(e))
  let e = pop_frame(e)
  let e = emit_op(e, opcode.PopTry)
  let e = emit_op(e, opcode.PopTry)
  let e = emit_gosub_normal(e, fin_label)
  let e = emit_ir(e, IrJump(end_label))

  // stack = [thrown, ..base], outer try still active
  use e <- result.try(emit_catch(e, catch_label, fin_label))
  let e = emit_op(e, opcode.PopTry)
  let e = emit_gosub_normal(e, fin_label)
  let e = emit_ir(e, IrJump(end_label))

  use e <- result.map(emit_finally_subroutine(
    e,
    throw_label,
    fin_label,
    emit_finally,
  ))
  emit_ir(e, IrLabel(end_label))
}

// §14.8 unlabeled break skips labeled blocks; continue only targets loops
fn frame_target(
  frame: Frame,
  name: Option(String),
  is_continue is_continue: Bool,
) -> Option(LabelId) {
  case frame, is_continue {
    LoopFrame(continue_target:, label:, ..), True ->
      label_matches(label, name, continue_target)
    LoopFrame(break_target:, label:, ..), False
    | SwitchFrame(break_target:, label:), False
    -> label_matches(label, name, break_target)
    LabeledBlockFrame(break_target:, label:), False ->
      case name == Some(label) {
        True -> Some(break_target)
        False -> None
      }
    SwitchFrame(..), True
    | LabeledBlockFrame(..), True
    | BarrierFrame(..), _
    | FinallyFrame(..), _
    -> None
  }
}

// unlabeled jumps take the nearest frame; labeled ones need the frame's label
fn label_matches(
  label: Option(String),
  name: Option(String),
  target: LabelId,
) -> Option(LabelId) {
  case name == None || name == label {
    True -> Some(target)
    False -> None
  }
}

// pop trys, drop slots, close iterator, run finally; a return value rides on top
fn emit_cross_frame(
  e: Emitter,
  frame: Frame,
  value_on_top value_on_top: Bool,
) -> Emitter {
  let keep_value_on_top = fn(e) {
    case value_on_top {
      True -> emit_op(e, opcode.Swap)
      False -> e
    }
  }
  case frame {
    LoopFrame(iterator: NoIter, ..) | SwitchFrame(..) | LabeledBlockFrame(..) ->
      e
    LoopFrame(iterator: Keys, ..) ->
      e
      |> keep_value_on_top
      |> emit_op(opcode.Pop)
    LoopFrame(iterator: SyncIter, ..) ->
      e
      |> emit_op(opcode.PopTry)
      |> keep_value_on_top
      |> emit_op(opcode.IteratorClose)
    LoopFrame(iterator: AsyncIter, ..) ->
      e
      |> emit_op(opcode.PopTry)
      |> keep_value_on_top
      |> emit_async_iterator_close
    BarrierFrame(pop_try:, label_finally:, drop_count:) -> {
      let e = repeat_ir(e, IrFinal(opcode.PopTry), pop_try)
      let e = case value_on_top {
        True -> emit_drop_under_top(e, drop_count)
        False -> repeat_ir(e, IrFinal(opcode.Pop), drop_count)
      }
      case label_finally, value_on_top {
        None, _ -> e
        // the value doubles as the subroutine's dummy slot
        Some(lbl), True -> emit_ir(e, IrGosub(lbl))
        Some(lbl), False -> emit_gosub_normal(e, lbl)
      }
    }
    FinallyFrame(..) if value_on_top -> emit_drop_under_top(e, 2)
    FinallyFrame(value:) -> {
      let e = repeat_ir(e, IrFinal(opcode.Pop), 2)
      case value {
        Some(FinallyValue(inner:, outer:)) ->
          e |> emit_scratch_get(inner) |> emit_scratch_put(outer)
        None -> e
      }
    }
  }
}

// §7.4.13 async iterator close, normal completion: [iter, ..] -> [..]
fn emit_async_iterator_close(e: Emitter) -> Emitter {
  let #(no_ret, e) = fresh_label(e)
  let #(closed, e) = fresh_label(e)
  e
  |> emit_op(opcode.AsyncLoopObject)
  |> emit_ir(IrGetFieldKeep("return"))
  |> emit_op(opcode.Dup)
  |> emit_ir(IrJumpIfNullish(no_ret))
  |> emit_op(opcode.CallMethod(0))
  |> emit_op(opcode.Await)
  |> emit_op(opcode.IteratorCheckObject)
  |> emit_ir(IrJump(closed))
  // [ret(nullish), iter, ..]
  |> emit_ir(IrLabel(no_ret))
  |> emit_op(opcode.Pop)
  |> emit_ir(IrLabel(closed))
  |> emit_op(opcode.Pop)
}

fn emit_goto_loop(
  e: Emitter,
  name: Option(String),
  is_continue is_continue: Bool,
) -> Result(Emitter, EmitError) {
  emit_goto_loop_walk(e, e.place.frame_stack, name, is_continue)
}

fn emit_goto_loop_walk(
  e: Emitter,
  stack: List(Frame),
  name: Option(String),
  is_continue is_continue: Bool,
) -> Result(Emitter, EmitError) {
  case stack {
    [] ->
      case is_continue {
        True -> Error(ContinueOutsideLoop)
        False -> Error(BreakOutsideLoop)
      }
    [frame, ..rest] ->
      case frame_target(frame, name, is_continue) {
        Some(target) -> Ok(emit_ir(e, IrJump(target)))
        None ->
          emit_cross_frame(e, frame, value_on_top: False)
          |> emit_goto_loop_walk(rest, name, is_continue)
      }
  }
}

// keep ApplyArguments sites if arguments never escapes, else lower to reads
fn rewrite_apply_arguments(
  code: List(IrOp),
  forward forward: Bool,
  simple_params simple_params: Bool,
) -> List(IrOp) {
  use op <- list.flat_map(code)
  case op, forward {
    IrFinal(opcode.ApplyArguments(slot:, ..)), True -> [
      IrFinal(opcode.ApplyArguments(slot:, simple_params:)),
    ]
    // code is newest-first, so this reads GetLocal then CallMethod
    IrFinal(opcode.ApplyArguments(slot:, ..)), False -> [
      IrFinal(opcode.CallMethod(2)),
      IrFinal(opcode.GetLocal(slot)),
    ]
    _, _ -> [op]
  }
}

fn add_child(e: Emitter, child: FunctionCode) -> #(Int, Emitter) {
  // arrow refs propagate to the parent; non-arrows own their slots
  let e = case child.is_arrow && child.references_arguments {
    True -> arguments_in_arrow(e)
    False -> e
  }
  let index = e.made.next_child
  compile_task.after_full_collection()
  // its code takes many times the room that the template does
  let child = template.of_function(child, e.function.tree, e.function.info)
  let children = [child, ..e.made.children]
  #(index, Emitter(..e, made: Made(..e.made, children:, next_child: index + 1)))
}

// the op that makes a closure of a function that waits. Its stub is shared with
// those before it that are alike
fn add_waiting(e: Emitter, stub: Stub, closure: LazyClosure) {
  compile_task.after_full_collection()
  let LazyClosure(slots:, record:) = closure
  let lent = [slots, ..e.made.lent]
  let #(stub_index, made) = case dict.get(e.made.stub_indices, stub) {
    Ok(index) -> #(index, Made(..e.made, lent:))
    Error(Nil) -> {
      let index = e.made.next_child
      let made =
        Made(
          ..e.made,
          lent:,
          children: [template.of_stub(stub), ..e.made.children],
          next_child: index + 1,
          stub_indices: dict.insert(e.made.stub_indices, stub, index),
        )
      #(index, made)
    }
  }
  #(opcode.MakeLazyClosure(stub_index:, record:), Emitter(..e, made:))
}

fn arguments_in_arrow(e: Emitter) -> Emitter {
  let made = Made(..e.made, references_arguments: True, arguments_escape: True)
  Emitter(..e, made:)
}

// None at script/module root: top-level this has no slot, reads undefined
fn resolve_lexical(
  e: Emitter,
  ref: lexical.LexicalRef,
) -> Option(scope.SlotRef) {
  let info = e.function.info
  let boxed = lexical.refs_get(info.lexical_boxed, ref)
  scope.lexical_slot_in(info, ref)
  |> option.map(fn(slot) { scope.SlotRef(slot:, boxed:) })
}

fn emit_lexical_get(e: Emitter, ref: lexical.LexicalRef) -> Emitter {
  case resolve_lexical(e, ref) {
    Some(slot) -> reads_lexical(e, ref) |> emit_slot_get(slot)
    None -> push_const(e, mk_undefined())
  }
}

fn reads_lexical(e: Emitter, ref: lexical.LexicalRef) -> Emitter {
  let read = e.made.lexical_read
  case lexical.refs_get(read, ref) {
    True -> e
    False -> {
      let lexical_read = lexical.refs_with(read, ref)
      Emitter(..e, made: Made(..e.made, lexical_read:))
    }
  }
}

fn emit_this_get(e: Emitter) -> Emitter {
  emit_lexical_get(e, lexical.ThisRef)
}

// §10.2.4 writing an initialized this is a ReferenceError
fn emit_this_bind(e: Emitter) -> Emitter {
  let e = reads_lexical(e, lexical.ThisRef)
  case resolve_lexical(e, lexical.ThisRef) {
    Some(scope.SlotRef(slot:, boxed: True)) ->
      emit_op(e, opcode.PutBoxedCheckInit(slot))
    Some(scope.SlotRef(slot:, boxed: False)) ->
      emit_op(e, opcode.PutLocalCheckInit(slot))
    None -> e
  }
}

// stack after: [home_proto, this, ..]
fn emit_super_base(e: Emitter) -> Emitter {
  e
  |> emit_this_get
  |> emit_lexical_get(lexical.HomeObjectRef)
  |> emit_op(opcode.GetPrototypeOf)
}

// stack after: [key, home_proto, this, ..]
fn emit_super_ref(
  e: Emitter,
  property: ast.MemberProperty,
) -> Result(Emitter, EmitError) {
  emit_super_key(emit_super_base(e), property)
}

// stack after: [method, this, ..]
fn emit_super_method_ref(
  e: Emitter,
  property: ast.MemberProperty,
) -> Result(Emitter, EmitError) {
  let e =
    e
    |> emit_this_get
    |> emit_op(opcode.Dup)
    |> emit_lexical_get(lexical.HomeObjectRef)
    |> emit_op(opcode.GetPrototypeOf)
  use e <- result.map(emit_super_key(e, property))
  emit_op(e, opcode.GetSuperValue)
}

fn emit_super_key(
  e: Emitter,
  property: ast.MemberProperty,
) -> Result(Emitter, EmitError) {
  case property {
    ast.Dot(name:, ..) -> Ok(push_const(e, mk_string(name)))
    ast.Bracket(expression:) -> emit_expr(e, expression)
  }
}

// [..] -> [old, ..put-args]; returns the matching [new, ..put-args] -> [new]
fn emit_member_get_keep(
  e: Emitter,
  target: AssignTarget,
) -> Result(#(fn(Emitter) -> Emitter, Emitter), EmitError) {
  case target {
    SuperMember(property:) -> {
      use e <- result.map(emit_super_ref(e, property))
      #(emit_op(_, opcode.PutSuperValue), emit_op(e, opcode.GetSuperValueKeep))
    }
    StaticMember(object:, prop:) -> {
      use e <- result.map(emit_expr(e, object))
      #(emit_put_field(_, prop), emit_get_field_keep(e, prop))
    }
    ComputedMember(object:, key:) -> {
      use e <- result.try(emit_expr(e, object))
      use e <- result.map(emit_expr(e, key))
      #(emit_op(_, opcode.PutElem), emit_op(e, opcode.GetElemKeep))
    }
    PlainTarget(_) -> Error(NonMemberLValue)
  }
}

// stack-neutral
fn emit_field_inits(e: Emitter, how: FieldInits) -> Result(Emitter, EmitError) {
  case how {
    ByCall ->
      emit_this_get(e)
      |> emit_var_get(class_fields_init)
      |> emit_op(opcode.CallMethod(0))
      |> emit_op(opcode.Pop)
      |> Ok
    ByCallIfAny -> Ok(emit_field_init_if_any(e))
    InPlace(inits:) -> list.try_fold(inits, e, emit_field_init)
  }
}

// stack-neutral; skipped when the const is undefined (no fields)
fn emit_field_init_if_any(e: Emitter) -> Emitter {
  let #(skip, e) = fresh_label(e)
  e
  |> emit_var_get(class_fields_init)
  |> emit_op(opcode.Dup)
  |> emit_ir(IrJumpIfFalse(skip))
  |> emit_this_get
  |> emit_op(opcode.Swap)
  |> emit_op(opcode.CallMethod(0))
  |> emit_ir(IrLabel(skip))
  |> emit_op(opcode.Pop)
}

// what an emitter that is through says of its function, but for what only the
// code around that knows
fn finish(e: Emitter) -> FunctionCode {
  let Function(
    fn_scope:,
    nested_captures:,
    strict:,
    is_async:,
    is_generator:,
    is_arrow:,
    code_kind:,
    ..,
  ) = e.function
  let Made(
    children:,
    local_count:,
    lexical_read:,
    lent:,
    references_arguments:,
    ..,
  ) = e.made
  FunctionCode(
    scope_id: fn_scope,
    name: None,
    arity: 0,
    length: 0,
    code: e.code,
    children: list.reverse(children),
    local_count:,
    nested_captures:,
    lexical_read:,
    lent:,
    is_strict: strict,
    is_arrow:,
    is_derived_constructor: False,
    is_generator:,
    is_async:,
    is_constructor: False,
    is_class_constructor: False,
    references_arguments:,
    code_kind:,
  )
}

fn emit_stmt_tail(
  e: Emitter,
  stmt: ast.Statement,
) -> Result(Emitter, EmitError) {
  case stmt {
    ast.ExpressionStatement(expression: expr, ..) -> emit_expr(e, expr)

    ast.BlockStatement(body) -> emit_block(e, body, tail: True)

    ast.IfStatement(cond, cons, alt) ->
      emit_if(e, cond, cons, alt, emit_stmt_tail, push_const(_, mk_undefined()))

    // finally body never supplies the completion value (§14.15.3)
    ast.TryStatement(_, ast.TryFinally(..))
    | ast.TryStatement(_, ast.TryCatchFinally(..)) ->
      emit_stmt_tail_completion(e, stmt)

    ast.TryStatement(block, ast.TryCatch(clause)) ->
      emit_try_catch(e, block, clause, tail: True)

    ast.WithStatement(object, body) -> emit_with(e, object, body, tail: True)

    ast.WhileStatement(..)
    | ast.DoWhileStatement(..)
    | ast.ForStatement(..)
    | ast.ForInStatement(..)
    | ast.ForOfStatement(..)
    | ast.LabeledStatement(..)
    | ast.SwitchStatement(..) -> emit_stmt_tail_completion(e, stmt)

    _ -> {
      use e <- result.map(emit_stmt(e, stmt))
      push_const(e, mk_undefined())
    }
  }
}

fn emit_stmt_tail_completion(
  e: Emitter,
  stmt: ast.Statement,
) -> Result(Emitter, EmitError) {
  let #(slot, e) = fresh_slot(e)
  let saved_var = e.place.completion_var
  let e = emit_store_const(e, slot, mk_undefined())
  let e = completing(e, Some(slot))
  use e <- result.map(emit_stmt(e, stmt))
  let e = completing(e, saved_var)
  emit_scratch_get(e, slot)
}

// line 0 marks synthetic statements, no IrLine
fn set_line(e: Emitter, line: Int) -> Emitter {
  case line == 0 || line == e.line {
    True -> e
    False ->
      case e.code {
        // replace an immediately preceding marker instead of stacking
        [opcode.IrLine(_), ..rest] ->
          Emitter(..e, code: [opcode.IrLine(line), ..rest], line:)
        _ -> Emitter(..emit_ir(e, opcode.IrLine(line)), line:)
      }
  }
}

fn emit_block_body(
  e: Emitter,
  body: List(ast.StmtWithLine),
  tail tail: Bool,
) -> Result(Emitter, EmitError) {
  case tail {
    True -> emit_stmts_tail(e, body)
    False -> emit_stmts(e, body)
  }
}

fn emit_block(
  e: Emitter,
  body: List(ast.StmtWithLine),
  tail tail: Bool,
) -> Result(Emitter, EmitError) {
  // blocks declaring nothing have no scope node, skip entirely
  use <- bool.lazy_guard(!ast_util.block_has_declarations(body), fn() {
    emit_block_body(e, body, tail:)
  })
  use e <- in_child_scope(e, in_block: True)
  use e <- result.try(emit_block_declarations(e, body))
  case ast_util.has_using_decl(body) {
    True -> emit_block_using(e, body, tail:)
    False -> emit_block_body(e, body, tail:)
  }
}

fn emit_block_using(
  e: Emitter,
  body: List(ast.StmtWithLine),
  tail tail: Bool,
) -> Result(Emitter, EmitError) {
  let #(slots, items, e) = build_using_slots(e, body)
  let e = emit_using_prelude(e, slots)
  let saved_cv = e.place.completion_var
  let #(cv, e) = case tail {
    False -> #(None, e)
    True -> {
      let #(slot, e) = fresh_slot(e)
      let e = emit_store_const(e, slot, mk_undefined())
      #(Some(slot), completing(e, Some(slot)))
    }
  }
  use e <- result.map({
    use e <- emit_using_try_wrap(e, slots)
    emit_using_body(e, items)
  })
  let e = completing(e, saved_cv)
  case cv {
    Some(slot) -> emit_scratch_get(e, slot)
    None -> e
  }
}

// slots already seeded at block entry; just init the function bindings
fn emit_block_declarations(
  e: Emitter,
  body: List(ast.StmtWithLine),
) -> Result(Emitter, EmitError) {
  use #(funcs, e) <- result.map(collect_hoisted_funcs(e, body))
  list.fold(funcs, e, fn(e, hf) {
    let #(name, make) = hf
    let e = emit_op(e, make)
    emit_var_init(e, name)
  })
}

// annex b §B.3.1: function as if/else clause acts as a block
fn block_wrap_fn_decl(stmt: ast.Statement) -> ast.Statement {
  case stmt {
    ast.FunctionDeclaration(..) ->
      ast.BlockStatement([ast.StmtWithLine(0, stmt)])
    _ -> stmt
  }
}

fn emit_if(
  e: Emitter,
  condition: ast.Expression,
  consequent: ast.Statement,
  alternate: Option(ast.Statement),
  branch: fn(Emitter, ast.Statement) -> Result(Emitter, EmitError),
  none: fn(Emitter) -> Emitter,
) -> Result(Emitter, EmitError) {
  let #(else_label, e) = fresh_label(e)
  let #(end_label, e) = fresh_label(e)
  use e <- result.try(emit_test(e, condition, jump_when: False, to: else_label))
  use e <- result.try(branch(e, block_wrap_fn_decl(consequent)))
  let e = emit_ir(e, IrJump(end_label))
  let e = emit_ir(e, IrLabel(else_label))
  use e <- result.try(case alternate {
    Some(alt) -> branch(e, block_wrap_fn_decl(alt))
    None -> Ok(none(e))
  })
  Ok(emit_ir(e, IrLabel(end_label)))
}

fn emit_try_catch(
  e: Emitter,
  block: List(ast.StmtWithLine),
  clause: ast.CatchClause,
  tail tail: Bool,
) -> Result(Emitter, EmitError) {
  let ast.CatchClause(param:, body:) = clause
  let #(catch_label, e) = fresh_label(e)
  let #(end_label, e) = fresh_label(e)

  let e = emit_ir(e, IrPushTry(catch_label, CatchOnly))
  let e = push_barrier(e, pop_try: 1, label_finally: None, drop: 0)
  use e <- result.try(emit_block(e, block, tail:))
  let e = pop_frame(e)
  let e = emit_op(e, opcode.PopTry)
  let e = emit_ir(e, IrJump(end_label))

  use e <- result.map(
    emit_catch_clause(e, catch_label, param, emit_block(_, body, tail:)),
  )
  emit_ir(e, IrLabel(end_label))
}

// catch without a binding has no scope; entering one would desync the cursor
fn emit_catch_clause(
  e: Emitter,
  catch_label: LabelId,
  param: Option(ast.Pattern),
  emit_body: fn(Emitter) -> Result(Emitter, EmitError),
) -> Result(Emitter, EmitError) {
  let e = emit_ir(e, IrLabel(catch_label))
  // what the try block got to doesn't count
  let e = case e.place.completion_var {
    Some(slot) -> emit_store_const(e, slot, mk_undefined())
    None -> e
  }
  case param {
    Some(pattern) -> {
      let Function(catch_params:, ..) = e.function
      let params =
        list.fold(ast.pattern_bound_names(pattern), catch_params, fn(all, name) {
          list.key_set(all, name, var_past_catch(e, name))
        })
      use e <- in_child_scope(e, in_block: e.place.in_block)
      use e <- result.try(emit_destructuring_bind(e, pattern, ParamBinding))
      let function = Function(..e.function, catch_params: params)
      use e <- result.map(emit_body(Emitter(..e, function:)))
      Emitter(..e, function: Function(..e.function, catch_params:))
    }
    None -> emit_body(emit_op(e, opcode.Pop))
  }
}

fn emit_stmts_tail(
  e: Emitter,
  stmts: List(ast.StmtWithLine),
) -> Result(Emitter, EmitError) {
  // §14 completion value comes from the last value-producing statement
  let #(vacuous_rev, before_rev) =
    list.reverse(stmts)
    |> list.split_while(fn(s) { has_empty_completion(s.statement) })
  case vacuous_rev {
    [] -> emit_stmts_tail_value(e, stmts)
    _ -> {
      use e <- result.try(emit_stmts_tail_value(e, list.reverse(before_rev)))
      list.try_fold(list.reverse(vacuous_rev), e, fn(e, s) {
        emit_stmt(set_line(e, s.line), s.statement)
      })
    }
  }
}

fn has_empty_completion(stmt: ast.Statement) -> Bool {
  case stmt {
    ast.VariableDeclaration(..)
    | ast.FunctionDeclaration(..)
    | ast.ClassDeclaration(..)
    | ast.EmptyStatement
    | ast.DebuggerStatement -> True
    ast.BlockStatement(body) ->
      list.all(body, fn(s) { has_empty_completion(s.statement) })
    ast.LabeledStatement(body:, ..) -> has_empty_completion(body)
    _ -> False
  }
}

fn emit_stmts_tail_value(
  e: Emitter,
  stmts: List(ast.StmtWithLine),
) -> Result(Emitter, EmitError) {
  case stmts {
    [] -> Ok(push_const(e, mk_undefined()))
    [only] -> emit_stmt_tail(set_line(e, only.line), only.statement)
    [first, ..rest] -> {
      use e <- result.try(emit_stmt(set_line(e, first.line), first.statement))
      emit_stmts_tail_value(e, rest)
    }
  }
}

fn collect_hoisted_funcs(
  e: Emitter,
  stmts: List(ast.StmtWithLine),
) -> Result(#(List(#(String, opcode.Op)), Emitter), EmitError) {
  use #(funcs_rev, e) <- result.map(
    list.try_fold(stmts, #([], e), fn(acc, located) {
      let #(funcs, e) = acc
      case ast_util.peel_labels(located.statement) {
        ast.FunctionDeclaration(
          Some(ast.NamedBinding(name, _)),
          params,
          body,
          is_generator,
          is_async,
        ) -> {
          use #(make, e) <- result.map(closure_of(
            e,
            Some(name),
            params,
            body,
            shape: FnDecl(is_generator:, is_async:),
          ))
          #([#(name, make), ..funcs], e)
        }
        _ -> Ok(#(funcs, e))
      }
    }),
  )
  #(list.reverse(funcs_rev), e)
}

// each hoisted function with the op that makes its closure
fn emit_hoisted_funcs(
  e: Emitter,
  hoisted_funcs: List(#(String, opcode.Op)),
) -> Emitter {
  list.fold(hoisted_funcs, e, fn(e, hf) {
    let #(name, make) = hf
    e |> emit_op(make) |> emit_var_init(name)
  })
}

// §10.2.11 28.f.i.2: a body var shadowing a param or arguments copies it
fn emit_body_param_copies(
  e: Emitter,
  fn_scope: scope.Scope,
  parameter_bindings: List(String),
  stmts: List(ast.StmtWithLine),
) -> Emitter {
  let body = e.place.scope
  // defensive: cursor fallback left us at the fn scope
  use <- bool.guard(body.id == fn_scope.id, e)
  let function_names = ast_util.top_level_function_names(stmts)
  use e, scope.Declaration(name:, binding: b, ..) <- list.fold(body.declares, e)
  let bname = name_id.text(name)
  let copies =
    b.kind == VarBinding
    && list.contains(parameter_bindings, bname)
    && !list.contains(function_names, bname)
  use <- bool.guard(!copies, e)
  case scope.lookup(fn_scope, bname) {
    scope.Plain(scope.Local(..) as source) -> {
      let e = track_arguments_ref(e, bname)
      emit_target_get(e, source) |> emit_slot_put(scope.binding_ref(b))
    }
    scope.Plain(scope.Global(_)) | scope.WithChain(..) -> e
  }
}

type FunctionShape {
  FnDecl(is_generator: Bool, is_async: Bool)
  // self name only when syntactically named
  FnExpr(self_name: Option(String), is_generator: Bool, is_async: Bool)
  Arrow(is_async: Bool)
  Method(is_generator: Bool, is_async: Bool)
  ClassCtor(is_derived: Bool, field_init: FieldInitMode)
  ClassInitFn
}

type FnTraits {
  FnTraits(
    is_arrow: Bool,
    is_generator: Bool,
    is_async: Bool,
    is_constructor: Bool,
    self_name: Option(String),
  )
}

fn traits_of(shape: FunctionShape) -> FnTraits {
  let plain =
    FnTraits(
      is_arrow: False,
      is_generator: False,
      is_async: False,
      is_constructor: False,
      self_name: None,
    )
  case shape {
    FnDecl(is_generator:, is_async:) ->
      FnTraits(
        ..plain,
        is_generator:,
        is_async:,
        is_constructor: !is_generator && !is_async,
      )
    FnExpr(self_name:, is_generator:, is_async:) ->
      FnTraits(
        ..plain,
        is_generator:,
        is_async:,
        is_constructor: !is_generator && !is_async,
        self_name:,
      )
    Arrow(is_async:) -> FnTraits(..plain, is_arrow: True, is_async:)
    Method(is_generator:, is_async:) ->
      FnTraits(..plain, is_generator:, is_async:)
    ClassCtor(..) -> FnTraits(..plain, is_constructor: True)
    ClassInitFn -> plain
  }
}

type ParamLayout {
  ParamLayout(
    fixed: List(ast.Pattern),
    rest: Option(ast.Pattern),
    // some are no plain names: then each binds in its turn
    non_simple: Bool,
    // the names it declares plus the implicit arguments binding for non-arrows
    bindings: List(String),
    // §10.2.11 step 17: then arguments is that parameter, and not the object
    declares_arguments: Bool,
  )
}

fn param_layout(
  params: List(ast.Pattern),
  is_arrow is_arrow: Bool,
) -> ParamLayout {
  let #(fixed, rest) = ast_util.split_trailing_rest(params)
  let declared_names = list.flat_map(params, ast.pattern_bound_names)
  let bindings = case is_arrow {
    True -> declared_names
    False -> ["arguments", ..declared_names]
  }
  ParamLayout(
    fixed:,
    rest:,
    non_simple: !ast_util.all_names(params),
    bindings:,
    declares_arguments: list.contains(declared_names, "arguments"),
  )
}

// §15.1.5 length: params before the first default, rest excluded
fn expected_argument_count(fixed_params: List(ast.Pattern)) -> Int {
  fixed_params
  |> list.take_while(fn(p) {
    case p {
      ast.AssignmentPattern(..) -> False
      _ -> True
    }
  })
  |> list.length
}

// the op that makes a closure of the next function inside, which is compiled
// now unless the parser left it for its first call
fn closure_of(
  parent: Emitter,
  name: Option(String),
  params: List(ast.Pattern),
  body: List(ast.StmtWithLine),
  shape shape: FunctionShape,
) -> Result(#(opcode.Op, Emitter), EmitError) {
  let assert [fn_id, ..rest] = parent.made.child_fn_cursor
    as "emit: the analyzer saw fewer functions"
  let info = scope.function_info(parent.function.tree, fn_id)
  case info.waiting {
    None -> {
      use #(child, e) <- result.map(compile_function_now(
        parent,
        name,
        params,
        StmtsBody(body),
        shape:,
      ))
      let #(index, e) = add_child(e, child)
      #(opcode.MakeClosure(index), e)
    }
    Some(waiting) -> {
      let FnTraits(is_arrow:, is_generator:, is_async:, is_constructor:, ..) =
        traits_of(shape)
      let code_kind = waiting_code_kind(parent, shape)
      let closure = lazy_closure(parent, info, waiting, name, params, shape)
      let stub =
        Stub(
          env_size: list.length(closure.slots) + 1,
          // its body may be gone, so its scope answers for its directive
          is_strict: parent.function.strict
            || ast_util.has_use_strict_directive(body)
            || info.is_strict,
          is_arrow:,
          is_generator:,
          is_async:,
          is_constructor:,
          code_kind:,
        )
      // an arrow that captures arguments makes its function create them
      let takes_arguments =
        is_arrow
        && list.any(info.captures, fn(capture) {
          name_id.is_arguments(capture.name)
        })
      let e =
        Emitter(..parent, made: Made(..parent.made, child_fn_cursor: rest))
      let e = case takes_arguments {
        True -> arguments_in_arrow(e)
        False -> e
      }
      Ok(add_waiting(e, stub, closure))
    }
  }
}

fn waiting_code_kind(
  parent: Emitter,
  shape: FunctionShape,
) -> lexical.CodeKind {
  case shape {
    Arrow(..) -> parent.function.code_kind
    Method(..) -> lexical.MethodCode
    FnDecl(..) | FnExpr(..) | ClassCtor(..) | ClassInitFn ->
      lexical.FunctionCode
  }
}

type LazyClosure {
  // the parent's slots for what it captures, and its packed LazyFunction
  LazyClosure(slots: List(Int), record: BitArray)
}

// what a closure of a function is made from while the function waits for its
// first call
fn lazy_closure(
  parent: Emitter,
  info: scope.FunctionInfo,
  waiting: scope.Waiting,
  name: Option(String),
  params: List(ast.Pattern),
  shape: FunctionShape,
) -> LazyClosure {
  let layout = param_layout(params, traits_of(shape).is_arrow)
  let scope.Waiting(at:, free:, holders:) = waiting
  let parent_slots =
    list.map(info.captures, fn(capture) { capture.parent_slot })
    |> list.append(scope.lexical_capture_parent_slots(
      info,
      parent.function.info,
    ))
  let record =
    lazy.pack(LazyFunction(
      at:,
      parent_slots:,
      name:,
      arity: list.length(layout.fixed),
      length: expected_argument_count(layout.fixed),
      free: lazy.pack_free(free),
      holders:,
      lexical: {
        use ref <- lazy.pack_lexical
        case dict.has_key(info.lexical_captures, ref) {
          True -> Some(lexical.refs_get(info.lexical_boxed, ref))
          False -> None
        }
      },
      code_kind: waiting_code_kind(parent, shape),
    ))
  LazyClosure(slots: parent_slots, record:)
}

fn compile_function_now(
  parent: Emitter,
  name: Option(String),
  params: List(ast.Pattern),
  body: FnBody,
  shape shape: FunctionShape,
) -> Result(#(FunctionCode, Emitter), EmitError) {
  let FnTraits(is_arrow:, is_generator:, is_async:, is_constructor:, self_name:) =
    traits_of(shape)
  // exhausted cursor means analyzer walk-order desync, crash
  let assert [fn_id, ..rest] = parent.made.child_fn_cursor
  let parent =
    Emitter(..parent, made: Made(..parent.made, child_fn_cursor: rest))
  let stmts = case body {
    StmtsBody(stmts:) -> stmts
    FieldInitsBody(..) -> []
  }
  let body_has_using = ast_util.has_using_decl(stmts)

  let child_strict =
    parent.function.strict || ast_util.has_use_strict_directive(stmts)

  let code_kind = case shape {
    Arrow(..) -> parent.function.code_kind
    FnDecl(..) | FnExpr(..) -> lexical.FunctionCode
    Method(..) -> lexical.MethodCode
    ClassCtor(is_derived: True, ..) -> lexical.DerivedCtorCode
    ClassCtor(is_derived: False, ..) -> lexical.MethodCode
    ClassInitFn -> lexical.FieldInitCode
  }
  // only FieldInitAfterSuper is inherited by arrows; AtStart would re-run per call
  let field_init = case shape, parent.function.field_init {
    Arrow(..), FieldInitAfterSuper(ByCallIfAny) -> parent.function.field_init
    Arrow(..), FieldInitAfterSuper(..) -> FieldInitAfterSuper(ByCall)
    Arrow(..), FieldInitAtStart(..) | Arrow(..), NoFieldInit -> NoFieldInit
    ClassCtor(field_init:, ..), _ -> field_init
    FnDecl(..), _ | FnExpr(..), _ | Method(..), _ | ClassInitFn, _ ->
      NoFieldInit
  }

  let info = scope.function_info(parent.function.tree, fn_id)
  let e =
    new_emitter(Function(
      tree: parent.function.tree,
      info:,
      fn_scope: fn_id,
      nested_captures: nested_captures(
        info,
        has_name_table: info.eval_in_subtree,
      ),
      strict: child_strict,
      is_async:,
      is_generator:,
      is_arrow:,
      code_kind:,
      field_init:,
      deletable_global_vars: False,
      in_implicit_derived_ctor: parent.function.in_implicit_derived_ctor,
      no_eval_vars: [],
      catch_params: [],
      private_env: parent.function.private_env,
    ))
  let e = enter_root_scope(Emitter(..e, next_label: parent.next_label))

  // §10.2.2 step 6.b, before the parameters' defaults
  use e <- result.try(case field_init {
    FieldInitAtStart(how:) -> emit_field_inits(e, how)
    NoFieldInit | FieldInitAfterSuper(..) -> Ok(e)
  })

  let layout = param_layout(params, is_arrow)

  // arguments setup is spliced in here later, once we know it is referenced
  let pre_args_code = e.code
  let e = Emitter(..e, code: [])

  let e = case self_name {
    Some(fname) -> emit_self_name_binding(e, fname)
    None -> e
  }

  use e <- result.try(emit_parameter_bindings(e, layout))

  // §10.2.11 step 28: non-simple params get their own body var scope
  let #(body_save, e) = case layout.non_simple {
    False -> #(None, e)
    True -> {
      let #(save, e) = enter_scope(e, in_block: e.place.in_block)
      let e = emit_body_param_copies(e, save.scope, layout.bindings, stmts)
      #(Some(save), e)
    }
  }

  use #(hoisted_funcs, e) <- result.try(collect_hoisted_funcs(e, stmts))
  let e = emit_hoisted_funcs(e, hoisted_funcs)

  // generators suspend here before the body; async runs eagerly
  let e = case is_generator {
    True -> emit_op(e, opcode.InitialYield)
    False -> e
  }

  use e <- result.try(case body, body_has_using {
    FieldInitsBody(inits:), _ -> list.try_fold(inits, e, emit_field_init)
    StmtsBody(..), False -> emit_stmts(e, stmts)
    StmtsBody(..), True -> {
      // directives stay outside the dispose try
      let #(directives, rest) = ast_util.split_directives(stmts)
      use e <- result.try(emit_stmts(e, directives))
      let #(slots, items, e) = build_using_slots(e, rest)
      let e = emit_using_prelude(e, slots)
      use e <- emit_using_try_wrap(e, slots)
      emit_using_body(e, items)
    }
  })

  let e = case body_save {
    Some(save) -> leave_scope(e, save)
    None -> e
  }

  let e = push_const(e, mk_undefined())
  let e = emit_op(e, opcode.Return)
  let e = splice_arguments_setup(e, layout, pre_args_code)
  let #(is_class_constructor, is_derived_constructor) = case shape {
    ClassCtor(is_derived:, ..) -> #(True, is_derived)
    _ -> #(False, False)
  }
  let child =
    FunctionCode(
      ..finish(e),
      name:,
      arity: list.length(layout.fixed),
      length: expected_argument_count(layout.fixed),
      is_derived_constructor:,
      is_constructor:,
      is_class_constructor:,
    )
  Ok(#(child, parent))
}

// §13.2.5.5 a function expression's name, which has a slot when the function
// uses it and nothing at its top shadows it
fn emit_self_name_binding(e: Emitter, fname: String) -> Emitter {
  case scope.find(e.place.scope, fname) {
    Some(scope.Binding(kind: FnNameBinding, ..)) ->
      emit_lexical_get(e, lexical.ActiveFuncRef) |> emit_var_init(fname)
    Some(_) | None -> e
  }
}

// non-simple lists bind args to <paramN> shims, then real names init in order
fn emit_parameter_bindings(
  e: Emitter,
  layout: ParamLayout,
) -> Result(Emitter, EmitError) {
  let e =
    Emitter(
      ..e,
      function: Function(..e.function, no_eval_vars: layout.bindings),
    )
  let shim_params = case layout.non_simple {
    False -> []
    True ->
      list.index_map(layout.fixed, fn(param, idx) {
        #(scope.param_shim(idx), param)
      })
  }
  use e <- result.try(
    list.try_fold(shim_params, e, fn(e, pair) {
      let #(shim, pattern) = pair
      case is_in_place(e, pattern), pattern {
        True, ast.AssignmentPattern(ast.IdentifierPattern(name:, ..), value) ->
          emit_default_in_place(e, name, value)
        True, _ -> Ok(e)
        False, _ ->
          emit_var_get(e, shim) |> emit_destructuring_bind(pattern, LetBinding)
      }
    }),
  )
  use e <- result.map(case layout.rest {
    None -> Ok(e)
    Some(rest_target) -> {
      let e = emit_op(e, opcode.CreateRestArray(list.length(layout.fixed)))
      let rest_kind = case layout.non_simple {
        True -> LetBinding
        False -> ParamBinding
      }
      emit_destructuring_bind(e, rest_target, rest_kind)
    }
  })
  Emitter(..e, function: Function(..e.function, no_eval_vars: []))
}

// whether the call fills in the parameter's name itself
fn is_in_place(e: Emitter, param: ast.Pattern) -> Bool {
  case ast_util.param_name(param) {
    Some(name) ->
      case scope.find(e.place.scope, name) {
        Some(scope.Binding(kind: ParamBinding, ..)) -> True
        Some(_) | None -> False
      }
    None -> False
  }
}

fn emit_default_in_place(
  e: Emitter,
  name: String,
  value: ast.Expression,
) -> Result(Emitter, EmitError) {
  let #(given, e) = fresh_label(e)
  let e =
    emit_var_get(e, name)
    |> push_const(mk_undefined())
    |> emit_ir(IrBinOp(binop.StrictEq))
    |> emit_ir(IrJumpIfFalse(given))
  use e <- result.map(emit_named_expr(e, value, name))
  emit_var_put(e, name) |> emit_ir(IrLabel(given))
}

// after the body, once arguments references are known
fn splice_arguments_setup(
  e: Emitter,
  layout: ParamLayout,
  pre_args_code: List(IrOp),
) -> Emitter {
  let uses_args =
    !e.function.is_arrow
    && !layout.declares_arguments
    && e.made.references_arguments
  let put_args = case scope.lookup(e.place.scope, "arguments") {
    scope.Plain(scope.Local(slot:, boxed: True, ..)) ->
      IrFinal(opcode.PutBoxed(slot))
    scope.Plain(scope.Local(slot:, boxed: False, ..)) ->
      IrFinal(opcode.PutLocal(slot))
    scope.Plain(scope.Global(_)) | scope.WithChain(..) ->
      IrFinal(opcode.PutGlobal(key.named("arguments")))
  }
  let simple_params = !layout.non_simple && layout.rest == None
  let forward =
    uses_args && !e.made.arguments_escape && !e.function.info.eval_in_subtree
  // an ApplyArguments site sets references_arguments, so without it there is none
  let code = case e.made.references_arguments {
    True -> rewrite_apply_arguments(e.code, forward:, simple_params:)
    False -> e.code
  }
  let args_setup_rev = case uses_args && !forward {
    True -> [put_args, IrFinal(opcode.CreateArguments(simple_params:))]
    False -> []
  }
  // the arguments object names the function
  let e = case uses_args {
    True -> reads_lexical(e, lexical.ActiveFuncRef)
    False -> e
  }
  Emitter(..e, code: list.flatten([code, args_setup_rev, pre_args_code]))
}

/// runs an expression that nothing asks the value of, and leaves nothing behind
fn emit_effect(e: Emitter, expr: ast.Expression) -> Result(Emitter, EmitError) {
  case expr {
    // x++ needs no old value kept then
    ast.UpdateExpression(span, op, False, arg) ->
      ast.UpdateExpression(span, op, prefix: True, argument: arg)
      |> emit_expr(e, _)
      |> result.map(emit_op(_, opcode.Pop))
    ast.SequenceExpression(_, exprs) -> list.try_fold(exprs, e, emit_effect)
    ast.AssignmentExpression(_, ast.Assign, target, right) ->
      case ast_util.unwrap_parens(target) {
        ast.ArrayExpression(_, elements) -> {
          use #(fresh, e) <- result.try(emit_unpacked(e, right))
          emit_array_assign(e, elements, fresh:)
        }
        ast.ObjectExpression(..) as pattern -> {
          use e <- result.try(emit_expr(e, right))
          emit_destructuring_assign(e, pattern)
        }
        _ -> result.map(emit_expr(e, expr), emit_op(_, opcode.Pop))
      }
    _ -> result.map(emit_expr(e, expr), emit_op(_, opcode.Pop))
  }
}

/// A value that an array pattern takes apart. True when it is an array literal,
/// which nothing else can reach: then the array needs no making, as the ops for
/// making it and taking it apart are run as one (see unpacked_literal in
/// arc_interp_thread_ffi)
fn emit_unpacked(
  e: Emitter,
  source: ast.Expression,
) -> Result(#(Bool, Emitter), EmitError) {
  let elements = case source {
    ast.ArrayExpression(_, elements) -> elements
    ast.ConstantArray(_, values) -> const_fold.literals(values)
    _ -> []
  }
  let as_one =
    elements != []
    && list.length(elements) <= max_unpacked_literal
    && !list.contains(elements, None)
    && !ast_util.has_spread_element(elements)
  use <- bool.lazy_guard(!as_one, fn() {
    result.map(emit_expr(e, source), fn(e) { #(False, e) })
  })
  use #(count, _, e) <- result.map(emit_elements(e, elements))
  #(True, emit_op(e, opcode.ArrayFrom(count)))
}

const max_unpacked_literal = 16

fn emit_stmts(
  e: Emitter,
  stmts: List(ast.StmtWithLine),
) -> Result(Emitter, EmitError) {
  list.try_fold(stmts, e, fn(e, located) {
    emit_stmt(set_line(e, located.line), located.statement)
  })
}

fn emit_stmt(e: Emitter, stmt: ast.Statement) -> Result(Emitter, EmitError) {
  // completion mode: loops/if/switch reset V to undefined on entry
  let e = case e.place.completion_var {
    Some(v) ->
      case stmt {
        ast.WhileStatement(..)
        | ast.DoWhileStatement(..)
        | ast.ForStatement(..)
        | ast.ForInStatement(..)
        | ast.ForOfStatement(..)
        | ast.IfStatement(..)
        | ast.SwitchStatement(..)
        | ast.TryStatement(..)
        | ast.WithStatement(..) -> {
          emit_store_const(e, v, mk_undefined())
        }
        _ -> e
      }
    None -> e
  }
  case stmt {
    ast.EmptyStatement | ast.DebuggerStatement -> Ok(e)

    ast.ExpressionStatement(expression: expr, ..) ->
      case e.place.completion_var {
        Some(v) -> result.map(emit_expr(e, expr), emit_scratch_put(_, v))
        None -> emit_effect(e, expr)
      }

    ast.BlockStatement(body) -> emit_block(e, body, tail: False)

    // using never reaches here, emit_using_body handles it
    ast.VariableDeclaration(kind, declarators) ->
      list.try_fold(declarators, e, fn(e, decl) {
        emit_variable_declarator(e, kind, decl)
      })

    ast.IfStatement(cond, cons, alt) ->
      emit_if(e, cond, cons, alt, emit_stmt, fn(e) { e })

    ast.WhileStatement(condition, body) ->
      emit_classic_loop(e, Some(condition), None, body, [])

    ast.DoWhileStatement(condition, body) -> {
      let #(loop_start, e) = fresh_label(e)
      let #(loop_cond, e) = fresh_label(e)
      let #(loop_end, e) = fresh_label(e)
      let e = push_loop(e, loop_end, loop_cond, NoIter)
      let e = emit_ir(e, IrLabel(loop_start))
      use e <- result.try(emit_stmt(e, body))
      let e = emit_ir(e, IrLabel(loop_cond))
      use e <- result.map(emit_test(
        e,
        condition,
        jump_when: True,
        to: loop_start,
      ))
      e |> emit_ir(IrLabel(loop_end)) |> pop_frame
    }

    ast.ForStatement(
      init: Some(ast.ForInitDeclaration(kind: ast.Using as kind, declarations:)),
      condition:,
      update:,
      body:,
    )
    | ast.ForStatement(
        init: Some(ast.ForInitDeclaration(
          kind: ast.AwaitUsing as kind,
          declarations:,
        )),
        condition:,
        update:,
        body:,
      ) ->
      emit_for_using_classic(e, kind, declarations, condition, update, body)

    ast.ForStatement(init, condition, update, body) -> {
      let #(save, e) =
        enter_for_scope(e, ast_util.for_classic_init_is_lex(init))
      use #(per_iter, e) <- result.try(case init {
        Some(ast.ForInitExpression(expr)) -> {
          use e <- result.map(emit_expr(e, expr))
          #([], emit_op(e, opcode.Pop))
        }
        Some(ast.ForInitDeclaration(kind:, declarations:)) -> {
          let functions_before = e.made.child_fn_cursor
          use e <- result.map(emit_stmt(
            e,
            ast.VariableDeclaration(kind:, declarations:),
          ))
          let names = ast_util.for_let_names(kind, declarations)
          // §14.7.4.3 step 2: the first round has its own copy too, which only
          // a function made in the head can tell
          let e = case e.made.child_fn_cursor == functions_before {
            True -> e
            False -> list.fold(names, e, emit_var_rebox)
          }
          #(names, e)
        }
        Some(ast.ForInitPattern(_)) | None -> Ok(#([], e))
      })
      use e <- result.map(emit_classic_loop(
        e,
        condition,
        update,
        body,
        per_iter,
      ))
      leave_for_scope(e, save)
    }

    ast.ReturnStatement(arg) -> {
      use e <- result.try(case arg {
        Some(expr) -> {
          use e <- result.map(emit_expr(e, expr))
          case e.function.is_async && e.function.is_generator {
            True -> emit_op(e, opcode.Await)
            False -> e
          }
        }
        None -> Ok(push_const(e, mk_undefined()))
      })
      let e =
        list.fold(e.place.frame_stack, e, fn(e, frame) {
          emit_cross_frame(e, frame, value_on_top: True)
        })
      Ok(emit_op(e, opcode.Return))
    }

    ast.ThrowStatement(arg) -> {
      use e <- result.map(emit_expr(e, arg))
      emit_op(e, opcode.Throw)
    }

    ast.TryStatement(block, handler) -> emit_try(e, block, handler)

    ast.SwitchStatement(discriminant, cases) ->
      emit_switch(e, discriminant, cases)

    ast.BreakStatement(name) -> emit_goto_loop(e, name, is_continue: False)

    ast.ContinueStatement(name) -> emit_goto_loop(e, name, is_continue: True)

    ast.LabeledStatement(label, body) -> {
      case body {
        ast.WhileStatement(..)
        | ast.DoWhileStatement(..)
        | ast.ForStatement(..)
        | ast.ForInStatement(..)
        | ast.ForOfStatement(..) -> {
          let e =
            Emitter(..e, place: Place(..e.place, pending_label: Some(label)))
          emit_stmt(e, body)
        }
        _ -> {
          let #(break_target, e) = fresh_label(e)
          let e = push_frame(e, LabeledBlockFrame(break_target:, label:))
          use e <- result.map(emit_stmt(e, body))
          let e = pop_frame(e)
          emit_ir(e, IrLabel(break_target))
        }
      }
    }

    ast.FunctionDeclaration(name, _, _, is_generator, is_async) -> {
      // closure was made at hoist time; only the §B.3.2.6 copy happens here
      case name {
        Some(ast.NamedBinding(name: fname, ..)) -> {
          let promote =
            e.place.in_block
            && !e.function.strict
            && !is_generator
            && !is_async
            && !is_annexb_blocked(e, fname)
          case promote {
            True -> Ok(emit_annexb_promote(e, fname))
            False -> Ok(e)
          }
        }
        None -> Ok(e)
      }
    }

    ast.ClassDeclaration(name, super_class, body) -> {
      case name {
        Some(ast.NamedBinding(name: n, ..)) -> {
          let e = declare_lex(e, n, is_const: False)
          use e <- result.map(compile_class(
            e,
            Some(n),
            Some(n),
            super_class,
            body,
          ))
          init_lex(e, n)
        }
        None -> Error(AnonymousClassDeclaration)
      }
    }

    ast.ForInStatement(left, right, body) -> emit_for_in(e, left, right, body)

    ast.ForOfStatement(left, right, body, is_await) ->
      case is_await {
        False -> emit_for_of(e, left, right, body)
        True -> emit_for_await_of(e, left, right, body)
      }

    ast.WithStatement(object, body) -> emit_with(e, object, body, tail: False)
  }
}

fn emit_variable_declarator(
  e: Emitter,
  kind: ast.VariableKind,
  decl: ast.VariableDeclarator,
) -> Result(Emitter, EmitError) {
  let is_lexical = ast_util.is_lexical(kind)
  case decl {
    ast.VariableDeclarator(ast.IdentifierPattern(name, ..), init) -> {
      let e = case kind {
        ast.Let -> declare_lex(e, name, is_const: False)
        ast.Const | ast.Using | ast.AwaitUsing ->
          declare_lex(e, name, is_const: True)
        ast.Var -> e
      }
      case init, is_lexical {
        Some(init_expr), _ -> {
          use e <- result.map(emit_named_expr(e, init_expr, name))
          case is_lexical {
            False -> emit_var_put(e, name)
            True -> init_lex(e, name)
          }
        }
        // let x; initializes to undefined (§14.3.1.2), else tdz forever
        None, True -> Ok(init_lex(push_const(e, mk_undefined()), name))
        None, False -> Ok(e)
      }
    }
    ast.VariableDeclarator(ast.ArrayPattern(elements), Some(init_expr)) -> {
      use #(fresh, e) <- result.try(emit_unpacked(e, init_expr))
      emit_array_bind(e, elements, ast_util.binding_kind_of(kind), fresh:)
    }
    ast.VariableDeclarator(pattern, init) -> {
      use e <- result.try(case init {
        Some(init_expr) -> emit_expr(e, init_expr)
        None -> Ok(push_const(e, mk_undefined()))
      })
      emit_destructuring_bind(e, pattern, ast_util.binding_kind_of(kind))
    }
  }
}

fn emit_try(
  e: Emitter,
  block: List(ast.StmtWithLine),
  handler: ast.TryTail,
) -> Result(Emitter, EmitError) {
  case handler {
    ast.TryCatch(clause) -> emit_try_catch(e, block, clause, tail: False)

    ast.TryFinally(finally_body) -> {
      let #(throw_label, e) = fresh_label(e)
      let #(fin_label, e) = fresh_label(e)
      let #(end_label, e) = fresh_label(e)

      let e = emit_ir(e, IrPushTry(throw_label, Finally(fin_label)))
      let e =
        push_barrier(e, pop_try: 1, label_finally: Some(fin_label), drop: 0)
      use e <- result.try(emit_block(e, block, tail: False))
      let e = pop_frame(e)
      let e = emit_op(e, opcode.PopTry)
      let e = emit_gosub_normal(e, fin_label)
      let e = emit_ir(e, IrJump(end_label))

      use e <- result.map(
        emit_finally_subroutine(e, throw_label, fin_label, emit_block(
          _,
          finally_body,
          tail: False,
        )),
      )
      emit_ir(e, IrLabel(end_label))
    }

    // two PushTry up front so catch-param destructuring throws also reach finally
    ast.TryCatchFinally(ast.CatchClause(param, catch_body), finally_body) -> {
      use e, catch_label, fin_label <- emit_try_catch_finally(
        e,
        emit_block(_, block, tail: False),
        emit_block(_, finally_body, tail: False),
      )
      use e <- emit_catch_clause(e, catch_label, param)
      let e =
        push_barrier(e, pop_try: 1, label_finally: Some(fin_label), drop: 0)
      use e <- result.map(emit_block(e, catch_body, tail: False))
      pop_frame(e)
    }
  }
}

// §14.11 with: head object stored in the analyzer's holder slot
fn emit_with(
  e: Emitter,
  object: ast.Expression,
  body: ast.Statement,
  tail tail: Bool,
) -> Result(Emitter, EmitError) {
  use e <- result.try(emit_expr(e, object))
  let e = emit_op(e, opcode.ToObject)
  let #(save, e) = enter_scope(e, in_block: e.place.in_block)
  // non-With kind here means cursor desync, crash
  let with_scope = e.place.scope
  let assert scope.With(holder: synth) = with_scope.kind
    as "emit_with: emitter cursor is not on the analyzer's With scope"
  let assert Some(holder) = scope.find(with_scope, synth)
    as "emit_with: With scope is missing its holder binding"
  let e = Emitter(..e, initialized: set.insert(e.initialized, holder.slot))
  let e = emit_slot_put(e, scope.binding_ref(holder))
  use e <- result.map(case tail {
    True -> emit_stmt_tail(e, body)
    False -> emit_stmt(e, body)
  })
  leave_scope(e, save)
}

// one short-circuit exit per stack shape: [base] or [f, receiver]
type ChainExits {
  ChainExits(end: LabelId, nullish_callee_pair: LabelId)
}

// §13.3.9.1 the whole chain yields undefined at the first nullish link
fn emit_chain_root(
  e: Emitter,
  expr: ast.Expression,
) -> Result(Emitter, EmitError) {
  let #(nullish_callee_pair, e) = fresh_label(e)
  let #(end_label, e) = fresh_label(e)
  let exits = ChainExits(end: end_label, nullish_callee_pair:)
  use e <- result.map(emit_chain(e, expr, exits))
  let e = emit_ir(e, IrJump(end_label))
  // [f, receiver] -> [undefined]
  let e = emit_ir(e, IrLabel(nullish_callee_pair))
  let e = emit_op(e, opcode.Pop)
  let e = emit_op(e, opcode.Pop)
  let e = push_const(e, mk_undefined())
  emit_ir(e, IrLabel(end_label))
}

fn emit_chain(
  e: Emitter,
  expr: ast.Expression,
  exits: ChainExits,
) -> Result(Emitter, EmitError) {
  use <- bool.lazy_guard(!ast_util.chain_has_optional(expr), fn() {
    emit_expr(e, expr)
  })
  case expr {
    ast.MemberExpression(_, obj, ast.Dot(name:, ..))
    | ast.OptionalMemberExpression(_, obj, ast.Dot(name:, ..)) -> {
      use e <- result.map(emit_chain_object(e, expr, obj, exits))
      emit_get_field(e, name)
    }
    ast.MemberExpression(_, obj, ast.Bracket(prop))
    | ast.OptionalMemberExpression(_, obj, ast.Bracket(prop)) -> {
      use e <- result.try(emit_chain_object(e, expr, obj, exits))
      emit_get_bracket(e, prop)
    }
    // non-optional call after an optional link, e.g. a?.b.m(x)
    ast.CallExpression(_, callee, args) -> {
      use #(form, e) <- result.try(emit_chain_callee(e, callee, exits))
      emit_call_args(e, args, form)
    }
    // f?.(x): also check the function value
    ast.OptionalCallExpression(_, callee, args) -> {
      use #(form, e) <- result.try(emit_chain_callee(e, callee, exits))
      let e = case form {
        MethodCall ->
          e
          |> emit_op(opcode.Dup)
          |> emit_ir(IrJumpIfNullish(exits.nullish_callee_pair))
        PlainCall | Construct | NewCall ->
          emit_ir(e, opcode.IrJumpUndefinedIfNullish(exits.end))
      }
      emit_call_args(e, args, form)
    }
    // unreachable: ?. followed by a template is an early error
    other -> emit_expr(e, other)
  }
}

fn emit_chain_object(
  e: Emitter,
  link: ast.Expression,
  obj: ast.Expression,
  exits: ChainExits,
) -> Result(Emitter, EmitError) {
  use e <- result.map(emit_chain(e, obj, exits))
  case link {
    ast.OptionalMemberExpression(..) ->
      emit_ir(e, opcode.IrJumpUndefinedIfNullish(exits.end))
    _ -> e
  }
}

// MethodCall when the stack is [f, receiver], PlainCall when [f]
fn emit_chain_callee(
  e: Emitter,
  callee: ast.Expression,
  exits: ChainExits,
) -> Result(#(CallForm, Emitter), EmitError) {
  case callee {
    ast.MemberExpression(_, ast.SuperExpression(_), property) -> {
      use e <- result.map(emit_super_method_ref(e, property))
      #(MethodCall, e)
    }
    ast.MemberExpression(_, obj, ast.Dot(name:, ..))
    | ast.OptionalMemberExpression(_, obj, ast.Dot(name:, ..)) -> {
      use e <- result.map(emit_chain_object(e, callee, obj, exits))
      #(MethodCall, emit_get_field_keep(e, name))
    }
    ast.MemberExpression(_, obj, ast.Bracket(key))
    | ast.OptionalMemberExpression(_, obj, ast.Bracket(key)) -> {
      use e <- result.try(emit_chain_object(e, callee, obj, exits))
      use e <- result.map(emit_get_bracket_keep(e, key))
      #(MethodCall, e)
    }
    ast.ParenthesizedExpression(..) -> emit_callee_in_parens(e, callee)
    other -> {
      use e <- result.map(emit_chain(e, other, exits))
      #(PlainCall, e)
    }
  }
}

// [obj] -> [value] for obj[key]
fn emit_get_bracket(
  e: Emitter,
  key: ast.Expression,
) -> Result(Emitter, EmitError) {
  case field_name(key) {
    Some(name) -> Ok(emit_get_field(e, name))
    None -> {
      use e <- result.map(emit_expr(e, key))
      emit_op(e, opcode.GetElem)
    }
  }
}

// [obj] -> [method, obj] for obj[key]()
fn emit_get_bracket_keep(
  e: Emitter,
  key: ast.Expression,
) -> Result(Emitter, EmitError) {
  case field_name(key) {
    Some(name) -> Ok(emit_get_field_keep(e, name))
    None -> {
      use e <- result.map(emit_expr(e, key))
      emit_get_elem_method(e)
    }
  }
}

// a['some-name'] is read like a.name, save for an index and for what stands for
// a private name after a dot
fn field_name(key: ast.Expression) -> Option(String) {
  case key {
    ast.StringLiteral(value:, ..) ->
      case <<value:utf8>> {
        <<first, _:bits>> if first != 0x23 && { first < 0x30 || first > 0x39 } ->
          Some(value)
        _ -> None
      }
    _ -> None
  }
}

// (a.b)() is a call on a, as a.b() is. In (a?.b)() the chain ends at the
// parenthesis, so the call runs even where a is nullish, on [undefined, undefined]
fn emit_callee_in_parens(
  e: Emitter,
  callee: ast.Expression,
) -> Result(#(CallForm, Emitter), EmitError) {
  case ast_util.unwrap_parens(callee) {
    ast.MemberExpression(..) as member
    | ast.OptionalMemberExpression(..) as member -> {
      let #(nullish_callee_pair, e) = fresh_label(e)
      let #(nullish, e) = fresh_label(e)
      let #(end_label, e) = fresh_label(e)
      let exits = ChainExits(end: nullish, nullish_callee_pair:)
      use #(form, e) <- result.map(emit_chain_callee(e, member, exits))
      use <- bool.guard(!ast_util.chain_has_optional(member), #(form, e))
      let e = emit_ir(e, IrJump(end_label))
      let e = emit_ir(e, IrLabel(nullish_callee_pair))
      let e = emit_op(e, opcode.Pop)
      let e = emit_op(e, opcode.Pop)
      let e = push_const(e, mk_undefined())
      let e = emit_ir(e, IrLabel(nullish))
      let e = push_const(e, mk_undefined())
      #(form, emit_ir(e, IrLabel(end_label)))
    }
    other -> {
      use e <- result.map(emit_expr(e, other))
      #(PlainCall, e)
    }
  }
}

// [key, obj] -> GetElemKeep [method, key, obj] -> [method, obj]
fn emit_get_elem_method(e: Emitter) -> Emitter {
  e
  |> emit_op(opcode.GetElemKeep)
  |> emit_op(opcode.Swap)
  |> emit_op(opcode.Pop)
}

fn emit_expr(e: Emitter, expr: ast.Expression) -> Result(Emitter, EmitError) {
  case expr {
    ast.NumberLiteral(_, value) ->
      Ok(push_const(e, const_fold.number_const(value)))
    ast.BigIntLiteral(value: n, ..) -> Ok(push_const(e, mk_bigint(n)))
    ast.StringLiteral(_, value) -> Ok(push_text(e, value))
    ast.BooleanLiteral(_, value) -> Ok(push_const(e, mk_bool(value)))
    ast.NullLiteral(_) -> Ok(push_const(e, mk_null()))
    ast.UndefinedExpression(_) -> Ok(push_const(e, mk_undefined()))

    ast.Identifier(name: "undefined", ..) -> Ok(push_const(e, mk_undefined()))
    // bare #x outside "#x in obj" is an early error (§13.10.1)
    ast.Identifier(name: "#" <> rest, ..) ->
      Error(EarlySyntaxError("Unexpected private name #" <> rest))
    ast.Identifier(name:, ..) -> Ok(emit_var_get(e, name))

    // #x in obj: lhs is a name, emit rhs then PrivateInDyn
    ast.BinaryExpression(
      _,
      ast.In,
      ast.Identifier(name: "#" <> rest, ..),
      right,
    ) -> {
      use e <- result.map(emit_expr(e, right))
      e
      |> emit_var_get("#" <> rest)
      |> emit_op(opcode.PrivateInDyn)
    }
    ast.BinaryExpression(_, op, left, right) -> {
      use e <- result.try(emit_expr(e, left))
      use e <- result.map(emit_expr(e, right))
      emit_binary(e, op)
    }

    ast.LogicalExpression(_, op, left, right) -> {
      let #(end_label, e) = fresh_label(e)
      use e <- result.try(emit_expr(e, left))
      let e = emit_short_circuit_test(e, op, end_label)
      use e <- result.map(emit_expr(e, right))
      emit_ir(e, IrLabel(end_label))
    }

    // typeof (x) === typeof x, so unwrap parens
    ast.UnaryExpression(_, ast.TypeOf, arg) ->
      case ast_util.unwrap_parens(arg) {
        ast.Identifier(name:, ..) -> {
          Ok(emit_var_typeof(e, name))
        }
        _ -> {
          use e <- result.map(emit_expr(e, arg))
          emit_op(e, opcode.TypeOf)
        }
      }

    ast.UnaryExpression(_, ast.Delete, arg) -> emit_delete(e, arg)

    ast.UnaryExpression(_, op, arg) -> {
      use kind <- result.try(
        const_fold.translate_unaryop(op)
        |> option.to_result(NonGenericUnaryOperator),
      )
      case const_fold.fold_unary(op, arg) {
        Some(value) -> Ok(push_const(e, value))
        None -> {
          use e <- result.map(emit_expr(e, arg))
          emit_op(e, opcode.UnaryOp(kind))
        }
      }
    }

    ast.UpdateExpression(_, op, prefix, argument) ->
      emit_update(e, op, prefix:, argument: ast_util.unwrap_parens(argument))

    ast.AssignmentExpression(_, op, target, right) ->
      emit_assignment(e, op, target, right)

    ast.CallExpression(_, callee, args) -> emit_call(e, expr, callee, args)

    ast.ConditionalExpression(_, condition, consequent, alternate) -> {
      let #(else_label, e) = fresh_label(e)
      let #(end_label, e) = fresh_label(e)
      use e <- result.try(emit_test(
        e,
        condition,
        jump_when: False,
        to: else_label,
      ))
      use e <- result.try(emit_expr(e, consequent))
      let e = emit_ir(e, IrJump(end_label))
      let e = emit_ir(e, IrLabel(else_label))
      use e <- result.map(emit_expr(e, alternate))
      emit_ir(e, IrLabel(end_label))
    }

    ast.SequenceExpression(_, exprs) -> emit_sequence(e, exprs)

    ast.ObjectExpression(_, properties) ->
      case properties {
        // the object is made with its prototype
        [
          ast.InitProperty(
            key: ast.IdentifierName(name: "__proto__", ..),
            value:,
            shorthand: False,
          ),
          ..rest
        ]
        | [
            ast.InitProperty(
              key: ast.StringName(value: "__proto__", ..),
              value:,
              shorthand: False,
            ),
            ..rest
          ] -> {
          use e <- result.try(emit_expr(e, value))
          use e <- emit_object_literal(e, rest)
          e |> emit_op(opcode.Swap) |> emit_op(opcode.SetProto)
        }
        _ -> emit_object_literal(e, properties, fn(e) { e })
      }

    ast.MemberExpression(_, object, property) ->
      emit_member(e, expr, object, property)

    ast.OptionalMemberExpression(..) | ast.OptionalCallExpression(..) ->
      emit_chain_root(e, expr)

    ast.ConstantArray(_, values) -> Ok(emit_constant_array(e, values))

    ast.ArrayExpression(_, elements) ->
      // one that was packed
      case list.try_map(elements, constant_element) {
        Ok([_, ..] as values) -> Ok(emit_constant_array(e, values))
        Ok([]) | Error(Nil) -> {
          use #(count, holes, e) <- result.map(emit_elements(e, elements))
          emit_op(e, case ast_util.has_spread_element(elements), holes {
            False, [] -> opcode.ArrayFrom(count)
            True, [] -> opcode.ArrayFromItems(count)
            _, _ -> opcode.ArrayFromWithHoles(count:, holes:)
          })
        }
      }

    ast.FunctionExpression(_, name, params, body, is_generator, is_async) ->
      emit_function_closure(
        e,
        ast.binding_name(name),
        params,
        body,
        is_generator,
        is_async,
        bind_self: True,
      )

    ast.ArrowFunctionExpression(_, params, body, is_async) ->
      emit_arrow_closure(e, None, params, body, is_async)

    ast.ThisExpression(_) -> Ok(emit_this_get(e))

    ast.MetaProperty(_, ast.NewTarget) ->
      Ok(emit_lexical_get(e, lexical.NewTargetRef))

    ast.MetaProperty(_, ast.ImportMeta) ->
      Ok(emit_var_get(e, summary.import_meta))

    // spread form keeps [args, new_target, ctor], so dup the ctor
    ast.NewExpression(_, callee, args) -> {
      use e <- result.try(emit_expr(e, callee))
      case ast_util.has_spread_arg(args) {
        False -> emit_call_args(e, args, NewCall)
        True -> emit_call_args(emit_op(e, opcode.Dup), args, Construct)
      }
    }

    ast.TemplateLiteral(_, parts) -> emit_template_literal(e, parts)

    ast.ClassExpression(_, name, super_class, body) -> {
      let name = ast.binding_name(name)
      compile_class(e, name, name, super_class, body)
    }

    ast.YieldExpression(_, argument, is_delegate) -> {
      use e <- result.map(case argument {
        Some(arg) -> emit_expr(e, arg)
        None -> Ok(push_const(e, mk_undefined()))
      })
      emit_yield(e, is_delegate:)
    }

    ast.AwaitExpression(_, argument) -> {
      use e <- result.map(emit_expr(e, argument))
      emit_op(e, opcode.Await)
    }

    ast.ParenthesizedExpression(_, inner) -> emit_expr(e, inner)

    ast.RegExpLiteral(_, pattern, flags) -> {
      let pattern = bytes.unshared(pattern)
      let flags = regex.ordered_flags(flags)
      Ok(emit_op(e, opcode.NewRegExp(pattern:, flags:)))
    }

    ast.ImportExpression(_, source, options, phase) -> {
      use e <- result.try(emit_expr(e, source))
      let with_options = fn(e, op) {
        use e <- result.map(case options {
          Some(opts) -> emit_expr(e, opts)
          None -> Ok(push_const(e, mk_undefined()))
        })
        emit_op(e, op)
      }
      case phase {
        ast.PhaseEvaluation -> with_options(e, opcode.DynamicImport)
        ast.PhaseDefer -> with_options(e, opcode.DynamicImportDefer)
        ast.PhaseSource -> Ok(emit_op(e, opcode.DynamicImportSource))
      }
    }

    // lowered to a call with the site's template object as first argument
    ast.TaggedTemplateExpression(tag:, parts:, span:) -> {
      let template =
        ast.IntrinsicTemplateObject(
          // no two tagged templates end at the same offset
          site: ast.span_end(span),
          quasis: ast.template_quasis(parts),
          span:,
        )
      // a tagged template is never a direct eval
      let tag = case tag {
        ast.Identifier(span: tag_span, name: "eval") ->
          ast.ParenthesizedExpression(span: tag_span, expression: tag)
        _ -> tag
      }
      emit_expr(
        e,
        ast.CallExpression(span:, callee: tag, arguments: [
          template,
          ..ast.template_expressions(parts)
        ]),
      )
    }
    ast.IntrinsicTemplateObject(site:, quasis:, span: _) -> {
      let quasis =
        list.map(quasis, fn(q) {
          opcode.TemplateQuasi(
            cooked: option.map(q.cooked, bytes.unshared),
            raw: bytes.unshared(q.raw),
          )
        })
      Ok(emit_op(e, opcode.GetTemplateObject(site, quasis)))
    }

    // named, not _ ->, so a new variant is a compile error here
    ast.SuperExpression(_) -> Error(BareSuperExpression)
    ast.SpreadElement(_, _) -> Error(BareSpreadElement)
  }
}

fn emit_delete(e: Emitter, arg: ast.Expression) -> Result(Emitter, EmitError) {
  case ast_util.unwrap_parens(arg) {
    // §13.5.1.2 delete super ref: evaluate for effects then throw
    ast.MemberExpression(_, ast.SuperExpression(_), property) -> {
      let e = emit_this_get(e) |> emit_op(opcode.Pop)
      use e <- result.map(case property {
        ast.Bracket(key) ->
          result.map(emit_expr(e, key), emit_op(_, opcode.Pop))
        ast.Dot(..) -> Ok(e)
      })
      emit_op(e, opcode.ThrowReferenceError("Unsupported reference to 'super'"))
    }
    ast.MemberExpression(_, obj, ast.Dot(name: prop, ..)) -> {
      use e <- result.map(emit_expr(e, obj))
      emit_ir(e, IrDeleteField(prop))
    }
    ast.MemberExpression(_, obj, ast.Bracket(key_expr)) -> {
      use e <- result.try(emit_expr(e, obj))
      use e <- result.map(emit_expr(e, key_expr))
      emit_op(e, opcode.DeleteElem)
    }
    ast.Identifier(name:, ..) -> Ok(emit_var_delete(e, name))
    _ -> {
      use e <- result.map(emit_expr(e, arg))
      let e = emit_op(e, opcode.Pop)
      push_const(e, mk_bool(True))
    }
  }
}

// annex b: a call as assignment target evaluates the call then throws
fn emit_call_then_reference_error(
  e: Emitter,
  call: ast.Expression,
  message: String,
) -> Result(Emitter, EmitError) {
  use e <- result.map(emit_expr(e, call))
  e
  |> emit_op(opcode.Pop)
  |> emit_op(opcode.ThrowReferenceError(message))
}

// argument arrives with parens already unwrapped
fn emit_update(
  e: Emitter,
  op: ast.UpdateOp,
  prefix prefix: Bool,
  argument argument: ast.Expression,
) -> Result(Emitter, EmitError) {
  let step = opcode.UnaryOp(const_fold.update_unaryop(op))
  case argument {
    ast.CallExpression(..) ->
      emit_call_then_reference_error(
        e,
        argument,
        "Invalid left-hand side expression in update operation",
      )
    ast.Identifier(name:, ..) if prefix -> {
      use e <- with_identifier_read_write(e, name)
      Ok(emit_op(e, step))
    }
    ast.Identifier(name:, ..) -> {
      let #(ref, e) = emit_var_ref_make(e, name)
      let e = emit_var_ref_get(e, ref)
      let e = emit_op(e, opcode.UnaryOp(opcode.ToNumeric))
      let e = emit_op(e, opcode.Dup)
      let e = emit_op(e, step)
      Ok(emit_var_ref_put(e, VarRef(..ref, read: True)))
    }
    ast.MemberExpression(..) -> {
      use #(put, e) <- result.map(emit_member_get_keep(
        e,
        classify_assign_target(argument),
      ))
      case prefix {
        True -> e |> emit_op(step) |> put
        False -> {
          // save old aside, write new, recover old as the value
          let #(old, e) = fresh_slot(e)
          e
          |> emit_op(opcode.UnaryOp(opcode.ToNumeric))
          |> emit_op(opcode.Dup)
          |> emit_scratch_put(old)
          |> emit_op(step)
          |> put
          |> emit_op(opcode.Pop)
          |> emit_scratch_get(old)
        }
      }
    }
    _ -> Error(InvalidUpdateTarget)
  }
}

fn emit_assignment(
  e: Emitter,
  op: ast.AssignmentOp,
  target: ast.Expression,
  right: ast.Expression,
) -> Result(Emitter, EmitError) {
  case op, target {
    _, ast.ParenthesizedExpression(..) ->
      case op, ast_util.unwrap_parens(target) {
        // (x) = fn must not infer the name, so plain emit_expr
        ast.Assign, ast.Identifier(name:, ..) ->
          with_identifier_write(e, name, emit_expr(_, right))
        _, inner -> emit_assignment(e, op, inner, right)
      }

    // throws before the rhs
    _, ast.CallExpression(..) ->
      emit_call_then_reference_error(
        e,
        target,
        "Invalid left-hand side in assignment",
      )

    // logical assignment must precede the compound branches
    ast.LogicalAndAssign, _ ->
      emit_logical_assign(e, ast.LogicalAnd, target, right)
    ast.LogicalOrAssign, _ ->
      emit_logical_assign(e, ast.LogicalOr, target, right)
    ast.NullishCoalesceAssign, _ ->
      emit_logical_assign(e, ast.NullishCoalescing, target, right)

    // named evaluation for anonymous fn/class rhs
    ast.Assign, ast.Identifier(name:, ..) -> {
      let inferred_name = case name == summary.default_export_local_name {
        True -> "default"
        False -> name
      }
      with_identifier_write(e, name, emit_named_expr(_, right, inferred_name))
    }

    _, ast.Identifier(name:, ..) ->
      case const_fold.compound_to_binop(op) {
        Some(bin_kind) -> {
          use e <- with_identifier_read_write(e, name)
          use e <- result.map(emit_expr(e, right))
          emit_ir(e, IrBinOp(bin_kind))
        }
        None -> Error(NonCompoundAssignOperator)
      }

    ast.Assign, ast.MemberExpression(_, ast.SuperExpression(_), property) -> {
      use e <- result.try(emit_super_ref(e, property))
      use e <- result.map(emit_expr(e, right))
      emit_op(e, opcode.PutSuperValue)
    }

    ast.Assign, ast.MemberExpression(_, obj, ast.Dot(name: prop, ..)) -> {
      use e <- result.try(emit_expr(e, obj))
      use e <- result.map(emit_expr(e, right))
      // [val, obj, ..] -> PutField -> [val]
      emit_put_field(e, prop)
    }

    ast.Assign, ast.MemberExpression(_, obj, ast.Bracket(key)) -> {
      use e <- result.try(emit_expr(e, obj))
      use e <- result.try(emit_expr(e, key))
      use e <- result.map(emit_expr(e, right))
      // PutElem expects [val, key, obj]
      emit_op(e, opcode.PutElem)
    }

    // keep-read so base/key evaluate once
    _, ast.MemberExpression(..) ->
      case const_fold.compound_to_binop(op) {
        Some(bin_kind) -> {
          use #(put, e) <- result.try(emit_member_get_keep(
            e,
            classify_assign_target(target),
          ))
          use e <- result.map(emit_expr(e, right))
          emit_ir(e, IrBinOp(bin_kind)) |> put
        }
        None -> Error(NonCompoundAssignOperator)
      }

    // result is rhs (§13.15.2 step 6), so dup before destructuring
    ast.Assign, _ -> {
      use e <- result.try(emit_expr(e, right))
      let e = emit_op(e, opcode.Dup)
      emit_destructuring_assign(e, target)
    }
    _, _ -> Error(InvalidCompoundAssignTarget)
  }
}

fn emit_call(
  e: Emitter,
  expr: ast.Expression,
  callee: ast.Expression,
  args: List(ast.Expression),
) -> Result(Emitter, EmitError) {
  // a?.b.m(x), a?.b[k](x), a?.()(x): the chain short-circuits the call too
  use <- bool.lazy_guard(ast_util.chain_has_optional(callee), fn() {
    emit_chain_root(e, expr)
  })
  case callee {
    // §13.3.7.1 super(args): parent ctor, new.target, construct, bind this, field init
    ast.SuperExpression(_) -> {
      let e =
        e
        |> emit_lexical_get(lexical.ActiveFuncRef)
        |> emit_op(opcode.GetPrototypeOf)
        |> emit_lexical_get(lexical.NewTargetRef)
      use e <- result.try(case e.function.in_implicit_derived_ctor {
        // default derived ctor forwards args without observable iteration
        True ->
          Ok(
            e
            |> emit_op(opcode.SpreadArguments)
            |> emit_op(opcode.CallConstructorSpread(items: 1)),
          )
        False -> emit_call_args(e, args, Construct)
      })
      let e = e |> emit_op(opcode.Dup) |> emit_this_bind
      case e.function.field_init {
        FieldInitAfterSuper(how:) -> emit_field_inits(e, how)
        NoFieldInit | FieldInitAtStart(..) -> Ok(e)
      }
    }

    ast.MemberExpression(_, ast.SuperExpression(_), property) -> {
      use e <- result.try(emit_super_method_ref(e, property))
      emit_call_args(e, args, MethodCall)
    }

    ast.MemberExpression(_, obj, ast.Dot(name: method_name, ..)) -> {
      let forwarding = apply_arguments_forwarding(e, expr)
      use e <- result.try(emit_expr(e, obj))
      let e = emit_get_field_keep(e, method_name)
      case forwarding {
        Some(ApplyArgumentsForwarding(this_arg:, arguments_slot:)) -> {
          use e <- result.map(emit_expr(e, this_arg))
          let e = Emitter(..e, made: Made(..e.made, references_arguments: True))
          emit_op(
            e,
            opcode.ApplyArguments(slot: arguments_slot, simple_params: False),
          )
        }
        None -> emit_call_args(e, args, MethodCall)
      }
    }

    ast.MemberExpression(_, obj, ast.Bracket(key)) -> {
      use e <- result.try(emit_expr(e, obj))
      use e <- result.try(emit_get_bracket_keep(e, key))
      emit_call_args(e, args, MethodCall)
    }

    // runtime check for direct eval
    ast.Identifier(name: "eval", ..) -> {
      let e = emit_var_get(e, "eval")
      case ast_util.has_spread_arg(args) {
        False -> {
          use e <- result.map(list.try_fold(args, e, emit_expr))
          // what it runs may use them
          let e = track_arguments_ref(e, "arguments")
          emit_op(e, opcode.CallEval(list.length(args), eval_place(e)))
        }
        True -> {
          use e <- result.map(list.try_fold(args, e, emit_arg))
          emit_op(e, opcode.CallSpread(items: list.length(args)))
        }
      }
    }

    // §13.3.6.2 callee inside with: this may be the with object
    _ ->
      case ast_util.unwrap_parens(callee), e.place.scope.holders {
        ast.Identifier(name:, ..), [_, ..] ->
          emit_var_get_as_callee(e, name) |> emit_call_args(args, MethodCall)
        _, _ -> {
          use #(form, e) <- result.try(emit_callee_in_parens(e, callee))
          emit_call_args(e, args, form)
        }
      }
  }
}

fn emit_member(
  e: Emitter,
  expr: ast.Expression,
  object: ast.Expression,
  property: ast.MemberProperty,
) -> Result(Emitter, EmitError) {
  // any ?. in the object chain routes through the chain compiler
  use <- bool.lazy_guard(ast_util.chain_has_optional(object), fn() {
    emit_chain_root(e, expr)
  })
  case object, property {
    ast.SuperExpression(_), _ -> {
      use e <- result.map(emit_super_ref(e, property))
      emit_op(e, opcode.GetSuperValue)
    }
    _, ast.Dot(name: prop, ..) -> {
      use e <- result.map(emit_expr(e, object))
      emit_get_field(e, prop)
    }
    _, ast.Bracket(key) -> {
      use e <- result.try(emit_expr(e, object))
      emit_get_bracket(e, key)
    }
  }
}

// operand already on the stack
fn emit_yield(e: Emitter, is_delegate is_delegate: Bool) -> Emitter {
  case is_delegate, e.function.is_async {
    False, False -> emit_op(e, opcode.Yield)
    False, True -> emit_op(e, opcode.AsyncYield)
    // sync yield*: YieldStar self-loops; leaves result.value
    True, False ->
      e
      |> emit_op(opcode.GetIterator)
      |> push_const(mk_undefined())
      |> emit_op(opcode.YieldStar)
    // async yield*: self-loop of next, await, resume; leaves result.value
    True, True -> {
      let e = emit_op(e, opcode.GetAsyncIterator)
      let e = emit_op(e, opcode.IteratorRecord)
      let e = push_const(e, mk_undefined())
      let #(next_label, e) = fresh_label(e)
      e
      |> emit_ir(IrLabel(next_label))
      |> emit_op(opcode.AsyncYieldStarNext)
      |> emit_op(opcode.Await)
      |> emit_ir(IrAsyncYieldStarResume(next_label))
    }
  }
}

fn emit_template_literal(
  e: Emitter,
  parts: ast.TemplateParts(String),
) -> Result(Emitter, EmitError) {
  // "a" + x + "b" + y + "c", skipping empty quasis
  let #(started, e) = case parts.head, parts.tail {
    "", [_, ..] -> #(False, e)
    head, _ -> #(True, push_text(e, head))
  }
  use #(_, e) <- result.map(
    list.try_fold(parts.tail, #(started, e), fn(acc, part) {
      let #(started, e) = acc
      let ast.TemplateSpan(expr, quasi) = part
      // ToString with string hint, not the + operator's default hint
      use e <- result.map(emit_expr(e, expr))
      let e = emit_op(e, opcode.ToStringVal)
      let e = case started {
        True -> emit_ir(e, IrBinOp(binop.Add))
        False -> e
      }
      case quasi {
        "" -> #(True, e)
        _ -> #(True, emit_ir(push_text(e, quasi), IrBinOp(binop.Add)))
      }
    }),
  )
  e
}

fn emit_switch(
  e: Emitter,
  discriminant: ast.Expression,
  cases: List(ast.SwitchCase),
) -> Result(Emitter, EmitError) {
  let #(end_label, e) = fresh_label(e)

  let e = push_switch(e, end_label)

  // discriminant evaluated outside the case block scope (§14.12.4)
  use e <- result.try(emit_expr(e, discriminant))

  // case block is one scope; parser put children in the same hoist order
  let case_stmts = ast_util.switch_case_stmts(cases)
  let #(save, e) = enter_scope(e, in_block: True)
  use e <- result.try(emit_block_declarations(e, case_stmts))

  // found_N trampolines pop the discriminant before jumping to the body
  let #(arms_rev, e) =
    list.fold(cases, #([], e), fn(acc, c) {
      let #(out, e) = acc
      let ast.SwitchCase(condition:, consequent:) = c
      let #(body, e) = fresh_label(e)
      let #(match, e) = case condition {
        Some(expr) -> {
          let #(found, e) = fresh_label(e)
          #(Some(SwitchTest(expr:, found:)), e)
        }
        None -> #(None, e)
      }
      #([SwitchArm(match:, body:, consequent:), ..out], e)
    })
  let arms = list.reverse(arms_rev)

  let default_body_label =
    list.find_map(arms, fn(arm) {
      case arm.match {
        None -> Ok(arm.body)
        Some(_) -> Error(Nil)
      }
    })
    |> result.unwrap(end_label)

  use e <- result.try(case switch_table(arms) {
    Some(cases) ->
      Ok(emit_ir(e, IrSwitchOn(cases:, otherwise: default_body_label)))
    None -> emit_switch_tests(e, arms, default_body_label)
  })

  // a case can be entered past the declarations of the ones before it
  let initialized = e.initialized
  use e <- result.try(
    list.try_fold(arms, e, fn(e, arm) {
      Emitter(..e, initialized:)
      |> emit_ir(IrLabel(arm.body))
      |> emit_stmts(arm.consequent)
    }),
  )
  let e = Emitter(..e, initialized:)

  let e = emit_ir(e, IrLabel(end_label))
  let e = leave_scope(e, save)
  let e = pop_frame(e)
  Ok(e)
}

// where each case is, if all are constants and there are enough of them for a look
// at a table to be quicker than one test after the other
fn switch_table(arms: List(SwitchArm)) -> Option(Dict(JsVal, LabelId)) {
  let tests = list.filter(arms, fn(arm) { option.is_some(arm.match) })
  use <- bool.guard(list.length(tests) < 2, None)
  // the first of two equal cases is the one to keep
  use cases, arm <- list.fold_right(tests, Some(dict.new()))
  use cases <- option.then(cases)
  use SwitchTest(expr:, ..) <- option.then(arm.match)
  use value <- option.then(case_constant(expr))
  use key <- option.map(const_fold.case_key(value))
  dict.insert(cases, key, arm.body)
}

fn case_constant(expr: ast.Expression) -> Option(JsVal) {
  case expr {
    ast.NumberLiteral(_, n) -> Some(const_fold.number_const(n))
    ast.StringLiteral(_, text) -> Some(mk_string(bytes.unshared(text)))
    ast.BooleanLiteral(_, b) -> Some(mk_bool(b))
    ast.NullLiteral(_) -> Some(mk_null())
    ast.UndefinedExpression(_) -> Some(mk_undefined())
    ast.UnaryExpression(_, op, arg) -> const_fold.fold_unary(op, arg)
    ast.ParenthesizedExpression(_, inner) -> case_constant(inner)
    _ -> None
  }
}

fn emit_switch_tests(
  e: Emitter,
  arms: List(SwitchArm),
  default_body_label: LabelId,
) -> Result(Emitter, EmitError) {
  use e <- result.map(
    list.try_fold(arms, e, fn(e, arm) {
      case arm.match {
        Some(SwitchTest(expr:, found:)) -> {
          let e = emit_op(e, opcode.Dup)
          use e <- result.map(emit_expr(e, expr))
          let e = emit_ir(e, IrBinOp(binop.StrictEq))
          emit_ir(e, IrJumpIfTrue(found))
        }
        None -> Ok(e)
      }
    }),
  )
  let e = emit_op(e, opcode.Pop)
  let e = emit_ir(e, IrJump(default_body_label))

  use e, arm <- list.fold(arms, e)
  case arm.match {
    Some(SwitchTest(found:, ..)) ->
      e
      |> emit_ir(IrLabel(found))
      |> emit_op(opcode.Pop)
      |> emit_ir(IrJump(arm.body))
    None -> e
  }
}

type SwitchArm {
  SwitchArm(
    match: Option(SwitchTest),
    body: LabelId,
    consequent: List(ast.StmtWithLine),
  )
}

type SwitchTest {
  SwitchTest(expr: ast.Expression, found: LabelId)
}

fn emit_sequence(
  e: Emitter,
  exprs: List(ast.Expression),
) -> Result(Emitter, EmitError) {
  case exprs {
    [] -> Ok(push_const(e, mk_undefined()))
    [only] -> emit_expr(e, only)
    [first, ..rest] -> {
      use e <- result.try(emit_effect(e, first))
      emit_sequence(e, rest)
    }
  }
}

// §8.4 named evaluation for anonymous fn/arrow/class
fn emit_named_expr(
  e: Emitter,
  expr: ast.Expression,
  name: String,
) -> Result(Emitter, EmitError) {
  case expr {
    // looks through parens: (function(){}) is still anonymous
    ast.ParenthesizedExpression(_, inner) -> emit_named_expr(e, inner, name)
    ast.FunctionExpression(_, None, params, body, is_generator, is_async) ->
      emit_function_closure(
        e,
        Some(name),
        params,
        body,
        is_generator,
        is_async,
        bind_self: False,
      )
    ast.ArrowFunctionExpression(_, params, body, is_async) ->
      emit_arrow_closure(e, Some(name), params, body, is_async)
    ast.ClassExpression(_, None, super_class, body) ->
      compile_class(e, None, Some(name), super_class, body)
    _ -> emit_expr(e, expr)
  }
}

fn emit_closure(
  e: Emitter,
  name: Option(String),
  params: List(ast.Pattern),
  body: List(ast.StmtWithLine),
  shape shape: FunctionShape,
) -> Result(Emitter, EmitError) {
  use #(make, e) <- result.map(closure_of(e, name, params, body, shape:))
  emit_op(e, make)
}

// never a constructor: new o.m() must throw
fn emit_method_value(
  e: Emitter,
  value: ast.FunctionLiteral,
  name: Option(String),
) -> Result(Emitter, EmitError) {
  let ast.FunctionLiteral(params:, body:, is_generator:, is_async:, ..) = value
  emit_closure(e, name, params, body, shape: Method(is_generator:, is_async:))
}

fn emit_function_closure(
  e: Emitter,
  name: Option(String),
  params: List(ast.Pattern),
  body: List(ast.StmtWithLine),
  is_generator is_generator: Bool,
  is_async is_async: Bool,
  // only syntactically named expressions get the self-name binding
  bind_self bind_self: Bool,
) -> Result(Emitter, EmitError) {
  let self_name = case bind_self {
    True -> name
    False -> None
  }
  emit_closure(
    e,
    name,
    params,
    body,
    shape: FnExpr(self_name:, is_generator:, is_async:),
  )
}

fn emit_arrow_closure(
  e: Emitter,
  name: Option(String),
  params: List(ast.Pattern),
  body: ast.ArrowBody,
  is_async is_async: Bool,
) -> Result(Emitter, EmitError) {
  let body_stmts = case body {
    ast.ArrowBodyExpression(expr) -> [
      ast.StmtWithLine(0, ast.ReturnStatement(Some(expr))),
    ]
    ast.ArrowBodyBlock(stmts) -> stmts
  }
  emit_closure(e, name, params, body_stmts, shape: Arrow(is_async:))
}

fn emit_object_literal(
  e: Emitter,
  properties: List(ast.Property),
  // what comes right after the object is made, before all but its head is added
  once_made: fn(Emitter) -> Emitter,
) -> Result(Emitter, EmitError) {
  use #(LiteralHead(keys:, names:, rest:, ..), e) <- result.try(
    emit_literal_head(
      e,
      LiteralHead(keys: [], names: [], seen: set.new(), rest: properties),
    ),
  )
  // leading static-key data props go into one op
  let count = list.length(keys)
  let made = case keys {
    [] -> opcode.NewObject
    _ ->
      case count <= limits.max_shape_slots && list.all(rest, keeps_shape) {
        True -> opcode.NewObjectShaped(list.reverse(names), count)
        False -> opcode.NewObjectWith(keys, count)
      }
  }
  list.try_fold(rest, once_made(emit_op(e, made)), emit_object_property)
}

// the leading distinct static-key data members of a literal, the last one first,
// and what follows them
type LiteralHead {
  LiteralHead(
    keys: List(key.PropertyKey),
    names: List(key.PropertyKey),
    seen: Set(Int),
    rest: List(ast.Property),
  )
}

// leaves the members' values on the stack
fn emit_literal_head(
  e: Emitter,
  head: LiteralHead,
) -> Result(#(LiteralHead, Emitter), EmitError) {
  let found = case head.rest {
    [ast.InitProperty(key:, value:, ..), ..rest] -> {
      use #(name, pk) <- option.map(literal_key(key, head.seen))
      #(name, pk, rest, emit_named_expr(_, value, name))
    }
    [ast.MethodProperty(key:, value:), ..rest] -> {
      use <- bool.guard(next_function_reads_home(e), None)
      use #(name, pk) <- option.map(literal_key(key, head.seen))
      #(name, pk, rest, emit_method_value(_, value, Some(name)))
    }
    _ -> None
  }
  case found {
    None -> Ok(#(head, e))
    Some(#(name, pk, rest, emit_value)) -> {
      use e <- result.try(emit_value(e))
      emit_literal_head(
        e,
        LiteralHead(
          keys: [pk, ..head.keys],
          names: [key.named(name), ..head.names],
          seen: set.insert(head.seen, key.id(pk)),
          rest:,
        ),
      )
    }
  }
}

// whether the next function to compile may read a property of super, for which a
// method has to know its object
fn next_function_reads_home(e: Emitter) -> Bool {
  case e.made.child_fn_cursor {
    [fn_id, ..] -> scope.function_info(e.function.tree, fn_id).reads_home_object
    [] -> True
  }
}

// an object has no shape once it has an accessor or a number for a key
fn keeps_shape(property: ast.Property) -> Bool {
  case property {
    ast.AccessorProperty(..) -> False
    ast.SpreadProperty(..) -> True
    ast.InitProperty(key:, ..) | ast.MethodProperty(key:, ..) ->
      case key {
        ast.NumberName(..) | ast.BigIntName(..) -> False
        _ -> True
      }
  }
}

fn literal_key(
  k: ast.PropertyName,
  seen: Set(Int),
) -> Option(#(String, key.PropertyKey)) {
  let name = case k {
    ast.IdentifierName(name:, ..) -> Some(name)
    ast.StringName(value: name, ..) -> Some(name)
    _ -> None
  }
  use name <- option.then(name)
  use <- bool.guard(name == "__proto__", None)
  // a name again, or one that shares an id with an earlier one
  case key.canonical(name) {
    key.Named(id:, ..) as pk ->
      case set.contains(seen, id) {
        True -> None
        False -> Some(#(name, pk))
      }
    _ -> None
  }
}

// object stays on the stack across properties
fn emit_object_property(
  e: Emitter,
  prop: ast.Property,
) -> Result(Emitter, EmitError) {
  case prop {
    // annex b: non-computed, non-shorthand __proto__: v sets the prototype
    ast.InitProperty(
      key: ast.IdentifierName(name: "__proto__", ..),
      value:,
      shorthand: False,
    )
    | ast.InitProperty(
        key: ast.StringName(value: "__proto__", ..),
        value:,
        shorthand: False,
      ) -> {
      use e <- result.map(emit_expr(e, value))
      emit_op(e, opcode.SetProto)
    }

    ast.InitProperty(key: ast.IdentifierName(name:, ..), value:, ..)
    | ast.InitProperty(key: ast.StringName(value: name, ..), value:, ..) -> {
      use e <- result.map(emit_named_expr(e, value, name))
      emit_ir(e, IrDefineField(name))
    }

    // numeric keys need runtime ToPropertyKey ("1" not "1.0")
    ast.InitProperty(key:, value:, ..) ->
      emit_computed_init_property(e, emit_property_key(_, key), value)

    ast.MethodProperty(key: ast.IdentifierName(name:, ..), value:)
    | ast.MethodProperty(key: ast.StringName(value: name, ..), value:) -> {
      use e <- result.map(emit_method_of_top(e, value, Some(name)))
      emit_ir(e, IrDefineField(name))
    }

    ast.MethodProperty(key:, value:) ->
      emit_computed_method_property(e, emit_property_key(_, key), value)

    ast.AccessorProperty(key: ast.IdentifierName(name:, ..), value:, kind:)
    | ast.AccessorProperty(key: ast.StringName(value: name, ..), value:, kind:) -> {
      let #(prefix, accessor) = property_accessor(kind)
      use e <- result.map(emit_method_value(e, value, Some(prefix <> name)))
      emit_ir(e, IrDefineAccessor(name, accessor, enumerable: True))
    }

    ast.AccessorProperty(key:, value:, kind:) -> {
      let #(_, accessor) = property_accessor(kind)
      use e <- result.try(emit_property_key(e, key))
      use e <- result.map(emit_method_value(e, value, None))
      emit_op(e, opcode.DefineAccessorComputed(accessor, enumerable: True))
    }

    ast.SpreadProperty(argument:) -> {
      use e <- result.map(emit_expr(e, argument))
      emit_op(e, opcode.ObjectSpread)
    }
  }
}

// no ToPropertyKey here, the vm does it; KeyPrivate unreachable
fn emit_property_key(
  e: Emitter,
  key: ast.PropertyName,
) -> Result(Emitter, EmitError) {
  case key {
    ast.IdentifierName(name:, ..) | ast.PrivateName(name:, ..) ->
      Ok(push_const(e, mk_string(name)))
    ast.StringName(value: s, ..) -> Ok(push_text(e, s))
    ast.NumberName(value: n, ..) ->
      Ok(push_const(e, const_fold.number_const(n)))
    ast.BigIntName(value: i, ..) -> Ok(push_const(e, mk_bigint(i)))
    ast.ComputedName(expression:) -> emit_expr(e, expression)
  }
}

fn property_accessor(kind: ast.AccessorKind) -> #(String, opcode.AccessorKind) {
  case kind {
    ast.GetAccessor -> #("get ", opcode.Getter)
    ast.SetAccessor -> #("set ", opcode.Setter)
  }
}

fn emit_computed_init_property(
  e: Emitter,
  emit_key: fn(Emitter) -> Result(Emitter, EmitError),
  value: ast.Expression,
) -> Result(Emitter, EmitError) {
  use e <- result.try(emit_key(e))
  use e <- result.map(emit_expr(e, value))
  emit_op(e, opcode.DefineFieldComputed)
}

// a method of the object on top of the stack, [obj] -> [fn, obj]
fn emit_method_of_top(
  e: Emitter,
  value: ast.FunctionLiteral,
  name: Option(String),
) -> Result(Emitter, EmitError) {
  let reads_home = next_function_reads_home(e)
  use e <- result.map(emit_method_value(e, value, name))
  case reads_home {
    True -> emit_op(e, opcode.MakeMethod)
    False -> e
  }
}

// the closure runs first so MakeMethod sees [obj, fn], then the key, then swap.
// We emit the key first because its scopes come first, then move its code after
fn emit_computed_method_property(
  e: Emitter,
  emit_key: fn(Emitter) -> Result(Emitter, EmitError),
  value: ast.FunctionLiteral,
) -> Result(Emitter, EmitError) {
  let before_key = e.code
  use e <- result.try(emit_key(Emitter(..e, code: [])))
  let key_code = e.code
  use e <- result.map(emit_method_of_top(
    Emitter(..e, code: before_key),
    value,
    None,
  ))
  Emitter(..e, code: list.append(key_code, e.code))
  |> emit_op(opcode.Swap)
  |> emit_op(opcode.DefineFieldComputed)
}

fn emit_constant_array(e: Emitter, values: List(JsVal)) -> Emitter {
  emit_op(e, opcode.ArrayOfConstants(tree_array.from_list(values)))
}

fn constant_element(element: Option(ast.Expression)) -> Result(JsVal, Nil) {
  element |> option.then(const_fold.constant) |> option.to_result(Nil)
}

// leaves the values of each element but a hole, which are one item of the stack
// also where the element is a spread. Also says how many elements there are and
// which of them are holes
fn emit_elements(
  e: Emitter,
  elements: List(Option(ast.Expression)),
) -> Result(#(Int, List(Int), Emitter), EmitError) {
  use #(count, holes, e) <- result.map({
    use #(index, holes, e), element <- list.try_fold(elements, #(0, [], e))
    use e <- result.map(case element {
      Some(ast.SpreadElement(argument:, ..)) ->
        emit_spread(e, argument, shares: index == 0)
      Some(element) -> emit_expr(e, element)
      None -> Ok(e)
    })
    case element {
      Some(_) -> #(index + 1, holes, e)
      None -> #(index + 1, [index, ..holes], e)
    }
  })
  #(count, list.reverse(holes), e)
}

// what iterates runs in this code's own loop, and is no call from the host
fn emit_spread(
  e: Emitter,
  iterable: ast.Expression,
  shares shares: Bool,
) -> Result(Emitter, EmitError) {
  let #(done, e) = fresh_label(e)
  use e <- result.map(emit_iterable(e, iterable, fn(e) { e }))
  e
  |> emit_ir(IrSpread(done:, shares:))
  |> emit_op(opcode.GetIterator)
  |> emit_drain
  |> emit_ir(IrLabel(done))
}

// [iterator] -> [values], without closing it
fn emit_drain(e: Emitter) -> Emitter {
  let #(next, e) = fresh_label(e)
  let #(exhausted, e) = fresh_label(e)
  e
  |> emit_op(opcode.SpreadStart)
  |> emit_ir(IrLabel(next))
  |> emit_op(opcode.IteratorNext)
  |> emit_ir(IrJumpIfTrue(exhausted))
  |> emit_op(opcode.SpreadPush)
  |> emit_ir(IrJump(next))
  |> emit_ir(IrLabel(exhausted))
  |> emit_op(opcode.SpreadEnd)
}

// §13.15.5.3 [iterator] -> [array], for a rest element
fn emit_iterator_rest(e: Emitter) -> Emitter {
  let #(done, e) = fresh_label(e)
  e
  |> emit_ir(IrSpread(done:, shares: True))
  |> emit_drain
  |> emit_ir(IrLabel(done))
  |> emit_op(opcode.ArrayFromItems(1))
}

// what sits under the arguments: [f], [f, receiver], or [new_target, ctor]
type CallForm {
  PlainCall
  MethodCall
  Construct
  // [ctor] only; spread callers dup it and use Construct instead
  NewCall
}

fn emit_call_args(
  e: Emitter,
  args: List(ast.Expression),
  form: CallForm,
) -> Result(Emitter, EmitError) {
  case ast_util.has_spread_arg(args) {
    False -> {
      use e <- result.map(list.try_fold(args, e, emit_expr))
      let argc = list.length(args)
      emit_op(e, case form {
        PlainCall -> opcode.Call(argc)
        MethodCall -> opcode.CallMethod(argc)
        Construct -> opcode.CallConstructor(argc)
        NewCall -> opcode.CallNew(argc)
      })
    }
    True -> {
      use e <- result.map(list.try_fold(args, e, emit_arg))
      let items = list.length(args)
      emit_op(e, case form {
        PlainCall -> opcode.CallSpread(items:)
        MethodCall -> opcode.CallMethodSpread(items:)
        Construct | NewCall -> opcode.CallConstructorSpread(items:)
      })
    }
  }
}

// one item of the stack, whichever it is
fn emit_arg(e: Emitter, arg: ast.Expression) -> Result(Emitter, EmitError) {
  case arg {
    ast.SpreadElement(argument:, ..) -> emit_spread(e, argument, shares: False)
    _ -> emit_expr(e, arg)
  }
}

// §14.7.5.7 fresh env per iteration: re-run the head prologue, re-boxing captured bindings
fn emit_for_per_iteration_env(e: Emitter, left: ast.ForInit) -> Emitter {
  case ast_util.for_head_lex_names(left) {
    [] -> e
    _ -> emit_binding_prologue(e, e.place.scope)
  }
}

// [obj] -> ForInStart -> [iter]; ForInNext -> [iter, key, done]
fn emit_for_in(
  e: Emitter,
  left: ast.ForInit,
  right: ast.Expression,
  body: ast.Statement,
) -> Result(Emitter, EmitError) {
  let #(loop_start, e) = fresh_label(e)
  let #(loop_continue, e) = fresh_label(e)
  let #(cleanup, e) = fresh_label(e)
  let #(loop_end, e) = fresh_label(e)

  // match on kind: for (let {} of ..) binds no names but has a scope
  let has_lex = ast_util.for_classic_init_is_lex(Some(left))
  let #(save, e) = enter_for_scope(e, has_lex)

  // known gap: §14.7.5.6 step 5 restore oldEnv not modeled (scope-head-lex-*.js)
  use e <- result.try(emit_expr(e, right))
  let e = emit_op(e, opcode.ForInStart)

  let e = push_loop(e, loop_end, loop_continue, Keys)
  let e = emit_ir(e, IrLabel(loop_start))

  let e = emit_op(e, opcode.ForInNext)
  let e = emit_ir(e, IrJumpIfTrue(cleanup))

  let e = emit_for_per_iteration_env(e, left)
  use e <- result.try(emit_for_lhs_bind(e, left))

  use e <- result.try(emit_stmt(e, body))

  let e = emit_ir(e, IrLabel(loop_continue))
  let e = emit_ir(e, IrJump(loop_start))

  // done=true left the key on stack
  let e = emit_ir(e, IrLabel(cleanup))
  let e = emit_op(e, opcode.Pop)

  let e = emit_ir(e, IrLabel(loop_end))
  let e = emit_op(e, opcode.Pop)

  let e = pop_frame(e)
  Ok(leave_for_scope(e, save))
}

// using heads dispose per iteration inside the caller's F_body
fn emit_for_of_iter_body(
  e: Emitter,
  left: ast.ForInit,
  body: ast.Statement,
  loop_continue: LabelId,
  loop_start: LabelId,
) -> Result(Emitter, EmitError) {
  let e = emit_for_per_iteration_env(e, left)
  use e <- result.try(emit_for_lhs_bind(e, left))
  use e <- result.map(case for_of_using_binding(left) {
    Some(binding) -> emit_for_of_using_body(e, binding, body)
    None -> emit_stmt(e, body)
  })
  e
  |> emit_ir(IrLabel(loop_continue))
  |> emit_ir(IrJump(loop_start))
}

type ForOfLabels {
  ForOfLabels(
    loop_start: LabelId,
    loop_continue: LabelId,
    break_target: LabelId,
    body_threw: LabelId,
    end: LabelId,
  )
}

// known gap: §14.7.5.6 step 5 restore oldEnv not modeled (scope-head-lex-*.js)
fn emit_for_of_common(
  e: Emitter,
  left: ast.ForInit,
  right: ast.Expression,
  iterator: LoopIter,
  emit_loop_body: fn(Emitter, ForOfLabels) -> Result(Emitter, EmitError),
) -> Result(Emitter, EmitError) {
  let #(loop_start, e) = fresh_label(e)
  let #(loop_continue, e) = fresh_label(e)
  let #(break_target, e) = fresh_label(e)
  let #(body_threw, e) = fresh_label(e)
  let #(end, e) = fresh_label(e)
  let has_lex = ast_util.for_classic_init_is_lex(Some(left))
  let #(save, e) = enter_for_scope(e, has_lex)
  // for await has its try begin with each turn, since waiting for the next value is
  // outside of it
  use e <- result.try(case iterator {
    AsyncIter -> {
      use e <- result.map(emit_expr(e, right))
      emit_op(e, opcode.StartAsyncLoop)
    }
    SyncIter | NoIter | Keys -> {
      use e <- result.map(emit_sync_iterator(e, right))
      emit_ir(e, IrPushTry(body_threw, IterCloseGuard))
    }
  })
  // loop frame pushed after F_body so crossing jumps pop it and close iter
  let e = push_loop(e, break_target, loop_continue, iterator)
  let labels =
    ForOfLabels(loop_start:, loop_continue:, break_target:, body_threw:, end:)
  use e <- result.map(emit_loop_body(e, labels))
  e |> emit_ir(IrLabel(end)) |> pop_frame |> leave_for_scope(save)
}

// leaves the iterator record
fn emit_sync_iterator(
  e: Emitter,
  iterable: ast.Expression,
) -> Result(Emitter, EmitError) {
  emit_iterable(e, iterable, emit_op(_, opcode.GetIterator))
}

// m.keys(), m.values() and m.entries() skip the call when no code could notice, and
// leave the iterator record. Anything else has `finish` after it
fn emit_iterable(
  e: Emitter,
  iterable: ast.Expression,
  finish: fn(Emitter) -> Emitter,
) -> Result(Emitter, EmitError) {
  case ast_util.collection_view(iterable) {
    Some(#(object, ast.Dot(name:, ..), view)) -> {
      let #(hit, e) = fresh_label(e)
      use e <- result.map(emit_expr(e, object))
      e
      |> emit_ir(IrIterateView(view, hit))
      |> emit_get_field_keep(name)
      |> emit_op(opcode.CallMethod(0))
      |> finish
      |> emit_ir(IrLabel(hit))
    }
    _ -> result.map(emit_expr(e, iterable), finish)
  }
}

// close on abrupt body exit only; IteratorNext undefs the slot on done or throw
fn emit_for_of(
  e: Emitter,
  left: ast.ForInit,
  right: ast.Expression,
  body: ast.Statement,
) -> Result(Emitter, EmitError) {
  use e, labels <- emit_for_of_common(e, left, right, SyncIter)
  let ForOfLabels(loop_start:, loop_continue:, break_target:, body_threw:, end:) =
    labels
  let e = emit_ir(e, IrLabel(loop_start))
  let #(exhausted, e) = fresh_label(e)
  let e = emit_op(e, opcode.IteratorNext)
  // [done, value, iter|undef, ..base]
  let e = emit_ir(e, IrJumpIfTrue(exhausted))

  // [value, iter, ..base]
  use e <- result.map(emit_for_of_iter_body(
    e,
    left,
    body,
    loop_continue,
    loop_start,
  ))

  // bind/body threw or next threw (undef): close if object, rethrow
  let e = emit_ir(e, IrLabel(body_threw))
  let e = emit_op(e, opcode.IteratorCloseThrow)

  // exhausted: [value, undef, ..base], no close
  let e = emit_ir(e, IrLabel(exhausted))
  let e = emit_op(e, opcode.Pop)
  let e = emit_op(e, opcode.PopTry)
  let e = emit_op(e, opcode.Pop)
  let e = emit_ir(e, IrJump(end))

  // break_target: [iter, ..base], normal close
  let e = emit_ir(e, IrLabel(break_target))
  let e = emit_op(e, opcode.PopTry)
  let e = emit_op(e, opcode.IteratorClose)
  emit_ir(e, IrJump(end))
}

// F_next keeps a next() failure from closing; rethrow is pop;pop;throw
fn emit_for_await_of(
  e: Emitter,
  left: ast.ForInit,
  right: ast.Expression,
  body: ast.Statement,
) -> Result(Emitter, EmitError) {
  use e, labels <- emit_for_of_common(e, left, right, AsyncIter)
  let ForOfLabels(loop_start:, loop_continue:, break_target:, body_threw:, end:) =
    labels
  let #(first, e) = fresh_label(e)
  let #(exhausted, e) = fresh_label(e)
  let #(close, e) = fresh_label(e)
  let #(no_return, e) = fresh_label(e)
  let #(rethrow, e) = fresh_label(e)

  // what goes wrong in here must not close the iterator (§14.7.5.6), so the try is
  // around the body alone
  let e =
    e
    |> emit_ir(IrJump(first))
    |> emit_ir(IrLabel(loop_start))
    |> emit_op(opcode.PopTry)
    |> emit_ir(IrLabel(first))
    |> emit_op(opcode.AsyncLoopNext)
    |> emit_ir(IrAsyncLoopTake(done: exhausted, catch_label: body_threw, close:))
  // [value, iter, ..base]
  use e <- result.map(emit_for_of_iter_body(
    e,
    left,
    body,
    loop_continue,
    loop_start,
  ))

  e
  // [thrown, iter, ..base], throw-completion close
  |> emit_ir(IrLabel(body_threw))
  |> emit_ir(IrPushTry(rethrow, CatchOnly))
  |> emit_op(opcode.Swap)
  |> emit_op(opcode.AsyncLoopObject)
  |> emit_op(opcode.Dup)
  |> emit_ir(IrGetFieldKeep("return"))
  |> emit_op(opcode.Dup)
  |> emit_ir(IrJumpIfNullish(no_return))
  // [ret_fn, iter, iter, thrown, ..base]
  |> emit_op(opcode.CallMethod(0))
  |> emit_op(opcode.Await)
  |> emit_op(opcode.PopTry)
  |> emit_ir(IrJump(rethrow))
  // [ret(nullish), iter, iter, thrown, ..base]
  |> emit_ir(IrLabel(no_return))
  |> emit_op(opcode.PopTry)
  |> emit_op(opcode.Pop)
  // always [_, iter, thrown, ..base]
  |> emit_ir(IrLabel(rethrow))
  |> emit_op(opcode.Pop)
  |> emit_op(opcode.Pop)
  |> emit_op(opcode.Throw)
  // no close
  |> emit_ir(IrLabel(exhausted))
  |> emit_op(opcode.Pop)
  |> emit_ir(IrJump(end))
  // [retpc, value, iter, ..base], for a generator that is told to return
  |> emit_ir(IrLabel(close))
  |> emit_op(opcode.Rot3)
  |> emit_async_iterator_close
  |> emit_op(opcode.Ret)
  // [iter, ..base], normal close
  |> emit_ir(IrLabel(break_target))
  |> emit_op(opcode.PopTry)
  |> emit_async_iterator_close
  |> emit_ir(IrJump(end))
}

fn emit_for_lhs_bind(
  e: Emitter,
  left: ast.ForInit,
) -> Result(Emitter, EmitError) {
  case left {
    ast.ForInitDeclaration(kind, [ast.VariableDeclarator(pattern, _)]) ->
      emit_destructuring_bind(e, pattern, ast_util.binding_kind_of(kind))
    ast.ForInitDeclaration(_, _) -> Error(MultiDeclaratorForHead)
    ast.ForInitPattern(pattern) ->
      emit_destructuring_bind(e, pattern, VarBinding)
    ast.ForInitExpression(expr) ->
      emit_destructuring_assign(e, ast_util.unwrap_parens(expr))
  }
}

fn emit_destructuring_bind(
  e: Emitter,
  pattern: ast.Pattern,
  binding_kind: BindingKind,
) -> Result(Emitter, EmitError) {
  case pattern {
    ast.IdentifierPattern(name, ..) -> {
      let e = case binding_kind {
        LetBinding -> declare_lex(e, name, is_const: False)
        ConstBinding -> declare_lex(e, name, is_const: True)
        ParamBinding | VarBinding | CaptureBinding | FnNameBinding -> e
      }
      case binding_kind {
        LetBinding | ConstBinding -> Ok(init_lex(e, name))
        VarBinding | ParamBinding | CaptureBinding | FnNameBinding ->
          Ok(emit_var_put(e, name))
      }
    }

    ast.ObjectPattern(properties) -> {
      let has_rest =
        list.any(properties, fn(p) {
          case p {
            ast.RestProperty(..) -> True
            ast.PatternProperty(..) -> False
          }
        })
      use e, prop, excluded_key_count <- emit_object_pattern(
        e,
        properties,
        has_rest:,
      )
      emit_single_object_prop(
        e,
        prop,
        binding_kind,
        has_rest,
        excluded_key_count,
      )
    }

    ast.ArrayPattern(elements) ->
      emit_array_bind(e, elements, binding_kind, fresh: False)

    ast.AssignmentPattern(left, default_expr) -> {
      let name = case left {
        ast.IdentifierPattern(name, ..) -> Some(name)
        _ -> None
      }
      use e <- result.try(emit_default_if_undefined(e, default_expr, name))
      emit_destructuring_bind(e, left, binding_kind)
    }

    ast.RestElement(argument:) -> {
      emit_destructuring_bind(e, argument, binding_kind)
    }
  }
}

// replace undefined on top with the default: [val] -> [val_or_default]
fn emit_default_if_undefined(
  e: Emitter,
  default_expr: ast.Expression,
  target_name: Option(String),
) -> Result(Emitter, EmitError) {
  let #(has_val, e) = fresh_label(e)
  let e = emit_op(e, opcode.Dup)
  let e = push_const(e, mk_undefined())
  let e = emit_ir(e, IrBinOp(binop.StrictEq))
  let e = emit_ir(e, IrJumpIfFalse(has_val))
  let e = emit_op(e, opcode.Pop)
  use e <- result.map(case target_name {
    Some(name) -> emit_named_expr(e, default_expr, name)
    None -> emit_expr(e, default_expr)
  })
  emit_ir(e, IrLabel(has_val))
}

// §8.6.2 [src, key_n, .., key_1, ..], keys kept only for rest
fn emit_object_pattern(
  e: Emitter,
  properties: List(prop),
  has_rest has_rest: Bool,
  emit_prop emit_prop: fn(Emitter, prop, Int) ->
    Result(#(Int, Emitter), EmitError),
) -> Result(Emitter, EmitError) {
  let e = emit_op(e, opcode.RequireObjectCoercible)
  use #(_excluded_key_count, e) <- result.map(
    list.try_fold(properties, #(0, e), fn(acc, prop) {
      let #(excluded_key_count, e) = acc
      emit_prop(e, prop, excluded_key_count)
    }),
  )
  // rest consumed src and keys; otherwise drop src
  case has_rest {
    True -> e
    False -> emit_op(e, opcode.Pop)
  }
}

// [val, src, ..keys] after bind became [src, ..keys]; stash the key under src
fn stash_excluded_key(
  e: Emitter,
  name: String,
  has_rest has_rest: Bool,
  excluded_key_count excluded_key_count: Int,
) -> #(Int, Emitter) {
  case has_rest {
    False -> #(excluded_key_count, e)
    True -> {
      let e = push_const(e, mk_string(name)) |> emit_op(opcode.Swap)
      #(excluded_key_count + 1, e)
    }
  }
}

// entry [src, ..keys]; has_rest stashes a key under src; rest exits []
fn emit_single_object_prop(
  e: Emitter,
  prop: ast.PatternProperty,
  binding_kind: BindingKind,
  has_rest has_rest: Bool,
  excluded_key_count excluded_key_count: Int,
) -> Result(#(Int, Emitter), EmitError) {
  case prop {
    ast.PatternProperty(key: ast.IdentifierName(name:, ..), value:, ..)
    | ast.PatternProperty(key: ast.StringName(value: name, ..), value:, ..) -> {
      // [src] -> dup -> GetField -> [val, src] -> bind -> [src]
      let e = emit_op(e, opcode.Dup)
      let e = emit_ir(e, IrGetField(name))
      use e <- result.map(emit_destructuring_bind(e, value, binding_kind))
      stash_excluded_key(e, name, has_rest, excluded_key_count)
    }

    ast.PatternProperty(key:, value:, ..) ->
      emit_computed_key_prop(
        e,
        emit_property_key(_, key),
        value,
        binding_kind,
        has_rest,
        excluded_key_count,
      )

    // [src, key_n, .., key_1] -> ObjectRestCopy(n) -> [rest]
    ast.RestProperty(name:, span:) -> {
      let e = emit_op(e, opcode.ObjectRestCopy(excluded_key_count))
      let ident = ast.IdentifierPattern(name:, span:)
      use e <- result.map(emit_destructuring_bind(e, ident, binding_kind))
      #(0, e)
    }
  }
}

// with rest, GetElemKeep keeps the key for the exclusion set (evaluated once)
fn emit_computed_key_prop(
  e: Emitter,
  emit_key: fn(Emitter) -> Result(Emitter, EmitError),
  inner: ast.Pattern,
  binding_kind: BindingKind,
  has_rest has_rest: Bool,
  excluded_key_count excluded_key_count: Int,
) -> Result(#(Int, Emitter), EmitError) {
  let e = emit_op(e, opcode.Dup)
  use e <- result.try(emit_key(e))
  case has_rest {
    False -> {
      let e = emit_op(e, opcode.GetElem)
      use e <- result.map(emit_destructuring_bind(e, inner, binding_kind))
      #(excluded_key_count, e)
    }
    True -> {
      let e = emit_op(e, opcode.GetElemKeep)
      use e <- result.map(emit_destructuring_bind(e, inner, binding_kind))
      #(excluded_key_count + 1, emit_keep_computed_key(e))
    }
  }
}

// [k, src, src, ..keys] -> [src, k, ..keys]
fn emit_keep_computed_key(e: Emitter) -> Emitter {
  e |> emit_op(opcode.Swap) |> emit_op(opcode.Pop) |> emit_op(opcode.Swap)
}

type AssignTarget {
  SuperMember(property: ast.MemberProperty)
  StaticMember(object: ast.Expression, prop: String)
  ComputedMember(object: ast.Expression, key: ast.Expression)
  PlainTarget(expr: ast.Expression)
}

// parens are transparent for assignment target type
fn classify_assign_target(target: ast.Expression) -> AssignTarget {
  case ast_util.unwrap_parens(target) {
    ast.MemberExpression(_, ast.SuperExpression(_), property) ->
      SuperMember(property:)
    ast.MemberExpression(_, object, property) ->
      // exhaustive so a new variant is a compile error
      case property {
        ast.Dot(name: prop, ..) -> StaticMember(object:, prop:)
        ast.Bracket(key) -> ComputedMember(object:, key:)
      }
    other -> PlainTarget(other)
  }
}

fn emit_destructuring_assign(
  e: Emitter,
  target: ast.Expression,
) -> Result(Emitter, EmitError) {
  case classify_assign_target(target) {
    // [val] -> [val, this] -> [val, proto, this] -> [val, key, proto, this] -> PutSuperValue
    SuperMember(property:) -> {
      let e =
        e
        |> emit_this_get
        |> emit_op(opcode.Swap)
        |> emit_lexical_get(lexical.HomeObjectRef)
        |> emit_op(opcode.GetPrototypeOf)
        |> emit_op(opcode.Swap)
      use e <- result.map(emit_super_key(e, property))
      e
      |> emit_op(opcode.Swap)
      |> emit_op(opcode.PutSuperValue)
      |> emit_op(opcode.Pop)
    }

    // [val] -> [obj, val] -> swap -> PutField -> pop
    StaticMember(object:, prop:) -> {
      use e <- result.map(emit_expr(e, object))
      let e = emit_op(e, opcode.Swap)
      let e = emit_put_field(e, prop)
      emit_op(e, opcode.Pop)
    }

    // PutElem wants [val, key, obj], built with swaps
    ComputedMember(object:, key:) -> {
      use e <- result.try(emit_expr(e, object))
      let e = emit_op(e, opcode.Swap)
      use e <- result.map(emit_expr(e, key))
      let e = emit_op(e, opcode.Swap)
      let e = emit_op(e, opcode.PutElem)
      emit_op(e, opcode.Pop)
    }

    PlainTarget(target) ->
      case target {
        ast.Identifier(name:, ..) -> Ok(emit_var_put(e, name))

        ast.AssignmentExpression(_, ast.Assign, left, default_expr) -> {
          let name = case left {
            ast.Identifier(name:, ..) -> Some(name)
            _ -> None
          }
          use e <- result.try(emit_default_if_undefined(e, default_expr, name))
          emit_destructuring_assign(e, left)
        }

        ast.ArrayExpression(_, elements) ->
          emit_array_assign(e, elements, fresh: False)

        ast.ObjectExpression(_, properties) -> {
          let has_rest =
            list.any(properties, fn(p) {
              case p {
                ast.SpreadProperty(_) -> True
                ast.InitProperty(..)
                | ast.MethodProperty(..)
                | ast.AccessorProperty(..) -> False
              }
            })
          use e, prop, excluded_key_count <- emit_object_pattern(
            e,
            properties,
            has_rest:,
          )
          emit_single_object_assign_prop(e, prop, has_rest, excluded_key_count)
        }

        // e.g. for (f() of ..)
        ast.CallExpression(..) as call -> {
          use e <- result.map(emit_call_then_reference_error(
            e,
            call,
            "Invalid left-hand side in assignment",
          ))
          emit_op(e, opcode.Pop)
        }

        // §13.15.5 early error the parser cannot always catch, e.g. ({...5} = {})
        _ -> Error(EarlySyntaxError("Invalid destructuring assignment target"))
      }
  }
}

fn emit_array_bind(
  e: Emitter,
  elements: List(Option(ast.Pattern)),
  binding_kind: BindingKind,
  // nothing else can reach the array
  fresh fresh: Bool,
) -> Result(Emitter, EmitError) {
  use e <- unpacking_plain_array(
    e,
    elements,
    fn(element) {
      case element {
        ast.IdentifierPattern(..) if fresh -> True
        _ -> binds_silently(e, element, binding_kind)
      }
    },
    fn(e, element) { emit_destructuring_bind(e, element, binding_kind) },
  )
  use e, _close_throw <- with_iterator_scaffold(e)
  emit_array_elements(e, elements, binding_kind)
}

fn emit_array_assign(
  e: Emitter,
  elements: List(Option(ast.Expression)),
  fresh fresh: Bool,
) -> Result(Emitter, EmitError) {
  use e <- unpacking_plain_array(
    e,
    elements,
    fn(target) { assigns_silently(e, target) || fresh && is_short(target) },
    emit_destructuring_assign,
  )
  use e, close_throw <- with_iterator_scaffold(e)
  emit_array_assign_elements(e, elements, close_throw)
}

// one that may be compiled twice: it makes no function and isn't long
fn is_short(expr: ast.Expression) -> Bool {
  case expr {
    ast.Identifier(..)
    | ast.ThisExpression(..)
    | ast.NumberLiteral(..)
    | ast.StringLiteral(..) -> True
    ast.MemberExpression(_, object, ast.Dot(..)) -> is_short(object)
    ast.MemberExpression(_, object, ast.Bracket(key)) ->
      is_short(object) && is_short(key)
    ast.BinaryExpression(_, _, left, right) -> is_short(left) && is_short(right)
    _ -> False
  }
}

fn emit_array_assign_elements(
  e: Emitter,
  elements: List(Option(ast.Expression)),
  close_throw: LabelId,
) -> Result(#(Bool, Emitter), EmitError) {
  use e, el <- emit_array_pattern_elements(e, elements)
  case el {
    ast.SpreadElement(argument:, ..) ->
      emit_array_assign_rest(e, ast_util.unwrap_parens(argument), close_throw)
    target -> {
      use e <- result.map(emit_array_assign_element(
        e,
        ast_util.unwrap_parens(target),
      ))
      #(False, e)
    }
  }
}

// member lrefs evaluate before IteratorStep, which finds the iterator under them
fn emit_array_assign_element(
  e: Emitter,
  target: ast.Expression,
) -> Result(Emitter, EmitError) {
  case classify_assign_target(target) {
    StaticMember(object:, prop:) -> {
      use e <- result.map(emit_expr(e, object))
      e
      |> emit_iterator_next_under(1)
      |> emit_put_field(prop)
      |> emit_op(opcode.Pop)
    }
    ComputedMember(object:, key:) -> {
      use e <- result.try(emit_expr(e, object))
      use e <- result.map(emit_expr(e, key))
      e
      |> emit_iterator_next_under(2)
      |> emit_op(opcode.PutElem)
      |> emit_op(opcode.Pop)
    }
    // only a computed super key deviates from lref-before-step order
    SuperMember(..) | PlainTarget(_) -> {
      let e = emit_op(e, opcode.IteratorNext)
      let e = emit_op(e, opcode.Pop)
      emit_destructuring_assign(e, target)
    }
  }
}

// [..over, iter] -> [value, ..over, iter]
fn emit_iterator_next_under(e: Emitter, over: Int) -> Emitter {
  e
  |> emit_op(opcode.LiftIterator(over))
  |> emit_op(opcode.IteratorNext)
  |> emit_op(opcode.Pop)
  |> emit_op(opcode.LowerIterator(over))
}

// non-pattern rest targets evaluate their ref before draining; pop F_body before that
fn emit_array_assign_rest(
  e: Emitter,
  target: ast.Expression,
  close_throw: LabelId,
) -> Result(#(Bool, Emitter), EmitError) {
  case classify_assign_target(target) {
    // [iter] -> [obj, iter] -> swap -> PopTry -> rest -> PutField
    StaticMember(object:, prop:) -> {
      use e <- result.map(emit_expr(e, object))
      let e = emit_op(e, opcode.Swap)
      let e = emit_op(e, opcode.PopTry)
      let e = emit_iterator_rest(e)
      let e = emit_put_field(e, prop)
      #(True, emit_op(e, opcode.Pop))
    }
    // key may throw, so re-arm the close guard with iter back on top
    ComputedMember(object:, key:) -> {
      use e <- result.try(emit_expr(e, object))
      let e = emit_op(e, opcode.PopTry)
      let e = emit_op(e, opcode.Swap)
      let e = emit_ir(e, IrPushTry(close_throw, IterCloseGuard))
      use e <- result.map(emit_expr(e, key))
      let e = emit_op(e, opcode.Swap)
      let e = emit_op(e, opcode.PopTry)
      let e = emit_iterator_rest(e)
      let e = emit_op(e, opcode.PutElem)
      #(True, emit_op(e, opcode.Pop))
    }
    // identifiers and nested patterns: drain first
    SuperMember(..) | PlainTarget(_) -> {
      let e = emit_op(e, opcode.PopTry)
      let e = emit_iterator_rest(e)
      use e <- result.map(emit_destructuring_assign(e, target))
      #(True, e)
    }
  }
}

fn emit_single_object_assign_prop(
  e: Emitter,
  prop: ast.Property,
  has_rest has_rest: Bool,
  excluded_key_count excluded_key_count: Int,
) -> Result(#(Int, Emitter), EmitError) {
  case prop {
    ast.InitProperty(key: ast.ComputedName(expression:), value:, ..) -> {
      let e = emit_op(e, opcode.Dup)
      use e <- result.try(emit_expr(e, expression))
      // ToPropertyKey fires before the target reference is evaluated
      let e = emit_op(e, opcode.ToPropertyKey)
      emit_elem_key_assign(e, value, has_rest, excluded_key_count)
    }

    ast.InitProperty(key:, value:, ..) ->
      case object_prop_key_name(key) {
        Some(name) -> {
          use e <- result.map(emit_keyed_destructure_assign(e, name, value))
          stash_excluded_key(e, name, has_rest, excluded_key_count)
        }
        None -> {
          let e = emit_op(e, opcode.Dup)
          use e <- result.try(emit_property_key(e, key))
          emit_elem_key_assign(e, value, has_rest, excluded_key_count)
        }
      }

    ast.AccessorProperty(..) | ast.MethodProperty(..) ->
      Error(AccessorInDestructuringPattern)

    ast.SpreadProperty(argument) -> {
      let e = emit_op(e, opcode.ObjectRestCopy(excluded_key_count))
      use e <- result.map(emit_destructuring_assign(e, argument))
      #(0, e)
    }
  }
}

// §13.15.5.6: member target base evaluates before the source read, PutValue last
fn emit_keyed_destructure_assign(
  e: Emitter,
  name: String,
  target: ast.Expression,
) -> Result(Emitter, EmitError) {
  case classify_assign_target(target) {
    // [src] -> [src, obj, src] -> GetField -> [v, obj, src] -> put -> [src]
    StaticMember(object:, prop:) -> {
      let e = emit_op(e, opcode.Dup)
      use e <- result.map(emit_expr(e, object))
      e
      |> emit_op(opcode.Swap)
      |> emit_ir(IrGetField(name))
      |> emit_put_field(prop)
      |> emit_op(opcode.Pop)
    }
    // [src] -> [src, key, obj, src] -> GetField -> [v, key, obj, src] -> PutElem -> [src]
    ComputedMember(object:, key:) -> {
      let e = emit_op(e, opcode.Dup)
      use e <- result.try(emit_expr(e, object))
      let e = emit_op(e, opcode.Swap)
      use e <- result.map(emit_expr(e, key))
      e
      |> emit_op(opcode.Swap)
      |> emit_ir(IrGetField(name))
      |> emit_op(opcode.PutElem)
      |> emit_op(opcode.Pop)
    }
    // identifier/pattern/default/super targets: GetV first is spec-correct
    SuperMember(..) | PlainTarget(_) -> {
      let e = emit_op(e, opcode.Dup)
      let e = emit_ir(e, IrGetField(name))
      emit_destructuring_assign(e, target)
    }
  }
}

// entry [key, src, src, ..keys]
fn emit_elem_key_assign(
  e: Emitter,
  value: ast.Expression,
  has_rest has_rest: Bool,
  excluded_key_count excluded_key_count: Int,
) -> Result(#(Int, Emitter), EmitError) {
  case has_rest {
    False -> {
      use e <- result.map(emit_elem_keyed_target(
        e,
        ast_util.unwrap_parens(value),
      ))
      #(excluded_key_count, e)
    }
    True -> {
      let e = emit_op(e, opcode.GetElemKeep)
      use e <- result.map(emit_destructuring_assign(e, value))
      #(excluded_key_count + 1, emit_keep_computed_key(e))
    }
  }
}

// entry [key, src, src]; exit [src]; lref before GetV for member targets
fn emit_elem_keyed_target(
  e: Emitter,
  target: ast.Expression,
) -> Result(Emitter, EmitError) {
  case classify_assign_target(target) {
    // [key, srcd, src] -> tobj, unrot3 -> GetElem -> [v, tobj, src] -> PutField
    StaticMember(object:, prop:) -> {
      use e <- result.map(emit_expr(e, object))
      e
      |> emit_unrot3
      |> emit_op(opcode.GetElem)
      |> emit_put_field(prop)
      |> emit_op(opcode.Pop)
    }
    // tobj, unrot3, tkey, unrot3 -> GetElem -> [v, tkey, tobj, src] -> PutElem
    ComputedMember(object:, key:) -> {
      use e <- result.try(emit_expr(e, object))
      let e = emit_unrot3(e)
      use e <- result.map(emit_expr(e, key))
      e
      |> emit_unrot3
      |> emit_op(opcode.GetElem)
      |> emit_op(opcode.PutElem)
      |> emit_op(opcode.Pop)
    }
    SuperMember(..) -> {
      let e = emit_op(e, opcode.GetElem)
      emit_destructuring_assign(e, target)
    }
    PlainTarget(bare) ->
      case bare {
        ast.AssignmentExpression(_, ast.Assign, left, default_expr) as assign -> {
          let left_target = classify_assign_target(left)
          case left_target {
            StaticMember(..) | ComputedMember(..) ->
              emit_elem_keyed_member_default(e, left_target, default_expr)
            SuperMember(..) | PlainTarget(_) -> {
              let e = emit_op(e, opcode.GetElem)
              emit_destructuring_assign(e, assign)
            }
          }
        }
        other -> {
          let e = emit_op(e, opcode.GetElem)
          emit_destructuring_assign(e, other)
        }
      }
  }
}

// entry [key, src, src]; exit [src]
fn emit_elem_keyed_member_default(
  e: Emitter,
  target: AssignTarget,
  default_expr: ast.Expression,
) -> Result(Emitter, EmitError) {
  use #(put, e) <- result.try(case target {
    StaticMember(object:, prop:) -> {
      use e <- result.map(emit_expr(e, object))
      let e = emit_unrot3(e)
      #(emit_put_field(_, prop), emit_op(e, opcode.GetElem))
    }
    ComputedMember(object:, key:) -> {
      use e <- result.try(emit_expr(e, object))
      let e = emit_unrot3(e)
      use e <- result.map(emit_expr(e, key))
      let e = emit_unrot3(e)
      #(emit_op(_, opcode.PutElem), emit_op(e, opcode.GetElem))
    }
    SuperMember(..) | PlainTarget(_) -> Error(NonMemberDefaultTarget)
  })
  use e <- result.map(emit_default_if_undefined(e, default_expr, None))
  emit_op(put(e), opcode.Pop)
}

// [a, b, c, ..] -> [b, c, a, ..]
fn emit_unrot3(e: Emitter) -> Emitter {
  e
  |> emit_op(opcode.Rot3)
  |> emit_op(opcode.Rot3)
}

// None for computed or bigint keys; numbers use js_format_float
fn object_prop_key_name(key: ast.PropertyName) -> Option(String) {
  case key {
    ast.IdentifierName(name:, ..) | ast.PrivateName(name:, ..) -> Some(name)
    ast.StringName(value: s, ..) -> Some(s)
    ast.NumberName(value: ast.FiniteNumber(f), ..) ->
      Some(rt_val.js_format_float(f))
    ast.NumberName(value: ast.InfiniteNumber, ..) -> Some("Infinity")
    ast.BigIntName(..) | ast.ComputedName(..) -> None
  }
}

// no user code can run while this target is bound
fn binds_silently(
  e: Emitter,
  pattern: ast.Pattern,
  binding_kind: BindingKind,
) -> Bool {
  case pattern, binding_kind {
    ast.IdentifierPattern(..), LetBinding
    | ast.IdentifierPattern(..), ConstBinding
    -> True
    ast.IdentifierPattern(name, ..), _ -> is_plain_local(e, name)
    _, _ -> False
  }
}

fn assigns_silently(e: Emitter, target: ast.Expression) -> Bool {
  case target {
    ast.Identifier(name:, ..) -> is_plain_local(e, name)
    _ -> False
  }
}

fn is_plain_local(e: Emitter, name: String) -> Bool {
  case resolve(e, name) {
    scope.Plain(scope.Local(..)) -> True
    _ -> False
  }
}

// silent targets read a plain array's elements up front; general runs otherwise
fn unpacking_plain_array(
  e: Emitter,
  elements: List(Option(el)),
  silent: fn(el) -> Bool,
  emit_one: fn(Emitter, el) -> Result(Emitter, EmitError),
  general: fn(Emitter) -> Result(Emitter, EmitError),
) -> Result(Emitter, EmitError) {
  let all_silent =
    list.all(elements, fn(el) { option.map(el, silent) |> option.unwrap(True) })
  use <- bool.lazy_guard(!all_silent || elements == [], fn() { general(e) })
  let #(miss, e) = fresh_label(e)
  let #(done, e) = fresh_label(e)
  let e = emit_ir(e, IrUnpackArray(list.length(elements), miss))
  use e <- result.try(
    list.try_fold(elements, e, fn(e, el) {
      case el {
        Some(el) -> emit_one(e, el)
        None -> Ok(emit_op(e, opcode.Pop))
      }
    }),
  )
  let e = e |> emit_ir(IrJump(done)) |> emit_ir(IrLabel(miss))
  use e <- result.map(general(e))
  emit_ir(e, IrLabel(done))
}

// GetIterator, run elements under a close-on-throw guard, close unless rest drained
fn with_iterator_scaffold(
  e: Emitter,
  emit_elements: fn(Emitter, LabelId) -> Result(#(Bool, Emitter), EmitError),
) -> Result(Emitter, EmitError) {
  let #(close_throw, e) = fresh_label(e)
  let #(done_label, e) = fresh_label(e)
  // PushTry right after so unwind leaves [thrown, iter, ..]
  let e = emit_op(e, opcode.GetIterator)
  let e = emit_ir(e, IrPushTry(close_throw, IterCloseGuard))
  use #(rested, e) <- result.map(emit_elements(e, close_throw))
  let e = case rested {
    True -> emit_ir(e, IrJump(done_label))
    False ->
      // [[Done]] not tracked here, so this also closes exhausted user iterators
      e
      |> emit_op(opcode.PopTry)
      |> emit_op(opcode.IteratorClose)
      |> emit_ir(IrJump(done_label))
  }
  // [thrown, iter, ..]: close then rethrow the original
  let e = emit_ir(e, IrLabel(close_throw))
  let e = emit_op(e, opcode.IteratorCloseThrow)
  emit_ir(e, IrLabel(done_label))
}

// emit_one returns True when a rest element consumed the iterator
fn emit_array_pattern_elements(
  e: Emitter,
  elements: List(Option(el)),
  emit_one: fn(Emitter, el) -> Result(#(Bool, Emitter), EmitError),
) -> Result(#(Bool, Emitter), EmitError) {
  case elements {
    [] -> Ok(#(False, e))
    [None, ..rest] -> {
      let e =
        e
        |> emit_op(opcode.IteratorNext)
        |> emit_op(opcode.Pop)
        |> emit_op(opcode.Pop)
      emit_array_pattern_elements(e, rest, emit_one)
    }
    [Some(el), ..rest] -> {
      use #(rested, e) <- result.try(emit_one(e, el))
      case rested {
        True -> Ok(#(True, e))
        False -> emit_array_pattern_elements(e, rest, emit_one)
      }
    }
  }
}

fn emit_array_elements(
  e: Emitter,
  elements: List(Option(ast.Pattern)),
  binding_kind: BindingKind,
) -> Result(#(Bool, Emitter), EmitError) {
  use e, el <- emit_array_pattern_elements(e, elements)
  case el {
    // pop F_body before draining: no close on any later throw
    ast.RestElement(argument:) -> {
      let e = e |> emit_op(opcode.PopTry) |> emit_iterator_rest
      use e <- result.map(emit_destructuring_bind(e, argument, binding_kind))
      #(True, e)
    }
    pattern -> {
      let e = e |> emit_op(opcode.IteratorNext) |> emit_op(opcode.Pop)
      use e <- result.map(emit_destructuring_bind(e, pattern, binding_kind))
      #(False, e)
    }
  }
}

fn emit_logical_assign(
  e: Emitter,
  op: ast.LogicalOp,
  lhs: ast.Expression,
  right: ast.Expression,
) -> Result(Emitter, EmitError) {
  case classify_assign_target(lhs) {
    SuperMember(..) ->
      Error(UnsupportedFeature("logical assignment to a super property"))
    StaticMember(..) as target -> {
      use #(put, e) <- result.try(emit_member_get_keep(e, target))
      emit_logical_assign_member(e, op, right, put, put_arg_count: 1)
    }
    ComputedMember(..) as target -> {
      use #(put, e) <- result.try(emit_member_get_keep(e, target))
      emit_logical_assign_member(e, op, right, put, put_arg_count: 2)
    }
    PlainTarget(ast.Identifier(name:, ..)) -> {
      let #(end_label, e) = fresh_label(e)
      with_identifier_read_write(e, name, fn(e) {
        let e = emit_short_circuit_test(e, op, end_label)
        emit_named_expr(e, right, name)
      })
      |> result.map(emit_ir(_, IrLabel(end_label)))
    }
    PlainTarget(_) -> Error(UnsupportedFeature("logical assignment target"))
  }
}

// entry [old, ..put-args]; put_arg_count slots dropped on short-circuit
fn emit_logical_assign_member(
  e: Emitter,
  op: ast.LogicalOp,
  right: ast.Expression,
  put: fn(Emitter) -> Emitter,
  put_arg_count put_arg_count: Int,
) -> Result(Emitter, EmitError) {
  let #(short_label, e) = fresh_label(e)
  let #(end_label, e) = fresh_label(e)
  let e = emit_short_circuit_test(e, op, short_label)
  use e <- result.map(emit_expr(e, right))
  e
  |> put
  |> emit_ir(IrJump(end_label))
  |> emit_ir(IrLabel(short_label))
  |> emit_drop_under_top(put_arg_count)
  |> emit_ir(IrLabel(end_label))
}

// jump to `to` when truthiness == jump_when, without materialising the boolean
fn emit_test(
  e: Emitter,
  expr: ast.Expression,
  jump_when jump_when: Bool,
  to target: LabelId,
) -> Result(Emitter, EmitError) {
  case expr {
    ast.ParenthesizedExpression(_, inner) ->
      emit_test(e, inner, jump_when:, to: target)
    ast.UnaryExpression(_, ast.LogicalNot, arg) ->
      emit_test(e, arg, jump_when: !jump_when, to: target)
    ast.LogicalExpression(_, ast.LogicalAnd as op, left, right)
    | ast.LogicalExpression(_, ast.LogicalOr as op, left, right) -> {
      let left_short_circuits_when = op == ast.LogicalOr
      let #(skip, e) = fresh_label(e)
      let left_target = case left_short_circuits_when == jump_when {
        True -> target
        False -> skip
      }
      use e <- result.try(emit_test(
        e,
        left,
        jump_when: left_short_circuits_when,
        to: left_target,
      ))
      use e <- result.map(emit_test(e, right, jump_when:, to: target))
      emit_ir(e, IrLabel(skip))
    }
    // == null holds exactly for null or undefined
    ast.BinaryExpression(_, ast.Equal as op, left, right)
    | ast.BinaryExpression(_, ast.NotEqual as op, left, right) -> {
      let jump_when_nullish = { op == ast.Equal } == jump_when
      case nullish_literal(left), nullish_literal(right) {
        True, _ -> emit_nullish_test(e, right, jump_when_nullish, target)
        _, True -> emit_nullish_test(e, left, jump_when_nullish, target)
        False, False -> emit_value_test(e, expr, jump_when, target)
      }
    }
    _ ->
      case const_fold.literal_truthy(expr) {
        Some(truthy) if truthy == jump_when -> Ok(emit_ir(e, IrJump(target)))
        Some(_) -> Ok(e)
        None -> emit_value_test(e, expr, jump_when, target)
      }
  }
}

fn emit_value_test(
  e: Emitter,
  expr: ast.Expression,
  jump_when jump_when: Bool,
  target target: LabelId,
) -> Result(Emitter, EmitError) {
  use e <- result.map(emit_expr(e, expr))
  case jump_when {
    False -> emit_ir(e, IrJumpIfFalse(target))
    True -> emit_ir(e, IrJumpIfTrue(target))
  }
}

fn nullish_literal(expr: ast.Expression) -> Bool {
  case expr {
    ast.NullLiteral(_) | ast.UndefinedExpression(_) -> True
    _ -> False
  }
}

fn emit_nullish_test(
  e: Emitter,
  operand: ast.Expression,
  jump_when_nullish jump_when_nullish: Bool,
  target target: LabelId,
) -> Result(Emitter, EmitError) {
  use e <- result.map(emit_expr(e, operand))
  case jump_when_nullish {
    True -> emit_ir(e, IrJumpIfNullish(target))
    False -> emit_ir(e, IrJumpIfNotNullish(target))
  }
}

// jumps to short_label with the value kept when the op short-circuits, else
// drops the value
fn emit_short_circuit_test(
  e: Emitter,
  op: ast.LogicalOp,
  short_label: LabelId,
) -> Emitter {
  emit_ir(e, case op {
    ast.LogicalAnd -> opcode.IrJumpIfFalseOrPop(short_label)
    ast.LogicalOr -> opcode.IrJumpIfTrueOrPop(short_label)
    ast.NullishCoalescing -> opcode.IrJumpIfNotNullishOrPop(short_label)
  })
}

fn compile_class(
  e: Emitter,
  binding_name: Option(String),
  display_name: Option(String),
  super_class: Option(ast.Expression),
  body: List(ast.ClassElement),
) -> Result(Emitter, EmitError) {
  // class bodies are always strict; restore on exit
  let saved_strict = e.function.strict
  let saved_private_env = e.function.private_env
  let private_names = ast_util.class_private_names(body)
  let e =
    Emitter(
      ..e,
      function: Function(
        ..e.function,
        strict: True,
        private_env: list.append(private_names, e.function.private_env),
      ),
    )
  // class scope slot layout must match ast_util.class_body_bindings
  let #(save, e) = enter_scope(e, in_block: e.place.in_block)
  // mint private names now; inner name bound after elements so [C] = 1 hits tdz
  let e =
    list.fold(private_names, e, fn(e, pname) {
      e |> emit_op(opcode.NewPrivateName(pname)) |> emit_var_init(pname)
    })
  let element_keys = ast_util.computed_element_keys(body)
  use #(static_init_idx, e) <- result.map(compile_class_body(
    e,
    display_name,
    super_class,
    body,
    element_keys,
  ))
  // bind inner name after element keys, before static elements
  let e = case binding_name {
    Some(n) -> e |> emit_op(opcode.Dup) |> emit_var_init(n)
    None -> e
  }
  let e = emit_call_static_init(e, static_init_idx)
  let e = leave_scope(e, save)
  Emitter(
    ..e,
    function: Function(
      ..e.function,
      strict: saved_strict,
      private_env: saved_private_env,
    ),
  )
}

// exit stack [ctor]; static-init child returned, emitted after inner-name binding
fn compile_class_body(
  e: Emitter,
  name: Option(String),
  super_class: Option(ast.Expression),
  body: List(ast.ClassElement),
  computed_keys: List(#(Int, ast.Expression)),
) -> Result(#(Option(Int), Emitter), EmitError) {
  let ast_util.ClassBodyParts(
    constructor: ctor_method,
    instance_methods:,
    static_methods:,
    instance_fields:,
    static_elements:,
  ) = ast_util.classify_class_body(body)

  let #(ctor_params, ctor_body, synth_super_forward) = case ctor_method {
    Some(ast_util.ClassMethodElement(
      fun: ast.FunctionLiteral(params:, body:, ..),
      ..,
    )) -> #(params, body, False)
    None -> #([], default_ctor_body(super_class), option.is_some(super_class))
  }

  let inits =
    list.append(
      private_method_inits(instance_methods),
      field_inits(instance_fields),
    )
  let how = case list.all(inits, is_plain_init) {
    True -> InPlace(inits)
    False -> ByCall
  }
  let is_derived = option.is_some(super_class)
  let field_init = case inits, is_derived {
    [], _ -> NoFieldInit
    _, True -> FieldInitAfterSuper(how)
    _, False -> FieldInitAtStart(how)
  }
  // instance fields compile into one init fn bound to <class_fields_init>. A
  // super() in an arrow or an eval goes by that
  use #(init_idx, e) <- result.try(case field_init {
    FieldInitAtStart(InPlace(..)) -> Ok(#(None, skip_child_fn(e)))
    _ -> compile_class_init_fn(e, inits)
  })
  use #(child, e) <- result.try(compile_function_now(
    Emitter(
      ..e,
      function: Function(
        ..e.function,
        in_implicit_derived_ctor: synth_super_forward,
      ),
    ),
    name,
    ctor_params,
    StmtsBody(ctor_body),
    shape: ClassCtor(is_derived:, field_init:),
  ))
  let e =
    Emitter(
      ..e,
      function: Function(..e.function, in_implicit_derived_ctor: False),
    )
  let #(ctor_idx, e) = add_child(e, child)

  use e <- result.try(case super_class {
    Some(parent_expr) -> {
      // [parent] -> [parent, ctor] -> SetupDerivedClass -> [ctor]
      use e <- result.map(emit_expr(e, parent_expr))
      e
      |> emit_op(opcode.MakeClosure(ctor_idx))
      |> emit_op(opcode.SetupDerivedClass)
    }
    None ->
      // base ctor home object is ctor.prototype (§15.7.14 step 12)
      Ok(
        e
        |> emit_op(opcode.MakeClosure(ctor_idx))
        |> emit_op(opcode.Dup)
        |> emit_ir(IrGetField("prototype"))
        |> emit_op(opcode.Swap)
        |> emit_op(opcode.MakeMethod)
        |> emit_op(opcode.Swap)
        |> emit_op(opcode.Pop),
      )
  })

  // computed element keys evaluated once here, in source order, into stash consts
  use e <- result.try(
    list.try_fold(computed_keys, e, fn(e, pair) {
      let #(idx, key) = pair
      use e <- result.map(emit_expr(e, key))
      e
      |> emit_op(opcode.ToPropertyKey)
      |> emit_var_init(ast_util.computed_field_const(idx))
    }),
  )

  use e <- result.try(emit_class_methods(
    e,
    instance_methods,
    on_prototype: True,
  ))
  use e <- result.try(emit_class_methods(e, static_methods, on_prototype: False))

  // after methods so the init fn's home object sees them
  let e = emit_attach_field_init(e, init_idx)
  use #(static_init_idx, e) <- result.map(compile_class_init_fn(
    e,
    static_inits(static_elements),
  ))

  #(static_init_idx, e)
}

fn default_ctor_body(
  super_class: Option(ast.Expression),
) -> List(ast.StmtWithLine) {
  case super_class {
    None -> []
    Some(heritage) -> {
      let span = heritage.span
      [
        ast.StmtWithLine(
          0,
          ast.ExpressionStatement(
            expression: ast.CallExpression(
              span:,
              callee: ast.SuperExpression(span:),
              arguments: [
                ast.SpreadElement(
                  span:,
                  argument: ast.Identifier(span:, name: "arguments"),
                ),
              ],
            ),
            directive: None,
          ),
        ),
      ]
    }
  }
}

// [[Initializer]] fn: this = instance or ctor; Some when non-empty
fn compile_class_init_fn(
  e: Emitter,
  inits: List(FieldInit),
) -> Result(#(Option(Int), Emitter), EmitError) {
  case inits {
    [] -> Ok(#(None, e))
    _ -> {
      use #(child, e) <- result.map(compile_function_now(
        e,
        None,
        [],
        FieldInitsBody(inits),
        shape: ClassInitFn,
      ))
      let #(idx, e) = add_child(e, child)
      #(Some(idx), e)
    }
  }
}

// for a function that nothing will call
fn skip_child_fn(e: Emitter) -> Emitter {
  let assert [_, ..rest] = e.made.child_fn_cursor
  Emitter(..e, made: Made(..e.made, child_fn_cursor: rest))
}

// without fields write undefined so the const is not tdz
fn emit_attach_field_init(e: Emitter, init_idx: Option(Int)) -> Emitter {
  case init_idx {
    None -> push_const(e, mk_undefined())
    Some(idx) ->
      e
      |> emit_op(opcode.Dup)
      |> emit_ir(IrGetField("prototype"))
      |> emit_op(opcode.MakeClosure(idx))
      |> emit_op(opcode.MakeMethod)
      |> emit_op(opcode.Swap)
      |> emit_op(opcode.Pop)
  }
  |> emit_var_init(class_fields_init)
}

// [ctor] -> [target] for body -> [ctor]
fn with_method_target(
  e: Emitter,
  on_prototype on_prototype: Bool,
  body body: fn(Emitter) -> Result(Emitter, EmitError),
) -> Result(Emitter, EmitError) {
  let e = emit_op(e, opcode.Dup)
  let e = case on_prototype {
    True -> emit_ir(e, IrGetField("prototype"))
    False -> e
  }
  use e <- result.map(body(e))
  emit_op(e, opcode.Pop)
}

// §10.2.9 SetFunctionName prefix for accessors
fn method_display_name(kind: ast.MethodKind, name: String) -> String {
  case kind {
    ast.GetterMethod -> "get " <> name
    ast.SetterMethod -> "set " <> name
    ast.PlainMethod | ast.ConstructorMethod -> name
  }
}

// [fn, #name, target] -> [target]
fn private_define_op(kind: ast.MethodKind) -> opcode.Op {
  case kind {
    ast.GetterMethod -> opcode.DefinePrivateAccessor(opcode.Getter)
    ast.SetterMethod -> opcode.DefinePrivateAccessor(opcode.Setter)
    ast.PlainMethod | ast.ConstructorMethod -> opcode.DefinePrivateMethod
  }
}

// constructor already stripped by classify_class_body
fn emit_class_methods(
  e: Emitter,
  methods: List(ast_util.ClassMethodElement),
  on_prototype on_prototype: Bool,
) -> Result(Emitter, EmitError) {
  use e, method <- list.try_fold(methods, e)
  let ast_util.ClassMethodElement(body_index:, key:, fun:, kind:) = method
  use e <- with_method_target(e, on_prototype)
  case key {
    // instance private methods: closure stashed now, installed per instance by field init
    ast.PrivateName(name:, ..) -> {
      let display_name = method_display_name(kind, name)
      use e <- result.map(emit_method_value(e, fun, Some(display_name)))
      let e = emit_op(e, opcode.MakeMethod)
      case on_prototype {
        True -> emit_var_init(e, ast_util.private_fn_const(kind, name))
        False ->
          emit_var_get(e, name)
          |> emit_op(opcode.Swap)
          |> emit_op(private_define_op(kind))
      }
    }
    ast.IdentifierName(name:, ..) | ast.StringName(value: name, ..) -> {
      let display_name = method_display_name(kind, name)
      use e <- result.map(emit_method_value(e, fun, Some(display_name)))
      case kind {
        ast.GetterMethod ->
          emit_ir(e, IrDefineAccessor(name, opcode.Getter, enumerable: False))
        ast.SetterMethod ->
          emit_ir(e, IrDefineAccessor(name, opcode.Setter, enumerable: False))
        ast.PlainMethod | ast.ConstructorMethod ->
          emit_ir(e, IrDefineMethod(name))
      }
    }
    // function name left None: SetFunctionName from runtime keys not implemented
    ast.NumberName(..) | ast.BigIntName(..) | ast.ComputedName(..) -> {
      use e <- result.try(emit_class_element_key(e, key, body_index))
      use e <- result.map(emit_method_value(e, fun, None))
      case kind {
        ast.GetterMethod ->
          emit_op(
            e,
            opcode.DefineAccessorComputed(opcode.Getter, enumerable: False),
          )
        ast.SetterMethod ->
          emit_op(
            e,
            opcode.DefineAccessorComputed(opcode.Setter, enumerable: False),
          )
        ast.PlainMethod | ast.ConstructorMethod ->
          emit_op(e, opcode.DefineMethodComputed)
      }
    }
  }
}

// computed keys read back from the stash const, never re-evaluated
fn emit_class_element_key(
  e: Emitter,
  key: ast.PropertyName,
  body_index: Int,
) -> Result(Emitter, EmitError) {
  case key {
    ast.ComputedName(..) ->
      Ok(emit_var_get(e, ast_util.computed_field_const(body_index)))
    ast.IdentifierName(..)
    | ast.StringName(..)
    | ast.NumberName(..)
    | ast.BigIntName(..)
    | ast.PrivateName(..) -> emit_property_key(e, key)
  }
}

fn emit_call_static_init(e: Emitter, init_idx: Option(Int)) -> Emitter {
  case init_idx {
    None -> e
    Some(idx) ->
      e
      |> emit_op(opcode.Dup)
      |> emit_op(opcode.MakeClosure(idx))
      |> emit_op(opcode.MakeMethod)
      |> emit_op(opcode.CallMethod(0))
      |> emit_op(opcode.Pop)
  }
}

// private methods install before field initializers run
fn private_method_inits(
  methods: List(ast_util.ClassMethodElement),
) -> List(FieldInit) {
  use m <- list.filter_map(methods)
  case m.key {
    ast.PrivateName(name:, ..) ->
      Ok(PrivateMethodInit(
        name:,
        closure_const: ast_util.private_fn_const(m.kind, name),
        kind: m.kind,
      ))
    ast.IdentifierName(..)
    | ast.StringName(..)
    | ast.NumberName(..)
    | ast.BigIntName(..)
    | ast.ComputedName(..) -> Error(Nil)
  }
}

fn field_inits(fields: List(ast_util.ClassFieldElement)) -> List(FieldInit) {
  use field <- list.map(fields)
  field_init_of(field)
}

fn field_init_of(field: ast_util.ClassFieldElement) -> FieldInit {
  let ast_util.ClassFieldElement(body_index:, key:, value:) = field
  let init =
    option.unwrap(value, ast.UndefinedExpression(ast.property_name_span(key)))
  case key {
    ast.PrivateName(name:, ..) -> PrivateFieldInit(name:, init:)
    ast.IdentifierName(name:, ..) | ast.StringName(value: name, ..) ->
      NamedFieldInit(name:, init:)
    ast.NumberName(value: n, ..) -> NumericFieldInit(value: n, init:)
    ast.BigIntName(value: i, ..) -> BigIntFieldInit(value: i, init:)
    ast.ComputedName(..) ->
      ComputedFieldInit(
        key_const: ast_util.computed_field_const(body_index),
        init:,
      )
  }
}

// whether a field can be made anywhere that `this` is the object
fn is_plain_init(field: FieldInit) -> Bool {
  case field {
    NamedFieldInit(init:, ..)
    | NumericFieldInit(init:, ..)
    | BigIntFieldInit(init:, ..) -> is_plain_data(init)
    PrivateMethodInit(..)
    | PrivateFieldInit(..)
    | ComputedFieldInit(..)
    | StaticBlockInit(..) -> False
  }
}

// whether an expression has no names or functions in it, and nothing that could
// throw
fn is_plain_data(expr: ast.Expression) -> Bool {
  case expr {
    ast.NumberLiteral(..)
    | ast.BigIntLiteral(..)
    | ast.StringLiteral(..)
    | ast.BooleanLiteral(..)
    | ast.NullLiteral(..)
    | ast.UndefinedExpression(..)
    | ast.ConstantArray(..)
    | ast.UnaryExpression(
        operator: ast.Negate,
        argument: ast.NumberLiteral(..),
        ..,
      )
    | ast.TemplateLiteral(parts: ast.TemplateParts(tail: [], ..), ..) -> True
    ast.ArrayExpression(elements:, ..) ->
      list.all(elements, fn(element) {
        option.map(element, is_plain_data) |> option.unwrap(True)
      })
    ast.ObjectExpression(properties:, ..) ->
      list.all(properties, fn(property) {
        case property {
          ast.InitProperty(key: ast.IdentifierName(..), value:, ..)
          | ast.InitProperty(key: ast.StringName(..), value:, ..) ->
            is_plain_data(value)
          _ -> False
        }
      })
    _ -> False
  }
}

fn static_inits(elements: List(ast_util.StaticElement)) -> List(FieldInit) {
  use elem <- list.map(elements)
  case elem {
    ast_util.StaticFieldElement(field) -> field_init_of(field)
    ast_util.StaticBlockElement(body) -> StaticBlockInit(body)
  }
}

// stack-neutral: push this, define, pop
fn emit_field_init(e: Emitter, fi: FieldInit) -> Result(Emitter, EmitError) {
  case fi {
    // static block is an arrow iife, takes this from the wrapper
    StaticBlockInit(body:) -> {
      use e <- result.map(emit_expr(e, static_block_iife(body)))
      emit_op(e, opcode.Pop)
    }
    PrivateMethodInit(name:, closure_const:, kind:) -> {
      use e <- with_this_pushed(e)
      e
      |> emit_var_get(name)
      |> emit_var_get(closure_const)
      |> emit_op(private_define_op(kind))
      |> Ok
    }
    PrivateFieldInit(name:, init:) -> {
      use e <- with_this_pushed(e)
      let e = emit_var_get(e, name)
      use e <- result.map(emit_named_expr(e, init, name))
      emit_op(e, opcode.DefinePrivateField)
    }
    NamedFieldInit(name:, init:) -> {
      use e <- with_this_pushed(e)
      use e <- result.map(emit_named_expr(e, init, name))
      emit_ir(e, IrDefineField(name))
    }
    NumericFieldInit(value: n, init:) ->
      emit_computed_field_define(
        e,
        push_const(_, const_fold.number_const(n)),
        init,
      )
    ComputedFieldInit(key_const:, init:) ->
      emit_computed_field_define(e, emit_var_get(_, key_const), init)
    BigIntFieldInit(value: i, init:) ->
      emit_computed_field_define(e, push_const(_, mk_bigint(i)), init)
  }
}

// [this] -> [this, key, value] -> DefineFieldComputed
fn emit_computed_field_define(
  e: Emitter,
  emit_key: fn(Emitter) -> Emitter,
  init: ast.Expression,
) -> Result(Emitter, EmitError) {
  use e <- with_this_pushed(e)
  use e <- result.map(emit_expr(emit_key(e), init))
  emit_op(e, opcode.DefineFieldComputed)
}

// stack-neutral: [..] -> [this, ..] for body -> pop
fn with_this_pushed(
  e: Emitter,
  body: fn(Emitter) -> Result(Emitter, EmitError),
) -> Result(Emitter, EmitError) {
  use e <- result.map(body(emit_this_get(e)))
  emit_op(e, opcode.Pop)
}

fn static_block_iife(body: List(ast.StmtWithLine)) -> ast.Expression {
  ast.CallExpression(
    span: ast.no_span,
    callee: ast.ArrowFunctionExpression(
      span: ast.no_span,
      params: [],
      body: ast.ArrowBodyBlock(body),
      is_async: False,
    ),
    arguments: [],
  )
}
