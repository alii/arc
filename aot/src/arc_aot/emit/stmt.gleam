import arc/compiler/ast_util
import arc/compiler/name_id
import arc/compiler/scope.{
  type Binding, type ScopeId, CaptureBinding, ConstBinding, FnNameBinding,
  LetBinding, VarBinding,
}
import arc/parser/ast
import arc_aot/emit/anf
import arc_aot/emit/cps
import arc_aot/emit/expr
import arc_aot/emit/func
import arc_aot/emit/state.{
  type BarrierCleanup, type EmitError, type EmitResult, type Emitter, type Next,
  type NextWith,
}
import arc_aot/emit/try_finally
import carder/ir
import gleam/bit_array
import gleam/bool
import gleam/dict
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set

fn find_frame_carried(e: Emitter, ir_label: String) -> List(Int) {
  frame_carried_walk(e.frame_stack, ir_label)
}

fn frame_carried_walk(
  frames: List(state.Frame),
  ir_label: String,
) -> List(Int) {
  case frames {
    [] -> []
    [frame, ..rest] ->
      case frame {
        state.LoopFrame(ir_break:, ir_continue:, carried:, ..)
          if ir_break == ir_label || ir_continue == ir_label
        -> carried
        state.SwitchFrame(ir_break:, carried:, ..) if ir_break == ir_label ->
          carried
        state.LabeledBlockFrame(ir_break:, carried:, ..)
          if ir_break == ir_label
        -> carried
        _ -> frame_carried_walk(rest, ir_label)
      }
  }
}

fn carried_values(e: Emitter, slots: List(Int)) -> List(ir.Value) {
  list.map(slots, fn(slot) { ir.Var(state.get_slot_var(e, slot)) })
}

// carried_values for a jump, which may leave statements that hold slots in boxes
fn leaving_values(
  e: Emitter,
  slots: List(Int),
  done: List(ir.Value),
  k: NextWith(List(ir.Value)),
) -> EmitResult {
  case slots {
    [] -> k(list.reverse(done), e)
    [slot, ..rest] -> {
      let held = ir.Var(state.get_slot_var(e, slot))
      case state.in_region_box(e, slot) {
        False -> leaving_values(e, rest, [held, ..done], k)
        True -> {
          use v, e <- cps.host(e, "box_get", [held])
          leaving_values(e, rest, [v, ..done], k)
        }
      }
    }
  }
}

// leave_scope drops inner slot_vars; re-apply the carried names
fn leave_scope_carrying(
  e_inner: Emitter,
  save: state.ScopeSnapshot,
  carried: List(Int),
) -> Emitter {
  let inner_names = list.map(carried, state.get_slot_var(e_inner, _))
  let e = state.leave_scope(e_inner, save)
  use e, #(slot, name) <- list.fold(list.zip(carried, inner_names), e)
  state.set_slot_var(e, slot, name)
}

fn inline_cleanup(e: Emitter, cleanup: BarrierCleanup, k: Next) -> EmitResult {
  let abrupt = e.consts.false_
  case cleanup {
    state.FinallyBlock(body:, saved_scope:, child_fns:, escape: esc) -> {
      let carried = assigned_unboxed_slots_all(e, [ast.BlockStatement(body)])
      use #(f_tree, e) <- result.try(
        cps.with_done(e, fn(done, e) {
          use e <- try_finally.inline_finally(e, body, saved_scope, child_fns)
          done(ir.Values(carried_values(e, carried)), e)
        }),
      )
      use #(region, e) <- result.try(escaping(e, esc, carried, f_tree))
      rebind_after_block(e, carried, region, k)
    }
    state.IterClose(iter_var:, escape: esc) -> {
      let close =
        ir.Let(
          ["_"],
          ir.CallHost("js", "iter_close", [ir.Var(iter_var), abrupt]),
          ir.Values([]),
        )
      use #(region, e) <- result.try(escaping(e, esc, [], close))
      use tail <- state.map_tree(k(e))
      ir.Let([], region, tail)
    }
  }
}

fn escaping(
  e: Emitter,
  esc: state.Escape,
  carried: List(Int),
  body: ir.Expr,
) -> EmitResult {
  let #(handler, e) = state.escape_handler(e, esc)
  Ok(#(ir.Try(result: carried_types(carried), body:, handlers: [handler]), e))
}

fn inline_cleanups(
  e: Emitter,
  cleanups: List(BarrierCleanup),
  k: Next,
) -> EmitResult {
  case cleanups {
    [] -> k(e)
    [c, ..rest] -> inline_cleanup(e, c, fn(e) { inline_cleanups(e, rest, k) })
  }
}

// emits a break or continue
fn emit_jump(
  e: Emitter,
  target: Result(#(String, List(BarrierCleanup)), EmitError),
) -> EmitResult {
  use #(ir_label, cleanups) <- result.try(target)
  let frames = e.frame_stack
  use e <- inline_cleanups(e, cleanups)
  case machine_goto(e, ir_label) {
    Some(r) -> r
    None -> {
      use values, e <- leaving_values(e, find_frame_carried(e, ir_label), [])
      Ok(#(ir.Break(ir_label, values), e))
    }
  }
  |> keep_frames(frames)
}

fn keep_frames(r: EmitResult, frames: List(state.Frame)) -> EmitResult {
  use #(tree, e) <- result.map(r)
  #(tree, state.Emitter(..e, frame_stack: frames))
}

fn machine_goto(e: Emitter, ir_label: String) -> Option(EmitResult) {
  case e.machine_abrupt {
    Some(hooks) -> hooks.on_goto(e, ir_label)
    None -> None
  }
}

fn derived_return(
  e: Emitter,
  v: ir.Value,
  k: NextWith(ir.Value),
) -> EmitResult {
  case e.derived_ctor {
    False -> k(v, e)
    True -> {
      let #(tree, e) = anf.run(expr.derived_return_value(v), e)
      cps.let_(e, tree, k)
    }
  }
}

fn emit_return(e: Emitter, arg: Option(ast.Expression)) -> EmitResult {
  let with_value = fn(v: ir.Value, e: Emitter) {
    let frames = e.frame_stack
    use e <- inline_cleanups(e, list.flat_map(frames, state.cross_cleanups))
    use v, e <- derived_return(e, v)
    case e.machine_abrupt {
      Some(hooks) -> hooks.on_return(v, e)
      None -> Ok(#(ir.Return([v]), e))
    }
    |> keep_frames(frames)
  }
  case arg {
    None -> with_value(e.consts.undef, e)
    Some(ex) -> {
      use #(rhs, e) <- result.try(e.dispatch.emit_expr(e, ex))
      cps.let_(e, rhs, with_value)
    }
  }
}

fn expr_(e: Emitter, ex: ast.Expression, k: NextWith(ir.Value)) -> EmitResult {
  use #(tree, e) <- result.try(e.dispatch.emit_expr(e, ex))
  cps.let_(e, tree, k)
}

pub fn emit_stmts(
  e: Emitter,
  ss: List(ast.StmtWithLine),
  k: Next,
) -> EmitResult {
  case expr.prop_write_run(e, ss) {
    Some(#(run, rest)) -> {
      let #(tree, e) = anf.run(expr.emit_prop_write_run(run), e)
      use _, e <- cps.let_(e, tree)
      emit_stmts(e, rest, k)
    }
    None ->
      case ss {
        [] -> k(e)
        [located, ..rest] ->
          emit_stmt(e, located.statement, fn(e) { emit_stmts(e, rest, k) })
      }
  }
}

fn emit_stmt(e: Emitter, s: ast.Statement, k: Next) -> EmitResult {
  use e, k <- boxing_guarded_writes(e, s, k)
  case s {
    ast.EmptyStatement | ast.DebuggerStatement -> k(e)
    ast.ExpressionStatement(expression:, ..) ->
      expr_(e, expression, fn(_, e) { k(e) })
    ast.WithStatement(..) -> Error(state.UnsupportedFeature("with"))
    // already hoisted; only annex b §B.3.2.6 sloppy copy runs here
    ast.FunctionDeclaration(
      name: Some(ast.NamedBinding(name:, ..)),
      is_generator: False,
      is_async: False,
      ..,
    ) -> {
      let blocked =
        scope.get(e.scope_tree, e.cur_scope).annexb_blocked
        |> list.contains(name_id.of(name))
      case e.in_block && !e.strict && !blocked {
        True -> annexb_promote(e, name, k)
        False -> k(e)
      }
    }
    ast.FunctionDeclaration(..) -> k(e)
    ast.BlockStatement([]) -> k(e)

    ast.BreakStatement(label:) ->
      emit_jump(e, state.find_break_target(e, label))
    ast.ContinueStatement(label:) ->
      emit_jump(e, state.find_continue_target(e, label))
    ast.ReturnStatement(argument:) -> emit_return(e, argument)

    ast.BlockStatement(body:) -> emit_block(e, body, k)
    ast.VariableDeclaration(kind:, declarations:) ->
      emit_var_decl(e, kind, declarations, k)
    ast.IfStatement(condition:, consequent:, alternate:) ->
      emit_if(e, condition, consequent, alternate, k)
    ast.LabeledStatement(label:, body:) -> emit_labeled(e, label, body, k)
    ast.WhileStatement(condition:, body:) -> emit_while(e, condition, body, k)
    ast.DoWhileStatement(condition:, body:) ->
      emit_do_while(e, condition, body, k)
    ast.ForStatement(init:, condition:, update:, body:) ->
      emit_for_classic(e, init, condition, update, body, k)
    ast.ForInStatement(left:, right:, body:) ->
      emit_for_in(e, left, right, body, k)
    ast.ForOfStatement(left:, right:, body:, is_await:) ->
      case is_await {
        True ->
          Error(state.EarlySyntaxError("for await is only valid in async code"))
        False -> emit_for_of(e, left, right, body, k)
      }
    ast.SwitchStatement(discriminant:, cases:) ->
      emit_switch(e, discriminant, cases, k)
    ast.ThrowStatement(argument:) ->
      expr_(e, argument, fn(v, ef) {
        Ok(#(ir.Throw(ef.consts.exn_tag, [v]), ef))
      })
    ast.TryStatement(block:, tail:) -> emit_try(e, block, tail, k)
    ast.ClassDeclaration(name:, super_class:, body:) ->
      emit_class_decl(e, name, super_class, body, k)
  }
}

// a handler must see what its try wrote before the throw, which rebinding can't show,
// so those locals live in boxes for the statement. A loop boxes them once for all turns
fn boxing_guarded_writes(
  e: Emitter,
  s: ast.Statement,
  k: Next,
  emit: fn(Emitter, Next) -> EmitResult,
) -> EmitResult {
  let names = case s {
    ast.TryStatement(..)
    | ast.WhileStatement(..)
    | ast.DoWhileStatement(..)
    | ast.ForStatement(..)
    | ast.ForInStatement(..)
    | ast.ForOfStatement(..) -> guarded_names(s, [])
    _ -> []
  }
  case unboxed_slots_named(e, names) {
    [] -> emit(e, k)
    slots -> {
      use e <- cps.each(e, slots, _, box_slot)
      use e <- emit(e)
      cps.each(e, slots, k, unbox_slot)
    }
  }
}

fn box_slot(e: Emitter, slot: Int, k: Next) -> EmitResult {
  let held = ir.Var(state.get_slot_var(e, slot))
  let #(name, e) = state.fresh_slot_var(e, slot)
  let e =
    state.Emitter(
      ..state.set_slot_var(e, slot, name),
      region_boxed: set.insert(e.region_boxed, slot),
    )
  use body <- state.map_tree(k(e))
  ir.Let([name], ir.CallHost("js", "box_new", [held]), body)
}

fn unbox_slot(e: Emitter, slot: Int, k: Next) -> EmitResult {
  let box = ir.Var(state.get_slot_var(e, slot))
  let #(name, e) = state.fresh_slot_var(e, slot)
  let e =
    state.Emitter(
      ..state.set_slot_var(e, slot, name),
      region_boxed: set.delete(e.region_boxed, slot),
    )
  use body <- state.map_tree(k(e))
  ir.Let([name], ir.CallHost("js", "box_get", [box]), body)
}

// names written where a handler of the same statement could still observe them
fn guarded_names(s: ast.Statement, acc: List(String)) -> List(String) {
  let all = fn(ss: List(ast.StmtWithLine), acc) {
    list.fold(ss, acc, fn(acc, located) {
      guarded_names(located.statement, acc)
    })
  }
  case s {
    // what the catch clause writes flows on as usual
    ast.TryStatement(block:, tail: ast.TryCatch(handler:)) ->
      stmt_assigned_names(ast.BlockStatement(block), all(handler.body, acc))
    ast.TryStatement(..) -> stmt_assigned_names(s, acc)
    ast.BlockStatement(body:) -> all(body, acc)
    ast.IfStatement(consequent:, alternate:, ..) ->
      option.map(alternate, guarded_names(_, acc))
      |> option.unwrap(acc)
      |> guarded_names(consequent, _)
    ast.WhileStatement(body:, ..)
    | ast.DoWhileStatement(body:, ..)
    | ast.ForStatement(body:, ..)
    | ast.ForInStatement(body:, ..)
    | ast.ForOfStatement(body:, ..)
    | ast.LabeledStatement(body:, ..)
    | ast.WithStatement(body:, ..) -> guarded_names(body, acc)
    ast.SwitchStatement(cases:, ..) ->
      list.fold(cases, acc, fn(acc, c) { all(c.consequent, acc) })
    ast.EmptyStatement
    | ast.DebuggerStatement
    | ast.ExpressionStatement(..)
    | ast.VariableDeclaration(..)
    | ast.ReturnStatement(..)
    | ast.ThrowStatement(..)
    | ast.BreakStatement(..)
    | ast.ContinueStatement(..)
    | ast.FunctionDeclaration(..)
    | ast.ClassDeclaration(..) -> acc
  }
}

fn cur_scope_binding(e: Emitter, name: String) -> Binding {
  let assert Some(b) = scope.find(scope.get(e.scope_tree, e.cur_scope), name)
    as "aot/stmt: name missing from block-scope bindings"
  b
}

fn fold_body(
  e: Emitter,
  body: List(ast.StmtWithLine),
  next: Next,
) -> EmitResult {
  cps.each(e, body, then: next, with: fn(e, located, k) {
    emit_stmt(e, located.statement, k)
  })
}

fn emit_block(
  e: Emitter,
  body: List(ast.StmtWithLine),
  next: Next,
) -> EmitResult {
  case body {
    [] -> next(e)
    _ ->
      case ast_util.block_has_declarations(body) {
        False -> fold_body(e, body, next)
        True -> {
          let carried = assigned_unboxed_slots(e, ast.BlockStatement(body))
          let #(save, e) = state.enter_scope(e, in_block: True)
          let entered = e.cur_scope
          use e <- func.binding_prologue(e, e.cur_scope)
          use e <- func.hoist_fn_decls(e, body)
          case ast_util.has_using_decl(body) {
            False -> {
              use #(tree, e) <- result.map(
                fold_body(e, body, fn(ef) {
                  next(leave_scope_carrying(ef, save, carried))
                }),
              )
              #(tree, state.leave_scope_if_inside(e, entered, save))
            }
            True -> Error(state.UnsupportedFeature("using declaration"))
          }
        }
      }
  }
}

// annex b §B.3.1 function declaration as if clause
fn block_wrap_fn_decl(stmt: ast.Statement) -> ast.Statement {
  case stmt {
    ast.FunctionDeclaration(..) ->
      ast.BlockStatement([ast.StmtWithLine(0, stmt)])
    _ -> stmt
  }
}

// annex b §B.3.2.6 copy block function into var scope
fn annexb_promote(e: Emitter, name: String, k: Next) -> EmitResult {
  case annexb_find_source(e, e.cur_scope, name) {
    None -> k(e)
    Some(#(source, outside)) -> {
      let target = case annexb_find_target(e, outside, name) {
        None -> Some(scope.Global(name))
        Some(scope.Binding(kind: LetBinding, ..))
        | Some(scope.Binding(kind: ConstBinding, ..))
        | Some(scope.Binding(kind: FnNameBinding, ..)) -> None
        Some(scope.Binding(slot:, kind:, boxed:, declared_kind:)) ->
          Some(scope.Local(
            slot:,
            boxed: boxed || state.in_region_box(e, slot),
            kind:,
            declared_kind:,
          ))
      }
      case target {
        None -> k(e)
        Some(d) -> {
          let copy = {
            use v <- anf.then(read_binding(source))
            expr.emit_target_put(d, name, v)
          }
          let #(tree, e) = anf.run(copy, e)
          use _, e <- cps.let_(e, tree)
          k(e)
        }
      }
    }
  }
}

fn read_binding(b: Binding) -> anf.Build(ir.Value) {
  fn(e: Emitter, k) {
    let v = ir.Var(state.get_slot_var(e, b.slot))
    case b.boxed {
      True -> anf.host("box_get", [v])(e, k)
      False -> k(v, e)
    }
  }
}

fn scope_parent_in_fn(e: Emitter, id: ScopeId) -> Option(ScopeId) {
  case id == e.fn_scope {
    True -> None
    False -> scope.get(e.scope_tree, id).parent
  }
}

fn annexb_find_source(
  e: Emitter,
  from: ScopeId,
  name: String,
) -> Option(#(Binding, Option(ScopeId))) {
  let node = scope.get(e.scope_tree, from)
  case scope.find(node, name) {
    Some(b) -> Some(#(b, scope_parent_in_fn(e, from)))
    None ->
      case scope_parent_in_fn(e, from) {
        Some(parent) -> annexb_find_source(e, parent, name)
        None -> None
      }
  }
}

fn annexb_find_target(
  e: Emitter,
  from: Option(ScopeId),
  name: String,
) -> Option(Binding) {
  case from {
    None -> None
    Some(id) -> {
      let node = scope.get(e.scope_tree, id)
      case node.kind {
        scope.Catch -> annexb_find_target(e, scope_parent_in_fn(e, id), name)
        _ ->
          case scope.find(node, name) {
            None -> annexb_find_target(e, scope_parent_in_fn(e, id), name)
            Some(b) -> Some(b)
          }
      }
    }
  }
}

fn store_declared(
  e: Emitter,
  name: String,
  v: ir.Value,
  lexical lexical: Bool,
  k k: Next,
) -> EmitResult {
  case state.resolve(e, name) {
    scope.Plain(scope.Local(slot:, boxed:, ..)) -> {
      let e = case lexical {
        True ->
          state.Emitter(
            ..e,
            initialized_slots: set.insert(e.initialized_slots, slot),
          )
        False -> e
      }
      case boxed {
        True ->
          cps.host_unit(
            e,
            "box_set",
            [ir.Var(state.get_slot_var(e, slot)), v],
            k,
          )
        False -> {
          let #(n, e) = state.fresh_slot_var(e, slot)
          let e = case v {
            ir.Var(vn) ->
              case state.is_known_number(e, vn) {
                True -> state.mark_known_number(e, n)
                False -> e
              }
            _ -> e
          }
          use body <- state.map_tree(k(state.set_slot_var(e, slot, n)))
          ir.Let([n], ir.Values([v]), body)
        }
      }
    }
    scope.Plain(scope.Global(_)) ->
      case state.lookup_slotted_global(e, name) {
        Some(slot) ->
          cps.host_unit(
            e,
            "box_set",
            [ir.Var(state.get_slot_var(e, slot)), v],
            k,
          )
        None ->
          cps.host_unit(
            e,
            "global_set",
            [ir.ConstBinary(bit_array.from_string(name)), v],
            k,
          )
      }
    scope.Plain(scope.EvalEnv(_)) ->
      Error(state.UnsupportedFeature("direct eval"))
    scope.WithChain(..) -> Error(state.UnsupportedFeature("with"))
  }
}

fn emit_var_decl(
  e: Emitter,
  kind: ast.VariableKind,
  decls: List(ast.VariableDeclarator),
  next: Next,
) -> EmitResult {
  let mode = case kind {
    ast.Var -> state.BindVar
    ast.Let -> state.BindLet
    ast.Const | ast.Using | ast.AwaitUsing -> state.BindConst
  }
  let lexical = ast_util.is_lexical(kind)
  use e, decl, next <- cps.each(e, decls, then: next)
  let ast.VariableDeclarator(id: pat, init:) = decl
  case pat {
    ast.IdentifierPattern(name:, ..) ->
      case init {
        Some(init_expr) -> {
          use #(tree, e) <- result.try(e.dispatch.emit_expr_named(
            e,
            init_expr,
            Some(name),
          ))
          use v, e <- cps.let_(e, tree)
          store_declared(e, name, v, lexical, next)
        }
        None ->
          case lexical {
            True -> store_declared(e, name, e.consts.undef, lexical, next)
            False -> next(e)
          }
      }
    _ -> {
      let with_rhs = fn(v: ir.Value, e: Emitter) {
        use #(dtree, e) <- result.try(e.dispatch.emit_destructure(
          e,
          pat,
          v,
          mode,
        ))
        use _, e <- cps.let_(e, dtree)
        next(e)
      }
      case init {
        Some(init_expr) -> expr_(e, init_expr, with_rhs)
        None -> with_rhs(e.consts.undef, e)
      }
    }
  }
}

fn carried_params(
  e: Emitter,
  slots: List(Int),
) -> #(List(ir.LoopParam), Emitter) {
  let #(params, e) = {
    use #(acc, e), slot <- list.fold(slots, #([], e))
    let init = ir.Var(state.get_slot_var(e, slot))
    let #(name, e) = state.fresh_slot_var(e, slot)
    #([ir.LoopParam(name:, ty: ir.TTerm, init:), ..acc], e)
  }
  #(list.reverse(params), e)
}

fn carried_types(slots: List(Int)) -> List(ir.ValType) {
  list.map(slots, fn(_) { ir.TTerm })
}

fn enter_loop_body(
  e: Emitter,
  slots: List(Int),
  params: List(ir.LoopParam),
) -> Emitter {
  use e, #(slot, param) <- list.fold(list.zip(slots, params), e)
  state.set_slot_var(e, slot, param.name)
}

fn rebind_after_block(
  e: Emitter,
  slots: List(Int),
  rhs: ir.Expr,
  k: Next,
) -> EmitResult {
  let #(names, e) = {
    use #(names, e), slot <- list.fold(slots, #([], e))
    let #(n, e) = state.fresh_slot_var(e, slot)
    #([n, ..names], state.set_slot_var(e, slot, n))
  }
  let names = list.reverse(names)
  use body <- state.map_tree(k(e))
  ir.Let(names, rhs, body)
}

fn assigned_unboxed_slots(e: Emitter, s: ast.Statement) -> List(Int) {
  unboxed_slots_named(e, stmt_assigned_names(s, []))
}

fn unboxed_slots_named(e: Emitter, names: List(String)) -> List(Int) {
  use <- bool.guard(names == [], [])
  let bound_unboxed = fn(slot, boxed) {
    case boxed, dict.has_key(e.slot_vars, slot) {
      False, True -> Ok(slot)
      _, _ -> Error(Nil)
    }
  }
  let annexb = case e.strict {
    True -> []
    False -> state.fn_info(e).annexb_candidates
  }
  list.unique(names)
  |> list.flat_map(fn(name) {
    let plain = case state.resolve(e, name) {
      scope.Plain(scope.Local(slot:, boxed:, ..)) -> bound_unboxed(slot, boxed)
      _ -> Error(Nil)
    }
    let twin = case list.contains(annexb, name) {
      False -> Error(Nil)
      True ->
        case annexb_find_target(e, Some(e.cur_scope), name) {
          Some(scope.Binding(kind: VarBinding, slot:, boxed:, ..)) ->
            bound_unboxed(slot, boxed || state.in_region_box(e, slot))
          _ -> Error(Nil)
        }
    }
    result.values([plain, twin])
  })
  |> list.unique
  |> list.sort(int.compare)
}

fn assigned_unboxed_slots_all(
  e: Emitter,
  ss: List(ast.Statement),
) -> List(Int) {
  list.flat_map(ss, assigned_unboxed_slots(e, _))
  |> list.unique
  |> list.sort(int.compare)
}

fn load_invariant_callees(
  e: Emitter,
  callees: List(state.InvariantCallee),
  k: Next,
) -> EmitResult {
  case callees {
    [] -> k(e)
    [callee, ..rest] -> {
      let sv = ir.Var(state.get_slot_var(e, callee.slot))
      let go = fn(f, e) {
        use pair, e <- cps.host(e, "direct_callee", [f, e.consts.undef])
        load_invariant_callees(
          state.set_invariant_callee(e, callee, pair),
          rest,
          k,
        )
      }
      case callee {
        state.PlainSlot(_) -> go(sv, e)
        state.BoxedSlot(_) -> cps.host(e, "box_get", [sv], go)
      }
    }
  }
}

// todo: misses reassignment inside called functions
fn loop_invariant_callees(
  e: Emitter,
  body: ast.Statement,
  cond: Option(ast.Expression),
  upd: Option(ast.Expression),
  carried: List(Int),
) -> List(state.InvariantCallee) {
  let assigned =
    stmt_assigned_names(body, [])
    |> opt_expr_assigned_names(cond, _)
    |> opt_expr_assigned_names(upd, _)
  stmt_callee_names(body, [])
  |> opt_expr_callee_names(cond, _)
  |> opt_expr_callee_names(upd, _)
  |> list.unique
  |> list.filter_map(fn(name) {
    case state.resolve(e, name) {
      scope.Plain(scope.Local(slot:, boxed: False, ..)) ->
        case !list.contains(carried, slot) && dict.has_key(e.slot_vars, slot) {
          True -> Ok(state.PlainSlot(slot))
          False -> Error(Nil)
        }
      scope.Plain(scope.Local(slot:, boxed: True, ..)) ->
        case
          dict.has_key(e.slotted_globals, name)
          && dict.has_key(e.slot_vars, slot)
          && !list.contains(assigned, name)
        {
          True -> Ok(state.BoxedSlot(slot))
          False -> Error(Nil)
        }
      _ -> Error(Nil)
    }
  })
  |> list.unique
  |> list.sort(fn(a, b) { int.compare(a.slot, b.slot) })
}

fn stmt_callee_names(s: ast.Statement, acc: List(String)) -> List(String) {
  case s {
    ast.EmptyStatement
    | ast.DebuggerStatement
    | ast.BreakStatement(..)
    | ast.ContinueStatement(..)
    | // skip nested function bodies
      ast.FunctionDeclaration(..) -> acc
    ast.ClassDeclaration(super_class:, ..) ->
      opt_expr_callee_names(super_class, acc)
    ast.ExpressionStatement(expression:, ..) ->
      expr_callee_names(expression, acc)
    ast.BlockStatement(body:) -> stmts_callee_names(body, acc)
    ast.VariableDeclaration(declarations:, ..) -> {
      use acc, ast.VariableDeclarator(id:, init:) <- list.fold(
        declarations,
        acc,
      )
      pattern_callee_names(id, opt_expr_callee_names(init, acc))
    }
    ast.ReturnStatement(argument:) -> opt_expr_callee_names(argument, acc)
    ast.IfStatement(condition:, consequent:, alternate:) -> {
      let acc = expr_callee_names(condition, acc)
      let acc = stmt_callee_names(consequent, acc)
      case alternate {
        Some(a) -> stmt_callee_names(a, acc)
        None -> acc
      }
    }
    ast.ThrowStatement(argument:) -> expr_callee_names(argument, acc)
    ast.WhileStatement(condition:, body:)
    | ast.DoWhileStatement(condition:, body:) ->
      stmt_callee_names(body, expr_callee_names(condition, acc))
    ast.ForStatement(init:, condition:, update:, body:) -> {
      let acc = case init {
        Some(ast.ForInitExpression(ex)) -> expr_callee_names(ex, acc)
        Some(ast.ForInitDeclaration(declarations:, ..)) -> {
          use acc, d <- list.fold(declarations, acc)
          pattern_callee_names(d.id, opt_expr_callee_names(d.init, acc))
        }
        Some(ast.ForInitPattern(p)) -> pattern_callee_names(p, acc)
        None -> acc
      }
      let acc = opt_expr_callee_names(condition, acc)
      let acc = opt_expr_callee_names(update, acc)
      stmt_callee_names(body, acc)
    }
    ast.ForInStatement(left:, right:, body:)
    | ast.ForOfStatement(left:, right:, body:, ..) -> {
      let acc = case left {
        ast.ForInitExpression(ex) -> expr_callee_names(ex, acc)
        ast.ForInitDeclaration(declarations:, ..) -> {
          use acc, d <- list.fold(declarations, acc)
          pattern_callee_names(d.id, opt_expr_callee_names(d.init, acc))
        }
        ast.ForInitPattern(p) -> pattern_callee_names(p, acc)
      }
      stmt_callee_names(body, expr_callee_names(right, acc))
    }
    ast.SwitchStatement(discriminant:, cases:) -> {
      let acc = expr_callee_names(discriminant, acc)
      use acc, ast.SwitchCase(condition:, consequent:) <- list.fold(cases, acc)
      stmts_callee_names(consequent, opt_expr_callee_names(condition, acc))
    }
    ast.TryStatement(block:, tail:) -> {
      let acc = stmts_callee_names(block, acc)
      case tail {
        ast.TryCatch(ast.CatchClause(body:, ..)) ->
          stmts_callee_names(body, acc)
        ast.TryFinally(finalizer:) -> stmts_callee_names(finalizer, acc)
        ast.TryCatchFinally(ast.CatchClause(body:, ..), finalizer:) ->
          stmts_callee_names(finalizer, stmts_callee_names(body, acc))
      }
    }
    ast.LabeledStatement(body:, ..) -> stmt_callee_names(body, acc)
    ast.WithStatement(object:, body:) ->
      stmt_callee_names(body, expr_callee_names(object, acc))
  }
}

fn stmts_callee_names(
  ss: List(ast.StmtWithLine),
  acc: List(String),
) -> List(String) {
  use acc, s <- list.fold(ss, acc)
  stmt_callee_names(s.statement, acc)
}

fn opt_expr_callee_names(
  ex: Option(ast.Expression),
  acc: List(String),
) -> List(String) {
  case ex {
    Some(e) -> expr_callee_names(e, acc)
    None -> acc
  }
}

fn exprs_callee_names(
  exs: List(ast.Expression),
  acc: List(String),
) -> List(String) {
  list.fold(exs, acc, fn(acc, ex) { expr_callee_names(ex, acc) })
}

fn expr_callee_names(ex: ast.Expression, acc: List(String)) -> List(String) {
  case ex {
    ast.CallExpression(callee: ast.Identifier(name:, ..), arguments:, ..) ->
      exprs_callee_names(arguments, [name, ..acc])
    ast.CallExpression(callee:, arguments:, ..)
    | ast.OptionalCallExpression(callee:, arguments:, ..)
    | ast.NewExpression(callee:, arguments:, ..) ->
      exprs_callee_names(arguments, expr_callee_names(callee, acc))
    ast.FunctionExpression(..) | ast.ArrowFunctionExpression(..) -> acc
    ast.ClassExpression(super_class:, ..) ->
      opt_expr_callee_names(super_class, acc)
    ast.Identifier(..)
    | ast.NumberLiteral(..)
    | ast.BigIntLiteral(..)
    | ast.StringLiteral(..)
    | ast.BooleanLiteral(..)
    | ast.NullLiteral(..)
    | ast.UndefinedExpression(..)
    | ast.ThisExpression(..)
    | ast.SuperExpression(..)
    | ast.MetaProperty(..)
    | ast.RegExpLiteral(..)
    | ast.IntrinsicTemplateObject(..) -> acc
    ast.AssignmentExpression(left:, right:, ..)
    | ast.BinaryExpression(left:, right:, ..)
    | ast.LogicalExpression(left:, right:, ..) ->
      expr_callee_names(right, expr_callee_names(left, acc))
    ast.UnaryExpression(argument:, ..)
    | ast.UpdateExpression(argument:, ..)
    | ast.AwaitExpression(argument:, ..)
    | ast.SpreadElement(argument:, ..) -> expr_callee_names(argument, acc)
    ast.YieldExpression(argument:, ..) -> opt_expr_callee_names(argument, acc)
    ast.ParenthesizedExpression(expression:, ..) ->
      expr_callee_names(expression, acc)
    ast.ConditionalExpression(condition:, consequent:, alternate:, ..) ->
      expr_callee_names(
        alternate,
        expr_callee_names(consequent, expr_callee_names(condition, acc)),
      )
    ast.MemberExpression(object:, property:, ..)
    | ast.OptionalMemberExpression(object:, property:, ..) -> {
      let acc = expr_callee_names(object, acc)
      case property {
        ast.Bracket(expression:) -> expr_callee_names(expression, acc)
        ast.Dot(..) -> acc
      }
    }
    ast.SequenceExpression(expressions:, ..) ->
      exprs_callee_names(expressions, acc)
    ast.ArrayExpression(elements:, ..) -> {
      use acc, el <- list.fold(elements, acc)
      opt_expr_callee_names(el, acc)
    }
    ast.ObjectExpression(properties:, ..) -> {
      use acc, prop <- list.fold(properties, acc)
      case prop {
        ast.InitProperty(key:, value:, ..) ->
          expr_callee_names(value, prop_key_callee_names(key, acc))
        ast.MethodProperty(key:, ..) | ast.AccessorProperty(key:, ..) ->
          prop_key_callee_names(key, acc)
        ast.SpreadProperty(argument:) -> expr_callee_names(argument, acc)
      }
    }
    ast.TemplateLiteral(parts:, ..) ->
      exprs_callee_names(ast.template_expressions(parts), acc)
    ast.TaggedTemplateExpression(tag:, parts:, ..) ->
      exprs_callee_names(
        ast.template_expressions(parts),
        expr_callee_names(tag, acc),
      )
    ast.ImportExpression(source:, options:, ..) ->
      opt_expr_callee_names(options, expr_callee_names(source, acc))
  }
}

fn prop_key_callee_names(
  key: ast.PropertyName,
  acc: List(String),
) -> List(String) {
  case key {
    ast.ComputedName(expression:) -> expr_callee_names(expression, acc)
    _ -> acc
  }
}

fn pattern_callee_names(p: ast.Pattern, acc: List(String)) -> List(String) {
  case p {
    ast.IdentifierPattern(..) -> acc
    ast.ArrayPattern(elements:) -> {
      use acc, el <- list.fold(elements, acc)
      case el {
        Some(inner) -> pattern_callee_names(inner, acc)
        None -> acc
      }
    }
    ast.ObjectPattern(properties:) -> {
      use acc, prop <- list.fold(properties, acc)
      case prop {
        ast.PatternProperty(key:, value:, ..) ->
          pattern_callee_names(value, prop_key_callee_names(key, acc))
        ast.RestProperty(..) -> acc
      }
    }
    ast.AssignmentPattern(left:, right:) ->
      pattern_callee_names(left, expr_callee_names(right, acc))
    ast.RestElement(argument:) -> pattern_callee_names(argument, acc)
  }
}

fn stmt_assigned_names(s: ast.Statement, acc: List(String)) -> List(String) {
  case s {
    ast.EmptyStatement
    | ast.DebuggerStatement
    | ast.BreakStatement(..)
    | ast.ContinueStatement(..) -> acc
    ast.FunctionDeclaration(
      name: Some(ast.NamedBinding(name:, ..)),
      is_generator: False,
      is_async: False,
      ..,
    ) -> [name, ..acc]
    ast.FunctionDeclaration(..) -> acc
    ast.ClassDeclaration(super_class:, body:, ..) ->
      class_assigned_names(super_class, body, acc)
    ast.ExpressionStatement(expression:, ..) ->
      expr_assigned_names(expression, acc)
    ast.BlockStatement(body:) -> stmts_assigned_names(body, acc)
    ast.VariableDeclaration(kind:, declarations:) ->
      decls_assigned_names(kind, declarations, acc)
    ast.ReturnStatement(argument:) -> opt_expr_assigned_names(argument, acc)
    ast.IfStatement(condition:, consequent:, alternate:) -> {
      let acc = expr_assigned_names(condition, acc)
      let acc = stmt_assigned_names(consequent, acc)
      case alternate {
        Some(a) -> stmt_assigned_names(a, acc)
        None -> acc
      }
    }
    ast.ThrowStatement(argument:) -> expr_assigned_names(argument, acc)
    ast.WhileStatement(condition:, body:)
    | ast.DoWhileStatement(condition:, body:) ->
      stmt_assigned_names(body, expr_assigned_names(condition, acc))
    ast.ForStatement(init:, condition:, update:, body:) -> {
      let acc = case init {
        Some(fi) -> for_init_assigned_names(fi, acc)
        None -> acc
      }
      let acc = opt_expr_assigned_names(condition, acc)
      let acc = opt_expr_assigned_names(update, acc)
      stmt_assigned_names(body, acc)
    }
    ast.ForInStatement(left:, right:, body:)
    | ast.ForOfStatement(left:, right:, body:, ..) -> {
      let acc = for_init_assigned_names(left, acc)
      let acc = expr_assigned_names(right, acc)
      stmt_assigned_names(body, acc)
    }
    ast.SwitchStatement(discriminant:, cases:) -> {
      let acc = expr_assigned_names(discriminant, acc)
      use acc, ast.SwitchCase(condition:, consequent:) <- list.fold(cases, acc)
      let acc = opt_expr_assigned_names(condition, acc)
      stmts_assigned_names(consequent, acc)
    }
    ast.TryStatement(block:, tail:) -> {
      let acc = stmts_assigned_names(block, acc)
      case tail {
        ast.TryCatch(handler) -> catch_assigned_names(handler, acc)
        ast.TryFinally(finalizer:) -> stmts_assigned_names(finalizer, acc)
        ast.TryCatchFinally(handler, finalizer:) ->
          stmts_assigned_names(finalizer, catch_assigned_names(handler, acc))
      }
    }
    ast.LabeledStatement(body:, ..) -> stmt_assigned_names(body, acc)
    ast.WithStatement(object:, body:) ->
      stmt_assigned_names(body, expr_assigned_names(object, acc))
  }
}

// a default in the parameter pattern can assign too
fn catch_assigned_names(
  handler: ast.CatchClause,
  acc: List(String),
) -> List(String) {
  option.map(handler.param, pattern_expr_assigned_names(_, acc))
  |> option.unwrap(acc)
  |> stmts_assigned_names(handler.body, _)
}

fn stmts_assigned_names(
  ss: List(ast.StmtWithLine),
  acc: List(String),
) -> List(String) {
  use acc, s <- list.fold(ss, acc)
  stmt_assigned_names(s.statement, acc)
}

fn decls_assigned_names(
  kind: ast.VariableKind,
  decls: List(ast.VariableDeclarator),
  acc: List(String),
) -> List(String) {
  use acc, ast.VariableDeclarator(id:, init:) <- list.fold(decls, acc)
  let acc = opt_expr_assigned_names(init, acc)
  let acc = pattern_expr_assigned_names(id, acc)
  case kind, init {
    ast.Var, Some(_) -> pattern_names(id, acc)
    _, _ -> acc
  }
}

fn for_init_assigned_names(fi: ast.ForInit, acc: List(String)) -> List(String) {
  case fi {
    ast.ForInitExpression(ex) -> expr_assigned_names(ex, acc)
    ast.ForInitDeclaration(kind:, declarations:) -> {
      let acc = decls_assigned_names(kind, declarations, acc)
      case kind {
        ast.Var -> {
          use acc, d <- list.fold(declarations, acc)
          pattern_names(d.id, acc)
        }
        _ -> acc
      }
    }
    ast.ForInitPattern(p) ->
      pattern_names(p, pattern_expr_assigned_names(p, acc))
  }
}

fn pattern_names(p: ast.Pattern, acc: List(String)) -> List(String) {
  case p {
    ast.IdentifierPattern(name:, ..) -> [name, ..acc]
    ast.ArrayPattern(elements:) -> {
      use acc, el <- list.fold(elements, acc)
      case el {
        Some(inner) -> pattern_names(inner, acc)
        None -> acc
      }
    }
    ast.ObjectPattern(properties:) -> {
      use acc, prop <- list.fold(properties, acc)
      case prop {
        ast.PatternProperty(value:, ..) -> pattern_names(value, acc)
        ast.RestProperty(name:, ..) -> [name, ..acc]
      }
    }
    ast.AssignmentPattern(left:, ..) -> pattern_names(left, acc)
    ast.RestElement(argument:) -> pattern_names(argument, acc)
  }
}

fn pattern_expr_assigned_names(
  p: ast.Pattern,
  acc: List(String),
) -> List(String) {
  case p {
    ast.IdentifierPattern(..) -> acc
    ast.ArrayPattern(elements:) -> {
      use acc, el <- list.fold(elements, acc)
      case el {
        Some(inner) -> pattern_expr_assigned_names(inner, acc)
        None -> acc
      }
    }
    ast.ObjectPattern(properties:) -> {
      use acc, prop <- list.fold(properties, acc)
      case prop {
        ast.PatternProperty(key:, value:, ..) ->
          pattern_expr_assigned_names(value, prop_key_assigned_names(key, acc))
        ast.RestProperty(..) -> acc
      }
    }
    ast.AssignmentPattern(left:, right:) ->
      pattern_expr_assigned_names(left, expr_assigned_names(right, acc))
    ast.RestElement(argument:) -> pattern_expr_assigned_names(argument, acc)
  }
}

fn opt_expr_assigned_names(
  ex: Option(ast.Expression),
  acc: List(String),
) -> List(String) {
  case ex {
    Some(e) -> expr_assigned_names(e, acc)
    None -> acc
  }
}

fn exprs_assigned_names(
  exs: List(ast.Expression),
  acc: List(String),
) -> List(String) {
  list.fold(exs, acc, fn(acc, ex) { expr_assigned_names(ex, acc) })
}

fn expr_assigned_names(ex: ast.Expression, acc: List(String)) -> List(String) {
  case ex {
    ast.AssignmentExpression(left:, right:, ..) -> {
      let acc = assign_target_names(left, acc)
      expr_assigned_names(right, expr_assigned_names(left, acc))
    }
    ast.UpdateExpression(argument:, ..) ->
      expr_assigned_names(argument, assign_target_names(argument, acc))
    ast.FunctionExpression(..) | ast.ArrowFunctionExpression(..) -> acc
    ast.ClassExpression(super_class:, body:, ..) ->
      class_assigned_names(super_class, body, acc)
    ast.Identifier(..)
    | ast.NumberLiteral(..)
    | ast.BigIntLiteral(..)
    | ast.StringLiteral(..)
    | ast.BooleanLiteral(..)
    | ast.NullLiteral(..)
    | ast.UndefinedExpression(..)
    | ast.ThisExpression(..)
    | ast.SuperExpression(..)
    | ast.MetaProperty(..)
    | ast.RegExpLiteral(..)
    | ast.IntrinsicTemplateObject(..) -> acc
    ast.BinaryExpression(left:, right:, ..)
    | ast.LogicalExpression(left:, right:, ..) ->
      expr_assigned_names(right, expr_assigned_names(left, acc))
    ast.UnaryExpression(argument:, ..)
    | ast.AwaitExpression(argument:, ..)
    | ast.SpreadElement(argument:, ..) -> expr_assigned_names(argument, acc)
    ast.YieldExpression(argument:, ..) -> opt_expr_assigned_names(argument, acc)
    ast.ParenthesizedExpression(expression:, ..) ->
      expr_assigned_names(expression, acc)
    ast.ConditionalExpression(condition:, consequent:, alternate:, ..) ->
      expr_assigned_names(
        alternate,
        expr_assigned_names(consequent, expr_assigned_names(condition, acc)),
      )
    ast.CallExpression(callee:, arguments:, ..)
    | ast.OptionalCallExpression(callee:, arguments:, ..)
    | ast.NewExpression(callee:, arguments:, ..) ->
      exprs_assigned_names(arguments, expr_assigned_names(callee, acc))
    ast.MemberExpression(object:, property:, ..)
    | ast.OptionalMemberExpression(object:, property:, ..) -> {
      let acc = expr_assigned_names(object, acc)
      case property {
        ast.Bracket(expression:) -> expr_assigned_names(expression, acc)
        ast.Dot(..) -> acc
      }
    }
    ast.SequenceExpression(expressions:, ..) ->
      exprs_assigned_names(expressions, acc)
    ast.ArrayExpression(elements:, ..) -> {
      use acc, el <- list.fold(elements, acc)
      opt_expr_assigned_names(el, acc)
    }
    ast.ObjectExpression(properties:, ..) -> {
      use acc, prop <- list.fold(properties, acc)
      case prop {
        ast.InitProperty(key:, value:, ..) ->
          expr_assigned_names(value, prop_key_assigned_names(key, acc))
        ast.MethodProperty(key:, ..) | ast.AccessorProperty(key:, ..) ->
          prop_key_assigned_names(key, acc)
        ast.SpreadProperty(argument:) -> expr_assigned_names(argument, acc)
      }
    }
    ast.TemplateLiteral(parts:, ..) ->
      exprs_assigned_names(ast.template_expressions(parts), acc)
    ast.TaggedTemplateExpression(tag:, parts:, ..) ->
      exprs_assigned_names(
        ast.template_expressions(parts),
        expr_assigned_names(tag, acc),
      )
    ast.ImportExpression(source:, options:, ..) ->
      opt_expr_assigned_names(options, expr_assigned_names(source, acc))
  }
}

fn class_assigned_names(
  super_class: Option(ast.Expression),
  body: List(ast.ClassElement),
  acc: List(String),
) -> List(String) {
  use acc, element <- list.fold(body, opt_expr_assigned_names(super_class, acc))
  case element {
    ast.ClassMethod(key:, ..) | ast.ClassField(key:, ..) ->
      prop_key_assigned_names(key, acc)
    ast.StaticBlock(..) -> acc
  }
}

fn prop_key_assigned_names(
  key: ast.PropertyName,
  acc: List(String),
) -> List(String) {
  case key {
    ast.ComputedName(expression:) -> expr_assigned_names(expression, acc)
    _ -> acc
  }
}

fn assign_target_names(ex: ast.Expression, acc: List(String)) -> List(String) {
  case ex {
    ast.Identifier(name:, ..) -> [name, ..acc]
    ast.ParenthesizedExpression(expression:, ..) ->
      assign_target_names(expression, acc)
    ast.ArrayExpression(elements:, ..) -> {
      use acc, el <- list.fold(elements, acc)
      case el {
        Some(inner) -> assign_target_names(inner, acc)
        None -> acc
      }
    }
    ast.ObjectExpression(properties:, ..) -> {
      use acc, prop <- list.fold(properties, acc)
      case prop {
        ast.InitProperty(value:, ..) -> assign_target_names(value, acc)
        ast.SpreadProperty(argument:) -> assign_target_names(argument, acc)
        ast.MethodProperty(..) | ast.AccessorProperty(..) -> acc
      }
    }
    ast.AssignmentExpression(left:, ..) -> assign_target_names(left, acc)
    ast.SpreadElement(argument:, ..) -> assign_target_names(argument, acc)
    _ -> acc
  }
}

fn for_in_of_carried(
  e: Emitter,
  left: ast.ForInit,
  right: ast.Expression,
  body: ast.Statement,
) -> List(Int) {
  let declared = case left {
    ast.ForInitExpression(target) -> assign_target_names(target, [])
    ast.ForInitPattern(p) -> pattern_names(p, [])
    ast.ForInitDeclaration(kind:, declarations:) ->
      case kind {
        ast.Var ->
          list.fold(declarations, [], fn(acc, d) { pattern_names(d.id, acc) })
        ast.Let | ast.Const | ast.Using | ast.AwaitUsing -> []
      }
  }
  // the head's own assignments must outlive the loop too
  let head_names =
    for_init_assigned_names(left, expr_assigned_names(right, declared))
  let head_slots =
    list.filter_map(head_names, fn(name) {
      case state.resolve(e, name) {
        scope.Plain(scope.Local(slot:, boxed: False, ..)) ->
          case dict.has_key(e.slot_vars, slot) {
            True -> Ok(slot)
            False -> Error(Nil)
          }
        _ -> Error(Nil)
      }
    })
  assigned_unboxed_slots(e, body)
  |> list.append(head_slots)
  |> list.unique
  |> list.sort(int.compare)
}

// §14.7.5.7 each pass gets a fresh iteration env
fn per_iteration_env(
  e: Emitter,
  left: ast.ForInit,
  head_scope: ScopeId,
  k: Next,
) -> EmitResult {
  case ast_util.for_head_lex_names(left) {
    [] -> k(e)
    _ -> func.binding_prologue(e, head_scope, k)
  }
}

// this assigns rather than declares, so const throws and let checks tdz
fn for_lhs_ident_assign(
  e: Emitter,
  name: String,
  v: ir.Value,
  k: Next,
) -> EmitResult {
  let throw_const = fn(e) {
    cps.host_unit(
      e,
      "throw_type_error",
      [
        ir.ConstBinary(bit_array.from_string(
          "Assignment to constant '" <> name <> "'",
        )),
      ],
      k,
    )
  }
  case state.resolve(e, name) {
    scope.Plain(scope.Local(declared_kind: ConstBinding, ..)) -> throw_const(e)
    scope.Plain(scope.Local(declared_kind: FnNameBinding, ..)) ->
      case e.strict {
        True -> throw_const(e)
        False -> k(e)
      }
    scope.Plain(scope.Local(slot:, boxed:, kind:, ..)) -> {
      let write = fn(e: Emitter) {
        case boxed {
          True ->
            cps.host_unit(
              e,
              "box_set",
              [ir.Var(state.get_slot_var(e, slot)), v],
              k,
            )
          False -> {
            let #(n, e) = state.fresh_slot_var(e, slot)
            use body <- state.map_tree(k(state.set_slot_var(e, slot, n)))
            ir.Let([n], ir.Values([v]), body)
          }
        }
      }
      let checked = fn(e: Emitter) {
        let read = fn(e, kk) {
          case boxed {
            True ->
              cps.host(e, "box_get", [ir.Var(state.get_slot_var(e, slot))], kk)
            False -> kk(ir.Var(state.get_slot_var(e, slot)), e)
          }
        }
        use cur, e <- read(e)
        use e <- cps.host_unit(e, "tdz_check", [
          cur,
          ir.ConstBinary(bit_array.from_string(name)),
        ])
        write(e)
      }
      case kind {
        CaptureBinding -> checked(e)
        LetBinding ->
          case set.contains(e.initialized_slots, slot) {
            True -> write(e)
            False -> checked(e)
          }
        _ -> write(e)
      }
    }
    scope.Plain(scope.Global(_)) ->
      case state.lookup_slotted_global(e, name) {
        Some(slot) ->
          cps.host_unit(
            e,
            "box_set",
            [ir.Var(state.get_slot_var(e, slot)), v],
            k,
          )
        None ->
          cps.host_unit(
            e,
            expr.global_set_op(e.strict),
            [ir.ConstBinary(bit_array.from_string(name)), v],
            k,
          )
      }
    scope.Plain(scope.EvalEnv(_)) ->
      Error(state.UnsupportedFeature("direct eval"))
    scope.WithChain(..) -> Error(state.UnsupportedFeature("with"))
  }
}

fn for_lhs_bind(
  e: Emitter,
  left: ast.ForInit,
  v: ir.Value,
  k: Next,
) -> EmitResult {
  let via_destructure = fn(e: Emitter, pat, mode) {
    use #(dtree, e) <- result.try(e.dispatch.emit_destructure(e, pat, v, mode))
    use _, e <- cps.let_(e, dtree)
    k(e)
  }
  case left {
    ast.ForInitDeclaration(kind:, declarations:) -> {
      let mode = case kind {
        ast.Var -> state.BindVar
        ast.Let -> state.BindLet
        ast.Const | ast.Using | ast.AwaitUsing -> state.BindConst
      }
      case declarations {
        [ast.VariableDeclarator(id: pat, ..)] -> via_destructure(e, pat, mode)
        _ ->
          Error(state.EarlySyntaxError("multiple declarators in for-in/of head"))
      }
    }
    ast.ForInitPattern(pat) -> via_destructure(e, pat, state.BindVar)
    ast.ForInitExpression(target) ->
      case ast_util.unwrap_parens(target) {
        ast.Identifier(name:, ..) -> for_lhs_ident_assign(e, name, v, k)
        ast.MemberExpression(..) as m -> {
          for_lhs_member_put(e, m, v, k)
        }
        ast.ArrayExpression(..) | ast.ObjectExpression(..) -> {
          let assign =
            anf.then(expr.emit_destructuring_assign(target, v), fn(_) {
              anf.pure(v)
            })
          let #(dtree, e) = anf.run(assign, e)
          use _, e <- cps.let_(e, dtree)
          k(e)
        }
        _ ->
          Error(state.EarlySyntaxError("invalid for-in/of assignment target"))
      }
  }
}

fn for_lhs_member_put(
  e: Emitter,
  m: ast.Expression,
  v: ir.Value,
  k: Next,
) -> EmitResult {
  let assert ast.MemberExpression(object:, property:, ..) = m
  use base, e <- expr_(e, object)
  case property {
    ast.Dot(name: "#" <> _ as name, ..) ->
      case state.resolve(e, name) {
        scope.Plain(scope.Local(slot:, boxed: False, ..)) ->
          cps.host_unit(
            e,
            "private_set",
            [base, ir.Var(state.get_slot_var(e, slot)), v],
            k,
          )
        scope.Plain(scope.Local(slot:, boxed: True, ..)) -> {
          use key, e <- cps.host(e, "box_get", [
            ir.Var(state.get_slot_var(e, slot)),
          ])
          cps.host_unit(e, "private_set", [base, key, v], k)
        }
        _ ->
          Error(state.EarlySyntaxError(
            "private field '" <> name <> "' outside class",
          ))
      }
    ast.Dot(name:, ..) -> {
      use inner, e <- cps.let_(e, anf.wire_named(name))
      use key, e <- cps.let_(
        e,
        ir.TermOp(ir.MakeTuple, [ir.ConstAtom("string_key"), inner]),
      )
      cps.host_unit(e, expr.set_prop_op_name(e.strict), [base, key, v], k)
    }
    ast.Bracket(expression:) -> {
      use kv, e <- expr_(e, expression)
      use key, e <- cps.host(e, "to_property_key", [kv])
      cps.host_unit(e, expr.set_prop_op_name(e.strict), [base, key, v], k)
    }
  }
}

fn emit_for_in(
  e: Emitter,
  left: ast.ForInit,
  right: ast.Expression,
  body: ast.Statement,
  next: Next,
) -> EmitResult {
  let has_lex = ast_util.for_classic_init_is_lex(Some(left))
  let #(save, e) = state.enter_for_scope(e, has_lex)
  let seed_head = fn(e: Emitter, k) {
    case has_lex {
      True -> func.binding_prologue(e, e.cur_scope, k)
      False -> k(e)
    }
  }
  use e <- seed_head(e)
  let head_scope = e.cur_scope
  use obj, e <- expr_(e, right)
  use keys, e <- cps.host(e, "for_in_keys", [obj])
  let carried = for_in_of_carried(e, left, right, body)
  let result_tys = carried_types(carried)
  let #(brk, e) = state.fresh_label(e)
  let #(cont, e) = state.fresh_label(e)
  let #(head, e) = state.fresh_label(e)
  let #(tail_p, e) = state.fresh_var(e)
  let #(user_params, e) = carried_params(e, carried)
  let loop_params = [ir.LoopParam(tail_p, ir.TTerm, keys), ..user_params]
  let e = state.push_loop(e, brk, cont, carried, None)
  use #(loop_body, e) <- result.try(
    cps.with_done(e, fn(done, e) {
      let e = enter_loop_body(e, carried, user_params)
      use empty, e <- cps.let_(e, ir.TermOp(ir.IsEmptyList, [ir.Var(tail_p)]))
      let brk_payload = carried_values(e, carried)
      use #(not_empty, e) <- result.try(
        cps.with_done(e, fn(done_ne, e) {
          use key, e <- cps.let_(e, ir.TermOp(ir.ListHead, [ir.Var(tail_p)]))
          use rest, e <- cps.let_(e, ir.TermOp(ir.ListTail, [ir.Var(tail_p)]))
          use e <- per_iteration_env(e, left, head_scope)
          use e <- for_lhs_bind(e, left, key)
          use #(cont_body, e) <- result.try(
            cps.with_done(e, fn(done_cb, e) {
              use e <- emit_stmt(e, body)
              done_cb(ir.Values(carried_values(e, carried)), e)
            }),
          )
          use e <- rebind_after_block(
            e,
            carried,
            ir.Block(cont, result_tys, cont_body),
          )
          done_ne(ir.Continue(head, [rest, ..carried_values(e, carried)]), e)
        }),
      )
      done(ir.If(empty, [], ir.Break(brk, brk_payload), not_empty), e)
    }),
  )
  let e = state.pop_frame(e)
  let outer =
    ir.Block(brk, result_tys, ir.Loop(head, loop_params, [], loop_body))
  let e = state.leave_for_scope(e, save)
  rebind_after_block(e, carried, outer, next)
}

fn emit_for_of(
  e: Emitter,
  left: ast.ForInit,
  right: ast.Expression,
  body: ast.Statement,
  next: Next,
) -> EmitResult {
  let has_lex = ast_util.for_classic_init_is_lex(Some(left))
  let #(save, e) = state.enter_for_scope(e, has_lex)
  let seed_head = fn(e: Emitter, k) {
    case has_lex {
      True -> func.binding_prologue(e, e.cur_scope, k)
      False -> k(e)
    }
  }
  use e <- seed_head(e)
  let head_scope = e.cur_scope
  let #(start_tree, e) = anf.run(expr.for_of_record(right), e)
  use start, e <- cps.let_(e, start_tree)
  let #(before, e) = state.fresh_var(e)
  let #(it, e) = state.fresh_var(e)
  let after_iter = fn(e: Emitter) -> EmitResult {
    let carried = for_in_of_carried(e, left, right, body)
    let result_tys = carried_types(carried)
    let #(exit, e) = state.fresh_label(e)
    let #(brk, e) = state.fresh_label(e)
    let #(cont, e) = state.fresh_label(e)
    let #(head, e) = state.fresh_label(e)
    let #(exn, e) = state.fresh_var(e)
    let #(user_params, e) = carried_params(e, carried)
    let loop_params = [
      ir.LoopParam(name: before, ty: ir.TTerm, init: start),
      ..user_params
    ]
    let #(esc, e) = state.fresh_escape(e, 0)
    let e = state.push_loop(e, brk, cont, carried, Some(#(it, esc)))
    use #(loop_body, e) <- result.try(
      cps.with_done(e, fn(done, e) {
        let e = enter_loop_body(e, carried, user_params)
        use step, e <- cps.host(e, "for_of_next", [ir.Var(before)])
        use done_value, e <- cps.let_(e, ir.TermOp(ir.TupleGet(0), [step]))
        use done_i, e <- cps.let_(e, anf.is_true_expr(done_value))
        let exit_payload = carried_values(e, carried)
        use #(not_done, e) <- result.try(
          cps.with_done(e, fn(done_nd, e) {
            use val, e <- cps.let_(e, ir.TermOp(ir.TupleGet(1), [step]))
            use #(try_body, e) <- result.try(
              cps.with_done(e, fn(done_tb, e) {
                use e <- per_iteration_env(e, left, head_scope)
                use e <- for_lhs_bind(e, left, val)
                use #(cont_body, e) <- result.try(
                  cps.with_done(e, fn(done_cb, e) {
                    use e <- emit_stmt(e, body)
                    done_cb(ir.Values(carried_values(e, carried)), e)
                  }),
                )
                use e <- rebind_after_block(
                  e,
                  carried,
                  ir.Block(cont, result_tys, cont_body),
                )
                done_tb(
                  ir.Continue(head, [ir.Var(it), ..carried_values(e, carried)]),
                  e,
                )
              }),
            )
            use #(handler, e) <- result.try(
              cps.with_done(e, fn(done, e) {
                use e <- cps.host_unit(e, "iter_close", [
                  ir.Var(it),
                  e.consts.true_,
                ])
                done(ir.Throw(e.consts.exn_tag, [ir.Var(exn)]), e)
              }),
            )
            let #(region, e) =
              state.land_escapes(
                e,
                esc,
                ir.Try(result: [], body: try_body, handlers: [
                  ir.CatchHandler(
                    on: ir.OnTag(e.consts.exn_tag),
                    payload: [exn],
                    exnref: None,
                    handler:,
                  ),
                ]),
              )
            // a break lands here, where this turn's record is in scope
            use #(broke, e) <- result.try(
              rebind_after_block(
                e,
                carried,
                ir.Block(
                  brk,
                  result_tys,
                  ir.Let([], region, ir.Values(exit_payload)),
                ),
                fn(e) {
                  use e <- cps.host_unit(e, "iter_close", [
                    ir.Var(it),
                    e.consts.false_,
                  ])
                  Ok(#(ir.Break(exit, carried_values(e, carried)), e))
                },
              ),
            )
            done_nd(ir.Let([it], ir.TermOp(ir.TupleGet(2), [step]), broke), e)
          }),
        )
        done(ir.If(done_i, [], ir.Break(exit, exit_payload), not_done), e)
      }),
    )
    let e = state.pop_frame(e)
    let outer =
      ir.Block(exit, result_tys, ir.Loop(head, loop_params, [], loop_body))
    let e = state.leave_for_scope(e, save)
    rebind_after_block(e, carried, outer, next)
  }
  after_iter(e)
}

fn emit_try(
  e: Emitter,
  block: List(ast.StmtWithLine),
  tail: ast.TryTail,
  next: Next,
) -> EmitResult {
  case tail {
    ast.TryCatch(ast.CatchClause(param, catch_body)) -> {
      let carried = assigned_unboxed_slots(e, ast.TryStatement(block:, tail:))
      let branch_slots = e.slot_vars
      use #(try_body, e) <- result.try(
        cps.with_done(e, fn(done, e) {
          use e <- emit_block(e, block)
          done(ir.Values(carried_values(e, carried)), e)
        }),
      )
      let e = state.Emitter(..e, slot_vars: branch_slots)
      use #(handler, e) <- result.try(emit_catch_handler(
        e,
        param,
        catch_body,
        carried,
      ))
      let region =
        ir.Try(result: carried_types(carried), body: try_body, handlers: [
          ir.CatchHandler(
            on: ir.OnTag(e.consts.exn_tag),
            payload: ["_e"],
            exnref: None,
            handler:,
          ),
        ])
      rebind_after_block(e, carried, region, next)
    }
    // todo: outer slot writes inside try/finally are dropped here
    ast.TryFinally(finalizer) -> {
      let slot_vars0 = e.slot_vars
      use #(tree, e) <- result.try(
        try_finally.emit_try_finally(e, block, finalizer, fn(ef) {
          Ok(#(ir.Values([]), ef))
        }),
      )
      let e = state.Emitter(..e, slot_vars: slot_vars0)
      use rest <- state.map_tree(next(e))
      ir.Let([], tree, rest)
    }
    ast.TryCatchFinally(handler, finalizer) -> {
      let slot_vars0 = e.slot_vars
      use #(tree, e) <- result.try(
        try_finally.emit_try_catch_finally(e, block, handler, finalizer, fn(ef) {
          Ok(#(ir.Values([]), ef))
        }),
      )
      let e = state.Emitter(..e, slot_vars: slot_vars0)
      use rest <- state.map_tree(next(e))
      ir.Let([], tree, rest)
    }
  }
}

// no catch scope without a binding; entering would steal a sibling id
fn emit_catch_handler(
  e: Emitter,
  param: Option(ast.Pattern),
  catch_body: List(ast.StmtWithLine),
  carried: List(Int),
) -> EmitResult {
  use done, e <- cps.with_done(e)
  case param {
    Some(p) -> {
      let #(save, e) = state.enter_scope(e, in_block: e.in_block)
      use e <- try_finally.catch_binding_prologue(e, e.cur_scope)
      use #(dtree, e) <- result.try(e.dispatch.emit_destructure(
        e,
        p,
        ir.Var("_e"),
        state.BindLet,
      ))
      use _, e <- cps.let_(e, dtree)
      use #(body, e) <- result.try(
        cps.with_done(e, fn(done, e) {
          use e <- emit_block(e, catch_body)
          done(ir.Values(carried_values(e, carried)), e)
        }),
      )
      done(body, state.leave_scope(e, save))
    }
    None -> {
      use e <- emit_block(e, catch_body)
      done(ir.Values(carried_values(e, carried)), e)
    }
  }
}

fn emit_class_decl(
  e: Emitter,
  name: Option(ast.NamedBinding),
  super_class: Option(ast.Expression),
  body: List(ast.ClassElement),
  next: Next,
) -> EmitResult {
  case name {
    Some(ast.NamedBinding(name: n, ..)) -> {
      use #(tree, e) <- result.try(e.dispatch.emit_class(
        e,
        Some(n),
        Some(n),
        super_class,
        body,
      ))
      use ctor, e <- cps.let_(e, tree)
      let b = cur_scope_binding(e, n)
      let e =
        state.Emitter(
          ..e,
          initialized_slots: set.insert(e.initialized_slots, b.slot),
        )
      func.store_slot(e, b, ctor, next)
    }
    None -> Error(state.EarlySyntaxError("anonymous class declaration"))
  }
}

fn emit_if(
  e: Emitter,
  condition: ast.Expression,
  consequent: ast.Statement,
  alternate: Option(ast.Statement),
  next: Next,
) -> EmitResult {
  let cons = block_wrap_fn_decl(consequent)
  let alt = option.map(alternate, block_wrap_fn_decl)
  let carried = case alt {
    Some(a) -> assigned_unboxed_slots_all(e, [cons, a])
    None -> assigned_unboxed_slots(e, cons)
  }
  use ci, e <- emit_cond_i32(e, condition)
  let branch_slots = e.slot_vars
  use #(then_tree, e) <- result.try(
    cps.with_done(e, fn(done, e) {
      use e <- emit_stmt(e, cons)
      done(ir.Values(carried_values(e, carried)), e)
    }),
  )
  let e = state.Emitter(..e, slot_vars: branch_slots)
  use #(else_tree, e) <- result.try(case alt {
    Some(a) ->
      cps.with_done(e, fn(done, e) {
        use e <- emit_stmt(e, a)
        done(ir.Values(carried_values(e, carried)), e)
      })
    None -> Ok(#(ir.Values(carried_values(e, carried)), e))
  })
  let e = state.Emitter(..e, slot_vars: branch_slots)
  rebind_after_block(
    e,
    carried,
    ir.If(ci, carried_types(carried), then_tree, else_tree),
    next,
  )
}

fn emit_labeled(
  e: Emitter,
  label: String,
  body: ast.Statement,
  next: Next,
) -> EmitResult {
  case body {
    ast.WhileStatement(..)
    | ast.DoWhileStatement(..)
    | ast.ForStatement(..)
    | ast.ForInStatement(..)
    | ast.ForOfStatement(..) -> {
      let e = state.set_pending_label(e, label)
      emit_stmt(e, body, next)
    }
    _ -> {
      let carried = assigned_unboxed_slots(e, body)
      let #(ir_break, e) = state.fresh_label(e)
      let e = state.push_labeled(e, ir_break, label, carried)
      use #(body_tree, e) <- result.try(
        cps.with_done(e, fn(done, e) {
          use e <- emit_stmt(e, body)
          done(ir.Values(carried_values(e, carried)), e)
        }),
      )
      let e = state.pop_frame(e)
      rebind_after_block(
        e,
        carried,
        ir.Block(ir_break, carried_types(carried), body_tree),
        next,
      )
    }
  }
}

type CaseEntry {
  CaseEntry(
    lbl: String,
    cond: Option(ast.Expression),
    body: List(ast.StmtWithLine),
  )
}

// case bodies nest inside-out around the dispatch so they fall through
fn emit_switch(
  e: Emitter,
  disc: ast.Expression,
  cases: List(ast.SwitchCase),
  next: Next,
) -> EmitResult {
  use d, e <- expr_(e, disc)
  let all_stmts = ast_util.switch_case_stmts(cases)
  let assigned = {
    use acc, c <- list.fold(cases, stmts_assigned_names(all_stmts, []))
    opt_expr_assigned_names(c.condition, acc)
  }
  let assigned = unboxed_slots_named(e, assigned)
  let #(break_lbl, e) = state.fresh_label(e)
  let #(save, e) = state.enter_scope(e, in_block: True)
  use e <- func.binding_prologue(e, e.cur_scope)
  use e <- func.hoist_fn_decls(e, all_stmts)
  // what one case declares reaches the next
  let declared =
    ast_util.lexically_declared_names(all_stmts)
    |> list.map(fn(entry) { entry.0 })
  let carried =
    list.append(assigned, unboxed_slots_named(e, declared))
    |> list.unique
    |> list.sort(int.compare)
  let e = state.push_switch(e, break_lbl, carried)
  let #(labelled_rev, e) =
    list.fold(cases, #([], e), fn(acc, c) {
      let #(out, e) = acc
      let ast.SwitchCase(condition:, consequent:) = c
      let #(lbl, e) = state.fresh_label(e)
      #([CaseEntry(lbl:, cond: condition, body: consequent), ..out], e)
    })
  let labelled = list.reverse(labelled_rev)
  let default_lbl =
    list.find_map(labelled, fn(c) {
      case c.cond {
        None -> Ok(c.lbl)
        Some(_) -> Error(Nil)
      }
    })
    |> option.from_result
  let branch_slots = e.slot_vars
  // there's no i32 compare kernel, so a non-int discriminant falls to default
  let no_match_leaf = fn(e: Emitter) {
    case default_lbl {
      Some(dl) -> ir.Break(dl, carried_values(e, carried))
      None -> ir.Break(break_lbl, carried_values(e, carried))
    }
  }
  use #(dispatch, e) <- result.try(switch_test_chain(
    e,
    d,
    labelled,
    carried,
    no_match_leaf,
  ))
  let e = state.Emitter(..e, slot_vars: branch_slots)
  use #(nested, e) <- result.try(switch_nest_bodies(
    e,
    branch_slots,
    e.initialized_slots,
    labelled,
    dispatch,
    break_lbl,
    carried,
  ))
  let outer = ir.Block(break_lbl, carried_types(carried), nested)
  let e = state.pop_frame(e)
  let e = state.leave_scope(e, save)
  rebind_after_block(e, carried, outer, next)
}

fn switch_test_chain(
  e: Emitter,
  d: ir.Value,
  labelled: List(CaseEntry),
  carried: List(Int),
  no_match: fn(Emitter) -> ir.Expr,
) -> EmitResult {
  case labelled {
    [] -> Ok(#(no_match(e), e))
    [CaseEntry(cond: None, ..), ..rest] ->
      switch_test_chain(e, d, rest, carried, no_match)
    [CaseEntry(lbl:, cond: Some(test_expr), ..), ..rest] -> {
      let #(eq_tree, e) = anf.run(expr.emit_case_test_i32(d, test_expr), e)
      use eqi, e <- cps.let_(e, eq_tree)
      // before the later tests, which can write to these slots
      let hit = ir.Break(lbl, carried_values(e, carried))
      use #(else_chain, e) <- result.map(switch_test_chain(
        e,
        d,
        rest,
        carried,
        no_match,
      ))
      #(ir.If(eqi, [], hit, else_chain), e)
    }
  }
}

// a case can be entered past the declarations of the ones before it, so each
// starts from what was initialised before the switch
fn switch_nest_bodies(
  e: Emitter,
  branch_slots: dict.Dict(Int, String),
  initialized_slots: set.Set(Int),
  labelled: List(CaseEntry),
  inner: ir.Expr,
  break_lbl: String,
  carried: List(Int),
) -> EmitResult {
  case labelled {
    [] -> Ok(#(inner, state.Emitter(..e, initialized_slots:)))
    [CaseEntry(lbl:, body:, ..), ..rest] -> {
      let e = state.Emitter(..e, slot_vars: branch_slots, initialized_slots:)
      use #(wrapped, e) <- result.try(
        rebind_after_block(
          e,
          carried,
          ir.Block(lbl, carried_types(carried), inner),
          fn(e) {
            use ef <- cps.each(e, body, with: fn(e, located, k) {
              emit_stmt(e, located.statement, k)
            })
            case rest {
              [] -> Ok(#(ir.Break(break_lbl, carried_values(ef, carried)), ef))
              _ -> Ok(#(ir.Values(carried_values(ef, carried)), ef))
            }
          },
        ),
      )
      switch_nest_bodies(
        e,
        branch_slots,
        initialized_slots,
        rest,
        wrapped,
        break_lbl,
        carried,
      )
    }
  }
}

fn resolve_per_iter(e: Emitter, names: List(String)) -> List(#(Int, Bool)) {
  use name <- list.filter_map(names)
  case state.resolve(e, name) {
    scope.Plain(scope.Local(slot:, boxed:, ..)) -> Ok(#(slot, boxed))
    _ -> Error(Nil)
  }
}

// §14.7.4.2 rebox boxed head lets per iteration
fn per_iter_rebox(
  e: Emitter,
  per_iter: List(#(Int, Bool)),
  k: Next,
) -> EmitResult {
  use e, #(slot, boxed), next <- cps.each(e, per_iter, then: k)
  case boxed {
    False -> next(e)
    True -> {
      let old = ir.Var(state.get_slot_var(e, slot))
      use v, e <- cps.host(e, "box_get", [old])
      use box, e <- cps.host(e, "box_new", [v])
      let #(n, e) = state.fresh_slot_var(e, slot)
      use body <- state.map_tree(next(state.set_slot_var(e, slot, n)))
      ir.Let([n], ir.Values([box]), body)
    }
  }
}

fn emit_for_classic(
  e: Emitter,
  init: Option(ast.ForInit),
  cond: Option(ast.Expression),
  upd: Option(ast.Expression),
  body: ast.Statement,
  next: Next,
) -> EmitResult {
  let has_lex = ast_util.for_classic_init_is_lex(init)
  let #(save, e) = state.enter_for_scope(e, has_lex)
  let seed_head = fn(e: Emitter, k) {
    case has_lex {
      True -> func.binding_prologue(e, e.cur_scope, k)
      False -> k(e)
    }
  }
  use e <- seed_head(e)
  let after_init = fn(e: Emitter, per_iter_names: List(String)) {
    let per_iter = resolve_per_iter(e, per_iter_names)
    let per_iter_slots = list.map(per_iter, fn(p) { p.0 })
    let head_stmts =
      list.filter_map([cond, upd], fn(x) {
        case x {
          Some(ex) -> Ok(ast.ExpressionStatement(ex, None))
          None -> Error(Nil)
        }
      })
    // leaving a lexical head's scope drops what its init assigned
    let init_names = case has_lex, init {
      True, Some(fi) -> for_init_assigned_names(fi, [])
      _, _ -> []
    }
    let carried =
      assigned_unboxed_slots_all(e, [body, ..head_stmts])
      |> list.append(per_iter_slots)
      |> list.append(unboxed_slots_named(e, init_names))
      |> list.unique
      |> list.sort(int.compare)
    let result_tys = carried_types(carried)
    let #(brk, e) = state.fresh_label(e)
    let #(cont, e) = state.fresh_label(e)
    let #(head, e) = state.fresh_label(e)
    let #(params, e) = carried_params(e, carried)
    let counter_known = for_counter_known(e, upd, body, cond, carried, params)
    let mark_counter = fn(e: Emitter) {
      list.fold(counter_known, e, fn(e, slot) {
        state.mark_known_number(e, state.get_slot_var(e, slot))
      })
    }
    let callees = loop_invariant_callees(e, body, cond, upd, carried)
    let prev_callees = e.invariant_callees
    use e <- load_invariant_callees(e, callees)
    let e = state.push_loop(e, brk, cont, carried, None)
    let emit_upd = fn(e: Emitter, k) {
      case upd {
        Some(u) -> expr_(e, u, fn(_, e) { k(e) })
        None -> k(e)
      }
    }
    use #(loop_body, e) <- result.try(
      cps.with_done(e, fn(done, e) {
        let e = mark_counter(enter_loop_body(e, carried, params))
        let then_part = fn(e) {
          cps.with_done(e, fn(d2, e) {
            use #(cont_body, e) <- result.try(
              cps.with_done(e, fn(d3, e) {
                use e <- emit_stmt(e, body)
                d3(ir.Values(carried_values(e, carried)), e)
              }),
            )
            use e <- rebind_after_block(
              e,
              carried,
              ir.Block(cont, result_tys, cont_body),
            )
            let e = mark_counter(e)
            // §14.7.4.3 rebox after body, before upd
            use e <- per_iter_rebox(e, per_iter)
            use e <- emit_upd(e)
            d2(ir.Continue(head, carried_values(e, carried)), e)
          })
        }
        case cond {
          None -> {
            use #(tt, e) <- result.try(then_part(e))
            done(tt, e)
          }
          Some(c) -> {
            use t, e <- emit_cond_i32(e, c)
            let brk_payload = carried_values(e, carried)
            use #(tt, e) <- result.try(then_part(e))
            done(ir.If(t, [], tt, ir.Break(brk, brk_payload)), e)
          }
        }
      }),
    )
    let e = state.pop_frame(e)
    let e = state.Emitter(..e, invariant_callees: prev_callees)
    let outer = ir.Block(brk, result_tys, ir.Loop(head, params, [], loop_body))
    let e = state.leave_for_scope(e, save)
    rebind_after_block(e, carried, outer, next)
  }
  case init {
    Some(ast.ForInitExpression(ex)) ->
      expr_(e, ex, fn(_, e) { after_init(e, []) })
    Some(ast.ForInitDeclaration(kind:, declarations:)) ->
      emit_var_decl(e, kind, declarations, fn(e) {
        after_init(e, ast_util.for_let_names(kind, declarations))
      })
    Some(ast.ForInitPattern(_)) | None -> after_init(e, [])
  }
}

// sound because init is a number and only the update's ++/-- writes it
fn for_counter_known(
  e: Emitter,
  upd: Option(ast.Expression),
  body: ast.Statement,
  cond: Option(ast.Expression),
  carried: List(Int),
  params: List(ir.LoopParam),
) -> List(Int) {
  let counter_slot = case option.map(upd, ast_util.unwrap_parens) {
    Some(ast.UpdateExpression(argument: t, ..)) ->
      case ast_util.unwrap_parens(t) {
        ast.Identifier(name:, ..) ->
          case state.resolve(e, name) {
            scope.Plain(scope.Local(slot:, boxed: False, ..)) -> Some(slot)
            _ -> None
          }
        _ -> None
      }
    _ -> None
  }
  case counter_slot {
    None -> []
    Some(slot) -> {
      let cond_s = case cond {
        Some(c) -> [ast.ExpressionStatement(c, None)]
        None -> []
      }
      let elsewhere = assigned_unboxed_slots_all(e, [body, ..cond_s])
      let init_known =
        list.zip(carried, params)
        |> list.find(fn(sp) { sp.0 == slot })
        |> result.map(fn(sp) {
          case { sp.1 }.init {
            ir.Var(iv) -> state.is_known_number(e, iv)
            _ -> False
          }
        })
        |> result.unwrap(False)
      case init_known && !list.contains(elsewhere, slot) {
        True -> [slot]
        False -> []
      }
    }
  }
}

fn emit_cond_i32(
  e: Emitter,
  cond: ast.Expression,
  k: NextWith(ir.Value),
) -> EmitResult {
  let #(tree, e) = anf.run(expr.emit_cond_i32(cond), e)
  cps.let_(e, tree, k)
}

fn emit_while(
  e: Emitter,
  cond: ast.Expression,
  body: ast.Statement,
  next: Next,
) -> EmitResult {
  let carried =
    assigned_unboxed_slots_all(e, [ast.ExpressionStatement(cond, None), body])
  let result_tys = carried_types(carried)
  let #(brk, e) = state.fresh_label(e)
  let #(cont, e) = state.fresh_label(e)
  let #(head, e) = state.fresh_label(e)
  let #(params, e) = carried_params(e, carried)
  let callees = loop_invariant_callees(e, body, Some(cond), None, carried)
  let prev_callees = e.invariant_callees
  use e <- load_invariant_callees(e, callees)
  let e = state.push_loop(e, brk, cont, carried, None)
  use #(loop_body, e) <- result.try(
    cps.with_done(e, fn(done, e) {
      let e = enter_loop_body(e, carried, params)
      use t, e <- emit_cond_i32(e, cond)
      let brk_payload = carried_values(e, carried)
      use #(then_tree, e) <- result.try(
        cps.with_done(e, fn(done_t, e) {
          use #(cont_body, e) <- result.try(
            cps.with_done(e, fn(done2, e) {
              use e <- emit_stmt(e, body)
              done2(ir.Values(carried_values(e, carried)), e)
            }),
          )
          use e <- rebind_after_block(
            e,
            carried,
            ir.Block(cont, result_tys, cont_body),
          )
          done_t(ir.Continue(head, carried_values(e, carried)), e)
        }),
      )
      done(ir.If(t, [], then_tree, ir.Break(brk, brk_payload)), e)
    }),
  )
  let e = state.pop_frame(e)
  let e = state.Emitter(..e, invariant_callees: prev_callees)
  let outer = ir.Block(brk, result_tys, ir.Loop(head, params, [], loop_body))
  rebind_after_block(e, carried, outer, next)
}

fn emit_do_while(
  e: Emitter,
  cond: ast.Expression,
  body: ast.Statement,
  next: Next,
) -> EmitResult {
  let carried =
    assigned_unboxed_slots_all(e, [ast.ExpressionStatement(cond, None), body])
  let result_tys = carried_types(carried)
  let #(brk, e) = state.fresh_label(e)
  let #(cont, e) = state.fresh_label(e)
  let #(head, e) = state.fresh_label(e)
  let #(params, e) = carried_params(e, carried)
  let e = state.push_loop(e, brk, cont, carried, None)
  use #(loop_body, e) <- result.try(
    cps.with_done(e, fn(done, e) {
      let e = enter_loop_body(e, carried, params)
      use #(cont_body, e) <- result.try(
        cps.with_done(e, fn(done2, e) {
          use e <- emit_stmt(e, body)
          done2(ir.Values(carried_values(e, carried)), e)
        }),
      )
      use e <- rebind_after_block(
        e,
        carried,
        ir.Block(cont, result_tys, cont_body),
      )
      use t, e <- emit_cond_i32(e, cond)
      let payload = carried_values(e, carried)
      done(ir.If(t, [], ir.Continue(head, payload), ir.Break(brk, payload)), e)
    }),
  )
  let e = state.pop_frame(e)
  let outer = ir.Block(brk, result_tys, ir.Loop(head, params, [], loop_body))
  rebind_after_block(e, carried, outer, next)
}
