import arc/bytecode/key
import arc/bytecode/lexical
import arc/bytecode/opcode
import arc/compiler/ast_util
import arc/compiler/const_fold
import arc/compiler/scope
import arc/parser/ast
import arc/parser/regex
import arc/rt/limits
import arc/rt/types
import arc/rt/val as rt_val
import arc_aot/emit/anf.{type Build}
import arc_aot/emit/state.{type EmitResult, type Emitter, type Next}
import carder/ir
import gleam/bit_array
import gleam/bool
import gleam/dict
import gleam/float
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/set

pub fn ask(
  e: Emitter,
  k: fn(Emitter, Emitter) -> #(ir.Expr, Emitter),
) -> #(ir.Expr, Emitter) {
  k(e, e)
}

pub fn modify(f: fn(Emitter) -> Emitter) -> Build(Nil) {
  fn(e, k) { k(Nil, f(e)) }
}

pub fn consts() -> Build(state.IrConsts) {
  fn(e: Emitter, k) { k(e.consts, e) }
}

// emits a runtime throw instead of panicking, and yields undef so k still runs
pub fn throw_at_rt(op: String, msg: String) -> Build(ir.Value) {
  use _ <- anf.then(anf.host(op, [ir.ConstBinary(bit_array.from_string(msg))]))
  use consts <- anf.then(consts())
  anf.pure(consts.undef)
}

// parser-unreachable shapes throw at runtime too
fn unreachable(why: String) -> Build(ir.Value) {
  throw_at_rt("throw_type_error", "emit/expr: unreachable: " <> why)
}

pub fn bridge(call: Next) -> Build(ir.Value) {
  fn(e, k) {
    case call(e) {
      Ok(#(tree, e)) -> {
        let #(name, e) = state.fresh_var(e)
        anf.wrap(k(ir.Var(name), e), state.bind_let(tree, name, _))
      }
      Error(err) ->
        throw_at_rt("throw_type_error", state.describe_error(err))(e, k)
    }
  }
}

// named is the namedevaluation hint for anonymous fn/class
pub fn emit(ex: ast.Expression, named: Option(String)) -> Build(ir.Value) {
  case ex {
    ast.NumberLiteral(_, value) -> number_literal(value)
    ast.BigIntLiteral(_, n) -> {
      use boxed <- anf.then(
        anf.let_(ir.Convert(ir.BoxInt(ir.W64), ir.ConstI64(n))),
      )
      anf.make_tuple([ir.ConstAtom("js_bigint"), boxed])
    }
    ast.StringLiteral(_, s) -> anf.str_lit(s)
    ast.BooleanLiteral(_, b) -> {
      use consts <- anf.then(consts())
      anf.pure(case b {
        True -> consts.true_
        False -> consts.false_
      })
    }
    ast.NullLiteral(_) ->
      anf.then(consts(), fn(consts) { anf.pure(consts.null) })
    ast.UndefinedExpression(_) ->
      anf.then(consts(), fn(consts) { anf.pure(consts.undef) })
    ast.RegExpLiteral(_, pattern, flags) ->
      anf.host("regexp_new", [
        ir.ConstBinary(bit_array.from_string(pattern)),
        ir.ConstBinary(bit_array.from_string(regex.ordered_flags(flags))),
      ])
    // named evaluation looks through parens
    ast.ParenthesizedExpression(_, inner) -> emit(inner, named)

    // §13.10.1 in `#x in obj` the left side is a private name, not a value
    ast.BinaryExpression(
      operator: ast.In,
      left: ast.Identifier(name: "#" <> rest, ..),
      right:,
      ..,
    ) -> {
      use r <- anf.then(expr(right))
      use k <- anf.then(emit_identifier("#" <> rest))
      anf.host("private_in", [r, k])
    }
    ast.BinaryExpression(operator: op, left:, right:, ..) -> {
      use l <- anf.then(expr_operand(left))
      use r <- anf.then(expr_operand(right))
      binop(op, l, r)
    }

    ast.TemplateLiteral(parts:, ..) -> emit_template_literal(parts)

    // §13.3.11.1 a tagged template is never direct eval
    ast.TaggedTemplateExpression(tag:, parts:, span:) -> {
      use site <- anf.then(next_ic_site())
      let template =
        ast.IntrinsicTemplateObject(
          span:,
          site:,
          quasis: ast.template_quasis(parts),
        )
      let tag = case tag {
        ast.Identifier(span: tag_span, name: "eval") ->
          ast.ParenthesizedExpression(span: tag_span, expression: tag)
        _ -> tag
      }
      emit(
        ast.CallExpression(span:, callee: tag, arguments: [
          template,
          ..ast.template_expressions(parts)
        ]),
        None,
      )
    }

    ast.IntrinsicTemplateObject(site:, quasis:, ..) ->
      emit_template_object(site, quasis)

    ast.LogicalExpression(operator: op, left:, right:, ..) ->
      case op, is_boolean_expr(left) {
        ast.LogicalAnd, True -> {
          use c <- anf.then(emit_cond_i32(left))
          use consts <- anf.then(consts())
          anf.let_if(c, expr(right), anf.pure(consts.false_))
        }
        ast.LogicalOr, True -> {
          use c <- anf.then(emit_cond_i32(left))
          use consts <- anf.then(consts())
          anf.let_if(c, anf.pure(consts.true_), expr(right))
        }
        _, _ -> {
          use l <- anf.then(expr(left))
          case op {
            ast.LogicalAnd -> anf.truthy_if(l, expr(right), anf.pure(l))
            ast.LogicalOr -> anf.truthy_if(l, anf.pure(l), expr(right))
            ast.NullishCoalescing -> anf.nullish_if(l, expr(right), anf.pure(l))
          }
        }
      }
    ast.ConditionalExpression(condition:, consequent:, alternate:, ..) -> {
      use c <- anf.then(emit_cond_i32(condition))
      anf.let_if(c, expr(consequent), expr(alternate))
    }
    ast.SequenceExpression(expressions:, ..) -> emit_sequence(expressions)

    ast.UnaryExpression(_, op, arg) -> emit_unary(op, arg)

    ast.MemberExpression(_, ast.SuperExpression(_), property) ->
      emit_super_get(property)
    ast.MemberExpression(_, object, property) ->
      case ast_util.chain_has_optional(object) {
        True -> emit_chain_root(ex)
        False -> {
          use ov <- anf.then(expr(object))
          case object, static_dot_key(property) {
            ast.ThisExpression(_), Some(key_bytes) ->
              get_named("get_named_ic_shaped", ov, key_bytes)
            _, _ -> emit_member_get(ov, property)
          }
        }
      }
    ast.OptionalMemberExpression(..) -> emit_chain_root(ex)

    ast.CallExpression(..) ->
      case ast_util.chain_has_optional(ex) {
        True -> emit_chain_root(ex)
        False -> emit_plain_call(ex)
      }
    ast.OptionalCallExpression(..) -> emit_chain_root(ex)

    ast.NewExpression(_, callee, args) -> {
      use c <- anf.then(expr(callee))
      use args_l <- anf.then(emit_args_list(args))
      case ast_util.has_spread_arg(args) {
        True -> anf.host("construct", [c, args_l, c])
        False -> {
          use r <- anf.then(anf.host("new_direct", [c, args_l]))
          use is_miss <- anf.then(anf.let_(ir.TermTest(ir.IsAtom, r)))
          anf.let_if(
            is_miss,
            anf.host("construct", [c, args_l, c]),
            anf.pure(r),
          )
        }
      }
    }

    ast.Identifier(name: "undefined", ..) ->
      anf.then(consts(), fn(consts) { anf.pure(consts.undef) })
    ast.Identifier(name: "#" <> _, ..) ->
      throw_at_rt(
        "throw_syntax_error",
        "private field must be declared in an enclosing class",
      )
    ast.Identifier(name:, ..) -> emit_identifier(name)
    ast.ThisExpression(_) -> emit_lexical(lexical.ThisRef)
    ast.SuperExpression(_) -> unreachable("bare super")
    ast.SpreadElement(..) -> unreachable("bare spread")
    ast.MetaProperty(_, ast.NewTarget) -> emit_lexical(lexical.NewTargetRef)
    ast.MetaProperty(_, ast.ImportMeta) ->
      throw_at_rt("throw_type_error", "unsupported: import.meta")

    ast.UpdateExpression(_, op, prefix, target) ->
      emit_update(op, prefix, target)
    ast.AssignmentExpression(_, op, left, right) ->
      emit_assignment(op, left, right)

    ast.ObjectExpression(_, properties) -> emit_object(properties)
    ast.ArrayExpression(_, elements) -> emit_array(elements)
    ast.ConstantArray(_, values) -> emit_array(const_fold.literals(values))

    ast.FunctionExpression(_, self_name, params, body, is_generator, is_async) -> {
      let self = ast.binding_name(self_name)
      let inferred = case self {
        Some(_) -> self
        None -> named
      }
      emit_function_expr(
        state.FnExpr(self_name: self, is_generator:, is_async:),
        inferred,
        params,
        state.StmtBody(body),
      )
    }
    ast.ArrowFunctionExpression(_, params, body, is_async) -> {
      let fn_body = case body {
        ast.ArrowBodyBlock(stmts) -> state.StmtBody(stmts)
        ast.ArrowBodyExpression(e) -> state.ExprBody(e)
      }
      emit_function_expr(state.Arrow(is_async:), named, params, fn_body)
    }
    ast.ClassExpression(_, self_name, super_class, body) -> {
      let self = ast.binding_name(self_name)
      let inferred = case self {
        Some(_) -> self
        None -> named
      }
      bridge(fn(e) {
        e.dispatch.emit_class(e, self, inferred, None, super_class, body)
      })
    }

    ast.AwaitExpression(..) -> unreachable("unsplit await")
    ast.YieldExpression(..) -> unreachable("unsplit yield")

    ast.ImportExpression(..) -> {
      use _ <- anf.then(modify(state.mark_unsupported(_, "import()")))
      use consts <- anf.then(consts())
      anf.pure(consts.undef)
    }
  }
}

fn expr(ex: ast.Expression) -> Build(ir.Value) {
  emit(ex, None)
}

fn emit_sequence(exprs: List(ast.Expression)) -> Build(ir.Value) {
  case exprs {
    [] -> {
      use consts <- anf.then(consts())
      anf.pure(consts.undef)
    }
    [only] -> expr(only)
    [head, ..tail] -> {
      use _ <- anf.then(expr(head))
      emit_sequence(tail)
    }
  }
}

pub fn emit_expr(e: Emitter, ex: ast.Expression) -> EmitResult {
  Ok(anf.run(expr(ex), e))
}

pub fn emit_named(
  e: Emitter,
  ex: ast.Expression,
  named: Option(String),
) -> EmitResult {
  Ok(anf.run(emit(ex, named), e))
}

pub fn emit_named_by_key(
  e: Emitter,
  ex: ast.Expression,
  key: ir.Value,
) -> EmitResult {
  Ok(anf.run(named_by_key(ex, key), e))
}

// an unnamed function or class is called after the key it is put under
fn named_by_key(ex: ast.Expression, key: ir.Value) -> Build(ir.Value) {
  case ex {
    ast.ParenthesizedExpression(_, inner) -> named_by_key(inner, key)
    ast.FunctionExpression(name: None, ..) | ast.ArrowFunctionExpression(..) -> {
      use f <- anf.then(expr(ex))
      use Nil <- anf.then(anf.host_unit("name_by_key", [f, key]))
      anf.pure(f)
    }
    ast.ClassExpression(_, None, super_class, body) -> {
      use e <- bridge
      e.dispatch.emit_class(e, None, None, Some(key), super_class, body)
    }
    _ -> expr(ex)
  }
}

/// for a name that the object of a with statement may have
pub fn throw_unsupported_lookup(name: String) -> Build(ir.Value) {
  let message = "unsupported: with (" <> name <> ")"
  throw_at_rt("throw_type_error", message)
}

fn emit_identifier(name: String) -> Build(ir.Value) {
  use e <- anf.then(ask)
  case state.resolve(e, name) {
    scope.Plain(d) -> emit_target_get(d, name)
    scope.WithChain(..) -> throw_unsupported_lookup(name)
  }
}

fn binop(op: ast.BinaryOp, l: ir.Value, r: ir.Value) -> Build(ir.Value) {
  case op {
    ast.Add -> anf.guarded_binop("add", "add_general", l, r)
    ast.Subtract -> anf.guarded_binop("sub", "sub_general", l, r)
    ast.Multiply -> anf.guarded_binop("mul", "mul_general", l, r)
    ast.LessThan -> anf.guarded_cmp(ir.NLt, "lt_i32", l, r)
    ast.LessThanEqual -> anf.guarded_cmp(ir.NLe, "le_i32", l, r)
    ast.GreaterThan -> anf.guarded_cmp(ir.NGt, "gt_i32", l, r)
    ast.GreaterThanEqual -> anf.guarded_cmp(ir.NGe, "ge_i32", l, r)
    ast.Divide -> anf.guarded_div(l, r)
    ast.Modulo -> anf.guarded_mod(l, r)
    ast.Exponentiation -> anf.host("pow", [l, r])
    ast.StrictEqual -> {
      use v <- anf.then(strict_eq(l, r))
      anf.i32_to_js_bool(v)
    }
    ast.StrictNotEqual -> {
      use v <- anf.then(strict_eq(l, r))
      use consts <- anf.then(consts())
      anf.let_if(v, anf.pure(consts.false_), anf.pure(consts.true_))
    }
    ast.Equal -> {
      use v <- anf.then(loose_eq(l, r))
      anf.i32_to_js_bool(v)
    }
    ast.NotEqual -> {
      use v <- anf.then(loose_eq(l, r))
      use consts <- anf.then(consts())
      anf.let_if(v, anf.pure(consts.false_), anf.pure(consts.true_))
    }
    ast.LeftShift ->
      mark_int_result(
        l,
        r,
        shift_small_const("bsl", "shl", "shl_general", l, r),
      )
    ast.RightShift ->
      mark_int_result(
        l,
        r,
        shift_small_const("bsr", "shr", "shr_general", l, r),
      )
    ast.UnsignedRightShift ->
      mark_int_result(l, r, with_kernel("ushr", "ushr_general", l, r))
    ast.BitwiseAnd ->
      mark_int_result(
        l,
        r,
        bitop_small_const("band", "bitand", "bitand_general", l, r),
      )
    ast.BitwiseOr ->
      mark_int_result(l, r, with_kernel("bitor", "bitor_general", l, r))
    ast.BitwiseXor ->
      mark_int_result(l, r, with_kernel("bitxor", "bitxor_general", l, r))
    ast.In -> anf.host("in", [l, r])
    ast.InstanceOf -> anf.then(instance_of_i32(l, r), anf.i32_to_js_bool)
  }
}

fn instance_of_i32(l: ir.Value, r: ir.Value) -> Build(ir.Value) {
  use v <- anf.then(anf.host("instanceof_i32", [l, r]))
  use is_miss <- anf.then(anf.let_(ir.TermTest(ir.IsAtom, v)))
  anf.let_if_i32(
    is_miss,
    anf.host("instanceof_i32_general", [l, r]),
    anf.pure(v),
  )
}

pub fn emit_cond_i32(cond: ast.Expression) -> Build(ir.Value) {
  case ast_util.unwrap_parens(cond) {
    ast.BinaryExpression(operator: op, left:, right:, ..) ->
      case op {
        ast.Equal -> emit_loose_eq_i32(left, right)
        ast.NotEqual -> anf.then(emit_loose_eq_i32(left, right), not_i32)
        ast.StrictEqual -> emit_strict_eq_i32(left, right)
        ast.StrictNotEqual -> anf.then(emit_strict_eq_i32(left, right), not_i32)
        ast.LessThan -> cond_rel(ir.NLt, "lt_i32", left, right)
        ast.LessThanEqual -> cond_rel(ir.NLe, "le_i32", left, right)
        ast.GreaterThan -> cond_rel(ir.NGt, "gt_i32", left, right)
        ast.GreaterThanEqual -> cond_rel(ir.NGe, "ge_i32", left, right)
        ast.InstanceOf -> {
          use l <- anf.then(expr(left))
          use r <- anf.then(expr(right))
          instance_of_i32(l, r)
        }
        _ -> anf.then(expr(cond), anf.truthy_i32)
      }
    ast.UnaryExpression(operator: ast.LogicalNot, argument:, ..) ->
      anf.then(emit_cond_i32(argument), not_i32)
    ast.LogicalExpression(operator: ast.LogicalAnd, left:, right:, ..) -> {
      use c <- anf.then(emit_cond_i32(left))
      anf.let_if_i32(c, emit_cond_i32(right), anf.pure(ir.ConstI32(0)))
    }
    ast.LogicalExpression(operator: ast.LogicalOr, left:, right:, ..) -> {
      use c <- anf.then(emit_cond_i32(left))
      anf.let_if_i32(c, anf.pure(ir.ConstI32(1)), emit_cond_i32(right))
    }
    ast.ConditionalExpression(condition:, consequent:, alternate:, ..) -> {
      use c <- anf.then(emit_cond_i32(condition))
      anf.let_if_i32(c, emit_cond_i32(consequent), emit_cond_i32(alternate))
    }
    ast.BooleanLiteral(value:, ..) ->
      anf.pure(case value {
        True -> ir.ConstI32(1)
        False -> ir.ConstI32(0)
      })
    _ -> anf.then(expr(cond), anf.truthy_i32)
  }
}

fn not_i32(v: ir.Value) -> Build(ir.Value) {
  anf.let_(ir.NumTerm(ir.NEq, v, ir.ConstI32(0)))
}

fn cond_rel(
  term_op: ir.NumTermOp,
  general_op: String,
  left: ast.Expression,
  right: ast.Expression,
) -> Build(ir.Value) {
  use l <- anf.then(expr_operand(left))
  use r <- anf.then(expr_operand(right))
  anf.cond_cmp(term_op, general_op, l, r)
}

fn is_boolean_expr(ex: ast.Expression) -> Bool {
  case ast_util.unwrap_parens(ex) {
    ast.BooleanLiteral(..) -> True
    ast.UnaryExpression(operator: ast.LogicalNot, ..) -> True
    ast.BinaryExpression(operator: op, ..) ->
      case op {
        ast.Equal
        | ast.NotEqual
        | ast.StrictEqual
        | ast.StrictNotEqual
        | ast.LessThan
        | ast.LessThanEqual
        | ast.GreaterThan
        | ast.GreaterThanEqual
        | ast.In
        | ast.InstanceOf -> True
        _ -> False
      }
    ast.LogicalExpression(operator: ast.LogicalAnd, left:, right:, ..)
    | ast.LogicalExpression(operator: ast.LogicalOr, left:, right:, ..) ->
      is_boolean_expr(left) && is_boolean_expr(right)
    ast.ConditionalExpression(consequent:, alternate:, ..) ->
      is_boolean_expr(consequent) && is_boolean_expr(alternate)
    _ -> False
  }
}

fn emit_loose_eq_i32(
  left: ast.Expression,
  right: ast.Expression,
) -> Build(ir.Value) {
  use l <- anf.then(expr_operand(left))
  use r <- anf.then(expr_operand(right))
  loose_eq(l, r)
}

fn loose_eq(l: ir.Value, r: ir.Value) -> Build(ir.Value) {
  case is_nullish_const(l), is_nullish_const(r) {
    True, _ -> inline_is_nullish_i32(r)
    _, True -> inline_is_nullish_i32(l)
    False, False ->
      // consti32 with bit 31 set is a wrapped negative, stays on eq_i32
      case l, r {
        ir.ConstI32(c), _ if c >= 0 && c < 0x80000000 -> loose_eq_int_const(r, l)
        _, ir.ConstI32(c) if c >= 0 && c < 0x80000000 -> loose_eq_int_const(l, r)
        ir.ConstI64(_), _ -> loose_eq_int_const(r, l)
        _, ir.ConstI64(_) -> loose_eq_int_const(l, r)
        _, _ -> loose_eq_general(l, r)
      }
  }
}

fn loose_eq_int_const(v: ir.Value, c: ir.Value) -> Build(ir.Value) {
  use is_i <- anf.then(anf.is_int(v))
  anf.let_if(is_i, anf.let_(ir.NumTerm(ir.NEq, v, c)), loose_eq_general(v, c))
}

fn loose_eq_general(l: ir.Value, r: ir.Value) -> Build(ir.Value) {
  use v <- anf.then(anf.host("eq_i32", [l, r]))
  use is_miss <- anf.then(anf.let_(ir.TermTest(ir.IsAtom, v)))
  anf.let_if(is_miss, anf.host("eq_i32_general", [l, r]), anf.pure(v))
}

fn emit_strict_eq_i32(
  left: ast.Expression,
  right: ast.Expression,
) -> Build(ir.Value) {
  use l <- anf.then(expr_operand(left))
  use r <- anf.then(expr_operand(right))
  strict_eq(l, r)
}

pub fn emit_case_test_i32(
  d: ir.Value,
  selector: ast.Expression,
) -> Build(ir.Value) {
  use t <- anf.then(expr_operand(selector))
  strict_eq(d, t)
}

fn strict_eq(l: ir.Value, r: ir.Value) -> Build(ir.Value) {
  case l, r {
    ir.ConstAtom(_), _ | ir.ConstBinary(_), _ ->
      anf.let_(ir.NumTerm(ir.NEq, r, l))
    _, ir.ConstAtom(_) | _, ir.ConstBinary(_) ->
      anf.let_(ir.NumTerm(ir.NEq, l, r))
    ir.ConstI32(c), _ if c >= 0 && c < 0x80000000 -> strict_eq_int_const(r, l)
    _, ir.ConstI32(c) if c >= 0 && c < 0x80000000 -> strict_eq_int_const(l, r)
    ir.ConstI64(_), _ -> strict_eq_int_const(r, l)
    _, ir.ConstI64(_) -> strict_eq_int_const(l, r)
    _, _ -> anf.host("strict_eq_i32", [l, r])
  }
}

fn strict_eq_int_const(v: ir.Value, c: ir.Value) -> Build(ir.Value) {
  use is_i <- anf.then(anf.let_(ir.TermTest(ir.IsInt, v)))
  anf.let_if_i32(
    is_i,
    anf.let_(ir.NumTerm(ir.NEq, v, c)),
    anf.host("strict_eq_i32", [v, c]),
  )
}

fn expr_operand(ex: ast.Expression) -> Build(ir.Value) {
  case ast_util.unwrap_parens(ex) {
    ast.NumberLiteral(_, ast.FiniteNumber(f)) ->
      case small_int_value(f) {
        Some(v) -> anf.mark_number(v)
        None -> expr(ex)
      }
    ast.UnaryExpression(
      operator: ast.Negate,
      argument: ast.NumberLiteral(_, ast.FiniteNumber(f)),
      ..,
    ) ->
      case small_int_value(f) {
        Some(ir.ConstI32(i)) if i > 0 -> anf.pure(ir.ConstI64(-i))
        _ -> expr(ex)
      }
    _ -> expr(ex)
  }
}

fn inline_is_nullish_i32(v: ir.Value) -> Build(ir.Value) {
  use u <- anf.then(anf.let_(ir.NumTerm(ir.NEq, v, ir.ConstAtom("undefined"))))
  anf.let_(ir.If(
    u,
    [ir.TI32],
    ir.Values([ir.ConstI32(1)]),
    ir.NumTerm(ir.NEq, v, ir.ConstAtom("null")),
  ))
}

// fold never-reassigned top-level int vars to literals
pub fn analyze_const_globals(
  body: List(ast.StmtWithLine),
) -> dict.Dict(String, ir.Value) {
  let cands =
    list.fold(body, dict.new(), fn(acc, s) {
      case s.statement {
        ast.VariableDeclaration(kind: ast.Var, declarations:) ->
          list.fold(declarations, acc, fn(acc, d) {
            case d {
              ast.VariableDeclarator(
                id: ast.IdentifierPattern(name:, ..),
                init: Some(init),
              ) ->
                case fold_const_init(acc, init) {
                  Some(v) -> dict.insert(acc, name, v)
                  None -> acc
                }
              _ -> acc
            }
          })
        _ -> acc
      }
    })
  case dict.is_empty(cands) {
    True -> cands
    False -> {
      let #(writes, _) =
        list.fold(body, #(GlobalWrites(set.new(), False), set.new()), fn(w, s) {
          let #(acc, seen) = w
          case s.statement {
            ast.VariableDeclaration(declarations:, ..) ->
              list.fold(declarations, w, fn(w, d) {
                let #(acc, seen) = w
                let acc = opt_ex_assigned(acc, d.init)
                case d.id, d.init {
                  ast.IdentifierPattern(name:, ..), Some(_) ->
                    case set.contains(seen, name) {
                      True -> #(record_assigned(acc, name), seen)
                      False -> #(acc, set.insert(seen, name))
                    }
                  ast.IdentifierPattern(..), None -> #(acc, seen)
                  p, _ -> #(pat_bound_assigned(acc, p), seen)
                }
              })
            _ -> #(stmt_assigned_globals(acc, s), seen)
          }
        })
      case writes.names_eval {
        True -> dict.new()
        False ->
          dict.filter(cands, fn(name, _) {
            !set.contains(writes.assigned, name)
          })
      }
    }
  }
}

type GlobalWrites {
  GlobalWrites(assigned: set.Set(String), names_eval: Bool)
}

fn record_assigned(acc: GlobalWrites, name: String) -> GlobalWrites {
  GlobalWrites(..acc, assigned: set.insert(acc.assigned, name))
}

fn record_reference(acc: GlobalWrites, name: String) -> GlobalWrites {
  case name {
    "eval" | "Function" -> GlobalWrites(..acc, names_eval: True)
    _ -> acc
  }
}

fn fold_const_init(
  known: dict.Dict(String, ir.Value),
  ex: ast.Expression,
) -> Option(ir.Value) {
  case fold_const_int(known, ex) {
    Some(i) -> small_int_value(int.to_float(i))
    None -> None
  }
}

fn fold_const_int(
  known: dict.Dict(String, ir.Value),
  ex: ast.Expression,
) -> Option(Int) {
  case ex {
    ast.NumberLiteral(_, ast.FiniteNumber(f)) -> small_int_of(f)
    ast.Identifier(name:, ..) ->
      case dict.get(known, name) {
        Ok(ir.ConstI32(v)) -> Some(v)
        _ -> None
      }
    ast.ParenthesizedExpression(expression:, ..) ->
      fold_const_int(known, expression)
    ast.UnaryExpression(operator: ast.BitwiseNot, argument:, ..) ->
      option.map(fold_const_int(known, argument), fn(a) {
        int.bitwise_exclusive_or(a, -1)
      })
    // -0 and 0 * -n are not integers
    ast.UnaryExpression(operator: ast.Negate, argument:, ..) ->
      case fold_const_int(known, argument) {
        Some(0) -> None
        a -> option.map(a, int.negate)
      }
    ast.BinaryExpression(operator:, left:, right:, ..) ->
      case fold_const_int(known, left), fold_const_int(known, right) {
        Some(a), Some(b) ->
          case operator {
            ast.BitwiseOr -> Some(int.bitwise_or(a, b))
            ast.BitwiseAnd -> Some(int.bitwise_and(a, b))
            ast.BitwiseXor -> Some(int.bitwise_exclusive_or(a, b))
            ast.Add -> small_int(a + b)
            ast.Subtract -> small_int(a - b)
            ast.Multiply if a * b == 0 && { a < 0 || b < 0 } -> None
            ast.Multiply -> small_int(a * b)
            _ -> None
          }
        _, _ -> None
      }
    _ -> None
  }
}

// keep every intermediate inside int32 range
fn small_int(i: Int) -> Option(Int) {
  case i >= -2_147_483_648 && i < 2_147_483_648 {
    True -> Some(i)
    False -> None
  }
}

fn small_int_of(f: Float) -> Option(Int) {
  case f >=. -2_147_483_648.0 && f <. 2_147_483_648.0 {
    False -> None
    True -> {
      let i = float.truncate(f)
      case int.to_float(i) == f {
        True -> Some(i)
        False -> None
      }
    }
  }
}

fn small_int_value(f: Float) -> Option(ir.Value) {
  let i = float.truncate(f)
  case
    int.to_float(i) == f
    && i >= 0
    && i < 2_147_483_648
    && !rt_val.is_neg_zero(f)
  {
    True -> Some(ir.ConstI32(i))
    False -> None
  }
}

fn stmt_assigned_globals(
  acc: GlobalWrites,
  s: ast.StmtWithLine,
) -> GlobalWrites {
  case s.statement {
    ast.EmptyStatement | ast.DebuggerStatement -> acc
    ast.BreakStatement(..) | ast.ContinueStatement(..) -> acc
    ast.ExpressionStatement(expression:, ..) -> ex_assigned(acc, expression)
    ast.BlockStatement(body:) -> list.fold(body, acc, stmt_assigned_globals)
    ast.VariableDeclaration(declarations:, ..) ->
      list.fold(declarations, acc, decl_assigned)
    ast.ReturnStatement(argument:) -> opt_ex_assigned(acc, argument)
    ast.ThrowStatement(argument:) -> ex_assigned(acc, argument)
    ast.IfStatement(condition:, consequent:, alternate:) -> {
      let acc = ex_assigned(acc, condition)
      let acc = statement_assigned(acc, consequent)
      case alternate {
        Some(a) -> statement_assigned(acc, a)
        None -> acc
      }
    }
    ast.WhileStatement(condition:, body:)
    | ast.DoWhileStatement(condition:, body:) ->
      statement_assigned(ex_assigned(acc, condition), body)
    ast.ForStatement(init:, condition:, update:, body:) -> {
      let acc = case init {
        Some(fi) -> for_init_assigned(acc, fi)
        None -> acc
      }
      let acc = opt_ex_assigned(acc, condition)
      let acc = opt_ex_assigned(acc, update)
      statement_assigned(acc, body)
    }
    ast.ForInStatement(left:, right:, body:)
    | ast.ForOfStatement(left:, right:, body:, ..) -> {
      let acc = case left {
        ast.ForInitExpression(target) ->
          ex_assigned(assign_target(acc, target), target)
        ast.ForInitDeclaration(declarations:, ..) ->
          list.fold(declarations, acc, fn(acc, d) {
            pat_bound_assigned(opt_ex_assigned(acc, d.init), d.id)
          })
        ast.ForInitPattern(p) -> pat_bound_assigned(acc, p)
      }
      statement_assigned(ex_assigned(acc, right), body)
    }
    ast.SwitchStatement(discriminant:, cases:) -> {
      let acc = ex_assigned(acc, discriminant)
      list.fold(cases, acc, fn(acc, c) {
        let acc = opt_ex_assigned(acc, c.condition)
        list.fold(c.consequent, acc, stmt_assigned_globals)
      })
    }
    ast.TryStatement(block:, tail:) -> {
      let acc = list.fold(block, acc, stmt_assigned_globals)
      case tail {
        ast.TryCatch(handler:) -> catch_assigned(acc, handler)
        ast.TryFinally(finalizer:) ->
          list.fold(finalizer, acc, stmt_assigned_globals)
        ast.TryCatchFinally(handler:, finalizer:) ->
          list.fold(
            finalizer,
            catch_assigned(acc, handler),
            stmt_assigned_globals,
          )
      }
    }
    ast.LabeledStatement(body:, ..) -> statement_assigned(acc, body)
    ast.WithStatement(object:, body:) ->
      statement_assigned(ex_assigned(acc, object), body)
    ast.FunctionDeclaration(body:, params:, ..) ->
      list.fold(
        body,
        list.fold(params, acc, pat_default_assigned),
        stmt_assigned_globals,
      )
    ast.ClassDeclaration(super_class:, body:, ..) ->
      class_body_assigned(opt_ex_assigned(acc, super_class), body)
  }
}

fn statement_assigned(acc: GlobalWrites, s: ast.Statement) -> GlobalWrites {
  stmt_assigned_globals(acc, ast.StmtWithLine(0, s))
}

fn decl_assigned(acc: GlobalWrites, d: ast.VariableDeclarator) -> GlobalWrites {
  pat_bound_assigned(opt_ex_assigned(acc, d.init), d.id)
}

fn for_init_assigned(acc: GlobalWrites, fi: ast.ForInit) -> GlobalWrites {
  case fi {
    ast.ForInitExpression(e) -> ex_assigned(acc, e)
    ast.ForInitDeclaration(declarations:, ..) ->
      list.fold(declarations, acc, decl_assigned)
    ast.ForInitPattern(p) -> pat_bound_assigned(acc, p)
  }
}

fn catch_assigned(acc: GlobalWrites, handler: ast.CatchClause) -> GlobalWrites {
  let acc = case handler.param {
    Some(p) -> pat_default_assigned(acc, p)
    None -> acc
  }
  list.fold(handler.body, acc, stmt_assigned_globals)
}

fn opt_ex_assigned(
  acc: GlobalWrites,
  e: Option(ast.Expression),
) -> GlobalWrites {
  case e {
    Some(ex) -> ex_assigned(acc, ex)
    None -> acc
  }
}

fn pat_default_assigned(acc: GlobalWrites, p: ast.Pattern) -> GlobalWrites {
  case p {
    ast.IdentifierPattern(..) -> acc
    ast.AssignmentPattern(left:, right:) ->
      pat_default_assigned(ex_assigned(acc, right), left)
    ast.RestElement(argument:) -> pat_default_assigned(acc, argument)
    ast.ArrayPattern(elements:) ->
      list.fold(elements, acc, fn(acc, el) {
        case el {
          Some(ep) -> pat_default_assigned(acc, ep)
          None -> acc
        }
      })
    ast.ObjectPattern(properties:) ->
      list.fold(properties, acc, fn(acc, pp) {
        case pp {
          ast.PatternProperty(key:, value:, ..) ->
            pat_default_assigned(key_assigned(acc, key), value)
          ast.RestProperty(..) -> acc
        }
      })
  }
}

fn pat_bound_assigned(acc: GlobalWrites, p: ast.Pattern) -> GlobalWrites {
  let acc = pat_default_assigned(acc, p)
  list.fold(ast.pattern_bound_names(p), acc, record_assigned)
}

fn class_body_assigned(
  acc: GlobalWrites,
  body: List(ast.ClassElement),
) -> GlobalWrites {
  list.fold(body, acc, fn(acc, el) {
    case el {
      ast.ClassMethod(key:, value: ast.FunctionLiteral(body:, params:, ..), ..) ->
        list.fold(
          body,
          list.fold(params, key_assigned(acc, key), pat_default_assigned),
          stmt_assigned_globals,
        )
      ast.ClassField(key:, value:, ..) ->
        opt_ex_assigned(key_assigned(acc, key), value)
      ast.StaticBlock(body:) -> list.fold(body, acc, stmt_assigned_globals)
    }
  })
}

fn key_assigned(acc: GlobalWrites, key: ast.PropertyName) -> GlobalWrites {
  case key {
    ast.ComputedName(expression:) -> ex_assigned(acc, expression)
    _ -> acc
  }
}

fn ex_assigned(acc: GlobalWrites, ex: ast.Expression) -> GlobalWrites {
  case ex {
    ast.AssignmentExpression(left:, right:, ..) ->
      ex_assigned(ex_assigned(assign_target(acc, left), left), right)
    ast.UpdateExpression(argument:, ..) ->
      ex_assigned(assign_target(acc, argument), argument)
    ast.UnaryExpression(operator: ast.Delete, argument:, ..) ->
      ex_assigned(assign_target(acc, argument), argument)
    // descends into function bodies
    ast.FunctionExpression(body:, params:, ..) ->
      list.fold(
        body,
        list.fold(params, acc, pat_default_assigned),
        stmt_assigned_globals,
      )
    ast.ArrowFunctionExpression(body:, params:, ..) -> {
      let acc = list.fold(params, acc, pat_default_assigned)
      case body {
        ast.ArrowBodyExpression(e) -> ex_assigned(acc, e)
        ast.ArrowBodyBlock(b) -> list.fold(b, acc, stmt_assigned_globals)
      }
    }
    ast.ClassExpression(super_class:, body:, ..) ->
      class_body_assigned(opt_ex_assigned(acc, super_class), body)
    ast.Identifier(name:, ..) -> record_reference(acc, name)
    ast.NumberLiteral(..)
    | ast.BigIntLiteral(..)
    | ast.StringLiteral(..)
    | ast.BooleanLiteral(..)
    | ast.NullLiteral(..)
    | ast.ConstantArray(..)
    | ast.UndefinedExpression(..)
    | ast.ThisExpression(..)
    | ast.SuperExpression(..)
    | ast.MetaProperty(..)
    | ast.RegExpLiteral(..)
    | ast.IntrinsicTemplateObject(..)
    | ast.ImportExpression(..) -> acc
    ast.BinaryExpression(left:, right:, ..)
    | ast.LogicalExpression(left:, right:, ..) ->
      ex_assigned(ex_assigned(acc, left), right)
    ast.UnaryExpression(argument:, ..)
    | ast.AwaitExpression(argument:, ..)
    | ast.SpreadElement(argument:, ..) -> ex_assigned(acc, argument)
    ast.YieldExpression(argument:, ..) -> opt_ex_assigned(acc, argument)
    ast.ParenthesizedExpression(expression:, ..) -> ex_assigned(acc, expression)
    ast.ConditionalExpression(condition:, consequent:, alternate:, ..) ->
      ex_assigned(
        ex_assigned(ex_assigned(acc, condition), consequent),
        alternate,
      )
    ast.CallExpression(callee:, arguments:, ..)
    | ast.OptionalCallExpression(callee:, arguments:, ..)
    | ast.NewExpression(callee:, arguments:, ..) ->
      list.fold(arguments, ex_assigned(acc, callee), ex_assigned)
    ast.MemberExpression(object:, property:, ..)
    | ast.OptionalMemberExpression(object:, property:, ..) -> {
      let acc = ex_assigned(acc, object)
      case property {
        ast.Bracket(expression: ast.StringLiteral(value:, ..)) ->
          record_reference(acc, value)
        ast.Bracket(expression:) -> ex_assigned(acc, expression)
        ast.Dot(name:, ..) -> record_reference(acc, name)
      }
    }
    ast.SequenceExpression(expressions:, ..) ->
      list.fold(expressions, acc, ex_assigned)
    ast.ArrayExpression(elements:, ..) ->
      list.fold(elements, acc, fn(acc, el) { opt_ex_assigned(acc, el) })
    ast.ObjectExpression(properties:, ..) ->
      list.fold(properties, acc, fn(acc, p) {
        case p {
          ast.InitProperty(key:, value:, ..) ->
            ex_assigned(key_assigned(acc, key), value)
          ast.SpreadProperty(argument:) -> ex_assigned(acc, argument)
          ast.MethodProperty(
            key:,
            value: ast.FunctionLiteral(body:, params:, ..),
          )
          | ast.AccessorProperty(
              key:,
              value: ast.FunctionLiteral(body:, params:, ..),
              ..,
            ) ->
            list.fold(
              body,
              list.fold(params, key_assigned(acc, key), pat_default_assigned),
              stmt_assigned_globals,
            )
        }
      })
    ast.TemplateLiteral(parts:, ..) ->
      list.fold(parts.tail, acc, fn(acc, part) {
        ex_assigned(acc, part.expression)
      })
    ast.TaggedTemplateExpression(tag:, parts:, ..) ->
      list.fold(parts.tail, ex_assigned(acc, tag), fn(acc, part) {
        ex_assigned(acc, part.expression)
      })
  }
}

fn assign_target(acc: GlobalWrites, ex: ast.Expression) -> GlobalWrites {
  case ast_util.unwrap_parens(ex) {
    ast.Identifier(name:, ..) -> record_assigned(acc, name)
    ast.ArrayExpression(_, elements) ->
      list.fold(elements, acc, fn(acc, el) {
        case el {
          Some(e) -> assign_target(acc, e)
          None -> acc
        }
      })
    ast.SpreadElement(_, argument) -> assign_target(acc, argument)
    ast.AssignmentExpression(_, ast.Assign, left, _) -> assign_target(acc, left)
    ast.ObjectExpression(_, properties) ->
      list.fold(properties, acc, fn(acc, prop) {
        case prop {
          ast.InitProperty(value:, ..) -> assign_target(acc, value)
          ast.SpreadProperty(argument) -> assign_target(acc, argument)
          ast.MethodProperty(..) | ast.AccessorProperty(..) -> acc
        }
      })
    _ -> acc
  }
}

fn mark_int_result(
  l: ir.Value,
  r: ir.Value,
  op: Build(ir.Value),
) -> Build(ir.Value) {
  case l, r {
    ir.ConstI32(_), _ | _, ir.ConstI32(_) -> anf.then(op, anf.mark_number)
    _, _ -> op
  }
}

fn is_nullish_const(v: ir.Value) -> Bool {
  case v {
    ir.ConstAtom("null") | ir.ConstAtom("undefined") -> True
    _ -> False
  }
}

fn with_kernel(
  kernel: String,
  general: String,
  l: ir.Value,
  r: ir.Value,
) -> Build(ir.Value) {
  use v <- anf.then(anf.host(kernel, [l, r]))
  use is_miss <- anf.then(anf.let_(ir.TermTest(ir.IsAtom, v)))
  anf.let_if(is_miss, anf.host(general, [l, r]), anf.pure(v))
}

// skipping toint32 is only safe for band with 0 <= c < 2^31
fn bitop_small_const(
  bif: String,
  kernel: String,
  general: String,
  l: ir.Value,
  r: ir.Value,
) -> Build(ir.Value) {
  case l, r {
    ir.ConstI32(c), _ if c >= 0 && c < 0x80000000 ->
      bitop_with_const(bif, kernel, general, r, l)
    _, ir.ConstI32(c) if c >= 0 && c < 0x80000000 ->
      bitop_with_const(bif, kernel, general, l, r)
    _, _ -> with_kernel(kernel, general, l, r)
  }
}

fn bitop_with_const(
  bif: String,
  kernel: String,
  general: String,
  v: ir.Value,
  c: ir.Value,
) -> Build(ir.Value) {
  use is_i <- anf.then(anf.is_int(v))
  anf.let_if(is_i, anf.host(bif, [v, c]), with_kernel(kernel, general, v, c))
}

// bare bsr/bsl only valid for l in [0, mask]
fn shift_small_const(
  bif: String,
  kernel: String,
  general: String,
  l: ir.Value,
  r: ir.Value,
) -> Build(ir.Value) {
  case r {
    ir.ConstI32(c) if c >= 0 && c < 32 -> {
      let mask = case bif {
        "bsl" -> int.bitwise_shift_left(1, 31 - c) - 1
        _ -> 0x7FFFFFFF
      }
      use is_i <- anf.then(anf.is_int(l))
      anf.let_if(
        is_i,
        {
          use m <- anf.then(anf.host("band", [l, ir.ConstI32(mask)]))
          use ok <- anf.then(anf.let_(ir.NumTerm(ir.NEq, m, l)))
          anf.let_if(ok, anf.host(bif, [l, r]), anf.host(kernel, [l, r]))
        },
        with_kernel(kernel, general, l, r),
      )
    }
    _ -> with_kernel(kernel, general, l, r)
  }
}

// consti32 carries unsigned bits, negatives box as w64
fn number_literal(n: ast.LiteralNumber) -> Build(ir.Value) {
  case const_num(n) {
    types.JInt(i) if i >= 0 ->
      anf.let_number(ir.Convert(ir.BoxInt(ir.W32), ir.ConstI32(i)))
    types.JInt(i) ->
      anf.let_number(ir.Convert(ir.BoxInt(ir.W64), ir.ConstI64(i)))
    types.JFloat(f) ->
      anf.then(
        anf.host("binary_to_float", [
          ir.ConstBinary(bit_array.from_string(float.to_string(f))),
        ]),
        anf.mark_number,
      )
    types.JPosInf -> anf.then(consts(), fn(consts) { anf.pure(consts.pos_inf) })
    types.JNegInf -> anf.then(consts(), fn(consts) { anf.pure(consts.neg_inf) })
    types.JNan -> anf.then(consts(), fn(consts) { anf.pure(consts.nan) })
  }
}

fn const_num(n: ast.LiteralNumber) -> types.JsNum {
  case n {
    ast.InfiniteNumber -> types.JPosInf
    ast.FiniteNumber(f) -> {
      let i = float.truncate(f)
      let integral = int.to_float(i) == f && !rt_val.is_neg_zero(f)
      case integral && i > -2_147_483_648 && i < 2_147_483_648 {
        True -> types.JInt(i)
        False -> types.JFloat(f)
      }
    }
  }
}

fn next_ic_site() -> Build(Int) {
  fn(e: Emitter, k) {
    k(e.next_ic_site, state.Emitter(..e, next_ic_site: e.next_ic_site + 1))
  }
}

// §13.2.8.5 holes concat via tostring, not toprimitive
fn emit_template_literal(parts: ast.TemplateParts(String)) -> Build(ir.Value) {
  list.fold(parts.tail, anf.str_lit(parts.head), fn(acc_b, part) {
    let ast.TemplateSpan(sub, quasi) = part
    use acc <- anf.then(acc_b)
    use v <- anf.then(expr(sub))
    use a1 <- anf.then(
      anf.miss_or(anf.host("add", [acc, v]), {
        use s <- anf.then(anf.host("to_string", [v]))
        anf.host("concat_loose", [acc, s])
      }),
    )
    case quasi {
      "" -> anf.pure(a1)
      _ -> {
        use q <- anf.then(anf.str_lit(quasi))
        anf.host("add", [a1, q])
      }
    }
  })
}

// §13.2.8.4 gettemplateobject caches one object per site key
fn emit_template_object(
  site: Int,
  quasis: List(ast.TemplateQuasi),
) -> Build(ir.Value) {
  use e <- anf.then(ask)
  let consts = e.consts
  let cooked =
    list.map(quasis, fn(q) {
      case q.cooked {
        Some(s) -> anf.str_lit(s)
        None -> anf.pure(consts.undef)
      }
    })
  let raw =
    list.map(quasis, fn(q) { ir.ConstBinary(bit_array.from_string(q.raw)) })
  use cooked <- anf.then(anf.seq(cooked))
  use cooked_l <- anf.then(anf.cons_list(cooked))
  use raw_l <- anf.then(anf.cons_list(raw))
  // a types.ModuleSite
  use site <- anf.then(
    anf.let_(
      ir.TermOp(ir.MakeTuple, [
        ir.ConstAtom("module_site"),
        ir.ConstBinary(bit_array.from_string(e.module_name)),
        ir.ConstI64(site),
      ]),
    ),
  )
  anf.host("get_template_object", [site, cooked_l, raw_l])
}

fn read_slot(slot: Int, boxed boxed: Bool) -> Build(ir.Value) {
  use e <- anf.then(ask)
  let v = ir.Var(state.get_slot_var(e, slot))
  case boxed {
    True -> anf.host("box_get", [v])
    False -> anf.pure(v)
  }
}

// top-level reads never fold because they may run before the var line
fn const_global(e: Emitter, name: String) -> Option(ir.Value) {
  case e.fn_scope == scope.root_scope_id {
    True -> None
    False -> option.from_result(dict.get(e.const_globals, name))
  }
}

fn emit_target_get(d: scope.BindingTarget, name: String) -> Build(ir.Value) {
  case d {
    scope.Local(slot:, boxed:, declared_kind: scope.VarBinding, ..) -> {
      use e <- anf.then(ask)
      case const_global(e, name) {
        Some(lit) -> anf.pure(lit)
        None -> read_slot(slot, boxed)
      }
    }
    // §9.1.1.1.6 tdz check unless init already emitted here
    scope.Local(slot:, boxed:, declared_kind:, ..) -> {
      use v <- anf.then(read_slot(slot, boxed))
      use e <- anf.then(ask)
      let checked = case declared_kind {
        scope.LetBinding | scope.ConstBinding | scope.FnNameBinding ->
          !set.contains(e.initialized_slots, slot)
        _ -> False
      }
      case checked {
        False -> anf.pure(v)
        True -> {
          use Nil <- anf.then(anf.tdz_check(v, name))
          anf.pure(v)
        }
      }
    }
    scope.Global(name: g) -> {
      use e <- anf.then(ask)
      case state.lookup_slotted_global(e, g) {
        Some(slot) -> read_slot(slot, boxed: True)
        None ->
          case const_global(e, g) {
            Some(lit) -> anf.pure(lit)
            None -> global_read(e, g)
          }
      }
    }
  }
}

fn global_read(e: Emitter, g: String) -> Build(ir.Value) {
  use key <- anf.then(anf.named_key(bit_array.from_string(g)))
  case e.fn_scope == scope.root_scope_id {
    True -> anf.host("global_get", [key])
    False -> {
      use site <- anf.then(next_ic_site())
      let site = ir.ConstI32(site)
      use v <- anf.then(anf.host("global_get_ic", [key, site]))
      use is_miss <- anf.then(
        anf.let_(ir.NumTerm(ir.NEq, v, ir.ConstAtom("miss"))),
      )
      anf.let_if(
        is_miss,
        anf.host("global_get_ic_fill", [key, site]),
        anf.pure(v),
      )
    }
  }
}

fn resolve_lexical(
  e: Emitter,
  ref: lexical.LexicalRef,
) -> Option(#(Int, Bool)) {
  let info = state.fn_info(e)
  case lexical.slot_of(info.lexical, ref) {
    Some(slot) -> Some(#(slot, state.lexical_is_boxed(e, info, ref)))
    None ->
      case dict.get(info.lexical_captures, ref) {
        Ok(slot) -> Some(#(slot, True))
        Error(Nil) -> None
      }
  }
}

fn emit_lexical(ref: lexical.LexicalRef) -> Build(ir.Value) {
  use e <- anf.then(ask)
  use v <- anf.then(lexical_value(ref))
  case ref, e.this_tdz {
    lexical.ThisRef, True -> {
      use _ <- anf.then(anf.host("check_this", [v]))
      anf.pure(v)
    }
    _, _ -> anf.pure(v)
  }
}

fn lexical_value(ref: lexical.LexicalRef) -> Build(ir.Value) {
  use e <- anf.then(ask)
  case resolve_lexical(e, ref) {
    Some(#(slot, boxed)) -> read_slot(slot, boxed)
    None -> anf.pure(e.consts.undef)
  }
}

pub fn derived_return_value(v: ir.Value) -> Build(ir.Value) {
  use consts <- anf.then(consts())
  use is_undef <- anf.then(anf.let_(ir.NumTerm(ir.NEq, v, consts.undef)))
  anf.let_if(is_undef, lexical_value(lexical.ThisRef), anf.pure(v))
}

// §10.2.4 bindthisvalue throws if this is already initialised
fn set_lexical_this(v: ir.Value) -> Build(Nil) {
  use e <- anf.then(ask)
  case resolve_lexical(e, lexical.ThisRef) {
    None -> anf.pure(Nil)
    Some(#(slot, boxed)) -> {
      use _ <- anf.then(this_check_init(slot, boxed))
      anf.host_unit("box_set", [ir.Var(state.get_slot_var(e, slot)), v])
    }
  }
}

fn this_check_init(slot: Int, boxed boxed: Bool) -> Build(Nil) {
  use consts <- anf.then(consts())
  use cur <- anf.then(read_slot(slot, boxed))
  // compare by term identity because the sentinel is not a js value
  use is_tdz <- anf.then(anf.let_(ir.NumTerm(ir.NEq, cur, consts.tdz)))
  use _ <- anf.then(anf.let_if(
    is_tdz,
    anf.pure(consts.undef),
    throw_at_rt(
      "throw_reference_error",
      "Super constructor may only be called once",
    ),
  ))
  anf.pure(Nil)
}

fn to_property_key(v: ir.Value) -> Build(ir.Value) {
  use k <- anf.then(anf.host("property_key_of", [v]))
  use is_miss <- anf.then(anf.let_(ir.TermTest(ir.IsAtom, k)))
  anf.let_if(is_miss, anf.host("to_property_key", [v]), anf.pure(k))
}

// §6.2.5.5 toobject(base) happens before key coercion
fn to_property_key_of(base: ir.Value, v: ir.Value) -> Build(ir.Value) {
  use k <- anf.then(anf.host("property_key_of", [v]))
  use is_miss <- anf.then(anf.let_(ir.TermTest(ir.IsAtom, k)))
  anf.let_if(is_miss, anf.host("to_property_key_of", [base, v]), anf.pure(k))
}

pub fn emit_key(pk: ast.PropertyName) -> Build(ir.Value) {
  case pk {
    ast.IdentifierName(..)
    | ast.StringName(..)
    | ast.NumberName(..)
    | ast.BigIntName(..) -> anf.object_key_lit(pk)
    ast.PrivateName(name:, ..) -> emit_identifier(name)
    ast.ComputedName(expression:) -> {
      use v <- anf.then(expr(expression))
      to_property_key(v)
    }
  }
}

// a pattern's read of key off source; a plain name is cached like source.name
pub fn get_pattern_prop(
  source: ir.Value,
  key: ast.PropertyName,
  emitted_key: ir.Value,
) -> Build(ir.Value) {
  case key {
    ast.IdentifierName(name:, ..) ->
      get_named("get_named_ic", source, bit_array.from_string(name))
    _ -> anf.host("get_prop", [source, emitted_key])
  }
}

fn emit_key_from_prop(prop: ast.MemberProperty) -> Build(ir.Value) {
  case prop {
    ast.Dot(name: "#" <> _ as name, ..) -> emit_identifier(name)
    ast.Dot(name:, span:) ->
      anf.object_key_lit(ast.IdentifierName(name:, span:))
    ast.Bracket(expression:) -> {
      use v <- anf.then(expr(expression))
      to_property_key(v)
    }
  }
}

fn is_private_prop(prop: ast.MemberProperty) -> Bool {
  case prop {
    ast.Dot(name: "#" <> _, ..) -> True
    _ -> False
  }
}

fn math_kernel_op(
  obj: ast.Expression,
  prop: ast.MemberProperty,
  args: List(ast.Expression),
) -> Option(String) {
  case obj, prop, ast_util.has_spread_arg(args) {
    ast.Identifier(name: "Math", ..), ast.Dot(name: m, ..), False ->
      case m, list.length(args) {
        "sqrt", 1 -> Some("math_sqrt")
        "floor", 1 -> Some("math_floor")
        "abs", 1 -> Some("math_abs")
        "pow", 2 -> Some("math_pow")
        "min", 2 -> Some("math_min")
        "max", 2 -> Some("math_max")
        _, _ -> None
      }
    _, _, _ -> None
  }
}

fn static_dot_key(prop: ast.MemberProperty) -> Option(BitArray) {
  case prop {
    ast.Dot(name: "#" <> _, ..) -> None
    ast.Dot(name:, ..) -> Some(bit_array.from_string(name))
    ast.Bracket(..) -> None
  }
}

// compare against the miss atom since undefined and null are valid hits
fn get_named(
  probe: String,
  obj: ir.Value,
  key_bytes: BitArray,
) -> Build(ir.Value) {
  use site <- anf.then(next_ic_site())
  use key <- anf.then(anf.named_key(key_bytes))
  let site = ir.ConstI32(site)
  use v <- anf.then(anf.host(probe, [obj, key, site]))
  use ic_miss <- anf.then(anf.let_(ir.NumTerm(ir.NEq, v, ir.ConstAtom("miss"))))
  anf.let_if(ic_miss, anf.host("get_named", [obj, key, site]), anf.pure(v))
}

fn set_named_ic(
  obj: ir.Value,
  key_bytes: BitArray,
  v: ir.Value,
) -> Build(ir.Value) {
  use e <- anf.then(ask)
  let strict = case e.strict {
    True -> ir.ConstAtom("true")
    False -> ir.ConstAtom("false")
  }
  use site <- anf.then(next_ic_site())
  use key <- anf.then(anf.named_key(key_bytes))
  use _ <- anf.then(
    anf.host("set_named_ic", [
      obj,
      key,
      v,
      strict,
      ir.ConstI32(site),
    ]),
  )
  anf.pure(v)
}

// obj.key = value with a static key
pub type PropWrite {
  PropWrite(object: ast.Expression, key: BitArray, value: ast.Expression)
}

pub type PropWriteRun {
  PropWriteRun(object: ast.Expression, first: PropWrite, rest: List(PropWrite))
}

// every value after the first must be safe to reorder, so nobody can tell
pub fn prop_write_run(
  e: Emitter,
  ss: List(ast.StmtWithLine),
) -> Option(#(PropWriteRun, List(ast.StmtWithLine))) {
  case ss {
    [ast.StmtWithLine(statement: s, ..), ..tail] ->
      case prop_write(s) {
        Some(PropWrite(object:, ..) as first) ->
          case is_reorder_safe_receiver(e, object) {
            True -> {
              let #(rest, tail) = prop_write_tail(e, object, tail, [])
              case rest {
                [] -> None
                _ -> Some(#(PropWriteRun(object:, first:, rest:), tail))
              }
            }
            False -> None
          }
        None -> None
      }
    [] -> None
  }
}

fn prop_write_tail(
  e: Emitter,
  object: ast.Expression,
  ss: List(ast.StmtWithLine),
  acc: List(PropWrite),
) -> #(List(PropWrite), List(ast.StmtWithLine)) {
  let done = fn() { #(list.reverse(acc), ss) }
  case ss {
    [ast.StmtWithLine(statement: s, ..), ..tail] ->
      case prop_write(s) {
        Some(PropWrite(object: o, value:, ..) as write) ->
          case same_receiver(object, o) && is_reorder_safe(e, value) {
            True -> prop_write_tail(e, object, tail, [write, ..acc])
            False -> done()
          }
        None -> done()
      }
    [] -> done()
  }
}

fn prop_write(s: ast.Statement) -> Option(PropWrite) {
  case s {
    ast.ExpressionStatement(
      expression: ast.AssignmentExpression(
        operator: ast.Assign,
        left: ast.MemberExpression(object:, property:, ..),
        right:,
        ..,
      ),
      ..,
    ) ->
      case static_dot_key(property) {
        Some(key) -> Some(PropWrite(object:, key:, value: right))
        None -> None
      }
    _ -> None
  }
}

fn same_receiver(a: ast.Expression, b: ast.Expression) -> Bool {
  case a, b {
    ast.ThisExpression(_), ast.ThisExpression(_) -> True
    ast.Identifier(name: x, ..), ast.Identifier(name: y, ..) -> x == y
    _, _ -> False
  }
}

fn is_reorder_safe_receiver(e: Emitter, ex: ast.Expression) -> Bool {
  case ex {
    ast.ThisExpression(_) -> !e.this_tdz
    ast.Identifier(name:, ..) -> is_plain_unboxed_local(e, name)
    _ -> False
  }
}

fn is_plain_unboxed_local(e: Emitter, name: String) -> Bool {
  case state.resolve(e, name) {
    scope.Plain(scope.Local(slot:, boxed: False, declared_kind:, ..)) ->
      case declared_kind {
        scope.VarBinding | scope.ParamBinding -> True
        scope.LetBinding | scope.ConstBinding | scope.FnNameBinding ->
          set.contains(e.initialized_slots, slot)
        _ -> False
      }
    _ -> False
  }
}

fn is_reorder_safe(e: Emitter, ex: ast.Expression) -> Bool {
  case ex {
    ast.NumberLiteral(..)
    | ast.StringLiteral(..)
    | ast.BooleanLiteral(..)
    | ast.NullLiteral(..)
    | ast.UndefinedExpression(..) -> True
    ast.ThisExpression(_) -> !e.this_tdz
    ast.Identifier(name:, ..) -> is_plain_unboxed_local(e, name)
    ast.ParenthesizedExpression(_, inner) -> is_reorder_safe(e, inner)
    ast.UnaryExpression(
      operator: ast.Negate,
      argument: ast.NumberLiteral(..),
      ..,
    ) -> True
    ast.UnaryExpression(operator: ast.LogicalNot, argument:, ..) ->
      is_reorder_safe(e, argument)
    ast.LogicalExpression(left:, right:, ..) ->
      is_reorder_safe(e, left) && is_reorder_safe(e, right)
    ast.ConditionalExpression(condition:, consequent:, alternate:, ..) ->
      is_reorder_safe(e, condition)
      && is_reorder_safe(e, consequent)
      && is_reorder_safe(e, alternate)
    _ -> False
  }
}

pub fn emit_prop_write_run(run: PropWriteRun) -> Build(ir.Value) {
  let PropWriteRun(object:, first: PropWrite(key: k0, value: v0, ..), rest:) =
    run
  use obj <- anf.then(expr(object))
  use v0 <- anf.then(expr(v0))
  use vs <- anf.then(anf.seq(list.map(rest, fn(p) { expr(p.value) })))
  use keys <- anf.then(
    anf.seq([
      anf.named_key(k0),
      ..list.map(rest, fn(p) { anf.named_key(p.key) })
    ]),
  )
  use keys <- anf.then(anf.cons_list(keys))
  use vals <- anf.then(anf.cons_list([v0, ..vs]))
  use e <- anf.then(ask)
  let strict = case e.strict {
    True -> ir.ConstAtom("true")
    False -> ir.ConstAtom("false")
  }
  use site <- anf.then(next_ic_site())
  anf.host("set_named_init_ic", [obj, keys, vals, strict, ir.ConstI32(site)])
}

// §13.15.2 step 6.b.iv strict failed set throws
pub fn set_prop_op_name(strict: Bool) -> String {
  case strict {
    True -> "set_prop_strict"
    False -> "set_prop"
  }
}

fn set_prop_op() -> Build(String) {
  use e <- anf.then(ask)
  anf.pure(set_prop_op_name(e.strict))
}

// §13.5.1.2 step 5.b.i strict failed delete throws
fn delete_prop_op() -> Build(String) {
  use e <- anf.then(ask)
  anf.pure(case e.strict {
    True -> "delete_prop_strict"
    False -> "delete_prop"
  })
}

// callers own topropertykey so read-modify-write coerces once
fn get_elem(
  obj: ir.Value,
  idx: ir.Value,
  general: Build(ir.Value),
) -> Build(ir.Value) {
  anf.miss_or(anf.host("get_elem", [obj, idx]), general)
}

fn set_elem(
  obj: ir.Value,
  idx: ir.Value,
  v: ir.Value,
  general: Build(ir.Value),
) -> Build(ir.Value) {
  use r <- anf.then(anf.host("set_elem", [obj, idx, v]))
  use is_miss <- anf.then(anf.let_(ir.TermTest(ir.IsAtom, r)))
  use _ <- anf.then(anf.let_if(is_miss, general, anf.pure(v)))
  anf.pure(v)
}

fn emit_member_get(obj: ir.Value, prop: ast.MemberProperty) -> Build(ir.Value) {
  case static_dot_key(prop) {
    Some(key_bytes) -> get_named("get_named_ic", obj, key_bytes)
    None ->
      case prop {
        ast.Bracket(expression:) -> {
          use idx <- anf.then(expr(expression))
          get_elem(obj, idx, anf.host("get_elem_general", [obj, idx]))
        }
        _ -> {
          use k <- anf.then(emit_key_from_prop(prop))
          case is_private_prop(prop) {
            True -> anf.host("private_get", [obj, k])
            False -> anf.host("get_prop", [obj, k])
          }
        }
      }
  }
}

fn emit_super_get(prop: ast.MemberProperty) -> Build(ir.Value) {
  use this <- anf.then(emit_lexical(lexical.ThisRef))
  use ho <- anf.then(emit_lexical(lexical.HomeObjectRef))
  use k <- anf.then(emit_key_from_prop(prop))
  anf.host("super_get", [ho, this, k])
}

fn emit_args_list(args: List(ast.Expression)) -> Build(ir.Value) {
  case ast_util.has_spread_arg(args) {
    False -> anf.then(anf.seq(list.map(args, expr)), anf.cons_list)
    True -> {
      use acc0 <- anf.then(anf.host("empty_list", []))
      fold_args_spread(args, acc0)
    }
  }
}

fn fold_args_spread(
  args: List(ast.Expression),
  acc: ir.Value,
) -> Build(ir.Value) {
  case args {
    [] -> anf.pure(acc)
    [ast.SpreadElement(_, arg), ..rest] -> {
      use v <- anf.then(expr(arg))
      use acc <- anf.then(anf.host("spread_into_list", [acc, v]))
      fold_args_spread(rest, acc)
    }
    [arg, ..rest] -> {
      use v <- anf.then(expr(arg))
      use acc <- anf.then(anf.host("list_append_one", [acc, v]))
      fold_args_spread(rest, acc)
    }
  }
}

fn emit_call(f: ir.Value, this: ir.Value, args_l: ir.Value) -> Build(ir.Value) {
  anf.host("call_by_kind", [f, this, args_l])
}

fn emit_call_pos(
  f: ir.Value,
  this: ir.Value,
  pos: List(ir.Value),
) -> Build(ir.Value) {
  case pos {
    [] | [_] | [_, _] | [_, _, _] ->
      anf.host("call_by_kind" <> int.to_string(list.length(pos)), [
        f,
        this,
        ..pos
      ])
    _ -> {
      use args_l <- anf.then(anf.cons_list(pos))
      emit_call(f, this, args_l)
    }
  }
}

type CallArgs {
  Consed(ir.Value)
  Positional(List(ir.Value))
}

// direct_callee = {Code, This, none | {some, {direct_entry, Code, Arity, TakesThis}}}
fn emit_call_with_direct_callee(
  direct_callee: ir.Value,
  f: ir.Value,
  this: ir.Value,
  args: CallArgs,
) -> Build(ir.Value) {
  // pos values are already let-bound, so each arm can cons them safely
  let cons_args = case args {
    Consed(v) -> anf.pure(v)
    Positional(pos) -> anf.cons_list(pos)
  }
  use is_direct <- anf.then(anf.let_(ir.TermTest(ir.IsTuple, direct_callee)))
  let direct_call = {
    use consts <- anf.then(consts())
    use code <- anf.then(anf.let_(anf.tuple_get(direct_callee, 0)))
    use this_r <- anf.then(anf.let_(anf.tuple_get(direct_callee, 1)))
    let frame_path = {
      use args_l <- anf.then(cons_args)
      use frame <- anf.then(
        anf.make_tuple([this_r, f, consts.undef, consts.undef]),
      )
      anf.let_(ir.CallClosure(code, [frame, args_l]))
    }
    case args {
      Consed(_) -> frame_path
      Positional(pos) -> {
        use direct_entry <- anf.then(anf.let_(anf.tuple_get(direct_callee, 2)))
        use is_some <- anf.then(anf.let_(ir.TermTest(ir.IsTuple, direct_entry)))
        let direct_path = {
          use inner <- anf.then(anf.let_(anf.tuple_get(direct_entry, 1)))
          use direct_code <- anf.then(anf.let_(anf.tuple_get(inner, 1)))
          use arity <- anf.then(anf.let_(anf.tuple_get(inner, 2)))
          use takes_this <- anf.then(anf.let_(anf.tuple_get(inner, 3)))
          use n <- anf.then(
            anf.let_(ir.Convert(
              ir.BoxInt(ir.W32),
              ir.ConstI32(list.length(pos)),
            )),
          )
          use ok <- anf.then(anf.let_(ir.NumTerm(ir.NEq, arity, n)))
          anf.let_if(
            ok,
            {
              use nt <- anf.then(
                anf.let_(ir.NumTerm(ir.NEq, takes_this, consts.true_)),
              )
              anf.let_if(
                nt,
                anf.let_(ir.CallClosure(direct_code, [this_r, ..pos])),
                anf.let_(ir.CallClosure(direct_code, pos)),
              )
            },
            frame_path,
          )
        }
        anf.let_if(is_some, direct_path, frame_path)
      }
    }
  }
  anf.let_if(is_direct, direct_call, case args {
    Consed(args_l) -> emit_call(f, this, args_l)
    Positional(pos) -> emit_call_pos(f, this, pos)
  })
}

// args evaluate once, before the probe
fn emit_member_call(
  o: ir.Value,
  prop: ast.MemberProperty,
  args: List(ast.Expression),
) -> Build(ir.Value) {
  case ast_util.has_spread_arg(args) {
    True -> {
      use f <- anf.then(emit_member_get(o, prop))
      use args_l <- anf.then(emit_args_list(args))
      emit_call(f, o, args_l)
    }
    False ->
      case static_dot_key(prop) {
        None -> {
          // computed key evals before args, §13.3.6
          use f <- anf.then(emit_member_get(o, prop))
          use pos <- anf.then(anf.seq(list.map(args, expr)))
          emit_call_pos(f, o, pos)
        }
        Some(key_bytes) -> {
          use pos <- anf.then(anf.seq(list.map(args, expr)))
          call_method_ic_pos(o, key_bytes, pos)
        }
      }
  }
}

fn call_method_ic_pos(
  recv: ir.Value,
  key_bytes: BitArray,
  pos: List(ir.Value),
) -> Build(ir.Value) {
  case pos {
    [] | [_] | [_, _] | [_, _, _] -> {
      use MethodSites(site, rsite) <- anf.then(method_sites())
      use key <- anf.then(anf.named_key(key_bytes))
      anf.host("call_method_ic" <> int.to_string(list.length(pos)), [
        recv,
        key,
        site,
        rsite,
        ..pos
      ])
    }
    _ -> {
      use args_l <- anf.then(anf.cons_list(pos))
      call_method_ic(recv, key_bytes, args_l)
    }
  }
}

fn call_method_ic(
  recv: ir.Value,
  key_bytes: BitArray,
  args_l: ir.Value,
) -> Build(ir.Value) {
  use MethodSites(site, rsite) <- anf.then(method_sites())
  use key <- anf.then(anf.named_key(key_bytes))
  anf.host("call_method_ic", [
    recv,
    key,
    args_l,
    site,
    rsite,
  ])
}

type MethodSites {
  MethodSites(call_site: ir.Value, receiver_site: ir.Value)
}

fn method_sites() -> Build(MethodSites) {
  use site <- anf.then(next_ic_site())
  use rsite <- anf.then(next_ic_site())
  anf.pure(MethodSites(ir.ConstI32(site), ir.ConstI32(rsite)))
}

// §13.3.7.1 step 12 initialize instance elements
fn emit_field_init_call() -> Build(Nil) {
  use init_fn <- anf.then(emit_identifier(ast_util.class_fields_init))
  use consts <- anf.then(consts())
  use this <- anf.then(emit_lexical(lexical.ThisRef))
  use _ <- anf.then(anf.nullish_if(
    init_fn,
    anf.pure(consts.undef),
    anf.then(anf.cons_list([]), fn(nil_args) {
      emit_call(init_fn, this, nil_args)
    }),
  ))
  anf.pure(Nil)
}

// §13.3.7.1 supercall
fn emit_super_call(args: List(ast.Expression)) -> Build(ir.Value) {
  use af <- anf.then(emit_lexical(lexical.ActiveFuncRef))
  use nt <- anf.then(emit_lexical(lexical.NewTargetRef))
  use e <- anf.then(ask)
  use args_l <- anf.then(case e.default_ctor, e.raw_args_var {
    True, Some(raw) -> anf.pure(ir.Var(raw))
    _, _ -> emit_args_list(args)
  })
  use inst <- anf.then(anf.host("super_call", [af, args_l, nt]))
  use _ <- anf.then(set_lexical_this(inst))
  use e <- anf.then(ask)
  use _ <- anf.then(case e.field_init {
    state.FieldInitAfterSuper -> emit_field_init_call()
    state.NoFieldInit -> anf.pure(Nil)
  })
  anf.pure(inst)
}

// §13.3.9.1 a nullish link ends the optional chain with undefined

fn emit_chain_root(ex: ast.Expression) -> Build(ir.Value) {
  use consts <- anf.then(consts())
  anf.let_block(fn(exit) { emit_chain(ex, exit, consts.undef) })
}

fn emit_chain(
  ex: ast.Expression,
  exit: String,
  undef: ir.Value,
) -> Build(ir.Value) {
  case ast_util.chain_has_optional(ex) {
    False -> expr(ex)
    True ->
      case ex {
        ast.MemberExpression(_, obj, prop)
        | ast.OptionalMemberExpression(_, obj, prop) -> {
          use o <- anf.then(chain_obj(ex, obj, exit, undef))
          emit_member_get(o, prop)
        }
        ast.CallExpression(_, callee, args) ->
          case callee {
            ast.MemberExpression(_, ast.SuperExpression(_), _) -> {
              use pair <- anf.then(emit_chain_callee(callee, exit, undef))
              use args_l <- anf.then(emit_args_list(args))
              emit_call(pair.callee, pair.this, args_l)
            }
            ast.MemberExpression(_, obj, prop)
            | ast.OptionalMemberExpression(_, obj, prop) -> {
              use o <- anf.then(chain_obj(callee, obj, exit, undef))
              emit_member_call(o, prop, args)
            }
            _ -> {
              use pair <- anf.then(emit_chain_callee(callee, exit, undef))
              use args_l <- anf.then(emit_args_list(args))
              emit_call(pair.callee, pair.this, args_l)
            }
          }
        ast.OptionalCallExpression(_, callee, args) -> {
          use pair <- anf.then(emit_chain_callee(callee, exit, undef))
          use f <- anf.then(chain_guard(pair.callee, exit, undef))
          use args_l <- anf.then(emit_args_list(args))
          emit_call(f, pair.this, args_l)
        }
        _ -> expr(ex)
      }
  }
}

fn chain_guard(v: ir.Value, exit: String, undef: ir.Value) -> Build(ir.Value) {
  use is_nul <- anf.then(anf.host_bool("is_nullish", [v]))
  anf.let_if(is_nul, fn(e, _k) { #(ir.Break(exit, [undef]), e) }, anf.pure(v))
}

fn chain_obj(
  link: ast.Expression,
  obj: ast.Expression,
  exit: String,
  undef: ir.Value,
) -> Build(ir.Value) {
  use o <- anf.then(emit_chain(obj, exit, undef))
  case link {
    ast.OptionalMemberExpression(..) -> chain_guard(o, exit, undef)
    _ -> anf.pure(o)
  }
}

type CalleeAndThis {
  CalleeAndThis(callee: ir.Value, this: ir.Value)
}

fn emit_chain_callee(
  callee: ast.Expression,
  exit: String,
  undef: ir.Value,
) -> Build(CalleeAndThis) {
  case callee {
    ast.MemberExpression(_, ast.SuperExpression(_), prop) -> {
      use f <- anf.then(emit_super_get(prop))
      use this <- anf.then(emit_lexical(lexical.ThisRef))
      anf.pure(CalleeAndThis(f, this))
    }
    ast.MemberExpression(_, obj, prop)
    | ast.OptionalMemberExpression(_, obj, prop) -> {
      use o <- anf.then(chain_obj(callee, obj, exit, undef))
      use f <- anf.then(emit_member_get(o, prop))
      anf.pure(CalleeAndThis(f, o))
    }
    ast.ParenthesizedExpression(..) ->
      emit_callee_in_parens(ast_util.unwrap_parens(callee))
    _ -> {
      use f <- anf.then(emit_chain(callee, exit, undef))
      use consts <- anf.then(consts())
      anf.pure(CalleeAndThis(f, consts.undef))
    }
  }
}

// (a.b)() is a call on a, as a.b() is. In (a?.b)() the chain ends at the
// parenthesis, so the call runs even where a is nullish
fn emit_callee_in_parens(callee: ast.Expression) -> Build(CalleeAndThis) {
  use consts <- anf.then(consts())
  use nullish <- anf.then(anf.make_tuple([consts.undef, consts.undef]))
  use pair <- anf.then({
    use exit <- anf.let_block
    use pair <- anf.then(emit_chain_callee(callee, exit, nullish))
    anf.make_tuple([pair.callee, pair.this])
  })
  use f <- anf.then(anf.let_(anf.tuple_get(pair, 0)))
  use this <- anf.then(anf.let_(anf.tuple_get(pair, 1)))
  anf.pure(CalleeAndThis(f, this))
}

// §13.5.3 typeof unresolvable is "undefined", never throws
fn emit_typeof_ident(name: String) -> Build(ir.Value) {
  use e <- anf.then(ask)
  case state.resolve(e, name) {
    scope.Plain(scope.Local(..) as d) -> {
      use v <- anf.then(emit_target_get(d, name))
      anf.host("type_of", [v])
    }
    scope.Plain(scope.Global(name: g)) ->
      anf.host("global_typeof", [ir.ConstBinary(bit_array.from_string(g))])
    scope.WithChain(..) -> throw_unsupported_lookup(name)
  }
}

// §13.5.1.2 delete of a plain name, which is sloppy-mode only
fn emit_delete_ident(name: String) -> Build(ir.Value) {
  use e <- anf.then(ask)
  case state.resolve(e, name) {
    scope.Plain(scope.Local(..)) -> anf.pure(e.consts.false_)
    scope.Plain(scope.Global(name: g)) ->
      anf.host("global_delete", [ir.ConstBinary(bit_array.from_string(g))])
    scope.WithChain(..) -> throw_unsupported_lookup(name)
  }
}

fn emit_delete(arg: ast.Expression) -> Build(ir.Value) {
  use consts <- anf.then(consts())
  case ast_util.unwrap_parens(arg) {
    // delete super.x throws after evaluating this and key
    ast.MemberExpression(_, ast.SuperExpression(_), property) -> {
      use _ <- anf.then(emit_lexical(lexical.ThisRef))
      use _ <- anf.then(case property {
        ast.Bracket(expression:) -> expr(expression)
        ast.Dot(..) -> anf.pure(consts.undef)
      })
      throw_at_rt("throw_reference_error", "Unsupported reference to 'super'")
    }
    ast.MemberExpression(_, obj, prop) -> {
      use ov <- anf.then(expr(obj))
      use k <- anf.then(case prop {
        ast.Bracket(expression:) -> {
          use v <- anf.then(expr(expression))
          to_property_key_of(ov, v)
        }
        _ -> emit_key_from_prop(prop)
      })
      use op <- anf.then(delete_prop_op())
      anf.host(op, [ov, k])
    }
    ast.Identifier(name:, ..) -> emit_delete_ident(name)
    other -> {
      use _ <- anf.then(expr(other))
      anf.pure(consts.true_)
    }
  }
}

fn emit_unary(op: ast.UnaryOp, arg: ast.Expression) -> Build(ir.Value) {
  case op {
    ast.TypeOf ->
      case ast_util.unwrap_parens(arg) {
        ast.Identifier(name:, ..) -> emit_typeof_ident(name)
        inner -> {
          use v <- anf.then(expr(inner))
          anf.host("type_of", [v])
        }
      }
    ast.Delete -> emit_delete(arg)
    ast.Void -> {
      use _ <- anf.then(expr(arg))
      use consts <- anf.then(consts())
      anf.pure(consts.undef)
    }
    ast.LogicalNot -> {
      use c <- anf.then(emit_cond_i32(arg))
      use consts <- anf.then(consts())
      anf.let_if(c, anf.pure(consts.false_), anf.pure(consts.true_))
    }
    ast.Negate ->
      case ast_util.unwrap_parens(arg) {
        ast.NumberLiteral(_, ast.FiniteNumber(f)) ->
          number_literal(ast.FiniteNumber(float.negate(f)))
        _ -> anf.then(expr(arg), anf.guarded_neg)
      }
    ast.UnaryPlus -> anf.then(expr(arg), fn(v) { anf.host("plus", [v]) })
    ast.BitwiseNot ->
      anf.then(expr(arg), fn(v) {
        use r <- anf.then(anf.host("bitnot", [v]))
        use is_miss <- anf.then(anf.let_(ir.TermTest(ir.IsAtom, r)))
        anf.let_if(is_miss, anf.host("bitnot_general", [v]), anf.pure(r))
      })
  }
}

fn emit_apply_args_general(
  inner: ast.Expression,
  recv_arg: ast.Expression,
  args_list: ir.Value,
) -> Build(ir.Value) {
  use f <- anf.then(expr(inner))
  use recv <- anf.then(expr(recv_arg))
  emit_call(f, recv, args_list)
}

fn emit_apply_arguments(
  inner: ast.Expression,
  recv_arg: ast.Expression,
  args_list: ir.Value,
) -> Build(ir.Value) {
  case ast_util.unwrap_parens(inner), ast_util.unwrap_parens(recv_arg) {
    ast.MemberExpression(_, ast.ThisExpression(_), mprop), ast.ThisExpression(_)
    ->
      case static_dot_key(mprop) {
        Some(key_bytes) -> {
          use this <- anf.then(emit_lexical(lexical.ThisRef))
          call_method_ic(this, key_bytes, args_list)
        }
        None -> emit_apply_args_general(inner, recv_arg, args_list)
      }
    _, _ -> emit_apply_args_general(inner, recv_arg, args_list)
  }
}

fn emit_plain_call(ex: ast.Expression) -> Build(ir.Value) {
  let assert ast.CallExpression(span, callee, args) = ex
  case callee {
    ast.SuperExpression(_) -> emit_super_call(args)
    ast.MemberExpression(_, ast.SuperExpression(_), prop) -> {
      use f <- anf.then(emit_super_get(prop))
      use this <- anf.then(emit_lexical(lexical.ThisRef))
      use args_l <- anf.then(emit_args_list(args))
      emit_call(f, this, args_l)
    }
    // only when arguments is the implicit binding, not a shadow
    ast.MemberExpression(_, inner, ast.Dot(name: "apply", ..) as prop) -> {
      use e <- anf.then(ask)
      case args, e.raw_args_var, state.arguments_is_implicit(e) {
        [recv_arg, ast.Identifier(name: "arguments", ..)], Some(raw), True ->
          emit_apply_arguments(inner, recv_arg, ir.Var(raw))
        _, _, _ -> {
          use o <- anf.then(expr(inner))
          emit_member_call(o, prop, args)
        }
      }
    }
    ast.MemberExpression(_, obj, prop) -> {
      let member_call = fn() {
        use o <- anf.then(expr(obj))
        emit_member_call(o, prop, args)
      }
      case math_kernel_op(obj, prop, args) {
        Some(op) -> {
          use e <- anf.then(ask)
          case is_untouched_global(e, "Math") {
            True -> emit_math_builtin_call(op, args)
            False -> member_call()
          }
        }
        None -> member_call()
      }
    }
    // §13.3.6.1 callee and args evaluate before the eval throw
    ast.Identifier(name: "eval", ..) -> {
      use _ <- anf.then(expr(callee))
      use _ <- anf.then(emit_args_list(args))
      throw_at_rt("throw_type_error", "unsupported: direct eval")
    }
    _ ->
      case ast_util.unwrap_parens(callee) {
        ast.FunctionExpression(
          name: None,
          params:,
          body:,
          is_generator: False,
          is_async: False,
          ..,
        ) ->
          emit_iife(
            callee,
            state.FnExpr(self_name: None, is_generator: False, is_async: False),
            params,
            state.StmtBody(body),
            args,
          )
        ast.ArrowFunctionExpression(params:, body:, is_async: False, ..) ->
          emit_iife(
            callee,
            state.Arrow(is_async: False),
            params,
            case body {
              ast.ArrowBodyBlock(stmts) -> state.StmtBody(stmts)
              ast.ArrowBodyExpression(x) -> state.ExprBody(x)
            },
            args,
          )
        ast.MemberExpression(..) as member
        | ast.OptionalMemberExpression(..) as member ->
          case ast_util.chain_has_optional(member) {
            False -> emit_plain_call(ast.CallExpression(span, member, args))
            True -> {
              use pair <- anf.then(emit_callee_in_parens(member))
              use args_l <- anf.then(emit_args_list(args))
              emit_call(pair.callee, pair.this, args_l)
            }
          }
        _ -> emit_generic_call(callee, args)
      }
  }
}

fn is_untouched_global(e: Emitter, name: String) -> Bool {
  case state.resolve(e, name), state.lookup_slotted_global(e, name) {
    scope.Plain(scope.Global(_)), None -> True
    _, _ -> False
  }
}

fn emit_math_builtin_call(
  op: String,
  args: List(ast.Expression),
) -> Build(ir.Value) {
  use pos <- anf.then(anf.seq(list.map(args, expr)))
  use v <- anf.then(anf.host(op, pos))
  // compare against the miss atom because js_nan and js_inf are atoms too
  use is_miss <- anf.then(anf.let_(ir.NumTerm(ir.NEq, v, ir.ConstAtom("miss"))))
  anf.let_if(
    is_miss,
    {
      // plus returns wire jsval, to_number does not
      use coerced <- anf.then(
        anf.seq(list.map(pos, fn(a) { anf.host("plus", [a]) })),
      )
      anf.host(op, coerced)
    },
    anf.pure(v),
  )
}

fn emit_generic_call(
  callee: ast.Expression,
  args: List(ast.Expression),
) -> Build(ir.Value) {
  use consts <- anf.then(consts())
  use e <- anf.then(ask)
  let direct_callee = case ast_util.unwrap_parens(callee) {
    ast.Identifier(name:, ..) ->
      case state.resolve(e, name) {
        scope.Plain(scope.Local(slot:, boxed: False, ..)) ->
          state.lookup_invariant_callee(e, state.PlainSlot(slot))
        scope.Plain(scope.Local(slot:, boxed: True, ..)) ->
          state.lookup_invariant_callee(e, state.BoxedSlot(slot))
        _ -> None
      }
    _ -> None
  }
  use f <- anf.then(expr(callee))
  case ast_util.has_spread_arg(args) {
    False -> {
      use pos <- anf.then(anf.seq(list.map(args, expr)))
      case direct_callee {
        Some(dc) ->
          emit_call_with_direct_callee(dc, f, consts.undef, Positional(pos))
        None -> emit_call_pos(f, consts.undef, pos)
      }
    }
    True -> {
      use args_l <- anf.then(emit_args_list(args))
      case direct_callee {
        Some(dc) ->
          emit_call_with_direct_callee(dc, f, consts.undef, Consed(args_l))
        None -> emit_call(f, consts.undef, args_l)
      }
    }
  }
}

fn emit_iife(
  callee: ast.Expression,
  shape: state.FnShape,
  params: List(ast.Pattern),
  body: state.FnBody,
  args: List(ast.Expression),
) -> Build(ir.Value) {
  use <- bool.lazy_guard(ast_util.has_spread_arg(args), fn() {
    emit_generic_call(callee, args)
  })
  use consts <- anf.then(consts())
  use callee <- anf.then(fn(e: Emitter, k) {
    let #(fn_id, e) = state.pop_child_fn(e)
    case
      e.dispatch.emit_function_callable(e, shape, None, params, body, fn_id)
    {
      Ok(#(callee, e)) -> k(callee, e)
      Error(err) ->
        {
          use v <- anf.then(throw_at_rt(
            "throw_type_error",
            state.describe_error(err),
          ))
          anf.pure(state.ClosureExpr(ir.Values([v])))
        }(e, k)
    }
  })
  case callee {
    state.DirectCallable(name:, captures:, arity:, takes_this:, strict:) -> {
      use capture_vals <- anf.then(anf.read_captures(captures))
      use pos <- anf.then(anf.seq(list.map(args, expr)))
      use this <- anf.then(case takes_this, strict {
        False, _ -> anf.pure([])
        True, True -> anf.pure([consts.undef])
        True, False -> anf.map(anf.host("global_this", []), fn(g) { [g] })
      })
      let passed = list.take(pos, arity)
      let pad = list.repeat(consts.undef, arity - list.length(passed))
      anf.let_(ir.CallDirect(
        name,
        list.flatten([capture_vals, this, passed, pad]),
      ))
    }
    state.ClosureExpr(tree) -> {
      use f <- anf.then(anf.let_(tree))
      use pos <- anf.then(anf.seq(list.map(args, expr)))
      emit_call_pos(f, consts.undef, pos)
    }
  }
}

// §13.15.2 base and key evaluate once, in order, before rhs

fn write_slot(slot: Int, boxed boxed: Bool, v v: ir.Value) -> Build(ir.Value) {
  fn(e: Emitter, k) {
    case boxed {
      True ->
        anf.then(
          anf.host("box_set", [ir.Var(state.get_slot_var(e, slot)), v]),
          fn(_) { anf.pure(v) },
        )(e, k)
      False -> {
        let #(name, e) = state.fresh_slot_var(e, slot)
        let e = case anf.is_known_number(e, v) {
          True -> state.mark_known_number(e, name)
          False -> e
        }
        anf.wrap(k(v, state.set_slot_var(e, slot, name)), ir.Let(
          [name],
          ir.Values([v]),
          _,
        ))
      }
    }
  }
}

// §9.1.1.1.5 reads do not throw on tdz, check before store
fn write_slot_checked(
  slot: Int,
  boxed boxed: Bool,
  name name: String,
  v v: ir.Value,
) -> Build(ir.Value) {
  use cur <- anf.then(read_slot(slot, boxed))
  use Nil <- anf.then(anf.tdz_check(cur, name))
  write_slot(slot, boxed, v)
}

pub fn emit_target_put(
  d: scope.BindingTarget,
  name: String,
  v: ir.Value,
) -> Build(ir.Value) {
  case d {
    scope.Local(declared_kind: scope.ConstBinding, ..) ->
      throw_at_rt("throw_type_error", "Assignment to constant '" <> name <> "'")
    scope.Local(declared_kind: scope.FnNameBinding, ..) -> {
      use e <- anf.then(ask)
      case e.strict {
        True ->
          throw_at_rt(
            "throw_type_error",
            "Assignment to constant '" <> name <> "'",
          )
        False -> anf.pure(v)
      }
    }
    scope.Local(kind: scope.CaptureBinding, slot:, boxed:, ..) ->
      write_slot_checked(slot, boxed, name, v)
    scope.Local(kind: scope.LetBinding, slot:, boxed:, ..) -> {
      use e <- anf.then(ask)
      case set.contains(e.initialized_slots, slot) {
        True -> write_slot(slot, boxed, v)
        False -> write_slot_checked(slot, boxed, name, v)
      }
    }
    scope.Local(slot:, boxed:, ..) -> write_slot(slot, boxed, v)
    scope.Global(_) -> {
      use e <- anf.then(ask)
      case state.lookup_slotted_global(e, name) {
        Some(slot) -> write_slot(slot, boxed: True, v:)
        None -> {
          use _ <- anf.then(
            anf.host(global_set_op(e.strict), [
              ir.ConstBinary(bit_array.from_string(name)),
              v,
            ]),
          )
          anf.pure(v)
        }
      }
    }
  }
}

// §6.2.5.6 writing an unresolvable name throws in strict mode and creates a global in sloppy
pub fn global_set_op(strict: Bool) -> String {
  case strict {
    True -> "global_set_strict"
    False -> "global_set"
  }
}

pub fn emit_identifier_put(name: String, v: ir.Value) -> Build(ir.Value) {
  use e <- anf.then(ask)
  case state.resolve(e, name) {
    scope.Plain(d) -> emit_target_put(d, name, v)
    scope.WithChain(..) -> throw_unsupported_lookup(name)
  }
}

type AssignTarget {
  IdentTarget(name: String, target: scope.BindingTarget)
  NamedTarget(obj: ir.Value, key_bytes: BitArray)
  // key is the coerced property key once settled
  IndexedTarget(obj: ir.Value, idx: ir.Value, key: Option(ir.Value))
  PrivateTarget(obj: ir.Value, key: ir.Value)
  SuperTarget(home: ir.Value, this: ir.Value, key: ir.Value)
}

fn emit_assign_target(target: ast.Expression) -> Build(AssignTarget) {
  case ast_util.unwrap_parens(target) {
    ast.Identifier(name:, ..) -> {
      use e <- anf.then(ask)
      case state.resolve(e, name) {
        scope.Plain(d) -> anf.pure(IdentTarget(name, d))
        scope.WithChain(..) -> {
          use _ <- anf.then(throw_unsupported_lookup(name))
          anf.pure(IdentTarget(name, scope.Global(name)))
        }
      }
    }
    ast.MemberExpression(object: ast.SuperExpression(..), property:, ..) -> {
      use home <- anf.then(emit_lexical(lexical.HomeObjectRef))
      use this <- anf.then(emit_lexical(lexical.ThisRef))
      use key <- anf.then(emit_key_from_prop(property))
      anf.pure(SuperTarget(home:, this:, key:))
    }
    ast.MemberExpression(object:, property:, ..) -> {
      use obj <- anf.then(expr(object))
      case property {
        ast.Dot(name: "#" <> _ as name, ..) -> {
          use key <- anf.then(emit_identifier(name))
          anf.pure(PrivateTarget(obj:, key:))
        }
        ast.Dot(name:, ..) ->
          anf.pure(NamedTarget(obj:, key_bytes: bit_array.from_string(name)))
        ast.Bracket(expression:) -> {
          use idx <- anf.then(expr(expression))
          anf.pure(IndexedTarget(obj:, idx:, key: None))
        }
      }
    }
    _ -> {
      use _ <- anf.then(throw_at_rt(
        "throw_reference_error",
        "Invalid assignment target",
      ))
      anf.pure(IdentTarget("", scope.Global("")))
    }
  }
}

// coerce bracket key once up front for read-modify-write
fn settle_assign_target(lhs: AssignTarget) -> Build(AssignTarget) {
  case lhs {
    IndexedTarget(obj:, idx:, key: None) -> {
      use key <- anf.then(to_property_key_of(obj, idx))
      anf.pure(IndexedTarget(obj:, idx:, key: Some(key)))
    }
    _ -> anf.pure(lhs)
  }
}

fn target_get(lhs: AssignTarget) -> Build(ir.Value) {
  case lhs {
    IdentTarget(name:, target:) -> emit_target_get(target, name)
    PrivateTarget(obj:, key:) -> anf.host("private_get", [obj, key])
    NamedTarget(obj:, key_bytes:) -> get_named("get_named_ic", obj, key_bytes)
    IndexedTarget(obj:, idx:, key:) ->
      get_elem(obj, idx, case key {
        None -> anf.host("get_elem_general", [obj, idx])
        Some(k) -> anf.host("get_prop", [obj, k])
      })
    SuperTarget(home:, this:, key:) -> anf.host("super_get", [home, this, key])
  }
}

fn target_put(lhs: AssignTarget, v: ir.Value) -> Build(ir.Value) {
  case lhs {
    IdentTarget(name:, target:) -> emit_target_put(target, name, v)
    PrivateTarget(obj:, key:) -> {
      use _ <- anf.then(anf.host("private_set", [obj, key, v]))
      anf.pure(v)
    }
    NamedTarget(obj:, key_bytes:) -> set_named_ic(obj, key_bytes, v)
    IndexedTarget(obj:, idx:, key:) ->
      set_elem(obj, idx, v, case key {
        None -> {
          use e <- anf.then(ask)
          let op = case e.strict {
            True -> "set_elem_general_strict"
            False -> "set_elem_general"
          }
          anf.host(op, [obj, idx, v])
        }
        Some(k) -> {
          use op <- anf.then(set_prop_op())
          anf.host(op, [obj, k, v])
        }
      })
    SuperTarget(home:, this:, key:) -> {
      use e <- anf.then(ask)
      let strict = case e.strict {
        True -> e.consts.true_
        False -> e.consts.false_
      }
      use _ <- anf.then(anf.host("super_set", [home, this, key, v, strict]))
      anf.pure(v)
    }
  }
}

const js_hole: ir.Value = ir.ConstAtom("js_hole")

fn emit_array_no_spread(
  elements: List(Option(ast.Expression)),
) -> Build(ir.Value) {
  use vs <- anf.then(
    anf.seq(
      list.map(elements, fn(el) {
        case el {
          Some(e) -> expr(e)
          None -> anf.pure(js_hole)
        }
      }),
    ),
  )
  use l <- anf.then(anf.cons_list(vs))
  anf.host("new_array", [l])
}

fn emit_array_general(
  elements: List(Option(ast.Expression)),
) -> Build(ir.Value) {
  use acc0 <- anf.then(anf.host("empty_list", []))
  use l <- anf.then(
    fold_build(elements, acc0, fn(acc, el) {
      case el {
        Some(ast.SpreadElement(_, arg)) -> {
          use it <- anf.then(expr(arg))
          anf.host("spread_into_list", [acc, it])
        }
        Some(e) -> {
          use v <- anf.then(expr(e))
          anf.host("list_append_one", [acc, v])
        }
        None -> anf.host("list_append_one", [acc, js_hole])
      }
    }),
  )
  anf.host("new_array", [l])
}

fn emit_object_property(obj: ir.Value, p: ast.Property) -> Build(ir.Value) {
  case p {
    // annex b `__proto__: v` sets the prototype, so this arm must come before the init arm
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
      use v <- anf.then(expr(value))
      use _ <- anf.then(anf.host("set_proto", [obj, v]))
      anf.pure(obj)
    }

    ast.InitProperty(key:, value:, shorthand: _) -> {
      use k <- anf.then(emit_key(key))
      use v <- anf.then(case ast.static_name(key) {
        Some(name) -> emit(value, Some(name))
        None -> named_by_key(value, k)
      })
      use _ <- anf.then(anf.host("create_data_prop", [obj, k, v]))
      anf.pure(obj)
    }

    ast.MethodProperty(key:, value:) -> {
      use k <- anf.then(emit_key(key))
      use f <- anf.then(emit_method_closure(value, ast.static_name(key)))
      use consts <- anf.then(consts())
      use _ <- anf.then(
        anf.host("define_method", [
          obj,
          k,
          f,
          ir.ConstAtom("install_method"),
          consts.true_,
        ]),
      )
      anf.pure(obj)
    }

    ast.AccessorProperty(key:, value:, kind:) -> {
      let #(prefix, tag) = accessor_kind(kind)
      let name = option.map(ast.static_name(key), fn(n) { prefix <> n })
      use k <- anf.then(emit_key(key))
      use f <- anf.then(emit_method_closure(value, name))
      use consts <- anf.then(consts())
      use _ <- anf.then(
        anf.host("define_method", [obj, k, f, tag, consts.true_]),
      )
      anf.pure(obj)
    }

    ast.SpreadProperty(argument:) -> {
      use src <- anf.then(expr(argument))
      use _ <- anf.then(anf.host("copy_data_props", [obj, src]))
      anf.pure(obj)
    }
  }
}

fn accessor_kind(kind: ast.AccessorKind) -> #(String, ir.Value) {
  case kind {
    ast.GetAccessor -> #("get ", ir.ConstAtom("install_getter"))
    ast.SetAccessor -> #("set ", ir.ConstAtom("install_setter"))
  }
}

fn emit_method_closure(
  lit: ast.FunctionLiteral,
  name: Option(String),
) -> Build(ir.Value) {
  let ast.FunctionLiteral(_, params, body, is_generator, is_async) = lit
  fn(e: Emitter, k) {
    let #(fn_scope, e) = state.pop_child_fn(e)
    bridge(fn(e) {
      e.dispatch.emit_function(
        e,
        state.Method(is_generator:, is_async:),
        name,
        params,
        state.StmtBody(body),
        fn_scope,
      )
    })(e, k)
  }
}

fn fold_build(xs: List(a), acc: b, step: fn(b, a) -> Build(b)) -> Build(b) {
  case xs {
    [] -> anf.pure(acc)
    [x, ..rest] -> anf.then(step(acc, x), fold_build(rest, _, step))
  }
}

fn emit_function_expr(
  shape: state.FnShape,
  named: Option(String),
  params: List(ast.Pattern),
  body: state.FnBody,
) -> Build(ir.Value) {
  fn(e, k) {
    let #(fn_id, e) = state.pop_child_fn(e)
    bridge(fn(e) {
      e.dispatch.emit_function(e, shape, named, params, body, fn_id)
    })(e, k)
  }
}

fn emit_object(properties: List(ast.Property)) -> Build(ir.Value) {
  let #(lead, rest) = plain_members(properties, [], set.new())
  use obj <- anf.then(case lead {
    [] -> anf.host("new_object_literal", [])
    _ -> {
      use vs <- anf.then(
        anf.seq(list.map(lead, fn(m) { emit(m.value, ast.static_name(m.key)) })),
      )
      use keys <- anf.then(
        anf.seq(
          list.map(lead, fn(m) { anf.named_key(bit_array.from_string(m.name)) }),
        ),
      )
      use keys <- anf.then(anf.cons_list(keys))
      use vals <- anf.then(anf.cons_list(vs))
      case rest, list.length(lead) <= limits.max_shape_slots {
        [], True -> {
          use site <- anf.then(next_ic_site())
          anf.host("new_object_shaped", [keys, vals, ir.ConstI32(site)])
        }
        // what follows would only take the shape apart again
        _, _ -> anf.host("new_object_props", [keys, vals])
      }
    }
  })
  fold_build(rest, obj, emit_object_property)
}

type PlainMember {
  PlainMember(key: ast.PropertyName, value: ast.Expression, name: String)
}

// nothing can observe the object until the literal completes
fn plain_members(
  ps: List(ast.Property),
  acc: List(PlainMember),
  seen: set.Set(Int),
) -> #(List(PlainMember), List(ast.Property)) {
  let done = fn() { #(list.reverse(acc), ps) }
  case ps {
    [ast.InitProperty(key:, value:, ..), ..rest] ->
      case plain_member_name(key) {
        Some(name) -> {
          // a name again, or one that shares an id with an earlier one
          let id = key.id(key.named(name))
          case set.contains(seen, id) {
            True -> done()
            False ->
              plain_members(
                rest,
                [PlainMember(key:, value:, name:), ..acc],
                set.insert(seen, id),
              )
          }
        }
        None -> done()
      }
    _ -> done()
  }
}

fn plain_member_name(key: ast.PropertyName) -> Option(String) {
  case key {
    ast.IdentifierName(name: "__proto__", ..)
    | ast.StringName(value: "__proto__", ..) -> None
    // identifier names never start with a digit
    ast.IdentifierName(name:, ..) -> Some(name)
    ast.StringName(value:, ..) ->
      case key.canonical(value) {
        key.Named(..) -> Some(value)
        _ -> None
      }
    _ -> None
  }
}

fn emit_array(elements: List(Option(ast.Expression))) -> Build(ir.Value) {
  case ast_util.has_spread_element(elements) {
    True -> emit_array_general(elements)
    False ->
      case const_elements(elements) {
        Some(cs) -> emit_const_array(cs)
        None -> emit_array_no_spread(elements)
      }
  }
}

type ConstElem {
  ConstHole
  ConstLeaf(ex: ast.Expression, term: types.JsVal, floats: Int)
  ConstNest(elems: List(ConstElem))
}

fn const_elements(
  elements: List(Option(ast.Expression)),
) -> Option(List(ConstElem)) {
  option.all(list.map(elements, const_element))
}

fn const_element(el: Option(ast.Expression)) -> Option(ConstElem) {
  case option.map(el, ast_util.unwrap_parens) {
    None -> Some(ConstHole)
    Some(ast.ArrayExpression(_, els)) ->
      case ast_util.has_spread_element(els) {
        True -> None
        False -> option.map(const_elements(els), ConstNest)
      }
    Some(ast.ConstantArray(_, values)) ->
      option.map(const_elements(const_fold.literals(values)), ConstNest)
    Some(ex) -> {
      use #(term, floats) <- option.map(const_leaf(ex))
      ConstLeaf(ex:, term:, floats:)
    }
  }
}

fn const_leaf(ex: ast.Expression) -> Option(#(types.JsVal, Int)) {
  case ex {
    ast.NumberLiteral(_, n) -> Some(num_leaf(const_num(n)))
    ast.UnaryExpression(operator: ast.Negate, argument:, ..) ->
      case ast_util.unwrap_parens(argument) {
        ast.NumberLiteral(_, ast.FiniteNumber(f)) ->
          Some(num_leaf(const_num(ast.FiniteNumber(float.negate(f)))))
        _ -> None
      }
    ast.StringLiteral(_, s) -> Some(#(types.mk_string(s), 0))
    ast.BooleanLiteral(_, b) -> Some(#(types.mk_bool(b), 0))
    ast.NullLiteral(_) -> Some(#(types.mk_null(), 0))
    ast.UndefinedExpression(_) -> Some(#(types.mk_undefined(), 0))
    _ -> None
  }
}

fn num_leaf(n: types.JsNum) -> #(types.JsVal, Int) {
  case n {
    types.JFloat(_) -> #(types.mk_number(n), 1)
    _ -> #(types.mk_number(n), 0)
  }
}

fn const_floats(elems: List(ConstElem), acc: Int) -> Int {
  list.fold(elems, acc, fn(acc, c) {
    case c {
      ConstHole -> acc
      ConstLeaf(floats:, ..) -> acc + floats
      ConstNest(sub) -> const_floats(sub, acc)
    }
  })
}

// many float lets stall erl_lint, so big tables ship packed
fn emit_const_array(elems: List(ConstElem)) -> Build(ir.Value) {
  case const_floats(elems, 0) >= 32 {
    True ->
      anf.host("array_lit_packed", [
        ir.ConstBinary(pack_term(list.map(elems, const_term))),
      ])
    False -> {
      use spec <- anf.then(const_spec(elems))
      let nested =
        list.any(elems, fn(c) {
          case c {
            ConstNest(_) -> True
            _ -> False
          }
        })
      case nested {
        True -> anf.host("array_lit", [spec])
        False -> anf.host("new_array", [spec])
      }
    }
  }
}

// nested arrays become {js_alit, elems} for one host call
fn const_spec(elems: List(ConstElem)) -> Build(ir.Value) {
  use vs <- anf.then(
    anf.seq(
      list.map(elems, fn(c) {
        case c {
          ConstHole -> anf.pure(js_hole)
          ConstLeaf(ex:, ..) -> expr(ex)
          ConstNest(sub) -> {
            use l <- anf.then(const_spec(sub))
            anf.make_tuple([ir.ConstAtom("js_alit"), l])
          }
        }
      }),
    ),
  )
  anf.cons_list(vs)
}

fn const_term(c: ConstElem) -> types.JsVal {
  case c {
    ConstHole -> types.mk_hole()
    ConstLeaf(term:, ..) -> term
    ConstNest(sub) -> types.mk_array_lit(list.map(sub, const_term))
  }
}

@external(erlang, "erlang", "term_to_binary")
fn pack_term(elems: List(types.JsVal)) -> BitArray

pub fn compound_binop(op: ast.AssignmentOp) -> Option(ast.BinaryOp) {
  case op {
    ast.AddAssign -> Some(ast.Add)
    ast.SubtractAssign -> Some(ast.Subtract)
    ast.MultiplyAssign -> Some(ast.Multiply)
    ast.DivideAssign -> Some(ast.Divide)
    ast.ModuloAssign -> Some(ast.Modulo)
    ast.ExponentiationAssign -> Some(ast.Exponentiation)
    ast.LeftShiftAssign -> Some(ast.LeftShift)
    ast.RightShiftAssign -> Some(ast.RightShift)
    ast.UnsignedRightShiftAssign -> Some(ast.UnsignedRightShift)
    ast.BitwiseAndAssign -> Some(ast.BitwiseAnd)
    ast.BitwiseOrAssign -> Some(ast.BitwiseOr)
    ast.BitwiseXorAssign -> Some(ast.BitwiseXor)
    ast.Assign
    | ast.LogicalAndAssign
    | ast.LogicalOrAssign
    | ast.NullishCoalesceAssign -> None
  }
}

pub fn logical_assign_op(op: ast.AssignmentOp) -> Option(ast.LogicalOp) {
  case op {
    ast.LogicalAndAssign -> Some(ast.LogicalAnd)
    ast.LogicalOrAssign -> Some(ast.LogicalOr)
    ast.NullishCoalesceAssign -> Some(ast.NullishCoalescing)
    _ -> None
  }
}

// §13.4 tonumeric on the old value
fn emit_update(
  op: ast.UpdateOp,
  prefix prefix: Bool,
  target target: ast.Expression,
) -> Build(ir.Value) {
  case ast_util.unwrap_parens(target) {
    // annex b: f()++ evaluates the call then throws
    ast.CallExpression(..) as call -> {
      use _ <- anf.then(expr(call))
      throw_at_rt(
        "throw_reference_error",
        "Invalid left-hand side expression in postfix operation",
      )
    }
    ast.Identifier(..) | ast.MemberExpression(..) -> {
      use lhs <- anf.then(emit_assign_target(target))
      use lhs <- anf.then(settle_assign_target(lhs))
      use old <- anf.then(target_get(lhs))
      use one <- anf.then(number_literal(ast.FiniteNumber(1.0)))
      let #(kernel_op, by) = case op {
        ast.Increment -> #("add", 1.0)
        ast.Decrement -> #("sub", -1.0)
      }
      use e <- anf.then(ask)
      case anf.is_known_number(e, old) {
        True -> {
          use new <- anf.then(anf.num_binop(kernel_op, old, one))
          use _ <- anf.then(target_put(lhs, new))
          case prefix {
            True -> anf.pure(new)
            False -> anf.pure(old)
          }
        }
        False -> {
          use is_num <- anf.then(anf.is_number(old))
          use #(old_n, new) <- anf.then(
            anf.let_if_pair(
              is_num,
              anf.map(anf.num_binop(kernel_op, old, one), fn(new) {
                #(old, new)
              }),
              {
                use old_n <- anf.then(anf.host("to_numeric", [old]))
                use by <- anf.then(number_literal(ast.FiniteNumber(by)))
                use new <- anf.map(anf.host("step", [old_n, by]))
                #(old_n, new)
              },
            ),
          )
          use _ <- anf.then(target_put(lhs, new))
          case prefix {
            True -> anf.pure(new)
            False -> anf.pure(old_n)
          }
        }
      }
    }
    _ -> unreachable("UpdateExpression on non-simple target")
  }
}

fn emit_logical_assign(
  logical: ast.LogicalOp,
  lhs: AssignTarget,
  right: ast.Expression,
  inferred: Option(String),
) -> Build(ir.Value) {
  use old <- anf.then(target_get(lhs))
  let choose = fn(taken: Build(ir.Value)) {
    case logical {
      ast.LogicalAnd -> anf.truthy_if(old, taken, anf.pure(old))
      ast.LogicalOr -> anf.truthy_if(old, anf.pure(old), taken)
      ast.NullishCoalescing -> anf.nullish_if(old, taken, anf.pure(old))
    }
  }
  case lhs {
    // unboxed locals rebind once at the join; const puts throw so stay guarded
    IdentTarget(_, scope.Local(boxed: False, declared_kind:, ..))
      if declared_kind != scope.ConstBinding
      && declared_kind != scope.FnNameBinding
    -> {
      use r <- anf.then(choose(emit(right, inferred)))
      target_put(lhs, r)
    }
    _ -> choose(anf.then(emit(right, inferred), target_put(lhs, _)))
  }
}

fn emit_assignment(
  op: ast.AssignmentOp,
  left: ast.Expression,
  right: ast.Expression,
) -> Build(ir.Value) {
  // §13.15.2 step 1.c named evaluation only for a bare identifier
  let inferred = case left {
    ast.Identifier(name: "*default*", ..) -> Some("default")
    ast.Identifier(name:, ..) -> Some(name)
    _ -> None
  }
  case ast_util.unwrap_parens(left) {
    // annex b: f() = v evaluates the call and throws before the rhs
    ast.CallExpression(..) as call -> {
      use _ <- anf.then(expr(call))
      throw_at_rt(
        "throw_reference_error",
        "Invalid left-hand side in assignment",
      )
    }
    ast.ArrayExpression(..) as pat | ast.ObjectExpression(..) as pat ->
      case op {
        ast.Assign -> {
          use rv <- anf.then(expr(right))
          use _ <- anf.then(emit_destructuring_assign(pat, rv))
          anf.pure(rv)
        }
        _ -> unreachable("compound-assign to destructuring pattern")
      }
    _ -> {
      use lhs <- anf.then(emit_assign_target(left))
      use lhs <- anf.then(case op {
        ast.Assign -> anf.pure(lhs)
        _ -> settle_assign_target(lhs)
      })
      case op {
        ast.Assign -> anf.then(emit(right, inferred), target_put(lhs, _))
        ast.LogicalAndAssign ->
          emit_logical_assign(ast.LogicalAnd, lhs, right, inferred)
        ast.LogicalOrAssign ->
          emit_logical_assign(ast.LogicalOr, lhs, right, inferred)
        ast.NullishCoalesceAssign ->
          emit_logical_assign(ast.NullishCoalescing, lhs, right, inferred)
        _ ->
          case compound_binop(op) {
            Some(bop) -> {
              use old <- anf.then(target_get(lhs))
              use rv <- anf.then(expr(right))
              use nv <- anf.then(binop(bop, old, rv))
              target_put(lhs, nv)
            }
            None -> unreachable("compound-assign operator fallthrough")
          }
      }
    }
  }
}

pub fn emit_destructuring_assign(
  target: ast.Expression,
  src: ir.Value,
) -> Build(Nil) {
  case ast_util.unwrap_parens(target) {
    ast.Identifier(name:, ..) ->
      anf.then(emit_identifier_put(name, src), fn(_) { anf.pure(Nil) })
    ast.AssignmentExpression(_, ast.Assign, inner_left, default_expr) -> {
      use consts <- anf.then(consts())
      // gate on the raw left side because parens defeat isidentifierref
      let named = case inner_left {
        ast.Identifier(name:, ..) -> Some(name)
        _ -> None
      }
      use is_undef <- anf.then(anf.let_(ir.NumTerm(ir.NEq, src, consts.undef)))
      use v <- anf.then(anf.let_if(
        is_undef,
        emit(default_expr, named),
        anf.pure(src),
      ))
      emit_destructuring_assign(inner_left, v)
    }
    ast.ArrayExpression(_, elements) -> {
      use <- unpacking_plain_array(
        elements,
        src,
        assigns_silently,
        emit_destructuring_assign,
      )
      use consts <- anf.then(consts())
      use iter <- anf.then(
        anf.host("get_iterator", [src, ir.ConstAtom("sync")]),
      )
      // §13.15.5.3 step 6 close iterator unless drained
      let drained = array_assign_drains(elements)
      use _ <- anf.then(
        anf.close_iter_on_throw(iter, {
          use _ <- anf.then(emit_array_assign_elements(elements, iter))
          anf.pure(Nil)
        }),
      )
      case drained {
        True -> anf.pure(Nil)
        False -> anf.host_unit("iter_close", [iter, consts.false_])
      }
    }
    ast.ObjectExpression(_, properties) -> {
      // §13.15.5.2 step 1 requireobjectcoercible first
      use _ <- anf.then(anf.host("require_object_coercible", [src]))
      emit_object_assign_props(properties, src, [])
    }
    ast.MemberExpression(..) as m -> {
      use lhs <- anf.then(emit_assign_target(m))
      anf.then(target_put(lhs, src), fn(_) { anf.pure(Nil) })
    }
    // annex b: for (f() of it) calls then throws
    ast.CallExpression(..) as call -> {
      use _ <- anf.then(expr(call))
      use _ <- anf.then(throw_at_rt(
        "throw_reference_error",
        "Invalid left-hand side in assignment",
      ))
      anf.pure(Nil)
    }
    _ -> {
      use _ <- anf.then(throw_at_rt(
        "throw_syntax_error",
        "Invalid destructuring assignment target",
      ))
      anf.pure(Nil)
    }
  }
}

// m.values() and friends skip the call when nothing can tell
pub fn for_of_record(iterable: ast.Expression) -> Build(ir.Value) {
  case ast_util.collection_view(iterable) {
    Some(#(object, property, view)) -> {
      use receiver <- anf.then(expr(object))
      let view = case view {
        opcode.KeysView -> "keys_view"
        opcode.ValuesView -> "values_view"
        opcode.EntriesView -> "entries_view"
      }
      anf.miss_or(anf.host("view_iter_start", [receiver, ir.ConstAtom(view)]), {
        use called <- anf.then(emit_member_call(receiver, property, []))
        anf.host("for_of_start", [called])
      })
    }
    None -> {
      use v <- anf.then(expr(iterable))
      anf.host("for_of_start", [v])
    }
  }
}

fn assigns_silently(e: Emitter, target: ast.Expression) -> Bool {
  case target {
    ast.Identifier(name:, ..) -> is_plain_local(e, name)
    _ -> False
  }
}

pub fn is_plain_local(e: Emitter, name: String) -> Bool {
  case state.resolve(e, name) {
    scope.Plain(scope.Local(..)) -> True
    _ -> False
  }
}

// silent targets read a plain array's elements up front; general runs otherwise
pub fn unpacking_plain_array(
  elements: List(Option(el)),
  source: ir.Value,
  silent: fn(Emitter, el) -> Bool,
  bind_one: fn(el, ir.Value) -> Build(Nil),
  general: fn() -> Build(Nil),
) -> Build(Nil) {
  use e <- anf.then(ask)
  let all_silent =
    list.all(elements, fn(el) {
      option.map(el, silent(e, _)) |> option.unwrap(True)
    })
  use <- bool.lazy_guard(!all_silent || elements == [], general)
  use unpacked <- anf.then(
    anf.host("unpack_array", [source, ir.ConstI32(list.length(elements))]),
  )
  use missed <- anf.then(
    anf.let_(ir.NumTerm(ir.NEq, unpacked, ir.ConstAtom("miss"))),
  )
  let done = fn(_) { anf.pure(e.consts.undef) }
  use _ <- anf.then(anf.let_if(
    missed,
    anf.then(general(), done),
    anf.then(bind_unpacked(elements, unpacked, 0, bind_one), done),
  ))
  anf.pure(Nil)
}

fn bind_unpacked(
  elements: List(Option(el)),
  unpacked: ir.Value,
  index: Int,
  bind_one: fn(el, ir.Value) -> Build(Nil),
) -> Build(Nil) {
  case elements {
    [] -> anf.pure(Nil)
    [None, ..rest] -> bind_unpacked(rest, unpacked, index + 1, bind_one)
    [Some(el), ..rest] -> {
      use v <- anf.then(anf.let_(anf.tuple_get(unpacked, index)))
      use _ <- anf.then(bind_one(el, v))
      bind_unpacked(rest, unpacked, index + 1, bind_one)
    }
  }
}

fn is_member_target(target: ast.Expression) -> Bool {
  case ast_util.unwrap_parens(target) {
    ast.MemberExpression(object: ast.SuperExpression(..), ..) -> False
    ast.MemberExpression(..) -> True
    _ -> False
  }
}

fn iter_next_value(iter: ir.Value) -> Build(ir.Value) {
  use pair <- anf.then(anf.host("iter_next", [iter]))
  anf.let_(anf.tuple_get(pair, 1))
}

fn array_assign_drains(elements: List(Option(ast.Expression))) -> Bool {
  list.any(elements, fn(el) {
    case el {
      Some(ast.SpreadElement(..)) -> True
      _ -> False
    }
  })
}

fn emit_array_assign_elements(
  elements: List(Option(ast.Expression)),
  iter: ir.Value,
) -> Build(Nil) {
  case elements {
    [] -> anf.pure(Nil)
    [Some(ast.SpreadElement(_, argument)), ..] ->
      case is_member_target(argument) {
        // rest member lref evaluated before draining
        True -> {
          use lhs <- anf.then(emit_assign_target(argument))
          use rest <- anf.then(anf.host("iter_rest", [iter]))
          anf.then(target_put(lhs, rest), fn(_) { anf.pure(Nil) })
        }
        False -> {
          use rest <- anf.then(anf.host("iter_rest", [iter]))
          emit_destructuring_assign(argument, rest)
        }
      }
    [None, ..tail] -> {
      use _ <- anf.then(anf.host("iter_next", [iter]))
      emit_array_assign_elements(tail, iter)
    }
    [Some(el), ..tail] ->
      case is_member_target(el) {
        // member lref evaluated before iteratorstep
        True -> {
          use lhs <- anf.then(emit_assign_target(el))
          use v <- anf.then(iter_next_value(iter))
          use _ <- anf.then(target_put(lhs, v))
          emit_array_assign_elements(tail, iter)
        }
        False -> {
          use v <- anf.then(iter_next_value(iter))
          use _ <- anf.then(emit_destructuring_assign(el, v))
          emit_array_assign_elements(tail, iter)
        }
      }
  }
}

fn emit_object_assign_props(
  props: List(ast.Property),
  src: ir.Value,
  seen: List(ir.Value),
) -> Build(Nil) {
  case props {
    [] -> anf.pure(Nil)
    [ast.SpreadProperty(argument), ..] -> {
      use excl <- anf.then(anf.cons_list(list.reverse(seen)))
      use rest <- anf.then(anf.host("object_rest", [src, excl]))
      emit_destructuring_assign(argument, rest)
    }
    [ast.InitProperty(key:, value:, ..), ..tail] -> {
      use k <- anf.then(emit_key(key))
      case is_member_target(value) {
        // §13.15.5.6 step 1a lref before getv
        True -> {
          use lhs <- anf.then(emit_assign_target(value))
          use v <- anf.then(get_pattern_prop(src, key, k))
          use _ <- anf.then(target_put(lhs, v))
          emit_object_assign_props(tail, src, [k, ..seen])
        }
        False -> {
          use v <- anf.then(get_pattern_prop(src, key, k))
          use _ <- anf.then(emit_destructuring_assign(value, v))
          emit_object_assign_props(tail, src, [k, ..seen])
        }
      }
    }
    [ast.MethodProperty(..), ..] | [ast.AccessorProperty(..), ..] -> {
      use _ <- anf.then(throw_at_rt(
        "throw_syntax_error",
        "Invalid destructuring assignment target",
      ))
      anf.pure(Nil)
    }
  }
}
