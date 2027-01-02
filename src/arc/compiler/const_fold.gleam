import arc/bytecode/binop
import arc/bytecode/opcode
import arc/internal/bytes
import arc/parser/ast
import arc/rt/js_string
import arc/rt/limits
import arc/rt/types.{
  type JsNum, type JsVal, JFloat, JInt, JNegInf, JPosInf, KBig, KBool, KNull,
  KNum, KStr, classify, mk_bigint, mk_bool, mk_int, mk_null, mk_number,
  mk_string, mk_undefined,
}
import arc/rt/val as rt_val
import gleam/float
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}

/// the value of a literal, or of what is made of literals alone
pub fn constant(expr: ast.Expression) -> Option(JsVal) {
  case expr {
    ast.NumberLiteral(_, value) -> Some(number_const(value))
    ast.BigIntLiteral(value:, ..) -> Some(mk_bigint(value))
    ast.StringLiteral(_, value) -> Some(mk_string(bytes.unshared(value)))
    ast.BooleanLiteral(_, value) -> Some(mk_bool(value))
    ast.NullLiteral(_) -> Some(mk_null())
    ast.UnaryExpression(_, op, arg) -> fold_unary(op, arg)
    _ -> None
  }
}

/// writes the elements of an array of constants out again
pub fn literals(values: List(JsVal)) -> List(Option(ast.Expression)) {
  use value <- list.map(values)
  Some(literal(value))
}

fn literal(value: JsVal) -> ast.Expression {
  case classify(value) {
    KNum(JInt(n)) if n < 0 -> negative(ast.FiniteNumber(int.to_float(-n)))
    KNum(JInt(n)) -> ast.NumberLiteral(0, ast.FiniteNumber(int.to_float(n)))
    KNum(JFloat(f)) ->
      case f <. 0.0 || rt_val.is_neg_zero(f) {
        True -> negative(ast.FiniteNumber(float.negate(f)))
        False -> ast.NumberLiteral(0, ast.FiniteNumber(f))
      }
    KNum(JPosInf) -> ast.NumberLiteral(0, ast.InfiniteNumber)
    KNum(JNegInf) -> negative(ast.InfiniteNumber)
    KBig(n) if n < 0 ->
      ast.UnaryExpression(0, ast.Negate, ast.BigIntLiteral(0, -n))
    KBig(n) -> ast.BigIntLiteral(0, n)
    KStr(_) -> ast.StringLiteral(0, js_string.wtf8(value))
    KBool(value) -> ast.BooleanLiteral(0, value)
    KNull -> ast.NullLiteral(0)
    // not the name, which code can give another meaning
    _ ->
      ast.UnaryExpression(
        0,
        ast.Void,
        ast.NumberLiteral(0, ast.FiniteNumber(0.0)),
      )
  }
}

fn negative(number: ast.LiteralNumber) -> ast.Expression {
  ast.UnaryExpression(0, ast.Negate, ast.NumberLiteral(0, number))
}

// same int/float rule as the aot emitter: ints in [0, 2^31) except -0
pub fn number_const(n: ast.LiteralNumber) -> JsVal {
  mk_number(literal_num(n))
}

fn literal_num(n: ast.LiteralNumber) -> JsNum {
  case n {
    ast.InfiniteNumber -> JPosInf
    ast.FiniteNumber(f) -> {
      // range-check first, truncating 1e308 needs bignums
      let in_int_range = f >=. 0.0 && f <. 2_147_483_648.0
      case in_int_range {
        True -> {
          let i = float.truncate(f)
          case int.to_float(i) == f && !rt_val.is_neg_zero(f) {
            True -> JInt(i)
            False -> JFloat(f)
          }
        }
        False -> JFloat(f)
      }
    }
  }
}

pub fn literal_truthy(expr: ast.Expression) -> Option(Bool) {
  case expr {
    ast.BooleanLiteral(_, b) -> Some(b)
    ast.NumberLiteral(_, ast.FiniteNumber(f)) -> Some(f != 0.0)
    ast.NumberLiteral(_, ast.InfiniteNumber) -> Some(True)
    ast.BigIntLiteral(_, n) -> Some(n != 0)
    ast.StringLiteral(_, s) -> Some(s != "")
    ast.NullLiteral(_) | ast.UndefinedExpression(_) -> Some(False)
    _ -> None
  }
}

pub fn fold_unary(op: ast.UnaryOp, arg: ast.Expression) -> Option(JsVal) {
  case op, arg {
    ast.Negate, ast.NumberLiteral(_, n) ->
      Some(
        mk_number(case literal_num(n) {
          JInt(0) -> JFloat(-0.0)
          JInt(x) -> JInt(-x)
          JFloat(x) -> JFloat(float.negate(x))
          _ -> JNegInf
        }),
      )
    ast.Negate, ast.BigIntLiteral(_, n) -> Some(mk_bigint(-n))
    ast.UnaryPlus, ast.NumberLiteral(_, n) -> Some(number_const(n))
    // already an int32
    ast.BitwiseNot, ast.NumberLiteral(_, n) ->
      case literal_num(n) {
        JInt(x) -> Some(mk_int(-x - 1))
        _ -> None
      }
    ast.LogicalNot, _ ->
      literal_truthy(arg) |> option.map(fn(t) { mk_bool(!t) })
    ast.Void, _ -> literal_truthy(arg) |> option.map(fn(_) { mk_undefined() })
    _, _ -> None
  }
}

/// programs write out sums of whole numbers, like 60 * 60 * 1000 or 2 ** 32 - 1
pub fn fold_binary(op: ast.BinaryOp, a: JsVal, b: JsVal) -> Option(JsVal) {
  case classify(a), classify(b) {
    KNum(JInt(a)), KNum(JInt(b)) -> {
      use n <- option.then(sum(op, a, b))
      case int.absolute_value(n) <= limits.max_safe_integer {
        True -> Some(mk_int(n))
        False -> None
      }
    }
    _, _ -> None
  }
}

fn sum(op: ast.BinaryOp, a: Int, b: Int) -> Option(Int) {
  case op {
    ast.Add -> Some(a + b)
    ast.Subtract -> Some(a - b)
    // that would be -0
    ast.Multiply if a == 0 && b < 0 || a < 0 && b == 0 -> None
    ast.Multiply -> Some(a * b)
    ast.Exponentiation if b >= 0 && b <= 53 -> Some(power(a, b, 1))
    _ -> None
  }
}

/// what a switch looks a constant up by. Two that are === have the same, so 1.0 and
/// -0 become whole numbers
pub fn case_key(value: JsVal) -> Option(JsVal) {
  case classify(value) {
    KNum(JFloat(f)) ->
      // range-check first, as in literal_num
      case float.absolute_value(f) <=. 9_007_199_254_740_991.0 {
        True -> {
          let n = float.truncate(f)
          case int.to_float(n) == f || rt_val.is_neg_zero(f) {
            True -> Some(mk_int(n))
            False -> Some(value)
          }
        }
        False -> Some(value)
      }
    KBig(_) -> None
    _ -> Some(value)
  }
}

// stops once it is too big, since the playground's integers end at 256 bits
fn power(base: Int, exponent: Int, acc: Int) -> Int {
  case exponent {
    _ if exponent == 0 || acc > limits.max_safe_integer -> acc
    _ -> power(base, exponent - 1, acc * base)
  }
}

pub fn translate_binop(op: ast.BinaryOp) -> binop.BinOp {
  case op {
    ast.Add -> binop.Add
    ast.Subtract -> binop.Sub
    ast.Multiply -> binop.Mul
    ast.Divide -> binop.Div
    ast.Modulo -> binop.Mod
    ast.Exponentiation -> binop.Exp
    ast.StrictEqual -> binop.StrictEq
    ast.StrictNotEqual -> binop.StrictNotEq
    ast.Equal -> binop.LooseEq
    ast.NotEqual -> binop.LooseNotEq
    ast.LessThan -> binop.Less
    ast.GreaterThan -> binop.Greater
    ast.LessThanEqual -> binop.LessEq
    ast.GreaterThanEqual -> binop.GreaterEq
    ast.LeftShift -> binop.ShiftLeft
    ast.RightShift -> binop.ShiftRight
    ast.UnsignedRightShift -> binop.ShiftRightUnsigned
    ast.BitwiseAnd -> binop.BitAnd
    ast.BitwiseOr -> binop.BitOr
    ast.BitwiseXor -> binop.BitXor
    ast.In -> binop.In
    ast.InstanceOf -> binop.InstanceOf
  }
}

pub fn update_unaryop(op: ast.UpdateOp) -> opcode.UnaryOpKind {
  case op {
    ast.Increment -> opcode.Increment
    ast.Decrement -> opcode.Decrement
  }
}

// typeof and delete map to None because they have their own arms
pub fn translate_unaryop(op: ast.UnaryOp) -> Option(opcode.UnaryOpKind) {
  case op {
    ast.Negate -> Some(opcode.Neg)
    ast.UnaryPlus -> Some(opcode.Pos)
    ast.LogicalNot -> Some(opcode.LogicalNot)
    ast.BitwiseNot -> Some(opcode.BitNot)
    ast.Void -> Some(opcode.Void)
    ast.TypeOf | ast.Delete -> None
  }
}

pub fn compound_to_binop(op: ast.AssignmentOp) -> Option(binop.BinOp) {
  case op {
    ast.AddAssign -> Some(binop.Add)
    ast.SubtractAssign -> Some(binop.Sub)
    ast.MultiplyAssign -> Some(binop.Mul)
    ast.DivideAssign -> Some(binop.Div)
    ast.ModuloAssign -> Some(binop.Mod)
    ast.ExponentiationAssign -> Some(binop.Exp)
    ast.LeftShiftAssign -> Some(binop.ShiftLeft)
    ast.RightShiftAssign -> Some(binop.ShiftRight)
    ast.UnsignedRightShiftAssign -> Some(binop.ShiftRightUnsigned)
    ast.BitwiseAndAssign -> Some(binop.BitAnd)
    ast.BitwiseOrAssign -> Some(binop.BitOr)
    ast.BitwiseXorAssign -> Some(binop.BitXor)
    ast.Assign -> None
    ast.LogicalAndAssign | ast.LogicalOrAssign | ast.NullishCoalesceAssign ->
      None
  }
}
