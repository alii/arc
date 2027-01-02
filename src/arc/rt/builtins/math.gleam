import arc/rt/builtins/common
import arc/rt/builtins/helpers
import arc/rt/builtins/iter_protocol
import arc/rt/limits
import arc/rt/store as rt_store
import arc/rt/typed_array_bytes
import arc/rt/types.{
  type Agent, type Handle, type IteratorRecord, type JsNum, type JsVal,
  type MathNative, JFloat, JInt, JNan, JNegInf, JPosInf, KNum, MathAbs, MathAcos,
  MathAcosh, MathAsin, MathAsinh, MathAtan, MathAtan2, MathAtanh, MathCbrt,
  MathCeil, MathClz32, MathCos, MathCosh, MathExp, MathExpm1, MathF16round,
  MathFloor, MathFround, MathHypot, MathImul, MathLog, MathLog10, MathLog1p,
  MathLog2, MathMax, MathMin, MathN, MathPow, MathRandom, MathRound, MathSign,
  MathSin, MathSinh, MathSqrt, MathSumPrecise, MathTan, MathTanh, MathTrunc,
  classify, mk_number,
}
import arc/rt/val as rt_val
import gleam/float
import gleam/int
import gleam/list
import gleam/option.{None, Some}

pub fn init(
  st: Agent,
  object_proto: Handle,
  function_proto: Handle,
) -> #(Handle, Agent) {
  let #(constants, st) =
    list.fold(
      [
        #("PI", 3.141592653589793),
        #("E", 2.718281828459045),
        #("LN2", 0.6931471805599453),
        #("LN10", 2.302585092994046),
        #("LOG2E", 1.4426950408889634),
        #("LOG10E", 0.4342944819032518),
        #("SQRT2", 1.4142135623730951),
        #("SQRT1_2", 0.7071067811865476),
      ],
      #([], st),
      fn(acc, entry) {
        let #(props, st) = acc
        let #(name, f) = entry
        let #(prop, st) = rt_store.frozen_property(st, mk_number(JFloat(f)))
        #([#(name, prop), ..props], st)
      },
    )

  let #(methods, st) =
    common.alloc_methods(st, function_proto, [
      #("pow", MathN(MathPow), 2),
      #("abs", MathN(MathAbs), 1),
      #("floor", MathN(MathFloor), 1),
      #("ceil", MathN(MathCeil), 1),
      #("round", MathN(MathRound), 1),
      #("trunc", MathN(MathTrunc), 1),
      #("sqrt", MathN(MathSqrt), 1),
      #("max", MathN(MathMax), 2),
      #("min", MathN(MathMin), 2),
      #("log", MathN(MathLog), 1),
      #("sin", MathN(MathSin), 1),
      #("cos", MathN(MathCos), 1),
      #("tan", MathN(MathTan), 1),
      #("asin", MathN(MathAsin), 1),
      #("acos", MathN(MathAcos), 1),
      #("atan", MathN(MathAtan), 1),
      #("atan2", MathN(MathAtan2), 2),
      #("exp", MathN(MathExp), 1),
      #("log2", MathN(MathLog2), 1),
      #("log10", MathN(MathLog10), 1),
      #("random", MathN(MathRandom), 0),
      #("sign", MathN(MathSign), 1),
      #("cbrt", MathN(MathCbrt), 1),
      #("hypot", MathN(MathHypot), 2),
      #("fround", MathN(MathFround), 1),
      #("f16round", MathN(MathF16round), 1),
      #("clz32", MathN(MathClz32), 1),
      #("imul", MathN(MathImul), 2),
      #("expm1", MathN(MathExpm1), 1),
      #("log1p", MathN(MathLog1p), 1),
      #("sinh", MathN(MathSinh), 1),
      #("cosh", MathN(MathCosh), 1),
      #("tanh", MathN(MathTanh), 1),
      #("asinh", MathN(MathAsinh), 1),
      #("acosh", MathN(MathAcosh), 1),
      #("atanh", MathN(MathAtanh), 1),
      #("sumPrecise", MathN(MathSumPrecise), 1),
    ])

  common.init_namespace(
    st,
    object_proto,
    "Math",
    list.append(methods, constants),
  )
}

@external(erlang, "arc_rt_math_ffi", "math_kernel")
fn math_kernel(native: MathNative, args: List(JsVal)) -> JsVal

pub fn dispatch(
  st: Agent,
  native: MathNative,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let v = math_kernel(native, args)
  case rt_val.is_miss(v) {
    True -> dispatch_general(st, native, this, args)
    False -> #(v, st)
  }
}

fn dispatch_general(
  st: Agent,
  native: MathNative,
  _this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  case native {
    MathPow -> math_pow(st, args)
    MathAbs -> math_abs(st, args)
    MathFloor -> rounding_passthrough(st, args, float_floor)
    MathCeil -> rounding_passthrough(st, args, float_ceil)
    MathRound -> rounding_passthrough(st, args, js_round)
    MathTrunc -> rounding_passthrough(st, args, js_trunc)
    MathSqrt -> math_sqrt(st, args)
    MathMax -> math_max(st, args)
    MathMin -> math_min(st, args)
    MathLog -> log_domain(st, args, float_log)
    MathSin -> finite_or_nan(st, args, float_sin)
    MathCos -> finite_or_nan(st, args, float_cos)
    MathTan -> finite_or_nan(st, args, float_tan)
    MathAsin -> domain_unit(st, args, float_asin)
    MathAcos -> domain_unit(st, args, float_acos)
    MathAtan -> math_atan(st, args)
    MathAtan2 -> math_atan2(st, args)
    MathExp -> math_exp(st, args)
    MathLog2 -> log_domain(st, args, float_log2)
    MathLog10 -> log_domain(st, args, float_log10)
    MathRandom -> math_random(st)
    MathSign -> math_sign(st, args)
    MathCbrt -> math_cbrt(st, args)
    MathHypot -> math_hypot(st, args)
    MathFround -> math_fround(st, args)
    MathF16round -> math_f16round(st, args)
    MathClz32 -> math_clz32(st, args)
    MathImul -> math_imul(st, args)
    MathExpm1 -> math_expm1(st, args)
    MathLog1p -> math_log1p(st, args)
    MathSinh -> math_sinh(st, args)
    MathCosh -> math_cosh(st, args)
    MathTanh -> math_tanh(st, args)
    MathAsinh -> neg_zero_preserving(st, args, float_asinh)
    MathAcosh -> math_acosh(st, args)
    MathAtanh -> math_atanh(st, args)
    MathSumPrecise -> math_sum_precise(st, args)
  }
}

fn math_pow(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use a, b <- math_binary(st, args)
  num_exp(a, b)
}

// float.absolute_value gets -0.0 wrong
fn math_abs(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use x <- math_unary(st, args)
  case x {
    JInt(n) if n < 0 -> JInt(0 - n)
    JInt(_) -> x
    JFloat(n) ->
      case is_negative_float(n) {
        True -> JFloat(0.0 -. n)
        False -> JFloat(n)
      }
    JNan -> JNan
    JPosInf | JNegInf -> JPosInf
  }
}

fn math_sqrt(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use x <- math_unary(st, args)
  case x {
    JInt(_) | JFloat(_) -> {
      let n = finite_to_float(x)
      case n <. 0.0 {
        True -> JNan
        False -> JFloat(float_sqrt(n))
      }
    }
    JNan | JNegInf -> JNan
    JPosInf -> JPosInf
  }
}

type Extremum {
  Max
  Min
}

fn math_max(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  math_extremum(st, args, Max)
}

fn math_min(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  math_extremum(st, args, Min)
}

fn math_extremum(
  st: Agent,
  args: List(JsVal),
  which: Extremum,
) -> #(JsVal, Agent) {
  let #(seed, dominant, keep_acc) = case which {
    Max -> #(JNegInf, JPosInf, fn(a: Float, b: Float) {
      a >=. b && { a >. b || !rt_val.is_neg_zero(a) }
    })
    Min -> #(JPosInf, JNegInf, fn(a: Float, b: Float) {
      a <=. b && { a <. b || !rt_val.is_neg_zero(b) }
    })
  }
  // tonumber every arg before folding because the order is observable
  let #(nums, st) = coerce_args(st, args)
  let result =
    list.fold(nums, seed, fn(acc, num) {
      case acc, num {
        JNan, _ | _, JNan -> JNan
        JPosInf, _ | _, JPosInf ->
          case seed {
            JPosInf ->
              case acc == seed {
                True -> num
                False -> acc
              }
            _ -> dominant
          }
        JNegInf, _ | _, JNegInf ->
          case seed {
            JNegInf ->
              case acc == seed {
                True -> num
                False -> acc
              }
            _ -> dominant
          }
        _, _ -> {
          let a = finite_to_float(acc)
          let b = finite_to_float(num)
          case keep_acc(a, b) {
            True -> acc
            False -> num
          }
        }
      }
    })
  #(mk_number(result), st)
}

fn math_atan(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use x <- math_unary(st, args)
  case x {
    JInt(_) | JFloat(_) -> JFloat(float_atan(finite_to_float(x)))
    JNan -> JNan
    JPosInf -> JFloat(float_atan2(1.0, 0.0))
    JNegInf -> JFloat(float_atan2(-1.0, 0.0))
  }
}

fn math_atan2(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use y, x <- math_binary(st, args)
  case y, x {
    JNan, _ | _, JNan -> JNan
    JPosInf, JPosInf -> JFloat(float_atan2(1.0, 1.0))
    JPosInf, JNegInf -> JFloat(float_atan2(1.0, -1.0))
    JNegInf, JPosInf -> JFloat(float_atan2(-1.0, 1.0))
    JNegInf, JNegInf -> JFloat(float_atan2(-1.0, -1.0))
    JPosInf, _ -> JFloat(float_atan2(1.0, 0.0))
    JNegInf, _ -> JFloat(float_atan2(-1.0, 0.0))
    // sign follows y and -0 counts as negative
    _, JPosInf ->
      case is_negative_float(finite_to_float(y)) {
        True -> JFloat(-0.0)
        False -> JFloat(0.0)
      }
    _, JNegInf ->
      case is_negative_float(finite_to_float(y)) {
        True -> JFloat(-3.141592653589793)
        False -> JFloat(3.141592653589793)
      }
    _, _ -> JFloat(float_atan2(finite_to_float(y), finite_to_float(x)))
  }
}

fn math_exp(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use x <- math_unary(st, args)
  case x {
    JInt(_) | JFloat(_) -> exp_total(finite_to_float(x))
    JNan -> JNan
    JPosInf -> JPosInf
    JNegInf -> JFloat(0.0)
  }
}

fn math_random(st: Agent) -> #(JsVal, Agent) {
  #(mk_number(JFloat(st.store.meta.hooks.random())), st)
}

fn math_sign(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use x <- math_unary(st, args)
  case x {
    JInt(n) if n > 0 -> JInt(1)
    JInt(n) if n < 0 -> JInt(-1)
    JInt(_) -> JInt(0)
    JFloat(n) if n >. 0.0 -> JInt(1)
    JFloat(n) if n <. 0.0 -> JInt(-1)
    JFloat(n) -> JFloat(n)
    JNan -> JNan
    JPosInf -> JInt(1)
    JNegInf -> JInt(-1)
  }
}

fn math_cbrt(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use x <- math_unary(st, args)
  case x {
    JInt(_) | JFloat(_) -> {
      let n = finite_to_float(x)
      keep_neg_zero(n, case n <. 0.0 {
        True -> num_negate(pow_total(float.absolute_value(n), 1.0 /. 3.0))
        False -> pow_total(n, 1.0 /. 3.0)
      })
    }
    JNan -> JNan
    JPosInf -> JPosInf
    JNegInf -> JNegInf
  }
}

fn math_hypot(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  let #(nums, st) = coerce_args(st, args)
  let #(inf, nan, finites) =
    list.fold(nums, #(False, False, []), fn(acc, n) {
      let #(i, na, vs) = acc
      case n {
        JPosInf | JNegInf -> #(True, na, vs)
        JNan -> #(i, True, vs)
        JInt(_) | JFloat(_) -> #(i, na, [finite_to_float(n), ..vs])
      }
    })
  let result = case inf, nan {
    True, _ -> JPosInf
    _, True -> JNan
    _, _ -> hypot_total(finites)
  }
  #(mk_number(result), st)
}

fn math_clz32(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use x <- math_unary(st, args)
  let n = rt_val.num_to_uint32(x)
  JInt(count_leading_zeros_32(n))
}

fn math_imul(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use a, b <- math_binary(st, args)
  let a32 = rt_val.num_to_int32(a)
  let b32 = rt_val.num_to_int32(b)
  // stay in ints because a float would drop low bits
  JInt(rt_val.wrap_int32(a32 * b32))
}

fn math_expm1(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use x <- math_unary(st, args)
  case x {
    JInt(_) | JFloat(_) -> {
      let n = finite_to_float(x)
      keep_neg_zero(n, expm1_finite(n))
    }
    JNan -> JNan
    JPosInf -> JPosInf
    JNegInf -> JFloat(-1.0)
  }
}

// kahan's expm1 correction
fn expm1_finite(n: Float) -> JsNum {
  case exp_total(n) {
    JFloat(u) if u >=. 1.0 && u <=. 1.0 -> JFloat(n)
    JFloat(u) -> {
      let um1 = u -. 1.0
      case um1 == -1.0 {
        True -> JFloat(-1.0)
        // divide first or expm1(708) overflows
        False -> JFloat(um1 *. { n /. float_log(u) })
      }
    }
    JPosInf -> JPosInf
    other -> other
  }
}

fn math_log1p(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use x <- math_unary(st, args)
  case x {
    JNan | JNegInf -> JNan
    JPosInf -> JPosInf
    JInt(_) | JFloat(_) -> {
      let n = finite_to_float(x)
      case n <. -1.0, n == -1.0 {
        True, _ -> JNan
        _, True -> JNegInf
        _, _ -> keep_neg_zero(n, log1p_finite(n))
      }
    }
  }
}

fn log1p_finite(n: Float) -> JsNum {
  let u = 1.0 +. n
  case u == 1.0 {
    True -> JFloat(n)
    False -> JFloat(float_log(u) *. { n /. { u -. 1.0 } })
  }
}

fn math_fround(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use x <- math_unary(st, args)
  case x {
    JInt(_) | JFloat(_) -> to_float32(finite_to_float(x))
    other -> other
  }
}

fn math_f16round(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use x <- math_unary(st, args)
  typed_array_bytes.decode_f16_bits(typed_array_bytes.f16_bits(x))
}

fn math_sinh(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use x <- math_unary(st, args)
  case x {
    JInt(_) | JFloat(_) -> {
      let n = finite_to_float(x)
      keep_neg_zero(n, sinh_total(n))
    }
    other -> other
  }
}

fn math_cosh(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use x <- math_unary(st, args)
  case x {
    JInt(_) | JFloat(_) -> cosh_total(finite_to_float(x))
    JNan -> JNan
    JPosInf | JNegInf -> JPosInf
  }
}

fn math_tanh(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use x <- math_unary(st, args)
  case x {
    JInt(_) | JFloat(_) -> {
      let n = finite_to_float(x)
      keep_neg_zero(n, JFloat(float_tanh(n)))
    }
    JNan -> JNan
    JPosInf -> JFloat(1.0)
    JNegInf -> JFloat(-1.0)
  }
}

fn math_acosh(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use x <- math_unary(st, args)
  case x {
    JInt(_) | JFloat(_) -> {
      let n = finite_to_float(x)
      case n <. 1.0 {
        True -> JNan
        False -> JFloat(float_acosh(n))
      }
    }
    JNan | JNegInf -> JNan
    JPosInf -> JPosInf
  }
}

fn math_atanh(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use x <- math_unary(st, args)
  case x {
    JInt(_) | JFloat(_) -> {
      let n = finite_to_float(x)
      case n <. -1.0 || n >. 1.0, n == -1.0, n == 1.0 {
        True, _, _ -> JNan
        _, True, _ -> JNegInf
        _, _, True -> JPosInf
        _, _, _ -> keep_neg_zero(n, JFloat(float_atanh(n)))
      }
    }
    _ -> JNan
  }
}

// finite sums are exact integer multiples of 2^-1074
type PreciseSum {
  MinusZero
  Finite(Int)
  PlusInfinity
  MinusInfinity
  NotANumber
}

fn math_sum_precise(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  let items =
    rt_val.require_object_coercible(st, helpers.first_arg_or_undefined(args))
  let #(rec, st) = iter_protocol.get_iterator_sync(st, items)
  sum_precise_loop(st, rec, MinusZero)
}

fn sum_precise_loop(
  st: Agent,
  rec: IteratorRecord,
  acc: PreciseSum,
) -> #(JsVal, Agent) {
  case iter_protocol.iterator_step_value(st, rec) {
    #(None, st) -> #(mk_number(sum_precise_result(acc)), st)
    #(Some(v), st) ->
      case classify(v) {
        KNum(n) -> sum_precise_loop(st, rec, sum_precise_add(acc, n))
        _ ->
          iter_protocol.close_throw_type(
            st,
            rec.iterator,
            "Math.sumPrecise iterable must only contain numbers",
          )
      }
  }
}

fn sum_precise_add(acc: PreciseSum, n: JsNum) -> PreciseSum {
  case acc, n {
    NotANumber, _ | _, JNan -> NotANumber
    MinusInfinity, JPosInf | PlusInfinity, JNegInf -> NotANumber
    _, JPosInf -> PlusInfinity
    _, JNegInf -> MinusInfinity
    PlusInfinity, _ | MinusInfinity, _ -> acc
    MinusZero, JFloat(f) ->
      case rt_val.is_neg_zero(f) {
        True -> acc
        False -> Finite(scaled_exact(n))
      }
    MinusZero, _ -> Finite(scaled_exact(n))
    Finite(sum), _ -> Finite(sum + scaled_exact(n))
  }
}

const sign_bit = 0x8000000000000000

const inf_bits = 0x7FF0000000000000

// n × 2^1074 exactly
fn scaled_exact(n: JsNum) -> Int {
  case n {
    JInt(i) -> int.bitwise_shift_left(i, 1074)
    _ -> {
      let bits = typed_array_bytes.f64_bits(n)
      let exp = int.bitwise_and(int.bitwise_shift_right(bits, 52), 0x7FF)
      let frac = int.bitwise_and(bits, rt_val.two_pow_52 - 1)
      let mag = case exp {
        0 -> frac
        _ -> int.bitwise_shift_left(frac + rt_val.two_pow_52, exp - 1)
      }
      case bits >= sign_bit {
        True -> 0 - mag
        False -> mag
      }
    }
  }
}

fn sum_precise_result(acc: PreciseSum) -> JsNum {
  case acc {
    NotANumber -> JNan
    PlusInfinity -> JPosInf
    MinusInfinity -> JNegInf
    MinusZero -> JFloat(-0.0)
    Finite(sum) -> {
      let bits = descaled_bits(int.absolute_value(sum))
      typed_array_bytes.decode_f64_bits(case sum < 0 {
        True -> bits + sign_bit
        False -> bits
      })
    }
  }
}

// nearest ieee bits for mag × 2^-1074. a carry rolls into the exponent
fn descaled_bits(mag: Int) -> Int {
  let shift = rt_val.bit_length(mag) - 53
  case shift <= 0 {
    True -> mag
    False ->
      int.min(
        shift * rt_val.two_pow_52 + rt_val.shift_right_half_even(mag, shift),
        inf_bits,
      )
  }
}

fn math_unary(
  st: Agent,
  args: List(JsVal),
  apply: fn(JsNum) -> JsNum,
) -> #(JsVal, Agent) {
  let #(x, st) = rt_val.to_number(st, helpers.first_arg_or_undefined(args))
  #(mk_number(apply(x)), st)
}

fn math_binary(
  st: Agent,
  args: List(JsVal),
  apply: fn(JsNum, JsNum) -> JsNum,
) -> #(JsVal, Agent) {
  let #(a_val, b_val) = helpers.two_args_or_undefined(args)
  let #(a, st) = rt_val.to_number(st, a_val)
  let #(b, st) = rt_val.to_number(st, b_val)
  #(mk_number(apply(a, b)), st)
}

fn coerce_args(st: Agent, args: List(JsVal)) -> #(List(JsNum), Agent) {
  coerce_args_loop(st, args, [])
}

fn coerce_args_loop(
  st: Agent,
  args: List(JsVal),
  acc: List(JsNum),
) -> #(List(JsNum), Agent) {
  case args {
    [] -> #(list.reverse(acc), st)
    [arg, ..rest] -> {
      let #(n, st) = rt_val.to_number(st, arg)
      coerce_args_loop(st, rest, [n, ..acc])
    }
  }
}

fn finite_to_float(n: JsNum) -> Float {
  case n {
    JInt(i) -> int.to_float(i)
    JFloat(f) -> f
    JNan | JPosInf | JNegInf ->
      panic as "finite_to_float on non-finite JsNum (Math dispatch bug)"
  }
}

fn is_negative_float(n: Float) -> Bool {
  n <. 0.0 || rt_val.is_neg_zero(n)
}

fn keep_neg_zero(n: Float, result: JsNum) -> JsNum {
  case rt_val.is_neg_zero(n) {
    True -> JFloat(-0.0)
    False -> result
  }
}

fn neg_zero_preserving(
  st: Agent,
  args: List(JsVal),
  f: fn(Float) -> Float,
) -> #(JsVal, Agent) {
  use x <- math_unary(st, args)
  case x {
    JInt(_) | JFloat(_) -> {
      let n = finite_to_float(x)
      keep_neg_zero(n, JFloat(f(n)))
    }
    other -> other
  }
}

fn rounding_passthrough(
  st: Agent,
  args: List(JsVal),
  f: fn(Float) -> Float,
) -> #(JsVal, Agent) {
  use x <- math_unary(st, args)
  case x {
    JInt(_) -> x
    JFloat(n) -> {
      let r = f(n)
      let i = rt_val.float_to_int(r)
      case
        int.to_float(i) == r
        && !rt_val.is_neg_zero(r)
        && i >= 0 - limits.max_safe_integer
        && i <= limits.max_safe_integer
      {
        True -> JInt(i)
        False -> JFloat(r)
      }
    }
    other -> other
  }
}

fn finite_or_nan(
  st: Agent,
  args: List(JsVal),
  f: fn(Float) -> Float,
) -> #(JsVal, Agent) {
  use x <- math_unary(st, args)
  case x {
    JInt(_) | JFloat(_) -> JFloat(f(finite_to_float(x)))
    _ -> JNan
  }
}

fn log_domain(
  st: Agent,
  args: List(JsVal),
  f: fn(Float) -> Float,
) -> #(JsVal, Agent) {
  use x <- math_unary(st, args)
  case x {
    JNan | JNegInf -> JNan
    JPosInf -> JPosInf
    JInt(_) | JFloat(_) -> {
      let n = finite_to_float(x)
      // a 0.0 pattern only matches +0.0 on otp 27+
      case n >=. 0.0 && n <=. 0.0, n <. 0.0 {
        True, _ -> JNegInf
        _, True -> JNan
        _, _ -> JFloat(f(n))
      }
    }
  }
}

fn domain_unit(
  st: Agent,
  args: List(JsVal),
  f: fn(Float) -> Float,
) -> #(JsVal, Agent) {
  use x <- math_unary(st, args)
  case x {
    JInt(_) | JFloat(_) -> {
      let n = finite_to_float(x)
      case n <. -1.0 || n >. 1.0 {
        True -> JNan
        False -> JFloat(f(n))
      }
    }
    _ -> JNan
  }
}

fn js_round(n: Float) -> Float {
  let floored = float_floor(n)
  let rounded = case n -. floored >=. 0.5 {
    True -> floored +. 1.0
    False -> floored
  }
  case rounded >=. 0.0 && rounded <=. 0.0 && is_negative_float(n) {
    True -> -0.0
    False -> rounded
  }
}

fn js_trunc(n: Float) -> Float {
  case rt_val.is_neg_zero(n) {
    True -> n
    False -> {
      let whole = rt_val.float_to_int(n)
      case whole {
        0 if n <. 0.0 -> -0.0
        _ if whole > limits.max_safe_integer -> n
        _ if whole < 0 - limits.max_safe_integer -> n
        _ -> int.to_float(whole)
      }
    }
  }
}

fn count_leading_zeros_32(n: Int) -> Int {
  case n {
    0 -> 32
    _ -> count_leading_zeros_32_loop(n, 16, 0)
  }
}

// keeps whichever half holds the top set bit, halving the window each step
fn count_leading_zeros_32_loop(n: Int, width: Int, count: Int) -> Int {
  case width, int.bitwise_shift_right(n, width) {
    0, _ -> count
    _, 0 -> count_leading_zeros_32_loop(n, width / 2, count + width)
    _, high -> count_leading_zeros_32_loop(high, width / 2, count)
  }
}

fn num_exp(base: JsNum, exp: JsNum) -> JsNum {
  case base, exp {
    _, JNan -> JNan
    _, JInt(0) -> JInt(1)
    _, JFloat(e) if e >=. 0.0 && e <=. 0.0 -> JInt(1)
    JNan, _ -> JNan
    JPosInf, _ ->
      case exp_is_positive(exp) {
        True -> JPosInf
        False -> JFloat(0.0)
      }
    JNegInf, _ ->
      case exp_is_positive(exp), is_odd_integer(exp) {
        True, True -> JNegInf
        True, False -> JPosInf
        False, True -> JFloat(-0.0)
        False, False -> JFloat(0.0)
      }
    _, JPosInf | _, JNegInf -> {
      let ab = float.absolute_value(finite_to_float(base))
      case ab >. 1.0, ab <. 1.0, exp {
        True, _, JPosInf | _, True, JNegInf -> JPosInf
        _, True, JPosInf | True, _, JNegInf -> JFloat(0.0)
        _, _, _ -> JNan
      }
    }
    _, _ -> pow_total(finite_to_float(base), finite_to_float(exp))
  }
}

fn exp_is_positive(exp: JsNum) -> Bool {
  case exp {
    JInt(n) -> n > 0
    JFloat(f) -> f >. 0.0
    JPosInf -> True
    JNegInf | JNan -> False
  }
}

fn is_odd_integer(n: JsNum) -> Bool {
  case n {
    JInt(i) -> int.is_odd(i)
    JFloat(f) ->
      case rt_val.integral_int(f) {
        Some(i) -> int.is_odd(i)
        None -> False
      }
    _ -> False
  }
}

fn num_negate(n: JsNum) -> JsNum {
  case n {
    JNan -> JNan
    JPosInf -> JNegInf
    JNegInf -> JPosInf
    JInt(x) -> JInt(0 - x)
    JFloat(x) -> JFloat(float.negate(x))
  }
}

// math bifs that can overflow raise badarith, so they stay in the ffi

@external(erlang, "arc_rt_math_ffi", "exp_total")
fn exp_total(x: Float) -> JsNum

@external(erlang, "arc_rt_math_ffi", "pow_total")
fn pow_total(base: Float, exp: Float) -> JsNum

@external(erlang, "arc_rt_math_ffi", "cosh_total")
fn cosh_total(x: Float) -> JsNum

@external(erlang, "arc_rt_math_ffi", "sinh_total")
fn sinh_total(x: Float) -> JsNum

@external(erlang, "arc_rt_math_ffi", "hypot_total")
fn hypot_total(values: List(Float)) -> JsNum

@external(erlang, "arc_rt_math_ffi", "to_float32")
fn to_float32(x: Float) -> JsNum

@external(erlang, "math", "sqrt")
fn float_sqrt(x: Float) -> Float

@external(erlang, "math", "log")
fn float_log(x: Float) -> Float

@external(erlang, "math", "sin")
fn float_sin(x: Float) -> Float

@external(erlang, "math", "cos")
fn float_cos(x: Float) -> Float

@external(erlang, "math", "floor")
fn float_floor(x: Float) -> Float

@external(erlang, "math", "ceil")
fn float_ceil(x: Float) -> Float

@external(erlang, "math", "tan")
fn float_tan(x: Float) -> Float

@external(erlang, "math", "asin")
fn float_asin(x: Float) -> Float

@external(erlang, "math", "acos")
fn float_acos(x: Float) -> Float

@external(erlang, "math", "atan")
fn float_atan(x: Float) -> Float

@external(erlang, "math", "atan2")
fn float_atan2(y: Float, x: Float) -> Float

@external(erlang, "math", "log2")
fn float_log2(x: Float) -> Float

@external(erlang, "math", "log10")
fn float_log10(x: Float) -> Float

@external(erlang, "math", "tanh")
fn float_tanh(x: Float) -> Float

@external(erlang, "math", "asinh")
fn float_asinh(x: Float) -> Float

@external(erlang, "math", "acosh")
fn float_acosh(x: Float) -> Float

@external(erlang, "math", "atanh")
fn float_atanh(x: Float) -> Float
