import arc/rt/builtins/common
import arc/rt/builtins/helpers
import arc/rt/builtins/iter_protocol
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
  _this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let v = math_kernel(native, args)
  case rt_val.is_miss(v) {
    True -> dispatch_general(st, native, args)
    False -> #(v, st)
  }
}

// the kernel has missed, so it isn't all numbers yet
fn dispatch_general(
  st: Agent,
  native: MathNative,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  case native {
    MathRandom -> #(mk_number(JFloat(st.store.meta.hooks.random())), st)
    MathF16round -> math_f16round(st, args)
    MathSumPrecise -> math_sum_precise(st, args)
    MathMax | MathMin | MathHypot -> on_numbers(st, native, args)
    MathPow | MathAtan2 | MathImul -> {
      let #(a, b) = helpers.two_args_or_undefined(args)
      on_numbers(st, native, [a, b])
    }
    _ -> {
      let #(x, st) = rt_val.to_number(st, helpers.first_arg_or_undefined(args))
      #(math_kernel(native, [mk_number(x)]), st)
    }
  }
}

// all are converted before the first one is looked at, as the order is observable
fn on_numbers(
  st: Agent,
  native: MathNative,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let #(st, nums) =
    list.map_fold(args, st, fn(st, arg) {
      let #(n, st) = rt_val.to_number(st, arg)
      #(st, mk_number(n))
    })
  #(math_kernel(native, nums), st)
}

fn math_f16round(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  let #(x, st) = rt_val.to_number(st, helpers.first_arg_or_undefined(args))
  let bits = typed_array_bytes.f16_bits(x)
  #(mk_number(typed_array_bytes.decode_f16_bits(bits)), st)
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
