import arc/bytecode/error_kind.{JsError, UriError}
import arc/rt/builtins/common
import arc/rt/builtins/helpers
import arc/rt/realm as rt_realm
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type GlobalNative, type Handle, type JsNum, type JsVal,
  GlobalDecodeUri, GlobalDecodeUriComponent, GlobalEncodeUri,
  GlobalEncodeUriComponent, GlobalEscape, GlobalEval, GlobalIsFinite,
  GlobalIsNaN, GlobalN, GlobalParseFloat, GlobalParseInt, GlobalUnescape,
  IndirectEval, JFloat, JInt, JNan, JNegInf, JPosInf, KHandle, KStr, NativeFn,
  SObject, mk_bool, mk_number, mk_string,
}
import arc/rt/utf8
import arc/rt/val as rt_val
import gleam/option.{type Option, None, Some}

pub type GlobalFns {
  GlobalFns(
    eval: Handle,
    parse_int: Handle,
    parse_float: Handle,
    is_nan: Handle,
    is_finite: Handle,
    decode_uri: Handle,
    encode_uri: Handle,
    decode_uri_component: Handle,
    encode_uri_component: Handle,
    escape: Handle,
    unescape: Handle,
  )
}

pub fn init(
  st: Agent,
  function_proto: Handle,
  realm: Int,
  parse_int parse_int: Handle,
  parse_float parse_float: Handle,
  is_nan is_nan: Handle,
  is_finite is_finite: Handle,
) -> #(GlobalFns, Agent) {
  let alloc = fn(st, token, name, len) {
    common.alloc_rooted_native_fn(st, function_proto, GlobalN(token), name, len)
  }
  let #(eval, st) = alloc(st, GlobalEval(realm:), "eval", 1)
  let #(encode_uri, st) = alloc(st, GlobalEncodeUri, "encodeURI", 1)
  let #(encode_uri_component, st) =
    alloc(st, GlobalEncodeUriComponent, "encodeURIComponent", 1)
  let #(decode_uri, st) = alloc(st, GlobalDecodeUri, "decodeURI", 1)
  let #(decode_uri_component, st) =
    alloc(st, GlobalDecodeUriComponent, "decodeURIComponent", 1)
  let #(escape, st) = alloc(st, GlobalEscape, "escape", 1)
  let #(unescape, st) = alloc(st, GlobalUnescape, "unescape", 1)
  #(
    GlobalFns(
      eval:,
      parse_int:,
      parse_float:,
      is_nan:,
      is_finite:,
      decode_uri:,
      encode_uri:,
      decode_uri_component:,
      encode_uri_component:,
      escape:,
      unescape:,
    ),
    st,
  )
}

pub fn dispatch(
  st: Agent,
  native: GlobalNative,
  _this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  case native {
    GlobalEval(realm:) -> indirect_eval(st, realm, args)
    GlobalParseInt -> {
      let #(val, radix) = helpers.two_args_or_undefined(args)
      let #(n, st) = parse_int_value(st, val, radix)
      #(mk_number(n), st)
    }
    GlobalParseFloat -> {
      let val = helpers.first_arg_or_undefined(args)
      let #(n, st) = parse_float_value(st, val)
      #(mk_number(n), st)
    }
    GlobalIsNaN -> global_is_nan(st, args)
    GlobalIsFinite -> global_is_finite(st, args)
    GlobalEncodeUri -> uri_encode_dispatch(st, args, whole: True)
    GlobalEncodeUriComponent -> uri_encode_dispatch(st, args, whole: False)
    GlobalDecodeUri -> uri_decode_dispatch(st, args, whole: True)
    GlobalDecodeUriComponent -> uri_decode_dispatch(st, args, whole: False)
    GlobalEscape -> {
      let #(s, st) = rt_val.to_string(st, helpers.first_arg_or_undefined(args))
      #(escape(s), st)
    }
    GlobalUnescape -> {
      let #(s, st) = rt_val.to_string(st, helpers.first_arg_or_undefined(args))
      #(mk_string(unescape(s)), st)
    }
  }
}

fn indirect_eval(st: Agent, realm: Int, args: List(JsVal)) -> #(JsVal, Agent) {
  let x = helpers.first_arg_or_undefined(args)
  case types.classify(x) {
    KStr(source) -> {
      use st <- rt_realm.with_realm(st, realm)
      st.store.ops.eval_hook(st, source, IndirectEval)
    }
    _ -> #(x, st)
  }
}

// §13.3.6.1 step 6.a: is callee this realm's %eval%
pub fn is_intrinsic_eval(st: Agent, callee: JsVal) -> Bool {
  case types.classify(callee) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: NativeFn(token: GlobalN(GlobalEval(realm:)), ..), ..) ->
          realm == st.realm.id
        _ -> False
      }
    _ -> False
  }
}

pub fn parse_int_value(
  st: Agent,
  val: JsVal,
  radix_val: JsVal,
) -> #(JsNum, Agent) {
  let #(s, st) = rt_val.to_string(st, val)
  let #(radix_int, st) = rt_val.to_int32(st, radix_val)
  // strip sign before prefix check so "-0x10" works
  let #(bytes, negative) = case <<utf8.trim_leading_js_ws(s):utf8>> {
    <<"-", rest:bits>> -> #(rest, True)
    <<"+", rest:bits>> -> #(rest, False)
    bytes -> #(bytes, False)
  }
  let #(radix, strip_prefix) = case radix_int {
    0 -> #(10, True)
    16 -> #(16, True)
    n -> #(n, False)
  }
  let #(bytes, radix) = case strip_prefix, bytes {
    True, <<"0x", rest:bits>> | True, <<"0X", rest:bits>> -> #(rest, 16)
    _, _ -> #(bytes, radix)
  }
  case radix >= 2 && radix <= 36 {
    False -> #(JNan, st)
    True -> #(parse_int_digits(bytes, radix, negative), st)
  }
}

pub fn parse_float_value(st: Agent, val: JsVal) -> #(JsNum, Agent) {
  let #(s, st) = rt_val.to_string(st, val)
  #(parse_decimal_string(utf8.trim_leading_js_ws(s)), st)
}

fn parse_int_digits(
  bytes: BitArray,
  radix: Int,
  negative negative: Bool,
) -> JsNum {
  case scan_radix_digits(bytes, radix, 0, 0) {
    #(0, _) -> JNan
    #(_, math_int) ->
      case negative, math_int {
        True, 0 -> JFloat(-0.0)
        True, n -> rt_val.int_number(0 - n)
        False, n -> rt_val.int_number(n)
      }
  }
}

fn scan_radix_digits(
  bytes: BitArray,
  radix: Int,
  count: Int,
  acc: Int,
) -> #(Int, Int) {
  case bytes {
    <<c, rest:bits>> ->
      case digit_value(c, radix) {
        Some(d) -> scan_radix_digits(rest, radix, count + 1, acc * radix + d)
        None -> #(count, acc)
      }
    _ -> #(count, acc)
  }
}

fn digit_value(c: Int, radix: Int) -> Option(Int) {
  let v = case c {
    _ if c >= 48 && c <= 57 -> c - 48
    _ if c >= 65 && c <= 90 -> c - 55
    _ if c >= 97 && c <= 122 -> c - 87
    _ -> radix
  }
  case v < radix {
    True -> Some(v)
    False -> None
  }
}

// §19.2.4 longest strdecimalliteral prefix
fn parse_decimal_string(text: String) -> JsNum {
  let bytes = <<text:utf8>>
  case scan_decimal_literal(bytes) {
    0 -> JNan
    len -> rt_val.string_to_number(bytes_prefix(bytes, len))
  }
}

@external(erlang, "binary", "part")
fn binary_part(s: BitArray, start: Int, len: Int) -> String

fn bytes_prefix(bytes: BitArray, len: Int) -> String {
  binary_part(bytes, 0, len)
}

fn scan_decimal_literal(bytes: BitArray) -> Int {
  let #(sign_len, rest) = case bytes {
    <<"+", r:bits>> | <<"-", r:bits>> -> #(1, r)
    _ -> #(0, bytes)
  }
  case rest {
    <<"Infinity", _:bits>> -> sign_len + 8
    _ ->
      case scan_unsigned_decimal(rest) {
        0 -> 0
        n -> sign_len + n
      }
  }
}

fn scan_unsigned_decimal(bytes: BitArray) -> Int {
  let #(icount, after_int) = scan_digit_run(bytes, 0)
  let #(mantissa_len, after_mantissa) = case after_int {
    <<".", after_dot:bits>> -> {
      let #(fcount, after_frac) = scan_digit_run(after_dot, 0)
      case icount + fcount > 0 {
        True -> #(icount + 1 + fcount, after_frac)
        False -> #(0, after_frac)
      }
    }
    _ -> #(icount, after_int)
  }
  case mantissa_len {
    0 -> 0
    _ -> mantissa_len + scan_exponent_length(after_mantissa)
  }
}

fn scan_digit_run(bytes: BitArray, count: Int) -> #(Int, BitArray) {
  case bytes {
    <<c, rest:bits>> if c >= 48 && c <= 57 -> scan_digit_run(rest, count + 1)
    _ -> #(count, bytes)
  }
}

fn scan_exponent_length(bytes: BitArray) -> Int {
  case bytes {
    <<"e", rest:bits>> | <<"E", rest:bits>> -> {
      let #(sign_len, digits) = case rest {
        <<"+", r:bits>> | <<"-", r:bits>> -> #(1, r)
        _ -> #(0, rest)
      }
      case scan_digit_run(digits, 0) {
        #(0, _) -> 0
        #(dcount, _) -> 1 + sign_len + dcount
      }
    }
    _ -> 0
  }
}

fn global_is_nan(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  let #(num, st) = rt_val.to_number(st, helpers.first_arg_or_undefined(args))
  let result = case num {
    JNan -> True
    _ -> False
  }
  #(mk_bool(result), st)
}

fn global_is_finite(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  let #(num, st) = rt_val.to_number(st, helpers.first_arg_or_undefined(args))
  let result = case num {
    JInt(_) | JFloat(_) -> True
    JNan | JPosInf | JNegInf -> False
  }
  #(mk_bool(result), st)
}

fn uri_encode_dispatch(
  st: Agent,
  args: List(JsVal),
  whole whole: Bool,
) -> #(JsVal, Agent) {
  let #(s, st) = rt_val.to_string(st, helpers.first_arg_or_undefined(args))
  #(uri_encode(s, whole), st)
}

fn uri_decode_dispatch(
  st: Agent,
  args: List(JsVal),
  whole whole: Bool,
) -> #(JsVal, Agent) {
  let #(s, st) = rt_val.to_string(st, helpers.first_arg_or_undefined(args))
  case uri_decode(s, whole) {
    Ok(decoded) -> #(mk_string(decoded), st)
    Error(Nil) -> rt_val.throw(st, JsError(UriError, "URI malformed"))
  }
}

@external(erlang, "arc_rt_uri_ffi", "encode")
fn uri_encode(text: String, whole: Bool) -> JsVal

@external(erlang, "arc_rt_uri_ffi", "decode")
fn uri_decode(text: String, whole: Bool) -> Result(String, Nil)

// §B.2.1.1, the answer is ascii
@external(erlang, "arc_rt_uri_ffi", "escape")
fn escape(text: String) -> JsVal

@external(erlang, "arc_rt_uri_ffi", "unescape")
fn unescape(text: String) -> String
