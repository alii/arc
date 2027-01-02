import arc/bytecode/error_kind.{JsError, UriError}
import arc/rt/builtins/common
import arc/rt/builtins/helpers
import arc/rt/js_string
import arc/rt/realm as rt_realm
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type GlobalNative, type Handle, type JsVal, GlobalDecodeUri,
  GlobalDecodeUriComponent, GlobalEncodeUri, GlobalEncodeUriComponent,
  GlobalEscape, GlobalEval, GlobalIsFinite, GlobalIsNaN, GlobalN,
  GlobalParseFloat, GlobalParseInt, GlobalUnescape, IndirectEval, JFloat, JInt,
  JNan, JNegInf, JPosInf, KHandle, KStr, NativeFn, SObject, mk_bool, mk_string,
}
import arc/rt/val as rt_val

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
  realm: Handle,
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
      parse_int_value(st, val, radix)
    }
    GlobalParseFloat ->
      parse_float_value(st, helpers.first_arg_or_undefined(args))
    GlobalIsNaN -> global_is_nan(st, args)
    GlobalIsFinite -> global_is_finite(st, args)
    GlobalEncodeUri -> uri_encode_dispatch(st, args, whole: True)
    GlobalEncodeUriComponent -> uri_encode_dispatch(st, args, whole: False)
    GlobalDecodeUri -> uri_decode_dispatch(st, args, whole: True)
    GlobalDecodeUriComponent -> uri_decode_dispatch(st, args, whole: False)
    GlobalEscape -> {
      let #(s, st) = rt_val.to_wtf8(st, helpers.first_arg_or_undefined(args))
      #(escape(s), st)
    }
    GlobalUnescape -> {
      let #(s, st) = rt_val.to_wtf8(st, helpers.first_arg_or_undefined(args))
      #(mk_string(unescape(s)), st)
    }
  }
}

fn indirect_eval(
  st: Agent,
  realm: Handle,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let x = helpers.first_arg_or_undefined(args)
  case types.classify(x) {
    KStr(_) -> {
      use st <- rt_realm.with_realm(st, realm)
      st.store.ops.eval_hook(st, js_string.wtf8(x), IndirectEval)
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
) -> #(JsVal, Agent) {
  let #(s, st) = rt_val.to_string(st, val)
  let #(radix, st) = rt_val.to_int32(st, radix_val)
  #(leading_int(s, radix), st)
}

pub fn parse_float_value(st: Agent, val: JsVal) -> #(JsVal, Agent) {
  let #(s, st) = rt_val.to_string(st, val)
  #(leading_float(s), st)
}

@external(erlang, "arc_rt_number_text_ffi", "leading_int")
fn leading_int(text: String, radix: Int) -> JsVal

@external(erlang, "arc_rt_number_text_ffi", "leading_float")
fn leading_float(text: String) -> JsVal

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
  let #(s, st) = rt_val.to_wtf8(st, helpers.first_arg_or_undefined(args))
  case uri_encode(s, whole) {
    Ok(encoded) -> #(encoded, st)
    Error(Nil) -> rt_val.throw(st, JsError(UriError, "URI malformed"))
  }
}

fn uri_decode_dispatch(
  st: Agent,
  args: List(JsVal),
  whole whole: Bool,
) -> #(JsVal, Agent) {
  let #(s, st) = rt_val.to_wtf8(st, helpers.first_arg_or_undefined(args))
  case uri_decode(s, whole) {
    Ok(decoded) -> #(mk_string(decoded), st)
    Error(Nil) -> rt_val.throw(st, JsError(UriError, "URI malformed"))
  }
}

@external(erlang, "arc_rt_uri_ffi", "encode")
fn uri_encode(text: String, whole: Bool) -> Result(JsVal, Nil)

@external(erlang, "arc_rt_uri_ffi", "decode")
fn uri_decode(text: String, whole: Bool) -> Result(String, Nil)

// §B.2.1.1, the answer is ascii
@external(erlang, "arc_rt_uri_ffi", "escape")
fn escape(text: String) -> JsVal

@external(erlang, "arc_rt_uri_ffi", "unescape")
fn unescape(text: String) -> String
