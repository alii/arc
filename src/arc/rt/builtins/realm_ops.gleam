import arc/bytecode/error_kind.{
  type ErrorKind, EvalError, RangeError, ReferenceError, SyntaxError, TypeError,
  UriError,
}
import arc/bytecode/names
import arc/internal/tree_array.{type TreeArray}
import arc/rt/builtins/common
import arc/rt/error_stack
import arc/rt/prop_map
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type BufferStorage, type Handle, type JsVal, type ObjKind,
  type Realm, ArrayBufferObj, BigIntObj, BooleanObj, KBig, KBool, KHandle, KNull,
  KNum, KStr, KSym, KTdz, KUndef, NumberObj, StringObj, SymbolObj, classify,
  mk_bool, mk_object, mk_string, plain_object,
}
import arc/rt/val as rt_val
import gleam/option.{type Option, Some}

fn error_kind_prototype(r: Realm, kind: ErrorKind) -> Handle {
  case kind {
    TypeError -> r.type_error.prototype
    RangeError -> r.range_error.prototype
    ReferenceError -> r.reference_error.prototype
    SyntaxError -> r.syntax_error.prototype
    UriError -> r.uri_error.prototype
    EvalError -> r.eval_error.prototype
  }
}

pub fn new_error(
  st: Agent,
  kind: ErrorKind,
  message: String,
) -> #(JsVal, Agent) {
  let proto = error_kind_prototype(st.realm, kind)
  let name = error_kind.name(kind)
  let message = mk_string(message)
  let #(msg_prop, st) = rt_store.builtin_property(st, message)
  let #(h, st) =
    common.alloc_error_object(
      st,
      proto,
      prop_map.insert(prop_map.new(), names.message, msg_prop),
      error_stack.capture(st, name, message),
    )
  #(mk_object(h), st)
}

pub fn alloc_object(
  st: Agent,
  kind: ObjKind,
  proto: Handle,
) -> #(Handle, Agent) {
  rt_store.cell_new(st, plain_object(kind, Some(proto), prop_map.new()))
}

/// an instance of a class, with what rt_call.instance_proto gives or the class's as_proto
pub fn alloc_instance(
  st: Agent,
  kind: ObjKind,
  proto: Option(Handle),
) -> #(Handle, Agent) {
  rt_store.cell_new(st, plain_object(kind, proto, prop_map.new()))
}

pub fn alloc_array_buffer(
  st: Agent,
  storage: BufferStorage,
) -> #(Handle, Agent) {
  alloc_instance(st, ArrayBufferObj(storage:), st.realm.array_buffer.as_proto)
}

// §7.1.18 toobject
pub fn wrap_primitive(st: Agent, v: JsVal) -> #(Handle, Agent) {
  case classify(v) {
    KHandle(h) -> #(h, st)
    KStr(_) -> alloc_instance(st, StringObj(v), st.realm.string.as_proto)
    KNum(n) -> alloc_instance(st, NumberObj(n), st.realm.number.as_proto)
    KBool(b) -> alloc_instance(st, BooleanObj(b), st.realm.boolean.as_proto)
    KSym(id) -> alloc_instance(st, SymbolObj(id), st.realm.symbol.as_proto)
    KBig(n) -> alloc_instance(st, BigIntObj(n), st.realm.bigint.as_proto)
    KUndef | KNull ->
      rt_val.throw_type_error(st, "Cannot convert undefined or null to object")
    KTdz -> panic as "wrap_primitive: TDZ sentinel escaped into a JsVal"
  }
}

pub fn alloc_iter_result(
  st: Agent,
  value: JsVal,
  done done: Bool,
) -> #(JsVal, Agent) {
  let #(h, st) = rt_store.new_iter_result(st, value, mk_bool(done))
  #(mk_object(h), st)
}

pub fn alloc_array(st: Agent, values: List(JsVal)) -> #(Handle, Agent) {
  common.alloc_array(st, values, st.realm.array.prototype)
}

pub fn new_array(st: Agent, values: List(JsVal)) -> #(JsVal, Agent) {
  let #(h, st) = alloc_array(st, values)
  #(mk_object(h), st)
}

pub fn new_array_of(st: Agent, values: TreeArray(JsVal)) -> #(JsVal, Agent) {
  let #(h, st) = common.alloc_array_of(st, values, st.realm.array.prototype)
  #(mk_object(h), st)
}
