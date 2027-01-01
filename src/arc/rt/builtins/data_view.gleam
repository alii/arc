import arc/rt/buffer
import arc/rt/builtins/common
import arc/rt/builtins/helpers.{arg_at, first_arg_or_undefined}
import arc/rt/builtins/realm_ops
import arc/rt/call as rt_call
import arc/rt/types.{
  type Agent, type BuiltinPair, type DataViewNative, type Handle, type JsVal,
  type ObjKind, type ViewElementType, DataViewConstructor, DataViewGet,
  DataViewGetBuffer, DataViewGetByteLength, DataViewGetByteOffset, DataViewN,
  DataViewObj, DataViewSet, Detached, KHandle, KUndef, ViewBig, ViewBigInt64,
  ViewBigUint64, ViewFloat16, ViewFloat32, ViewFloat64, ViewInt16, ViewInt32,
  ViewInt8, ViewNum, ViewUint16, ViewUint32, ViewUint8, classify, mk_bigint,
  mk_int, mk_number, mk_object, mk_undefined,
}
import arc/rt/val as rt_val
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}

pub fn init(
  st: Agent,
  object_proto: Handle,
  function_proto: Handle,
) -> #(BuiltinPair, Agent) {
  let #(getters, st) =
    common.alloc_getters(st, function_proto, [
      #("buffer", DataViewN(DataViewGetBuffer)),
      #("byteLength", DataViewN(DataViewGetByteLength)),
      #("byteOffset", DataViewN(DataViewGetByteOffset)),
    ])
  let #(methods, st) =
    common.alloc_methods(st, function_proto, [
      #("getInt8", DataViewN(DataViewGet(ViewNum(ViewInt8))), 1),
      #("getUint8", DataViewN(DataViewGet(ViewNum(ViewUint8))), 1),
      #("getInt16", DataViewN(DataViewGet(ViewNum(ViewInt16))), 1),
      #("getUint16", DataViewN(DataViewGet(ViewNum(ViewUint16))), 1),
      #("getInt32", DataViewN(DataViewGet(ViewNum(ViewInt32))), 1),
      #("getUint32", DataViewN(DataViewGet(ViewNum(ViewUint32))), 1),
      #("getFloat16", DataViewN(DataViewGet(ViewNum(ViewFloat16))), 1),
      #("getFloat32", DataViewN(DataViewGet(ViewNum(ViewFloat32))), 1),
      #("getFloat64", DataViewN(DataViewGet(ViewNum(ViewFloat64))), 1),
      #("getBigInt64", DataViewN(DataViewGet(ViewBig(ViewBigInt64))), 1),
      #("getBigUint64", DataViewN(DataViewGet(ViewBig(ViewBigUint64))), 1),
      #("setInt8", DataViewN(DataViewSet(ViewNum(ViewInt8))), 2),
      #("setUint8", DataViewN(DataViewSet(ViewNum(ViewUint8))), 2),
      #("setInt16", DataViewN(DataViewSet(ViewNum(ViewInt16))), 2),
      #("setUint16", DataViewN(DataViewSet(ViewNum(ViewUint16))), 2),
      #("setInt32", DataViewN(DataViewSet(ViewNum(ViewInt32))), 2),
      #("setUint32", DataViewN(DataViewSet(ViewNum(ViewUint32))), 2),
      #("setFloat16", DataViewN(DataViewSet(ViewNum(ViewFloat16))), 2),
      #("setFloat32", DataViewN(DataViewSet(ViewNum(ViewFloat32))), 2),
      #("setFloat64", DataViewN(DataViewSet(ViewNum(ViewFloat64))), 2),
      #("setBigInt64", DataViewN(DataViewSet(ViewBig(ViewBigInt64))), 2),
      #("setBigUint64", DataViewN(DataViewSet(ViewBig(ViewBigUint64))), 2),
    ])
  let proto_props = list.append(getters, methods)
  let #(bt, st) =
    common.init_type(
      st,
      object_proto,
      function_proto,
      proto_props,
      fn(_) { DataViewN(DataViewConstructor) },
      "DataView",
      1,
      [],
    )
  let st = common.add_string_tag(st, bt.prototype, "DataView")
  #(bt, st)
}

pub fn dispatch(
  st: Agent,
  native: DataViewNative,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  case native {
    DataViewConstructor ->
      rt_val.throw_type_error(st, "Constructor DataView requires 'new'")
    DataViewGetBuffer -> get_buffer(st, this)
    DataViewGetByteLength -> get_byte_length(st, this)
    DataViewGetByteOffset -> get_byte_offset(st, this)
    DataViewGet(element) -> get_view_value(st, this, args, element)
    DataViewSet(element) -> set_view_value(st, this, args, element)
  }
}

pub fn dispatch_construct(
  st: Agent,
  native: DataViewNative,
  args: List(JsVal),
  new_target: JsVal,
) -> #(Handle, Agent) {
  case native {
    DataViewConstructor -> construct(st, args, new_target)
    _ -> rt_val.throw_type_error(st, "not a constructor")
  }
}

// §25.3.2.1
fn construct(
  st: Agent,
  args: List(JsVal),
  new_target: JsVal,
) -> #(Handle, Agent) {
  use buf_h <- helpers.some_or(
    as_array_buffer(st, first_arg_or_undefined(args)),
    fn() {
      rt_val.throw_type_error(
        st,
        "First argument to DataView constructor must be an ArrayBuffer",
      )
    },
  )
  let #(offset, st) =
    rt_val.to_index(st, arg_at(args, 1), "Invalid DataView offset")
  let #(buf_len, resizable) = live_buffer_info(st, buf_h)
  use Nil <- helpers.guard(offset <= buf_len, fn() {
    rt_val.throw_range_error(
      st,
      "Start offset "
        <> int.to_string(offset)
        <> " is outside the bounds of the buffer",
    )
  })
  let len_arg = arg_at(args, 2)
  let #(view_len, st) = case classify(len_arg) {
    KUndef ->
      case resizable {
        False -> #(Some(buf_len - offset), st)
        True -> #(None, st)
      }
    _ -> {
      let #(view_len, st) =
        rt_val.to_index(st, len_arg, "Invalid DataView length")
      use Nil <- helpers.guard(offset + view_len <= buf_len, fn() {
        rt_val.throw_range_error(st, "Invalid DataView length")
      })
      #(Some(view_len), st)
    }
  }
  let #(proto, st) =
    rt_call.get_prototype_from_constructor(st, new_target, fn(r) {
      r.data_view.prototype
    })
  let #(buf_len, _) = live_buffer_info(st, buf_h)
  use Nil <- helpers.guard(
    case view_len {
      Some(l) -> offset + l <= buf_len
      None -> offset <= buf_len
    },
    fn() { rt_val.throw_range_error(st, "Invalid DataView length") },
  )
  realm_ops.alloc_object(
    st,
    DataViewObj(buffer: buf_h, byte_offset: offset, byte_length: view_len),
    proto,
  )
}

fn get_buffer(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  let view = require_data_view(st, this)
  #(mk_object(view.buffer), st)
}

// §25.3.4.2 get DataView.prototype.byteLength, which is +0 when out of bounds
fn get_byte_length(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  let view = require_data_view(st, this)
  #(mk_int(in_bounds_size(st, view) |> option.unwrap(0)), st)
}

// §25.3.4.3 get DataView.prototype.byteOffset, which is +0 when out of bounds
fn get_byte_offset(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  let view = require_data_view(st, this)
  let offset =
    in_bounds_size(st, view)
    |> option.map(fn(_size) { view.byte_offset })
    |> option.unwrap(0)
  #(mk_int(offset), st)
}

// §25.3.1.1 getviewvalue
fn get_view_value(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
  element: ViewElementType,
) -> #(JsVal, Agent) {
  let #(view, get_index, st) = view_and_index(st, this, args)
  let little = rt_val.to_boolean(arg_at(args, 1))
  let elem_size = element_size(element)
  let pos = checked_view_offset(st, view, get_index, elem_size)
  let assert Some(chunk) = buffer.read_region(st, view.buffer, pos, elem_size)
    as "data_view: checked_view_offset let a read run past the buffer"
  #(decode(element, little:, bytes: chunk, at: 0), st)
}

// §25.3.1.2 setviewvalue
fn set_view_value(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
  element: ViewElementType,
) -> #(JsVal, Agent) {
  let view0 = require_data_view(st, this)
  require_mutable_buffer(st, view0.buffer)
  let #(view, get_index, st) = view_and_index(st, this, args)
  let #(val, st) = case element {
    ViewBig(_) -> {
      let #(n, st) = rt_val.to_bigint(st, arg_at(args, 1))
      #(mk_bigint(n), st)
    }
    ViewNum(_) -> {
      let #(num, st) = rt_val.to_number(st, arg_at(args, 1))
      #(mk_number(num), st)
    }
  }
  let little = rt_val.to_boolean(arg_at(args, 2))
  let elem_size = element_size(element)
  let pos = checked_view_offset(st, view, get_index, elem_size)
  let chunk = encode(element, little:, val:)
  #(mk_undefined(), buffer.write_region(st, view.buffer, pos, chunk))
}

type ViewRecord {
  ViewRecord(buffer: Handle, byte_offset: Int, byte_length: Option(Int))
}

fn require_data_view(st: Agent, this: JsVal) -> ViewRecord {
  case helpers.brand_of(st, this, view_record_of) {
    Some(#(view, _h)) -> view
    None ->
      rt_val.throw_type_error(
        st,
        "Method called on incompatible receiver: expected a DataView",
      )
  }
}

fn view_record_of(kind: ObjKind) -> Option(ViewRecord) {
  case kind {
    DataViewObj(buffer:, byte_offset:, byte_length:) ->
      Some(ViewRecord(buffer:, byte_offset:, byte_length:))
    _ -> None
  }
}

fn require_mutable_buffer(st: Agent, buf: Handle) -> Nil {
  case buffer.is_immutable(st, buf) {
    True ->
      rt_val.throw_type_error(
        st,
        "Cannot modify a DataView backed by an immutable ArrayBuffer",
      )
    False -> Nil
  }
}

fn view_and_index(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(ViewRecord, Int, Agent) {
  let view = require_data_view(st, this)
  let #(get_index, st) =
    rt_val.to_index(st, first_arg_or_undefined(args), "Invalid DataView offset")
  #(view, get_index, st)
}

// the element's offset in the buffer, once it is known to lie in the view
fn checked_view_offset(
  st: Agent,
  view: ViewRecord,
  get_index: Int,
  elem_size: Int,
) -> Int {
  let size = view_size(st, view)
  use Nil <- helpers.guard(get_index + elem_size <= size, fn() {
    rt_val.throw_range_error(st, "Offset is outside the bounds of the DataView")
  })
  view.byte_offset + get_index
}

fn as_array_buffer(st: Agent, val: JsVal) -> Option(Handle) {
  case classify(val) {
    KHandle(h) ->
      case buffer.storage(st, h) {
        Some(_) -> Some(h)
        None -> None
      }
    _ -> None
  }
}

fn live_buffer_info(st: Agent, buf: Handle) -> #(Int, Bool) {
  case buffer.storage(st, buf) {
    Some(Detached(..)) ->
      rt_val.throw_type_error(
        st,
        "Cannot perform operation on a detached ArrayBuffer",
      )
    Some(storage) -> #(
      buffer.storage_byte_size(storage),
      option.is_some(buffer.storage_max_byte_length(storage)),
    )
    None -> rt_val.throw_type_error(st, "DataView buffer is not an ArrayBuffer")
  }
}

fn view_size(st: Agent, view: ViewRecord) -> Int {
  let #(buf_len, _resizable) = live_buffer_info(st, view.buffer)
  use <- option.lazy_unwrap(size_within(view, buf_len))
  rt_val.throw_type_error(st, "DataView is outside the bounds of its buffer")
}

// the view's size, or None when IsViewOutOfBounds (detached included)
fn in_bounds_size(st: Agent, view: ViewRecord) -> Option(Int) {
  case buffer.storage(st, view.buffer) {
    Some(Detached(..)) -> None
    Some(storage) -> size_within(view, buffer.storage_byte_size(storage))
    None -> rt_val.throw_type_error(st, "DataView buffer is not an ArrayBuffer")
  }
}

fn size_within(view: ViewRecord, buf_len: Int) -> Option(Int) {
  case view.byte_length {
    Some(len) if view.byte_offset + len <= buf_len -> Some(len)
    None if view.byte_offset <= buf_len -> Some(buf_len - view.byte_offset)
    _ -> None
  }
}

@external(erlang, "arc_rt_data_view_ffi", "size_of")
fn element_size(element: ViewElementType) -> Int

@external(erlang, "arc_rt_data_view_ffi", "decode")
fn decode(
  element: ViewElementType,
  little little: Bool,
  bytes bytes: BitArray,
  at at: Int,
) -> JsVal

/// `val` is a number, or a bigint for an element that is one
@external(erlang, "arc_rt_data_view_ffi", "encode")
fn encode(
  element: ViewElementType,
  little little: Bool,
  val val: JsVal,
) -> BitArray
