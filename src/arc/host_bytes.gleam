//// for host functions that work on the memory of typed arrays, as node's Buffer does.
//// Nothing in here runs code of the program

import arc/host.{type Context, Context}
import arc/rt/buffer as rt_buffer
import arc/rt/builtins/realm_ops
import arc/rt/elements
import arc/rt/prop_map
import arc/rt/store as rt_store
import arc/rt/typed_array_bytes
import arc/rt/types.{
  type BufferStorage, type Handle, type JsVal, ArrayBufferObj, ArrayObj, Bytes,
  NumKind, SObject, TypedArrayObj, Uint8Kind, mk_object,
}
import arc/rt/val as rt_val
import gleam/int
import gleam/option.{type Option, None, Some}

/// the memory that a typed array covers right now
pub opaque type Window {
  Window(
    buffer: Handle,
    storage: BufferStorage,
    from: Int,
    size: Int,
    of_bytes: Bool,
    prototype: Option(Handle),
    has_own: Bool,
  )
}

/// none for anything but a typed array, and for one whose buffer is detached or has
/// got too short for it
pub fn window(ctx: Context(host), val: JsVal) -> Option(Window) {
  let st = ctx.agent
  use h <- option.then(rt_val.handle_of(val))
  case rt_store.cell_get(st, h) {
    SObject(
      kind: TypedArrayObj(buffer:, elem_kind:, byte_offset: from, length:),
      proto: prototype,
      props:,
      ..,
    ) -> {
      use storage <- option.then(rt_buffer.storage(st, buffer))
      let view =
        rt_buffer.storage_byte_size(storage)
        |> rt_buffer.view_bounds(elem_kind, from, length)
      case
        rt_buffer.storage_is_detached(storage)
        || !rt_buffer.view_in_bounds(view)
      {
        True -> None
        False -> {
          let size =
            rt_buffer.view_len(view) * typed_array_bytes.elem_size(elem_kind)
          let of_bytes = elem_kind == NumKind(Uint8Kind)
          let has_own = props != prop_map.new()
          Some(Window(
            buffer:,
            storage:,
            from:,
            size:,
            of_bytes:,
            prototype:,
            has_own:,
          ))
        }
      }
    }
    _ -> None
  }
}

/// the same for a Uint8Array alone, or an object of a class that extends it
pub fn uint8_window(ctx: Context(host), val: JsVal) -> Option(Window) {
  use window <- option.then(window(ctx, val))
  case window.of_bytes {
    True -> Some(window)
    False -> None
  }
}

pub fn size(window: Window) -> Int {
  window.size
}

/// whether it has names of its own, of which one can be `length`
pub fn has_own_names(window: Window) -> Bool {
  window.has_own
}

/// whether the typed array has this very prototype and no names of its own, so that
/// its methods are those that it inherits
pub fn is_plain(window: Window, prototype: JsVal) -> Bool {
  !window.has_own && window.prototype == rt_val.handle_of(prototype)
}

/// `size` bytes of it from `at` on, or none if it has fewer
pub fn read(window: Window, at: Int, size: Int) -> Option(BitArray) {
  case at >= 0 && at + size <= window.size {
    True ->
      rt_buffer.storage_read_region(window.storage, window.from + at, size)
    False -> None
  }
}

pub fn read_all(window: Window) -> Option(BitArray) {
  read(window, 0, window.size)
}

/// puts bytes there from `at` on. None if they don't all fit or the memory can't be
/// written. The window still has what was there before
pub fn write(
  ctx: Context(host),
  window: Window,
  at: Int,
  bytes: BitArray,
) -> Option(Context(host)) {
  let Window(buffer:, storage:, from:, size:, ..) = window
  case
    at >= 0
    && at + byte_size(bytes) <= size
    && !rt_buffer.storage_is_immutable(storage)
  {
    True -> {
      let st = rt_buffer.write_region(ctx.agent, buffer, from + at, bytes)
      Some(Context(..ctx, agent: st))
    }
    False -> None
  }
}

@external(erlang, "erlang", "byte_size")
fn byte_size(bytes: BitArray) -> Int

/// a new Uint8Array that holds these bytes, with the prototype that a class which
/// extends Uint8Array gives its objects
pub fn uint8_array(
  ctx: Context(host),
  bytes: BitArray,
  prototype: JsVal,
) -> #(JsVal, Context(host)) {
  let st = ctx.agent
  let storage = Bytes(bytes: rt_buffer.kept(bytes), max_byte_length: None)
  let #(buffer, st) =
    realm_ops.alloc_object(
      st,
      ArrayBufferObj(storage:),
      st.realm.array_buffer.prototype,
    )
  over(Context(..ctx, agent: st), buffer, 0, byte_size(bytes), prototype)
}

/// a Uint8Array over the part of the window from `at` on. Both have the same memory
pub fn uint8_part(
  ctx: Context(host),
  window: Window,
  at: Int,
  size: Int,
  prototype: JsVal,
) -> #(JsVal, Context(host)) {
  let at = int.clamp(at, 0, window.size)
  let size = int.clamp(size, 0, window.size - at)
  over(ctx, window.buffer, window.from + at, size, prototype)
}

fn over(
  ctx: Context(host),
  buffer: Handle,
  byte_offset: Int,
  size: Int,
  prototype: JsVal,
) -> #(JsVal, Context(host)) {
  let st = ctx.agent
  let kind =
    TypedArrayObj(
      buffer:,
      elem_kind: NumKind(Uint8Kind),
      byte_offset:,
      length: Some(size),
    )
  let assert Some(prototype) = rt_val.handle_of(prototype)
    as "host_bytes: a prototype is an object"
  let #(h, st) = realm_ops.alloc_object(st, kind, prototype)
  #(mk_object(h), Context(..ctx, agent: st))
}

/// what an array holds, or none if it has holes, getters or names of its own, or isn't
/// an array
pub fn elements(ctx: Context(host), val: JsVal) -> Option(List(JsVal)) {
  use h <- option.then(rt_val.handle_of(val))
  case rt_store.cell_get(ctx.agent, h) {
    SObject(kind: ArrayObj(length:), elements:, props:, ..) ->
      case props == prop_map.new() {
        True -> elements.dense_list(elements, length)
        False -> None
      }
    _ -> None
  }
}
