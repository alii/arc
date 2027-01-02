//// What a Buffer is asked for most, each in one native call. They answer undefined
//// for arguments that take more care, and then the javascript in buffer.js, which is
//// node's, goes the long way and throws what has to be thrown

import arc/host.{type Context, type HostMethod, HostMethod}
import arc/host_bytes
import arc/rt/js_string
import arc/rt/types.{
  type JsVal, JInt, KNum, KStr, KUndef, classify, mk_bool, mk_int, mk_string,
  mk_undefined,
}
import gleam/bit_array
import gleam/bool
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}

type Reply(host) =
  #(Result(JsVal, JsVal), Context(host))

@external(erlang, "spark_buffer_ffi", "encode")
pub fn encode(text: BitArray, encoding: Encoding, max: Int) -> BitArray

@external(erlang, "spark_buffer_ffi", "decode")
pub fn decode(bytes: BitArray, encoding: Encoding) -> String

@external(erlang, "spark_buffer_ffi", "compare")
fn compare(a: BitArray, b: BitArray) -> Int

@external(erlang, "spark_buffer_ffi", "index_of")
fn index_of(
  hay: BitArray,
  needle: BitArray,
  offset: Int,
  forward: Bool,
  step: Int,
) -> Int

@external(erlang, "spark_buffer_ffi", "low_bytes")
fn low_bytes(numbers: List(JsVal)) -> Option(BitArray)

@external(erlang, "spark_buffer_ffi", "filling")
fn filling(pattern: BitArray, size: Int) -> Option(BitArray)

@external(erlang, "erlang", "byte_size")
fn byte_size(bytes: BitArray) -> Int

/// the names double as the atoms the erlang side matches on
pub type Encoding {
  Utf8
  Utf16le
  Latin1
  Ascii
  Base64
  Base64url
  Hex
}

/// the encoding with this name, as long as it is written the usual way
pub fn encoding_named(name: String) -> Option(Encoding) {
  case name {
    "utf8" | "utf-8" -> Some(Utf8)
    "utf16le" | "ucs2" -> Some(Utf16le)
    "latin1" | "binary" -> Some(Latin1)
    "ascii" -> Some(Ascii)
    "base64" -> Some(Base64)
    "base64url" -> Some(Base64url)
    "hex" -> Some(Hex)
    _ -> None
  }
}

/// more than this is left to the engine, which makes big memory in pieces
const most_zeros = 65_535

const no_limit = 9_007_199_254_740_991

/// `prototype` is the one that buffers have. The names say what they are in buffer.js
pub fn natives() -> List(HostMethod(host)) {
  [
    // (prototype, size) -> Buffer
    HostMethod("newZeroed", 2, fn(ctx, args, _this) {
      case args {
        [prototype, size] ->
          case classify(size) {
            KNum(JInt(size)) if size >= 0 && size <= most_zeros ->
              new(ctx, <<0:size({ size * 8 })>>, prototype)
            _ -> by_hand(ctx)
          }
        _ -> by_hand(ctx)
      }
    }),
    // (prototype, Uint8Array or array of numbers) -> Buffer with the same bytes
    HostMethod("newFrom", 2, fn(ctx, args, _this) {
      case args {
        [prototype, source] ->
          new_from(ctx, prototype, source) |> or_by_hand(ctx)
        _ -> by_hand(ctx)
      }
    }),
    // (prototype, buffer, start, end) -> Buffer over the same memory
    HostMethod("newPart", 4, fn(ctx, args, _this) {
      case args {
        [prototype, source, start, end] ->
          {
            use window <- option.then(host_bytes.uint8_window(ctx, source))
            let size = host_bytes.size(window)
            use start <- option.then(edge(start, 0, size))
            use end <- option.map(edge(end, size, size))
            let #(part, ctx) =
              host_bytes.uint8_part(ctx, window, start, end - start, prototype)
            #(Ok(part), ctx)
          }
          |> or_by_hand(ctx)
        _ -> by_hand(ctx)
      }
    }),
    // (prototype, array of Uint8Arrays, size or undefined) -> Buffer
    HostMethod("newJoined", 3, fn(ctx, args, _this) {
      case args {
        [prototype, list, size] ->
          {
            use items <- option.then(host_bytes.elements(ctx, list))
            use <- bool.guard(items == [], Some(new(ctx, <<>>, prototype)))
            use pieces <- option.then(all_bytes(ctx, items, []))
            let whole = bit_array.concat(pieces)
            use size <- option.then(number_or(size, byte_size(whole)))
            use whole <- option.map(fitted(whole, size))
            new(ctx, whole, prototype)
          }
          |> or_by_hand(ctx)
        _ -> by_hand(ctx)
      }
    }),
    // (source, target, targetStart, sourceStart, sourceEnd) -> how many were copied
    HostMethod("copyPart", 5, fn(ctx, args, _this) {
      case args {
        [source, target, target_start, source_start, source_end] ->
          {
            use source <- option.then(host_bytes.uint8_window(ctx, source))
            use target <- option.then(host_bytes.uint8_window(ctx, target))
            let size = host_bytes.size(source)
            use to <- option.then(number_or(target_start, 0))
            use from <- option.then(number_or(source_start, 0))
            use end <- option.then(number_or(source_end, size))
            use <- bool.guard(
              to < 0 || from < 0 || from > size || end < 0,
              None,
            )
            let count =
              int.min(end, size) - from |> int.min(host_bytes.size(target) - to)
            use <- bool.guard(count <= 0, Some(number(ctx, 0)))
            use bytes <- option.then(host_bytes.read(source, from, count))
            use ctx <- option.map(host_bytes.write(ctx, target, to, bytes))
            number(ctx, count)
          }
          |> or_by_hand(ctx)
        _ -> by_hand(ctx)
      }
    }),
    // (buffer, encoding, start, end) -> string
    HostMethod("textOf", 4, fn(ctx, args, _this) {
      case args {
        [source, encoding, start, end] ->
          {
            use window <- option.then(host_bytes.uint8_window(ctx, source))
            let size = host_bytes.size(window)
            use encoding <- option.then(encoding_or_utf8(encoding))
            use start <- option.then(number_or(start, 0))
            use end <- option.then(number_or(end, size))
            let start = int.clamp(start, 0, size)
            let count = int.max(0, int.min(end, size) - start)
            use bytes <- option.map(host_bytes.read(window, start, count))
            #(Ok(mk_string(decode(bytes, encoding))), ctx)
          }
          |> or_by_hand(ctx)
        _ -> by_hand(ctx)
      }
    }),
    // what the method write gets, after the buffer -> how many bytes were written
    HostMethod("writeText", 5, fn(ctx, args, _this) {
      case args {
        [target, text, offset, most, encoding] ->
          write_text(ctx, target, text, offset, most, encoding)
          |> or_by_hand(ctx)
        _ -> by_hand(ctx)
      }
    }),
    // what the method fill gets, after the buffer -> the buffer
    HostMethod("fillPart", 5, fn(ctx, args, _this) {
      case args {
        [target, value, offset, end, encoding] ->
          fill_part(ctx, target, value, offset, end, encoding)
          |> or_by_hand(ctx)
        _ -> by_hand(ctx)
      }
    }),
    // (a, b) -> -1, 0 or 1
    HostMethod("order", 2, fn(ctx, args, _this) {
      case args {
        [a, b] ->
          {
            use a <- option.then(uint8_bytes(ctx, a))
            use b <- option.map(uint8_bytes(ctx, b))
            number(ctx, compare(a, b))
          }
          |> or_by_hand(ctx)
        _ -> by_hand(ctx)
      }
    }),
    // (a, b) -> boolean
    HostMethod("same", 2, fn(ctx, args, _this) {
      case args {
        [a, b] ->
          {
            use a <- option.then(uint8_bytes(ctx, a))
            use b <- option.map(uint8_bytes(ctx, b))
            #(Ok(mk_bool(a == b)), ctx)
          }
          |> or_by_hand(ctx)
        _ -> by_hand(ctx)
      }
    }),
    // (buffer, text or byte or Uint8Array, offset, forward) -> index or -1
    HostMethod("find", 4, fn(ctx, args, _this) {
      case args {
        [source, wanted, offset, forward] ->
          {
            use hay <- option.then(uint8_bytes(ctx, source))
            use needle <- option.then(needle(ctx, wanted))
            let forward = classify(forward) == types.KBool(True)
            use offset <- option.map(
              number_or(offset, case forward {
                True -> 0
                False -> byte_size(hay)
              }),
            )
            number(ctx, index_of(hay, needle, offset, forward, 1))
          }
          |> or_by_hand(ctx)
        _ -> by_hand(ctx)
      }
    }),
  ]
}

fn by_hand(ctx: Context(host)) -> Reply(host) {
  #(Ok(mk_undefined()), ctx)
}

fn or_by_hand(reply: Option(Reply(host)), ctx: Context(host)) -> Reply(host) {
  use <- option.lazy_unwrap(reply)
  by_hand(ctx)
}

fn number(ctx: Context(host), n: Int) -> Reply(host) {
  #(Ok(mk_int(n)), ctx)
}

fn new(ctx: Context(host), bytes: BitArray, prototype: JsVal) -> Reply(host) {
  let #(buffer, ctx) = host_bytes.uint8_array(ctx, bytes, prototype)
  #(Ok(buffer), ctx)
}

fn new_from(
  ctx: Context(host),
  prototype: JsVal,
  source: JsVal,
) -> Option(Reply(host)) {
  let bytes = case host_bytes.uint8_window(ctx, source) {
    // one of a class of its own may have a valueOf of its own
    Some(window) ->
      case host_bytes.is_plain(window, prototype) {
        True -> host_bytes.read_all(window)
        False -> None
      }
    None -> host_bytes.elements(ctx, source) |> option.then(low_bytes)
  }
  use bytes <- option.map(bytes)
  new(ctx, bytes, prototype)
}

fn write_text(
  ctx: Context(host),
  target: JsVal,
  text: JsVal,
  offset: JsVal,
  most: JsVal,
  encoding: JsVal,
) -> Option(Reply(host)) {
  use window <- option.then(host_bytes.uint8_window(ctx, target))
  let size = host_bytes.size(window)
  // the encoding may come sooner, and without an offset there isn't one
  let #(offset, most, encoding) = case classify(offset), classify(most) {
    KUndef, _ -> #(offset, offset, offset)
    KStr(_), KUndef -> #(most, most, offset)
    _, KStr(_) -> #(offset, mk_undefined(), most)
    _, _ -> #(offset, most, encoding)
  }
  use encoding <- option.then(encoding_or_utf8(encoding))
  use offset <- option.then(number_or(offset, 0))
  use most <- option.then(number_or(most, size))
  use text <- option.then(text_bytes(text, encoding))
  case offset >= 0 && offset <= size && most >= 0 && most <= size {
    True -> {
      let bytes = encode(text, encoding, int.min(most, size - offset))
      use ctx <- option.map(host_bytes.write(ctx, window, offset, bytes))
      number(ctx, byte_size(bytes))
    }
    False -> None
  }
}

fn fill_part(
  ctx: Context(host),
  target: JsVal,
  value: JsVal,
  offset: JsVal,
  end: JsVal,
  encoding: JsVal,
) -> Option(Reply(host)) {
  use window <- option.then(host_bytes.uint8_window(ctx, target))
  let size = host_bytes.size(window)
  // without an offset node looks at neither of the others
  let #(offset, end, encoding) = case classify(value), classify(offset) {
    KStr(_), KStr(_) -> #(mk_undefined(), mk_undefined(), offset)
    _, KUndef -> #(offset, offset, offset)
    KStr(_), _ ->
      case classify(end) {
        KStr(_) -> #(offset, mk_undefined(), end)
        _ -> #(offset, end, encoding)
      }
    _, _ -> #(offset, end, mk_undefined())
  }
  use pattern <- option.then(case classify(value) {
    KStr(_) -> {
      use encoding <- option.then(encoding_or_utf8(encoding))
      use text <- option.map(text_bytes(value, encoding))
      case text {
        <<>> -> <<0>>
        _ -> encode(text, encoding, no_limit)
      }
    }
    KNum(JInt(n)) -> Some(<<n>>)
    _ -> uint8_bytes(ctx, value)
  })
  use offset <- option.then(number_or(offset, 0))
  use end <- option.then(number_or(end, size))
  case offset >= 0 && end >= 0 && end <= size && end - offset <= most_zeros {
    True -> {
      use bytes <- option.then(filling(pattern, int.max(0, end - offset)))
      use ctx <- option.map(host_bytes.write(ctx, window, offset, bytes))
      #(Ok(target), ctx)
    }
    False -> None
  }
}

fn encoding_or_utf8(val: JsVal) -> Option(Encoding) {
  case classify(val) {
    KUndef -> Some(Utf8)
    KStr(name) -> encoding_named(name)
    _ -> None
  }
}

/// a string as `encode` takes it. Half a surrogate pair is U+FFFD in utf-8 and stays
/// what it is for the encodings of utf-16 units
pub fn text_bytes(val: JsVal, encoding: Encoding) -> Option(BitArray) {
  case encoding, classify(val) {
    Utf16le, KStr(_) | Latin1, KStr(_) | Ascii, KStr(_) ->
      Some(bit_array.from_string(js_string.wtf8(val)))
    _, KStr(text) -> Some(bit_array.from_string(text))
    _, _ -> None
  }
}

fn uint8_bytes(ctx: Context(host), val: JsVal) -> Option(BitArray) {
  host_bytes.uint8_window(ctx, val) |> option.then(host_bytes.read_all)
}

fn all_bytes(
  ctx: Context(host),
  items: List(JsVal),
  acc: List(BitArray),
) -> Option(List(BitArray)) {
  case items {
    [] -> Some(list.reverse(acc))
    [item, ..rest] -> {
      use bytes <- option.then(uint8_bytes(ctx, item))
      all_bytes(ctx, rest, [bytes, ..acc])
    }
  }
}

// cut, or with zeros behind it
fn fitted(bytes: BitArray, size: Int) -> Option(BitArray) {
  let missing = size - byte_size(bytes)
  case missing {
    0 -> Some(bytes)
    _ if size < 0 || missing > most_zeros -> None
    _ if missing > 0 ->
      Some(bit_array.append(bytes, <<0:size({ missing * 8 })>>))
    _ -> bit_array.slice(bytes, 0, size) |> option.from_result
  }
}

fn needle(ctx: Context(host), wanted: JsVal) -> Option(BitArray) {
  case classify(wanted) {
    KStr(text) -> Some(bit_array.from_string(text))
    KNum(JInt(n)) -> Some(<<n>>)
    KNum(_) -> None
    _ -> uint8_bytes(ctx, wanted)
  }
}

fn number_or(val: JsVal, default: Int) -> Option(Int) {
  case classify(val) {
    KNum(JInt(n)) -> Some(n)
    KUndef -> Some(default)
    _ -> None
  }
}

// where a slice starts or ends. Below zero counts from the back
fn edge(val: JsVal, default: Int, size: Int) -> Option(Int) {
  use at <- option.map(number_or(val, default))
  case at < 0 {
    True -> int.max(0, at + size)
    False -> int.min(at, size)
  }
}
