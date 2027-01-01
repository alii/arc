import arc/rt/utf8
import gleam/bool
import gleam/result
import gleam/string

// cap for methods that materialise o(length) data
pub const max_iteration = 10_000_000

// past this index an array with a gap before it goes sparse
pub const max_dense_index = 10_000_000

// arraybuffer byte length cap, 2^31 - 1
pub const max_buffer_byte_length = 2_147_483_647

pub const max_safe_integer = 9_007_199_254_740_991

// 256mb
pub const max_string_bytes = 268_435_456

pub const max_call_depth = 10_000

// an object growing past this many slots is being used as a table
pub const max_shape_slots = 64

// a shape is there for good. This many are enough to stop giving them to names
// that come from data, which could go on for ever
pub const shapes_to_spare = 4096

// taking names away in every order makes many more shapes than adding them does
pub const shapes_for_deletes = 1024

// and nor do names, which a program mostly spells out but can make up as well
pub const max_shapes = 16_384

// after this many keys have followed one shape the next are taken for data, such as
// ids, and the objects that get them do without a shape
pub const max_keys_after_shape = 512

// how many names that data gave to objects are remembered, to see which come again.
// Of those, no more than this many can come after one shape
pub const max_names_met = 256

// bounds proto walks against trap loops
pub const max_prototype_depth = 1000

pub fn repeat(s: String, count: Int) -> Result(String, Nil) {
  case string.byte_size(s) * count > max_string_bytes {
    True -> Error(Nil)
    False -> Ok(utf8.repeat(s, count))
  }
}

pub fn pad_start(s: String, to: Int, with: String) -> Result(String, Nil) {
  use fill <- result.map(pad_filler(s, to, with))
  fill <> s
}

pub fn pad_end(s: String, to: Int, with: String) -> Result(String, Nil) {
  use fill <- result.map(pad_filler(s, to, with))
  s <> fill
}

fn pad_filler(s: String, to: Int, with: String) -> Result(String, Nil) {
  let needed = to - utf8.length(s)
  use <- bool.guard(needed <= 0 || with == "", Ok(""))
  let with_len = utf8.length(with)
  let copies = needed / with_len
  let tail = utf8.slice(with, 0, needed % with_len)
  let bytes =
    string.byte_size(s)
    + copies
    * string.byte_size(with)
    + string.byte_size(tail)
  case bytes > max_string_bytes {
    True -> Error(Nil)
    False -> Ok(utf8.repeat(with, copies) <> tail)
  }
}

pub fn join(parts: List(String), sep: String) -> Result(String, Nil) {
  let sep_size = string.byte_size(sep)
  case estimate_join(parts, sep_size, 0) > max_string_bytes {
    True -> Error(Nil)
    False -> Ok(string.join(parts, sep))
  }
}

fn estimate_join(parts: List(String), sep_size: Int, acc: Int) -> Int {
  case parts {
    [] -> acc
    [p] -> acc + string.byte_size(p)
    [p, ..rest] ->
      estimate_join(rest, sep_size, acc + string.byte_size(p) + sep_size)
  }
}
