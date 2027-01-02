//// Strings as JavaScript has them. Lengths and indexes count UTF-16 code units, so
//// an emoji is two. Half of one by itself can't be in a Gleam `String`, which is
//// why there are two ways to the text of a string, `text` and `wtf8`.

import arc/internal/tree_array.{type TreeArray}
import arc/rt/types.{type JsVal}
import gleam/int
import gleam/option.{type Option}
import gleam/order.{type Order}

// these take the js value so tagged strings keep their index

@external(erlang, "arc_rt_js_string_ffi", "concat")
pub fn concat(a: JsVal, b: JsVal) -> JsVal

@external(erlang, "arc_rt_js_string_ffi", "length")
pub fn length(s: JsVal) -> Int

/// the text, with U+FFFD for half a surrogate pair by itself. Anything can take it
@external(erlang, "arc_rt_js_string_ffi", "text")
pub fn text(s: JsVal) -> String

/// the same with a private use codepoint for each half, so that texts which differ in
/// one differ here too
@external(erlang, "arc_rt_js_string_ffi", "distinct_text")
pub fn distinct_text(s: JsVal) -> String

/// the text with its halves, each as the 3 bytes that UTF-8 would have for it. Only
/// for making strings and property keys of, and for code that knows of them: what
/// expects UTF-8 crashes on one
@external(erlang, "arc_rt_js_string_ffi", "wtf8")
pub fn wtf8(s: JsVal) -> String

/// how many bytes `wtf8` has
@external(erlang, "arc_rt_js_string_ffi", "wtf8_size")
pub fn byte_size(s: JsVal) -> Int

/// whether there is no half by itself
@external(erlang, "arc_rt_js_string_ffi", "is_well_formed")
pub fn is_well_formed(s: JsVal) -> Bool

@external(erlang, "arc_rt_js_string_ffi", "is_str")
pub fn is_str(v: JsVal) -> Bool

@external(erlang, "erlang", "is_binary")
pub fn is_ascii(s: JsVal) -> Bool

/// the codepoint that begins at an index. That is a half where one is by itself, or
/// is the second of a codepoint
@external(erlang, "arc_rt_js_string_ffi", "codepoint_at")
pub fn codepoint_at(s: JsVal, idx: Int) -> Option(Int)

/// the code unit at an index
@external(erlang, "arc_rt_js_string_ffi", "unit_at")
pub fn unit_at(s: JsVal, idx: Int) -> Option(Int)

/// the string of that unit
@external(erlang, "arc_rt_js_string_ffi", "char_at")
pub fn char_at(s: JsVal, idx: Int) -> Option(JsVal)

@external(erlang, "arc_rt_js_string_ffi", "substring")
pub fn substring(s: JsVal, start: Int, len: Int) -> JsVal

// a needle is text as `wtf8` gives it

/// the index of the first `needle` at `from` or after it, or -1
@external(erlang, "arc_rt_js_string_ffi", "index_of")
pub fn index_of(hay: JsVal, needle: String, from: Int) -> Int

/// the index of the last one at `from` or before it, or -1
@external(erlang, "arc_rt_js_string_ffi", "last_index_of")
pub fn last_index_of(hay: JsVal, needle: String, from: Int) -> Int

/// whether `needle` begins at an index or after it
@external(erlang, "arc_rt_js_string_ffi", "includes")
pub fn includes(hay: JsVal, needle: String, from: Int) -> Bool

/// whether `needle` begins at an index
@external(erlang, "arc_rt_js_string_ffi", "starts_with")
pub fn starts_with(hay: JsVal, needle: String, at: Int) -> Bool

/// whether `needle` ends at an index
@external(erlang, "arc_rt_js_string_ffi", "ends_with")
pub fn ends_with(hay: JsVal, needle: String, end: Int) -> Bool

/// whether some `needle` can begin or end halfway a codepoint of `hay`, where
/// looking for its bytes misses it
@external(erlang, "arc_rt_js_string_ffi", "can_split")
pub fn can_split(hay: JsVal, needle: String) -> Bool

/// the byte offset and size of every `needle`, or of the first alone
@external(erlang, "arc_rt_js_string_ffi", "matches")
pub fn matches(hay: JsVal, needle: String, all all: Bool) -> List(#(Int, Int))

@external(erlang, "arc_rt_js_string_ffi", "trim")
pub fn trim(s: JsVal) -> JsVal

@external(erlang, "arc_rt_js_string_ffi", "trim_start")
pub fn trim_start(s: JsVal) -> JsVal

@external(erlang, "arc_rt_js_string_ffi", "trim_end")
pub fn trim_end(s: JsVal) -> JsVal

/// the string of a codepoint, which can be a half
@external(erlang, "arc_rt_js_string_ffi", "char")
pub fn from_codepoint(codepoint: Int) -> JsVal

/// the string of some codepoints, which can be halves
@external(erlang, "arc_rt_js_string_ffi", "from_codepoints")
pub fn from_codepoints(codepoints: List(Int)) -> JsVal

/// the codepoint at a byte offset of a `wtf8` text as a string, and the offset after
/// it
@external(erlang, "arc_rt_js_string_ffi", "char_at_offset")
pub fn char_at_offset(text: String, byte_offset: Int) -> Option(#(JsVal, Int))

/// every codepoint as a string of its own
@external(erlang, "arc_rt_js_string_ffi", "chars")
pub fn chars(s: JsVal) -> List(JsVal)

/// every code unit as a string of its own
@external(erlang, "arc_rt_js_string_ffi", "units")
pub fn units(s: JsVal) -> List(JsVal)

/// the string of some numbers taken as utf-16 code units
@external(erlang, "arc_rt_js_string_ffi", "from_char_codes")
pub fn from_char_codes(codes: List(Int)) -> JsVal

/// the pieces between occurrences of a text, up to the limit. Between the code units
/// if it is empty
@external(erlang, "arc_rt_js_string_ffi", "split")
pub fn split(s: JsVal, separator: String, limit: Int) -> TreeArray(JsVal)

/// `form` is one of NFC, NFD, NFKC and NFKD
@external(erlang, "arc_rt_js_string_ffi", "normalize")
pub fn normalize(s: JsVal, form: String) -> JsVal

/// by code point, except that canonically equal strings are equal. -1, 0 or 1
@external(erlang, "arc_rt_js_string_ffi", "compare")
pub fn compare(a: JsVal, b: JsVal) -> Int

/// by code unit, as `<` has it. -1, 0 or 1
@external(erlang, "arc_rt_js_string_ffi", "order")
pub fn order(a: JsVal, b: JsVal) -> Int

/// the same for texts as `wtf8` gives them
pub fn compare_texts(a: String, b: String) -> Order {
  int.compare(order_of_texts(a, b), 0)
}

@external(erlang, "arc_rt_wtf8_ffi", "order")
fn order_of_texts(a: String, b: String) -> Int

// a byte offset is one into `wtf8`. Halfway a codepoint of 4 bytes is its second unit

/// the index of the unit at a byte offset
@external(erlang, "arc_rt_js_string_ffi", "index_at")
pub fn index_at(s: JsVal, byte_offset: Int) -> Int

/// where the unit at an index is, `length` being the end
@external(erlang, "arc_rt_js_string_ffi", "byte_offset")
pub fn byte_offset(s: JsVal, idx: Int) -> Int

/// a substring by byte offset
@external(erlang, "arc_rt_js_string_ffi", "byte_slice")
pub fn byte_slice(s: JsVal, byte_offset: Int, size: Int) -> JsVal

/// the string of a text that only has characters of a and b, so that ascii need not
/// be checked
@external(erlang, "arc_rt_js_string_ffi", "from_text_of")
pub fn from_text_of(text: String, a: JsVal, b: JsVal) -> JsVal
