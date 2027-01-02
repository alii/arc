// TODO(Deviation): indexes by codepoint, js wants utf-16 code units

import arc/internal/tree_array.{type TreeArray}
import arc/rt/types.{type JsVal}
import gleam/option.{type Option}

// these take the js value so tagged strings keep their index

@external(erlang, "arc_rt_js_string_ffi", "concat")
pub fn concat(a: JsVal, b: JsVal) -> JsVal

@external(erlang, "arc_rt_js_string_ffi", "length")
pub fn length(s: JsVal) -> Int

@external(erlang, "arc_rt_js_string_ffi", "text")
pub fn text(s: JsVal) -> String

@external(erlang, "arc_rt_js_string_ffi", "is_str")
pub fn is_str(v: JsVal) -> Bool

@external(erlang, "erlang", "is_binary")
pub fn is_ascii(s: JsVal) -> Bool

@external(erlang, "arc_rt_js_string_ffi", "codepoint_at")
pub fn codepoint_at(s: JsVal, idx: Int) -> Option(Int)

@external(erlang, "arc_rt_js_string_ffi", "char_at")
pub fn char_at(s: JsVal, idx: Int) -> Option(JsVal)

@external(erlang, "arc_rt_js_string_ffi", "substring")
pub fn substring(s: JsVal, start: Int, len: Int) -> JsVal

/// the index of the first `needle` at `from` or after it, or -1
@external(erlang, "arc_rt_js_string_ffi", "index_of")
pub fn index_of(hay: JsVal, needle: String, from: Int) -> Int

/// the index of the last one at `from` or before it, or -1
@external(erlang, "arc_rt_js_string_ffi", "last_index_of")
pub fn last_index_of(hay: JsVal, needle: String, from: Int) -> Int

@external(erlang, "arc_rt_js_string_ffi", "trim")
pub fn trim(s: JsVal) -> JsVal

@external(erlang, "arc_rt_js_string_ffi", "trim_start")
pub fn trim_start(s: JsVal) -> JsVal

@external(erlang, "arc_rt_js_string_ffi", "trim_end")
pub fn trim_end(s: JsVal) -> JsVal

/// every character as a string of its own
@external(erlang, "arc_rt_js_string_ffi", "chars")
pub fn chars(s: JsVal) -> List(JsVal)

/// the string of some numbers taken as utf-16 code units
@external(erlang, "arc_rt_js_string_ffi", "from_char_codes")
pub fn from_char_codes(codes: List(Int)) -> JsVal

/// the pieces between occurrences of a text, up to the limit. Between the
/// characters if it is empty
@external(erlang, "arc_rt_js_string_ffi", "split")
pub fn split(s: JsVal, separator: String, limit: Int) -> TreeArray(JsVal)

/// `form` is one of NFC, NFD, NFKC and NFKD
@external(erlang, "arc_rt_js_string_ffi", "normalize")
pub fn normalize(s: JsVal, form: String) -> JsVal

/// by code point, except that canonically equal strings are equal. -1, 0 or 1
@external(erlang, "arc_rt_js_string_ffi", "compare")
pub fn compare(a: JsVal, b: JsVal) -> Int

/// the index of the character at a byte offset into the text
@external(erlang, "arc_rt_js_string_ffi", "index_at")
pub fn index_at(s: JsVal, byte_offset: Int) -> Int

/// where in the text the character at an index is, `length` being the end
@external(erlang, "arc_rt_js_string_ffi", "byte_offset")
pub fn byte_offset(s: JsVal, idx: Int) -> Int

/// a substring by where it is in the text, with both ends on a character's edge
@external(erlang, "arc_rt_js_string_ffi", "byte_slice")
pub fn byte_slice(s: JsVal, byte_offset: Int, size: Int) -> JsVal

// text that only has characters of a and b, so that ascii need not be checked
@external(erlang, "arc_rt_js_string_ffi", "from_text_of")
pub fn from_text_of(text: String, a: JsVal, b: JsVal) -> JsVal
