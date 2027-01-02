// codepoint ops on gleam text, never gleam/string graphemes

// TODO(Deviation): indexes by codepoint, js wants utf-16 code units

import gleam/option.{type Option}

@external(erlang, "arc_rt_utf8_ffi", "char_at")
pub fn char_at(s: String, idx: Int) -> Option(String)

@external(erlang, "arc_rt_utf8_ffi", "length")
pub fn length(s: String) -> Int

@external(erlang, "arc_rt_utf8_ffi", "slice")
pub fn slice(s: String, start: Int, len: Int) -> String

@external(erlang, "arc_rt_utf8_ffi", "explode")
pub fn explode(s: String) -> List(String)

@external(erlang, "arc_rt_utf8_ffi", "replace_literal")
pub fn replace_literal(
  s: String,
  search: String,
  replacement: String,
  all all: Bool,
) -> String

// byte offsets of every occurrence, or of the first alone
@external(erlang, "arc_rt_utf8_ffi", "matches")
pub fn matches(s: String, search: String, all all: Bool) -> List(Int)

// the first `limit` pieces. The separator is not empty
@external(erlang, "arc_rt_utf8_ffi", "split")
pub fn split(s: String, separator: String, limit: Int) -> List(String)

// gleam/string has these too, but its graphemes load 1.2 MB of unicode tables

// every piece. The separator is not empty
@external(erlang, "arc_rt_utf8_ffi", "pieces")
pub fn pieces(s: String, separator: String) -> List(String)

// what is before the first separator and what is after it
@external(erlang, "arc_rt_utf8_ffi", "split_once")
pub fn split_once(s: String, separator: String) -> Option(#(String, String))

@external(erlang, "arc_rt_utf8_ffi", "pop")
pub fn pop(s: String) -> Option(#(String, String))

// both count bytes, and the slice starts and ends between characters
@external(erlang, "binary", "part")
pub fn byte_slice(s: String, start: Int, size: Int) -> String

@external(erlang, "arc_rt_utf8_ffi", "repeat")
pub fn repeat(s: String, n: Int) -> String

@external(erlang, "arc_rt_utf8_ffi", "char_at_offset")
pub fn char_at_offset(s: String, off: Int) -> Option(#(String, Int))

@external(erlang, "arc_rt_utf8_ffi", "index_of")
pub fn index_of(haystack: String, needle: String, from: Int) -> Option(Int)

@external(erlang, "arc_rt_utf8_ffi", "has_byte")
pub fn has_byte(s: String, byte: Int) -> Bool

// whether the needle begins at a byte offset or after it
@external(erlang, "arc_rt_utf8_ffi", "contains")
pub fn contains(haystack: String, needle: String, from: Int) -> Bool

// whether the needle begins at a byte offset, which may be negative
@external(erlang, "arc_rt_utf8_ffi", "is_at")
pub fn is_at(haystack: String, needle: String, at: Int) -> Bool

@external(erlang, "arc_rt_utf8_ffi", "replacement_codepoint")
pub fn replacement_codepoint() -> UtfCodepoint

@external(erlang, "arc_rt_utf8_ffi", "ascii_upper")
pub fn ascii_upper(s: String) -> Option(String)

@external(erlang, "arc_rt_utf8_ffi", "ascii_lower")
pub fn ascii_lower(s: String) -> Option(String)

@external(erlang, "arc_rt_utf8_ffi", "uppercase")
pub fn uppercase(s: String) -> String

@external(erlang, "arc_rt_utf8_ffi", "lowercase")
pub fn lowercase(s: String) -> String

// js whitespace and line terminators, not just ascii
@external(erlang, "arc_rt_utf8_ffi", "trim_js_ws")
pub fn trim_js_ws(s: String) -> String

@external(erlang, "arc_rt_utf8_ffi", "trim_leading_js_ws")
pub fn trim_leading_js_ws(s: String) -> String

@external(erlang, "arc_rt_utf8_ffi", "trim_trailing_js_ws")
pub fn trim_trailing_js_ws(s: String) -> String
