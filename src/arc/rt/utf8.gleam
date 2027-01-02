// what gleam/string does by grapheme, by byte offset or codepoint instead. Strings as
// javascript has them, with their lengths and indexes, are in js_string

import gleam/option.{type Option}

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

// The ones that start in the next part of a text that has any, with their sizes and the
// last first, and where the part after it begins. A long text can have millions
@external(erlang, "arc_rt_utf8_ffi", "some_matches")
pub fn some_matches(
  s: String,
  search: String,
  from: Int,
) -> #(List(#(Int, Int)), Option(Int))

// the first `limit` pieces. The separator is not empty
@external(erlang, "arc_rt_utf8_ffi", "split")
pub fn split(s: String, separator: String, limit: Int) -> List(String)

// both count bytes, and the slice starts and ends between characters
@external(erlang, "binary", "part")
pub fn byte_slice(s: String, start: Int, size: Int) -> String

@external(erlang, "arc_rt_utf8_ffi", "repeat")
pub fn repeat(s: String, n: Int) -> String

@external(erlang, "arc_rt_utf8_ffi", "has_byte")
pub fn has_byte(s: String, byte: Int) -> Bool

// whether the needle begins at a byte offset or after it
@external(erlang, "arc_rt_utf8_ffi", "contains")
pub fn contains(haystack: String, needle: String, from: Int) -> Bool

// whether the needle begins at a byte offset, which may be negative
@external(erlang, "arc_rt_utf8_ffi", "is_at")
pub fn is_at(haystack: String, needle: String, at: Int) -> Bool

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
