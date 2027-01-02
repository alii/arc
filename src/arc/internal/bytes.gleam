import gleam/option.{type Option}

// -1 outside of bytes
@external(erlang, "arc_bytes_ffi", "byte_at")
pub fn byte_at(bytes: BitArray, pos: Int) -> Int

@external(erlang, "arc_bytes_ffi", "ascii_at")
pub fn ascii_at(bytes: BitArray, pos: Int) -> Option(String)

/// the same text without what is around it in a longer one
@external(erlang, "arc_bytes_ffi", "unshared")
pub fn unshared(text: String) -> String

// bytes is a BitArray or a String; offsets are clamped char boundaries
@external(erlang, "arc_bytes_ffi", "unsafe_slice")
pub fn unsafe_slice(bytes: bytes, start: Int, len: Int) -> String

@external(erlang, "arc_bytes_ffi", "drop_start")
pub fn drop_start(bytes: bytes, start: Int) -> bytes

// may return a position past the end, which loops rely on
@external(erlang, "arc_bytes_ffi", "next_char_boundary")
pub fn next_char_boundary(bytes: bytes, pos: Int) -> Int
