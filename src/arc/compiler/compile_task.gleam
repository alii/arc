import gleam/string

/// A source from this many bytes up is most often a bundle or a library, of
/// which a program runs a small part. Its functions are best left for their
/// first calls. Of a smaller one a program tends to run most functions, and then
/// reading their text twice costs more than it saves
const lazy_from_bytes = 65_536

/// whether the functions of a source should wait for their first calls, when
/// nobody said
pub fn is_lazy(source: String) -> Bool {
  string.byte_size(source) >= lazy_from_bytes
}

/// runs the compilation of that many bytes of text, in a process of its own when
/// they are many. Its heap starts out with room for what the compiler makes of
/// them, which is little when functions are left for later
pub fn run(source_bytes: Int, lazy lazy: Bool, task task: fn() -> a) -> a {
  let words_per_byte = case lazy {
    True -> 0.25
    False -> 16.0
  }
  run_with_room(source_bytes, words_per_byte, task)
}

@external(erlang, "arc_compile_task_ffi", "run")
fn run_with_room(source_bytes: Int, words_per_byte: Float, task: fn() -> a) -> a
