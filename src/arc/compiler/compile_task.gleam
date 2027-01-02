/// a few lines have little that repeats, and are mostly run the once. What a
/// program makes from more bytes than this is most often a module or a library,
/// and it runs a small part of that, so the functions in it wait for their
/// first calls
pub const few_bytes = 4096

/// the same for a file, which is a module or a part of a library even when it
/// is small
pub const few_bytes_of_file = 1024

/// runs the compilation of that many bytes of text, or of packed syntax, in a
/// process of its own when they are many. Its heap starts out with room for
/// what the compiler makes of them, which is little when functions are left for
/// later
pub fn run(source_bytes: Int, lazy lazy: Bool, task task: fn() -> a) -> a {
  let words_per_byte = case lazy {
    True -> 0.0625
    False -> 16.0
  }
  run_with_room(source_bytes, words_per_byte, task)
}

@external(erlang, "arc_compile_task_ffi", "run")
fn run_with_room(source_bytes: Int, words_per_byte: Float, task: fn() -> a) -> a

/// gives back most of what a full collection of the process left it with. To be
/// called often, which costs little
@external(erlang, "arc_compile_task_ffi", "after_full_collection")
pub fn after_full_collection() -> Nil

/// the same for where a large part of what there is has just become garbage
@external(erlang, "arc_compile_task_ffi", "between_steps")
pub fn between_steps() -> Nil
