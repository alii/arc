// how much a run may keep outside its process's heap before every collection is a full one

import arc/compiler/compile_task
import arc/rt/store
import gleam/string

@external(erlang, "rt_helpers_ffi", "least_binary_room")
fn least_binary_room() -> Int

@external(erlang, "rt_helpers_ffi", "collect")
fn collect() -> Nil

pub fn a_run_that_keeps_a_long_text_has_room_for_it_test() {
  let before = least_binary_room()
  let text = string.repeat("0123456789abcdef", 65_536)
  let words = string.byte_size(text) / 8
  let inside = {
    use <- store.with_room
    collect()
    store.room_for_binaries()
    #(least_binary_room(), string.byte_size(text))
  }
  assert inside.0 > 2 * words
  assert least_binary_room() == before
}

pub fn a_run_that_keeps_little_has_the_usual_room_test() {
  use <- store.with_room
  collect()
  let before = least_binary_room()
  store.room_for_binaries()
  assert least_binary_room() == before
}

// only the first run goes through the messages that wait for its process
pub fn later_runs_have_the_room_the_last_collection_found_test() {
  let before = least_binary_room()
  let text = string.repeat("0123456789abcdef", 65_536)
  {
    use <- store.with_room
    collect()
    store.room_for_binaries()
  }
  let later = {
    use <- store.with_room
    least_binary_room()
  }
  assert later > 2 * string.byte_size(text) / 8
  {
    use <- store.with_room
    store.room_for_binaries()
  }
  assert least_binary_room() == before
}

pub fn a_big_compile_has_room_for_its_source_test() {
  let bytes = 1_048_576
  let inside = {
    use <- compile_task.run(bytes, lazy: True)
    least_binary_room()
  }
  assert inside >= 2 * bytes / 8
}
