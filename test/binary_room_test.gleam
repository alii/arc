// how much a run may keep outside its process's heap before every collection is a full one

import arc/compiler/compile_task
import arc/rt/store
import gleam/string
import rt_helpers

@external(erlang, "rt_helpers_ffi", "least_binary_room")
fn least_binary_room() -> Int

@external(erlang, "rt_helpers_ffi", "collect")
fn collect() -> Nil

@external(erlang, "rt_helpers_ffi", "old_garbage")
fn old_garbage() -> Nil

@external(erlang, "rt_helpers_ffi", "in_another_process")
fn in_another_process(work: fn() -> a) -> a

pub fn a_run_that_keeps_a_long_text_has_room_for_it_test() {
  let before = least_binary_room()
  let text = string.repeat("0123456789abcdef", 65_536)
  let words = string.byte_size(text) / 8
  let inside = {
    use <- store.with_room(rt_helpers.agent())
    collect()
    store.room_for_binaries()
    #(least_binary_room(), string.byte_size(text))
  }
  assert inside.0 > 2 * words
  assert least_binary_room() == before
}

pub fn a_run_that_keeps_little_has_the_usual_room_test() {
  use <- store.with_room(rt_helpers.agent())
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
    use <- store.with_room(rt_helpers.agent())
    collect()
    store.room_for_binaries()
  }
  let later = {
    use <- store.with_room(rt_helpers.agent())
    least_binary_room()
  }
  assert later > 2 * string.byte_size(text) / 8
  {
    use <- store.with_room(rt_helpers.agent())
    store.room_for_binaries()
  }
  assert least_binary_room() == before
}

// a function's text keeps all of the text that it is a part of
pub fn a_compile_has_room_for_more_than_its_own_source_test() {
  let text = string.repeat("0123456789abcdef", 65_536)
  let inside = {
    use <- compile_task.run(300_000, lazy: True)
    #(least_binary_room(), string.byte_size(text))
  }
  assert inside.0 >= 2 * inside.1 / 8
}

pub fn a_run_gets_no_room_for_what_it_has_let_go_of_test() {
  let #(before, after) = {
    use <- in_another_process
    use <- store.with_room(rt_helpers.agent())
    let before = least_binary_room()
    old_garbage()
    store.room_for_binaries()
    #(before, least_binary_room())
  }
  assert after == before
}
