// how much a run may keep outside its process's heap before every collection is a full one

import arc/compiler/compile_task
import arc/rt/gc as rt_gc
import arc/rt/store
import arc/rt/utf8
import gleam/string
import rt_helpers

@external(erlang, "rt_helpers_ffi", "least_binary_room")
fn least_binary_room() -> Int

@external(erlang, "rt_helpers_ffi", "binary_room")
fn binary_room() -> Int

@external(erlang, "rt_helpers_ffi", "held_in_binaries")
fn held_in_binaries() -> Int

@external(erlang, "rt_helpers_ffi", "collect")
fn collect() -> Nil

@external(erlang, "rt_helpers_ffi", "collect_small")
fn collect_small() -> Nil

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
    assert !store.binaries_piled_up()
    #(binary_room(), string.byte_size(text))
  }
  assert inside.0 > 2 * words
  assert least_binary_room() == before
}

pub fn a_run_that_keeps_little_has_the_usual_room_test() {
  use <- store.with_room(rt_helpers.agent())
  collect()
  let before = least_binary_room()
  assert !store.binaries_piled_up()
  assert least_binary_room() == before
}

// only the first run goes through the messages that wait for its process
pub fn later_runs_have_the_room_the_last_collection_found_test() {
  let before = least_binary_room()
  let text = string.repeat("0123456789abcdef", 65_536)
  {
    use <- store.with_room(rt_helpers.agent())
    collect()
    assert !store.binaries_piled_up()
  }
  let later = {
    use <- store.with_room(rt_helpers.agent())
    least_binary_room()
  }
  assert later > 2 * string.byte_size(text) / 8
  {
    use <- store.with_room(rt_helpers.agent())
    assert !store.binaries_piled_up()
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
    assert !store.binaries_piled_up()
    #(before, least_binary_room())
  }
  assert after == before
}

pub fn much_that_was_let_go_of_is_freed_test() {
  use <- in_another_process
  use <- store.with_room(rt_helpers.agent())
  let usual = least_binary_room()
  let text = utf8.repeat("0123456789abcdef", 2_500_000)
  assert store.binaries_piled_up()
  assert string.byte_size(text) == 40_000_000
  store.collected()
  assert least_binary_room() == usual
  assert !store.binaries_piled_up()
}

pub fn much_that_is_kept_has_room_and_may_double_test() {
  use <- in_another_process
  use <- store.with_room(rt_helpers.agent())
  let text = utf8.repeat("0123456789abcdef", 2_500_000)
  assert store.binaries_piled_up()
  store.collected()
  assert least_binary_room() > 2 * { string.byte_size(text) / 8 }
  let more = utf8.repeat("0123456789abcdef", 2_000_000)
  assert !store.binaries_piled_up()
  let most = utf8.repeat("0123456789abcdef", 2_000_000)
  assert store.binaries_piled_up()
  assert string.byte_size(text <> more <> most) == 104_000_000
}

pub fn a_collection_a_program_asked_for_gives_memory_back_test() {
  use <- in_another_process
  use <- store.with_room(rt_helpers.agent())
  let st = rt_gc.collect_some(rt_helpers.agent(), [])
  drop_a_long_text()
  let st = rt_gc.collect_some(st, [])
  store.collected()
  assert held_in_binaries() >= 1_048_576
  // in a run twice, then between two
  let st = rt_gc.collect_in_run(rt_gc.collect_soon(st), [], st.next_id)
  store.collected()
  assert held_in_binaries() < 1_048_576
  drop_a_long_text()
  let st = rt_gc.collect_in_run(st, [], st.next_id)
  store.collected()
  assert held_in_binaries() >= 1_048_576
  let st = rt_gc.collect_in_run(rt_gc.collect_soon(st), [], st.next_id)
  store.collected()
  assert held_in_binaries() < 1_048_576
  drop_a_long_text()
  let _ = rt_gc.collect_some(st, [])
  store.collected()
  assert held_in_binaries() < 1_048_576
}

fn drop_a_long_text() -> Nil {
  let text = utf8.repeat("0123456789abcdef", 65_536)
  // it got old, so a small collection leaves it
  collect_small()
  collect_small()
  assert string.byte_size(text) == 1_048_576
}
