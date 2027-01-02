//// What a process that owns an engine keeps while it waits for its next message

import arc/engine.{type Engine, Returned}
import arc/rt/gc as rt_gc
import arc/rt/types.{type JsVal, mk_int, mk_undefined}
import gleam/int

@external(erlang, "rt_helpers_ffi", "in_another_process")
fn in_another_process(work: fn() -> a) -> a

@external(erlang, "rt_helpers_ffi", "heap_words")
fn heap_words() -> Int

@external(erlang, "rt_helpers_ffi", "with_a_message_waiting")
fn with_a_message_waiting(work: fn() -> a) -> a

// what a run's garbage gets room for
const room = 46_422

const handler =
  "
  const users = new Map();
  function handle(id) {
    const user = JSON.parse('{\"id\":' + id % 20 + ',\"name\":\"n\"}');
    users.set(user.id, { ...user, at: users.size });
    return [...users.values()].map(u => u.name).join();
  }
  for (let i = 0; i < 500; i++) handle(i);
  handle;
"

fn start() -> #(JsVal, Engine(Nil)) {
  let assert Ok(#(Returned(handle), eng)) = engine.eval(engine.new(), handler)
  #(handle, eng)
}

fn calls(eng: Engine(Nil), handle: JsVal, times: Int) -> Engine(Nil) {
  use eng, i <- int.range(from: 0, to: times, with: eng)
  let assert #(Returned(_), eng) =
    engine.call(eng, handle, mk_undefined(), [mk_int(i)])
  eng
}

pub fn a_script_leaves_no_big_heap_behind_test() {
  let #(words, eng) = {
    use <- in_another_process
    let #(_, eng) = start()
    #(heap_words(), eng)
  }
  assert words < room / 2
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, "handle(1)")
  assert engine.inspect(eng, value)
    == "'n,n,n,n,n,n,n,n,n,n,n,n,n,n,n,n,n,n,n,n'"
}

pub fn a_few_calls_leave_no_big_heap_behind_test() {
  let words = {
    use <- in_another_process
    let #(handle, eng) = start()
    let eng = calls(eng, handle, 3)
    let words = heap_words()
    // and the engine still works
    let _ = calls(eng, handle, 3)
    words
  }
  assert words < room
}

pub fn with_a_message_waiting_the_heap_stays_for_the_next_run_test() {
  let words = {
    use <- in_another_process
    use <- with_a_message_waiting
    let #(handle, eng) = start()
    let words = heap_words()
    let _ = calls(eng, handle, 1)
    words
  }
  assert words >= room
}

pub fn collecting_an_engine_shrinks_its_process_test() {
  let words = {
    use <- in_another_process
    use <- with_a_message_waiting
    let #(handle, eng) = start()
    let eng = engine.collect_garbage(calls(eng, handle, 100))
    let words = heap_words()
    let _ = calls(eng, handle, 1)
    words
  }
  assert words < room / 2
}

pub fn a_small_engine_waits_with_little_garbage_of_its_own_test() {
  let #(handle, eng) = start()
  let eng = calls(eng, handle, 50)
  assert rt_gc.stats(engine.agent(eng)).alloc_since_gc < 600
}
