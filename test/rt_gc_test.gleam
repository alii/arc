import arc/engine
import arc/rt/arena
import arc/rt/gc as rt_gc
import arc/rt/lang as rt_lang
import arc/rt/obj as rt_obj
import arc/rt/types.{
  type Agent, type Job, type JobQueue, type JsVal, KHandle, ResolveThenableJob,
  classify, job_queue_aged, job_queue_fresh, job_queue_new, job_queue_pop,
  job_queue_push, job_queue_to_list, mk_bigint, mk_int, mk_undefined,
}
import gleam/dynamic.{type Dynamic}
import gleam/int
import gleam/list
import gleam/option.{None, Some}
import rt_helpers

pub fn closure_capture_keeps_object_alive_test() {
  let st = rt_helpers.agent()
  let #(captured, st) = rt_obj.new_object_literal(st)
  let assert KHandle(captured_h) = classify(captured)
  let #(f, st) = rt_helpers.func(st, fn(st, _) { #(captured, st) })
  let st = rt_lang.global_set(st, <<"keep">>, f)
  let st = rt_gc.collect(st, [])
  assert rt_gc.is_live(st, captured_h)
  let st = rt_lang.global_set(st, <<"keep">>, mk_undefined())
  let st = rt_gc.collect(st, [])
  assert !rt_gc.is_live(st, captured_h)
}

fn objects(st: Agent, count: Int) -> #(List(JsVal), Agent) {
  use #(made, st), _ <- int.range(from: 0, to: count, with: #([], st))
  let #(obj, st) = rt_obj.new_object_literal(st)
  #([obj, ..made], st)
}

pub fn pins_made_after_keeping_put_off_the_next_collection_test() {
  let #(kept, st) = objects(rt_helpers.agent(), 20_000)
  let #(kept, st) = rt_obj.new_array(st, kept)
  let st = rt_lang.global_set(st, <<"kept">>, kept) |> rt_gc.keep_all
  let #(pinned, st) = objects(st, 10_000)
  let #(_, st) = rt_gc.hold_roots(st, pinned)
  let st = rt_gc.set_threshold(st, 64) |> rt_gc.collect_some([])
  assert st.gc_at - st.next_id > 1000
}

pub fn a_bigint_that_looks_like_an_id_is_no_cell_test() {
  let st = rt_helpers.agent()
  let big = mk_bigint(arena.first_id + 0x1000000000)
  let #(holder, st) = rt_obj.new_array(st, [big])
  let st = rt_lang.global_set(st, <<"holder">>, holder)
  let collected = rt_gc.collect(st, [])
  assert collected.next_id <= st.next_id
  let assert KHandle(h) = classify(holder)
  assert rt_gc.is_live(collected, h)
}

pub fn held_values_outlive_minor_and_full_collections_until_released_test() {
  let st = rt_gc.collect(rt_helpers.agent(), [])
  let #(held, st) = rt_obj.new_object_literal(st)
  let #(dropped, st) = rt_obj.new_object_literal(st)
  let assert KHandle(held_h) = classify(held)
  let assert KHandle(dropped_h) = classify(dropped)
  let #(ids, st) = rt_gc.hold_roots(st, [held])
  let #(early, st) = rt_gc.hold_roots(st, [dropped])
  let st = rt_gc.release_roots(st, early) |> rt_gc.collect_some([])
  assert rt_gc.is_live(st, held_h)
  assert !rt_gc.is_live(st, dropped_h)
  let st = rt_gc.collect_some(st, []) |> rt_gc.collect([])
  assert rt_gc.is_live(st, held_h)
  let st = rt_gc.release_roots(st, ids) |> rt_gc.collect([])
  assert !rt_gc.is_live(st, held_h)
}

pub fn an_old_value_that_is_held_outlives_its_last_user_test() {
  let #(v, st) = rt_obj.new_object_literal(rt_helpers.agent())
  let assert KHandle(h) = classify(v)
  let st = rt_gc.collect(st, [h])
  let #(_, st) = rt_gc.hold_roots(st, [v])
  let st = rt_gc.collect_some(st, []) |> rt_gc.collect([])
  assert rt_gc.is_live(st, h)
}

fn job(n: Int) -> Job {
  let v = mk_int(n)
  ResolveThenableJob(v, v, v, v, v)
}

fn push_all(queue: JobQueue, ns: List(Int)) -> JobQueue {
  list.fold(ns, queue, fn(queue, n) { job_queue_push(queue, job(n)) })
}

pub fn jobs_come_out_in_the_order_they_went_in_test() {
  let queue = push_all(job_queue_new(), [1, 2])
  let assert Some(#(first, queue)) = job_queue_pop(queue)
  let queue = push_all(job_queue_aged(queue), [3])
  assert first == job(1)
  assert job_queue_to_list(queue) == [job(2), job(3)]
  let assert Some(#(_, queue)) = job_queue_pop(queue)
  let assert Some(#(last, queue)) = job_queue_pop(queue)
  assert last == job(3)
  assert job_queue_pop(queue) == None
}

pub fn only_jobs_queued_since_a_collection_are_fresh_test() {
  let queue = push_all(job_queue_new(), [1, 2]) |> job_queue_aged
  assert job_queue_fresh(queue) == []
  let queue = push_all(queue, [3, 4])
  assert job_queue_fresh(queue) == [job(4), job(3)]
}

pub fn fresh_jobs_stay_fresh_as_the_queue_drains_test() {
  let queue = push_all(job_queue_new(), [1]) |> job_queue_aged |> push_all([2])
  let assert Some(#(_, queue)) = job_queue_pop(queue)
  let fresh = job_queue_fresh(push_all(queue, [3]))
  assert list.contains(fresh, job(2))
  assert list.contains(fresh, job(3))
}

@external(erlang, "arc_rt_gc_ffi", "diff_refs")
fn diff_refs(
  before: Dynamic,
  after: Dynamic,
  acc: List(types.Handle),
) -> List(types.Handle)

@external(erlang, "rt_helpers_ffi", "improper_list")
fn improper_list(head: JsVal) -> Dynamic

// as a host object may hold
pub fn a_change_to_an_improper_list_is_traced_test() {
  let #(held, _st) = rt_obj.new_object_literal(rt_helpers.agent())
  let assert KHandle(handle) = classify(held)
  assert diff_refs(improper_list(mk_int(1)), improper_list(held), [])
    == [handle]
}

fn cells_left_by(body: String) -> Int {
  let source =
    "const long = 'y'.repeat(100_000), words = Array.from({ length: 100 }, () => 'w'.repeat(1000));
    const accents = 'é'.repeat(50_000), many = 'ab '.repeat(30_000).split(' ');
    const each = [[1, 'a']]; let last, grown = long + '.'; for (let i = 0; i < 300; i++) { "
    <> body
    <> " } 0"
  let assert Ok(#(engine.Returned(_), eng)) = engine.eval(engine.new(), source)
  rt_gc.alloc_since_gc(engine.agent(eng))
}

pub fn long_texts_bring_the_next_collection_nearer_test() {
  use body <- list.each([
    "last = { s: 'x'.repeat(100_000) };", "last = { s: words.join(',') };",
    "last = { s: JSON.stringify(words) };", "last = { s: '<p>' + long };",
    "last = { s: `<p>${i}${long}</p>` };",
    "const s = '<p>' + long; last = { s };",
    "last = { s: long.replace('y', 'z') };",
    "last = { s: 'é'.repeat(50_000).toUpperCase() };",
    "last = { s: long + '</p>' };", "last = { s: long + i };",
    "last = { s: long + long };", "last = { s: `${long}${i}</p>` };",
    "let s = long; s += i; last = { s };", "last = { s: accents + '!' };",
    "last = { s: 'y'.padEnd(100_000, 'x') };",
    "last = { s: 'y'.padStart(100_000) };", "last = { s: '<p>'.concat(long) };",
    "last = { s: many.join(',') };", "last = { s: encodeURIComponent(long) };",
    "last = { s: decodeURIComponent(long) };", "last = { s: escape(accents) };",
    "let s = ''; for (const w of words) s += w.slice(1); last = { s };",
  ])
  let left = cells_left_by(body)
  assert left < 100 as { body <> " left " <> int.to_string(left) }
}

pub fn a_piece_of_a_long_text_counts_as_nothing_new_test() {
  use body <- list.each([
    "last = { s: long.slice(1) };", "last = { s: long.substring(i) };",
    "last = { s: long.trim() };", "last = { s: String(long) };",
    "last = { s: '' }; grown += 'x';", "last = { s: '' }; grown += i;",
  ])
  let left = cells_left_by(body)
  assert left >= 300 as { body <> " left " <> int.to_string(left) }
}
