//// An object of many properties is one cell but holds as much as many small ones, so a
//// loop that drops such objects is to be collected sooner than after so many cells.

import arc/engine
import arc/rt/gc as rt_gc

const start =
  "
  var names = Array.from({ length: 1000 }, (_, i) => 'k' + i), pairs = names.map((k, i) => [k, i]);
  var big = Object.fromEntries(pairs), ids = Object.fromEntries(names.map((k, i) => [i * 7 + 3, i]));
  var text = JSON.stringify(big), idText = JSON.stringify(ids);
  var s;
"

// cells that are there after 400 rounds of `body`, more than before them
fn left_behind(body: String) -> Int {
  let assert Ok(#(_, eng)) = engine.eval(engine.new(), start)
  let eng = engine.collect_garbage(eng)
  let before = rt_gc.stats(engine.agent(eng)).live_count
  let assert Ok(#(engine.Returned(_), eng)) =
    engine.eval(
      eng,
      "for (let round = 0; round < 400; round++) { " <> body <> " }",
    )
  rt_gc.stats(engine.agent(eng)).live_count - before
}

fn assert_collected(body: String) -> Nil {
  let left = left_behind(body)
  assert left < 100 as body
}

pub fn objects_filled_one_by_one_test() {
  assert_collected("s = {}; for (const k of names) s[k] = 1;")
  assert_collected("s = {}; for (let i = 0; i < 1000; i++) s[i * 7 + 3] = i;")
  assert_collected(
    "s = {}; for (const k of names) Reflect.defineProperty(s, k, { value: 1, writable: true, enumerable: true, configurable: true });",
  )
}

pub fn objects_made_at_once_test() {
  assert_collected("s = JSON.parse(text);")
  assert_collected("s = JSON.parse(idText);")
  assert_collected("s = Object.fromEntries(pairs);")
  assert_collected("var { k1, ...s } = big; s.k2 = round;")
}

pub fn objects_copied_onto_others_test() {
  assert_collected("s = { first: 1, ...big };")
  assert_collected("s = Object.assign({ first: 1 }, big);")
  assert_collected("s = { ...ids, ...big, last: 1 };")
}

pub fn copies_written_over_test() {
  assert_collected("s = { ...big }; for (const k of names) s[k] = round;")
}
