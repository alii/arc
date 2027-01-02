//// [a, b] = [b, a] takes the values over without making the array, unless
//// somebody could tell

import arc/engine.{Returned}
import arc/rt/types.{KStr}
import rt_helpers

fn text_of(source: String) -> String {
  let assert Ok(#(Returned(value:), _)) = engine.eval(engine.new(), source)
  let assert KStr(text) = rt_helpers.classify(value)
  text
}

pub fn values_are_read_before_any_is_written_test() {
  assert text_of(
      "let a = 1, b = 2, c = 3; [a, b] = [b, a]; [a, b, c] = [c, a, b];"
      <> "const s = [1, 2]; let i = 0; [s[i++], s[i++]] = [s[1], s[0]];"
      <> "[a, b, c, s, i].join()",
    )
    == "3,2,1,2,1,2"
}

pub fn there_may_be_more_or_fewer_values_than_targets_test() {
  assert text_of(
      "let a, b, c; [a] = [5, 6]; [, b, c] = [7, 8]; const [x, y] = [9];"
      <> "[a, b, c, x, y].join()",
    )
    == "5,8,,9,"
}

pub fn a_throwing_target_leaves_the_earlier_ones_written_test() {
  assert text_of(
      "let a = 0, b = 0, name; try { [a, none.x, b] = [1, 2, 3] }"
      <> "catch (e) { name = e.name } [a, b, name].join()",
    )
    == "1,0,ReferenceError"
}

pub fn another_iterator_is_asked_test() {
  assert text_of(
      "const values = Array.prototype[Symbol.iterator]; let made = 0, closed = 0;"
      <> "Array.prototype[Symbol.iterator] = function () { made++;"
      <> "const it = values.call(this); return { next: () => it.next(),"
      <> "return() { closed++; return {} } } };"
      <> "let a = 1, b = 2; const s = [1, 2];"
      <> "for (let i = 0; i < 3; i++) { [a, b] = [b, a]; [s[0], s[1]] = [s[1], s[0]] }"
      <> "Array.prototype[Symbol.iterator] = values;"
      <> "[a, b] = [b, a]; [a, b, s, made, closed].join()",
    )
    == "1,2,2,1,6,6"
}
