// short programs whose result would take gigabytes, if it weren't for the limit on
// how long a string can be. Without a check on the way they run out of memory

import arc/engine.{Returned}
import gleam/list
import gleam/string

fn all_throw(makers: List(String)) -> Bool {
  use maker <- list.all(makers)
  let source = "
    var big = 'x'.repeat(60e6);
    try { (" <> maker <> ")().length } catch (e) { `${e.name}: ${e.message}` }"
  let assert Ok(#(Returned(value:), eng)) = engine.eval(engine.new(), source)
  string.contains(
    engine.inspect(eng, value),
    "RangeError: Invalid string length",
  )
}

pub fn replace_test() {
  assert all_throw([
    "() => 'a'.repeat(1e3).replace(/a/g, big)",
    "() => 'a'.repeat(1e3).replace(/a/g, () => big)",
    "() => 'a'.repeat(1e3).replaceAll('a', big)",
    "() => 'a'.repeat(1e3).replaceAll('a', () => big)",
  ])
}

pub fn replace_template_test() {
  assert all_throw([
    "() => big.replace('x', '$\\''.repeat(1e5))",
    "() => ('a' + big).replace(/a/, '$\\''.repeat(1e5))",
    "() => (big + 'a').replace(/a/, '$`'.repeat(1e5))",
  ])
}

pub fn replace_with_an_own_exec_test() {
  assert all_throw([
    "() => {
       const r = /a/;
       r.exec = () => ({ 0: 'a', 1: big, index: 0, length: 2 });
       return 'a'.replace(r, '$1'.repeat(1e5));
     }",
    "() => {
       const r = /a/g;
       let at = 0;
       r.exec = () => at < 1e3 ? { 0: 'a', index: at++, length: 1 } : null;
       return 'a'.repeat(1e3).replace(r, big);
     }",
  ])
}
