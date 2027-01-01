// json that would take gigabytes, if it weren't for the limit on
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

pub fn stringify_test() {
  assert all_throw([
    "() => JSON.stringify(Array(1e3).fill(big))",
    "() => JSON.stringify(Array(1e3).fill(big), (k, v) => v)",
    "() => {
       let twice = { big };
       for (let i = 0; i < 60; i++) twice = { a: twice, b: twice };
       return JSON.stringify(twice);
     }",
    "() => {
       let twice = { big };
       const toJSON = function () { return [this.a, this.a] };
       for (let i = 0; i < 60; i++) twice = { a: twice, toJSON };
       return JSON.stringify(twice);
     }",
  ])
}
