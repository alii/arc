// a direct eval of a text that is long enough to be compiled in a process of its own.
// What goes there is copied, and the code of a script that has run for a while
// shares so much that a copy of it would never end

import arc/engine.{Returned}
import gleam/string

pub fn long_text_in_warm_script_test() {
  let calls =
    "same(eval('1'), 1); same(one(2)(2), 4); same(String(65).length, 2);\n"
  let source = "
    function same(a, b) { if (a !== b) throw new Error('differ') }
    function one(x) { return function (y) { return x + y } }
    " <> string.repeat(calls, 30) <> "
    const long = eval('\"' + 'a'.repeat(300000) + '\"');
    " <> string.repeat(calls, 30) <> "
    long.length"
  let assert Ok(#(Returned(value:), eng)) = engine.eval(engine.new(), source)
  assert engine.inspect(eng, value) == "300000"
}
