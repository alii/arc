// how much memory strings and parsed objects keep hold of

import arc/engine.{type Engine, Returned}
import arc/rt/types.{type JsVal}
import gleam/list

@external(erlang, "arc_test_ffi", "words")
fn words(term: a) -> Int

// of the binary that the string is, or is part of
@external(erlang, "arc_test_ffi", "referenced_bytes")
fn referenced_bytes(string: JsVal) -> Int

fn words_after(eng: Engine(Nil), source: String) -> Int {
  let assert Ok(#(_, eng)) = engine.eval(eng, source)
  words(engine.agent(engine.collect_garbage(eng)))
}

// words for each object that `source` makes, the first few aside
fn words_each(source: String) -> Int {
  let run = fn(count) {
    words_after(
      engine.new(),
      "var kept = []; for (let i = 0; i < "
        <> count
        <> "; i++) kept.push("
        <> source
        <> ")",
    )
  }
  { run("1100") - run("100") } / 1000
}

pub fn record_in_each_text_test() {
  let written = words_each("{ id: i, name: 2, ok: true, size: 4 }")
  let text = "'{\"id\":1,\"name\":2,\"ok\":true,\"size\":4}'"
  assert words_each("JSON.parse(" <> text <> ")") <= written + 2
  assert words_each("JSON.parse(" <> text <> ", (k, v) => v)") <= written + 6
}

pub fn match_array_test() {
  // three strings and three numbers fewer than these take
  let array = words_each("['ab', 'a', 'b']")
  assert words_each("/(a)(b)/.exec('xaby')") <= array + 45
}

pub fn keys_made_up_by_a_text_test() {
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(
      engine.new(),
      "let wrong = 0;
       for (let round = 0; round < 3; round++)
         for (let i = 0; i < 1500; i++)
           if (JSON.parse('{\"k' + i + '\":' + i + '}')['k' + i] !== i) wrong++;
       wrong",
    )
  assert engine.inspect(eng, value) == "0"
}

pub fn strings_let_go_of_the_text_test() {
  let bytes = fn(source) {
    let assert Ok(#(Returned(value), _)) =
      engine.eval(
        engine.new(),
        "var text = JSON.stringify(['a'.repeat(100), 'é'.repeat(100), 'b'.repeat(9000)]);"
          <> source,
      )
    referenced_bytes(value)
  }
  assert bytes("JSON.parse(text)[0]") == 100
  assert bytes("JSON.parse(text)[1]") == 200
  // most of the text anyway
  assert bytes("JSON.parse(text)[2]") > 9000
}

// text that was appended to has room after it, off the heap
pub fn short_results_take_no_room_test() {
  use source <- list.each([
    "JSON.stringify({ a: 1 })", "JSON.stringify('abc')",
    "'the quick brown fox'.toUpperCase()", "'THÉ QUICK'.toLowerCase()",
    "'the quick'.replace(/q/, 'z')", "'the quick'.replace(/[a-z]/g, 'z')",
    "'the quick'.replace(/q/, () => 'z')", "'abc'.padStart(10)",
    "'abc'.padEnd(10, 'de')", "new Date(0).toISOString()",
    "Symbol('a').toString()", "String(/a/g)", "String(new Error('a'))",
  ])
  let assert Ok(#(Returned(value), _)) = engine.eval(engine.new(), source)
  assert referenced_bytes(value) < 64
}
