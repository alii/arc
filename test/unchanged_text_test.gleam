//// Steps that leave a text as it was. They have to give back the text itself: the next
//// append to a copy copies it again, and a page built that way takes quadratic time

import arc/engine.{Returned}
import gleam/list

@external(erlang, "erts_debug", "same")
fn same(a: a, b: a) -> Bool

const steps = [
  "'' + x", "x + ''", "`${x}`", "x += ''", "x.slice()", "x.slice(0)",
  "x.slice(0, x.length)", "x.slice(-x.length)", "x.substring(0)",
  "x.substring(0, x.length)", "x.substr(0)", "x.replace('q', 'p')",
  "x.replaceAll('q', 'p')", "x.replaceAll('q', '\u{e9}')", "x.split('q')[0]",
  "x.split('q').join('p')", "[x].join()", "x.replace(/q/, 'p')",
  "x.replace(/q/g, 'p')", "x.replace(/q/g, () => 'p')",
  "x.replaceAll(/q/g, '$1')", "x.split(/q/)[0]",
]

const steps_for_ascii = [
  "''.concat(x)", "x.concat('')", "x.trim()", "x.trimStart()", "x.trimEnd()",
  "x.repeat(1)", "x.padStart(5)", "x.padEnd(5)",
]

fn check(text: String, steps: List(String)) -> Nil {
  let assert Ok(#(Returned(before), eng)) =
    engine.eval(engine.new(), "globalThis.text = " <> text <> "; text")
  use step <- list.each(steps)
  let assert Ok(#(Returned(after), _)) =
    engine.eval(
      eng,
      "(step => { let x; for (let i = 0; i < 40; i++) x = step(text); return x })(x => "
        <> step
        <> ")",
    )
  assert #(step, same(before, after)) == #(step, True)
}

pub fn a_text_that_was_appended_to_test() {
  check(
    "(() => { let r = ''; for (let i = 0; i < 40; i++) r += 'abcdefgh'; return r })()",
    list.append(steps, steps_for_ascii),
  )
}

pub fn a_very_long_text_test() {
  check("'ab'.repeat(50000)", list.append(steps, steps_for_ascii))
}

pub fn a_text_with_other_characters_test() {
  check("'ab\u{e9}\u{1f600}'.repeat(50)", steps)
}

pub fn a_very_long_text_with_other_characters_test() {
  check("'ab\u{e9}\u{1f600}'.repeat(20000)", steps)
}
