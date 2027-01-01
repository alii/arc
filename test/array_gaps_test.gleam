// arrays that aren't filled from their start on: what they hold, and how much
// memory it takes

import arc/engine.{type Engine, Returned}
import arc/rt/types.{KStr}
import gleam/list
import rt_helpers

@external(erlang, "arc_test_ffi", "words")
fn words(term: a) -> Int

fn run(source: String) -> #(String, Engine(Nil)) {
  let assert Ok(#(Returned(value:), eng)) = engine.eval(engine.new(), source)
  let assert KStr(text) = rt_helpers.classify(value)
  #(text, eng)
}

// `fill` fills `a` with n values, each of them v(index)
fn filled(fill: String) -> String {
  "const n = 3000, v = i => 'v' + i, a = []; " <> fill <> "; "
}

fn words_kept(source: String) -> Int {
  let #(_, eng) =
    run("var a; (() => {" <> source <> "; globalThis.a = a })(); ''")
  words(engine.agent(engine.collect_garbage(eng)))
}

const unordered = [
  "for (let i = n - 1; i >= 0; i--) a[i] = v(i)",
  "a[n - 1] = v(n - 1); for (let i = 0; i < n - 1; i++) a[i] = v(i)",
  "a.length = n; for (let i = 0; i < n; i++) a[i * 1009 % n] = v(i * 1009 % n)",
  "for (let i = 0; i < n / 2; i++) { a[i] = v(i); a[n / 2 + i] = v(n / 2 + i) }",
  "a[n - 1] = 0; delete a[n - 1]; for (let i = n - 1; i >= 0; i--) a[i] = v(i)",
  "for (let i = n; i >= 0; i--) a[i] = v(i - 1); a.shift()",
  "for (let i = n * 2; i >= 0; i--) a[i] = v(i); a.length = n",
]

pub fn order_makes_no_difference_test() {
  let same =
    "const b = Array.from({ length: n }, (_, i) => v(i));
     [a.length, a.join() === b.join(), Object.keys(a).join() === Object.keys(b).join(),
      a.every((x, i) => x === b[i]), a.indexOf(v(2999)), a.slice(-1)[0], a.reverse()[0]].join(' ')"
  use fill <- list.each(unordered)
  assert run(filled(fill) <> same).0 == "3000 true true true 2999 v2999 v2999"
}

pub fn order_costs_no_memory_test() {
  let in_order = words_kept(filled("for (let i = 0; i < n; i++) a[i] = v(i)"))
  use fill <- list.each(unordered)
  assert words_kept(filled(fill)) < in_order + 1500
}

pub fn gaps_test() {
  use step <- list.each(["17", "100", "1000", "1024", "1025", "9000"])
  let fill = "for (let i = 0; i < n; i++) a[i * " <> step <> "] = v(i); "
  let expected = "const step = " <> step <> "; let wrong = 0;
     for (let i = 0; i < n; i++) {
       if (a[i * step] !== v(i)) wrong++;
       for (const near of [i * step - 1, i * step + 1, i * step + 16])
         if (a[near] !== undefined || near in a) wrong++;
     }
     let seen = 0; for (const k in a) if (+k !== seen * step || a[k] !== v(seen++)) wrong++;
     [a.length === (n - 1) * step + 1, wrong, seen].join(' ')"
  assert run(filled(fill) <> expected).0 == "true 0 3000"
}

pub fn gaps_cost_no_memory_test() {
  let empty = words_kept("const a = []")
  let kept = fn(step) {
    words_kept(
      "const a = []; for (let i = 0; i < 3000; i++) a[i * " <> step <> "] = i",
    )
    - empty
  }
  assert kept("17") < 3000 * 20
  assert kept("100") < 3000 * 12
  assert kept("1000") < 3000 * 12
}

// one value far past the end of a full array leaves it as it is
pub fn one_far_value_test() {
  let full = "const a = []; for (let i = 0; i < 3000; i++) a[i] = i; "
  assert words_kept(full <> "a[12000] = 1") < words_kept(full) + 1000
  let #(text, _) = run(full <> "a[12000] = 'far'; a[5000] = 'near';
          const keys = Object.keys(a);
          [a.length, keys.length, keys.slice(-3), 11999 in a, 3000 in a, a[12000], a[5000],
           a.findLastIndex(x => x === 2999), a.filter(() => true).length].join(' ')")
  assert text == "12001 3002 2999,5000,12000 false false far near 2999 3002"
}
