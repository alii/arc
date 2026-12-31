import arc/compiler
import arc/dis
import arc/engine.{Returned}
import gleam/list
import gleam/string

// runs the body in a function, then calls every closure it kept
fn kept(body: String) -> String {
  let source = "var kept = [];
     function keep(...fs) { kept.push(...fs) }
     (function () { " <> body <> " })();
     kept.map(f => {
       try {
         f = f();
         if (typeof f === 'function') f = f();
         return JSON.stringify(f);
       } catch (e) { return e.name }
     }).join(' ')"
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

fn makes_a_box(body: String) -> Bool {
  let source = "(function () { " <> body <> " })"
  let assert Ok(template) =
    compiler.compile_source(compiler.ScriptSource, source)
  string.contains(dis.disassemble(template), "BoxLocal")
}

// the closure copies the value: nothing writes the name after it is made
pub fn a_name_that_no_longer_changes_is_copied_test() {
  use #(body, calls) <- list.each([
    #("let a = 1; keep(() => a)", "1"),
    #("let a; a = 3; keep(() => a)", "3"),
    #("var a = 1; a++; keep(() => a)", "2"),
    #("let { a, b: [c] } = { a: 1, b: [2] }; keep(() => [a, c])", "[1,2]"),
    #("for (let i = 0; i < 3; i++) keep(() => i)", "0 1 2"),
    #("for (let i = 0; i < 6; i++) { i += 1; keep(() => i) }", "1 3 5"),
    #("for (let x of [1, 2, 3]) keep(() => x)", "1 2 3"),
    #(
      "for (let x in { a: 1, b: 2 }) { x += '!'; keep(() => x) }",
      "\"a!\" \"b!\"",
    ),
    #(
      "for (const x of [1, 2]) { let s = 0; for (const y of [1, 2]) s += x * y; keep(() => s) }",
      "3 6",
    ),
    #("let s = 0; for (const x of [1, 2, 3]) s += x; keep(() => s)", "6"),
    #(
      "for (let i = 0; i < 2; i++) keep(() => i); for (let i = 5; i < 7; i++) ;",
      "0 1",
    ),
    #("(function (o) { o = o || 'none'; keep(() => o) })()", "\"none\""),
    #(
      "(function (a, { b, c = 2 } = {}, ...d) { keep(() => [a, b, c, d]) })(1, { b: 5 }, 6, 7)",
      "[1,5,2,[6,7]]",
    ),
    #("class C {} keep(() => new C() instanceof C)", "true"),
    #("function f() { return 1 } keep(() => f())", "1"),
    #("try { throw [1, 2] } catch ([a, b]) { keep(() => a + b) }", "3"),
    #(
      "switch (1) { case 1: let q = 1; q = 2; keep(() => q); break; default: let z = 1 }",
      "2",
    ),
    #("let x = 1; keep(() => () => x); { let x = 2; x++ }", "1"),
  ])
  assert #(body, kept(body)) == #(body, "'" <> calls <> "'")
  assert #(body, makes_a_box(body)) == #(body, False)
}

// the closure needs the variable itself
pub fn a_name_that_still_changes_is_shared_test() {
  use #(body, calls) <- list.each([
    #("let a = 1; keep(() => a); a = 2", "2"),
    #("let a; keep(() => a); a = 3", "3"),
    #("let a = 1; keep(() => a++, () => a)", "1 2"),
    #("let f = keep(() => typeof f)", "\"undefined\""),
    #("let x = 1; x = (keep(() => x), 5)", "5"),
    #("let x = 1; x += (keep(() => x), 5)", "6"),
    #("let i = 0; while (i < 3) { i++; keep(() => i) }", "3 3 3"),
    #("let i = 0; while (i++, i < 3) keep(() => i)", "3 3"),
    #("let i = 0; do keep(() => i); while (++i < 3)", "3 3 3"),
    #("for (var i = 0; i < 3; i++) keep(() => i)", "3 3 3"),
    #("for (const x of [1, 2, 3]) { var s = x; keep(() => s) }", "3 3 3"),
    #("let x; for (x of [1, 2, 3]) keep(() => x)", "3 3 3"),
    #(
      "let last; for (const x of [1, 2, 3]) { if (last) keep(() => last); last = x }",
      "3 3",
    ),
    #(
      "for (const x of [1, 2]) { let s = 0; for (const y of [1, 2]) { s += y; keep(() => s) } }",
      "3 3 3 3",
    ),
    #("for (let i = 0; i < 6; i++) { keep(() => i); i += 1 }", "1 3 5"),
    #("function f() { return x } let x = 1; x = 2; keep(f)", "2"),
    #("function f() { return 1 } keep(() => f()); f = () => 2", "2"),
    #("(function (o) { keep(() => o); o = 4 })()", "4"),
    #("(function (a, b = () => a) { a = 2; keep(b) })(1)", "2"),
    #("var k = 1; keep(() => typeof k); { function k() {} }", "\"function\""),
    #("let x = 1; keep(() => x); eval('x = 6')", "6"),
    #("let x = 1; try { x = 2; keep(() => x) } finally { x = 3 }", "3"),
  ])
  assert #(body, kept(body)) == #(body, "'" <> calls <> "'")
}

// code that does not run in the order it is written in
pub fn writes_that_run_later_than_they_are_written_test() {
  use #(body, calls) <- list.each([
    #("let x = 1, y; [y = (x = 2)] = [(keep(() => x), undefined)]", "2"),
    #("let x = 1; let [y = (x = 2)] = [(keep(() => x), undefined)]", "2"),
    #("for (let i = 0; i < 2; i++, keep(() => i)) i += 0", "1 2"),
    #("let q = 0; switch (3) { default: q = 2; case keep(() => q): }", "2"),
    #("switch (3) { default: const q = 1; case keep(() => q): }", "1"),
    #(
      "let x = 0; class C { [(x = 1, 'a')]() {} constructor() { keep(() => x) } static s = keep(() => x) } new C()",
      "1 1",
    ),
    #(
      "let x = 0; class C { static m() { return x } static [(x = 5)] = 1 } keep(C.m)",
      "5",
    ),
  ])
  assert #(body, kept(body)) == #(body, "'" <> calls <> "'")
}

// a function made in the head of a for keeps the first copy of its names
pub fn functions_made_in_the_head_of_a_for_test() {
  use #(body, calls) <- list.each([
    #("for (let v = 4, x = keep(() => v); v < 6; v++) ;", "4"),
    #(
      "for (let v = 4, x = keep(() => v, () => ++v); v < 6; v++) keep(() => v)",
      "4 5 4 5",
    ),
    #("for (let v = 4; keep(() => v), v < 6; v++) ;", "4 5 6"),
  ])
  assert #(body, kept(body)) == #(body, "'" <> calls <> "'")
}

// the right side of a pattern is compiled first, though it is written last
pub fn functions_on_both_sides_of_a_pattern_test() {
  use #(body, calls) <- list.each([
    #("let k = 5; let [a, b = () => k] = [() => k + 1]; keep(a, b)", "6 5"),
    #(
      "let a, b, k = 5; [a, b = () => [a(), k]] = [() => k]; keep(a, b)",
      "5 [5,5]",
    ),
    #(
      "let a, b, k = 5; ({ a = () => k, b = () => [k] } = { b: () => k + 1 }); keep(a, b)",
      "5 6",
    ),
    #(
      "let a, b, c, k = 5; [a = () => k] = [b = () => [k]] = [, c = () => k + 1]; keep(a, c)",
      "5 6",
    ),
    #(
      "let k = 5; for (let [a = () => k, b] = [, () => k + 1]; k < 6; k++) keep(a, b)",
      "6 7",
    ),
  ])
  assert #(body, kept(body)) == #(body, "'" <> calls <> "'")
}

pub fn captured_names_that_are_never_set_test() {
  use #(body, calls) <- list.each([
    #(
      "switch (1) { case 0: let q = 1; break; case 1: keep(() => q) }",
      "ReferenceError",
    ),
    #(
      "const d = 3; switch (1) { case 0: const q = 1; break; case 1: keep(() => [d, q], function (p = q) { return d }) }",
      "ReferenceError ReferenceError",
    ),
    #("keep(() => c); { let c = 1 }", "ReferenceError"),
  ])
  assert #(body, kept(body)) == #(body, "'" <> calls <> "'")
}

pub fn parameters_captured_before_they_are_set_test() {
  use #(body, calls) <- list.each([
    #("try { throw [undefined, 7] } catch ([a = () => b, b]) { keep(a) }", "7"),
    #("try { throw {} } catch ({ a = () => b, b = 3 }) { keep(a) }", "3"),
    #(
      "(function (g) { function g() { return typeof g } keep(g) })(1)",
      "\"function\"",
    ),
    #("(function (a = () => b, b = 1) { keep(a) })()", "1"),
  ])
  assert #(body, kept(body)) == #(body, "'" <> calls <> "'")
}
