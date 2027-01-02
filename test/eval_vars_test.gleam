// what a sloppy direct eval declares, and which code finds it

import arc/engine.{Returned}
import arc/rt/types.{KStr}
import gleam/list
import gleam/string
import rt_helpers

const start =
  "var g1 = 'global'; let g2 = 'lexical'
const run = (f) => { try { return String(f()) } catch (e) { return e.name + ': ' + e.message } }
"

// a function of a long text waits for its first call, and then finds the names
// around it another way
fn check(cases: List(#(String, String))) -> Nil {
  let #(functions, expected) = list.unzip(cases)
  let script =
    start <> "[" <> string.join(functions, ",\n") <> "].map(run).join('\\n')"
  use script <- list.each([
    script,
    "/*" <> string.repeat("-", 70_000) <> "*/" <> script,
  ])
  let assert Ok(#(Returned(value:), _eng)) = engine.eval(engine.new(), script)
  let assert KStr(text) = rt_helpers.classify(value)
  assert string.split(text, "\n") == expected
}

pub fn inner_functions_see_them_test() {
  check([
    #("function () { eval('var x = 5'); return (() => x)() }", "5"),
    #(
      "function () { eval('function f(){ return 7 } function g(){ return f() }'); return g() }",
      "7",
    ),
    #(
      "function () { eval('var x = 5'); return (function () { return x })() }",
      "5",
    ),
    #("function () { const h = () => x; eval('var x = 6'); return h() }", "6"),
    #(
      "function () { eval('var x = 5; var k = () => { x++; return x }'); k(); return x }",
      "6",
    ),
    #(
      "function () { eval('var x = 1'); { let y = 2; return (() => x + y)() } }",
      "3",
    ),
    #("function () { eval('var x = 1'); return eval('(() => x)()') }", "1"),
    #(
      "function () { eval('var x = 1'); return (() => { eval('var y = 2'); return (() => x + y)() })() }",
      "3",
    ),
    #(
      "function () { eval('var x = 1'); return (() => typeof x + typeof nothing)() }",
      "numberundefined",
    ),
    #("function () { eval('var x = 1'); (() => { x = 9 })(); return x }", "9"),
    #(
      "function () { eval('var x = 1'); const r = delete x; return r + (() => typeof x)() }",
      "trueundefined",
    ),
    #(
      "function () { eval('var x = 1'); const r = (() => delete x)(); return r + typeof x }",
      "trueundefined",
    ),
    #(
      "function () { eval('var x = 1'); return (function () { 'use strict'; return x })() }",
      "1",
    ),
    #(
      "function () { eval('var x = 1'); (function () { 'use strict'; x = 4 })(); return x }",
      "4",
    ),
    #(
      "function () { eval('var x = 1'); (function () { 'use strict'; yy = 4 })(); return x }",
      "ReferenceError: yy is not defined",
    ),
    #(
      "function () { const it = (function* () { eval('var x = 1'); yield () => x; x = 2; yield () => x; })(); const a = it.next().value, r = a(); it.next(); return r + String(a()) }",
      "12",
    ),
    #(
      "function () { const fs = []; for (let i = 0; i < 3; i++) { eval('var x' + i + ' = i'); fs.push(() => i + x0) } return fs.map(f => f()).join() + x2 }",
      "0,1,22",
    ),
    #(
      "function () { eval('var x = 1'); (() => { x += 2; x++; x ||= 9; x ??= 8; x &&= x * 2 })(); return x }",
      "8",
    ),
    #(
      "function () { eval('var x = 1, y = 2'); (() => { [x, y] = [y, x] })(); return x + '' + y }",
      "21",
    ),
    #(
      "function () { eval('var x'); (() => { for (x of [1, 2, 3]); })(); return x }",
      "3",
    ),
    #(
      "function () { eval('eval(\"var x = 4\"); var y = () => x'); return x + y() }",
      "8",
    ),
    #(
      "function () { const a = () => { eval('var x = 1'); return () => x }; return a()() + typeof x }",
      "1undefined",
    ),
    #(
      "function () { eval('var x = 1'); class A { m() { return x } static s = x; [x + 'k']() { return 5 } } return new A().m() + A.s + new A()['1k']() }",
      "7",
    ),
    #(
      "function () { let r = 'none'; (async () => { eval('var x = 1'); r = (() => x)() })(); return r }",
      "1",
    ),
    #(
      "function () { eval('var x = 1'); return { get a() { return x } }.a }",
      "1",
    ),
    #(
      "function () { eval('var x = 1; a: for (;;) { var z = (() => x)(); break a }'); return z }",
      "1",
    ),
    #(
      "function () { eval('var x'); return (() => x)() + String(typeof x) }",
      "undefinedundefined",
    ),
    #(
      "function () { eval('var x = 1'); eval('var x'); eval('function x(){}'); return typeof x + (() => typeof x)() }",
      "functionfunction",
    ),
    #(
      "function f(n = 3) { eval('var v' + n + ' = n'); const g = () => typeof v3 + typeof v2 + typeof v1; return n > 1 ? f(n - 1) + '|' + g() : g() }",
      "undefinedundefinednumber|undefinednumberundefined|numberundefinedundefined",
    ),
    #(
      "function () { var r = (() => { var x1 = 0; return x1 + (eval('var q = 1'), q) })(); return r }",
      "1",
    ),
    #(
      "function () { var x = 0; const f = function () { x = (eval('var x = 2'), 1); return x }; return f() + String(x) }",
      "21",
    ),
    #(
      "function () { eval('function who(){ return this === undefined || this === globalThis || typeof this }'); return who() + String((() => who())()) }",
      "truetrue",
    ),
    #(
      "function () { eval('function who(){ \"use strict\"; return String(this) }'); return who() + (() => who())() }",
      "undefinedundefined",
    ),
  ])
}

pub fn they_hide_outer_names_test() {
  check([
    #(
      "function () { let x = 'outer'; return (function () { eval('var x = \"inner\"'); return x + (() => x)() })() + x }",
      "innerinnerouter",
    ),
    #(
      "function () { const x = 'outer'; return (function () { eval('var x = \"inner\"'); x = 3; return x + (() => x)() })() + x }",
      "6outer",
    ),
    #(
      "function () { var x = 'outer'; const r = (function () { const before = x; eval('var x = \"inner\"'); return before + x + (() => x)() })(); return r + x }",
      "outerinnerinnerouter",
    ),
    #(
      "function (x = 'outer') { return (() => { eval('var x = \"inner\"'); return x + (() => x)() })() + x }",
      "innerinnerouter",
    ),
    #("function () { eval('var g1 = 1'); return g1 + (() => g1)() }", "2"),
    #("function () { eval('var g2 = 1'); return g2 + (() => g2)() }", "2"),
    #("() => g1 + g2", "globallexical"),
    #(
      "function named() { eval('var named = 2'); return named + (() => named)() }",
      "4",
    ),
    #(
      "function () { eval('var x = 1'); { let x = 2; return (() => x)() } }",
      "2",
    ),
    #(
      "function (x) { eval('var x = 1'); return (() => x)() + String(arguments.length) }",
      "10",
    ),
    #("function () { var x; eval('var x = 1'); return (() => x)() + x }", "2"),
    #("function (p = eval('var z = 3'), q = () => z) { return q() + z }", "6"),
    #("function () { eval('var arguments = 3'); return arguments }", "3"),
    #(
      "function () { return eval('arguments[0]') + String(eval('arguments.length')) }.bind(null, 'first')",
      "first1",
    ),
    #(
      "function () { return (() => eval('arguments[0]'))() }.bind(null, 'first')",
      "first",
    ),
  ])
}

pub fn they_stay_in_their_function_test() {
  check([
    #(
      "function () { eval('\"use strict\"; var x = 1'); return typeof x }",
      "undefined",
    ),
    #(
      "function () { 'use strict'; eval('var x = 1'); return typeof x }",
      "undefined",
    ),
    #(
      "function () { eval('let x = 1; var f = () => x'); return f() + typeof x }",
      "1undefined",
    ),
    #(
      "function () { eval('var x = 1'); return new Function('return typeof x')() }",
      "undefined",
    ),
    #(
      "function () { eval('var x = 1'); return (0, eval)('typeof x') }",
      "undefined",
    ),
  ])
}

pub fn clashes_test() {
  check([
    #(
      "function () { let x = 1; eval('var x = 2'); return x }",
      "SyntaxError: Identifier 'x' has already been declared",
    ),
    #(
      "function () { { let x = 1; eval('var x = 2') } return typeof x }",
      "SyntaxError: Identifier 'x' has already been declared",
    ),
    #(
      "function () { const x = 1; { eval('function x(){}') } return x }",
      "SyntaxError: Identifier 'x' has already been declared",
    ),
    #(
      "function () { let x = 1; return (() => { eval('var x = 2'); return x })() + x }",
      "3",
    ),
    #(
      "function () { try { throw 8 } catch (x) { let y = 1; { eval('var y = 2') } return y } }",
      "SyntaxError: Identifier 'y' has already been declared",
    ),
    #(
      "function () { for (const x of [1]) { eval('var x = 2') } }",
      "SyntaxError: Identifier 'x' has already been declared",
    ),
    #(
      "function () { { function x() {} eval('var x = 2') } return typeof x }",
      "SyntaxError: Identifier 'x' has already been declared",
    ),
    #(
      "function () { class x {} eval('var x = 2'); return typeof x }",
      "SyntaxError: Identifier 'x' has already been declared",
    ),
    #(
      "function () { return (function (a, b = eval('var a = 2')) { return a })(1) }",
      "SyntaxError: Identifier 'a' has already been declared",
    ),
    #(
      "function () { return (function (a, b = () => a) { eval('var a = 2'); return a + String(b()) })(1) }",
      "21",
    ),
    #(
      "function () { let x = 1; try { throw 8 } catch (x) { eval('var x = 2'); return x } }",
      "SyntaxError: Identifier 'x' has already been declared",
    ),
    #(
      "function () { let x = 1; try { throw 8 } catch (x) { eval('{ function x() {} }') } return x }",
      "1",
    ),
  ])
}

pub fn blocks_test() {
  check([
    #(
      "function () { eval('{ function x(){ return 3 } }'); return x() + (() => x())() }",
      "6",
    ),
    #(
      "function () { eval('var before = typeof x; { function x(){} }'); return before + typeof x }",
      "undefinedfunction",
    ),
    #(
      "function () { try { throw 1 } catch (x) { return eval('{ let x = 2; (() => x)() }') + x } }",
      "3",
    ),
  ])
}

pub fn catches_test() {
  check([
    #(
      "function () { try { throw 1 } catch (x) { eval('var x = 2'); return x + typeof (() => x)() } }",
      "2number",
    ),
    #(
      "function () { try { throw [1] } catch ([x]) { eval('var x = 2'); return x } }",
      "2",
    ),
    #(
      "function () { try { throw 8 } catch (x) { eval('var x = 42'); var a = x } const b = typeof x; x = 'g'; return a + b + x + typeof globalThis.x }",
      "42undefinedgundefined",
    ),
    #(
      "function () { var x = 1; try { throw 8 } catch (x) { eval('var x = 42'); var a = x } return a + ' ' + x }",
      "42 1",
    ),
    #(
      "function () { var x = 1; try { throw 8 } catch (x) { eval('function x() {}'); var a = x } return a + typeof x }",
      "8function",
    ),
    #(
      "function () { try { throw 8 } catch (x) { eval('function x() {}'); var a = x } return a + typeof x + (() => typeof x)() }",
      "8functionfunction",
    ),
    #(
      "function (x) { try { throw 8 } catch (x) { eval('function x() {}'); var a = x } return a + typeof x }",
      "8function",
    ),
    #(
      "function () { var x = 1; try { throw 8 } catch (x) { eval('{ function x() {} }'); var a = x } return a + typeof x }",
      "8function",
    ),
    #(
      "function () { try { throw 8 } catch (x) { eval('{ function x() {} }'); var a = x } return a + typeof x }",
      "8function",
    ),
    #(
      "function () { var x = 1; try { throw 8 } catch (x) { try { throw 9 } catch (x) { eval('function x() {}'); var a = x } a += x } return a + typeof x }",
      "17function",
    ),
    #(
      "function () { var x = 1; eval('try { throw 8 } catch (x) { eval(\"function x() {}\"); var a = x }'); return a + typeof x }",
      "8function",
    ),
    #(
      "function () { var x = 1; try { throw 8 } catch (x) { eval('eval(\"function x() {}\"); var a = x; try { throw 9 } catch (x) { eval(\"{ function x() {} }\"); a += x }') } return a + typeof x }",
      "17function",
    ),
    #(
      "function () { var x = 1; try { throw 8 } catch (x) { (() => { eval('function x() {}; var y = typeof x'); return y })(); var a = (() => x)() } return a + typeof x }",
      "8number",
    ),
    #(
      "function () { return eval('try { throw 1 } catch (x) { { let x = 2; var r = x } var x = 3; r = r + \"\" + x } r + String(x)') }",
      "23undefined",
    ),
  ])
}

pub fn with_statements_test() {
  check([
    #(
      "function () { const o = { a: 1 }; with (o) { eval('var a = 2; var b = 3'); } return o.a + String(a) + b + (() => b)() }",
      "2undefined33",
    ),
    #(
      "function () { eval('var a = 1, b = 2'); with ({ a: 5 }) { return (() => a + b)() } }",
      "7",
    ),
    #(
      "function () { eval('function who(){ return this === globalThis || this.tag }'); with ({ tag: 'o', own() { return this.tag } }) { return [who(), own(), (() => who())(), (() => own())()] } }",
      "true,o,true,o",
    ),
    #(
      "function () { with ({ x: 'object' }) { let x = 'let'; return (() => x)() + (function () { return x })() } }",
      "letlet",
    ),
    #(
      "function () { var x = 'var'; with ({ x: 'object' }) { return (() => x)() + (function () { var x = 1; return (() => x)() })() } }",
      "object1",
    ),
    #(
      "function () { var x = 'var'; with ({ x: 'object' }) { let y = 2; { let x = 'let'; return eval('x + y + (() => x)()') } } }",
      "let2let",
    ),
    #(
      "function () { var o = { x: 1 }; return eval('with (o) { (() => x)() }') }",
      "1",
    ),
    #(
      "function () { const o = { c: 1 }; with (o) { eval('function c() { return 2 }') } return o.c + c() }",
      "3",
    ),
    #(
      "function () { var c = 0; const o = { c: 1 }; with (o) { eval('function c() { return 2 }') } return o.c + c() }",
      "3",
    ),
    #(
      "function () { const o = { c: 1 }; with (o) { eval('{ function c() { return 2 } }') } return o.c + c() }",
      "3",
    ),
  ])
}
