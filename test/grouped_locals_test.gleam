//// A function with very many variables keeps them in groups. These use the
//// variables of such a function in every way, by closures too, and compare with
//// what the same code gives in a function with few.

import arc/compiler
import arc/dis
import arc/engine.{Returned}
import gleam/int
import gleam/list
import gleam/string

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

fn numbered(count: Int, each: fn(String) -> String) -> String {
  int.range(from: 0, to: count, with: [], run: list.prepend)
  |> list.reverse
  |> list.map(fn(i) { each(int.to_string(i)) })
  |> string.join("")
}

// 130 more variables in front of the body's own
fn in_a_big_function(body: String) -> String {
  "function f(p, q) { "
  <> numbered(130, fn(i) { "let pad" <> i <> " = " <> i <> "; " })
  <> body
  <> " }"
}

fn same_in_both(body: String) -> String {
  let small = result("function f(p, q) { " <> body <> " } f(3, 4)")
  assert result(in_a_big_function(body) <> " f(3, 4)") == small
  small
}

fn disassembled(source: String) -> String {
  let assert Ok(template) =
    compiler.compile_source(compiler.ScriptSource, source)
  dis.disassemble(template)
}

pub fn only_a_function_with_many_variables_groups_them_test() {
  let text = disassembled(in_a_big_function("return pad9;"))
  assert string.contains(text, "GroupLocals(6, 5 groups)")
  assert string.contains(text, "PutGrouped(")
  assert string.contains(text, "GetGrouped(")
  let text =
    disassembled(
      "function f() { "
      <> numbered(90, fn(i) { "let v" <> i <> " = " <> i <> "; " })
      <> "return v9; }",
    )
  assert !string.contains(text, "Grouped(")
  assert !string.contains(text, "GroupLocals(")
}

pub fn every_variable_keeps_its_own_value_test() {
  use count <- list.each([96, 97, 127, 128, 129, 160, 161, 1000, 2049])
  let source =
    "function f(x) { "
    <> numbered(count, fn(i) { "var v" <> i <> " = x + " <> i <> "; " })
    <> "return ["
    <> numbered(count, fn(i) { "v" <> i <> ", " })
    <> "]; }
    [0, 1, 2].map(x => f(x).every((v, i) => v === x + i) && f(x).length).join()"
  let size = int.to_string(count)
  assert result(source) == "'" <> size <> "," <> size <> "," <> size <> "'"
}

pub fn variables_change_in_every_way_test() {
  assert same_in_both(
      "let a = 1, b = a++, c = ++a, d = a--, e = --a;
       a += p; b *= q; c **= 2; d ??= 9; e ||= 7; a &&= a + 1;
       let s = 'x'; s += a; const o = { k: a, a, b }; o.k++; s += o.k;
       [a, b] = [b, a]; ({ k: c, z: d = 5 } = o);
       let un, tern = p > 2 ? a = 8 : 0; un = tern; typeof un; delete o.k;
       return [a, b, c, d, e, s, un, tern, a++ + ++a, typeof a, -a, !a].join();",
    )
    == "'8,5,6,5,1,x56,8,8,18,number,-10,false'"
}

pub fn closures_take_variables_from_groups_test() {
  assert same_in_both(
      "const one = p * 2; let two = 5; var three = one + two;
       const read = () => one + two + three, write = v => { two = v; three += v };
       function hoisted() { return later(1) + one }
       const later = n => n + one * two;
       const before = read(); write(7); two++;
       class K { m() { return [one, two, three, hoisted()] } static s = two; }
       return [before, read(), hoisted(), new K().m(), K.s, (() => () => () => one + three)()()()].join();",
    )
    == "'22,32,55,6,8,18,55,8,24'"
}

pub fn loops_give_each_closure_its_own_variable_test() {
  assert same_in_both(
      "const fs = []; let sum = 0, last;
       for (let i = 0; i < 3; i++) { const sq = i * i; fs.push(() => i + ':' + sq); sum += sq; last = i; }
       for (const k in { a: 1, b: 2 }) { let t = k + sum; fs.push(() => t); }
       for (const v of [4, 5]) { var w = v; if (v === 4) continue; fs.push(() => w + v); }
       let n = 0; while (n < 5) { n++; if (n === 3) break; }
       outer: for (let i = 0; i < 3; i++) for (let j = 0; j < 3; j++) { if (j === 1) continue outer; sum += i; }
       return fs.map(f => f()).join() + '|' + sum + last + w + n;",
    )
    == "'0:0,1:1,2:4,a5,b5,10|8253'"
}

pub fn an_early_use_of_a_grouped_variable_throws_test() {
  assert same_in_both(
      "const out = []; const t = f => { try { out.push(f()) } catch (e) { out.push(e.name) } };
       t(() => late); t(() => { late = 1 }); t(() => typeof late);
       try { plain; } catch (e) { out.push(e.name) }
       try { plain = 2; } catch (e) { out.push(e.name) }
       let late = 1, plain = 3; const fixed = 1;
       t(() => late + plain); t(() => { fixed = 2 }); try { fixed++ } catch (e) { out.push(e.name) }
       { let inner; out.push(inner); t(() => inner2); let inner2 = 1; t(() => inner2); }
       return out.join();",
    )
    == "'ReferenceError,ReferenceError,ReferenceError,ReferenceError,ReferenceError,4,TypeError,TypeError,,ReferenceError,1'"
}

pub fn a_catch_and_a_finally_see_the_last_values_test() {
  assert same_in_both(
      "let a = 0, b = 0, log = '';
       const boom = v => { if (v > 1) throw new Error('at ' + v); return v };
       for (let i = 0; i < 4; i++) { try { a = i; boom(i); b = i; } catch ({ message }) { log += message + a + b; } finally { log += ';' + a } }
       const r = (() => { try { return a } finally { a = 9 } })();
       switch (a) { case 9: let z = 1; log += z; default: log += 'd' }
       return log + r + a;",
    )
    == "';0;1at 221;2at 331;31d39'"
}

pub fn arguments_and_parameters_stay_what_they_are_test() {
  let body =
    "let a = p, [b, ...rest] = [q, p, 1], { c = a, ...others } = { d: 1 };
     p = 10; q++;
     return [a, b, rest, c, others.d, p, q, arguments.length, arguments[0], this === undefined].join();"
  let small =
    result("function f(p, q) { " <> body <> " } f.call(undefined, 3, 4, 5)")
  assert result(in_a_big_function(body) <> " f.call(undefined, 3, 4, 5)")
    == small
  let strict = "'use strict'; f.call(undefined, 3, 4, 5); function f(p, q) { "
  assert result(strict <> body <> " }") == "'3,4,3,1,3,1,10,5,3,3,true'"
}

pub fn generators_and_async_functions_keep_groups_while_they_wait_test() {
  let pads = numbered(130, fn(i) { "let pad" <> i <> " = " <> i <> "; " })
  assert result(
      "function* g(p) { "
      <> pads
      <> "let a = yield pad5; const f = () => a + pad6; a += yield f(); pad129 += a; yield* [pad129, f()]; return pad128 }
       const it = g(1); [it.next(), it.next(2), it.next(3), it.next(), it.next(), it.next()].map(r => r.value).join()",
    )
    == "'5,8,134,11,128,'"
  let assert Ok(#(Returned(_), eng)) =
    engine.eval(
      engine.new(),
      "var got; async function h(p) { "
        <> pads
        <> "let a = await p; pad1 = await a; for await (const v of [1, 2]) pad2 += v; return [a, pad1, pad2, pad129].join() }
       h(7).then(v => { got = v });",
    )
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, "got")
  assert engine.inspect(eng, value) == "'7,7,5,129'"
}

pub fn a_function_with_eval_still_finds_its_variables_test() {
  assert same_in_both(
      "let a = 1; var b = 2; eval('a += p; var c = a + b'); return [a, b, c].join()",
    )
    == "'4,2,6'"
}

pub fn closures_of_a_big_function_survive_a_collection_test() {
  let source =
    in_a_big_function(
      "const o = { n: p }; let made = [];
       for (let i = 0; i < 20000; i++) made = [i, made.length];
       return () => o.n + made[0] + pad99;",
    )
    <> " const g = f(5); for (let i = 0; i < 20000; i++) ({ i }); g()"
  assert result(source) == "20103"
}
