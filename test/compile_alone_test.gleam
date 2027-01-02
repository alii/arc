import arc/bytecode/lazy
import arc/bytecode/opcode
import arc/bytecode/packed_ops
import arc/compiler
import arc/internal/tuple_array
import arc/parser
import arc/parser/ast
import arc/rt/bytecode.{type FuncTemplate, FuncTemplate}
import gleam/int
import gleam/list
import gleam/option.{Some}
import gleam/set
import gleam/string

fn whole(source: String) -> FuncTemplate {
  let assert Ok(#(body, scopes)) = parser.parse_script(source)
  let assert Ok(template) = compiler.compile_script(body, scopes)
  template
}

fn child(template: FuncTemplate, index: Int) -> FuncTemplate {
  let assert [found, ..] =
    list.drop(tuple_array.to_list(template.functions), index)
  found
}

// what the first call makes of each function that waits for it, those inside
// another after it
fn on_first_calls(source: String) -> List(FuncTemplate) {
  let assert Ok(#(body, scopes)) =
    parser.parse_script_lazily(source, compile_now: set.new())
  let assert Some(packed) = scopes.unit.packed
  let assert Ok(template) = compiler.compile_script(body, scopes)
  waiting_in(template, packed)
}

fn waiting_in(template: FuncTemplate, packed: BitArray) -> List(FuncTemplate) {
  let own = {
    use op <- list.flat_map(packed_ops.to_list(template.bytecode))
    case op {
      opcode.MakeLazyClosure(record:, ..) -> {
        let assert Ok(function) = lazy.unpack(record)
        let assert Ok(made) = compiler.compile_function_alone(packed, function)
        [made, ..waiting_in(made, packed)]
      }
      _ -> []
    }
  }
  tuple_array.to_list(template.functions)
  |> list.flat_map(waiting_in(_, packed))
  |> list.append(own, _)
}

pub fn a_declaration_compiled_alone_matches_the_whole_compile_test() {
  let source =
    "var seen = 1;
function add(a, b) {
  var inner = function () { return a + b + seen; };
  return inner() + this.x++;
}
"
  assert on_first_calls(source) == [child(whole(source), 0)]
}

pub fn an_expression_compiled_alone_takes_its_captures_as_seeds_test() {
  let source =
    "(function (base) {
  'use strict';
  var count = 0;
  return function next(step) { count += step; return base + count + arguments.length; };
})(1);
"
  // base is never written, so it is held by value; count is in a box
  assert on_first_calls(source) == [child(child(whole(source), 0), 0)]
}

// every kind of node, and what the parser notes about the scopes around it
const bodies = [
  "return [0, 1, 255, 256, 65536, 4294967295, 4294967296, 1.5, 1e300, 1e400, 5e-324, 0x1fn, 0n, 255n, 256n, 65536n, 4294967295n, 4294967296n, 340282366920938463463374607431768211456n, 'text', '', true, false, null, void 0, -0];",
  "return [, a, , ...b, ,];",
  "return { a, b: 1, 'c d': 2, 3: 4, 5n: 6, [a]: 7, ...b, m() {}, get g() { return 1 }, set g(v) {}, async *n() {} };",
  "return a.b[b]?.c?.[a]?.(b, 1)?.d.e(a)(a, b)(a, b, a) + new a(b) + new a;",
  "a = b; a += b; a -= b; a *= b; a /= b; a %= b; a **= b; a <<= b; a >>= b; a >>>= b; a &= b; a |= b; a ^= b; a &&= b; a ||= b; a ??= b;",
  "return [a + b, a - b, a * b, a / b, a % b, a ** b, a === b, a !== b, a == b, a != b, a < b, a > b, a <= b, a >= b, a << b, a >> b, a >>> b, a & b, a | b, a ^ b, a in b, a instanceof b];",
  "return [a && b, a || b, a ?? b, -a, +a, !a, ~a, typeof a, void a, delete a.b, a++, a--, ++a, --b, a ? b : 1, (a, b), (a)];",
  "return `x${a}y${b}z` + `plain` + a`one${b}\\unicode` + a.b`\\u{zz}${1}${2}`;",
  "return [/a+b/gi, new.target, import(a), import(a, b)];",
  "if (a) b(); if (a) { b() } else if (b) a(); else { ; } while (a) a--; do { b-- } while (b); throw a;",
  "for (;;) break; for (var i = 0, n = 1; i < n; i++) ; for (let i = 0; ; ) { () => i; continue } for (a of b) ; for (const [x] of b) () => x; for (a.b in b) ; for (let k in a) () => k;",
  "outer: for (;;) { inner: for (;;) { if (a) continue outer; break inner } break outer } debugger;",
  "switch (a) { case 1: let x = 1; () => x; case b: break; default: function f() {} } return typeof f;",
  "try { a() } catch { b() } try { a() } catch ({ m: [e] }) { let e2 = e; () => e2 } finally { b() } try { a() } finally { }",
  "const { c, d: { e = 1 }, [a]: f, 'g h': g, ...others } = a, [h, , i = 2, ...[j]] = b; return () => c + e + f + g + others + h + i + j;",
  "[a, b.c, ...b] = b; ({ a, b: b.c = 1, ...a } = b);",
  "with (a) { b; var c = 1; b = c }",
  "class C extends a { #p = 1; static s = 2; [b] = 3; static { this.t = 4 } constructor() { super(); this.#p } static m() { return super.m } get x() { return #p in this } set x(v) { this.#p = v } } return class { };",
  "class C extends a { constructor(x) { const f = () => this; super(x); return f } } return C;",
  "function g1() { return b } { function g2() { return a } } let c = 1; c = 2; var d = () => c; return g2;",
  "arguments[0] = 1; return () => arguments.length + a + this.b + new.target;",
  "var arguments; return arguments;",
  "{ let x = a; { let y = x; () => y + x } } var z; for (const q of a) { z = q } return () => z;",
  "const f = () => x + y + z + b; let x = 1; let y; y = 2; y = 3; var z; while (a) z = a--; b = 1; return f;",
  "using x = a; { using y = b; } return () => x;",
  "


a();

  b(
  );
 if (a)
  b();



",
  "'use strict'; 'other'; return this;",
]

pub fn every_kind_of_syntax_compiles_alone_as_it_does_whole_test() {
  use body <- list.each(bodies)
  let source =
    "function f(a, b) { /* long enough to be worth leaving for later, whatever */ "
    <> body
    <> "}"
  let assert [made] = on_first_calls(source)
  assert made == child(whole(source), 0)
}

const functions = [
  "(async (a, b) => { /* long enough to be worth leaving for later */ await a; for await (const c of b) ; await using d = a; })",
  "(a => (a + 1 /* long enough to be worth leaving for later, whatever it is */))",
  "(function* named(a) { /* long enough to be worth leaving for later */ yield; yield a; yield* a; return named })",
  "(async function* () { /* long enough to be worth leaving for later */ yield await 1 })",
  "(function (a, { b, c = a }, [d] = [], ...rest) { /* long enough for later */ var a; let e = 1; return () => a + b + c + d + rest + e })",
  "(function (a = () => b, b) { /* long enough to be worth leaving for later */ var b = 1; function a() { } })",
  "(function (a) { 'use strict'; /* long enough to be worth leaving for later */ a = 1; return () => a + this })",
]

pub fn every_kind_of_function_compiles_alone_as_it_does_whole_test() {
  use source <- list.each(functions)
  // the parens of its own would have it called where it is written
  let source = "var f = " <> string.drop_end(string.drop_start(source, 1), 1)
  let assert [made] = on_first_calls(source)
  assert made == child(whole(source), 0)
}

pub fn counts_and_names_of_any_size_read_back_test() {
  let reads = fn(from: Int) {
    use reads, i <- int.range(from:, to: from + 5000, with: "")
    reads <> "n" <> int.to_string(i) <> ";"
  }
  let items = list.repeat("a", 300) |> string.join(",")
  let last =
    "function last(a) { b("
    <> items
    <> "); ["
    <> items
    <> "]; "
    <> reads(0)
    <> "}"
  // names are numbered as they come, so by the last function the numbers have
  // outgrown two bytes
  let before = {
    use before, i <- int.range(from: 1, to: 15, with: "")
    before <> "function f() { " <> reads(i * 5000) <> "}"
  }
  let assert [made, ..] = list.reverse(on_first_calls(before <> last))
  let text = ast.move_span(made.text, by: -string.byte_size(before))
  assert FuncTemplate(..made, text:) == child(whole(last), 0)
}
