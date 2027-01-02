import gleam/list
import gleam/string
import spark/type_stripper.{Problem, strip}

// where there was a type, there are as many spaces
fn strips(pairs: List(#(String, String))) -> Nil {
  use #(typed, plain) <- list.each(pairs)
  assert strip(typed) == Ok(plain)
  assert string.length(typed) == string.length(plain)
}

pub fn types_become_spaces_test() {
  strips([
    #("let a: string = 1", "let a         = 1"),
    #("let a!: T, b: U[] = []", "let a    , b      = []"),
    #(
      "function f(a?: T, ...b: U[]): V {}",
      "function f(a    , ...b     )    {}",
    ),
    #("const f = <T,>(a: T): T => a", "const f =     (a   )    => a"),
    #("a = async <T>(b): Promise<T> => b", "a = async    (b)             => b"),
    #("(x as any) = y!.z! satisfies U", "(x       ) = y .z             "),
    #("try {} catch (e: unknown) {}", "try {} catch (e         ) {}"),
    #("interface A { b: 1 }\nc()", "                    \nc()"),
    #("type A<T> = T extends [infer U] ? U : T", string.repeat(" ", 39)),
    #("declare const a: number; b", "                         b"),
  ])
}

pub fn types_go_from_imports_and_classes_test() {
  strips([
    #("import type A from 'a'", "                      "),
    #("import { type A, b } from 'b'", "import {         b } from 'b'"),
    #("export { a, type B } from 'b'", "export { a,        } from 'b'"),
    #("import type from 'c'", "import type from 'c'"),
    #(
      "class A<T> extends B<T> implements C {}",
      "class A    extends B                 {}",
    ),
    #("class A { private b?: T = 1 }", "class A {         b     = 1 }"),
    #("class A { declare a: T; b }", "class A {               b }"),
    #("class A { f(): void; f(a?) {} }", "class A {            f(a ) {} }"),
    #("class A { [k: string]: any; b }", "class A {                   b }"),
  ])
}

// the same signs mean something else in javascript
pub fn what_only_looks_like_a_type_stays_test() {
  use source <- list.each([
    "a < b > c; a < (b >> c); a<b && c>d",
    "type = 1; type\nFoo = 1; declare\nx; abstract\nclass A {}",
    "a ? (b) : c => d; a ? (b, c) : d",
    "let as = 1, satisfies = as; of: for (as of of) {}",
    "`a: ${b ? `c` : { d: e }}`; /a: <T>/.test('b: U')",
    "class A { type = 1; declare; static() {} get; set }",
    "switch (a) { case b: c; default: d }",
    "({ a: b, c() {}, get d() {}, async: 1, 'e': 2, [f]: 3 })",
  ])
  assert strip(source) == Ok(source)
}

// without it the next line would go on with the one before
pub fn a_semicolon_keeps_lines_apart_test() {
  strips([
    #("let a = b as T\n(c)", "let a = b ;   \n(c)"),
    #("a\ntype B = 1\n[c]", "a\n;         \n[c]"),
    #("class A { a\n public ['b'] }", "class A { a\n ;      ['b'] }"),
    #("if (a) type B = 1", "if (a) ;         "),
  ])
}

pub fn a_wide_character_takes_as_much_room_test() {
  assert strip("let a: 'é→' = 1") == Ok("let a   \u{a0}\u{2002}  = 1")
}

pub fn what_does_something_at_run_time_is_refused_test() {
  use #(source, name) <- list.each([
    #("enum A { B }", "enum"),
    #("namespace A { b() }", "namespace declaration"),
    #("class A { constructor(private b) {} }", "parameter property"),
    #("import a = require('a')", "import equals declaration"),
    #("export = a", "export assignment"),
  ])
  let assert Error(Problem(unsupported: True, message:, line: 1, snippet: _)) =
    strip(source)
  assert message
    == "TypeScript " <> name <> " is not supported in strip-only mode"
}

pub fn a_problem_says_where_it_is_test() {
  assert strip("let a\nlet b: = 1\nlet c\nlet d")
    |> has_snippet(2, "let a\nlet b: = 1\n       ^\nlet c")
  assert strip("a\nenum B {\n  C,\n}\nd")
    |> has_snippet(2, "    a\n  > enum B {\n      C,\n  > }\n    d")
  assert strip("let a = (") |> has_snippet(1, "let a = (")
}

fn has_snippet(stripped, line: Int, snippet: String) -> Bool {
  let assert Error(problem) = stripped
  problem == Problem(..problem, line:, snippet:)
}
