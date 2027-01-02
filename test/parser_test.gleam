import arc/parser
import arc/parser/ast
import gleam/bit_array
import gleam/int
import gleam/io
import gleam/list
import gleam/result
import gleam/string
import simplifile
import test_runner

// fixtures expecting errors for syntax now valid
const outdated_fail_tests = [
  "98204d734f8c72b3.js",
  "ef81b93cf9bdb4ec.js",
  "a8beb1480f385441.js",
  "79f882da06f88c9f.js",
  "0d5e450f1da8a92a.js",
  "92b6af54adef3624.js",
  "748656edbfb2d0bb.js",
]

// fixtures with the same plain function twice in a block, which Annex B
// (B.3.2.4) allows in sloppy code
const outdated_early_tests = [
  "ec31fa5e521c5df4.js",
  "be7329119eaa3d47.js",
  "1aff49273f3e3a98.js",
  "12a74c60f52a60de.js",
]

fn parse_mode(filename: String) -> parser.ParseMode {
  case string.contains(filename, ".module.") {
    True -> parser.Module
    False -> parser.Script
  }
}

fn pass_test_fn(filename: String, source: String) -> Result(Nil, String) {
  let mode = parse_mode(filename)
  case parser.parse(source, mode) {
    Ok(_) -> Ok(Nil)
    Error(err) -> Error(parser.error_to_string(err))
  }
}

fn fail_test_fn(filename: String, source: String) -> Result(Nil, String) {
  case list.contains(outdated_fail_tests, filename) {
    True -> Ok(Nil)
    False -> {
      let mode = parse_mode(filename)
      case parser.parse(source, mode) {
        Error(_) -> Ok(Nil)
        Ok(_) -> Error("Expected parse error, got success")
      }
    }
  }
}

fn early_test_fn(filename: String, source: String) -> Result(Nil, String) {
  case list.contains(outdated_early_tests, filename) {
    True -> Ok(Nil)
    False -> {
      let mode = parse_mode(filename)
      case parser.parse(source, mode) {
        Error(_) -> Ok(Nil)
        Ok(_) -> Error("Expected early error, got success")
      }
    }
  }
}

pub fn pass_test() {
  run_file_tests("vendor/test262-parser-tests/pass", pass_test_fn)
}

pub fn fail_test() {
  run_file_tests("vendor/test262-parser-tests/fail", fail_test_fn)
}

pub fn early_test() {
  run_file_tests("vendor/test262-parser-tests/early", early_test_fn)
}

fn slice_span(source: String, span: ast.Span) -> Result(String, Nil) {
  let bytes = bit_array.from_string(source)
  let start = ast.span_start(span)
  let end = ast.span_end(span)
  use sliced <- result.try(bit_array.slice(bytes, start, end - start))
  bit_array.to_string(sliced)
}

pub fn import_declaration_span_round_trip_test() {
  let cases = [
    #("import \"mod\";", "import \"mod\""),
    #("import a from \"mod\";", "import a from \"mod\""),
    #("import * as ns from \"mod\";", "import * as ns from \"mod\""),
    #("import { a, b } from \"mod\";", "import { a, b } from \"mod\""),
    #("import a, { b } from \"mod\";", "import a, { b } from \"mod\""),
    #("import a, * as ns from \"mod\";", "import a, * as ns from \"mod\""),
    #("import defer * as ns from \"mod\";", "import defer * as ns from \"mod\""),
    #("const π = 1;\nimport \"m\";", "import \"m\""),
  ]
  let errors =
    list.filter_map(cases, fn(c) {
      let #(src, expected) = c
      case import_decl_span_text(src) {
        Ok(text) if text == expected -> Error(Nil)
        Ok(text) -> Ok(src <> " -> got " <> string.inspect(text))
        Error(reason) -> Ok(src <> " -> " <> reason)
      }
    })
  case errors {
    [] -> Nil
    _ -> {
      list.each(errors, fn(e) { io.println("  FAIL: " <> e) })
      panic as {
        int.to_string(list.length(errors)) <> " span round-trips failed"
      }
    }
  }
}

fn import_decl_span_text(src: String) -> Result(String, String) {
  use #(program, _sb) <- result.try(
    parser.parse(src, parser.Module)
    |> result.map_error(parser.error_to_string),
  )
  let span = case program {
    ast.Module(body) ->
      list.find_map(body, fn(item) {
        case item {
          ast.ImportDeclaration(span:, ..) -> Ok(span)
          _ -> Error(Nil)
        }
      })
    ast.Script(_) -> Error(Nil)
  }
  use span <- result.try(
    span |> result.replace_error("no ImportDeclaration found"),
  )
  slice_span(src, span)
  |> result.replace_error("span slice did not decode as UTF-8")
}

pub fn export_default_span_round_trip_test() {
  let cases = [
    #("export default 1;", "export default 1;"),
    #("export default 1 + 2;", "export default 1 + 2;"),
    #("export default 42", "export default 42"),
    #("export default function () {}", "export default function () {}"),
    #("export default function foo() {}", "export default function foo() {}"),
    #("export default class {}", "export default class {}"),
    #("export default class Foo {}", "export default class Foo {}"),
    #(
      "export default async function () {}",
      "export default async function () {}",
    ),
    #("export default { a: 1 };", "export default { a: 1 };"),
    #("const π = 1;\nexport default π;", "export default π;"),
  ]
  let errors =
    list.filter_map(cases, fn(c) {
      let #(src, expected) = c
      case export_default_span_text(src) {
        Ok(text) if text == expected -> Error(Nil)
        Ok(text) -> Ok(src <> " -> got " <> string.inspect(text))
        Error(reason) -> Ok(src <> " -> " <> reason)
      }
    })
  case errors {
    [] -> Nil
    _ -> {
      list.each(errors, fn(e) { io.println("  FAIL: " <> e) })
      panic as {
        int.to_string(list.length(errors)) <> " span round-trips failed"
      }
    }
  }
}

fn export_default_span_text(src: String) -> Result(String, String) {
  use #(program, _sb) <- result.try(
    parser.parse(src, parser.Module)
    |> result.map_error(parser.error_to_string),
  )
  let span = case program {
    ast.Module(body) ->
      list.find_map(body, fn(item) {
        case item {
          ast.ExportDefaultDeclaration(span:, ..) -> Ok(span)
          _ -> Error(Nil)
        }
      })
    ast.Script(_) -> Error(Nil)
  }
  use span <- result.try(
    span |> result.replace_error("no ExportDefaultDeclaration found"),
  )
  slice_span(src, span)
  |> result.replace_error("span slice did not decode as UTF-8")
}

pub fn binding_span_round_trip_test() {
  let cases = [
    #("import a from \"mod\";", "import", [#("a", "a")]),
    #("import * as ns from \"mod\";", "import", [#("ns", "ns")]),
    #("import { a } from \"mod\";", "import", [#("a", "a")]),
    #("import { a as b } from \"mod\";", "import", [#("b", "b")]),
    #("import x, { a, b as c } from \"mod\";", "import", [
      #("x", "x"),
      #("a", "a"),
      #("c", "c"),
    ]),
    #("import { π } from \"mod\";", "import", [#("π", "π")]),
    #("const a = 1;\nexport { a };", "export", [#("a", "a")]),
    #("const a = 1;\nexport { a as b };", "export", [#("a", "a")]),
    #("const π = 1;\nexport { π };", "export", [#("π", "π")]),
  ]
  let errors =
    list.filter_map(cases, fn(c) {
      let #(src, kind, expected) = c
      case binding_span_texts(src, kind) {
        Ok(got) if got == expected -> Error(Nil)
        Ok(got) -> Ok(src <> " -> got " <> string.inspect(got))
        Error(reason) -> Ok(src <> " -> " <> reason)
      }
    })
  case errors {
    [] -> Nil
    _ -> {
      list.each(errors, fn(e) { io.println("  FAIL: " <> e) })
      panic as {
        int.to_string(list.length(errors)) <> " binding span round-trips failed"
      }
    }
  }
}

fn binding_span_texts(
  src: String,
  kind: String,
) -> Result(List(#(String, String)), String) {
  use #(program, _sb) <- result.try(
    parser.parse(src, parser.Module)
    |> result.map_error(parser.error_to_string),
  )
  let spans = case program, kind {
    ast.Module(body), "import" ->
      list.find_map(body, fn(item) {
        case item {
          ast.ImportDeclaration(specifiers: [_, ..] as specs, ..) ->
            Ok(list.map(specs, import_specifier_binding))
          _ -> Error(Nil)
        }
      })
    ast.Module(body), _ ->
      list.find_map(body, fn(item) {
        case item {
          ast.ExportNamed(specifiers: [_, ..] as specs, ..) ->
            Ok(
              list.map(specs, fn(spec) {
                let ast.ExportSpecifier(local:, local_span:, ..) = spec
                #(local, local_span)
              }),
            )
          _ -> Error(Nil)
        }
      })
    ast.Script(_), _ -> Error(Nil)
  }
  use spans <- result.try(
    spans |> result.replace_error("no declaration with specifiers found"),
  )
  list.try_map(spans, fn(pair) {
    let #(name, span) = pair
    slice_span(src, span)
    |> result.map(fn(text) { #(name, text) })
    |> result.replace_error("binding span did not decode as UTF-8")
  })
}

fn import_specifier_binding(spec: ast.ImportSpecifier) -> #(String, ast.Span) {
  case spec {
    ast.ImportDefaultSpecifier(local:, local_span:) -> #(local, local_span)
    ast.ImportNamespaceSpecifier(local:, local_span:) -> #(local, local_span)
    ast.ImportNamedSpecifier(local:, local_span:, ..) -> #(local, local_span)
  }
}

fn run_file_tests(
  dir: String,
  test_fn: fn(String, String) -> Result(Nil, String),
) {
  case test_runner.list_files(dir) {
    Error(err) -> panic as { "Could not list files in " <> dir <> ": " <> err }
    Ok(files) -> {
      let errors =
        test_runner.run_parallel(files, fn(filename) {
          case simplifile.read(dir <> "/" <> filename) {
            Error(err) -> Error("read error: " <> string.inspect(err))
            Ok(source) -> test_fn(filename, source)
          }
        })
      case errors {
        [] -> Nil
        _ -> {
          list.each(errors, fn(e) {
            let #(file, reason) = e
            io.println("  FAIL: " <> file <> " — " <> reason)
          })
          panic as {
            int.to_string(list.length(errors)) <> " tests failed in " <> dir
          }
        }
      }
    }
  }
}

pub fn method_body_bindings_are_not_params_test() {
  let results = [
    expect_parses(
      "class C { reset() { for (const id of [1]) { id; } for (const id of [2]) { id; } } }",
      parser.Script,
    ),
    expect_parses(
      "function f() { for (const id of [1]) {} for (const id of [2]) {} }",
      parser.Script,
    ),
    expect_dup_param("class C { m(id, id) {} }", parser.Script),
    expect_dup_param("function f(id, id) { return id; }", parser.Module),
  ]
  let errors =
    list.filter_map(results, fn(r) {
      case r {
        Ok(Nil) -> Error(Nil)
        Error(reason) -> Ok(reason)
      }
    })
  case errors {
    [] -> Nil
    _ -> {
      list.each(errors, fn(e) { io.println("  FAIL: " <> e) })
      panic as {
        int.to_string(list.length(errors))
        <> " method-body-binding cases failed"
      }
    }
  }
}

pub fn committed_point_parse_errors_test() {
  let results = [
    expect_parse_error("class A extends", parser.Script),
    expect_parse_error("class A extends {#x} {}", parser.Script),
    expect_parse_error("class A extends (oops {}", parser.Script),
    expect_parse_error("let [x = ] = y;", parser.Script),
    expect_parse_error("let {x = } = y;", parser.Script),
    expect_parse_error("function f(a = ) {}", parser.Script),
    expect_parse_error("for (var a = 1,;;) {}", parser.Script),
    expect_parse_error("var a = 1,", parser.Script),
    expect_parses("class A extends B {}", parser.Script),
    expect_parses("let [x = 1] = y;", parser.Script),
    expect_parses("for (var a = 1, b = 2;;) {}", parser.Script),
  ]
  let errors =
    list.filter_map(results, fn(r) {
      case r {
        Ok(Nil) -> Error(Nil)
        Error(reason) -> Ok(reason)
      }
    })
  case errors {
    [] -> Nil
    _ -> {
      list.each(errors, fn(e) { io.println("  FAIL: " <> e) })
      panic as {
        int.to_string(list.length(errors))
        <> " committed-point parse-error cases failed"
      }
    }
  }
}

pub fn regex_literal_resyncs_token_stream_test() {
  let results = [
    expect_parses("s.replace(/'/g, \"\\\\'\");", parser.Script),
    expect_parses("s.replace(/`/g, \"x\"); var t = `q`;", parser.Script),
    expect_parses("`${s.replace(/'/g, \"\\\\'\")}`;", parser.Script),
    expect_parses("`[${s.replace(/'/g, \"\\\\'\")}]`;", parser.Script),
    expect_parses("`${a / b} ${(a) / [1][0]}`;", parser.Script),
    expect_parses("`${i++ / 2} ${j / 3}`;", parser.Script),
    expect_parses("`${i-- / 2} ${j / 3}`;", parser.Script),
    expect_parses("`${typeof /'/}`;", parser.Script),
    expect_parses(
      "`${s.replace(/x/g, \"y\")}`;\nvar a = 1;\nvar b = 2;\nvar c = 3;\n"
        <> "var d = 4;\nvar e = 5;\nconsole.log(a, b, c, d, e);",
      parser.Script,
    ),
    expect_parses("`${o.in / 2} ${x / 3}`;", parser.Script),
    // phantom comment from a regex body forces a re-lex
    expect_parses("var r = s.split(/\\//); f(r);", parser.Script),
    expect_parses(
      "var r = s.split(/[/*]/);\nf(r);\ng(); /* trailing */",
      parser.Script,
    ),
    expect_parses("`${q /* don't } panic */ + 1}`;", parser.Script),
    expect_parses("`${q + // it's fine\n 2}`;", parser.Script),
    expect_parses("`${s.replace(/* sep */ /'/g, \"#\")}`;", parser.Script),
  ]
  let errors =
    list.filter_map(results, fn(r) {
      case r {
        Ok(Nil) -> Error(Nil)
        Error(reason) -> Ok(reason)
      }
    })
  case errors {
    [] -> Nil
    _ -> {
      list.each(errors, fn(e) { io.println("  FAIL: " <> e) })
      panic as {
        int.to_string(list.length(errors)) <> " regex token-resync cases failed"
      }
    }
  }
}

pub fn lazy_lexer_error_reporting_test() {
  let results = [
    expect_parse_error_containing("var x = 0x;", parser.Script, "illegal token"),
    expect_parse_error_containing(
      "x\n/*",
      parser.Script,
      "Unterminated block comment",
    ),
    expect_parse_error_containing(
      "x /*",
      parser.Script,
      "Unterminated block comment",
    ),
    expect_parse_error_containing(
      "var o = { /*",
      parser.Script,
      "Unterminated block comment",
    ),
    expect_parse_error_containing(
      "a . /*",
      parser.Script,
      "Unterminated block comment",
    ),
    expect_parses("x = /0x/;", parser.Script),
    expect_parses("var m = \"s\".match(/\"\\x\"/);", parser.Script),
    expect_parses("var t = `${a} /* ${b}`;", parser.Script),
  ]
  let errors =
    list.filter_map(results, fn(r) {
      case r {
        Ok(Nil) -> Error(Nil)
        Error(reason) -> Ok(reason)
      }
    })
  case errors {
    [] -> Nil
    _ -> {
      list.each(errors, fn(e) { io.println("  FAIL: " <> e) })
      panic as {
        int.to_string(list.length(errors)) <> " lazy lexer-error cases failed"
      }
    }
  }
}

fn expect_parses(src: String, mode: parser.ParseMode) -> Result(Nil, String) {
  case parser.parse(src, mode) {
    Ok(_) -> Ok(Nil)
    Error(err) -> Error(src <> " -> " <> parser.error_to_string(err))
  }
}

fn expect_parse_error(
  src: String,
  mode: parser.ParseMode,
) -> Result(Nil, String) {
  case parser.parse(src, mode) {
    Ok(_) -> Error(src <> " -> parsed; expected a SyntaxError")
    Error(_) -> Ok(Nil)
  }
}

fn expect_dup_param(
  src: String,
  mode: parser.ParseMode,
) -> Result(Nil, String) {
  expect_parse_error_containing(src, mode, "Duplicate parameter")
}

fn expect_parse_error_containing(
  src: String,
  mode: parser.ParseMode,
  needle: String,
) -> Result(Nil, String) {
  case parser.parse(src, mode) {
    Ok(_) -> Error(src <> " -> parsed; expected: " <> needle)
    Error(err) -> {
      let msg = parser.error_to_string(err)
      case string.contains(msg, needle) {
        True -> Ok(Nil)
        False -> Error(src <> " -> wrong error: " <> msg)
      }
    }
  }
}

pub fn continue_label_must_denote_iteration_statement_test() {
  let non_iteration = "does not denote an iteration statement"
  let results = [
    expect_parse_error_containing(
      "while (1) { x: { continue x; } }",
      parser.Script,
      non_iteration,
    ),
    expect_parse_error_containing(
      "do { x: { continue x; } } while (0);",
      parser.Script,
      non_iteration,
    ),
    expect_parse_error_containing(
      "x: while (1) { y: { continue y; } }",
      parser.Script,
      non_iteration,
    ),
    expect_parse_error_containing(
      "a: switch (1) { default: while (1) { continue a; } }",
      parser.Script,
      non_iteration,
    ),
    expect_parses("x: { break x; }", parser.Script),
    expect_parses("while (1) { x: { break x; } }", parser.Script),
    expect_parses("a: while (1) { continue a; }", parser.Script),
    expect_parses("a: b: while (1) { continue a; }", parser.Script),
    expect_parses("a: b: c: for (;;) { continue b; }", parser.Script),
    expect_parses("a: b: do { continue a; } while (0);", parser.Script),
    expect_parses("a: for (x in {}) { continue a; }", parser.Script),
    expect_parses("a: while (1) { b: { continue a; } }", parser.Script),
    expect_parse_error_containing(
      "a: a: while (1) {}",
      parser.Script,
      "Duplicate label",
    ),
    expect_parse_error_containing(
      "a: b: a: while (1) {}",
      parser.Script,
      "Duplicate label",
    ),
    expect_parse_error_containing(
      "a: { a: ; }",
      parser.Script,
      "Duplicate label",
    ),
    expect_parse_error_containing(
      "while (1) { continue nope; }",
      parser.Script,
      "Undefined label",
    ),
  ]
  let errors =
    list.filter_map(results, fn(r) {
      case r {
        Ok(Nil) -> Error(Nil)
        Error(reason) -> Ok(reason)
      }
    })
  case errors {
    [] -> Nil
    _ -> {
      list.each(errors, fn(e) { io.println("  FAIL: " <> e) })
      panic as {
        int.to_string(list.length(errors)) <> " continue-label cases failed"
      }
    }
  }
}

fn report(results: List(Result(Nil, String)), label: String) -> Nil {
  let errors =
    list.filter_map(results, fn(r) {
      case r {
        Ok(Nil) -> Error(Nil)
        Error(reason) -> Ok(reason)
      }
    })
  case errors {
    [] -> Nil
    _ -> {
      list.each(errors, fn(e) { io.println("  FAIL: " <> e) })
      panic as { int.to_string(list.length(errors)) <> " " <> label }
    }
  }
}

pub fn function_boundary_resets_param_state_test() {
  [
    expect_parses("function f({a}) { x => {\"use strict\"} }", parser.Script),
    expect_parses("function f({a}) { (x) => {\"use strict\"} }", parser.Script),
    expect_parses("try{}catch({a}){ x => {\"use strict\"} }", parser.Script),
    expect_parses(
      "function f({a}) { function g(){\"use strict\"} }",
      parser.Script,
    ),
    expect_parses("function f(eval) { x => {\"use strict\"} }", parser.Script),
    expect_parse_error_containing(
      "function f({a}) { \"use strict\" }",
      parser.Script,
      "use strict",
    ),
    expect_parses(
      "function eval() { function g(){\"use strict\"} }",
      parser.Script,
    ),
    expect_parse_error(
      "function g() { function eval(){\"use strict\"} }",
      parser.Script,
    ),
  ]
  |> report("function-boundary param-state cases failed")
}

pub fn arrow_preserves_enclosing_cover_grammar_errors_test() {
  [
    expect_parse_error("({a = 1}, () => {});", parser.Script),
    expect_parse_error("({a = 1}) => {}, ({a = 1})", parser.Script),
    expect_parse_error("[{a = 1}, () => {}];", parser.Script),
    expect_parse_error(
      "({__proto__: a, __proto__: b}, () => {});",
      parser.Script,
    ),
    expect_parses("({a = 1}) => {};", parser.Script),
    expect_parses("({__proto__: a, __proto__: b}) => {};", parser.Script),
    expect_parses("({a = 1} = b);", parser.Script),
    expect_parses("({__proto__: a, __proto__: b} = c);", parser.Script),
    expect_parse_error("() => ({a = 1});", parser.Script),
    expect_parse_error("() => ({__proto__: 1, __proto__: 2});", parser.Script),
    expect_parse_error("x = () => ({a = 1});", parser.Script),
    expect_parse_error("function f(x = {a = 1}) {}", parser.Script),
    expect_parse_error("(function(x = {a = 1}) {});", parser.Script),
    expect_parse_error("class C { m(x = {a = 1}) {} }", parser.Script),
    expect_parse_error("var o = { set x(v = {a = 1}) {} };", parser.Script),
    expect_parse_error(
      "function f(x = {__proto__: 1, __proto__: 2}) {}",
      parser.Script,
    ),
    expect_parses("function f(x = {a: 1}) {}", parser.Script),
    expect_parses("var o = { set x(v = 1) {} };", parser.Script),
    expect_parses("(x = {a: 1}) => {};", parser.Script),
    expect_parse_error("function f() { return {a = 1}; }", parser.Script),
    expect_parse_error(
      "function f() { return {__proto__: 1, __proto__: 2}; }",
      parser.Script,
    ),
    expect_parse_error("function f() { throw {a = 1}; }", parser.Script),
    expect_parse_error("function f() { var x = {a = 1}; }", parser.Script),
    expect_parse_error("function f() { if ({a = 1}) {} }", parser.Script),
    expect_parse_error("class C { m() { return {a = 1}; } }", parser.Script),
    expect_parse_error("(() => { return {a = 1}; });", parser.Script),
    expect_parse_error("class C { static { ({a = 1}); } }", parser.Script),
    expect_parse_error("throw {a = 1};", parser.Script),
    expect_parse_error("var x = {a = 1};", parser.Script),
    expect_parse_error("var x = {__proto__: 1, __proto__: 2};", parser.Script),
    expect_parses("var x = {a: 1};", parser.Script),
    expect_parses("var {a = 1} = b;", parser.Script),
    expect_parses("function f() { return {a: 1}; }", parser.Script),
    expect_parses("function f() { var {a = 1} = b; }", parser.Script),
    expect_parses("function f() { return ({a = 1} = b); }", parser.Script),
    expect_parses("function f() { return ({a = 1}) => a; }", parser.Script),
  ]
  |> report("cover-grammar boundary cases failed")
}

pub fn for_head_no_in_stops_at_function_boundary_test() {
  [
    expect_parses(
      "for (let x = function(){ return 'a' in {} };;) break;",
      parser.Script,
    ),
    expect_parses(
      "for (let x = { get f() { return 'a' in {} } };;) break;",
      parser.Script,
    ),
    expect_parses(
      "for (let x = class { m(){ return 'a' in {} } };;) break;",
      parser.Script,
    ),
    expect_parses("for (let x = () => { 'a' in {} };;) break;", parser.Script),
    expect_parses(
      "for (var x = class { f = 'a' in {} };;) break;",
      parser.Script,
    ),
    expect_parses(
      "for (var x = class { static f = 'a' in {} };;) break;",
      parser.Script,
    ),
    expect_parses("for (var x = 0 ? 'a' in {} : 1;;) break;", parser.Script),
    expect_parse_error(
      "for (var x = 0 ? 1 : 'a' in {};;) break;",
      parser.Script,
    ),
    expect_parse_error("for (var x = 1, y = 'a' in {};;) break;", parser.Script),
    expect_parse_error("for (let x = 1, y = 'a' in {};;) break;", parser.Script),
    expect_parse_error("for (var x, y = 'a' in {};;) break;", parser.Script),
    expect_parses("for (let f = (a = 'a' in {}) => a;;) break;", parser.Script),
    expect_parses(
      "for (let f = function(a = 'a' in {}){};;) break;",
      parser.Script,
    ),
    expect_parse_error("for (let f = a => 'a' in {};;) break;", parser.Script),
    expect_parse_error("for (let f = () => 'a' in {};;) break;", parser.Script),
    expect_parses("let f = a => 'a' in {};", parser.Script),
    expect_parses("for (var x = ('a' in {});;) break;", parser.Script),
    expect_parses("for (var x = ['a' in {}];;) break;", parser.Script),
    expect_parses("for (var x = f('a' in {});;) break;", parser.Script),
    expect_parses("for (var x = {}['a' in {}];;) break;", parser.Script),
    expect_parses("for (var x = `${'a' in {}}`;;) break;", parser.Script),
    expect_parses("for (var x = import('a' in {});;) break;", parser.Script),
    expect_parse_error("for (var x = ('a') in {};;) break;", parser.Script),
    expect_parse_error(
      "for (var x = function(){ 'a' in {} } in {};;) break;",
      parser.Script,
    ),
  ]
  |> report("for-head [In] boundary cases failed")
}

// §13.2.5, §15.4: a getter or setter is neither async nor a generator
pub fn an_accessor_is_neither_async_nor_a_generator_test() {
  list.each(
    [
      "({ async get x() {} })",
      "({ async set x(v) {} })",
      "({ get *x() {} })",
      "({ set *x(v) {} })",
      "class A { async get x() {} }",
      "class A { static async set x(v) {} }",
      "class A { get *x() {} }",
    ],
    fn(src) {
      let assert Error(_) = parser.parse(src, parser.Script)
        as "an async or generator accessor parsed"
    },
  )
  // get, set and async are still names where they are not prefixes
  let assert Ok(Nil) =
    expect_parses(
      "({ get x() {}, set x(v) {}, async m() {}, *g() {}, async *ag() {}, get() {}, set() {}, async() {}, get async() {} });
       class A { get x() {} static set x(v) {} async m() {} *g() {} async *ag() {} get() {} set() {} async() {} static get async() {} }",
      parser.Script,
    )
}

// what `=`, `++`, `--` and for-of can put a value in
pub fn assignment_targets_test() {
  let strict = fn(src) { "'use strict'; " <> src }
  let parses = [
    "a = b = c",
    "(a) = 1",
    "((a.b)) = 1",
    "a[b, c] = 1",
    "f().x = 1",
    "function f() { new.target.x = 1 }",
    "a ? b : c = 1",
    "(a, b).c = 1",
    "x => x = 1",
    "[a.b, c[d]] = e",
    "[(a), (b.c)] = d",
    "[a = b = c] = d",
    "({ a: (b), c: d.e } = f)",
    "({ a = 1 } = b)",
    "for ((a) of b) ;",
    "for (a.b of c) ;",
    "for ([a, b = 1] of c) ;",
    strict("arguments.length++"),
    strict("arguments[0] = 1"),
    strict("eval.x--"),
    strict("a[arguments]++"),
  ]
  // sloppy web code may assign to a call, which throws when it runs
  let parses_in_sloppy_code = ["f() = 1", "[1]() = 1", "f()++"]
  let refused = [
    "1 = 1",
    "a + b = 1",
    "-a = 1",
    "a++ = 1",
    "++a++",
    "(a = b) = 1",
    "(a, b) = 1",
    "a?.b = 1",
    "a?.b++",
    "this = 1",
    "function f() { new.target = 1 }",
    "new f = 1",
    "/re/ = 1",
    "`a` = 1",
    "`${a.b}` = 1",
    "[a] + 1 = 2",
    "[a]++",
    "([a]) = 1",
    "({ a }) = 1",
    "{ ({ a }) => 1 } = 1",
    "(x => x) = 1",
    "(function () { a }) = 1",
    "(class { b = a }) = 1",
    "!function () { a }++",
    "function* g() { (yield a) = 1 }",
    "async () => { (await a) = 1 }",
    "[a += b = 1] = t",
    "[...[a] = []] = b",
    "f = {}?.a = 1",
    "[[a]?.b] = c",
    "[a + 1] = b",
    "[([a])] = b",
    "({ a: 1 } = b)",
    "({ a: (b = 1) } = c)",
    "for ([a] + 1 of x) ;",
    "for (a + b of c) ;",
    "for ((a = b) of c) ;",
    strict("eval = 1"),
    strict("(arguments)++"),
    strict("[eval] = a"),
    strict("({ arguments } = a)"),
    strict("f() = 1"),
  ]
  list.flatten([
    list.map(parses, expect_parses(_, parser.Script)),
    list.map(parses_in_sloppy_code, expect_parses(_, parser.Script)),
    list.map(parses_in_sloppy_code, fn(src) {
      expect_parse_error(strict(src), parser.Script)
    }),
    list.map(refused, expect_parse_error(_, parser.Script)),
  ])
  |> report("assignment target cases failed")
}

// §14.3.1.1: only what a let or const declares may not be called let
pub fn let_as_a_name_test() {
  [
    expect_parses("let x = let => 1", parser.Script),
    expect_parses("let x = (let) => 1", parser.Script),
    expect_parses("let x = function let() {}", parser.Script),
    expect_parses("const { a = let => 1 } = {}", parser.Script),
    expect_parses("var let = 1", parser.Script),
    expect_parse_error("let let = 1", parser.Script),
    expect_parse_error("const [let] = 1", parser.Script),
    expect_parse_error("let { a: let } = 1", parser.Script),
    expect_parse_error("class let {}", parser.Script),
    expect_parse_error("'use strict'; let x = let => 1", parser.Script),
  ]
  |> report("let as a name cases failed")
}

pub fn member_chain_after_new_test() {
  [
    expect_parses("new a[b].c(d)", parser.Script),
    expect_parses("new a.b", parser.Script),
    expect_parses("new (a())[b]", parser.Script),
    expect_parse_error("new a\n[b, c, ]", parser.Script),
    expect_parse_error("new a\n[...b]", parser.Script),
    expect_parse_error("new a.]", parser.Script),
    expect_parse_error("new a?.b()", parser.Script),
  ]
  |> report("member chains after new failed")
}

pub fn a_private_name_is_no_binding_test() {
  [
    expect_parse_error("let #x = 1", parser.Script),
    expect_parse_error("#x: 1", parser.Script),
    expect_parse_error("#x => 1", parser.Script),
    expect_parse_error("(#x) => 1", parser.Script),
    expect_parse_error("function #x() {}", parser.Script),
    expect_parse_error("class #x {}", parser.Script),
    expect_parse_error("#x in a", parser.Script),
    expect_parse_error("class A { #x; f() { return #x } }", parser.Script),
    expect_parses("class A { #x; f(a) { return #x in a } }", parser.Script),
  ]
  |> report("private name cases failed")
}

// whether parens hold the parameters of an arrow function is settled by the
// token after the `)`, and finding that one takes reading what is between them
pub fn parens_before_an_arrow_test() {
  let params = [
    "",
    "a, { b: { c }, 'd': e, 1: f, [g]: h, ...i }, [j, , k, ...l], ...[m]",
    "async, of, get, set, let, yield, await, from, as, static",
    "a = /[)]/, b = /\\)/g",
    "a = `${(b) => `)`}`, c",
    "a = `x${1})${2}(`",
    "a = b / c, d = (e / f)",
    "a = {} / 1, b = (c, d) => 1",
    "a = [1] / (c), d = (e) => 1",
    "a = b++ / (c), d = (e) => 1",
    "a = x.return / 2, b = (c) => 1",
    "a = function () { if (x) /[)]/.y }, b",
    "a = function () { return /[(]/ }, b",
    "a = () => { b(); { } /[)]/ }, c",
    "a = typeof /[)]/, b",
    "a = (b) => { return (c) => { (d, e) } }, f",
    "a = class { [(b)]() {} x = (c) => 1 }, d",
    "a = (b = (c = (d, e) => 1) => 2) => 3",
  ]
  let no_params = [
    "a b",
    "a: b",
    "1",
    "a, 1",
    "a.b",
    "...a, b",
    "(a)",
    "{ a: 1 }",
  ]
  list.flatten([
    list.map(params, fn(params) {
      expect_parses("f = (" <> params <> ") => 1", parser.Script)
    }),
    list.map(params, fn(params) {
      expect_parses("f = (x, y = (" <> params <> ") => 1) => 1", parser.Script)
    }),
    list.map(no_params, fn(params) {
      expect_parse_error("f = (" <> params <> ") => 1", parser.Script)
    }),
    [
      expect_parses("(a = (b, c), d = (e) => (f, g), (h, i))", parser.Script),
      expect_parses("async(a = async (b, c), (d))", parser.Script),
      expect_parse_error("(a, b)\n=> 1", parser.Script),
      expect_parse_error("(a = (b)\n=> 1, c)", parser.Script),
    ],
  ])
  |> report("arrow parameter cases failed")
}

// each of these took twice as long for every level when a guess about what is
// in the parens was made by parsing them
pub fn deep_nesting_is_parsed_once_test() {
  let nested = fn(open, close) {
    string.repeat(open, 200) <> "x" <> string.repeat(close, 200)
  }
  [
    expect_parses(nested("(", ")"), parser.Script),
    expect_parses(nested("(a = ", ")"), parser.Script),
    expect_parses(nested("([a = ", "])"), parser.Script),
    expect_parses(nested("({ a: ", "})"), parser.Script),
    expect_parses(nested("async(a = ", ")"), parser.Script),
    expect_parses(nested("f((a, b = ", "))"), parser.Script),
    expect_parses(nested("(a = function () { (b = ", ") })"), parser.Script),
    expect_parses(nested("(a = ", ") => 1"), parser.Script),
  ]
  |> report("deeply nested cases failed")
}
