import arc/compiler
import arc/interp/entry
import arc/parser
import arc/rt/builtins as rt_builtins
import arc/rt/call.{NormalCompletion, ThrowCompletion}
import arc/rt/inspect as rt_inspect
import arc/rt/types.{type JsVal, KStr, classify}
import gleam/int
import gleam/list
import gleam/string
import rt_helpers

fn run_js(source: String) -> Result(Result(JsVal, String), String) {
  case parser.parse_script(source) {
    Error(err) -> Error("parse error: " <> parser.error_to_string(err))
    Ok(#(body, scopes)) ->
      case compiler.compile_script(body, scopes) {
        Error(e) -> Error("compile error: " <> string.inspect(e))
        Ok(template) -> {
          let st = rt_builtins.new_agent(rt_helpers.quiet_hooks()) |> entry.link
          case entry.run_script(st, template) {
            #(NormalCompletion(v), _st) -> Ok(Ok(v))
            #(ThrowCompletion(e), st) -> Ok(Error(rt_inspect.describe(st, e)))
          }
        }
      }
  }
}

fn eval_string(source: String) -> String {
  case run_js(source) {
    Ok(Ok(v)) ->
      case classify(v) {
        KStr(s) -> s
        _ ->
          panic as {
            "expected string completion, got " <> string.inspect(classify(v))
          }
      }
    other ->
      panic as { "expected string completion, got " <> string.inspect(other) }
  }
}

pub fn basic_error_stack_header_test() {
  let s = eval_string("new Error('boom').stack")
  assert string.starts_with(s, "Error: boom")
}

pub fn type_error_stack_header_test() {
  let s = eval_string("try { null.x } catch (e) { e.stack }")
  assert string.starts_with(s, "TypeError")
  assert string.contains(s, "at ")
}

pub fn nested_frames_have_lines_test() {
  let src =
    "function inner() { throw new Error('boom'); }\n"
    <> "function outer() { inner(); }\n"
    <> "try { outer(); } catch (e) { e.stack }"
  let s = eval_string(src)
  assert string.starts_with(s, "Error: boom")
  assert string.contains(s, "at inner (script:1:26)")
  assert string.contains(s, "at outer (script:2:20)")
  assert string.contains(s, "at script:3:7")
}

// each piece of code throws, and | is before where V8 says that it did
pub fn errors_say_where_in_the_line_they_came_from_test() {
  [
    "u.|b",
    "o.u.|b.c",
    "u|[k]",
    "o.u |[ k ]",
    "o.|nope(1)",
    "o[k]|(1)",
    "(k)|(1)",
    "|k(1)",
    "o\n  .f\n  .|nope(1,\n  2)",
    "u.x |= 5",
    "u[k] |= 5",
    "|notThere",
    "|notThere()",
    "typeof u.|x",
    "const { |a } = u",
    "const { a: { |b } } = o",
    "const [a] = |u",
    "for (const a of |1) ;",
    "for (const a of o.u.|x) ;",
    "|new k(1)",
    "1, |new o.nope(1)",
    "1n |+ 1",
    "1n\n  /* a comment */ |+ 1",
    "2 + 3 |* 1n",
    "|-Symbol()",
    "`a${|Symbol()}`",
    "1 |in k",
    "k |instanceof u",
    "[...|u]",
    "class A extends |k {}",
    "const c = 1; c |= 2",
    "k|`a`",
    "o.nope|`a`",
    "o.nope?.a.b(1, 2) ?? o.u.|c",
    "switch (1) { case u.|x: }",
    "if (1) { while (u.|x) ; }",
    "throw u.|x",
    "return [1].map((x) =>\n  |k(x))",
    "'漢', '🌐', u.|x",
  ]
  |> list.each(fn(case_) {
    let assert Ok(#(before, after)) = string.split_once(case_, "|")
    let lines = string.split(before, "\n")
    let assert Ok(last) = list.last(lines)
    let column = case lines {
      [_] -> string.length("(() => { ")
      _ -> 0
    }
    // one of the characters before a mark takes two units
    let wide = list.length(string.split(last, "🌐")) - 1
    let place =
      int.to_string(list.length(lines) + 1)
      <> ":"
      <> int.to_string(column + string.length(last) + wide + 1)
    let source =
      "const u = undefined, k = 'zz', o = { u, f() {} }; try {\n(() => { "
      <> before
      <> after
      <> " })(); } catch (e) { e.stack.split('\\n')[1].trim() }"
    assert #(case_, eval_string(source)) == #(case_, "at script:" <> place)
  })
}

pub fn prologue_frame_does_not_inherit_caller_line_test() {
  let run = fn(decl, name) {
    let src =
      "var captured; function g() { captured = new Error('x').stack; }\n"
      <> decl
      <> "\n"
      <> "\n"
      <> name
      <> "(); captured"
    eval_string(src)
  }
  let sync = run("function f(a = g()) {}", "f")
  let gen = run("function* gen(a = g()) {}", "gen")
  let af = run("async function af(a = g()) {}", "af")
  assert string.contains(sync, "at f (script:2:16)\n")
  assert string.contains(gen, "at gen (script:2:19)\n")
  assert string.contains(af, "at af (script:2:23)\n")
  assert string.contains(af, "at script:4:1")
}

pub fn stack_is_non_enumerable_test() {
  let s =
    eval_string(
      "var e = new Error('x'); Object.keys(e).indexOf('stack') === -1 ? 'absent' : 'present'",
    )
  assert s == "absent"
}

pub fn stack_trace_limit_default_test() {
  let s = eval_string("'' + Error.stackTraceLimit")
  assert s == "10"
}

pub fn stack_trace_limit_zero_drops_frames_test() {
  let s = eval_string("Error.stackTraceLimit = 0; new Error('x').stack")
  assert s == "Error: x"
}

pub fn stack_trace_limit_one_keeps_one_frame_test() {
  let src =
    "Error.stackTraceLimit = 1;\n"
    <> "function inner() { return new Error('x').stack; }\n"
    <> "function outer() { return inner(); }\n"
    <> "outer()"
  let s = eval_string(src)
  assert string.contains(s, "at inner")
  assert !string.contains(s, "at outer")
}

pub fn capture_stack_trace_sets_string_test() {
  let s = eval_string("var o = {}; Error.captureStackTrace(o); typeof o.stack")
  assert s == "string"
}

pub fn capture_stack_trace_uses_target_name_message_test() {
  let s =
    eval_string(
      "var o = { name: 'Boom', message: 'kaboom' };"
      <> " Error.captureStackTrace(o); o.stack",
    )
  assert string.starts_with(s, "Boom: kaboom")
}

pub fn capture_stack_trace_non_object_throws_test() {
  let s =
    eval_string(
      "try { Error.captureStackTrace(42); 'no throw' }"
      <> " catch (e) { e instanceof TypeError ? 'TypeError' : 'other' }",
    )
  assert s == "TypeError"
}

pub fn subclass_error_has_stack_test() {
  let src = "class MyError extends Error {}\n" <> "new MyError('boom').stack"
  let s = eval_string(src)
  assert string.contains(s, "boom")
  assert string.contains(s, "at ")
}

// the text is written when stack is read, of the error as it was made
pub fn stack_shows_the_error_as_it_was_made_test() {
  assert eval_string(
      "function make() { return new Error('first'); }
       const e = make();
       e.name = 'Other'; e.message = 'second'; Error.stackTraceLimit = 0;
       e.stack.split('\\n').slice(0, 2).join('|')",
    )
    == "Error: first|    at make (script:1:26)"
  assert eval_string(
      "class MyError extends Error { constructor(m) { super(m); this.name = 'MyError' } }
       MyError.prototype.name = 'Named';
       const e = new MyError('boom');
       MyError.prototype.name = 'Later';
       e.stack.split('\\n')[0]",
    )
    == "Named: boom"
  assert eval_string("const e = new Error(''); e.stack.split('\\n')[0]")
    == "Error"
}

pub fn stack_can_be_replaced_test() {
  assert eval_string(
      "const e = new Error('a'); const before = typeof e.stack; e.stack = 'mine';
       [before, e.stack].join()",
    )
    == "string,mine"
}

pub fn a_builtin_makes_what_new_target_asks_for_test() {
  assert eval_string(
      "class M extends Map { size2() { return this.size * 2 } }
       class E extends TypeError {}
       function F() {} F.prototype = Array.prototype;
       const m = new M([[1, 2]]), e = new E('x');
       [m.size2(), m instanceof M, e instanceof E, e instanceof TypeError,
        Object.getPrototypeOf(Reflect.construct(Map, [], F)) === Array.prototype,
        Object.getPrototypeOf(new Map()) === Map.prototype,
        new Error('y', { cause: 3 }).cause].join()",
    )
    == "2,true,true,true,true,true,3"
}
