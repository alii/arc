import arc/engine.{Returned}
import arc/hints
import arc/rt/async as rt_async
import arc/rt/types.{KStr, classify}
import gleam/dict
import gleam/option.{Some}
import gleam/string

fn text(source: String) -> String {
  let assert Ok(#(Returned(value), _)) = engine.eval(engine.new(), source)
  let assert KStr(text) = classify(value)
  text
}

fn text_of(function: String) -> String {
  text("String(" <> function <> ")")
}

// enough functions ahead of `source` for its own to wait for their first calls
fn in_a_big_script(source: String) -> String {
  string.repeat(
    "function filler() { return 'é\\\\n😀' + [1, 2, 3].length; }\n",
    1200,
  )
  <> source
}

pub fn a_function_shows_as_it_is_written_test() {
  let shows_itself = fn(function) {
    assert text_of(function) == function
  }
  shows_itself("function /* a */ f ( a , b ) { return a + b /* c */ }")
  shows_itself("function(){}")
  shows_itself("async function  f() { await 1 }")
  shows_itself("function * f() {}")
  shows_itself("async function*f() {}")
  shows_itself("(a, b) => a + b")
  shows_itself("async a => { return 'é😀' }")
  shows_itself("async (a) =>\r\n a")
  shows_itself("class { }")
  shows_itself(
    "class A extends Object { constructor() { super() } static x = 1 }",
  )
}

pub fn what_is_around_a_function_is_not_its_text_test() {
  assert text("  /* a */ function f() { } /* b */ ; String(f)")
    == "function f() { }"
  assert text("var f = ( ( ) => 1 /* in */ ) /* out */ ; f + ''") == "( ) => 1"
  assert text("class A { } ; class B extends A { b() { } } `${B}`")
    == "class B extends A { b() { } }"
}

pub fn a_method_shows_its_name_and_what_goes_before_it_test() {
  let descriptor = fn(object, name, part) {
    text(
      "const o = "
      <> object
      <> "; String(Object.getOwnPropertyDescriptor(o, '"
      <> name
      <> "')."
      <> part
      <> ")",
    )
  }
  assert descriptor("{ a /* b */ ( c ) { } }", "a", "value")
    == "a /* b */ ( c ) { }"
  assert descriptor("{ async * ['a' + 1]() { } }", "a1", "value")
    == "async * ['a' + 1]() { }"
  assert descriptor("{ get a() { return 1 } }", "a", "get")
    == "get a() { return 1 }"
  assert descriptor("{ set 'a b'(c) { } }", "a b", "set") == "set 'a b'(c) { }"
  assert descriptor("class { static /* a */ get b() { } }", "b", "get")
    == "get b() { }"
  assert descriptor("class { static async b() { } }", "b", "value")
    == "async b() { }"
  assert text(
      "class A { #a() { } static b(x) { return x.#a } } `${A.b(new A)}`",
    )
    == "#a() { }"
}

pub fn a_function_made_from_strings_shows_as_one_named_anonymous_test() {
  assert text("String(new Function('a', 'b /* c */', 'return a + b'))")
    == "function anonymous(a,b /* c */\n) {\nreturn a + b\n}"
  assert text("String(Function())") == "function anonymous(\n) {\n\n}"
  assert text("String((async function* () {}).constructor('yield () => 1'))")
    == "async function* anonymous(\n) {\nyield () => 1\n}"
  assert text("String(new Function('return () => 1')())") == "() => 1"
  assert text("typeof new Function('return typeof anonymous')()") == "string"
  assert text("new Function('return typeof anonymous')()") == "undefined"
}

pub fn a_function_in_an_eval_shows_its_text_test() {
  assert text("String(eval('1; (a) => a'))") == "(a) => a"
  assert text("String((0, eval)('1; (a) => a'))") == "(a) => a"
  assert text("(function (b) { return String(eval('() => b')) })(1)")
    == "() => b"
}

pub fn a_builtin_or_bound_function_shows_no_text_test() {
  assert text_of("parseInt") == "function parseInt() { [native code] }"
  assert text_of("function f() {}.bind()") == "function () { [native code] }"
  assert text_of("new Proxy(class { }, {})") == "function () { [native code] }"
}

pub fn a_waiting_function_shows_its_text_before_and_after_its_first_call_test() {
  let inner = "(a, b = () => 2) => { return [() => a, class { c() { } }] }"
  let outer =
    "function outer(x) { const inner = "
    <> inner
    <> "; /* long enough to be worth leaving for the first call to compile */"
    <> " function other() { return 'also long enough to be worth leaving'; }"
    <> " return [inner, ...inner(1), other, inner(1)[1].prototype.c] }"
  let source = in_a_big_script(outer <> "\n const before = String(outer);")
  assert text(source <> "before") == outer
  assert text(source <> "outer(1); String(outer)") == outer
  assert text(source <> "outer(1).join('|')")
    == string.join(
      [
        inner,
        "() => a",
        "class { c() { } }",
        "function other() { return 'also long enough to be worth leaving'; }",
        "c() { }",
      ],
      "|",
    )
}

pub fn a_function_longer_than_a_piece_of_the_kept_text_shows_whole_test() {
  let long =
    "function long() { return ["
    <> string.repeat("'é😀 0123456789',", 9000)
    <> "]; }"
  assert text(in_a_big_script(long <> "String(long)")) == long
}

pub fn a_restored_engine_shows_the_text_test() {
  let assert Ok(#(_, eng)) =
    engine.eval(engine.new(), in_a_big_script("function last() { return 1; }"))
  let assert Ok(saved) = engine.serialize(eng)
  let assert Ok(restored) = engine.deserialize(saved)
  let assert Ok(#(Returned(value), _)) = engine.eval(restored, "String(last)")
  assert classify(value) == KStr("function last() { return 1; }")
}

pub fn a_script_can_keep_its_text_to_itself_test() {
  let source =
    in_a_big_script(
      "function last(a) { /* long enough to be left for its first call */ return (b) => b }; [last, last()].join()",
    )
  let hidden = fn(compile_functions) {
    let assert Ok(#(Returned(value), _, eng)) =
      engine.eval_script(
        engine.new(),
        source,
        called: "hidden.js",
        compile_functions:,
        function_text: engine.TextHidden,
        drain: rt_async.drain,
      )
    assert classify(value)
      == KStr("function last() { [native code] },function () { [native code] }")
    engine.agent(eng).store.meta.unit_sources
  }
  assert hidden(engine.AtLoad) == dict.new()
  let waiting = hidden(engine.OnFirstCall(except: hints.none()))
  let assert [#(_, source)] = dict.to_list(waiting)
  let assert Some(_) = source.packed
  assert source.text == option.None
}
