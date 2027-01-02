import arc/bytecode/key.{named}
import arc/compiler
import arc/interp/entry
import arc/parser
import arc/rt/builtins as rt_builtins
import arc/rt/call.{NormalCompletion, ThrowCompletion}
import arc/rt/inspect as rt_inspect
import arc/rt/obj as rt_obj
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type JsVal, HostFnEntry, KStr, StoreMeta, StringKey, classify,
}
import gleam/option.{Some}
import gleam/string
import rt_helpers

fn run_js(source: String) -> Result(Result(JsVal, String), String) {
  run_js_on(rt_builtins.new_agent(rt_helpers.quiet_hooks()), source)
}

fn run_js_on(
  st: Agent,
  source: String,
) -> Result(Result(JsVal, String), String) {
  case parser.parse_script(source) {
    Error(err) -> Error("parse error: " <> parser.error_to_string(err))
    Ok(#(body, scopes)) ->
      case compiler.compile_script(body, scopes) {
        Error(e) -> Error("compile error: " <> string.inspect(e))
        Ok(template) -> {
          case entry.run_script(entry.link(st), template) {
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
  assert string.contains(s, "at inner (script:1)")
  assert string.contains(s, "at outer (script:2)")
  assert string.contains(s, "at script:3")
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
  assert string.contains(sync, "at f (script)\n")
  assert string.contains(gen, "at gen (script)\n")
  assert string.contains(af, "at af (script)\n")
  assert !string.contains(af, "at af (script:4)")
  assert string.contains(af, "at script:4")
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
    == "Error: first|    at make (script:1)"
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

pub fn capture_stack_trace_leaves_out_a_function_test() {
  assert eval_string(
      "function check() { const o = {}; Error.captureStackTrace(o, check); return [o.stack, 1]; }
       function user() { return [check()[0], 1]; }
       user()[0].split('\\n').slice(0, 2).join('|')",
    )
    == "Error|    at user (script:2)"
  // one that isn't running leaves it all in
  assert eval_string(
      "function idle() {}
       function user() { const e = new Error('a'); Error.captureStackTrace(e, idle); return [e.stack, 1]; }
       user()[0].split('\\n').slice(0, 2).join('|')",
    )
    == "Error: a|    at user (script:2)"
}

pub fn an_errors_own_constructors_are_left_out_test() {
  let first_two = fn(source) {
    eval_string("class A extends Error { constructor(m) { super(m); } }
       class B extends A { constructor(m) { super(m); this.own = 1; } }
       class C extends B {}
       class Many extends AggregateError { constructor(m) { super([], m); } }
       function user(make) { const e = make(); return [e.stack, 1]; }
       user(" <> source <> ")[0].split('\\n').slice(0, 3).join('|')")
  }
  let called_by_user = "Error: a|    at script:6|    at user (script:5)"
  assert first_two("() => { const e = new A('a'); return e; }")
    == called_by_user
  assert first_two("() => { const e = new C('a'); return e; }")
    == called_by_user
  assert first_two("() => { const e = new Many('a'); return e; }")
    == "AggregateError: a|    at script:6|    at user (script:5)"
  // the constructor of a class that makes another class's error is shown
  assert first_two(
      "() => { class T { constructor() { this.e = new B('a'); } } return new T().e; }",
    )
    == "Error: a|    at T (script:6)|    at script:6"
  // also where much was called between it and the error
  assert eval_string(
      "function up(n, f) { if (n) up(n - 1, f); else f(); return 1; }
       class A extends Error { constructor() { up(30, () => { super('b'); }); } }
       (function user() { const e = new A(); return [e.stack, 1]; })()[0].split('\\n').slice(0, 2).join('|')",
    )
    == "Error: b|    at user (script:3)"
}

pub fn an_embedder_may_write_the_stack_test() {
  let st = rt_builtins.new_agent(rt_helpers.quiet_hooks())
  // calls what the program left as `write` in the error's own realm
  let hook =
    HostFnEntry(call: fn(st, args, this, _new_target) {
      let assert [global, ..args] = args
      let #(write, st) = rt_obj.get_prop(st, global, StringKey(named("write")))
      let #(value, st) = call.call(st, write, this, args)
      #(Ok(value), st)
    })
  let st =
    rt_store.with_meta(st, StoreMeta(..st.store.meta, stack_hook: Some(hook)))
  let assert Ok(Ok(value)) =
    run_js_on(
      st,
      "let times = 0;
       function write(error, places) {
         times++;
         if (error.message === 'bad') throw new RangeError('no');
         return [error.message, error.stack?.split('\\n')[0], ...places.slice(0, 3)];
       }
       function make(message) { const e = new Error(message); return e; }
       const e = make('first');
       e.message = 'second';
       const seen = [times, e.stack === e.stack, times, ...e.stack];
       try { make('bad').stack } catch (thrown) { seen.push(thrown.message) }
       const o = {};
       Error.captureStackTrace(o);
       seen.push(Array.isArray(o.stack));
       const set = make('set');
       set.stack = undefined;
       seen.push(set.stack === undefined, Object.keys(set).length);
       seen.join()",
    )
  assert classify(value)
    == KStr("0,true,1,second,Error: first,make,script,7,no,true,true,0")
}
