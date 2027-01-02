import arc/bytecode/key.{named}
import arc/compiler
import arc/host_hooks
import arc/interp/entry
import arc/module
import arc/module/loader
import arc/parser
import arc/rt/async as rt_async
import arc/rt/builtins as rt_builtins
import arc/rt/bytecode.{type FuncTemplate}
import arc/rt/call.{NormalCompletion, ThrowCompletion} as rt_call
import arc/rt/inspect as rt_inspect
import arc/rt/obj as rt_obj
import arc/rt/types.{
  type Agent, type JsVal, type JsValKind, JFloat, JNan, JNegInf, JPosInf, KBool,
  KHandle, KNull, KNum, KStr, KUndef, PromiseFulfilled, PromisePending,
  PromiseRejected, mk_int, mk_object, mk_undefined,
}
import gleam/dict
import gleam/list
import gleam/option.{None, Some}
import gleam/result
import gleam/string
import rt_helpers

fn agent() -> Agent {
  rt_builtins.new_agent(host_hooks.default()) |> entry.link
}

fn classify_outcome(
  completion: rt_call.Completion(JsVal),
) -> Result(JsValKind, JsValKind) {
  case completion {
    NormalCompletion(v) -> Ok(rt_helpers.classify(v))
    ThrowCompletion(e) -> Error(rt_helpers.classify(e))
  }
}

fn completion_value(completion: rt_call.Completion(JsVal)) -> JsVal {
  case completion {
    NormalCompletion(v) -> v
    ThrowCompletion(e) -> e
  }
}

fn render(st: Agent, val: JsValKind) -> String {
  case val {
    KHandle(h) -> rt_inspect.format_error(st, mk_object(h))
    _ -> string.inspect(val)
  }
}

fn run_template(
  st: Agent,
  template: FuncTemplate,
) -> #(Result(JsValKind, JsValKind), Agent) {
  let #(completion, st) = entry.run_script(st, template)
  let st = rt_helpers.end_turn(st, [completion_value(completion)])
  #(classify_outcome(completion), st)
}

fn run_js(
  source: String,
) -> Result(#(Result(JsValKind, JsValKind), Agent), String) {
  case parser.parse_script(source) {
    Error(err) -> Error("parse error: " <> parser.error_to_string(err))
    Ok(#(body, scopes)) ->
      case compiler.compile_script(body, scopes) {
        Error(err) -> Error("compile error: " <> compiler.error_message(err))
        Ok(template) -> Ok(run_template(agent(), template))
      }
  }
}

fn promise_settlement(
  st: Agent,
  val: JsValKind,
) -> option.Option(Result(JsValKind, JsValKind)) {
  use h <- option.then(case val {
    KHandle(h) -> Some(h)
    _ -> None
  })
  use promise <- option.then(rt_async.as_promise(st, mk_object(h)))
  case rt_async.promise_data(st, promise).state {
    PromiseFulfilled(v) -> Some(Ok(rt_helpers.classify(v)))
    PromiseRejected(r) -> Some(Error(rt_helpers.classify(r)))
    PromisePending(..) -> None
  }
}

fn assert_promise_settles(
  source: String,
  expected: Result(JsValKind, JsValKind),
  label: String,
) -> Nil {
  case run_js(source) {
    Ok(#(Ok(val), st)) ->
      case promise_settlement(st, val) {
        Some(settled) -> {
          assert settled == expected
        }
        None ->
          panic as {
            "expected "
            <> label
            <> " promise, got: "
            <> string.inspect(val)
            <> " for: "
            <> source
          }
      }
    Ok(#(Error(val), _)) ->
      panic as {
        "expected a normal completion, got throw("
        <> string.inspect(val)
        <> ") for: "
        <> source
      }
    Error(err) -> panic as { "error for: " <> source <> " — " <> err }
  }
}

fn assert_promise_resolves(source: String, expected: JsValKind) -> Nil {
  assert_promise_settles(source, Ok(expected), "fulfilled")
}

fn assert_promise_rejects(source: String, expected: JsValKind) -> Nil {
  assert_promise_settles(source, Error(expected), "rejected")
}

fn assert_normal(source: String, expected: JsValKind) -> Nil {
  case run_js(source) {
    Ok(#(Ok(val), _)) -> {
      assert val == expected
    }
    Ok(#(Error(_), _)) ->
      panic as { "expected a normal completion, got a throw for: " <> source }
    Error(err) -> panic as { "error for: " <> source <> " — " <> err }
  }
}

fn assert_normal_number(source: String, expected: Float) -> Nil {
  assert_normal(source, KNum(JFloat(expected)))
}

fn assert_thrown(source: String) -> Nil {
  case run_js(source) {
    Ok(#(Error(_), _)) -> Nil
    Ok(#(Ok(val), _)) ->
      panic as {
        "expected a throw, got normal completion("
        <> string.inspect(val)
        <> ") for: "
        <> source
      }
    Error(err) -> panic as { "error for: " <> source <> " — " <> err }
  }
}

fn assert_parse_error(source: String) -> Nil {
  case parser.parse(source, parser.Script) {
    Error(_parse_err) -> Nil
    Ok(#(_ast, _sb)) ->
      panic as { "expected parse error, parsed successfully: " <> source }
  }
}

pub fn number_literal_test() -> Nil {
  assert_normal_number("42", 42.0)
}

pub fn string_literal_test() -> Nil {
  assert_normal("\"hello\"", KStr("hello"))
}

pub fn boolean_true_test() -> Nil {
  assert_normal("true", KBool(True))
}

pub fn boolean_false_test() -> Nil {
  assert_normal("false", KBool(False))
}

pub fn null_literal_test() -> Nil {
  assert_normal("null", KNull)
}

pub fn undefined_literal_test() -> Nil {
  assert_normal("undefined", KUndef)
}

pub fn addition_test() -> Nil {
  assert_normal_number("1 + 2", 3.0)
}

pub fn subtraction_test() -> Nil {
  assert_normal_number("10 - 3", 7.0)
}

pub fn multiplication_test() -> Nil {
  assert_normal_number("4 * 5", 20.0)
}

pub fn division_test() -> Nil {
  assert_normal_number("15 / 3", 5.0)
}

pub fn modulo_test() -> Nil {
  assert_normal_number("10 % 3", 1.0)
}

pub fn comparison_less_than_test() -> Nil {
  assert_normal("1 < 2", KBool(True))
}

pub fn comparison_greater_than_test() -> Nil {
  assert_normal("2 > 1", KBool(True))
}

pub fn strict_equal_test() -> Nil {
  assert_normal("1 === 1", KBool(True))
}

pub fn strict_not_equal_test() -> Nil {
  assert_normal("1 !== 2", KBool(True))
}

pub fn string_concat_test() -> Nil {
  assert_normal("\"hello\" + \" world\"", KStr("hello world"))
}

pub fn nested_arithmetic_test() -> Nil {
  assert_normal_number("(1 + 2) * (3 + 4)", 21.0)
}

pub fn negate_test() -> Nil {
  assert_normal_number("-5", -5.0)
}

pub fn logical_not_test() -> Nil {
  assert_normal("!true", KBool(False))
}

pub fn unary_plus_test() -> Nil {
  assert_normal_number("+42", 42.0)
}

pub fn void_test() -> Nil {
  assert_normal("void 0", KUndef)
}

pub fn var_declaration_test() -> Nil {
  assert_normal_number("var x = 10; x", 10.0)
}

pub fn var_reassignment_test() -> Nil {
  assert_normal_number("var x = 1; x = 5; x", 5.0)
}

pub fn multiple_vars_test() -> Nil {
  assert_normal_number("var x = 1; var y = 2; x + y", 3.0)
}

pub fn let_declaration_test() -> Nil {
  assert_normal_number("let x = 42; x", 42.0)
}

pub fn const_declaration_test() -> Nil {
  assert_normal_number("const x = 99; x", 99.0)
}

pub fn compound_assignment_test() -> Nil {
  assert_normal_number("var x = 10; x += 5; x", 15.0)
}

pub fn var_no_init_test() -> Nil {
  assert_normal("var x; x", KUndef)
}

pub fn if_true_test() -> Nil {
  assert_normal_number("var x = 0; if (true) { x = 1; } x", 1.0)
}

pub fn if_false_test() -> Nil {
  assert_normal_number("var x = 0; if (false) { x = 1; } x", 0.0)
}

pub fn if_else_test() -> Nil {
  assert_normal_number("var x; if (true) { x = 1; } else { x = 2; } x", 1.0)
}

pub fn if_else_false_test() -> Nil {
  assert_normal_number("var x; if (false) { x = 1; } else { x = 2; } x", 2.0)
}

pub fn while_loop_test() -> Nil {
  assert_normal_number("var i = 0; while (i < 5) { i = i + 1; } i", 5.0)
}

pub fn for_loop_test() -> Nil {
  assert_normal_number(
    "var sum = 0; for (var i = 0; i < 5; i = i + 1) { sum = sum + i; } sum",
    10.0,
  )
}

pub fn do_while_test() -> Nil {
  assert_normal_number("var i = 0; do { i = i + 1; } while (i < 3); i", 3.0)
}

pub fn break_test() -> Nil {
  assert_normal_number(
    "var i = 0; while (true) { if (i === 5) { break; } i = i + 1; } i",
    5.0,
  )
}

pub fn continue_test() -> Nil {
  assert_normal_number(
    "var sum = 0; for (var i = 0; i < 5; i = i + 1) { if (i === 2) { continue; } sum = sum + i; } sum",
    8.0,
  )
}

pub fn block_scope_let_test() -> Nil {
  assert_normal_number("var x = 1; { let y = 2; x = x + y; } x", 3.0)
}

pub fn logical_and_short_circuit_test() -> Nil {
  assert_normal("false && true", KBool(False))
}

pub fn logical_and_evaluates_both_test() -> Nil {
  assert_normal_number("1 && 2", 2.0)
}

pub fn logical_or_short_circuit_test() -> Nil {
  assert_normal("true || false", KBool(True))
}

pub fn logical_or_evaluates_second_test() -> Nil {
  assert_normal_number("0 || 42", 42.0)
}

pub fn nullish_coalescing_null_test() -> Nil {
  assert_normal_number("null ?? 42", 42.0)
}

pub fn nullish_coalescing_value_test() -> Nil {
  assert_normal_number("5 ?? 42", 5.0)
}

pub fn ternary_true_test() -> Nil {
  assert_normal_number("true ? 1 : 2", 1.0)
}

pub fn ternary_false_test() -> Nil {
  assert_normal_number("false ? 1 : 2", 2.0)
}

pub fn empty_object_test() -> Nil {
  case run_js("({})") {
    Ok(#(Ok(KHandle(_)), _)) -> Nil
    _other -> panic as { "expected object, got something else" }
  }
}

pub fn object_property_access_test() -> Nil {
  assert_normal_number("var obj = {x: 42}; obj.x", 42.0)
}

pub fn object_multiple_properties_test() -> Nil {
  assert_normal_number("var obj = {x: 1, y: 2}; obj.x + obj.y", 3.0)
}

pub fn object_property_undefined_test() -> Nil {
  assert_normal("var obj = {}; obj.x", KUndef)
}

pub fn object_computed_key_basic_test() -> Nil {
  assert_normal_number("var k = 'x'; var o = {[k]: 42}; o.x", 42.0)
}

pub fn object_computed_key_expr_test() -> Nil {
  assert_normal_number("var o = {['a' + 'b']: 1}; o.ab", 1.0)
}

pub fn object_computed_key_number_test() -> Nil {
  assert_normal_number("var k = 42; var o = {[k]: 7}; o['42']", 7.0)
}

pub fn object_computed_key_undefined_test() -> Nil {
  assert_normal_number("var k; var o = {[k]: 3}; o['undefined']", 3.0)
}

pub fn object_computed_key_null_test() -> Nil {
  assert_normal_number("var o = {[null]: 9}; o['null']", 9.0)
}

pub fn object_computed_key_mixed_test() -> Nil {
  assert_normal_number(
    "var k = 'b'; var o = {a: 1, [k]: 2, c: 3}; o.a + o.b + o.c",
    6.0,
  )
}

pub fn object_computed_key_to_primitive_test() -> Nil {
  assert_normal_number(
    "var k = {toString: function() { return 'foo' }}; var o = {[k]: 5}; o.foo",
    5.0,
  )
}

pub fn object_computed_key_symbol_test() -> Nil {
  assert_normal_number("var s = Symbol('k'); var o = {[s]: 99}; o[s]", 99.0)
}

pub fn object_computed_key_symbol_not_string_key_test() -> Nil {
  assert_normal(
    "var s = Symbol('k'); var o = {[s]: 1}; Object.keys(o).length",
    KNum(JFloat(0.0)),
  )
}

pub fn object_computed_key_overwrite_test() -> Nil {
  assert_normal_number("var o = {a: 1, ['a']: 2}; o.a", 2.0)
}

pub fn object_numeric_key_test() -> Nil {
  assert_normal_number("var o = {1: 'a'}; o['1'] === 'a' ? 1 : 0", 1.0)
}

pub fn object_numeric_key_access_test() -> Nil {
  assert_normal("var o = {1: 'a', 2: 'b'}; o[1] + o[2]", KStr("ab"))
}

pub fn object_numeric_key_keys_test() -> Nil {
  assert_normal(
    "var o = {1: 'a', 2: 'b'}; Object.keys(o).join(',')",
    KStr("1,2"),
  )
}

pub fn object_spread_basic_test() -> Nil {
  assert_normal_number("var s = {a: 1}; var o = {...s}; o.a", 1.0)
}

pub fn object_spread_merge_test() -> Nil {
  assert_normal_number(
    "var s = {a: 1, b: 2}; var o = {...s, c: 3}; o.a + o.b + o.c",
    6.0,
  )
}

pub fn object_spread_override_after_test() -> Nil {
  assert_normal_number("var s = {a: 1}; var o = {...s, a: 2}; o.a", 2.0)
}

pub fn object_spread_override_before_test() -> Nil {
  assert_normal_number("var s = {a: 2}; var o = {a: 1, ...s}; o.a", 2.0)
}

pub fn object_spread_multiple_test() -> Nil {
  assert_normal_number(
    "var a = {x: 1}; var b = {y: 2}; var o = {...a, ...b}; o.x + o.y",
    3.0,
  )
}

pub fn object_spread_null_test() -> Nil {
  assert_normal("var o = {...null}; Object.keys(o).length", KNum(JFloat(0.0)))
}

pub fn object_spread_undefined_test() -> Nil {
  assert_normal(
    "var o = {...undefined}; Object.keys(o).length",
    KNum(JFloat(0.0)),
  )
}

pub fn object_spread_primitive_number_test() -> Nil {
  assert_normal("var o = {...42}; Object.keys(o).length", KNum(JFloat(0.0)))
}

pub fn object_spread_only_own_test() -> Nil {
  assert_normal(
    "var proto = {inherited: 1}; var src = Object.create(proto); src.own = 2; "
      <> "var o = {...src}; o.inherited === undefined && o.own === 2",
    KBool(True),
  )
}

pub fn object_spread_only_enumerable_test() -> Nil {
  assert_normal(
    "var src = {}; Object.defineProperty(src, 'hidden', {value: 1, enumerable: false}); "
      <> "src.visible = 2; var o = {...src}; "
      <> "o.hidden === undefined && o.visible === 2",
    KBool(True),
  )
}

pub fn object_spread_array_test() -> Nil {
  assert_normal(
    "var o = {...[10, 20, 30]}; o['0'] + o['1'] + o['2']",
    KNum(JFloat(60.0)),
  )
}

pub fn object_spread_array_sparse_test() -> Nil {
  assert_normal(
    "var o = {...[1, , 3]}; o['0'] === 1 && o['1'] === undefined && o['2'] === 3",
    KBool(True),
  )
}

pub fn object_spread_preserves_symbol_test() -> Nil {
  assert_normal_number(
    "var s = Symbol(); var src = {[s]: 7}; var o = {...src}; o[s]",
    7.0,
  )
}

pub fn object_spread_with_computed_key_test() -> Nil {
  assert_normal(
    "var s = {a: 1}; var k = 'b'; var o = {...s, [k]: 2, c: 3}; "
      <> "o.a + ',' + o.b + ',' + o.c",
    KStr("1,2,3"),
  )
}

pub fn array_spread_basic_test() -> Nil {
  assert_normal("[...[1,2,3]].join(',')", KStr("1,2,3"))
}

pub fn array_spread_empty_test() -> Nil {
  assert_normal_number("[...[]].length", 0.0)
}

pub fn array_spread_leading_trailing_test() -> Nil {
  assert_normal("[0, ...[1,2], 3].join(',')", KStr("0,1,2,3"))
}

pub fn array_spread_leading_only_test() -> Nil {
  assert_normal("[10, 20, ...[30, 40]].join(',')", KStr("10,20,30,40"))
}

pub fn array_spread_trailing_only_test() -> Nil {
  assert_normal("[...[1,2], 3, 4].join(',')", KStr("1,2,3,4"))
}

pub fn array_spread_multiple_test() -> Nil {
  assert_normal(
    "[1, ...[2,3], 4, ...[5,6], 7].join(',')",
    KStr("1,2,3,4,5,6,7"),
  )
}

pub fn array_spread_length_test() -> Nil {
  assert_normal_number("[1, ...[2,3,4], 5].length", 5.0)
}

pub fn array_spread_source_holes_test() -> Nil {
  assert_normal("[...[1,,3]].join(',')", KStr("1,,3"))
}

pub fn array_spread_source_holes_length_test() -> Nil {
  assert_normal_number("[...[1,,3]].length", 3.0)
}

pub fn array_spread_source_holes_value_test() -> Nil {
  assert_normal(
    "var a = [...[1,,3]]; 1 in a && a[1] === undefined",
    KBool(True),
  )
}

pub fn array_spread_null_throws_test() -> Nil {
  assert_thrown("[...null]")
}

pub fn array_spread_undefined_throws_test() -> Nil {
  assert_thrown("[...undefined]")
}

pub fn array_spread_number_throws_test() -> Nil {
  assert_thrown("[...42]")
}

pub fn array_spread_non_iterable_object_throws_test() -> Nil {
  assert_thrown("var o = {length: 2, 0: 'a', 1: 'b'}; [...o]")
}

pub fn array_spread_nested_test() -> Nil {
  assert_normal("[...[1, ...[2, 3], 4]].join(',')", KStr("1,2,3,4"))
}

pub fn array_spread_generator_test() -> Nil {
  assert_normal(
    "function* g() { yield 1; yield 2; yield 3; } [...g()].join(',')",
    KStr("1,2,3"),
  )
}

pub fn array_spread_generator_interleaved_test() -> Nil {
  assert_normal(
    "function* g() { yield 2; yield 3; } [1, ...g(), 4].join(',')",
    KStr("1,2,3,4"),
  )
}

pub fn array_spread_generator_empty_test() -> Nil {
  assert_normal_number("function* g() {} [...g()].length", 0.0)
}

pub fn array_spread_does_not_mutate_source_test() -> Nil {
  assert_normal("var s = [1,2,3]; [...s]; s.join(',')", KStr("1,2,3"))
}

pub fn array_spread_copies_not_shares_test() -> Nil {
  assert_normal(
    "var s = [1,2,3]; var t = [...s]; t.push(4); s.length",
    KNum(JFloat(3.0)),
  )
}

pub fn huge_sparse_join_throws_test() -> Nil {
  assert_thrown("Array(100000000).join(',')")
}

pub fn huge_sparse_tostring_throws_test() -> Nil {
  assert_thrown("Array(100000000).toString()")
}

pub fn huge_sparse_tolocalestring_throws_test() -> Nil {
  assert_thrown("Array(100000000).toLocaleString()")
}

pub fn huge_sparse_fill_throws_test() -> Nil {
  assert_thrown("Array(100000000).fill(0)")
}

pub fn huge_sparse_keys_creates_lazily_test() -> Nil {
  assert_normal("typeof Array(100000000).keys()", KStr("object"))
}

pub fn huge_sparse_values_creates_lazily_test() -> Nil {
  assert_normal("typeof Array(100000000).values()", KStr("object"))
}

pub fn huge_sparse_entries_creates_lazily_test() -> Nil {
  assert_normal("typeof Array(100000000).entries()", KStr("object"))
}

pub fn create_array_iterator_reads_no_length_test() -> Nil {
  assert_normal_number(
    "const seen = [];
     const p = new Proxy({length: 0}, {
       get(t, k) { seen.push(String(k)); return Reflect.get(t, k); },
     });
     Array.prototype.values.call(p);
     seen.length",
    0.0,
  )
}

pub fn huge_sparse_toreversed_throws_test() -> Nil {
  assert_thrown("Array(100000000).toReversed()")
}

pub fn huge_sparse_tosorted_throws_test() -> Nil {
  assert_thrown("Array(100000000).toSorted()")
}

pub fn under_limit_join_works_test() -> Nil {
  assert_normal("Array(5).join('-')", KStr("----"))
}

pub fn under_limit_fill_works_test() -> Nil {
  assert_normal("Array(3).fill(7).join(',')", KStr("7,7,7"))
}

pub fn call_spread_basic_test() -> Nil {
  assert_normal_number("function f(a,b,c){ return a+b+c } f(...[1,2,3])", 6.0)
}

pub fn call_spread_mixed_test() -> Nil {
  assert_normal_number(
    "function f(a,b,c,d){ return a*1000+b*100+c*10+d } f(1, ...[2,3], 4)",
    1234.0,
  )
}

pub fn call_spread_multiple_test() -> Nil {
  assert_normal_number(
    "function f(a,b,c,d,e){ return a+b+c+d+e } f(...[1,2], 3, ...[4,5])",
    15.0,
  )
}

pub fn call_spread_empty_test() -> Nil {
  assert_normal_number("function f(a,b){ return a+b } f(1, ...[], 2)", 3.0)
}

pub fn call_spread_extra_args_test() -> Nil {
  assert_normal_number("function f(a,b){ return a+b } f(...[1,2,3,4,5])", 3.0)
}

pub fn call_spread_fewer_args_test() -> Nil {
  assert_normal("function f(a,b,c){ return c } f(...[1,2])", KUndef)
}

pub fn call_spread_null_throws_test() -> Nil {
  assert_thrown("function f(){} f(...null)")
}

pub fn call_spread_generator_test() -> Nil {
  assert_normal_number(
    "function* g(){ yield 1; yield 2 } "
      <> "function f(a,b,c,d){ return a*1000+b*100+c*10+d } f(0, ...g(), 3)",
    123.0,
  )
}

pub fn method_spread_this_binding_test() -> Nil {
  assert_normal_number(
    "var o = {v: 100, f: function(a,b){ return this.v + a + b }}; "
      <> "o.f(...[2, 3])",
    105.0,
  )
}

pub fn method_spread_mixed_test() -> Nil {
  assert_normal_number(
    "var o = {v: 10, f: function(a,b,c){ return this.v*a + b + c }}; "
      <> "o.f(2, ...[3, 4])",
    27.0,
  )
}

pub fn method_spread_native_test() -> Nil {
  assert_normal(
    "var a = [1,2]; a.push(...[3,4,5]); a.join(',')",
    KStr("1,2,3,4,5"),
  )
}

pub fn method_spread_native_returns_test() -> Nil {
  assert_normal_number("var a = [1]; a.push(...[2,3,4])", 4.0)
}

pub fn new_spread_basic_test() -> Nil {
  assert_normal_number(
    "function F(a,b){ this.sum = a+b } new F(...[3,4]).sum",
    7.0,
  )
}

pub fn new_spread_mixed_test() -> Nil {
  assert_normal_number(
    "function F(a,b,c){ this.r = a*100+b*10+c } new F(1, ...[2,3]).r",
    123.0,
  )
}

pub fn new_spread_class_test() -> Nil {
  assert_normal_number(
    "class C { constructor(a,b){ this.p = a*b } } new C(...[6,7]).p",
    42.0,
  )
}

pub fn optional_call_spread_test() -> Nil {
  assert_normal_number(
    "var f = function(a,b){ return a+b }; f?.(...[5,6])",
    11.0,
  )
}

pub fn optional_call_spread_nullish_test() -> Nil {
  assert_normal("var f = undefined; f?.(...[1,2])", KUndef)
}

pub fn call_spread_catch_test() -> Nil {
  assert_normal_number(
    "function f(){} try { f(...null) } catch(e) { 99 }",
    99.0,
  )
}

pub fn array_spread_catch_test() -> Nil {
  assert_normal_number(
    "var r; try { r = [...undefined] } catch(e) { r = 42 } r",
    42.0,
  )
}

pub fn call_spread_evaluation_order_test() -> Nil {
  assert_normal(
    "var log = []; function t(x){ log.push(x); return x } "
      <> "function f(){} f(t(1), ...[t(2),t(3)], t(4)); log.join(',')",
    KStr("1,2,3,4"),
  )
}

pub fn array_spread_evaluation_order_test() -> Nil {
  assert_normal(
    "var log = []; function t(x){ log.push(x); return x } "
      <> "var a = [t(1), ...[t(2),t(3)], t(4)]; log.join(',')",
    KStr("1,2,3,4"),
  )
}

pub fn optional_chaining_dot_test() -> Nil {
  assert_normal_number("var obj = {x: 42}; obj?.x", 42.0)
}

pub fn optional_chaining_null_test() -> Nil {
  assert_normal("var obj = null; obj?.x", KUndef)
}

pub fn optional_chaining_undefined_test() -> Nil {
  assert_normal("var obj = undefined; obj?.x", KUndef)
}

pub fn optional_chaining_computed_test() -> Nil {
  assert_normal_number("var obj = {x: 10}; obj?.['x']", 10.0)
}

pub fn optional_chaining_computed_null_test() -> Nil {
  assert_normal("var obj = null; obj?.['x']", KUndef)
}

pub fn optional_call_test() -> Nil {
  assert_normal_number("var fn = function() { return 5; }; fn?.()", 5.0)
}

pub fn optional_call_null_test() -> Nil {
  assert_normal("var fn = null; fn?.()", KUndef)
}

pub fn expression_result_test() -> Nil {
  assert_normal_number("1; 2; 3", 3.0)
}

pub fn empty_program_test() -> Nil {
  assert_normal("", KUndef)
}

pub fn prefix_increment_test() -> Nil {
  assert_normal_number("var x = 5; ++x", 6.0)
}

pub fn postfix_increment_test() -> Nil {
  assert_normal_number("var x = 5; x++", 5.0)
}

pub fn postfix_increment_side_effect_test() -> Nil {
  assert_normal_number("var x = 5; x++; x", 6.0)
}

pub fn postfix_member_string_tonumeric_test() -> Nil {
  assert_normal("var o = {x: '5'}; String([o.x++, o.x])", KStr("5,6"))
}

pub fn postfix_member_valueof_tonumeric_test() -> Nil {
  assert_normal(
    "var o = {x: {valueOf: function() { return 3 }}}; String([o.x--, o.x])",
    KStr("3,2"),
  )
}

pub fn prefix_member_string_tonumeric_test() -> Nil {
  assert_normal_number("var o = {y: '7'}; --o.y; o.y", 6.0)
}

pub fn prefix_identifier_string_tonumeric_test() -> Nil {
  assert_normal("var x = '5'; String([++x, x, typeof x])", KStr("6,6,number"))
}

pub fn prefix_identifier_string_decrement_tonumeric_test() -> Nil {
  assert_normal_number("var x = '7'; --x", 6.0)
}

pub fn postfix_computed_member_string_tonumeric_test() -> Nil {
  assert_normal(
    "var o = {x: '5'}; var k = 'x'; String([o[k]++, o[k]])",
    KStr("5,6"),
  )
}

pub fn postfix_member_negative_zero_test() -> Nil {
  assert_normal("var o = {x: -0}; 1 / o.x++", KNum(JNegInf))
}

pub fn try_catch_basic_test() -> Nil {
  assert_normal_number("try { throw 42; } catch(e) { e }", 42.0)
}

pub fn try_no_throw_test() -> Nil {
  assert_normal_number("var x = 0; try { x = 1; } catch(e) { x = 2; } x", 1.0)
}

pub fn try_finally_normal_test() -> Nil {
  assert_normal_number("var x = 0; try { x = 1; } finally { x = 10; } x", 10.0)
}

pub fn try_finally_throw_test() -> Nil {
  case run_js("var x = 0; try { x = 1; throw 42; } finally { x = 10; }") {
    Ok(#(Error(KNum(JFloat(42.0))), _)) -> Nil
    other -> panic as { "expected throw of 42: " <> string.inspect(other) }
  }
}

pub fn try_catch_finally_normal_test() -> Nil {
  assert_normal_number(
    "var x = 0; try { x = 1; } catch(e) { x = 2; } finally { x = x + 10; } x",
    11.0,
  )
}

pub fn try_catch_finally_caught_test() -> Nil {
  assert_normal_number(
    "var x = 0; try { throw 5; } catch(e) { x = e; } finally { x = x + 10; } x",
    15.0,
  )
}

pub fn try_catch_finally_rethrow_test() -> Nil {
  case
    run_js(
      "var x = 0; try { throw 42; } catch(e) { throw e + 1; } finally { x = 99; }",
    )
  {
    Ok(#(Error(KNum(JFloat(43.0))), _)) -> Nil
    other -> panic as { "expected throw of 43: " <> string.inspect(other) }
  }
}

pub fn try_finally_continue_replaces_break_test() -> Nil {
  assert_normal_number(
    "var c=0,fin=0; do{try{c+=1;break}catch(e){}finally{fin=1;continue}}while(c<2); c*10+fin",
    21.0,
  )
}

pub fn try_finally_break_runs_finally_test() -> Nil {
  assert_normal_number("var f=0; while(true){try{break}finally{f=1}} f", 1.0)
}

pub fn try_finally_continue_runs_finally_test() -> Nil {
  assert_normal_number(
    "var f=0,i=0; while(i<2){try{i++;continue}finally{f++}} f",
    2.0,
  )
}

pub fn try_finally_return_preserved_test() -> Nil {
  assert_normal_number("(function(){try{return 7}finally{var x=1}})()", 7.0)
}

pub fn try_finally_return_replaces_return_test() -> Nil {
  assert_normal_number("(function(){try{return 1}finally{return 2}})()", 2.0)
}

pub fn try_finally_break_swallows_throw_test() -> Nil {
  assert_normal_number("var r=0; L: try{throw 1}finally{r=9;break L} r", 9.0)
}

pub fn try_finally_nested_order_test() -> Nil {
  assert_normal(
    "var s=''; try{try{throw 0}finally{s+='a'}}catch(e){s+='c'}finally{s+='b'} s",
    KStr("acb"),
  )
}

pub fn uncaught_throw_test() -> Nil {
  case run_js("throw 42") {
    Ok(#(Error(KNum(JFloat(42.0))), _)) -> Nil
    Ok(#(Ok(_), _)) -> panic as "expected a throw, got a normal completion"
    other -> panic as { "unexpected result: " <> string.inspect(other) }
  }
}

pub fn sequence_expression_test() -> Nil {
  assert_normal_number("(1, 2, 3)", 3.0)
}

pub fn function_declaration_basic_test() -> Nil {
  assert_normal_number("function add(a, b) { return a + b; } add(3, 4)", 7.0)
}

pub fn function_no_args_test() -> Nil {
  assert_normal_number("function f() { return 42; } f()", 42.0)
}

pub fn function_implicit_return_test() -> Nil {
  assert_normal("function f() {} f()", KUndef)
}

pub fn function_expression_test() -> Nil {
  assert_normal_number("var f = function(x) { return x * 2; }; f(5)", 10.0)
}

pub fn function_multiple_calls_test() -> Nil {
  assert_normal_number(
    "function inc(x) { return x + 1; } inc(inc(inc(0)))",
    3.0,
  )
}

pub fn function_extra_args_ignored_test() -> Nil {
  assert_normal_number("function f(a) { return a; } f(1, 2, 3)", 1.0)
}

pub fn function_missing_args_undefined_test() -> Nil {
  assert_normal("function f(a, b) { return b; } f(1)", KUndef)
}

pub fn function_with_locals_test() -> Nil {
  assert_normal_number(
    "function f(x) { var y = x + 1; return y * 2; } f(4)",
    10.0,
  )
}

pub fn function_hoisting_test() -> Nil {
  assert_normal_number("var x = f(); function f() { return 99; } x", 99.0)
}

pub fn function_recursion_test() -> Nil {
  assert_normal_number(
    "function fact(n) { if (n <= 1) return 1; return n * fact(n - 1); } fact(5)",
    120.0,
  )
}

pub fn arrow_expression_body_test() -> Nil {
  assert_normal_number("var f = (x) => x + 1; f(5)", 6.0)
}

pub fn arrow_two_params_test() -> Nil {
  assert_normal_number("var f = (a, b) => a + b; f(3, 4)", 7.0)
}

pub fn arrow_block_body_test() -> Nil {
  assert_normal_number("var f = (x) => { return x * 2; }; f(5)", 10.0)
}

pub fn arrow_no_params_test() -> Nil {
  assert_normal_number("var f = () => 42; f()", 42.0)
}

pub fn arrow_nested_expression_test() -> Nil {
  assert_normal_number("var f = (x) => x * x + 1; f(3)", 10.0)
}

pub fn closure_basic_test() -> Nil {
  assert_normal_number(
    "function make() { var x = 10; var inner = function() { return x; }; return inner; } make()()",
    10.0,
  )
}

pub fn closure_hoisted_declaration_test() -> Nil {
  assert_normal_number(
    "function make() { var x = 10; function inner() { return x; } return inner; } make()()",
    10.0,
  )
}

pub fn closure_param_capture_test() -> Nil {
  assert_normal_number(
    "function adder(n) { return function(x) { return x + n; }; } adder(5)(3)",
    8.0,
  )
}

pub fn closure_two_params_test() -> Nil {
  assert_normal_number(
    "function f(a, b) { return function() { return a + b; }; } f(3, 4)()",
    7.0,
  )
}

pub fn closure_arrow_test() -> Nil {
  assert_normal_number("function f(x) { return () => x; } f(42)()", 42.0)
}

pub fn closure_let_test() -> Nil {
  assert_normal_number(
    "function f() { let x = 99; return function() { return x; }; } f()()",
    99.0,
  )
}

pub fn closure_multiple_captures_test() -> Nil {
  assert_normal_number(
    "function f(a, b, c) { return function() { return a + b + c; }; } f(1, 2, 3)()",
    6.0,
  )
}

pub fn closure_factory_test() -> Nil {
  assert_normal_number(
    "function multiplier(factor) { return function(x) { return x * factor; }; } var double = multiplier(2); double(7)",
    14.0,
  )
}

pub fn closure_arrow_expression_capture_test() -> Nil {
  assert_normal_number("function f(x) { return (y) => x + y; } f(10)(20)", 30.0)
}

pub fn closure_var_capture_test() -> Nil {
  assert_normal_number(
    "function f() { var x = 5; var g = function() { return x; }; x = 10; return g; } f()()",
    10.0,
  )
}

pub fn closure_independent_copies_test() -> Nil {
  assert_normal_number(
    "function make(n) { return function() { return n; }; } var a = make(1); var b = make(2); a() + b()",
    3.0,
  )
}

pub fn closure_mutation_after_creation_test() -> Nil {
  assert_normal_number(
    "function f() { var x = 5; var g = function() { return x; }; x = 10; return g(); } f()",
    10.0,
  )
}

pub fn closure_mutation_through_closure_test() -> Nil {
  assert_normal_number(
    "function f() { var x = 0; var inc = function() { x = x + 1; }; inc(); inc(); inc(); return x; } f()",
    3.0,
  )
}

pub fn closure_shared_between_siblings_test() -> Nil {
  assert_normal_number(
    "function f() { var x = 0; var inc = function() { x = x + 1; return x; }; var get = function() { return x; }; inc(); inc(); return get(); } f()",
    2.0,
  )
}

pub fn closure_counter_pattern_test() -> Nil {
  assert_normal_number(
    "function counter() { var n = 0; return function() { n = n + 1; return n; }; } var c = counter(); c(); c(); c()",
    3.0,
  )
}

pub fn closure_hoisted_fn_mutation_test() -> Nil {
  assert_normal_number(
    "function f() { function get() { return x; } var x = 42; return get(); } f()",
    42.0,
  )
}

pub fn closure_param_mutation_test() -> Nil {
  assert_normal_number(
    "function f(x) { var g = function() { return x; }; x = 99; return g(); } f(1)",
    99.0,
  )
}

pub fn closure_sibling_block_let_shadow_test() -> Nil {
  assert_normal_number(
    "function f(){ {let x=1} {let x=2; return ()=>x} } f()()",
    2.0,
  )
}

pub fn closure_sibling_catch_shadow_test() -> Nil {
  assert_normal(
    "(function(){ try{throw 1}catch(e){var g=()=>e} try{throw 2}catch(e){var h=()=>e} return g()+','+h() })()",
    KStr("1,2"),
  )
}

pub fn closure_closed_block_no_leak_test() -> Nil {
  assert_thrown("function f(){ {let x=1} return ()=>x } f()()")
}

pub fn closure_block_shadow_offbyone_cascade_test() -> Nil {
  assert_normal_number(
    "function f(){ {let x=1} {let x=2} {let w=7; return ()=>w} } f()()",
    7.0,
  )
}

pub fn closure_nested_block_shadow_test() -> Nil {
  assert_normal_number(
    "function f(){ let a=1; {let a=2; {let a=3; return ()=>a}} } f()()",
    3.0,
  )
}

pub fn closure_const_by_value_test() -> Nil {
  assert_normal(
    "function f() {
       var r = [];
       const g = () => a; try { g(); r.push('no') } catch (e) { r.push(e.constructor.name) }
       function h() { return a } try { h(); r.push('no') } catch (e) { r.push(e.constructor.name) }
       const a = 1; r.push(g(), h(), (() => a)());
       for (const x of [2, 3]) r.push((() => x)());
       switch (r.length) { case 0: const k = 0; case 7: try { (() => k)() } catch (e) { r.push(e.constructor.name) } }
       return r.join();
     }
     f()",
    KStr("ReferenceError,ReferenceError,1,1,1,2,3,ReferenceError"),
  )
}

pub fn closure_this_by_value_test() -> Nil {
  assert_normal(
    "function F(v) { this.v = v; this.get = () => () => this.v; this.nt = () => new.target === F }
     var f = new F(4);
     class A { constructor() { this.a = 5 } }
     class B extends A { constructor() { const g = () => this; super(); this.ok = g() === this } }
     [f.get()(), f.nt(), new B().ok, new B().a].join()",
    KStr("4,true,true,5"),
  )
}

pub fn class_this_by_value_test() -> Nil {
  assert_normal(
    "var r = [];
     class A { constructor() { this.a = 5; this.f = () => this.a } m() { return [2].map(x => x * this.a)[0] } static s() { return (() => this === A)() } x = (() => this)(); static { r.push((() => this === A)()) } }
     var a = new A(); r.push(a.f(), a.m(), A.s(), a.x === a);
     var B = class extends A { constructor() { const g = () => this; try { g() } catch (e) { r.push(e.constructor.name) } (() => super())(); r.push(g() === this);
       class I { constructor() { this.i = 7 } get() { return (() => this.i)() } } r.push(new I().get()) } };
     new B(); class C extends A {} r.push(new C().m());
     r.join()",
    KStr("true,5,10,true,true,ReferenceError,true,7,10"),
  )
}

pub fn array_literal_test() -> Nil {
  case run_js("[1, 2, 3]") {
    Ok(#(Ok(KHandle(_)), _)) -> Nil
    _other -> panic as "expected array object"
  }
}

pub fn array_index_access_test() -> Nil {
  assert_normal_number("[10, 20, 30][1]", 20.0)
}

pub fn array_index_zero_test() -> Nil {
  assert_normal_number("[42, 99][0]", 42.0)
}

pub fn array_length_test() -> Nil {
  assert_normal_number("[1, 2, 3].length", 3.0)
}

pub fn array_empty_length_test() -> Nil {
  assert_normal_number("[].length", 0.0)
}

pub fn array_out_of_bounds_test() -> Nil {
  assert_normal("[1, 2][5]", KUndef)
}

pub fn array_index_assignment_test() -> Nil {
  assert_normal_number("var a = [1, 2, 3]; a[0] = 42; a[0]", 42.0)
}

pub fn array_index_assignment_grows_length_test() -> Nil {
  assert_normal_number("var a = [1]; a[5] = 99; a.length", 6.0)
}

pub fn array_sparse_hole_test() -> Nil {
  assert_normal_number("[1, , 3].length", 3.0)
}

pub fn array_sparse_hole_value_test() -> Nil {
  assert_normal("[1, , 3][1]", KUndef)
}

pub fn array_sparse_hole_in_operator_test() -> Nil {
  assert_normal("var a = [1, , 3]; 1 in a", KBool(False))
}

pub fn array_sparse_hole_in_operator_present_test() -> Nil {
  assert_normal("var a = [1, , 3]; 0 in a && 2 in a", KBool(True))
}

pub fn array_sparse_hole_leading_test() -> Nil {
  assert_normal("var a = [, 2, 3]; 0 in a", KBool(False))
}

pub fn array_sparse_hole_all_holes_test() -> Nil {
  assert_normal(
    "var a = [,,]; a.length === 2 && !(0 in a) && !(1 in a)",
    KBool(True),
  )
}

pub fn array_sparse_hole_multiple_test() -> Nil {
  assert_normal(
    "var a = [1,,3,,5]; !(1 in a) && !(3 in a) && (0 in a) && (4 in a)",
    KBool(True),
  )
}

pub fn array_sparse_hole_foreach_skips_test() -> Nil {
  assert_normal_number(
    "var count = 0; [1,,3].forEach(function() { count++ }); count",
    2.0,
  )
}

pub fn array_sparse_hole_spread_prefix_test() -> Nil {
  assert_normal(
    "var a = [, ...[1,2], 3]; !(0 in a) && a.length === 4 && a[1] === 1",
    KBool(True),
  )
}

pub fn array_sparse_hole_spread_tail_test() -> Nil {
  assert_normal(
    "var a = [1, ...[], , 3]; a.length === 3 && !(1 in a) && a[2] === 3",
    KBool(True),
  )
}

pub fn array_sparse_hole_spread_sandwich_test() -> Nil {
  assert_normal(
    "var a = [, ...[1,2], , 3]; a.length === 5 && !(0 in a) && !(3 in a) && a[4] === 3",
    KBool(True),
  )
}

pub fn array_string_elements_test() -> Nil {
  assert_normal("['a', 'b', 'c'][2]", KStr("c"))
}

pub fn array_nested_access_test() -> Nil {
  assert_normal_number("var a = [10, 20]; var b = [a[0] + a[1]]; b[0]", 30.0)
}

pub fn array_compound_assignment_test() -> Nil {
  assert_normal_number("var a = [10]; a[0] += 5; a[0]", 15.0)
}

pub fn array_in_variable_test() -> Nil {
  assert_normal_number("var a = [5, 10, 15]; a[2]", 15.0)
}

pub fn array_length_after_assignment_test() -> Nil {
  assert_normal_number("var a = []; a[0] = 1; a[1] = 2; a.length", 2.0)
}

pub fn new_basic_constructor_test() -> Nil {
  assert_normal_number(
    "function Foo(x) { this.x = x; }
     var o = new Foo(42);
     o.x",
    42.0,
  )
}

pub fn function_prototype_exists_test() -> Nil {
  assert_normal(
    "function Foo() {}
     typeof Foo.prototype",
    KStr("object"),
  )
}

pub fn prototype_method_with_this_test() -> Nil {
  assert_normal_number(
    "function Foo(x) { this.x = x; }
     Foo.prototype.getX = function() { return this.x; };
     var o = new Foo(5);
     o.getX()",
    5.0,
  )
}

pub fn constructor_implicit_return_test() -> Nil {
  assert_normal_number(
    "function Foo(x) { this.x = x; }
     var o = new Foo(7);
     o.x",
    7.0,
  )
}

pub fn constructor_explicit_object_return_test() -> Nil {
  assert_normal_number(
    "function Foo() { this.a = 1; return { b: 99 }; }
     var o = new Foo();
     o.b",
    99.0,
  )
}

pub fn static_property_on_function_test() -> Nil {
  assert_normal_number(
    "function Foo() {}
     Foo.bar = 42;
     Foo.bar",
    42.0,
  )
}

pub fn sta_js_pattern_test() -> Nil {
  assert_normal(
    "function Test262Error(message) {
       this.message = message || '';
     }
     Test262Error.prototype.toString = function() {
       return 'Test262Error: ' + this.message;
     };
     Test262Error.thrower = function(message) {
       throw new Test262Error(message);
     };
     var e = new Test262Error('hello');
     e.toString()",
    KStr("Test262Error: hello"),
  )
}

pub fn prototype_chain_property_lookup_test() -> Nil {
  assert_normal_number(
    "function Foo() {}
     Foo.prototype.x = 10;
     var o = new Foo();
     o.x",
    10.0,
  )
}

pub fn this_global_in_plain_sloppy_call_test() -> Nil {
  assert_normal(
    "function f() { return this === globalThis; }
     f()",
    KBool(True),
  )
}

pub fn this_undefined_in_plain_strict_call_test() -> Nil {
  assert_normal(
    "function f() { 'use strict'; return this; }
     f()",
    KUndef,
  )
}

pub fn method_call_binds_this_test() -> Nil {
  assert_normal_number(
    "var obj = { x: 99, getX: function() { return this.x; } };
     obj.getX()",
    99.0,
  )
}

pub fn template_literal_no_expressions_test() -> Nil {
  assert_normal("`hello world`", KStr("hello world"))
}

pub fn template_literal_with_expression_test() -> Nil {
  assert_normal("var x = 42; `value is ${x}`", KStr("value is 42"))
}

pub fn template_literal_multiple_expressions_test() -> Nil {
  assert_normal(
    "var a = 1; var b = 2; `${a} + ${b} = ${a + b}`",
    KStr("1 + 2 = 3"),
  )
}

pub fn template_literal_empty_test() -> Nil {
  assert_normal("``", KStr(""))
}

pub fn template_literal_nested_template_test() -> Nil {
  assert_normal("var x = 'y'; `${`inner${x}`}`", KStr("innery"))
}

pub fn template_literal_nested_template_brace_quasi_test() -> Nil {
  assert_normal("`${`}`}`", KStr("}"))
}

pub fn template_literal_substitution_trailing_tokens_test() -> Nil {
  assert_parse_error("var a = 1; var b = 2; `${a b}`")
}

pub fn template_literal_unterminated_substitution_test() -> Nil {
  assert_parse_error("`${'}`")
}

pub fn template_literal_substitution_in_operator_for_head_test() -> Nil {
  assert_normal("var r; for (r = `${'x' in {x:1}}`; false; ) ; r", KStr("true"))
}

pub fn switch_basic_match_test() -> Nil {
  assert_normal_number(
    "var x = 2; var r = 0;
     switch (x) {
       case 1: r = 10; break;
       case 2: r = 20; break;
       case 3: r = 30; break;
     }
     r",
    20.0,
  )
}

pub fn switch_default_test() -> Nil {
  assert_normal_number(
    "var x = 99; var r = 0;
     switch (x) {
       case 1: r = 10; break;
       default: r = -1; break;
     }
     r",
    -1.0,
  )
}

pub fn switch_fallthrough_test() -> Nil {
  assert_normal_number(
    "var x = 1; var r = 0;
     switch (x) {
       case 1: r = r + 10;
       case 2: r = r + 20; break;
       case 3: r = r + 30; break;
     }
     r",
    30.0,
  )
}

pub fn switch_no_match_no_default_test() -> Nil {
  assert_normal_number(
    "var x = 99; var r = 5;
     switch (x) {
       case 1: r = 10; break;
       case 2: r = 20; break;
     }
     r",
    5.0,
  )
}

pub fn assert_js_harness_basic_test() -> Nil {
  assert_normal(
    "function Test262Error(message) { this.message = message || ''; }
     Test262Error.prototype.toString = function () { return 'Test262Error: ' + this.message; };

     function assert(mustBeTrue, message) {
       if (mustBeTrue === true) { return; }
       throw new Test262Error(message);
     }
     assert._isSameValue = function (a, b) {
       if (a === b) { return a !== 0 || 1 / a === 1 / b; }
       return a !== a && b !== b;
     };
     assert.sameValue = function (actual, expected, message) {
       try {
         if (assert._isSameValue(actual, expected)) { return; }
       } catch (error) {
         throw new Test262Error('_isSameValue threw');
       }
       throw new Test262Error('not same value');
     };

     assert.sameValue(1 + 1, 2);
     assert.sameValue(typeof 42, 'number');
     42",
    KNum(JFloat(42.0)),
  )
}

pub fn full_assert_js_compiles_test() -> Nil {
  assert_normal(
    "function Test262Error(message) {
       this.message = message || '';
     }
     Test262Error.prototype.toString = function () {
       return 'Test262Error: ' + this.message;
     };
     Test262Error.thrower = function (message) {
       throw new Test262Error(message);
     };
     function $DONOTEVALUATE() {
       throw 'Test262: This statement should not be evaluated.';
     }

     function assert(mustBeTrue, message) {
       if (mustBeTrue === true) { return; }
       if (message === undefined) {
         message = 'Expected true but got ' + assert._toString(mustBeTrue);
       }
       throw new Test262Error(message);
     }
     assert._isSameValue = function (a, b) {
       if (a === b) { return a !== 0 || 1 / a === 1 / b; }
       return a !== a && b !== b;
     };
     assert.sameValue = function (actual, expected, message) {
       try {
         if (assert._isSameValue(actual, expected)) { return; }
       } catch (error) {
         throw new Test262Error(message + ' (_isSameValue operation threw) ' + error);
       }
       if (message === undefined) { message = ''; } else { message += ' '; }
       message += 'Expected SameValue';
       throw new Test262Error(message);
     };
     assert.notSameValue = function (actual, unexpected, message) {
       if (!assert._isSameValue(actual, unexpected)) { return; }
       if (message === undefined) { message = ''; } else { message += ' '; }
       message += 'Expected not SameValue';
       throw new Test262Error(message);
     };
     assert.throws = function (expectedErrorConstructor, func, message) {
       if (typeof func !== 'function') {
         throw new Test262Error('assert.throws requires a function');
       }
       if (message === undefined) { message = ''; } else { message += ' '; }
       try { func(); } catch (thrown) {
         if (typeof thrown !== 'object' || thrown === null) {
           throw new Test262Error(message + 'Thrown value was not an object!');
         } else if (thrown.constructor !== expectedErrorConstructor) {
           throw new Test262Error(message + 'Wrong error constructor');
         }
         return;
       }
       throw new Test262Error(message + 'No exception thrown');
     };
     function isPrimitive(value) {
       return !value || (typeof value !== 'object' && typeof value !== 'function');
     }
     assert._formatIdentityFreeValue = function (value) {
       switch (value === null ? 'null' : typeof value) {
         case 'string': return '\"' + value + '\"';
         case 'number':
           if (value === 0 && 1 / value === -Infinity) return '-0';
         case 'boolean':
         case 'undefined':
         case 'null':
           return '' + value;
       }
     };
     assert._toString = function (value) {
       var basic = assert._formatIdentityFreeValue(value);
       if (basic) return basic;
       return '' + value;
     };

     assert.sameValue(typeof true, 'boolean');
     assert.sameValue(typeof false, 'boolean');
     assert.sameValue(1 + 1, 2);
     assert.sameValue(typeof 42, 'number');
     assert.sameValue(typeof undefined, 'undefined');
     42",
    KNum(JFloat(42.0)),
  )
}

pub fn switch_string_cases_test() -> Nil {
  assert_normal(
    "var t = 'number'; var r = '';
     switch (typeof t) {
       case 'string': r = 'is string'; break;
       case 'number': r = 'is number'; break;
       default: r = 'other';
     }
     r",
    KStr("is string"),
  )
}

pub fn function_declaration_name_test() -> Nil {
  assert_normal("function foo() {} foo.name", KStr("foo"))
}

pub fn function_expression_named_name_test() -> Nil {
  assert_normal("var f = function bar() {}; f.name", KStr("bar"))
}

pub fn assigning_a_const_before_its_declaration_test() -> Nil {
  use #(code, error) <- list.each([
    #("c = 1; const c = 2;", "ReferenceError"),
    #("const c = (c = 1);", "ReferenceError"),
    #("const f = () => { c = 1; }; f(); const c = 2;", "ReferenceError"),
    #("[c] = [1]; const c = 2;", "ReferenceError"),
    #("const c = 2; c = 1;", "TypeError"),
    #("const f = () => { c = 1; }; const c = 2; f();", "TypeError"),
  ])
  assert_normal(
    "(function () { try { " <> code <> " } catch (e) { return e.name; } })()",
    KStr(error),
  )
}

// each iteration makes the names of a loop's head anew, so what the right side
// captured never gets a value
pub fn closure_in_the_right_side_of_a_loop_head_test() -> Nil {
  use head <- list.each([
    "const x of [f = () => x]", "let x in { a: (f = () => x) }",
    "const [x] of [[f = () => x]]",
  ])
  assert_normal(
    "(function () { let f; for ("
      <> head
      <> ") ; try { return f(); } catch (e) { return e.name; } })()",
    KStr("ReferenceError"),
  )
}

// a direct eval sees the variables that are in scope where it stands
pub fn eval_sees_the_names_around_it_test() -> Nil {
  use #(body, expected) <- list.each([
    #("{ let x = 1; } { let x = 2; return eval('x'); }", "2"),
    #("{ let x = 1; } var y = 3; return eval('typeof x');", "undefined"),
    #("let x = 1; { eval('x'); let x = 2; }", "ReferenceError"),
    #("let x = 1; for (let x of [2]) { eval('x = 3'); } return x;", "1"),
    #("{ let x = 1; } eval('var x = 3'); return x;", "3"),
    #("try { return eval('typeof c'); } catch ({ c }) {}", "undefined"),
    #("const c = 1; eval('c = 2');", "TypeError"),
    #("eval('l = 2'); let l;", "ReferenceError"),
    #("const c = 1; eval('let c = 2'); return c;", "1"),
    #("var v = 1; eval('var v = 2'); return v;", "2"),
    #("return (function f() { eval('f = 1'); return typeof f; })()", "function"),
    #(
      "return (function (x = eval('typeof f')) { function f() {} return x; })()",
      "undefined",
    ),
    #("return (function f({}) { eval('f'); let f; })({})", "ReferenceError"),
    #(
      "var f = 1; return (() => { { function f() {} } return eval('typeof f') })()",
      "function",
    ),
  ])
  assert_normal(
    "(function () { try { "
      <> body
      <> " } catch (e) { return e.name; } })() + ''",
    KStr(expected),
  )
}

pub fn arguments_in_an_eval_test() -> Nil {
  use #(function, expected) <- list.each([
    #("function () { return eval('arguments.length'); }", "2"),
    #("function () { return (() => eval('arguments.length'))(); }", "2"),
    #("function () { return eval('() => arguments.length')(); }", "2"),
    #("function (a = eval('arguments.length')) { return a; }", "7"),
    #("function (a, b, c = eval('arguments.length')) { return c; }", "2"),
    #("function (arguments) { return eval('arguments'); }", "7"),
    #("function (arguments) { return arguments; }", "7"),
    #("function () { let arguments = 1; return eval('arguments'); }", "1"),
    #("function () { eval('var arguments = 1'); return arguments; }", "1"),
  ])
  assert_normal("(" <> function <> ")(7, 8) + ''", KStr(expected))
}

// names the body declares are not in scope where defaults run
pub fn function_expression_name_in_a_default_test() -> Nil {
  use body <- list.each([
    "var f = 1;", "let f = 1;", "function f() {}", "{ function f() {} }",
  ])
  let source = fn(default) {
    "(function f(a = " <> default <> ") { " <> body <> " return a; })()"
  }
  assert_normal(source("typeof f"), KStr("function"))
  assert_normal(source("eval('typeof f')"), KStr("function"))
}

pub fn function_expression_anonymous_name_test() -> Nil {
  assert_normal("var f = function() {}; f.name", KStr("f"))
}

pub fn arrow_function_name_test() -> Nil {
  assert_normal("var f = () => 1; f.name", KStr("f"))
}

pub fn functions_are_named_by_a_computed_key_test() -> Nil {
  assert_normal(
    "var k = 'key', s = Symbol('sym');
     var o = {
       [k + 1]: () => 1,
       [s]: function () {},
       [k + 2]: (async () => {}),
       [k + 3]: class {},
       [k + 4]() {},
       [k + 5]: function own() {},
       [k + 6]: (0, function () {}),
       7: () => 7,
     };
     Reflect.ownKeys(o).map(p => o[p].name).join()",
    KStr("7,key1,key2,key3,key4,own,,[sym]"),
  )
}

pub fn class_fields_name_functions_by_a_computed_key_test() -> Nil {
  assert_normal(
    "var k = 'key', s = Symbol('sym');
     class C { [k] = () => 1; [s] = class {}; static [s] = function () {}; 1 = () => 1 }
     var c = new C();
     [c.key.name, c[s].name, C[s].name, c[1].name].join()",
    KStr("key,[sym],[sym],1"),
  )
}

pub fn a_class_has_its_computed_name_before_its_statics_run_test() -> Nil {
  assert_normal(
    "var k = 'key';
     [
       { [k]: class { static seen = this.name } }.key.seen,
       { [k]: class extends Array { static { this.seen = this.name } } }.key.seen,
       { [k]: class { static name() { return 'own' } } }.key.name(),
       { [k]: class { static name = '' } }.key.name,
     ].join()",
    KStr("key,key,own,"),
  )
}

pub fn a_computed_method_is_an_enumerable_property_test() -> Nil {
  assert_normal(
    "var k = 'key';
     var o = { __proto__: { up() { return 'up' } }, [k]() { return super.up() } };
     var d = Object.getOwnPropertyDescriptor(o, k);
     [o.key(), d.enumerable, d.writable, d.configurable, 'prototype' in d.value].join()",
    KStr("up,true,true,true,false"),
  )
}

pub fn a_computed_key_is_converted_before_its_value_runs_test() -> Nil {
  assert_normal(
    "var log = [];
     var key = name => ({ toString() { log.push(name); return name } });
     var o = {
       [key('a')]: log.push('value'),
       [key('b')]: () => 1,
       [key('c')]: class { static [key('d')] = 1 },
       [key('e')]() {},
     };
     log.concat(Object.keys(o), o.b.name, o.c.name, o.e.name).join()",
    KStr("a,value,b,c,d,e,a,b,c,e,b,c,e"),
  )
}

pub fn prototype_constructor_backlink_test() -> Nil {
  assert_normal(
    "function Foo() {}
     Foo.prototype.constructor === Foo",
    KBool(True),
  )
}

pub fn prototype_is_object_test() -> Nil {
  assert_normal(
    "function Foo() {}
     typeof Foo.prototype",
    KStr("object"),
  )
}

pub fn constructor_via_new_test() -> Nil {
  assert_normal(
    "function Foo() {}
     var o = new Foo();
     o.constructor === Foo",
    KBool(True),
  )
}

pub fn arrow_has_no_prototype_test() -> Nil {
  assert_normal(
    "var f = () => 1;
     typeof f.prototype",
    KStr("undefined"),
  )
}

pub fn constructor_return_object_overrides_test() -> Nil {
  assert_normal(
    "function Foo() { return {x: 99}; }
     var o = new Foo();
     o.x",
    KNum(JFloat(99.0)),
  )
}

pub fn constructor_return_primitive_ignored_test() -> Nil {
  assert_normal(
    "function Foo() { this.x = 42; return 5; }
     var o = new Foo();
     o.x",
    KNum(JFloat(42.0)),
  )
}

pub fn prototype_chain_inheritance_test() -> Nil {
  assert_normal(
    "function Foo() {}
     Foo.prototype.hello = 'world';
     var o = new Foo();
     o.hello",
    KStr("world"),
  )
}

pub fn constructor_non_object_prototype_fallback_test() -> Nil {
  assert_normal(
    "function Foo() { this.x = 1; }
     Foo.prototype = 42;
     var o = new Foo();
     o.x",
    KNum(JFloat(1.0)),
  )
}

pub fn object_destructuring_basic_test() -> Nil {
  assert_normal_number("let {a, b} = {a: 1, b: 2}; a + b", 3.0)
}

pub fn array_destructuring_basic_test() -> Nil {
  assert_normal_number("let [x, y] = [10, 20]; x + y", 30.0)
}

pub fn object_destructuring_default_used_test() -> Nil {
  assert_normal_number("let {a = 5} = {}; a", 5.0)
}

pub fn object_destructuring_default_not_used_test() -> Nil {
  assert_normal_number("let {a = 5} = {a: 42}; a", 42.0)
}

pub fn object_destructuring_rename_test() -> Nil {
  assert_normal_number("let {a: x} = {a: 99}; x", 99.0)
}

pub fn object_destructuring_nested_test() -> Nil {
  assert_normal_number("let {a: {b}} = {a: {b: 7}}; b", 7.0)
}

pub fn array_destructuring_nested_test() -> Nil {
  assert_normal_number("let [a, [b, c]] = [1, [2, 3]]; b", 2.0)
}

pub fn function_param_destructuring_test() -> Nil {
  assert_normal_number(
    "function f({x, y}) { return x + y; } f({x: 3, y: 4})",
    7.0,
  )
}

pub fn var_destructuring_hoisting_test() -> Nil {
  assert_normal_number("var {a} = {a: 1}; a", 1.0)
}

pub fn array_destructuring_hole_test() -> Nil {
  assert_normal_number("let [, b] = [10, 20]; b", 20.0)
}

pub fn array_destructuring_default_test() -> Nil {
  assert_normal_number("let [a = 99] = []; a", 99.0)
}

pub fn array_destructuring_closes_iterator_test() -> Nil {
  assert_normal_number(
    "var closed = 0;
     var it = { [Symbol.iterator]() { return {
       next() { return {value: 7, done: false}; },
       return() { closed++; return {}; }
     }; } };
     let [a, b] = it;
     closed",
    1.0,
  )
}

pub fn array_destructuring_assign_closes_iterator_test() -> Nil {
  assert_normal_number(
    "var closed = 0, a, b;
     var it = { [Symbol.iterator]() { return {
       next() { return {value: 7, done: false}; },
       return() { closed++; return {}; }
     }; } };
     [a, b] = it;
     closed",
    1.0,
  )
}

pub fn array_destructuring_rest_no_close_test() -> Nil {
  assert_normal_number(
    "var closed = 0, n = 0;
     var it = { [Symbol.iterator]() { return {
       next() { return n++ < 3 ? {value: n, done: false} : {done: true}; },
       return() { closed++; return {}; }
     }; } };
     let [a, ...rest] = it;
     closed",
    0.0,
  )
}

pub fn array_destructuring_default_throw_closes_test() -> Nil {
  assert_normal_number(
    "var closed = 0, caught;
     function boom() { throw 'orig'; }
     var it = { [Symbol.iterator]() { return {
       next() { return {value: undefined, done: false}; },
       return() { closed++; throw 'swallowed'; }
     }; } };
     try { let [a = boom()] = it; } catch (e) { caught = e; }
     caught === 'orig' && closed === 1 ? 1 : 0",
    1.0,
  )
}

pub fn const_destructuring_test() -> Nil {
  assert_normal_number("const {x, y} = {x: 3, y: 7}; x + y", 10.0)
}

pub fn nested_default_test() -> Nil {
  assert_normal_number("let {a: {b} = {b: 5}} = {}; b", 5.0)
}

pub fn arrow_param_destructuring_test() -> Nil {
  assert_normal_number("var f = ({a, b}) => a * b; f({a: 3, b: 4})", 12.0)
}

pub fn for_in_object_basic_test() -> Nil {
  assert_normal_number(
    "var sum = 0; var obj = {a: 1, b: 2, c: 3}; for (var k in obj) { sum += obj[k]; } sum",
    6.0,
  )
}

pub fn for_in_let_binding_test() -> Nil {
  assert_normal(
    "var result = ''; var obj = {x: 1, y: 2}; for (let k in obj) { result += k; } result",
    KStr("xy"),
  )
}

pub fn for_in_null_test() -> Nil {
  assert_normal_number("var x = 0; for (var k in null) { x = 1; } x", 0.0)
}

pub fn for_in_undefined_test() -> Nil {
  assert_normal_number("var x = 0; for (var k in undefined) { x = 1; } x", 0.0)
}

pub fn for_in_array_test() -> Nil {
  assert_normal(
    "var result = ''; for (var k in [10, 20, 30]) { result += k; } result",
    KStr("012"),
  )
}

pub fn for_in_break_test() -> Nil {
  assert_normal_number(
    "var count = 0; for (var k in {a: 1, b: 2, c: 3}) { count++; if (count === 2) break; } count",
    2.0,
  )
}

pub fn for_in_continue_test() -> Nil {
  assert_normal_number(
    "var sum = 0; var obj = {a: 1, b: 2, c: 3}; for (var k in obj) { if (k === 'b') continue; sum += obj[k]; } sum",
    4.0,
  )
}

pub fn for_in_left_from_a_loop_in_it_test() -> Nil {
  let program = fn(rest) { "(function () {
      const seen = [];
      const each = { [Symbol.iterator]: () => ({
        n: 0,
        next() { return { value: ++this.n, done: this.n > 2 }; },
        return() { seen.push('closed'); return {}; },
      }) };
      const keys = ['a', 'b'];
      " <> rest <> "
    })()" }
  let gives = fn(rest, expected) {
    assert_normal(program(rest), KStr(expected))
  }
  gives(
    "for (const x of each) { for (const k in keys) { return seen + k + x; } }",
    "01",
  )
  gives(
    "const go = () => { for (const x of each) for (const k in keys) return x; };
     return go() + seen.join();",
    "1closed",
  )
  gives(
    "a: for (const x of each) { for (const k in keys) { seen.push(x + k); continue a; } }
     return seen.join();",
    "10,20",
  )
  gives(
    "a: for (const x of each) { for (const k in keys) { seen.push(x + k); break a; } }
     return seen.join();",
    "10,closed",
  )
  gives(
    "a: for (const x of each) { for (const k in keys) for (const l in keys) {
       try { continue a; } finally { seen.push(k + l + x); }
     } }
     return seen.join();",
    "001,002",
  )
  gives(
    "a: for (const k in keys) { for (const x of each) { seen.push(k + x); continue a; } }
     return seen.join();",
    "01,closed,11,closed",
  )
}

pub fn for_in_existing_var_test() -> Nil {
  assert_normal("var k; for (k in {hello: 1, world: 2}) {} k", KStr("world"))
}

pub fn for_of_array_basic_test() -> Nil {
  assert_normal_number(
    "var sum = 0; for (var x of [1, 2, 3]) { sum += x; } sum",
    6.0,
  )
}

pub fn for_of_let_binding_test() -> Nil {
  assert_normal_number(
    "var sum = 0; for (let x of [10, 20, 30]) { sum += x; } sum",
    60.0,
  )
}

pub fn for_of_const_binding_test() -> Nil {
  assert_normal_number(
    "var sum = 0; for (const x of [5, 10, 15]) { sum += x; } sum",
    30.0,
  )
}

pub fn for_of_break_test() -> Nil {
  assert_normal_number(
    "var sum = 0; for (var x of [1, 2, 3, 4, 5]) { if (x > 3) break; sum += x; } sum",
    6.0,
  )
}

pub fn for_of_continue_test() -> Nil {
  assert_normal_number(
    "var sum = 0; for (var x of [1, 2, 3, 4]) { if (x === 2) continue; sum += x; } sum",
    8.0,
  )
}

pub fn for_of_empty_array_test() -> Nil {
  assert_normal_number("var sum = 0; for (var x of []) { sum += x; } sum", 0.0)
}

pub fn for_of_break_closes_iterator_test() -> Nil {
  assert_normal_number(
    "var closed = 0;
     var it = { [Symbol.iterator]() { return {
       next() { return {value: 1, done: false}; },
       return() { closed++; return {}; }
     }; } };
     for (var x of it) break;
     closed",
    1.0,
  )
}

pub fn for_of_throw_closes_iterator_test() -> Nil {
  assert_normal_number(
    "var closed = 0;
     var it = { [Symbol.iterator]() { return {
       next() { return {value: 1, done: false}; },
       return() { closed++; return {}; }
     }; } };
     try { for (var x of it) throw 0; } catch (e) {}
     closed",
    1.0,
  )
}

pub fn for_of_next_error_no_close_test() -> Nil {
  assert_normal_number(
    "var closed = 0;
     var it = { [Symbol.iterator]() { return {
       next() { throw 7; },
       return() { closed++; return {}; }
     }; } };
     try { for (var x of it) {} } catch (e) {}
     closed",
    0.0,
  )
}

pub fn for_of_exhausted_no_close_test() -> Nil {
  assert_normal_number(
    "var closed = 0, n = 0;
     var it = { [Symbol.iterator]() { return {
       next() { return n++ < 2 ? {value: n, done: false} : {value: undefined, done: true}; },
       return() { closed++; return {}; }
     }; } };
     for (var x of it) {}
     closed",
    0.0,
  )
}

pub fn for_of_throw_close_error_swallowed_test() -> Nil {
  assert_normal_number(
    "var closed = 0, caught;
     var it = { [Symbol.iterator]() { return {
       next() { return {value: 1, done: false}; },
       return() { closed++; throw 'ret'; }
     }; } };
     try { for (var x of it) throw 'body'; } catch (e) { caught = e; }
     caught === 'body' && closed === 1 ? 1 : 0",
    1.0,
  )
}

pub fn for_of_break_close_non_object_test() -> Nil {
  // null (not undefined) dodges call_return sentinel gap
  assert_normal(
    "var caught;
     var it = { [Symbol.iterator]() { return {
       next() { return {value: 1, done: false}; },
       return() { return null; }
     }; } };
     try { for (var x of it) break; } catch (e) { caught = e; }
     caught instanceof TypeError",
    KBool(True),
  )
}

pub fn for_of_break_no_return_method_test() -> Nil {
  assert_normal_number(
    "var seen = 0;
     var it = { [Symbol.iterator]() { return {
       next() { return {value: 1, done: false}; }
     }; } };
     for (var x of it) { seen++; break; }
     seen",
    1.0,
  )
}

pub fn for_of_return_closes_iterator_test() -> Nil {
  assert_normal_number(
    "var closed = 0;
     var it = { [Symbol.iterator]() { return {
       next() { return {value: 1, done: false}; },
       return() { closed++; return {}; }
     }; } };
     (function() { for (var x of it) return 9; })();
     closed",
    1.0,
  )
}

pub fn for_await_of_break_closes_iterator_test() -> Nil {
  assert_promise_resolves(
    "var closed = 0;
     var it = { [Symbol.asyncIterator]() { return {
       next() { return Promise.resolve({value: 1, done: false}); },
       return() { closed++; return Promise.resolve({}); }
     }; } };
     (async () => { for await (var x of it) break; return closed; })()",
    KNum(JFloat(1.0)),
  )
}

pub fn for_await_of_throw_closes_iterator_test() -> Nil {
  assert_promise_resolves(
    "var closed = 0;
     var it = { [Symbol.asyncIterator]() { return {
       next() { return Promise.resolve({value: 1, done: false}); },
       return() { closed++; return Promise.resolve({}); }
     }; } };
     (async () => {
       try { for await (var x of it) throw 7; } catch (e) {}
       return closed;
     })()",
    KNum(JFloat(1.0)),
  )
}

pub fn for_await_of_throw_swallows_close_error_test() -> Nil {
  assert_promise_resolves(
    "var it = { [Symbol.asyncIterator]() { return {
       next() { return Promise.resolve({value: 1, done: false}); },
       return() { return Promise.reject('inner'); }
     }; } };
     (async () => {
       try { for await (var x of it) throw 'orig'; }
       catch (e) { return e; }
     })()",
    KStr("orig"),
  )
}

pub fn for_await_of_next_reject_no_close_test() -> Nil {
  assert_promise_resolves(
    "var closed = 0;
     var it = { [Symbol.asyncIterator]() { return {
       next() { return Promise.reject(7); },
       return() { closed++; return Promise.resolve({}); }
     }; } };
     (async () => {
       try { for await (var x of it) {} } catch (e) {}
       return closed;
     })()",
    KNum(JFloat(0.0)),
  )
}

pub fn for_await_of_exhausted_no_close_test() -> Nil {
  assert_promise_resolves(
    "var closed = 0, n = 0;
     var it = { [Symbol.asyncIterator]() { return {
       next() { return Promise.resolve(n++ < 2 ? {value:n,done:false} : {done:true}); },
       return() { closed++; return Promise.resolve({}); }
     }; } };
     (async () => { for await (var x of it) {} return closed; })()",
    KNum(JFloat(0.0)),
  )
}

pub fn for_await_of_break_close_non_object_throws_test() -> Nil {
  assert_promise_resolves(
    "var it = { [Symbol.asyncIterator]() { return {
       next() { return Promise.resolve({value: 1, done: false}); },
       return() { return Promise.resolve(42); }
     }; } };
     (async () => {
       try { for await (var x of it) break; return 0; }
       catch (e) { return e instanceof TypeError ? 1 : 2; }
     })()",
    KNum(JFloat(1.0)),
  )
}

pub fn for_await_of_break_no_return_ok_test() -> Nil {
  assert_promise_resolves(
    "var it = { [Symbol.asyncIterator]() { return {
       next() { return Promise.resolve({value: 1, done: false}); }
     }; } };
     (async () => { for await (var x of it) break; return 9; })()",
    KNum(JFloat(9.0)),
  )
}

pub fn for_of_nested_labeled_break_closes_both_test() -> Nil {
  assert_normal_number(
    "var closed = 0;
     function mk() { return { [Symbol.iterator]() { return {
       next() { return {value: 1, done: false}; },
       return() { closed++; return {}; }
     }; } }; }
     L: for (var a of mk()) for (var b of mk()) break L;
     closed",
    2.0,
  )
}

pub fn for_of_labeled_continue_outer_closes_inner_test() -> Nil {
  assert_normal_number(
    "var closed = 0;
     var it = { [Symbol.iterator]() { return {
       next() { return {value: 1, done: false}; },
       return() { closed++; return {}; }
     }; } };
     L: do { for (var x of it) continue L; } while (0);
     closed",
    1.0,
  )
}

pub fn for_of_return_in_try_pops_user_frame_test() -> Nil {
  assert_normal_number(
    "var closed = 0;
     var it = { [Symbol.iterator]() { return {
       next() { return {value: 1, done: false}; },
       return() { closed++; return {}; }
     }; } };
     (function() { for (var x of it) try { return 9; } catch (e) {} })();
     closed",
    1.0,
  )
}

pub fn for_of_return_close_throws_replaces_return_test() -> Nil {
  assert_normal_number(
    "var it = { [Symbol.iterator]() { return {
       next() { return {value: 1, done: false}; },
       return() { throw 42; }
     }; } };
     var got;
     try { (function() { for (var x of it) return 9; })(); }
     catch (e) { got = e; }
     got",
    42.0,
  )
}

pub fn unlabeled_break_skips_labeled_block_test() -> Nil {
  assert_normal_number("var n = 0; while (n < 3) { n++; L: { break; } } n", 1.0)
}

pub fn for_of_destructuring_test() -> Nil {
  assert_normal_number(
    "var sum = 0; var arr = [[1, 2], [3, 4]]; for (var [a, b] of arr) { sum += a + b; } sum",
    10.0,
  )
}

pub fn for_of_string_values_test() -> Nil {
  assert_normal(
    "var result = ''; for (var x of ['a', 'b', 'c']) { result += x; } result",
    KStr("abc"),
  )
}

pub fn delete_property_test() -> Nil {
  assert_normal("var obj = {x: 1, y: 2}; delete obj.x; obj.x", KUndef)
}

pub fn delete_returns_true_test() -> Nil {
  assert_normal("var obj = {x: 1}; delete obj.x", KBool(True))
}

pub fn delete_nonexistent_test() -> Nil {
  assert_normal("var obj = {}; delete obj.x", KBool(True))
}

pub fn delete_computed_test() -> Nil {
  assert_normal("var obj = {a: 10}; var k = 'a'; delete obj[k]; obj.a", KUndef)
}

pub fn delete_variable_test() -> Nil {
  assert_normal("var x = 1; [delete x, x].join()", KStr("false,1"))
}

pub fn delete_hoisted_function_test() -> Nil {
  assert_normal(
    "function f() {}; [delete f, typeof f].join()",
    KStr("false,function"),
  )
}

pub fn delete_sloppy_direct_eval_var_test() -> Nil {
  assert_normal(
    "eval('var ev = 1'); [delete ev, typeof ev].join()",
    KStr("true,undefined"),
  )
}

pub fn global_var_descriptor_test() -> Nil {
  assert_normal(
    "var d = 1;"
      <> "var pd = Object.getOwnPropertyDescriptor(globalThis, 'd');"
      <> "[pd.value, pd.writable, pd.enumerable, pd.configurable].join()",
    KStr("1,true,true,false"),
  )
}

pub fn delete_implicit_global_removes_binding_test() -> Nil {
  assert_normal("x = 5; delete x; typeof x", KStr("undefined"))
}

pub fn delete_var_in_function_test() -> Nil {
  assert_normal(
    "(function () { var y = 1; return [delete y, y]; })().join()",
    KStr("false,1"),
  )
}

pub fn delete_let_in_function_test() -> Nil {
  assert_normal("(function () { let z; return delete z; })()", KBool(False))
}

pub fn delete_top_level_let_test() -> Nil {
  assert_normal("let z = 3; [delete z, z].join()", KStr("false,3"))
}

pub fn delete_arguments_binding_test() -> Nil {
  assert_normal("(function () { return delete arguments; })()", KBool(False))
}

pub fn delete_catch_parameter_test() -> Nil {
  assert_normal("try { throw 1; } catch (e) { delete e; }", KBool(False))
}

pub fn delete_undeclared_global_test() -> Nil {
  assert_normal("delete definitelyNotDeclared", KBool(True))
}

pub fn delete_non_configurable_global_test() -> Nil {
  assert_normal("[delete NaN, typeof NaN].join()", KStr("false,number"))
}

pub fn delete_non_object_test() -> Nil {
  assert_normal("delete 42", KBool(True))
}

pub fn in_own_property_test() -> Nil {
  assert_normal("'x' in {x: 1}", KBool(True))
}

pub fn in_missing_property_test() -> Nil {
  assert_normal("'y' in {x: 1}", KBool(False))
}

pub fn in_prototype_chain_test() -> Nil {
  assert_normal("'constructor' in {}", KBool(True))
}

pub fn in_array_index_test() -> Nil {
  assert_normal("0 in [10, 20]", KBool(True))
}

pub fn in_array_length_test() -> Nil {
  assert_normal("'length' in []", KBool(True))
}

pub fn in_throws_for_non_object_test() -> Nil {
  assert_thrown("'x' in 42")
}

pub fn for_in_skips_non_enumerable_test() -> Nil {
  assert_normal(
    "function Foo() {} var result = ''; for (var k in new Foo()) { result += k; } result",
    KStr(""),
  )
}

pub fn for_in_includes_own_enumerable_test() -> Nil {
  assert_normal(
    "function Foo() { this.x = 1; this.y = 2; } var result = ''; for (var k in new Foo()) { result += k; } result",
    KStr("xy"),
  )
}

pub fn for_in_prototype_enumerable_test() -> Nil {
  assert_normal(
    "function Foo() {} Foo.prototype.bar = 42; var result = ''; for (var k in new Foo()) { result += k; } result",
    KStr("bar"),
  )
}

pub fn function_name_not_enumerable_test() -> Nil {
  assert_normal(
    "function foo() {} var result = ''; for (var k in foo) { result += k; } result",
    KStr(""),
  )
}

pub fn function_prototype_not_enumerable_test() -> Nil {
  assert_normal(
    "function foo() {} var keys = []; for (var k in foo) { keys.push(k); } keys.length",
    KNum(JFloat(0.0)),
  )
}

pub fn delete_then_in_test() -> Nil {
  assert_normal("var obj = {x: 1}; delete obj.x; 'x' in obj", KBool(False))
}

pub fn class_basic_constructor_test() -> Nil {
  assert_normal(
    "class Foo { constructor(x) { this.x = x; } } var f = new Foo(42); f.x",
    KNum(JFloat(42.0)),
  )
}

pub fn class_instance_method_test() -> Nil {
  assert_normal(
    "class Foo { greet() { return 'hi'; } } var f = new Foo(); f.greet()",
    KStr("hi"),
  )
}

pub fn class_method_accesses_this_test() -> Nil {
  assert_normal(
    "class Foo { constructor(x) { this.x = x; } getX() { return this.x; } } var f = new Foo(10); f.getX()",
    KNum(JFloat(10.0)),
  )
}

pub fn class_static_method_test() -> Nil {
  assert_normal(
    "class Foo { static create() { return 99; } } Foo.create()",
    KNum(JFloat(99.0)),
  )
}

pub fn class_typeof_test() -> Nil {
  assert_normal("class Foo {} typeof Foo", KStr("function"))
}

pub fn class_instanceof_test() -> Nil {
  assert_normal("class Foo {} var f = new Foo(); f instanceof Foo", KBool(True))
}

pub fn class_expression_test() -> Nil {
  assert_normal(
    "var Foo = class { constructor(x) { this.x = x; } }; var f = new Foo(5); f.x",
    KNum(JFloat(5.0)),
  )
}

pub fn class_field_initializer_test() -> Nil {
  assert_normal(
    "class Foo { x = 42; } var f = new Foo(); f.x",
    KNum(JFloat(42.0)),
  )
}

pub fn class_field_with_constructor_test() -> Nil {
  assert_normal(
    "class Foo { x = 1; constructor(y) { this.y = y; } } var f = new Foo(2); f.x + f.y",
    KNum(JFloat(3.0)),
  )
}

pub fn class_multiple_methods_test() -> Nil {
  assert_normal(
    "class Calc { add(a, b) { return a + b; } mul(a, b) { return a * b; } } var c = new Calc(); c.add(2, 3) + c.mul(4, 5)",
    KNum(JFloat(25.0)),
  )
}

pub fn class_method_not_enumerable_test() -> Nil {
  assert_normal(
    "class Foo { bar() {} } var f = new Foo(); var keys = []; for (var k in f) { keys.push(k); } keys.length",
    KNum(JFloat(0.0)),
  )
}

pub fn class_no_constructor_test() -> Nil {
  assert_normal("class Empty {} var e = new Empty(); typeof e", KStr("object"))
}

pub fn rest_param_function_test() -> Nil {
  assert_normal_number(
    "function f(a, b, ...rest) { return rest.length } f(1, 2, 3, 4, 5)",
    3.0,
  )
}

pub fn rest_param_empty_test() -> Nil {
  assert_normal_number("function f(...xs) { return xs.length } f()", 0.0)
}

pub fn rest_param_collects_values_test() -> Nil {
  assert_normal(
    "function f(...xs) { return xs.join(',') } f('a', 'b', 'c')",
    KStr("a,b,c"),
  )
}

pub fn rest_param_length_excludes_rest_test() -> Nil {
  assert_normal_number("(function(a, b, ...rest) {}).length", 2.0)
}

pub fn rest_param_arrow_test() -> Nil {
  assert_normal_number(
    "const h = (first, ...others) => others.length; h('a', 'b', 'c')",
    2.0,
  )
}

pub fn rest_param_method_test() -> Nil {
  assert_normal_number(
    "class M { collect(...xs) { return xs.length } } new M().collect(1, 2, 3)",
    3.0,
  )
}

pub fn rest_param_constructor_test() -> Nil {
  assert_normal_number(
    "class Box { constructor(...vals) { this.items = vals } } new Box(1, 2, 3).items.length",
    3.0,
  )
}

pub fn rest_param_destructured_test() -> Nil {
  assert_normal_number(
    "function g(...[x, y]) { return x + y } g(10, 20, 30)",
    30.0,
  )
}

pub fn rest_param_arguments_independent_test() -> Nil {
  assert_normal_number(
    "function f(a, ...rest) { return arguments.length } f(1, 2, 3, 4)",
    4.0,
  )
}

pub fn super_method_override_test() -> Nil {
  assert_normal(
    "class A { greet() { return 'A' } } class B extends A { greet() { return super.greet() + 'B' } } new B().greet()",
    KStr("AB"),
  )
}

pub fn super_method_multi_level_test() -> Nil {
  assert_normal(
    "class A { who() { return 'A' } }
     class B extends A { who() { return 'B<' + super.who() + '>' } }
     class C extends B { who() { return 'C<' + super.who() + '>' } }
     new C().who()",
    KStr("C<B<A>>"),
  )
}

pub fn super_getter_test() -> Nil {
  assert_normal_number(
    "class A { get val() { return 42 } } class B extends A { test() { return super.val } } new B().test()",
    42.0,
  )
}

pub fn super_method_with_args_test() -> Nil {
  assert_normal_number(
    "class A { add(a, b) { return a + b } } class B extends A { add(a, b) { return super.add(a, b) * 2 } } new B().add(3, 4)",
    14.0,
  )
}

pub fn super_computed_test() -> Nil {
  assert_normal(
    "class A { m() { return 'base' } } class B extends A { call(n) { return super[n]() } } new B().call('m')",
    KStr("base"),
  )
}

pub fn super_in_constructor_test() -> Nil {
  assert_normal(
    "class A { hi() { return 'hello' } } class B extends A { constructor() { super(); this.g = super.hi() } } new B().g",
    KStr("hello"),
  )
}

pub fn super_static_method_test() -> Nil {
  assert_normal(
    "class A { static make() { return 'A' } } class B extends A { static make() { return super.make() + 'B' } } B.make()",
    KStr("AB"),
  )
}

pub fn super_setter_test() -> Nil {
  assert_normal_number(
    "class A { set val(v) { this.stored = v * 10 } } class B extends A { setIt(v) { super.val = v; return this.stored } } new B().setIt(5)",
    50.0,
  )
}

pub fn super_object_literal_test() -> Nil {
  assert_normal(
    "const parent = { greet() { return 'parent' } };
     const child = { greet() { return super.greet() + '+child' } };
     Object.setPrototypeOf(child, parent);
     child.greet()",
    KStr("parent+child"),
  )
}

pub fn super_property_uninitialized_this_test() -> Nil {
  assert_normal(
    "class A { get x() { return 1 } }
     class B extends A { constructor() { super.x; super() } }
     (function(){ try { new B() } catch (e) { return e.constructor.name } })()",
    KStr("ReferenceError"),
  )
}

pub fn super_property_eval_order_test() -> Nil {
  assert_normal(
    "class A { m() { return 1 } }
     class B extends A { constructor() { super[super()]() } }
     (function(){ try { new B() } catch (e) { return e.constructor.name } })()",
    KStr("ReferenceError"),
  )
}

pub fn object_literal_method_enumerable_test() -> Nil {
  assert_normal(
    "const o = { m() {}, x: 2 }; Object.keys(o).sort().join(',')",
    KStr("m,x"),
  )
}

pub fn class_private_instance_field_test() -> Nil {
  assert_normal_number(
    "class A { #x = 1; m() { return this.#x } } new A().m()",
    1.0,
  )
}

pub fn class_private_instance_method_test() -> Nil {
  assert_normal_number(
    "class A { #m() { return 9 } call() { return this.#m() } } new A().call()",
    9.0,
  )
}

pub fn class_static_public_field_test() -> Nil {
  assert_normal_number(
    "class A { static x = 5; static m() { return A.x } } A.m()",
    5.0,
  )
}

pub fn class_static_private_field_test() -> Nil {
  assert_normal_number(
    "class B { static #y = 7; static n() { return B.#y } } B.n()",
    7.0,
  )
}

pub fn class_static_private_method_test() -> Nil {
  assert_normal_number(
    "class A { static #m() { return 11 } static call() { return A.#m() } } A.call()",
    11.0,
  )
}

pub fn class_static_private_accessor_test() -> Nil {
  assert_normal_number(
    "class A { static get #z() { return 3 } static m() { return A.#z } } A.m()",
    3.0,
  )
}

pub fn class_static_field_derived_test() -> Nil {
  assert_normal_number(
    "class A { static x = 1 } class C extends A { static z = 9 } C.z",
    9.0,
  )
}

pub fn class_static_field_this_is_ctor_test() -> Nil {
  assert_normal("class C { static x = this }; C.x === C", KBool(True))
  assert_normal(
    "class A {}; class B extends A { static x = this }; B.x === B",
    KBool(True),
  )
}

pub fn class_static_field_super_test() -> Nil {
  assert_normal_number(
    "class A { static x = 1 }; class B extends A { static y = super.x }; B.y",
    1.0,
  )
}

pub fn class_static_block_test() -> Nil {
  assert_normal_number("class C { static { this.y = 7 } }; C.y", 7.0)
  assert_normal_number("class C { static { C.z = 8 } }; C.z", 8.0)
}

pub fn class_static_elements_source_order_test() -> Nil {
  assert_normal(
    "var s=''; class C { static { s+='a' } static x = (s+='b',1); static { s+='c' } }; s",
    KStr("abc"),
  )
}

pub fn class_static_block_var_isolated_test() -> Nil {
  assert_normal_number(
    "var f; class C { static { var x=1; f=()=>x } static { var x=2 } }; f()",
    1.0,
  )
}

pub fn class_static_block_early_errors_test() -> Nil {
  assert_parse_error("class C { static { var await } }")
  assert_parse_error("class C { static { let await } }")
  assert_parse_error("class C { static { const await = 0 } }")
  assert_parse_error("class C { static { function await(){} } }")
  assert_parse_error("class C { static { class await {} } }")
  assert_parse_error("class C { static { (class await {}) } }")
  assert_parse_error("class C { static { try{}catch(await){} } }")
  assert_parse_error("class C { static { (await => 0) } }")
  assert_parse_error("class C { static { ({await}) } }")
  assert_parse_error("class C { static { await: 0 } }")
  assert_parse_error("async function f(){class C{static{await 0}}}")
  assert_parse_error("class C { static { arguments } }")
  assert_parse_error("class C { static { (class { [arguments](){} }) } }")
  assert_parse_error("function f(){class C{static{return}}}")
  assert_parse_error("function*g(){class C{static{yield}}}")
  assert_parse_error("l: while(0){class C{static{break}}}")
  assert_parse_error("l: while(0){class C{static{continue}}}")
  assert_parse_error("l: while(0){class C{static{continue l}}}")
}

pub fn class_static_block_nested_function_boundary_test() -> Nil {
  assert_normal(
    "class C{static{(function f(){return arguments[0]})(1)}}; 1",
    KNum(JFloat(1.0)),
  )
  assert_normal(
    "class C{static{(function await(await){})}}; 1",
    KNum(JFloat(1.0)),
  )
  assert_normal("class C{static{({await:0})}}; 1", KNum(JFloat(1.0)))
  assert_normal("class C{static{l:for(;;)break l}}; 1", KNum(JFloat(1.0)))
  assert_normal("class C{static{(()=>{var await})}}; 1", KNum(JFloat(1.0)))
}

pub fn class_private_in_self_test() -> Nil {
  assert_normal(
    "class A { #x = 1; has() { return #x in this } } new A().has()",
    KBool(True),
  )
}

pub fn class_private_in_foreign_test() -> Nil {
  assert_normal(
    "class A { #x = 1; has(o) { return #x in o } } new A().has({})",
    KBool(False),
  )
}

pub fn class_private_get_brand_check_test() -> Nil {
  assert_normal(
    "class A { #x = 1; get(o) { return o.#x } }
     try { new A().get({}); false } catch (e) { e instanceof TypeError }",
    KBool(True),
  )
}

pub fn class_private_set_brand_check_test() -> Nil {
  assert_normal(
    "class A { #x = 1; set(o) { o.#x = 9 } }
     try { new A().set({}); false } catch (e) { e instanceof TypeError }",
    KBool(True),
  )
}

pub fn class_private_field_postfix_increment_test() -> Nil {
  assert_normal_number(
    "class C { #n = 5; bump() { this.#n++; return this.#n } } new C().bump()",
    6.0,
  )
}

pub fn class_private_field_compound_assign_test() -> Nil {
  assert_normal_number(
    "class C { #n = 5; add(v) { this.#n += v; return this.#n } } new C().add(10)",
    15.0,
  )
}

pub fn function_call_basic_test() -> Nil {
  assert_normal(
    "function greet(x) { return this.prefix + x; }
     var obj = { prefix: 'Hello ' };
     greet.call(obj, 'world')",
    KStr("Hello world"),
  )
}

pub fn function_call_no_args_test() -> Nil {
  assert_normal(
    "function getThis() { return this; }
     let t = getThis.call(42);
     t.valueOf() === 42 && t instanceof Number && typeof t === 'object'",
    KBool(True),
  )
}

pub fn function_call_primitive_this_strict_test() -> Nil {
  assert_normal(
    "function getThis() { 'use strict'; return this; }
     getThis.call(42)",
    KNum(JFloat(42.0)),
  )
}

pub fn number_tostring_radix_test() -> Nil {
  assert_normal("(255).toString(16)", KStr("ff"))
}

pub fn number_tostring_radix_negative_test() -> Nil {
  assert_normal("(-255).toString(16)", KStr("-ff"))
}

pub fn number_tostring_default_radix_test() -> Nil {
  assert_normal("(255).toString()", KStr("255"))
}

pub fn number_tostring_radix_undefined_test() -> Nil {
  assert_normal("(255).toString(undefined)", KStr("255"))
}

pub fn number_tostring_radix_out_of_range_throws_test() -> Nil {
  assert_thrown("(255).toString(1)")
}

pub fn number_tostring_radix_37_throws_test() -> Nil {
  assert_thrown("(255).toString(37)")
}

pub fn number_tostring_nan_ignores_radix_test() -> Nil {
  assert_normal("NaN.toString(16)", KStr("NaN"))
}

pub fn number_valueof_on_primitive_test() -> Nil {
  assert_normal("(42).valueOf()", KNum(JFloat(42.0)))
}

pub fn number_valueof_on_wrapper_test() -> Nil {
  assert_normal("new Number(42).valueOf()", KNum(JFloat(42.0)))
}

pub fn number_valueof_cross_type_throws_test() -> Nil {
  assert_thrown("Number.prototype.valueOf.call(true)")
}

pub fn boolean_tostring_on_primitive_test() -> Nil {
  assert_normal("true.toString()", KStr("true"))
}

pub fn boolean_tostring_on_wrapper_test() -> Nil {
  assert_normal("new Boolean(false).toString()", KStr("false"))
}

pub fn boolean_valueof_on_primitive_test() -> Nil {
  assert_normal("false.valueOf()", KBool(False))
}

pub fn boolean_valueof_cross_type_throws_test() -> Nil {
  assert_thrown("Boolean.prototype.valueOf.call(42)")
}

pub fn string_valueof_cross_type_throws_test() -> Nil {
  assert_thrown("String.prototype.valueOf.call(42)")
}

pub fn string_valueof_on_wrapper_test() -> Nil {
  assert_normal("new String('hi').valueOf()", KStr("hi"))
}

pub fn number_primitive_computed_field_test() -> Nil {
  assert_normal("typeof (5)['toString']", KStr("function"))
}

pub fn computed_method_call_binds_this_test() -> Nil {
  assert_normal(
    "let o = { x: 42, get: function() { return this.x; } };
     o['get']()",
    KNum(JFloat(42.0)),
  )
}

pub fn computed_method_call_on_primitive_test() -> Nil {
  assert_normal("(255)['toString'](16)", KStr("ff"))
}

pub fn computed_method_call_with_dynamic_key_test() -> Nil {
  assert_normal(
    "let k = 'get';
     let o = { x: 7, get: function() { return this.x; } };
     o[k]()",
    KNum(JFloat(7.0)),
  )
}

pub fn computed_method_call_with_spread_test() -> Nil {
  assert_normal(
    "let o = { sum: function(a, b, c) { return this.base + a + b + c; }, base: 100 };
     let args = [1, 2, 3];
     o['sum'](...args)",
    KNum(JFloat(106.0)),
  )
}

pub fn array_like_join_on_string_primitive_test() -> Nil {
  assert_normal("Array.prototype.join.call('abc', '-')", KStr("a-b-c"))
}

pub fn array_like_join_on_string_wrapper_test() -> Nil {
  assert_normal(
    "Array.prototype.join.call(new String('xyz'), ',')",
    KStr("x,y,z"),
  )
}

pub fn array_like_join_on_plain_object_test() -> Nil {
  assert_normal(
    "let o = {length: 3, 0: 'a', 1: 'b', 2: 'c'};
     Array.prototype.join.call(o, '+')",
    KStr("a+b+c"),
  )
}

pub fn array_like_join_sparse_object_test() -> Nil {
  assert_normal(
    "let o = {length: 4, 0: 'a', 2: 'c'};
     Array.prototype.join.call(o, '-')",
    KStr("a--c-"),
  )
}

pub fn array_like_join_on_number_test() -> Nil {
  assert_normal("Array.prototype.join.call(42)", KStr(""))
}

pub fn array_like_indexof_on_string_test() -> Nil {
  assert_normal("Array.prototype.indexOf.call('hello', 'l')", KNum(JFloat(2.0)))
}

pub fn array_like_includes_on_string_test() -> Nil {
  assert_normal("Array.prototype.includes.call('hello', 'e')", KBool(True))
}

pub fn array_like_slice_on_string_returns_array_test() -> Nil {
  assert_normal(
    "let r = Array.prototype.slice.call('hello', 1, 4);
     Array.isArray(r) && r.join('') === 'ell'",
    KBool(True),
  )
}

pub fn array_like_map_on_plain_object_test() -> Nil {
  assert_normal(
    "let o = {length: 3, 0: 10, 1: 20, 2: 30};
     Array.prototype.map.call(o, x => x * 2).join(',')",
    KStr("20,40,60"),
  )
}

pub fn array_like_filter_on_plain_object_test() -> Nil {
  assert_normal(
    "let o = {length: 5, 0: 1, 1: 2, 2: 3, 3: 4, 4: 5};
     Array.prototype.filter.call(o, x => x > 2).join(',')",
    KStr("3,4,5"),
  )
}

pub fn array_like_reduce_on_plain_object_test() -> Nil {
  assert_normal(
    "let o = {length: 4, 0: 1, 1: 2, 2: 3, 3: 4};
     Array.prototype.reduce.call(o, (a, b) => a + b, 0)",
    KNum(JFloat(10.0)),
  )
}

pub fn array_like_slice_on_arguments_test() -> Nil {
  assert_normal(
    "function f() { return Array.prototype.slice.call(arguments, 1).join(','); }
     f(1, 2, 3, 4)",
    KStr("2,3,4"),
  )
}

pub fn array_like_foreach_on_arguments_test() -> Nil {
  assert_normal(
    "function f() {
       let sum = 0;
       Array.prototype.forEach.call(arguments, x => { sum += x; });
       return sum;
     }
     f(1, 2, 3, 4)",
    KNum(JFloat(10.0)),
  )
}

pub fn array_like_every_on_string_test() -> Nil {
  assert_normal(
    "Array.prototype.every.call('aaa', c => c === 'a')",
    KBool(True),
  )
}

pub fn array_like_some_on_string_test() -> Nil {
  assert_normal("Array.prototype.some.call('abc', c => c === 'b')", KBool(True))
}

pub fn array_like_find_on_plain_object_test() -> Nil {
  assert_normal(
    "let o = {length: 3, 0: 5, 1: 10, 2: 15};
     Array.prototype.find.call(o, x => x > 7)",
    KNum(JFloat(10.0)),
  )
}

pub fn push_on_plain_object_test() -> Nil {
  assert_normal(
    "let o = {length: 2, 0: 'a', 1: 'b'};
     let r = Array.prototype.push.call(o, 'c', 'd');
     '' + r + ',' + o.length + ',' + o[2] + ',' + o[3]",
    KStr("4,4,c,d"),
  )
}

pub fn push_on_arguments_test() -> Nil {
  assert_normal(
    "function f() {
       Array.prototype.push.call(arguments, 'd');
       return '' + arguments[3] + ',' + arguments.length;
     }
     f('a', 'b', 'c')",
    KStr("d,4"),
  )
}

pub fn pop_on_plain_object_test() -> Nil {
  assert_normal(
    "let o = {length: 3, 0: 'a', 1: 'b', 2: 'c'};
     let v = Array.prototype.pop.call(o);
     '' + v + ',' + o.length",
    KStr("c,2"),
  )
}

pub fn pop_on_arguments_test() -> Nil {
  assert_normal(
    "function f() {
       let v = Array.prototype.pop.call(arguments);
       return '' + v + ',' + arguments.length;
     }
     f(1, 2, 3)",
    KStr("3,2"),
  )
}

pub fn shift_on_plain_object_test() -> Nil {
  assert_normal(
    "let o = {length: 3, 0: 'a', 1: 'b', 2: 'c'};
     let v = Array.prototype.shift.call(o);
     '' + v + ',' + o.length + ',' + o[0] + ',' + o[1]",
    KStr("a,2,b,c"),
  )
}

pub fn unshift_on_plain_object_test() -> Nil {
  assert_normal(
    "let o = {length: 2, 0: 'b', 1: 'c'};
     let r = Array.prototype.unshift.call(o, 'a');
     '' + r + ',' + o[0] + ',' + o[1] + ',' + o[2]",
    KStr("3,a,b,c"),
  )
}

pub fn reverse_on_plain_object_test() -> Nil {
  assert_normal(
    "let o = {length: 3, 0: 'a', 1: 'b', 2: 'c'};
     Array.prototype.reverse.call(o);
     '' + o[0] + o[1] + o[2]",
    KStr("cba"),
  )
}

pub fn fill_on_plain_object_test() -> Nil {
  assert_normal(
    "let o = {length: 4, 0: 'a', 1: 'b', 2: 'c', 3: 'd'};
     Array.prototype.fill.call(o, 'x', 1, 3);
     '' + o[0] + o[1] + o[2] + o[3]",
    KStr("axxd"),
  )
}

pub fn reverse_on_arguments_test() -> Nil {
  assert_normal(
    "function f() {
       Array.prototype.reverse.call(arguments);
       return '' + arguments[0] + arguments[1] + arguments[2];
     }
     f(1, 2, 3)",
    KStr("321"),
  )
}

pub fn push_returns_new_length_on_empty_object_test() -> Nil {
  assert_normal(
    "let o = {};
     Array.prototype.push.call(o, 'x')",
    KNum(JFloat(1.0)),
  )
}

pub fn pop_on_empty_object_test() -> Nil {
  assert_normal(
    "let o = {};
     let v = Array.prototype.pop.call(o);
     '' + v + ',' + o.length",
    KStr("undefined,0"),
  )
}

pub fn shift_on_empty_object_test() -> Nil {
  assert_normal(
    "let o = {};
     let v = Array.prototype.shift.call(o);
     '' + v + ',' + o.length",
    KStr("undefined,0"),
  )
}

pub fn accessor_getter_via_define_property_test() -> Nil {
  assert_normal(
    "let o = {};
     Object.defineProperty(o, 'x', { get: function() { return 42; } });
     o.x",
    KNum(JFloat(42.0)),
  )
}

pub fn accessor_setter_via_define_property_test() -> Nil {
  assert_normal(
    "let o = { _v: 0 };
     Object.defineProperty(o, 'x', {
       get: function() { return this._v; },
       set: function(v) { this._v = v * 2; }
     });
     o.x = 5;
     o.x",
    KNum(JFloat(10.0)),
  )
}

pub fn accessor_setter_this_binding_test() -> Nil {
  assert_normal(
    "let o = {};
     Object.defineProperty(o, 'x', {
       set: function(v) { this.stored = v; }
     });
     o.x = 99;
     o.stored",
    KNum(JFloat(99.0)),
  )
}

pub fn accessor_no_setter_silently_fails_test() -> Nil {
  assert_normal(
    "let o = {};
     Object.defineProperty(o, 'x', { get: function() { return 1; } });
     o.x = 999;
     o.x",
    KNum(JFloat(1.0)),
  )
}

pub fn accessor_no_getter_returns_undefined_test() -> Nil {
  assert_normal(
    "let o = {};
     Object.defineProperty(o, 'x', { set: function(v) {} });
     o.x",
    KUndef,
  )
}

pub fn accessor_on_prototype_getter_test() -> Nil {
  assert_normal(
    "let proto = {};
     Object.defineProperty(proto, 'x', {
       get: function() { return this.val; }
     });
     let child = Object.create(proto);
     child.val = 42;
     child.x",
    KNum(JFloat(42.0)),
  )
}

pub fn accessor_on_prototype_setter_test() -> Nil {
  assert_normal(
    "let proto = {};
     Object.defineProperty(proto, 'x', {
       get: function() { return this._x; },
       set: function(v) { this._x = v * 2; }
     });
     let child = Object.create(proto);
     child.x = 5;
     child.x",
    KNum(JFloat(10.0)),
  )
}

pub fn non_writable_proto_blocks_set_test() -> Nil {
  assert_normal(
    "let proto = {};
     Object.defineProperty(proto, 'x', { value: 42, writable: false });
     let child = Object.create(proto);
     child.x = 99;
     child.x",
    KNum(JFloat(42.0)),
  )
}

pub fn writable_proto_allows_own_property_test() -> Nil {
  assert_normal(
    "let proto = {};
     Object.defineProperty(proto, 'x', { value: 42, writable: true });
     let child = Object.create(proto);
     child.x = 99;
     '' + child.x + ',' + proto.x",
    KStr("99,42"),
  )
}

pub fn object_literal_getter_test() -> Nil {
  assert_normal(
    "let o = { get x() { return 42; } };
     o.x",
    KNum(JFloat(42.0)),
  )
}

pub fn object_literal_setter_test() -> Nil {
  assert_normal(
    "let o = {
       _v: 0,
       get v() { return this._v; },
       set v(x) { this._v = x * 3; }
     };
     o.v = 7;
     o.v",
    KNum(JFloat(21.0)),
  )
}

pub fn object_literal_getter_this_binding_test() -> Nil {
  assert_normal(
    "let o = {
       name: 'hello',
       get upper() { return this.name.toUpperCase(); }
     };
     o.upper",
    KStr("HELLO"),
  )
}

pub fn arrow_captured_this_through_getter_test() -> Nil {
  assert_normal(
    "function m() {
       let a = () => this;
       return { get x() { return a(); } }.x;
     }
     m.call({tag: 'OK'}).tag",
    KStr("OK"),
  )
}

pub fn get_own_property_descriptor_accessor_test() -> Nil {
  assert_normal(
    "let o = {};
     Object.defineProperty(o, 'x', {
       get: function() { return 1; },
       configurable: true
     });
     let d = Object.getOwnPropertyDescriptor(o, 'x');
     typeof d.get === 'function' && d.set === undefined && d.configurable === true",
    KBool(True),
  )
}

pub fn function_call_undefined_this_sloppy_test() -> Nil {
  assert_normal(
    "function f() { return typeof this; }
     f.call(undefined)",
    KStr("object"),
  )
}

pub fn function_call_undefined_this_strict_test() -> Nil {
  assert_normal(
    "function f() { 'use strict'; return typeof this; }
     f.call(undefined)",
    KStr("undefined"),
  )
}

pub fn function_call_null_this_sloppy_test() -> Nil {
  assert_normal(
    "function f() { return this === globalThis; }
     f.call(null)",
    KBool(True),
  )
}

pub fn function_apply_basic_test() -> Nil {
  assert_normal(
    "function add(a, b) { return a + b; }
     add.apply(null, [3, 4])",
    KNum(JFloat(7.0)),
  )
}

pub fn function_apply_with_this_test() -> Nil {
  assert_normal(
    "function greet(x) { return this.prefix + x; }
     var obj = { prefix: 'Hi ' };
     greet.apply(obj, ['there'])",
    KStr("Hi there"),
  )
}

pub fn function_apply_no_args_test() -> Nil {
  assert_normal(
    "function f() { return 42; }
     f.apply(null)",
    KNum(JFloat(42.0)),
  )
}

pub fn function_bind_basic_test() -> Nil {
  assert_normal(
    "function greet(x) { return this.name + ': ' + x; }
     var obj = { name: 'Alice' };
     var bound = greet.bind(obj);
     bound('hello')",
    KStr("Alice: hello"),
  )
}

pub fn function_bind_with_args_test() -> Nil {
  assert_normal(
    "function add(a, b) { return a + b; }
     var add5 = add.bind(null, 5);
     add5(3)",
    KNum(JFloat(8.0)),
  )
}

pub fn function_bind_preserves_this_test() -> Nil {
  assert_normal(
    "function getX() { return this.x; }
     var obj = { x: 99 };
     var bound = getX.bind(obj);
     bound()",
    KNum(JFloat(99.0)),
  )
}

// functions written in a for head each close over their own names, even though
// a head's parts are emitted in a different order from how they're written
pub fn for_classic_head_functions_keep_their_scopes_test() -> Nil {
  assert_normal(
    "(function () {
       var a = 0, b = 0, r = [];
       for (var i = 0; (function () { return a; })() < 2; (function () { b++; a++; })()) {
         r.push((function () { return i + ':' + a + ':' + b; })()); i++;
       }
       return r.join(',');
     })()",
    KStr("0:0:0,1:1:1"),
  )
  assert_normal(
    "(function () {
       var fns = [], seen = [];
       for (let i = 0, get = () => i; (() => i)() < 3; (() => { seen.push(get()); i++; })()) fns.push(() => i);
       return fns.map((f) => f()).join('') + '|' + seen.join('');
     })()",
    KStr("012|000"),
  )
}

pub fn for_in_of_head_functions_keep_their_scopes_test() -> Nil {
  assert_normal(
    "var y = 'Y', z = 'Z', probeExpr, probeDecl, probeBody;
     for (let [x, _ = probeDecl = function () { return x + y; }] in { i: probeExpr = function () { return z; } })
       probeBody = function () { return x; };
     [probeDecl(), probeExpr(), probeBody()].join(',')",
    KStr("iY,Z,i"),
  )
  assert_normal(
    "var y = 'Y', z = 'Z', r = [];
     for (let { k = (() => z)() } of (function () { return [{ q: y }]; })()) r.push(k);
     for (var [m = (function () { return y; })()] of (function () { return [[]].concat(z === 'Z' ? [] : [1]); })()) r.push(m);
     r.join(',')",
    KStr("Z,Y"),
  )
}

pub fn computed_method_key_function_keeps_its_scope_test() -> Nil {
  assert_normal(
    "(function () {
       var a = 'A', b = 'B';
       var o = { [(function () { return a; })()]() { return b; } };
       return o.A();
     })()",
    KStr("B"),
  )
}

pub fn function_bind_name_test() -> Nil {
  assert_normal(
    "function foo() {} var b = foo.bind(null); b.name",
    KStr("bound foo"),
  )
}

pub fn function_bind_constructor_test() -> Nil {
  assert_normal(
    "function Point(x, y) { this.x = x; this.y = y; }
     var BoundPoint = Point.bind(null, 10);
     var p = new BoundPoint(20);
     p.x + p.y",
    KNum(JFloat(30.0)),
  )
}

pub fn function_call_chained_test() -> Nil {
  assert_normal(
    "function add(a, b) { return a + b; }
     var result = add.call(null, 10, 20);
     result",
    KNum(JFloat(30.0)),
  )
}

pub fn function_apply_empty_array_test() -> Nil {
  assert_normal(
    "function f() { return 'ok'; }
     f.apply(null, [])",
    KStr("ok"),
  )
}

pub fn function_bind_multiple_args_test() -> Nil {
  assert_normal(
    "function sum(a, b, c) { return a + b + c; }
     var bound = sum.bind(null, 1, 2);
     bound(3)",
    KNum(JFloat(6.0)),
  )
}

pub fn object_gopd_basic_test() -> Nil {
  assert_normal(
    "var obj = {x: 42};
     var desc = Object.getOwnPropertyDescriptor(obj, 'x');
     desc.value",
    KNum(JFloat(42.0)),
  )
}

pub fn object_gopd_flags_test() -> Nil {
  assert_normal(
    "var obj = {x: 1};
     var desc = Object.getOwnPropertyDescriptor(obj, 'x');
     '' + desc.writable + ',' + desc.enumerable + ',' + desc.configurable",
    KStr("true,true,true"),
  )
}

pub fn object_gopd_missing_key_test() -> Nil {
  assert_normal(
    "var obj = {x: 1};
     Object.getOwnPropertyDescriptor(obj, 'y')",
    KUndef,
  )
}

pub fn object_gopd_after_define_test() -> Nil {
  assert_normal(
    "var obj = {};
     Object.defineProperty(obj, 'x', {value: 10, writable: false, enumerable: false, configurable: false});
     var desc = Object.getOwnPropertyDescriptor(obj, 'x');
     '' + desc.value + ',' + desc.writable + ',' + desc.enumerable + ',' + desc.configurable",
    KStr("10,false,false,false"),
  )
}

pub fn object_define_property_basic_test() -> Nil {
  assert_normal(
    "var obj = {};
     Object.defineProperty(obj, 'x', {value: 42, writable: true, enumerable: true, configurable: true});
     obj.x",
    KNum(JFloat(42.0)),
  )
}

pub fn object_define_property_non_writable_test() -> Nil {
  assert_normal(
    "var obj = {};
     Object.defineProperty(obj, 'x', {value: 42, writable: false});
     obj.x = 100;
     obj.x",
    KNum(JFloat(42.0)),
  )
}

pub fn object_define_property_non_enumerable_test() -> Nil {
  assert_normal(
    "var obj = {a: 1};
     Object.defineProperty(obj, 'b', {value: 2, enumerable: false});
     var keys = '';
     for (var k in obj) { keys = keys + k; }
     keys",
    KStr("a"),
  )
}

pub fn object_define_property_returns_obj_test() -> Nil {
  assert_normal(
    "var obj = {};
     var result = Object.defineProperty(obj, 'x', {value: 1});
     result === obj",
    KBool(True),
  )
}

pub fn object_define_property_throws_on_undefined_test() -> Nil {
  assert_thrown("Object.defineProperty(undefined, 'x', {})")
}

pub fn object_define_property_throws_on_null_test() -> Nil {
  assert_thrown("Object.defineProperty(null, 'x', {})")
}

pub fn object_define_property_throws_on_number_test() -> Nil {
  assert_thrown("Object.defineProperty(5, 'x', {})")
}

pub fn object_define_property_throws_on_string_test() -> Nil {
  assert_thrown("Object.defineProperty('foo', 'x', {})")
}

pub fn object_define_property_throws_on_non_object_descriptor_test() -> Nil {
  assert_thrown("Object.defineProperty({}, 'x', 5)")
}

pub fn object_define_property_throws_type_error_test() -> Nil {
  assert_normal(
    "try { Object.defineProperty(undefined, 'x', {}); 'no throw' }
     catch (e) { e.constructor === TypeError }",
    KBool(True),
  )
}

pub fn object_gopd_throws_on_undefined_test() -> Nil {
  assert_thrown("Object.getOwnPropertyDescriptor(undefined, 'x')")
}

pub fn object_gopd_throws_on_null_test() -> Nil {
  assert_thrown("Object.getOwnPropertyDescriptor(null, 'x')")
}

pub fn object_gopd_coerces_number_test() -> Nil {
  assert_normal("Object.getOwnPropertyDescriptor(5, 'x')", KUndef)
}

pub fn object_keys_throws_on_undefined_test() -> Nil {
  assert_thrown("Object.keys(undefined)")
}

pub fn object_keys_throws_on_null_test() -> Nil {
  assert_thrown("Object.keys(null)")
}

pub fn object_keys_coerces_number_test() -> Nil {
  assert_normal("Object.keys(5).length", KNum(JFloat(0.0)))
}

pub fn object_gopn_throws_on_null_test() -> Nil {
  assert_thrown("Object.getOwnPropertyNames(null)")
}

pub fn object_gopn_coerces_boolean_test() -> Nil {
  assert_normal("Object.getOwnPropertyNames(true).length", KNum(JFloat(0.0)))
}

pub fn has_own_property_throws_on_null_this_test() -> Nil {
  assert_thrown("Object.prototype.hasOwnProperty.call(null, 'x')")
}

pub fn has_own_property_throws_on_undefined_this_test() -> Nil {
  assert_thrown("Object.prototype.hasOwnProperty.call(undefined, 'x')")
}

pub fn has_own_property_coerces_number_this_test() -> Nil {
  assert_normal("Object.prototype.hasOwnProperty.call(5, 'x')", KBool(False))
}

pub fn array_join_throws_on_null_this_test() -> Nil {
  assert_thrown("Array.prototype.join.call(null)")
}

pub fn array_join_throws_on_undefined_this_test() -> Nil {
  assert_thrown("Array.prototype.join.call(undefined)")
}

pub fn array_push_throws_on_null_this_test() -> Nil {
  assert_thrown("Array.prototype.push.call(null, 1)")
}

pub fn strict_equal_pos_neg_zero_test() -> Nil {
  assert_normal("0 === -0", KBool(True))
}

pub fn strict_equal_neg_zero_pos_zero_test() -> Nil {
  assert_normal("-0 === 0", KBool(True))
}

pub fn object_is_still_distinguishes_zeros_test() -> Nil {
  assert_normal("Object.is(0, -0)", KBool(False))
}

pub fn array_pop_basic_test() -> Nil {
  assert_normal("var a = [1,2,3]; a.pop()", KNum(JFloat(3.0)))
}

pub fn array_pop_mutates_test() -> Nil {
  assert_normal("var a = [1,2,3]; a.pop(); a.length", KNum(JFloat(2.0)))
}

pub fn array_pop_empty_test() -> Nil {
  assert_normal("[].pop()", KUndef)
}

pub fn array_pop_empty_length_test() -> Nil {
  assert_normal("var a = []; a.pop(); a.length", KNum(JFloat(0.0)))
}

pub fn array_pop_throws_on_null_test() -> Nil {
  assert_thrown("Array.prototype.pop.call(null)")
}

pub fn array_shift_basic_test() -> Nil {
  assert_normal("var a = [1,2,3]; a.shift()", KNum(JFloat(1.0)))
}

pub fn array_shift_mutates_test() -> Nil {
  assert_normal("var a = [1,2,3]; a.shift(); a.join(',')", KStr("2,3"))
}

pub fn array_shift_empty_test() -> Nil {
  assert_normal("[].shift()", KUndef)
}

pub fn array_unshift_basic_test() -> Nil {
  assert_normal("var a = [3,4]; a.unshift(1,2); a.join(',')", KStr("1,2,3,4"))
}

pub fn array_unshift_returns_length_test() -> Nil {
  assert_normal("var a = [3]; a.unshift(1,2)", KNum(JFloat(3.0)))
}

pub fn array_unshift_empty_args_test() -> Nil {
  assert_normal("var a = [1,2]; a.unshift()", KNum(JFloat(2.0)))
}

pub fn array_slice_basic_test() -> Nil {
  assert_normal("[1,2,3,4].slice(1,3).join(',')", KStr("2,3"))
}

pub fn array_slice_negative_start_test() -> Nil {
  assert_normal("[1,2,3,4].slice(-2).join(',')", KStr("3,4"))
}

pub fn array_slice_negative_end_test() -> Nil {
  assert_normal("[1,2,3,4].slice(0,-1).join(',')", KStr("1,2,3"))
}

pub fn array_slice_no_args_test() -> Nil {
  assert_normal("[1,2,3].slice().join(',')", KStr("1,2,3"))
}

pub fn array_slice_does_not_mutate_test() -> Nil {
  assert_normal("var a = [1,2,3]; a.slice(1); a.length", KNum(JFloat(3.0)))
}

pub fn array_slice_out_of_bounds_test() -> Nil {
  assert_normal("[1,2,3].slice(5).length", KNum(JFloat(0.0)))
}

pub fn array_concat_basic_test() -> Nil {
  assert_normal("[1,2].concat([3,4]).join(',')", KStr("1,2,3,4"))
}

pub fn array_concat_non_array_test() -> Nil {
  assert_normal("[1].concat(2, 3).join(',')", KStr("1,2,3"))
}

pub fn array_concat_mixed_test() -> Nil {
  assert_normal("[1].concat([2], 3, [4,5]).join(',')", KStr("1,2,3,4,5"))
}

pub fn array_concat_does_not_mutate_test() -> Nil {
  assert_normal("var a = [1,2]; a.concat([3]); a.length", KNum(JFloat(2.0)))
}

pub fn array_reverse_basic_test() -> Nil {
  assert_normal("var a = [1,2,3]; a.reverse().join(',')", KStr("3,2,1"))
}

pub fn array_reverse_mutates_test() -> Nil {
  assert_normal("var a = [1,2,3]; a.reverse(); a.join(',')", KStr("3,2,1"))
}

pub fn array_reverse_returns_this_test() -> Nil {
  assert_normal("var a = [1,2]; a.reverse() === a", KBool(True))
}

pub fn array_reverse_even_length_test() -> Nil {
  assert_normal("[1,2,3,4].reverse().join(',')", KStr("4,3,2,1"))
}

pub fn array_fill_basic_test() -> Nil {
  assert_normal("[1,2,3].fill(0).join(',')", KStr("0,0,0"))
}

pub fn array_fill_range_test() -> Nil {
  assert_normal("[1,2,3,4].fill(9,1,3).join(',')", KStr("1,9,9,4"))
}

pub fn array_fill_negative_test() -> Nil {
  assert_normal("[1,2,3,4].fill(9,-2).join(',')", KStr("1,2,9,9"))
}

pub fn array_fill_returns_this_test() -> Nil {
  assert_normal("var a = [1]; a.fill(0) === a", KBool(True))
}

pub fn array_at_positive_test() -> Nil {
  assert_normal("[1,2,3].at(1)", KNum(JFloat(2.0)))
}

pub fn array_at_negative_test() -> Nil {
  assert_normal("[1,2,3].at(-1)", KNum(JFloat(3.0)))
}

pub fn array_at_out_of_bounds_test() -> Nil {
  assert_normal("[1,2,3].at(5)", KUndef)
}

pub fn array_at_negative_out_of_bounds_test() -> Nil {
  assert_normal("[1,2,3].at(-5)", KUndef)
}

pub fn array_index_of_basic_test() -> Nil {
  assert_normal("[1,2,3,2].indexOf(2)", KNum(JFloat(1.0)))
}

pub fn array_index_of_not_found_test() -> Nil {
  assert_normal("[1,2,3].indexOf(5)", KNum(JFloat(-1.0)))
}

pub fn array_index_of_from_index_test() -> Nil {
  assert_normal("[1,2,3,2].indexOf(2, 2)", KNum(JFloat(3.0)))
}

pub fn array_index_of_nan_test() -> Nil {
  assert_normal("[NaN].indexOf(NaN)", KNum(JFloat(-1.0)))
}

pub fn array_index_of_neg_zero_test() -> Nil {
  assert_normal("[-0].indexOf(0)", KNum(JFloat(0.0)))
}

pub fn array_index_of_negative_from_test() -> Nil {
  assert_normal("[1,2,3,4].indexOf(3, -2)", KNum(JFloat(2.0)))
}

pub fn array_last_index_of_basic_test() -> Nil {
  assert_normal("[1,2,3,2].lastIndexOf(2)", KNum(JFloat(3.0)))
}

pub fn array_last_index_of_from_index_test() -> Nil {
  assert_normal("[1,2,3,2].lastIndexOf(2, 2)", KNum(JFloat(1.0)))
}

pub fn array_last_index_of_undefined_from_test() -> Nil {
  assert_normal("[1,2,1].lastIndexOf(1, undefined)", KNum(JFloat(0.0)))
}

pub fn array_last_index_of_no_second_arg_test() -> Nil {
  assert_normal("[1,2,1].lastIndexOf(1)", KNum(JFloat(2.0)))
}

pub fn array_includes_basic_test() -> Nil {
  assert_normal("[1,2,3].includes(2)", KBool(True))
}

pub fn array_includes_not_found_test() -> Nil {
  assert_normal("[1,2,3].includes(5)", KBool(False))
}

pub fn array_includes_nan_test() -> Nil {
  assert_normal("[NaN].includes(NaN)", KBool(True))
}

pub fn array_includes_neg_zero_test() -> Nil {
  assert_normal("[-0].includes(0)", KBool(True))
}

pub fn array_includes_from_index_test() -> Nil {
  assert_normal("[1,2,3].includes(1, 1)", KBool(False))
}

pub fn array_for_each_basic_test() -> Nil {
  assert_normal(
    "var sum = 0; [1,2,3].forEach(function(x) { sum += x }); sum",
    KNum(JFloat(6.0)),
  )
}

pub fn array_for_each_returns_undefined_test() -> Nil {
  assert_normal("[1,2,3].forEach(function(){})", KUndef)
}

pub fn array_for_each_index_arg_test() -> Nil {
  assert_normal(
    "var idxs = []; [10,20,30].forEach(function(v,i) { idxs.push(i) }); idxs.join(',')",
    KStr("0,1,2"),
  )
}

pub fn array_for_each_this_arg_test() -> Nil {
  assert_normal(
    "var ctx = {n: 100}; var out = 0; "
      <> "[1].forEach(function() { out = this.n }, ctx); out",
    KNum(JFloat(100.0)),
  )
}

pub fn array_for_each_throws_non_callable_test() -> Nil {
  assert_thrown("[1].forEach(5)")
}

pub fn array_for_each_non_callable_message_test() -> Nil {
  assert_normal(
    "try { [1].forEach(5) } catch (e) { e.message }",
    KStr("number is not a function"),
  )
}

pub fn array_map_basic_test() -> Nil {
  assert_normal(
    "[1,2,3].map(function(x) { return x * 2 }).join(',')",
    KStr("2,4,6"),
  )
}

pub fn array_map_index_arg_test() -> Nil {
  assert_normal(
    "[10,20].map(function(v,i) { return i }).join(',')",
    KStr("0,1"),
  )
}

pub fn array_map_preserves_length_test() -> Nil {
  assert_normal(
    "[1,2,3].map(function(x) { return x }).length",
    KNum(JFloat(3.0)),
  )
}

pub fn array_map_does_not_mutate_test() -> Nil {
  assert_normal(
    "var a = [1,2]; a.map(function(x) { return x*10 }); a.join(',')",
    KStr("1,2"),
  )
}

pub fn array_map_throws_on_null_this_test() -> Nil {
  assert_thrown("Array.prototype.map.call(null, function(x){return x})")
}

pub fn array_map_propagates_throw_test() -> Nil {
  assert_thrown("[1].map(function() { throw 'boom' })")
}

pub fn array_filter_basic_test() -> Nil {
  assert_normal(
    "[1,2,3,4].filter(function(x) { return x % 2 === 0 }).join(',')",
    KStr("2,4"),
  )
}

pub fn array_filter_all_false_test() -> Nil {
  assert_normal(
    "[1,2,3].filter(function() { return false }).length",
    KNum(JFloat(0.0)),
  )
}

pub fn array_filter_truthy_coercion_test() -> Nil {
  assert_normal(
    "[0,1,2,0,3].filter(function(x) { return x }).join(',')",
    KStr("1,2,3"),
  )
}

pub fn array_every_all_true_test() -> Nil {
  assert_normal("[1,2,3].every(function(x) { return x > 0 })", KBool(True))
}

pub fn array_every_one_false_test() -> Nil {
  assert_normal("[1,2,-1,3].every(function(x) { return x > 0 })", KBool(False))
}

pub fn array_every_empty_test() -> Nil {
  assert_normal("[].every(function() { return false })", KBool(True))
}

pub fn array_every_short_circuit_test() -> Nil {
  assert_normal(
    "var n = 0; [1,0,1,1].every(function(x) { n++; return x }); n",
    KNum(JFloat(2.0)),
  )
}

pub fn array_some_one_true_test() -> Nil {
  assert_normal("[1,2,3].some(function(x) { return x === 2 })", KBool(True))
}

pub fn array_some_all_false_test() -> Nil {
  assert_normal("[1,2,3].some(function(x) { return x > 5 })", KBool(False))
}

pub fn array_some_empty_test() -> Nil {
  assert_normal("[].some(function() { return true })", KBool(False))
}

pub fn array_some_short_circuit_test() -> Nil {
  assert_normal(
    "var n = 0; [0,0,1,1].some(function(x) { n++; return x }); n",
    KNum(JFloat(3.0)),
  )
}

pub fn array_find_basic_test() -> Nil {
  assert_normal("[1,2,3].find(function(x) { return x > 1 })", KNum(JFloat(2.0)))
}

pub fn array_find_not_found_test() -> Nil {
  assert_normal("[1,2,3].find(function(x) { return x > 5 })", KUndef)
}

pub fn array_find_index_basic_test() -> Nil {
  assert_normal(
    "[1,2,3].findIndex(function(x) { return x > 1 })",
    KNum(JFloat(1.0)),
  )
}

pub fn array_find_index_not_found_test() -> Nil {
  assert_normal(
    "[1,2,3].findIndex(function(x) { return x > 5 })",
    KNum(JFloat(-1.0)),
  )
}

pub fn array_reduce_basic_test() -> Nil {
  assert_normal(
    "[1,2,3,4].reduce(function(a,b) { return a + b })",
    KNum(JFloat(10.0)),
  )
}

pub fn array_reduce_with_init_test() -> Nil {
  assert_normal(
    "[1,2,3].reduce(function(a,b) { return a + b }, 10)",
    KNum(JFloat(16.0)),
  )
}

pub fn array_reduce_empty_with_init_test() -> Nil {
  assert_normal(
    "[].reduce(function(a,b) { return a + b }, 42)",
    KNum(JFloat(42.0)),
  )
}

pub fn array_reduce_empty_no_init_throws_test() -> Nil {
  assert_thrown("[].reduce(function(a,b) { return a + b })")
}

pub fn array_reduce_empty_error_message_test() -> Nil {
  assert_normal(
    "try { [].reduce(function(){}) } catch (e) { e.message }",
    KStr("Reduce of empty array with no initial value"),
  )
}

pub fn array_reduce_single_no_init_test() -> Nil {
  assert_normal("[5].reduce(function(a,b) { return a + b })", KNum(JFloat(5.0)))
}

pub fn array_reduce_index_arg_test() -> Nil {
  assert_normal(
    "[10,20,30].reduce(function(a,b,i) { return a + i }, 0)",
    KNum(JFloat(3.0)),
  )
}

pub fn array_reduce_right_basic_test() -> Nil {
  assert_normal(
    "[1,2,3].reduceRight(function(a,b) { return a - b })",
    KNum(JFloat(0.0)),
  )
}

pub fn array_reduce_right_with_init_test() -> Nil {
  assert_normal(
    "[1,2,3].reduceRight(function(a,b) { return a - b }, 10)",
    KNum(JFloat(4.0)),
  )
}

pub fn array_reduce_right_order_test() -> Nil {
  assert_normal(
    "['a','b','c'].reduceRight(function(a,b) { return a + b })",
    KStr("cba"),
  )
}

pub fn array_reduce_right_empty_throws_test() -> Nil {
  assert_thrown("[].reduceRight(function(a,b) { return a })")
}

pub fn array_map_callback_can_read_array_test() -> Nil {
  assert_normal(
    "[1,2,3].map(function(v,i,a) { return a.length }).join(',')",
    KStr("3,3,3"),
  )
}

pub fn array_map_on_plain_object_test() -> Nil {
  assert_normal(
    "Array.prototype.map.call({0:1, 1:2, length:2}, function(x){return x*10}).join(',')",
    KStr("10,20"),
  )
}

pub fn array_for_each_on_plain_object_test() -> Nil {
  assert_normal(
    "var s = ''; Array.prototype.forEach.call({0:'a', 1:'b', 2:'c', length:3}, function(v,i){s += i + v}); s",
    KStr("0a1b2c"),
  )
}

pub fn array_join_on_plain_object_test() -> Nil {
  assert_normal(
    "Array.prototype.join.call({0:'x', 1:'y', length:2}, '-')",
    KStr("x-y"),
  )
}

pub fn array_like_skips_holes_test() -> Nil {
  assert_normal(
    "var r = []; Array.prototype.forEach.call({0:'a', 2:'c', length:3}, function(v,i){r.push(i)}); r.join(',')",
    KStr("0,2"),
  )
}

pub fn array_like_length_coercion_test() -> Nil {
  assert_normal(
    "Array.prototype.map.call({0:'a', 1:'b', 2:'c', length:'2.9'}, function(v){return v.toUpperCase()}).join(',')",
    KStr("A,B"),
  )
}

pub fn array_like_negative_length_test() -> Nil {
  assert_normal(
    "Array.prototype.map.call({0:'x', length:-5}, function(v){return v}).length",
    KNum(JFloat(0.0)),
  )
}

pub fn array_like_missing_length_test() -> Nil {
  assert_normal(
    "Array.prototype.map.call({0:'x', 1:'y'}, function(v){return v}).length",
    KNum(JFloat(0.0)),
  )
}

pub fn array_index_of_on_string_test() -> Nil {
  assert_normal("Array.prototype.indexOf.call('abc', 'b')", KNum(JFloat(1.0)))
}

pub fn array_map_on_string_test() -> Nil {
  assert_normal(
    "Array.prototype.map.call('abc', function(c){return c.toUpperCase()}).join('')",
    KStr("ABC"),
  )
}

pub fn array_slice_on_arguments_test() -> Nil {
  assert_normal(
    "(function(){ return Array.prototype.slice.call(arguments).join(',') })(10, 20, 30)",
    KStr("10,20,30"),
  )
}

pub fn array_map_on_arguments_test() -> Nil {
  assert_normal(
    "(function(){ return Array.prototype.map.call(arguments, function(x){return x+1}).join(',') })(1, 2, 3)",
    KStr("2,3,4"),
  )
}

pub fn array_filter_on_plain_object_test() -> Nil {
  assert_normal(
    "Array.prototype.filter.call({0:1, 1:2, 2:3, length:3}, function(x){return x > 1}).join(',')",
    KStr("2,3"),
  )
}

pub fn array_method_on_number_this_test() -> Nil {
  assert_normal(
    "Array.prototype.map.call(5, function(x){return x}).length",
    KNum(JFloat(0.0)),
  )
}

pub fn array_from_closes_iterator_when_mapfn_throws_test() -> Nil {
  assert_normal(
    "var log = [];
     function* g() { try { yield 1; yield 2; } finally { log.push('finally'); } }
     try { Array.from(g(), function () { throw 'boom'; }); }
     catch (e) { log.push('caught:' + e); }
     log.join('|')",
    KStr("finally|caught:boom"),
  )
}

pub fn array_reduce_on_plain_object_test() -> Nil {
  assert_normal(
    "Array.prototype.reduce.call({0:1, 1:2, 2:3, length:3}, function(a,b){return a+b})",
    KNum(JFloat(6.0)),
  )
}

pub fn array_pop_on_plain_object_reads_correctly_test() -> Nil {
  assert_normal("Array.prototype.pop.call({0:'a', 1:'b', length:2})", KStr("b"))
}

pub fn array_pop_on_plain_object_does_not_corrupt_kind_test() -> Nil {
  assert_normal(
    "var o = {0:'a', 1:'b', length:2}; Array.prototype.pop.call(o); Array.isArray(o)",
    KBool(False),
  )
}

pub fn object_is_nan_test() -> Nil {
  assert_normal("Object.is(NaN, NaN)", KBool(True))
}

pub fn object_is_pos_neg_zero_test() -> Nil {
  assert_normal("Object.is(0, -0)", KBool(False))
}

pub fn object_is_neg_neg_zero_test() -> Nil {
  assert_normal("Object.is(-0, -0)", KBool(True))
}

pub fn object_is_pos_pos_zero_test() -> Nil {
  assert_normal("Object.is(0, 0)", KBool(True))
}

pub fn object_is_equal_numbers_test() -> Nil {
  assert_normal("Object.is(42, 42)", KBool(True))
}

pub fn object_is_unequal_numbers_test() -> Nil {
  assert_normal("Object.is(1, 2)", KBool(False))
}

pub fn object_is_strings_test() -> Nil {
  assert_normal("Object.is('a', 'a')", KBool(True))
}

pub fn object_is_null_null_test() -> Nil {
  assert_normal("Object.is(null, null)", KBool(True))
}

pub fn object_is_undefined_undefined_test() -> Nil {
  assert_normal("Object.is(undefined, undefined)", KBool(True))
}

pub fn object_is_no_args_test() -> Nil {
  assert_normal("Object.is()", KBool(True))
}

pub fn object_is_different_types_test() -> Nil {
  assert_normal("Object.is(1, '1')", KBool(False))
}

pub fn object_is_same_ref_test() -> Nil {
  assert_normal("var o = {}; Object.is(o, o)", KBool(True))
}

pub fn object_is_different_ref_test() -> Nil {
  assert_normal("Object.is({}, {})", KBool(False))
}

pub fn object_create_null_proto_test() -> Nil {
  assert_normal(
    "Object.getPrototypeOf(Object.create(null)) === null",
    KBool(True),
  )
}

pub fn object_create_object_proto_test() -> Nil {
  assert_normal(
    "var p = {x: 1}; var o = Object.create(p); o.x",
    KNum(JFloat(1.0)),
  )
}

pub fn object_create_with_props_test() -> Nil {
  assert_normal(
    "Object.create(null, {a: {value: 42, enumerable: true}}).a",
    KNum(JFloat(42.0)),
  )
}

pub fn object_create_throws_on_number_test() -> Nil {
  assert_thrown("Object.create(5)")
}

pub fn object_create_throws_on_undefined_test() -> Nil {
  assert_thrown("Object.create(undefined)")
}

pub fn object_create_throws_on_string_test() -> Nil {
  assert_thrown("Object.create('foo')")
}

pub fn object_create_returns_type_error_test() -> Nil {
  assert_normal(
    "try { Object.create(5) } catch (e) { e instanceof TypeError }",
    KBool(True),
  )
}

pub fn instanceof_native_constructor_test() -> Nil {
  assert_normal("[] instanceof Array", KBool(True))
}

pub fn instanceof_native_constructor_error_test() -> Nil {
  assert_normal("new TypeError('x') instanceof TypeError", KBool(True))
}

pub fn instanceof_native_constructor_error_chain_test() -> Nil {
  assert_normal("new TypeError('x') instanceof Error", KBool(True))
}

pub fn instanceof_native_constructor_false_test() -> Nil {
  assert_normal("[] instanceof TypeError", KBool(False))
}

pub fn object_assign_basic_test() -> Nil {
  assert_normal("Object.assign({a:1}, {b:2}).b", KNum(JFloat(2.0)))
}

pub fn object_assign_overwrite_test() -> Nil {
  assert_normal("Object.assign({a:1}, {a:2}).a", KNum(JFloat(2.0)))
}

pub fn object_assign_multiple_sources_test() -> Nil {
  assert_normal("Object.assign({}, {a:1}, {b:2}, {c:3}).c", KNum(JFloat(3.0)))
}

pub fn object_assign_returns_target_test() -> Nil {
  assert_normal("var t = {}; Object.assign(t, {a:1}) === t", KBool(True))
}

pub fn object_assign_skips_null_source_test() -> Nil {
  assert_normal("Object.assign({}, null, {a:1}).a", KNum(JFloat(1.0)))
}

pub fn object_assign_skips_undefined_source_test() -> Nil {
  assert_normal("Object.assign({}, undefined, {a:1}).a", KNum(JFloat(1.0)))
}

pub fn object_assign_throws_on_null_target_test() -> Nil {
  assert_thrown("Object.assign(null)")
}

pub fn object_assign_throws_on_undefined_target_test() -> Nil {
  assert_thrown("Object.assign(undefined, {})")
}

pub fn object_assign_later_overrides_earlier_test() -> Nil {
  assert_normal("Object.assign({}, {a:1}, {a:2}, {a:3}).a", KNum(JFloat(3.0)))
}

pub fn object_values_basic_test() -> Nil {
  assert_normal("Object.values({a:1, b:2, c:3}).join(',')", KStr("1,2,3"))
}

pub fn object_values_empty_test() -> Nil {
  assert_normal("Object.values({}).length", KNum(JFloat(0.0)))
}

pub fn object_values_of_arrays_test() -> Nil {
  assert_normal(
    "const hidden = Object.defineProperty([1, 2, 3], 1, { enumerable: false });
    const cut = Object.defineProperty([1, 2, 3], 0, { get() { this.length = 2; return 'g' }, enumerable: true });
    const long = [1, 2, 3];
    long.length = 5;
    const from = [1, 2], copy = Object.values(from);
    copy.push(3);
    from[0] = 9;
    [[1, undefined, 3], [1, , 3], Object.assign([1, 2], { x: 9 }), hidden, cut, long, Object.freeze([1, 2])]
      .map(a => Object.values(a)).concat([from, copy]).map(a => a.length + ':' + a).join(' ')",
    KStr("3:1,,3 2:1,3 3:1,2,9 2:1,3 2:g,2 3:1,2,3 2:1,2 2:9,2 3:1,2,3"),
  )
}

pub fn object_values_throws_on_null_test() -> Nil {
  assert_thrown("Object.values(null)")
}

pub fn object_values_coerces_number_test() -> Nil {
  assert_normal("Object.values(5).length", KNum(JFloat(0.0)))
}

pub fn object_entries_basic_test() -> Nil {
  assert_normal("Object.entries({a:1}).length", KNum(JFloat(1.0)))
}

pub fn object_entries_pair_test() -> Nil {
  assert_normal(
    "var e = Object.entries({x:42})[0]; e[0] + '=' + e[1]",
    KStr("x=42"),
  )
}

pub fn object_entries_multiple_test() -> Nil {
  assert_normal("Object.entries({a:1, b:2}).length", KNum(JFloat(2.0)))
}

pub fn object_entries_throws_on_undefined_test() -> Nil {
  assert_thrown("Object.entries(undefined)")
}

pub fn object_has_own_true_test() -> Nil {
  assert_normal("Object.hasOwn({a:1}, 'a')", KBool(True))
}

pub fn object_has_own_false_test() -> Nil {
  assert_normal("Object.hasOwn({a:1}, 'b')", KBool(False))
}

pub fn object_has_own_not_inherited_test() -> Nil {
  assert_normal(
    "var p = {x:1}; var o = Object.create(p); Object.hasOwn(o, 'x')",
    KBool(False),
  )
}

pub fn object_has_own_throws_on_null_test() -> Nil {
  assert_thrown("Object.hasOwn(null, 'x')")
}

pub fn object_has_own_throws_on_undefined_test() -> Nil {
  assert_thrown("Object.hasOwn(undefined, 'x')")
}

pub fn object_get_prototype_of_basic_test() -> Nil {
  assert_normal(
    "var p = {}; var o = Object.create(p); Object.getPrototypeOf(o) === p",
    KBool(True),
  )
}

pub fn object_get_prototype_of_null_proto_test() -> Nil {
  assert_normal(
    "Object.getPrototypeOf(Object.create(null)) === null",
    KBool(True),
  )
}

pub fn object_get_prototype_of_plain_test() -> Nil {
  assert_normal("Object.getPrototypeOf({}) === Object.prototype", KBool(True))
}

pub fn object_get_prototype_of_number_test() -> Nil {
  assert_normal("Object.getPrototypeOf(5) === Number.prototype", KBool(True))
}

pub fn object_get_prototype_of_throws_on_null_test() -> Nil {
  assert_thrown("Object.getPrototypeOf(null)")
}

pub fn object_get_prototype_of_throws_on_undefined_test() -> Nil {
  assert_thrown("Object.getPrototypeOf(undefined)")
}

pub fn object_set_prototype_of_basic_test() -> Nil {
  assert_normal(
    "var p = {x:1}; var o = {}; Object.setPrototypeOf(o, p); o.x",
    KNum(JFloat(1.0)),
  )
}

pub fn object_set_prototype_of_null_test() -> Nil {
  assert_normal(
    "var o = {}; Object.setPrototypeOf(o, null); Object.getPrototypeOf(o) === null",
    KBool(True),
  )
}

pub fn object_set_prototype_of_returns_target_test() -> Nil {
  assert_normal("var o = {}; Object.setPrototypeOf(o, null) === o", KBool(True))
}

pub fn object_set_prototype_of_throws_on_null_target_test() -> Nil {
  assert_thrown("Object.setPrototypeOf(null, {})")
}

pub fn object_set_prototype_of_throws_on_undefined_target_test() -> Nil {
  assert_thrown("Object.setPrototypeOf(undefined, {})")
}

pub fn object_set_prototype_of_throws_on_invalid_proto_test() -> Nil {
  assert_thrown("Object.setPrototypeOf({}, 5)")
}

pub fn object_set_prototype_of_primitive_target_passthrough_test() -> Nil {
  assert_normal("Object.setPrototypeOf(5, null)", KNum(JFloat(5.0)))
}

pub fn object_set_prototype_of_cycle_throws_test() -> Nil {
  assert_thrown("var a = {}; Object.setPrototypeOf(a, a)")
}

pub fn object_set_prototype_of_cycle_indirect_throws_test() -> Nil {
  assert_thrown(
    "var a = {}; var b = Object.create(a); Object.setPrototypeOf(a, b)",
  )
}

pub fn object_set_prototype_of_cycle_error_message_test() -> Nil {
  assert_normal(
    "try { var a = {}; Object.setPrototypeOf(a, a) } catch (e) { e.message }",
    KStr("Cyclic __proto__ value"),
  )
}

pub fn object_set_prototype_of_cycle_is_type_error_test() -> Nil {
  assert_normal(
    "try { var a = {}; Object.setPrototypeOf(a, a) } catch (e) { e instanceof TypeError }",
    KBool(True),
  )
}

pub fn object_set_prototype_of_no_false_positive_test() -> Nil {
  assert_normal(
    "var proto = {}; var a = Object.create(proto); var b = {}; "
      <> "Object.setPrototypeOf(b, proto); "
      <> "Object.getPrototypeOf(b) === proto",
    KBool(True),
  )
}

pub fn object_define_properties_basic_test() -> Nil {
  assert_normal(
    "var o = {}; Object.defineProperties(o, {a: {value: 1, enumerable: true}}); o.a",
    KNum(JFloat(1.0)),
  )
}

pub fn object_define_properties_multiple_test() -> Nil {
  assert_normal(
    "var o = {}; Object.defineProperties(o, {a: {value: 1}, b: {value: 2}}); o.a + o.b",
    KNum(JFloat(3.0)),
  )
}

pub fn object_define_properties_returns_target_test() -> Nil {
  assert_normal("var o = {}; Object.defineProperties(o, {}) === o", KBool(True))
}

pub fn object_define_properties_throws_on_non_object_target_test() -> Nil {
  assert_thrown("Object.defineProperties(5, {})")
}

pub fn object_define_properties_throws_on_null_props_test() -> Nil {
  assert_thrown("Object.defineProperties({}, null)")
}

pub fn object_define_properties_primitive_props_no_throw_test() -> Nil {
  assert_normal("var o = {}; Object.defineProperties(o, 5) === o", KBool(True))
}

pub fn object_define_properties_throws_on_non_object_descriptor_test() -> Nil {
  assert_thrown("Object.defineProperties({}, {a: 5})")
}

pub fn object_freeze_returns_arg_test() -> Nil {
  assert_normal("var o = {}; Object.freeze(o) === o", KBool(True))
}

pub fn object_freeze_primitive_passthrough_test() -> Nil {
  assert_normal("Object.freeze(5)", KNum(JFloat(5.0)))
}

pub fn object_freeze_null_passthrough_test() -> Nil {
  assert_normal("Object.freeze(null)", KNull)
}

pub fn object_freeze_undefined_passthrough_test() -> Nil {
  assert_normal("Object.freeze(undefined)", KUndef)
}

pub fn object_is_frozen_primitive_test() -> Nil {
  assert_normal("Object.isFrozen(5)", KBool(True))
}

pub fn object_is_frozen_null_test() -> Nil {
  assert_normal("Object.isFrozen(null)", KBool(True))
}

pub fn object_is_frozen_undefined_test() -> Nil {
  assert_normal("Object.isFrozen(undefined)", KBool(True))
}

pub fn object_is_frozen_object_test() -> Nil {
  assert_normal("Object.isFrozen({})", KBool(False))
}

pub fn object_is_extensible_primitive_test() -> Nil {
  assert_normal("Object.isExtensible(5)", KBool(False))
}

pub fn object_is_extensible_null_test() -> Nil {
  assert_normal("Object.isExtensible(null)", KBool(False))
}

pub fn object_is_extensible_object_test() -> Nil {
  assert_normal("Object.isExtensible({})", KBool(True))
}

pub fn object_prevent_extensions_returns_arg_test() -> Nil {
  assert_normal("var o = {}; Object.preventExtensions(o) === o", KBool(True))
}

pub fn object_prevent_extensions_primitive_passthrough_test() -> Nil {
  assert_normal("Object.preventExtensions(5)", KNum(JFloat(5.0)))
}

pub fn object_prevent_extensions_null_passthrough_test() -> Nil {
  assert_normal("Object.preventExtensions(null)", KNull)
}

pub fn object_prevent_extensions_makes_non_extensible_test() -> Nil {
  assert_normal(
    "var o = {}; Object.preventExtensions(o); Object.isExtensible(o)",
    KBool(False),
  )
}

pub fn object_freeze_makes_non_extensible_test() -> Nil {
  assert_normal(
    "var o = {a:1}; Object.freeze(o); Object.isExtensible(o)",
    KBool(False),
  )
}

pub fn object_freeze_makes_frozen_test() -> Nil {
  assert_normal(
    "var o = {a:1}; Object.freeze(o); Object.isFrozen(o)",
    KBool(True),
  )
}

pub fn object_freeze_sets_non_writable_test() -> Nil {
  assert_normal(
    "var o = {a:1}; Object.freeze(o); Object.getOwnPropertyDescriptor(o,'a').writable",
    KBool(False),
  )
}

pub fn object_freeze_sets_non_configurable_test() -> Nil {
  assert_normal(
    "var o = {a:1}; Object.freeze(o); Object.getOwnPropertyDescriptor(o,'a').configurable",
    KBool(False),
  )
}

pub fn object_freeze_preserves_enumerable_test() -> Nil {
  assert_normal(
    "var o = {a:1}; Object.freeze(o); Object.getOwnPropertyDescriptor(o,'a').enumerable",
    KBool(True),
  )
}

pub fn object_prevent_extensions_empty_is_frozen_test() -> Nil {
  assert_normal("Object.isFrozen(Object.preventExtensions({}))", KBool(True))
}

pub fn object_prevent_extensions_nonempty_not_frozen_test() -> Nil {
  assert_normal(
    "var o = {a:1}; Object.preventExtensions(o); Object.isFrozen(o)",
    KBool(False),
  )
}

pub fn object_keys_error_message_test() -> Nil {
  assert_normal(
    "try { Object.keys(null) } catch (e) { e.message }",
    KStr("Cannot convert undefined or null to object"),
  )
}

pub fn reflect_get_test() -> Nil {
  assert_normal_number("Reflect.get({a: 42}, 'a')", 42.0)
}

pub fn reflect_get_receiver_test() -> Nil {
  assert_normal_number(
    "var o = { get x() { return this.y } };
     Reflect.get(o, 'x', {y: 99})",
    99.0,
  )
}

pub fn reflect_set_test() -> Nil {
  assert_normal_number("var o = {}; Reflect.set(o, 'a', 7); o.a", 7.0)
}

pub fn reflect_set_returns_bool_test() -> Nil {
  assert_normal("Reflect.set({}, 'a', 1)", KBool(True))
}

pub fn reflect_set_nonwritable_returns_false_test() -> Nil {
  assert_normal(
    "var o = {}; Object.defineProperty(o, 'a', {value:1, writable:false});
     Reflect.set(o, 'a', 2)",
    KBool(False),
  )
}

pub fn reflect_has_test() -> Nil {
  assert_normal("Reflect.has({a: 1}, 'a')", KBool(True))
}

pub fn reflect_has_proto_test() -> Nil {
  assert_normal("Reflect.has({}, 'toString')", KBool(True))
}

pub fn reflect_has_missing_test() -> Nil {
  assert_normal("Reflect.has({a: 1}, 'b')", KBool(False))
}

pub fn reflect_own_keys_test() -> Nil {
  assert_normal("Reflect.ownKeys({a:1, b:2}).sort().join(',')", KStr("a,b"))
}

pub fn reflect_own_keys_includes_symbols_test() -> Nil {
  assert_normal_number(
    "var s = Symbol('x'); var o = {a:1}; o[s] = 2;
     Reflect.ownKeys(o).length",
    2.0,
  )
}

pub fn reflect_is_extensible_test() -> Nil {
  assert_normal("Reflect.isExtensible({})", KBool(True))
}

pub fn reflect_prevent_extensions_test() -> Nil {
  assert_normal(
    "var o = {}; Reflect.preventExtensions(o); Reflect.isExtensible(o)",
    KBool(False),
  )
}

pub fn reflect_prevent_extensions_returns_true_test() -> Nil {
  assert_normal("Reflect.preventExtensions({})", KBool(True))
}

pub fn reflect_get_prototype_of_test() -> Nil {
  assert_normal("Reflect.getPrototypeOf([]) === Array.prototype", KBool(True))
}

pub fn reflect_set_prototype_of_test() -> Nil {
  assert_normal(
    "var o = {}; Reflect.setPrototypeOf(o, null); Reflect.getPrototypeOf(o)",
    KNull,
  )
}

pub fn reflect_set_prototype_of_returns_bool_test() -> Nil {
  assert_normal("Reflect.setPrototypeOf({}, null)", KBool(True))
}

pub fn reflect_set_prototype_of_nonextensible_test() -> Nil {
  assert_normal(
    "var o = {}; Object.preventExtensions(o);
     Reflect.setPrototypeOf(o, Array.prototype)",
    KBool(False),
  )
}

pub fn reflect_define_property_returns_bool_test() -> Nil {
  assert_normal("Reflect.defineProperty({}, 'a', {value: 1})", KBool(True))
}

pub fn reflect_define_property_failure_returns_false_test() -> Nil {
  assert_normal(
    "var o = Object.freeze({a:1});
     Reflect.defineProperty(o, 'b', {value: 2})",
    KBool(False),
  )
}

pub fn reflect_delete_property_test() -> Nil {
  assert_normal(
    "var o = {a: 1}; Reflect.deleteProperty(o, 'a'); 'a' in o",
    KBool(False),
  )
}

pub fn reflect_delete_property_returns_bool_test() -> Nil {
  assert_normal("Reflect.deleteProperty({a:1}, 'a')", KBool(True))
}

pub fn reflect_delete_nonconfigurable_returns_false_test() -> Nil {
  assert_normal(
    "var o = {}; Object.defineProperty(o, 'a', {value:1, configurable:false});
     Reflect.deleteProperty(o, 'a')",
    KBool(False),
  )
}

pub fn reflect_apply_test() -> Nil {
  assert_normal_number("Reflect.apply(Math.max, undefined, [1, 5, 3])", 5.0)
}

pub fn reflect_construct_basic_test() -> Nil {
  assert_normal(
    "class C { constructor(x) { this.x = x; } } Reflect.construct(C, [42]).x",
    KNum(JFloat(42.0)),
  )
}

pub fn reflect_get_own_property_descriptor_test() -> Nil {
  assert_normal_number(
    "Reflect.getOwnPropertyDescriptor({a:42}, 'a').value",
    42.0,
  )
}

pub fn reflect_throws_on_nonobject_test() -> Nil {
  assert_thrown("Reflect.get(5, 'x')")
}

pub fn reflect_throws_on_null_test() -> Nil {
  assert_thrown("Reflect.has(null, 'x')")
}

pub fn reflect_to_string_tag_test() -> Nil {
  assert_normal(
    "Object.prototype.toString.call(Reflect)",
    KStr("[object Reflect]"),
  )
}

pub fn object_gopn_basic_test() -> Nil {
  assert_normal(
    "var obj = {a: 1, b: 2};
     var names = Object.getOwnPropertyNames(obj);
     names.length",
    KNum(JFloat(2.0)),
  )
}

pub fn object_gopn_includes_non_enumerable_test() -> Nil {
  assert_normal(
    "var obj = {a: 1};
     Object.defineProperty(obj, 'b', {value: 2, enumerable: false});
     Object.getOwnPropertyNames(obj).length",
    KNum(JFloat(2.0)),
  )
}

pub fn object_keys_basic_test() -> Nil {
  assert_normal(
    "var obj = {a: 1, b: 2};
     Object.keys(obj).length",
    KNum(JFloat(2.0)),
  )
}

pub fn object_keys_excludes_non_enumerable_test() -> Nil {
  assert_normal(
    "var obj = {a: 1};
     Object.defineProperty(obj, 'b', {value: 2, enumerable: false});
     Object.keys(obj).length",
    KNum(JFloat(1.0)),
  )
}

pub fn has_own_property_basic_test() -> Nil {
  assert_normal(
    "var obj = {x: 1};
     obj.hasOwnProperty('x')",
    KBool(True),
  )
}

pub fn has_own_property_missing_test() -> Nil {
  assert_normal(
    "var obj = {x: 1};
     obj.hasOwnProperty('y')",
    KBool(False),
  )
}

pub fn has_own_property_inherited_test() -> Nil {
  assert_normal(
    "function Foo() {}
     Foo.prototype.bar = 1;
     var f = new Foo();
     '' + f.hasOwnProperty('bar') + ',' + ('bar' in f)",
    KStr("false,true"),
  )
}

pub fn has_own_property_via_call_test() -> Nil {
  assert_normal(
    "var hasOwn = Object.prototype.hasOwnProperty;
     var obj = {x: 1};
     hasOwn.call(obj, 'x')",
    KBool(True),
  )
}

pub fn test262_property_helper_pattern_test() -> Nil {
  assert_normal(
    "var __defineProperty = Object.defineProperty;
     var __getOwnPropertyDescriptor = Object.getOwnPropertyDescriptor;
     var __getOwnPropertyNames = Object.getOwnPropertyNames;
     var __hasOwnProperty = Function.prototype.call.bind(Object.prototype.hasOwnProperty);
     var obj = {a: 1};
     __defineProperty(obj, 'b', {value: 2, enumerable: false, writable: true, configurable: true});
     var desc = __getOwnPropertyDescriptor(obj, 'b');
     var names = __getOwnPropertyNames(obj);
     '' + desc.value + ',' + desc.enumerable + ',' + __hasOwnProperty(obj, 'a') + ',' + names.length",
    KStr("2,false,true,2"),
  )
}

pub fn array_join_default_separator_test() -> Nil {
  assert_normal("[1,2,3].join()", KStr("1,2,3"))
}

pub fn array_join_custom_separator_test() -> Nil {
  assert_normal("[1,2,3].join('-')", KStr("1-2-3"))
}

pub fn array_join_empty_array_test() -> Nil {
  assert_normal("[].join()", KStr(""))
}

pub fn array_join_undefined_null_elements_test() -> Nil {
  assert_normal("[1,undefined,null,2].join(',')", KStr("1,,,2"))
}

pub fn array_join_single_element_test() -> Nil {
  assert_normal("[42].join(',')", KStr("42"))
}

pub fn array_join_empty_separator_test() -> Nil {
  assert_normal("[1,2,3].join('')", KStr("123"))
}

pub fn array_push_basic_test() -> Nil {
  assert_normal(
    "var a = [1,2]; a.push(3); '' + a[0] + ',' + a[1] + ',' + a[2] + ',' + a.length",
    KStr("1,2,3,3"),
  )
}

pub fn array_push_multiple_args_test() -> Nil {
  assert_normal("var a = []; a.push(1,2,3); a.length", KNum(JFloat(3.0)))
}

pub fn array_push_returns_length_test() -> Nil {
  assert_normal("var a = [10]; a.push(20)", KNum(JFloat(2.0)))
}

pub fn property_is_enumerable_own_enumerable_test() -> Nil {
  assert_normal("var o = {a: 1}; o.propertyIsEnumerable('a')", KBool(True))
}

pub fn property_is_enumerable_non_enumerable_test() -> Nil {
  assert_normal(
    "var o = {};
     Object.defineProperty(o, 'x', {value: 1, enumerable: false});
     o.propertyIsEnumerable('x')",
    KBool(False),
  )
}

pub fn property_is_enumerable_inherited_test() -> Nil {
  assert_normal("var o = {}; o.propertyIsEnumerable('toString')", KBool(False))
}

pub fn property_is_enumerable_missing_test() -> Nil {
  assert_normal("var o = {}; o.propertyIsEnumerable('nope')", KBool(False))
}

pub fn math_pow_basic_test() -> Nil {
  assert_normal("Math.pow(2, 10)", KNum(JFloat(1024.0)))
}

pub fn math_pow_zero_exponent_test() -> Nil {
  assert_normal("Math.pow(5, 0)", KNum(JFloat(1.0)))
}

pub fn math_pow_fractional_test() -> Nil {
  assert_normal("Math.pow(4, 0.5)", KNum(JFloat(2.0)))
}

pub fn math_pow_two_32_test() -> Nil {
  assert_normal("Math.pow(2, 32)", KNum(JFloat(4_294_967_296.0)))
}

pub fn string_length_test() -> Nil {
  assert_normal("'hello'.length", KNum(JFloat(5.0)))
}

pub fn string_length_empty_test() -> Nil {
  assert_normal("''.length", KNum(JFloat(0.0)))
}

pub fn string_index_test() -> Nil {
  assert_normal("'hello'[0]", KStr("h"))
}

pub fn string_index_last_test() -> Nil {
  assert_normal("'hello'[4]", KStr("o"))
}

pub fn string_index_out_of_bounds_test() -> Nil {
  assert_normal("'hello'[10]", KUndef)
}

pub fn string_index_negative_test() -> Nil {
  assert_normal("'hello'[-1]", KUndef)
}

pub fn string_length_via_var_test() -> Nil {
  assert_normal("var s = 'abc'; s.length", KNum(JFloat(3.0)))
}

pub fn string_char_at_test() -> Nil {
  assert_normal("'hello'.charAt(1)", KStr("e"))
}

pub fn string_char_at_oob_test() -> Nil {
  assert_normal("'hello'.charAt(10)", KStr(""))
}

pub fn string_char_code_at_test() -> Nil {
  assert_normal("'A'.charCodeAt(0)", KNum(JFloat(65.0)))
}

pub fn string_char_code_at_oob_test() -> Nil {
  assert_normal("'A'.charCodeAt(5)", KNum(JNan))
}

pub fn string_index_of_test() -> Nil {
  assert_normal("'hello world'.indexOf('world')", KNum(JFloat(6.0)))
}

pub fn string_index_of_not_found_test() -> Nil {
  assert_normal("'hello'.indexOf('xyz')", KNum(JFloat(-1.0)))
}

pub fn string_index_of_from_test() -> Nil {
  assert_normal("'abcabc'.indexOf('abc', 1)", KNum(JFloat(3.0)))
}

pub fn string_last_index_of_test() -> Nil {
  assert_normal("'abcabc'.lastIndexOf('abc')", KNum(JFloat(3.0)))
}

pub fn string_includes_test() -> Nil {
  assert_normal("'hello world'.includes('world')", KBool(True))
}

pub fn string_includes_false_test() -> Nil {
  assert_normal("'hello'.includes('xyz')", KBool(False))
}

pub fn string_starts_with_test() -> Nil {
  assert_normal("'hello'.startsWith('hel')", KBool(True))
}

pub fn string_starts_with_false_test() -> Nil {
  assert_normal("'hello'.startsWith('ell')", KBool(False))
}

pub fn string_ends_with_test() -> Nil {
  assert_normal("'hello'.endsWith('llo')", KBool(True))
}

pub fn string_ends_with_false_test() -> Nil {
  assert_normal("'hello'.endsWith('hel')", KBool(False))
}

pub fn string_slice_test() -> Nil {
  assert_normal("'hello'.slice(1, 3)", KStr("el"))
}

pub fn string_slice_negative_test() -> Nil {
  assert_normal("'hello'.slice(-3)", KStr("llo"))
}

pub fn string_slice_no_end_test() -> Nil {
  assert_normal("'hello'.slice(2)", KStr("llo"))
}

pub fn string_substring_test() -> Nil {
  assert_normal("'hello'.substring(1, 3)", KStr("el"))
}

pub fn string_substring_swap_test() -> Nil {
  assert_normal("'hello'.substring(3, 1)", KStr("el"))
}

pub fn string_to_lower_case_test() -> Nil {
  assert_normal("'HELLO'.toLowerCase()", KStr("hello"))
}

pub fn string_to_upper_case_test() -> Nil {
  assert_normal("'hello'.toUpperCase()", KStr("HELLO"))
}

pub fn string_trim_test() -> Nil {
  assert_normal("'  hello  '.trim()", KStr("hello"))
}

pub fn string_trim_start_test() -> Nil {
  assert_normal("'  hello  '.trimStart()", KStr("hello  "))
}

pub fn string_trim_end_test() -> Nil {
  assert_normal("'  hello  '.trimEnd()", KStr("  hello"))
}

pub fn string_prototype_concat_test() -> Nil {
  assert_normal("'hello'.concat(' ', 'world')", KStr("hello world"))
}

pub fn string_repeat_test() -> Nil {
  assert_normal("'ab'.repeat(3)", KStr("ababab"))
}

pub fn string_pad_start_test() -> Nil {
  assert_normal("'5'.padStart(3, '0')", KStr("005"))
}

pub fn string_pad_end_test() -> Nil {
  assert_normal("'5'.padEnd(3, '0')", KStr("500"))
}

pub fn string_at_test() -> Nil {
  assert_normal("'hello'.at(0)", KStr("h"))
}

pub fn string_at_negative_test() -> Nil {
  assert_normal("'hello'.at(-1)", KStr("o"))
}

pub fn string_at_oob_test() -> Nil {
  assert_normal("'hello'.at(10)", KUndef)
}

pub fn string_to_string_test() -> Nil {
  assert_normal("'hello'.toString()", KStr("hello"))
}

pub fn string_value_of_test() -> Nil {
  assert_normal("'hello'.valueOf()", KStr("hello"))
}

pub fn math_abs_positive_test() -> Nil {
  assert_normal("Math.abs(5)", KNum(JFloat(5.0)))
}

pub fn math_abs_negative_test() -> Nil {
  assert_normal("Math.abs(-5)", KNum(JFloat(5.0)))
}

pub fn math_abs_zero_test() -> Nil {
  assert_normal("Math.abs(0)", KNum(JFloat(0.0)))
}

pub fn math_floor_test() -> Nil {
  assert_normal("Math.floor(4.7)", KNum(JFloat(4.0)))
}

pub fn math_floor_negative_test() -> Nil {
  assert_normal("Math.floor(-4.1)", KNum(JFloat(-5.0)))
}

pub fn math_ceil_test() -> Nil {
  assert_normal("Math.ceil(4.1)", KNum(JFloat(5.0)))
}

pub fn math_ceil_negative_test() -> Nil {
  assert_normal("Math.ceil(-4.7)", KNum(JFloat(-4.0)))
}

pub fn math_round_test() -> Nil {
  assert_normal("Math.round(4.5)", KNum(JFloat(5.0)))
}

pub fn math_round_down_test() -> Nil {
  assert_normal("Math.round(4.4)", KNum(JFloat(4.0)))
}

pub fn math_round_negative_half_test() -> Nil {
  assert_normal("Math.round(-0.5)", KNum(JFloat(-0.0)))
}

pub fn mul_infinity_by_neg_zero_test() -> Nil {
  assert_normal("Infinity * -0", KNum(JNan))
}

pub fn mul_neg_zero_by_neg_infinity_test() -> Nil {
  assert_normal("(-0) * -Infinity", KNum(JNan))
}

pub fn math_trunc_positive_test() -> Nil {
  assert_normal("Math.trunc(4.9)", KNum(JFloat(4.0)))
}

pub fn math_trunc_negative_test() -> Nil {
  assert_normal("Math.trunc(-4.9)", KNum(JFloat(-4.0)))
}

pub fn math_sqrt_test() -> Nil {
  assert_normal("Math.sqrt(9)", KNum(JFloat(3.0)))
}

pub fn math_sqrt_negative_test() -> Nil {
  assert_normal("Math.sqrt(-1)", KNum(JNan))
}

pub fn math_max_test() -> Nil {
  assert_normal("Math.max(1, 3, 2)", KNum(JFloat(3.0)))
}

pub fn math_min_test() -> Nil {
  assert_normal("Math.min(1, 3, 2)", KNum(JFloat(1.0)))
}

pub fn math_max_no_args_test() -> Nil {
  assert_normal("Math.max()", KNum(JNegInf))
}

pub fn math_min_no_args_test() -> Nil {
  assert_normal("Math.min()", KNum(JPosInf))
}

pub fn math_pi_test() -> Nil {
  assert_normal("Math.PI", KNum(JFloat(3.141592653589793)))
}

pub fn math_e_test() -> Nil {
  assert_normal("Math.E", KNum(JFloat(2.718281828459045)))
}

pub fn math_pi_computation_test() -> Nil {
  assert_normal("Math.floor(Math.PI)", KNum(JFloat(3.0)))
}

pub fn math_exp_overflow_test() -> Nil {
  assert_normal("Math.exp(1000)", KNum(JPosInf))
}

pub fn math_pow_overflow_test() -> Nil {
  assert_normal("Math.pow(1e300, 2)", KNum(JPosInf))
}

pub fn exp_operator_overflow_test() -> Nil {
  assert_normal("1e300 ** 2", KNum(JPosInf))
}

pub fn exp_operator_overflow_negative_odd_test() -> Nil {
  assert_normal("(-1e300) ** 3", KNum(JNegInf))
}

pub fn math_cosh_overflow_test() -> Nil {
  assert_normal("Math.cosh(1000)", KNum(JPosInf))
}

pub fn math_sinh_overflow_test() -> Nil {
  assert_normal("Math.sinh(1000)", KNum(JPosInf))
}

pub fn math_sinh_overflow_negative_test() -> Nil {
  assert_normal("Math.sinh(-1000)", KNum(JNegInf))
}

pub fn math_expm1_overflow_test() -> Nil {
  assert_normal("Math.expm1(1000)", KNum(JPosInf))
}

pub fn math_fround_overflow_test() -> Nil {
  assert_normal("Math.fround(1e300)", KNum(JPosInf))
}

pub fn math_fround_overflow_negative_test() -> Nil {
  assert_normal("Math.fround(-1e300)", KNum(JNegInf))
}

pub fn math_fround_finite_test() -> Nil {
  assert_normal("Math.fround(5.5)", KNum(JFloat(5.5)))
}

pub fn math_fround_rounds_to_float32_test() -> Nil {
  assert_normal("Math.fround(1.1)", KNum(JFloat(1.100000023841858)))
}

pub fn math_expm1_tiny_test() -> Nil {
  assert_normal("Math.expm1(1e-16)", KNum(JFloat(1.0e-16)))
}

pub fn math_log1p_tiny_test() -> Nil {
  assert_normal("Math.log1p(1e-16)", KNum(JFloat(1.0e-16)))
}

pub fn math_expm1_large_no_intermediate_overflow_test() -> Nil {
  assert_normal(
    "Math.expm1(708) > 3.0e307 && Math.expm1(708) < 3.1e307",
    KBool(True),
  )
}

pub fn math_log1p_large_no_intermediate_overflow_test() -> Nil {
  assert_normal("Math.log1p(1e308) === Math.log(1e308)", KBool(True))
}

pub fn math_expm1_small_precision_test() -> Nil {
  assert_normal(
    "Math.abs(Math.expm1(1e-10) / 1e-10 - 1 - 5e-11) < 1e-13",
    KBool(True),
  )
}

pub fn math_log1p_small_precision_test() -> Nil {
  assert_normal(
    "Math.abs(Math.log1p(1e-10) / 1e-10 - 1 + 5e-11) < 1e-13",
    KBool(True),
  )
}

pub fn string_split_length_test() -> Nil {
  assert_normal("'a,b,c'.split(',').length", KNum(JFloat(3.0)))
}

pub fn string_split_rejoin_test() -> Nil {
  assert_normal("'a,b,c'.split(',').join('-')", KStr("a-b-c"))
}

pub fn string_split_empty_sep_test() -> Nil {
  assert_normal("'abc'.split('').length", KNum(JFloat(3.0)))
}

pub fn string_split_no_match_test() -> Nil {
  assert_normal("'abc'.split('x').length", KNum(JFloat(1.0)))
}

pub fn compound_dot_member_add_test() -> Nil {
  assert_normal("var o = {x: 1}; o.x += 2; o.x", KNum(JFloat(3.0)))
}

pub fn compound_dot_member_sub_test() -> Nil {
  assert_normal("var o = {x: 10}; o.x -= 3; o.x", KNum(JFloat(7.0)))
}

pub fn compound_dot_member_mul_test() -> Nil {
  assert_normal("var o = {x: 5}; o.x *= 4; o.x", KNum(JFloat(20.0)))
}

pub fn string_constructor_coerce_number_test() -> Nil {
  assert_normal("String(42)", KStr("42"))
}

pub fn string_constructor_coerce_bool_test() -> Nil {
  assert_normal("String(true)", KStr("true"))
}

pub fn string_constructor_no_args_test() -> Nil {
  assert_normal("String()", KStr(""))
}

pub fn string_constructor_coerce_undefined_test() -> Nil {
  assert_normal("String(undefined)", KStr("undefined"))
}

pub fn number_constructor_coerce_string_test() -> Nil {
  assert_normal("Number('42')", KNum(JFloat(42.0)))
}

pub fn number_constructor_coerce_bool_test() -> Nil {
  assert_normal("Number(true)", KNum(JFloat(1.0)))
}

pub fn number_constructor_no_args_test() -> Nil {
  assert_normal("Number()", KNum(JFloat(0.0)))
}

pub fn number_constructor_nan_test() -> Nil {
  assert_normal("Number('abc')", KNum(JNan))
}

pub fn boolean_constructor_truthy_test() -> Nil {
  assert_normal("Boolean(1)", KBool(True))
}

pub fn boolean_constructor_falsy_test() -> Nil {
  assert_normal("Boolean(0)", KBool(False))
}

pub fn boolean_constructor_empty_string_test() -> Nil {
  assert_normal("Boolean('')", KBool(False))
}

pub fn boolean_constructor_no_args_test() -> Nil {
  assert_normal("Boolean()", KBool(False))
}

pub fn boolean_constructor_object_truthy_test() -> Nil {
  assert_normal("Boolean({})", KBool(True))
}

pub fn parse_int_basic_test() -> Nil {
  assert_normal("parseInt('42')", KNum(JFloat(42.0)))
}

pub fn parse_int_hex_test() -> Nil {
  assert_normal("parseInt('0xff', 16)", KNum(JFloat(255.0)))
}

pub fn parse_int_leading_chars_test() -> Nil {
  assert_normal("parseInt('123abc')", KNum(JFloat(123.0)))
}

pub fn parse_int_nan_test() -> Nil {
  assert_normal("parseInt('abc')", KNum(JNan))
}

pub fn parse_float_basic_test() -> Nil {
  assert_normal("parseFloat('3.14')", KNum(JFloat(3.14)))
}

pub fn parse_float_nan_test() -> Nil {
  assert_normal("parseFloat('abc')", KNum(JNan))
}

pub fn is_nan_true_test() -> Nil {
  assert_normal("isNaN(NaN)", KBool(True))
}

pub fn is_nan_false_test() -> Nil {
  assert_normal("isNaN(42)", KBool(False))
}

pub fn is_nan_string_coerce_test() -> Nil {
  assert_normal("isNaN('abc')", KBool(True))
}

pub fn is_finite_true_test() -> Nil {
  assert_normal("isFinite(42)", KBool(True))
}

pub fn is_finite_infinity_test() -> Nil {
  assert_normal("isFinite(Infinity)", KBool(False))
}

pub fn is_finite_nan_test() -> Nil {
  assert_normal("isFinite(NaN)", KBool(False))
}

pub fn number_is_nan_true_test() -> Nil {
  assert_normal("Number.isNaN(NaN)", KBool(True))
}

pub fn number_is_nan_string_no_coerce_test() -> Nil {
  assert_normal("Number.isNaN('abc')", KBool(False))
}

pub fn number_is_nan_undefined_no_coerce_test() -> Nil {
  assert_normal("Number.isNaN(undefined)", KBool(False))
}

pub fn number_is_nan_number_false_test() -> Nil {
  assert_normal("Number.isNaN(42)", KBool(False))
}

pub fn number_is_finite_true_test() -> Nil {
  assert_normal("Number.isFinite(42)", KBool(True))
}

pub fn number_is_finite_infinity_test() -> Nil {
  assert_normal("Number.isFinite(Infinity)", KBool(False))
}

pub fn number_is_finite_string_no_coerce_test() -> Nil {
  assert_normal("Number.isFinite('42')", KBool(False))
}

pub fn number_is_integer_true_test() -> Nil {
  assert_normal("Number.isInteger(42)", KBool(True))
}

pub fn number_is_integer_float_test() -> Nil {
  assert_normal("Number.isInteger(42.5)", KBool(False))
}

pub fn number_is_integer_zero_test() -> Nil {
  assert_normal("Number.isInteger(0)", KBool(True))
}

pub fn number_is_integer_string_no_coerce_test() -> Nil {
  assert_normal("Number.isInteger('42')", KBool(False))
}

pub fn number_is_integer_nan_test() -> Nil {
  assert_normal("Number.isInteger(NaN)", KBool(False))
}

pub fn number_is_integer_infinity_test() -> Nil {
  assert_normal("Number.isInteger(Infinity)", KBool(False))
}

pub fn class_extends_basic_test() -> Nil {
  assert_normal(
    "class Animal { constructor(name) { this.name = name; } }
     class Dog extends Animal { constructor(name) { super(name); this.type = 'dog'; } }
     var d = new Dog('Rex');
     d.name",
    KStr("Rex"),
  )
}

pub fn class_extends_type_field_test() -> Nil {
  assert_normal(
    "class Animal { constructor(name) { this.name = name; } }
     class Dog extends Animal { constructor(name) { super(name); this.type = 'dog'; } }
     var d = new Dog('Rex');
     d.type",
    KStr("dog"),
  )
}

pub fn class_extends_method_inheritance_test() -> Nil {
  assert_normal(
    "class Animal {
       constructor(name) { this.name = name; }
       speak() { return this.name + ' makes a noise'; }
     }
     class Dog extends Animal {
       constructor(name) { super(name); }
     }
     var d = new Dog('Rex');
     d.speak()",
    KStr("Rex makes a noise"),
  )
}

pub fn class_extends_method_override_test() -> Nil {
  assert_normal(
    "class Animal {
       constructor(name) { this.name = name; }
       speak() { return 'generic noise'; }
     }
     class Dog extends Animal {
       constructor(name) { super(name); }
       speak() { return this.name + ' barks'; }
     }
     var d = new Dog('Rex');
     d.speak()",
    KStr("Rex barks"),
  )
}

pub fn class_extends_instanceof_child_test() -> Nil {
  assert_normal(
    "class Animal { constructor() {} }
     class Dog extends Animal { constructor() { super(); } }
     var d = new Dog();
     d instanceof Dog",
    KBool(True),
  )
}

pub fn class_extends_instanceof_parent_test() -> Nil {
  assert_normal(
    "class Animal { constructor() {} }
     class Dog extends Animal { constructor() { super(); } }
     var d = new Dog();
     d instanceof Animal",
    KBool(True),
  )
}

pub fn class_extends_super_with_args_test() -> Nil {
  assert_normal(
    "class Base { constructor(x, y) { this.sum = x + y; } }
     class Child extends Base { constructor(x, y) { super(x, y); } }
     var c = new Child(3, 4);
     c.sum",
    KNum(JFloat(7.0)),
  )
}

pub fn class_extends_default_constructor_test() -> Nil {
  assert_normal(
    "class Base { constructor() { this.x = 42; } }
     class Child extends Base {}
     var c = new Child();
     c.x",
    KNum(JFloat(42.0)),
  )
}

pub fn class_extends_static_method_test() -> Nil {
  assert_normal(
    "class Base {
       static greet() { return 'hello'; }
     }
     class Child extends Base {
       constructor() { super(); }
     }
     Child.greet()",
    KStr("hello"),
  )
}

pub fn class_extends_this_tdz_test() -> Nil {
  assert_thrown(
    "class Base { constructor() {} }
     class Child extends Base {
       constructor() { this.x = 1; super(); }
     }
     new Child()",
  )
}

pub fn class_extends_no_super_return_test() -> Nil {
  assert_thrown(
    "class Base { constructor() {} }
     class Child extends Base {
       constructor() { }
     }
     new Child()",
  )
}

pub fn class_extends_multi_level_test() -> Nil {
  assert_normal(
    "class A { constructor() { this.a = 1; } }
     class B extends A { constructor() { super(); this.b = 2; } }
     class C extends B { constructor() { super(); this.c = 3; } }
     var obj = new C();
     obj.a + obj.b + obj.c",
    KNum(JFloat(6.0)),
  )
}

pub fn class_extends_multi_level_method_test() -> Nil {
  assert_normal(
    "class A {
       constructor() {}
       foo() { return 'A'; }
     }
     class B extends A {
       constructor() { super(); }
     }
     class C extends B {
       constructor() { super(); }
     }
     var c = new C();
     c.foo()",
    KStr("A"),
  )
}

pub fn class_extends_expression_test() -> Nil {
  assert_normal(
    "class Base { constructor() { this.x = 10; } }
     var Child = class extends Base { constructor() { super(); } };
     var c = new Child();
     c.x",
    KNum(JFloat(10.0)),
  )
}

pub fn class_extends_return_override_public_field_test() -> Nil {
  assert_normal_number(
    "class B { constructor(o) { return o } }
     class C extends B { x = 1 }
     var p = {};
     new C(p);
     p.x",
    1.0,
  )
}

pub fn class_extends_return_override_identity_test() -> Nil {
  assert_normal(
    "class B { constructor(o) { return o } }
     class C extends B {}
     var p = {};
     new C(p) === p",
    KBool(True),
  )
}

pub fn class_extends_return_override_this_after_super_test() -> Nil {
  assert_normal_number(
    "class B { constructor(o) { return o } }
     class C extends B { constructor(o) { super(o); this.y = 2 } }
     var p = {};
     new C(p);
     p.y",
    2.0,
  )
}

pub fn class_extends_explicit_ctor_field_ordering_test() -> Nil {
  assert_normal_number(
    "class B { constructor() {} }
     class C extends B { x = 1; constructor() { super() } }
     new C().x",
    1.0,
  )
}

pub fn class_extends_return_override_explicit_ctor_field_test() -> Nil {
  assert_normal_number(
    "class B { constructor(o) { return o } }
     class C extends B { x = 1; constructor(o) { super(o) } }
     var p = {};
     new C(p);
     p.x",
    1.0,
  )
}

pub fn class_extends_field_after_let_super_test() -> Nil {
  assert_normal_number(
    "class B {}
     class C extends B {
       x = 1;
       constructor() { let r = super(); if (this.x !== 1) throw 0 }
     }
     new C().x",
    1.0,
  )
}

pub fn class_extends_field_after_comma_super_test() -> Nil {
  assert_normal_number(
    "class B {}
     class C extends B {
       x = 1;
       constructor() { return super(), this }
     }
     new C().x",
    1.0,
  )
}

pub fn class_extends_field_after_conditional_super_test() -> Nil {
  assert_normal_number(
    "class B {}
     class C extends B {
       x = 1;
       constructor(flag) { if (flag) super(); else super() }
     }
     new C(true).x + new C(false).x",
    2.0,
  )
}

pub fn class_extends_field_after_arrow_super_test() -> Nil {
  assert_normal_number(
    "class B {}
     class C extends B {
       x = 1;
       constructor() { (() => super())(); if (this.x !== 1) throw 0 }
     }
     new C().x",
    1.0,
  )
}

pub fn class_field_init_new_target_undefined_test() -> Nil {
  assert_normal_number(
    "let inField, inCtor;
     class C {
       x = (() => new.target)();
       constructor() { inCtor = new.target }
     }
     inField = new C().x;
     (inField === undefined ? 1 : 0) + (inCtor === C ? 10 : 0)",
    11.0,
  )
}

/// §13.3 the arguments after an inner new are its own, and the next ones those of the
/// outer new
pub fn new_of_new_test() -> Nil {
  assert_normal(
    "function Made(b) { this.b = b }
     function X(a) { return a === 'f' ? Made : a ? { Y: Made, tag: () => Made } : this }
     const not = (make) => { try { make() } catch (e) { return e.name } };
     [
       (new new X('f')(1)).b, new new X('f')(2).b, (new new X('f')).constructor === Made,
       new new X(1).Y(3).b, new new X(1).tag`t`(4).b, typeof new new X(1).Y,
       not(() => new new X), not(() => new new X(1)), not(() => new new RegExp),
       not(() => new Function('new new X(1) = 1')),
     ].join()",
    KStr("1,2,true,3,4,object,TypeError,TypeError,TypeError,SyntaxError"),
  )
}

pub fn new_of_new_target_test() -> Nil {
  assert_normal(
    "class K {
       constructor(deep) { this.deep = deep; if (deep) this.in = new new.target(deep - 1); if (deep === 1) this.of = new new.target.Of(7).v }
     }
     K.Of = class { constructor(v) { this.v = v } };
     class L extends K {}
     JSON.stringify(new L(2)) + (new L(1).in instanceof L)",
    KStr("{\"deep\":2,\"in\":{\"deep\":1,\"in\":{\"deep\":0},\"of\":7}}true"),
  )
}

pub fn new_target_basic_test() -> Nil {
  assert_normal_number(
    "let r;
     function f() { r = new.target }
     new f(); let a = r === f ? 1 : 0;
     f(); let b = r === undefined ? 10 : 0;
     a + b",
    11.0,
  )
}

pub fn new_target_arrow_test() -> Nil {
  assert_normal_number(
    "function f() { return (() => new.target)() }
     (new f() === f ? 1 : 0) + (f() === undefined ? 10 : 0)",
    11.0,
  )
}

pub fn new_target_derived_chain_test() -> Nil {
  assert_normal_number(
    "let hits = 0;
     class B { constructor() { if (new.target === D) hits++ } }
     class C extends B { constructor() { super(); if (new.target === D) hits++ } }
     class D extends C { constructor() { super(); if (new.target === D) hits++ } }
     new D(); hits",
    3.0,
  )
}

pub fn arrow_super_call_test() -> Nil {
  assert_normal_number(
    "class B { constructor() { this.x = 1 } }
     class D extends B { constructor() { (() => super())(); this.x += 1 } }
     new D().x",
    2.0,
  )
}

pub fn nested_arrow_super_call_test() -> Nil {
  assert_normal_number(
    "class B { constructor() { this.v = 7 } }
     class D extends B { constructor() { (() => (() => super())())() } }
     new D().v",
    7.0,
  )
}

pub fn super_prop_method_test() -> Nil {
  assert_normal_number(
    "class B { m() { return 1 } }
     class D extends B { m() { return super.m() + 1 } }
     new D().m()",
    2.0,
  )
}

pub fn super_prop_arrow_test() -> Nil {
  assert_normal_number(
    "class B { m() { return 5 } }
     class D extends B { m() { return (() => super.m())() + 1 } }
     new D().m()",
    6.0,
  )
}

pub fn super_prop_receiver_test() -> Nil {
  assert_normal_number(
    "class B { get v() { return this.x } }
     class D extends B { constructor() { super(); this.x = 9 } read() { return super.v } }
     new D().read()",
    9.0,
  )
}

pub fn super_prop_put_receiver_test() -> Nil {
  assert_normal_number(
    "class B {}
     class D extends B { m() { super.x = 4; return this.x } }
     let d = new D(); let r = d.m();
     r + (B.prototype.x === undefined ? 10 : 0)",
    14.0,
  )
}

pub fn arguments_arrow_regression_test() -> Nil {
  assert_normal_number(
    "function f() { return (() => arguments[0])() }
     f(42)",
    42.0,
  )
}

pub fn reflect_construct_newtarget_test() -> Nil {
  assert_normal_number(
    "function A() {}
     function B() {}
     let o = Reflect.construct(A, [], B);
     Object.getPrototypeOf(o) === B.prototype ? 1 : 0",
    1.0,
  )
}

pub fn direct_eval_this_lexical_test() -> Nil {
  assert_normal_number(
    "class C { m() { return eval('this.x') } }
     let c = new C(); c.x = 3; c.m()",
    3.0,
  )
}

pub fn direct_eval_new_target_test() -> Nil {
  assert_normal_number(
    "function f() { return eval('new.target') }
     new f() === f ? 1 : 0",
    1.0,
  )
}

pub fn class_extends_return_override_private_field_test() -> Nil {
  assert_normal_number(
    "class B { constructor(o) { return o } }
     class C extends B { #f = 42; static read(o) { return o.#f } }
     var p = {};
     new C(p);
     C.read(p)",
    42.0,
  )
}

pub fn class_extends_arrow_sees_post_super_this_test() -> Nil {
  assert_normal(
    "var result;
     class B {}
     class C extends B {
       constructor() {
         let a = () => this;
         super();
         result = a() instanceof C && a() === this;
       }
     }
     new C();
     result",
    KBool(True),
  )
}

pub fn class_extends_arrow_this_tdz_before_super_test() -> Nil {
  assert_thrown(
    "class B {}
     class C extends B {
       constructor() {
         let a = () => this;
         a();
         super();
       }
     }
     new C()",
  )
}

pub fn promise_typeof_test() -> Nil {
  assert_normal("typeof Promise", KStr("function"))
}

pub fn promise_resolve_typeof_test() -> Nil {
  assert_normal("typeof Promise.resolve", KStr("function"))
}

pub fn promise_reject_typeof_test() -> Nil {
  assert_normal("typeof Promise.reject", KStr("function"))
}

pub fn promise_resolve_basic_test() -> Nil {
  assert_promise_resolves("Promise.resolve(42)", KNum(JFloat(42.0)))
}

pub fn promise_reject_basic_test() -> Nil {
  assert_promise_rejects("Promise.reject('err')", KStr("err"))
}

pub fn promise_resolve_then_test() -> Nil {
  assert_promise_resolves(
    "Promise.resolve(1).then(function(x) { return x + 1; })",
    KNum(JFloat(2.0)),
  )
}

pub fn promise_chaining_test() -> Nil {
  assert_promise_resolves(
    "Promise.resolve(1)
       .then(function(x) { return x + 1; })
       .then(function(x) { return x + 1; })",
    KNum(JFloat(3.0)),
  )
}

pub fn promise_reject_catch_test() -> Nil {
  assert_promise_resolves(
    "Promise.reject('e').catch(function(e) { return e; })",
    KStr("e"),
  )
}

pub fn promise_then_throw_catch_test() -> Nil {
  assert_promise_resolves(
    "Promise.resolve(1)
       .then(function() { throw 'fail'; })
       .catch(function(e) { return e; })",
    KStr("fail"),
  )
}

pub fn promise_constructor_resolve_test() -> Nil {
  assert_promise_resolves(
    "new Promise(function(resolve) { resolve(99); })",
    KNum(JFloat(99.0)),
  )
}

pub fn promise_constructor_then_test() -> Nil {
  assert_promise_resolves(
    "new Promise(function(resolve) { resolve(99); })
       .then(function(x) { return x + 1; })",
    KNum(JFloat(100.0)),
  )
}

pub fn promise_constructor_reject_test() -> Nil {
  assert_promise_rejects(
    "new Promise(function(_, reject) { reject('no'); })",
    KStr("no"),
  )
}

pub fn promise_constructor_reject_catch_test() -> Nil {
  assert_promise_resolves(
    "new Promise(function(_, reject) { reject('no'); })
       .catch(function(e) { return e; })",
    KStr("no"),
  )
}

pub fn promise_constructor_throws_test() -> Nil {
  assert_promise_rejects(
    "new Promise(function() { throw 'boom'; })",
    KStr("boom"),
  )
}

pub fn promise_constructor_throws_catch_test() -> Nil {
  assert_promise_resolves(
    "new Promise(function() { throw 'boom'; })
       .catch(function(e) { return e; })",
    KStr("boom"),
  )
}

pub fn promise_multiple_resolve_test() -> Nil {
  assert_promise_resolves(
    "new Promise(function(resolve, reject) {
       resolve(1); resolve(2); reject(3);
     })",
    KNum(JFloat(1.0)),
  )
}

pub fn promise_thenable_resolution_test() -> Nil {
  assert_promise_resolves(
    "Promise.resolve(Promise.resolve(42))",
    KNum(JFloat(42.0)),
  )
}

pub fn promise_constructor_not_function_test() -> Nil {
  assert_thrown("new Promise(123)")
}

pub fn promise_reject_propagation_test() -> Nil {
  assert_promise_resolves(
    "Promise.reject('err')
       .then(function(x) { return 'wrong'; })
       .catch(function(e) { return e; })",
    KStr("err"),
  )
}

pub fn promise_then_species_subclass_test() -> Nil {
  assert_normal(
    "class P extends Promise {}
     var a = P.resolve(1).then(x => x) instanceof P;
     var b = P.resolve(1).catch(e => e) instanceof P;
     var c = P.resolve(1).finally(() => {}) instanceof P;
     '' + a + b + c",
    KStr("truetruetrue"),
  )
}

pub fn promise_then_species_null_test() -> Nil {
  assert_normal(
    "var p = Promise.resolve(1);
     p.constructor = { [Symbol.species]: null };
     var child = p.then(x => x);
     '' + (child instanceof Promise) + (child.constructor === Promise)",
    KStr("truetrue"),
  )
}

pub fn promise_then_species_not_constructor_test() -> Nil {
  assert_thrown(
    "var p = Promise.resolve(1);
     p.constructor = { [Symbol.species]: 42 };
     p.then(x => x)",
  )
}

pub fn promise_then_constructor_not_object_test() -> Nil {
  assert_thrown(
    "var p = Promise.resolve(1);
     p.constructor = 42;
     p.then(x => x)",
  )
}

pub fn promise_then_non_promise_receiver_test() -> Nil {
  assert_thrown("Promise.prototype.then.call(1)")
}

pub fn promise_executor_resolve_thenable_then_throw_test() -> Nil {
  assert_promise_resolves(
    "new Promise(res => { res({ then(r) { r(42); } }); throw new Error('x'); })",
    KNum(JFloat(42.0)),
  )
}

pub fn promise_executor_resolve_then_throw_test() -> Nil {
  assert_promise_resolves(
    "new Promise(res => { res(7); throw 'boom'; })",
    KNum(JFloat(7.0)),
  )
}

pub fn promise_executor_reject_then_throw_test() -> Nil {
  assert_promise_rejects(
    "new Promise((res, rej) => { rej(1); throw 2; })",
    KNum(JFloat(1.0)),
  )
}

pub fn promise_resolve_identity_test() -> Nil {
  assert_promise_resolves("Promise.resolve('hello')", KStr("hello"))
}

pub fn promise_then_identity_test() -> Nil {
  assert_promise_resolves("Promise.resolve(42).then()", KNum(JFloat(42.0)))
}

pub fn promise_finally_passthrough_test() -> Nil {
  assert_promise_resolves(
    "Promise.resolve(42).finally(function() {}).then(function(x) { return x })",
    KNum(JFloat(42.0)),
  )
}

pub fn promise_finally_reject_passthrough_test() -> Nil {
  assert_promise_rejects(
    "Promise.reject('err').finally(function() {})",
    KStr("err"),
  )
}

pub fn promise_finally_return_ignored_test() -> Nil {
  assert_promise_resolves(
    "Promise.resolve(42).finally(function() { return 99 })",
    KNum(JFloat(42.0)),
  )
}

pub fn promise_finally_non_callable_test() -> Nil {
  assert_promise_resolves(
    "Promise.resolve(42).finally(undefined)",
    KNum(JFloat(42.0)),
  )
}

pub fn generator_basic_test() -> Nil {
  assert_normal_number(
    "function* g() { yield 1; yield 2; yield 3; }
     var it = g();
     var a = it.next();
     a.value",
    1.0,
  )
}

pub fn generator_next_value_test() -> Nil {
  assert_normal(
    "function* g() { yield 1; yield 2; }
     var it = g();
     it.next().done",
    KBool(False),
  )
}

pub fn generator_done_test() -> Nil {
  assert_normal(
    "function* g() { yield 1; }
     var it = g();
     it.next();
     it.next().done",
    KBool(True),
  )
}

pub fn generator_return_value_test() -> Nil {
  assert_normal_number(
    "function* g() { yield 1; return 42; }
     var it = g();
     it.next();
     it.next().value",
    42.0,
  )
}

pub fn generator_next_sends_value_test() -> Nil {
  assert_normal_number(
    "function* g() { var x = yield 1; yield x + 10; }
     var it = g();
     it.next();
     it.next(5).value",
    15.0,
  )
}

pub fn generator_multiple_yields_test() -> Nil {
  assert_normal_number(
    "function* count() { yield 1; yield 2; yield 3; }
     var it = count();
     var sum = 0;
     sum += it.next().value;
     sum += it.next().value;
     sum += it.next().value;
     sum",
    6.0,
  )
}

pub fn generator_completed_next_test() -> Nil {
  assert_normal(
    "function* g() { yield 1; }
     var it = g();
     it.next();
     it.next();
     it.next().value",
    KUndef,
  )
}

pub fn generator_return_method_test() -> Nil {
  assert_normal_number(
    "function* g() { yield 1; yield 2; yield 3; }
     var it = g();
     it.next();
     it.return(42).value",
    42.0,
  )
}

pub fn generator_return_method_done_test() -> Nil {
  assert_normal(
    "function* g() { yield 1; yield 2; }
     var it = g();
     it.next();
     it.return(42).done",
    KBool(True),
  )
}

pub fn generator_return_then_next_test() -> Nil {
  assert_normal(
    "function* g() { yield 1; yield 2; }
     var it = g();
     it.next();
     it.return(42);
     it.next().done",
    KBool(True),
  )
}

pub fn generator_throw_method_test() -> Nil {
  assert_normal_number(
    "function* g() {
       try { yield 1; } catch(e) { yield e + 10; }
     }
     var it = g();
     it.next();
     it.throw(5).value",
    15.0,
  )
}

pub fn generator_throw_uncaught_test() -> Nil {
  assert_thrown(
    "function* g() { yield 1; yield 2; }
     var it = g();
     it.next();
     it.throw(42);",
  )
}

pub fn generator_return_with_finally_test() -> Nil {
  assert_normal_number(
    "var cleanup = 0;
     function* g() {
       try { yield 1; yield 2; }
       finally { cleanup = 99; }
     }
     var it = g();
     it.next();
     it.return(42);
     cleanup",
    99.0,
  )
}

pub fn generator_expression_test() -> Nil {
  assert_normal_number(
    "var g = function*() { yield 10; yield 20; };
     var it = g();
     it.next().value + it.next().value",
    30.0,
  )
}

pub fn generator_with_params_test() -> Nil {
  assert_normal_number(
    "function* range(start, end) {
       for (var i = start; i < end; i++) { yield i; }
     }
     var it = range(3, 6);
     var sum = 0;
     var r = it.next();
     while (!r.done) { sum += r.value; r = it.next(); }
     sum",
    12.0,
  )
}

pub fn generator_closure_test() -> Nil {
  assert_normal_number(
    "function makeGen(x) {
       return function*() { yield x; yield x * 2; };
     }
     var it = makeGen(5)();
     it.next().value + it.next().value",
    15.0,
  )
}

pub fn generator_for_of_test() -> Nil {
  assert_normal_number(
    "function* g() { yield 1; yield 2; yield 3; }
     var sum = 0;
     for (var x of g()) sum += x;
     sum",
    6.0,
  )
}

pub fn generator_for_of_break_test() -> Nil {
  assert_normal_number(
    "function* g() { yield 1; yield 2; yield 3; yield 4; }
     var sum = 0;
     for (var x of g()) { if (x > 2) break; sum += x; }
     sum",
    3.0,
  )
}

pub fn generator_fibonacci_test() -> Nil {
  assert_normal_number(
    "function* fib() {
       var a = 0, b = 1;
       while (true) { yield a; var t = a + b; a = b; b = t; }
     }
     var it = fib();
     var result;
     for (var i = 0; i < 10; i++) result = it.next().value;
     result",
    34.0,
  )
}

pub fn async_return_value_test() -> Nil {
  assert_promise_resolves(
    "async function f() { return 42; } f()",
    KNum(JFloat(42.0)),
  )
}

pub fn async_return_undefined_test() -> Nil {
  assert_promise_resolves("async function f() {} f()", KUndef)
}

pub fn async_await_resolved_promise_test() -> Nil {
  assert_promise_resolves(
    "async function f() { return await Promise.resolve(10); } f()",
    KNum(JFloat(10.0)),
  )
}

pub fn async_await_plain_value_test() -> Nil {
  assert_promise_resolves(
    "async function f() { return await 5; } f()",
    KNum(JFloat(5.0)),
  )
}

pub fn async_multiple_awaits_test() -> Nil {
  assert_promise_resolves(
    "async function f() {
       var a = await Promise.resolve(1);
       var b = await Promise.resolve(2);
       return a + b;
     }
     f()",
    KNum(JFloat(3.0)),
  )
}

pub fn async_await_chain_test() -> Nil {
  assert_promise_resolves(
    "async function f() {
       return await Promise.resolve(3) + await Promise.resolve(4);
     }
     f()",
    KNum(JFloat(7.0)),
  )
}

pub fn async_throw_rejects_test() -> Nil {
  assert_promise_rejects(
    "async function f() { throw 'error'; } f()",
    KStr("error"),
  )
}

pub fn async_await_rejected_test() -> Nil {
  assert_promise_rejects(
    "async function f() { return await Promise.reject('fail'); } f()",
    KStr("fail"),
  )
}

pub fn async_try_catch_test() -> Nil {
  assert_promise_resolves(
    "async function f() {
       try {
         await Promise.reject('oops');
       } catch (e) {
         return 'caught: ' + e;
       }
     }
     f()",
    KStr("caught: oops"),
  )
}

pub fn async_expression_test() -> Nil {
  assert_promise_resolves(
    "var f = async function() { return 99; }; f()",
    KNum(JFloat(99.0)),
  )
}

pub fn async_arrow_test() -> Nil {
  assert_promise_resolves("var f = async () => 77; f()", KNum(JFloat(77.0)))
}

pub fn async_arrow_await_test() -> Nil {
  assert_promise_resolves(
    "var f = async (x) => await Promise.resolve(x * 2);
     f(21)",
    KNum(JFloat(42.0)),
  )
}

pub fn async_sequential_test() -> Nil {
  assert_promise_resolves(
    "async function f() {
       var x = await 1;
       var y = await 2;
       var z = await 3;
       return x + y + z;
     }
     f()",
    KNum(JFloat(6.0)),
  )
}

pub fn async_nested_call_test() -> Nil {
  assert_promise_resolves(
    "async function double(x) { return x * 2; }
     async function main() {
       var a = await double(5);
       var b = await double(a);
       return b;
     }
     main()",
    KNum(JFloat(20.0)),
  )
}

pub fn async_try_finally_test() -> Nil {
  assert_promise_resolves(
    "async function f() {
       var x = 0;
       try {
         x = await Promise.resolve(1);
       } finally {
         x = x + 10;
       }
       return x;
     }
     f()",
    KNum(JFloat(11.0)),
  )
}

pub fn async_promise_chain_test() -> Nil {
  assert_promise_resolves(
    "async function f() {
       return await Promise.resolve(2).then(function(x) { return x * 3; });
     }
     f()",
    KNum(JFloat(6.0)),
  )
}

pub fn promise_ordering_sync_before_microtask_test() -> Nil {
  assert_promise_resolves(
    "var log = '';
     async function test() {
       log += '1';
       Promise.resolve().then(function() { log += '3'; });
       log += '2';
       await Promise.resolve();
       return log;
     }
     test()",
    KStr("123"),
  )
}

pub fn promise_ordering_then_chain_test() -> Nil {
  assert_promise_resolves(
    "var log = '';
     async function test() {
       Promise.resolve()
         .then(function() { log += 'a'; })
         .then(function() { log += 'b'; })
         .then(function() { log += 'c'; });
       await Promise.resolve();
       log += '|';
       await Promise.resolve();
       log += '|';
       await Promise.resolve();
       return log;
     }
     test()",
    KStr("a|b|c"),
  )
}

pub fn promise_ordering_multiple_resolves_test() -> Nil {
  assert_promise_resolves(
    "var log = '';
     async function test() {
       var p = Promise.resolve();
       p.then(function() { log += '1'; });
       p.then(function() { log += '2'; });
       p.then(function() { log += '3'; });
       await Promise.resolve();
       return log;
     }
     test()",
    KStr("123"),
  )
}

pub fn promise_ordering_nested_then_test() -> Nil {
  assert_promise_resolves(
    "var log = '';
     async function test() {
       Promise.resolve().then(function() {
         log += '1';
         Promise.resolve().then(function() { log += '3'; });
         log += '2';
       });
       await Promise.resolve();
       await Promise.resolve();
       return log;
     }
     test()",
    KStr("123"),
  )
}

pub fn promise_ordering_await_interleave_test() -> Nil {
  assert_promise_resolves(
    "var log = '';
     async function a() {
       log += 'a1';
       await Promise.resolve();
       log += 'a2';
       await Promise.resolve();
       log += 'a3';
     }
     async function b() {
       log += 'b1';
       await Promise.resolve();
       log += 'b2';
       await Promise.resolve();
       log += 'b3';
     }
     async function test() {
       var pa = a();
       var pb = b();
       await pa;
       await pb;
       return log;
     }
     test()",
    KStr("a1b1a2b2a3b3"),
  )
}

pub fn promise_ordering_resolve_vs_then_test() -> Nil {
  assert_promise_resolves(
    "var log = '';
     async function test() {
       log += 'before';
       Promise.resolve('x').then(function(v) { log += v; });
       log += 'after';
       await Promise.resolve();
       return log;
     }
     test()",
    KStr("beforeafterx"),
  )
}

pub fn promise_ordering_reject_catch_test() -> Nil {
  assert_promise_resolves(
    "var log = '';
     async function test() {
       log += '1';
       Promise.reject('e').catch(function() { log += '3'; });
       log += '2';
       await Promise.resolve();
       return log;
     }
     test()",
    KStr("123"),
  )
}

pub fn promise_ordering_finally_timing_test() -> Nil {
  assert_promise_resolves(
    "var log = '';
     async function test() {
       log += '1';
       var p = Promise.resolve('val').finally(function() { log += '2'; });
       log += '3';
       var result = await p;
       log += '4';
       return log + ':' + result;
     }
     test()",
    KStr("1324:val"),
  )
}

fn run_repl_input(
  source: String,
  st: Agent,
) -> Result(#(Result(JsValKind, JsValKind), Agent), String) {
  case parser.parse_script(source) {
    Error(err) -> Error("parse error: " <> parser.error_to_string(err))
    Ok(#(body, scopes)) ->
      case compiler.compile_repl(body, scopes) {
        Error(err) -> Error("compile error: " <> compiler.error_message(err))
        Ok(template) -> Ok(run_template(st, template))
      }
  }
}

fn run_repl_lines(lines: List(String)) -> Result(#(JsValKind, Agent), String) {
  run_repl_lines_loop(lines, agent())
}

fn run_repl_lines_loop(
  lines: List(String),
  st: Agent,
) -> Result(#(JsValKind, Agent), String) {
  case lines {
    [] -> Error("no lines to evaluate")
    [line] -> eval_repl_line(line, st)
    [line, ..rest] -> {
      use #(_val, st) <- result.try(eval_repl_line(line, st))
      run_repl_lines_loop(rest, st)
    }
  }
}

fn eval_repl_line(
  source: String,
  st: Agent,
) -> Result(#(JsValKind, Agent), String) {
  use #(outcome, st) <- result.try(run_repl_input(source, st))
  case outcome {
    Ok(val) -> Ok(#(val, st))
    Error(val) -> Error("throw: " <> string.inspect(val))
  }
}

fn run_repl_lines_expect_throw(lines: List(String)) -> Result(Nil, String) {
  run_repl_lines_expect_throw_loop(lines, agent())
}

fn run_repl_lines_expect_throw_loop(
  lines: List(String),
  st: Agent,
) -> Result(Nil, String) {
  case lines {
    [] -> Error("no lines to evaluate")
    [line] -> {
      use #(outcome, _st) <- result.try(run_repl_input(line, st))
      case outcome {
        Error(_) -> Ok(Nil)
        Ok(val) -> Error("expected throw, got normal: " <> string.inspect(val))
      }
    }
    [line, ..rest] -> {
      use #(_val, st) <- result.try(eval_repl_line(line, st))
      run_repl_lines_expect_throw_loop(rest, st)
    }
  }
}

fn assert_repl(lines: List(String), expected: JsValKind) -> Nil {
  case run_repl_lines(lines) {
    Ok(#(val, _h)) -> {
      assert val == expected
    }
    Error(err) ->
      panic as {
        "REPL error: " <> err <> " for lines: " <> string.inspect(lines)
      }
  }
}

pub fn repl_let_persistence_test() -> Nil {
  assert_repl(["let x = 10", "x"], KNum(JFloat(10.0)))
}

pub fn repl_const_persistence_test() -> Nil {
  assert_repl(["const x = 42", "x"], KNum(JFloat(42.0)))
}

pub fn repl_var_persistence_test() -> Nil {
  assert_repl(["var x = 5", "x"], KNum(JFloat(5.0)))
}

pub fn repl_function_persistence_test() -> Nil {
  assert_repl(["function f() { return 1; }", "f()"], KNum(JFloat(1.0)))
}

pub fn repl_delete_lexical_global_test() -> Nil {
  assert_repl(["let dq = 1", "[delete dq, dq].join()"], KStr("false,1"))
}

pub fn repl_delete_implicit_global_test() -> Nil {
  assert_repl(["dg = 1", "delete dg", "typeof dg"], KStr("undefined"))
}

pub fn repl_redeclaration_let_test() -> Nil {
  assert_repl(["let x = 1", "let x = 2", "x"], KNum(JFloat(2.0)))
}

pub fn repl_redeclaration_const_test() -> Nil {
  assert_repl(["const x = 1", "const x = 2", "x"], KNum(JFloat(2.0)))
}

pub fn repl_const_assignment_throws_test() -> Result(Nil, String) {
  let assert Ok(Nil) = run_repl_lines_expect_throw(["const x = 1", "x = 2"])
}

pub fn repl_const_assignment_same_line_throws_test() -> Result(Nil, String) {
  let assert Ok(Nil) = run_repl_lines_expect_throw(["const x = 1; x = 2"])
}

pub fn repl_let_reassignment_test() -> Nil {
  assert_repl(["let y = 1", "y = 2", "y"], KNum(JFloat(2.0)))
}

pub fn globalthis_typeof_test() -> Nil {
  assert_normal("typeof globalThis", KStr("object"))
}

pub fn globalthis_has_builtins_test() -> Nil {
  assert_normal("globalThis.Object === Object", KBool(True))
}

pub fn typeof_symbol_test() -> Nil {
  assert_normal("typeof Symbol.toStringTag", KStr("symbol"))
}

pub fn symbol_equality_test() -> Nil {
  assert_normal("Symbol('x') === Symbol('x')", KBool(False))
}

pub fn symbol_equality_same_test() -> Nil {
  assert_normal("var s = Symbol(); s === s", KBool(True))
}

pub fn symbol_property_test() -> Nil {
  assert_normal(
    "var s = Symbol(); var o = {}; o[s] = 42; o[s]",
    KNum(JFloat(42.0)),
  )
}

pub fn symbol_to_string_tag_math_test() -> Nil {
  assert_normal("Math[Symbol.toStringTag]", KStr("Math"))
}

pub fn symbol_to_string_tag_custom_test() -> Nil {
  assert_normal(
    "var o = {}; o[Symbol.toStringTag] = 'Foo'; typeof o",
    KStr("object"),
  )
}

pub fn symbol_well_known_iterator_test() -> Nil {
  assert_normal("typeof Symbol.iterator", KStr("symbol"))
}

pub fn symbol_constructor_no_args_test() -> Nil {
  assert_normal("typeof Symbol()", KStr("symbol"))
}

pub fn object_to_string_plain_test() -> Nil {
  assert_normal("var o = {}; o.toString()", KStr("[object Object]"))
}

pub fn object_to_string_array_test() -> Nil {
  assert_normal(
    "Object.prototype.toString.call([1,2,3])",
    KStr("[object Array]"),
  )
}

pub fn object_to_string_function_test() -> Nil {
  assert_normal(
    "Object.prototype.toString.call(function(){})",
    KStr("[object Function]"),
  )
}

pub fn object_to_string_null_test() -> Nil {
  assert_normal("Object.prototype.toString.call(null)", KStr("[object Null]"))
}

pub fn object_to_string_undefined_test() -> Nil {
  assert_normal(
    "Object.prototype.toString.call(undefined)",
    KStr("[object Undefined]"),
  )
}

pub fn object_value_of_test() -> Nil {
  assert_normal("var o = {}; o.valueOf() === o", KBool(True))
}

pub fn to_primitive_custom_to_string_test() -> Nil {
  assert_normal(
    "var o = { toString: function() { return 'hello'; } }; '' + o",
    KStr("hello"),
  )
}

pub fn to_primitive_custom_value_of_test() -> Nil {
  assert_normal_number(
    "var o = { valueOf: function() { return 42; } }; o + 1",
    43.0,
  )
}

pub fn to_primitive_string_function_test() -> Nil {
  assert_normal(
    "var o = { toString: function() { return 'custom'; } }; String(o)",
    KStr("custom"),
  )
}

pub fn to_primitive_add_both_objects_test() -> Nil {
  assert_normal(
    "var a = { valueOf: function() { return 1; } };
     var b = { valueOf: function() { return 2; } };
     a + b",
    KNum(JFloat(3.0)),
  )
}

pub fn to_primitive_add_string_concat_test() -> Nil {
  assert_normal(
    "var o = { toString: function() { return 'world'; } };
     'hello ' + o",
    KStr("hello world"),
  )
}

pub fn to_primitive_default_to_string_test() -> Nil {
  assert_normal("'' + {}", KStr("[object Object]"))
}

pub fn object_to_string_tag_test() -> Nil {
  assert_normal(
    "var o = {}; o[Symbol.toStringTag] = 'MyTag'; Object.prototype.toString.call(o)",
    KStr("[object MyTag]"),
  )
}

pub fn arguments_is_not_array_test() -> Nil {
  assert_normal(
    "function f() { return Array.isArray(arguments); } f(1, 2)",
    KBool(False),
  )
}

pub fn arguments_proto_is_object_proto_test() -> Nil {
  assert_normal(
    "function f() { return Object.getPrototypeOf(arguments) === Object.prototype; } f()",
    KBool(True),
  )
}

pub fn arguments_unmapped_index_write_no_alias_test() -> Nil {
  assert_normal_number(
    "function f(a) { arguments[0] = 99; return a; } f(1)",
    1.0,
  )
}

pub fn arguments_unmapped_param_write_no_alias_test() -> Nil {
  assert_normal_number(
    "function f(a) { a = 99; return arguments[0]; } f(1)",
    1.0,
  )
}

pub fn arguments_spread_test() -> Nil {
  assert_normal(
    "function f() { return [...arguments].join(','); } f(1, 2, 3)",
    KStr("1,2,3"),
  )
}

pub fn arguments_for_of_test() -> Nil {
  assert_normal_number(
    "function f() { let s = 0; for (const x of arguments) s += x; return s; } f(1, 2, 3, 4)",
    10.0,
  )
}

pub fn arguments_apply_test() -> Nil {
  assert_normal_number(
    "function g(a, b, c) { return a + b + c; } function f() { return g.apply(null, arguments); } f(1, 2, 3)",
    6.0,
  )
}

pub fn arguments_arrow_ignores_own_args_test() -> Nil {
  assert_normal_number(
    "function f() { const g = (x, y) => arguments[0]; return g(100, 200); } f(7)",
    7.0,
  )
}

pub fn arguments_typeof_test() -> Nil {
  assert_normal("function f() { return typeof arguments; } f()", KStr("object"))
}

pub fn arguments_in_operator_test() -> Nil {
  assert_normal("function f() { return 0 in arguments; } f('a')", KBool(True))
}

pub fn arguments_in_operator_missing_test() -> Nil {
  assert_normal("function f() { return 5 in arguments; } f('a')", KBool(False))
}

pub fn arguments_length_in_test() -> Nil {
  assert_normal(
    "function f() { return 'length' in arguments; } f()",
    KBool(True),
  )
}

pub fn arguments_delete_index_test() -> Nil {
  assert_normal(
    "function f() { delete arguments[1]; return arguments[1]; } f(1, 2, 3)",
    KUndef,
  )
}

pub fn arguments_excess_indexed_test() -> Nil {
  assert_normal_number("function f(a) { return arguments[2]; } f(1, 2, 3)", 3.0)
}

pub fn strict_undeclared_assign_throws_test() -> Nil {
  assert_thrown("function f() { 'use strict'; undeclared = 1; } f()")
}

pub fn strict_undeclared_assign_top_level_test() -> Nil {
  assert_thrown("'use strict'; undeclared = 1;")
}

pub fn sloppy_undeclared_assign_creates_global_test() -> Nil {
  assert_normal_number(
    "function f() { undeclared = 42; } f(); undeclared",
    42.0,
  )
}

pub fn strict_existing_global_write_ok_test() -> Nil {
  assert_normal_number(
    "var x = 1; function f() { 'use strict'; x = 2; } f(); x",
    2.0,
  )
}

pub fn strict_inherited_from_parent_test() -> Nil {
  assert_thrown(
    "function outer() {
       'use strict';
       function inner() { undeclared = 1; }
       inner();
     }
     outer()",
  )
}

pub fn strict_not_inherited_upward_test() -> Nil {
  assert_normal_number(
    "function outer() {
       function inner() { 'use strict'; }
       undeclared = 99;
       return undeclared;
     }
     outer()",
    99.0,
  )
}

pub fn strict_arrow_inherits_test() -> Nil {
  assert_thrown(
    "function f() {
       'use strict';
       let g = () => { undeclared = 1; };
       g();
     }
     f()",
  )
}

pub fn strict_class_method_test() -> Nil {
  assert_thrown(
    "class C { m() { undeclared = 1; } }
     new C().m()",
  )
}

pub fn strict_class_constructor_test() -> Nil {
  assert_thrown(
    "class C { constructor() { undeclared = 1; } }
     new C()",
  )
}

pub fn strict_class_in_sloppy_no_leak_test() -> Nil {
  assert_normal_number(
    "class C { m() { return 1; } }
     undeclaredFromSloppy = 42;
     undeclaredFromSloppy",
    42.0,
  )
}

pub fn strict_directive_not_first_test() -> Nil {
  assert_normal_number(
    "function f() {
       var x = 0;
       'use strict';
       undeclared = 99;
       return undeclared;
     }
     f()",
    99.0,
  )
}

pub fn strict_directive_after_other_directive_test() -> Nil {
  assert_thrown(
    "function f() {
       'some other directive';
       'use strict';
       undeclared = 1;
     }
     f()",
  )
}

pub fn strict_reference_error_message_test() -> Nil {
  assert_normal(
    "function f() { 'use strict'; try { undeclared = 1; } catch (e) { return e.message; } }
     f()",
    KStr("undeclared is not defined"),
  )
}

pub fn strict_reference_error_type_test() -> Nil {
  assert_normal(
    "function f() { 'use strict'; try { undeclared = 1; } catch (e) { return e instanceof ReferenceError; } }
     f()",
    KBool(True),
  )
}

fn run_module(
  source: String,
) -> Result(#(Result(JsValKind, JsValKind), Agent), String) {
  let specifier = "<test>"

  case
    module.compile_bundle(
      specifier,
      source,
      fn(_dep, _parent) { Error(loader.ResolveForbidden) },
      fn(_resolved, _attributes) { Error(loader.LoadForbidden) },
    )
  {
    Error(err) -> Error("module error: " <> string.inspect(err))
    Ok(bundle) ->
      case module.evaluate_bundle(agent(), bundle, rt_async.drain) {
        #(Ok(module.EvaluatedBundle(value: val, ..)), st) ->
          Ok(#(Ok(rt_helpers.classify(val)), st))
        #(Error(module.EvaluationError(value: val)), st) ->
          Ok(#(Error(rt_helpers.classify(val)), st))
        #(Error(err), st) ->
          Error("module error: " <> module.error_message(st, err))
      }
  }
}

fn assert_module_normal(source: String, expected: JsValKind) -> Nil {
  case run_module(source) {
    Ok(#(Ok(value), _)) -> {
      let assert True = value == expected
      Nil
    }
    Ok(#(Error(thrown), st)) ->
      panic as {
        "Expected normal completion but got throw: " <> render(st, thrown)
      }
    Error(err) -> panic as { "run_module failed: " <> err }
  }
}

pub fn module_basic_strict_mode_test() -> Nil {
  assert_module_normal("typeof this", KStr("undefined"))
}

pub fn module_variable_declaration_test() -> Nil {
  assert_module_normal("let x = 42; x", KNum(JFloat(42.0)))
}

pub fn module_function_declaration_test() -> Nil {
  assert_module_normal(
    "function add(a, b) { return a + b; } add(1, 2)",
    KNum(JFloat(3.0)),
  )
}

pub fn module_variables_survive_a_top_level_await_test() -> Nil {
  let assert Ok(#(Ok(_), _)) =
    run_module(
      "var c = 0;
       for (var i = 0; i < 3; i++) c += 1;
       await 0;
       if (c !== 3 || i !== 3) throw new Error('after one await: ' + c + ' ' + i);
       for (var j = 0; j < 3; j++) { c += await 1; }
       if (c !== 6 || j !== 3) throw new Error('after awaits in a loop: ' + c + ' ' + j);",
    )
  Nil
}

pub fn module_export_named_declaration_test() -> Nil {
  assert_module_normal("export let x = 42; x", KNum(JFloat(42.0)))
}

pub fn module_export_function_test() -> Nil {
  assert_module_normal(
    "export function greet() { return 'hello'; } greet()",
    KStr("hello"),
  )
}

@external(erlang, "test_runner_ffi", "counter_reset")
fn counter_reset(_key: String) -> Nil {
  panic as "counter FFI is Erlang-only (process dictionary)"
}

@external(erlang, "test_runner_ffi", "counter_bump")
fn counter_bump(_key: String) -> Nil {
  panic as "counter FFI is Erlang-only (process dictionary)"
}

@external(erlang, "test_runner_ffi", "counter_read")
fn counter_read(_key: String) -> Int {
  panic as "counter FFI is Erlang-only (process dictionary)"
}

fn counter(key: String, next: fn(fn() -> Int, fn() -> Nil) -> Nil) {
  counter_reset(key)
  next(fn() { counter_read(key) }, fn() { counter_bump(key) })
}

pub fn module_diamond_deps_compiled_once_test() -> Nil {
  use read, bump <- counter("resolve")
  use read_loads, bump_load <- counter("load")
  let resolve = fn(raw: String, _parent: String) {
    bump()
    case raw {
      "./b.js" -> Ok("/b.js")
      "./c.js" -> Ok("/c.js")
      "./d.js" -> Ok("/d.js")
      "./e.js" -> Ok("/e.js")
      _ -> Error(loader.ResolveNotFound)
    }
  }
  let load = fn(resolved: String, _attributes) {
    bump_load()
    case resolved {
      "/b.js" -> Ok(loader.SourceText("import './d.js';"))
      "/c.js" -> Ok(loader.SourceText("import './d.js';"))
      "/d.js" -> Ok(loader.SourceText("import './e.js';"))
      "/e.js" -> Ok(loader.SourceText("export const e = 1;"))
      _ -> Error(loader.LoadNotFound)
    }
  }
  let entry = "import './b.js'; import './c.js';"
  let assert Ok(bundle) = module.compile_bundle("/a.js", entry, resolve, load)

  let assert 5 = dict.size(bundle.modules)

  let assert 5 = read()
  let assert 4 = read_loads()
  Nil
}

pub fn module_repl_harness_globals_test() -> Nil {
  let st = agent()

  let harness_source =
    "function greetFromHarness() { return 'hello from harness'; }"
  let assert Ok(#(harness_body, harness_sb)) =
    parser.parse_script(harness_source)
  let assert Ok(harness_template) =
    compiler.compile_repl(harness_body, harness_sb)

  let assert #(Ok(_), st) = run_template(st, harness_template)

  let global_object = mk_object(st.realm.global_object)
  let assert #(True, st) =
    rt_obj.has_prop(st, global_object, named("greetFromHarness"))

  let module_source = "greetFromHarness()"
  let specifier = "<test-module>"
  let assert Ok(bundle) =
    module.compile_bundle(
      specifier,
      module_source,
      fn(_dep, _parent) { Error(loader.ResolveForbidden) },
      fn(_resolved, _attributes) { Error(loader.LoadForbidden) },
    )

  case module.evaluate_bundle(st, bundle, rt_async.drain) {
    #(Ok(module.EvaluatedBundle(value: val, ..)), _st) -> {
      let assert True = rt_helpers.classify(val) == KStr("hello from harness")
      Nil
    }
    #(Error(err), st) ->
      panic as { "module failed: " <> module.error_message(st, err) }
  }
}

fn run_export(
  st: Agent,
  callee: JsVal,
  args: List(JsVal),
) -> #(Result(JsValKind, JsValKind), Agent) {
  let #(completion, st) = rt_call.try_call(st, callee, mk_undefined(), args)
  let st = rt_helpers.end_turn(st, [completion_value(completion)])
  #(classify_outcome(completion), st)
}

pub fn run_export_namespace_call_test() -> Nil {
  let source =
    "let total = 0;
     let drained = 0;
     export function receive(n) {
       Promise.resolve(n).then(v => { drained += v; });
       total += n;
       return total;
     }
     export function getDrained() { return drained; }"
  let assert Ok(bundle) =
    module.compile_bundle(
      "<run_export-test>",
      source,
      fn(_d, _p) { Error(loader.ResolveForbidden) },
      fn(_resolved, _attributes) { Error(loader.LoadForbidden) },
    )
  let assert #(Ok(module.EvaluatedBundle(namespace: ns_h, ..)), st) =
    module.evaluate_bundle(agent(), bundle, rt_async.drain)
  let namespace = mk_object(ns_h)

  let assert Some(receive) = module.read_export(st, namespace, "receive")

  let assert #(Ok(v1), st) = run_export(st, receive, [mk_int(5)])
  let assert True = v1 == KNum(JFloat(5.0))

  let assert #(Ok(v2), st) = run_export(st, receive, [mk_int(3)])
  let assert True = v2 == KNum(JFloat(8.0))

  let assert Some(get_drained) = module.read_export(st, namespace, "getDrained")
  let assert #(Ok(v3), _) = run_export(st, get_drained, [])
  let assert True = v3 == KNum(JFloat(8.0))
  Nil
}

pub fn eval_basic_test() -> Nil {
  assert_normal("eval('1+1')", KNum(JFloat(2.0)))
}

pub fn eval_global_write_test() -> Nil {
  assert_normal("eval('var x=5'); x", KNum(JFloat(5.0)))
}

pub fn eval_nonstring_passthrough_test() -> Nil {
  assert_normal("eval(42)", KNum(JFloat(42.0)))
}

pub fn eval_syntax_error_test() -> Nil {
  assert_thrown("eval('if if')")
}

pub fn function_constructor_basic_test() -> Nil {
  assert_normal("new Function('a','b','return a+b')(2,3)", KNum(JFloat(5.0)))
}

pub fn function_constructor_no_args_test() -> Nil {
  assert_normal("new Function('return 42')()", KNum(JFloat(42.0)))
}

pub fn direct_eval_read_local_test() -> Nil {
  assert_normal(
    "function f() { let x = 5; return eval('x'); } f()",
    KNum(JFloat(5.0)),
  )
}

pub fn direct_eval_write_local_test() -> Nil {
  assert_normal(
    "function f() { let x = 5; eval('x = 10'); return x; } f()",
    KNum(JFloat(10.0)),
  )
}

pub fn direct_eval_shadowed_test() -> Nil {
  assert_normal(
    "function f() { let x=5; let eval=(s)=>99; return eval('x'); } f()",
    KNum(JFloat(99.0)),
  )
}

pub fn direct_eval_this_test() -> Nil {
  assert_normal(
    "const o = {x:1, f(){ return eval('this.x'); }}; o.f()",
    KNum(JFloat(1.0)),
  )
}

pub fn direct_eval_this_and_locals_test() -> Nil {
  assert_normal(
    "function f() { let x = 42; return eval('this; x'); } f.call({})",
    KNum(JFloat(42.0)),
  )
}

pub fn direct_eval_this_identity_test() -> Nil {
  assert_normal(
    "function f() { return eval('this') === this; } f.call({})",
    KBool(True),
  )
}

pub fn direct_eval_nested_closure_read_test() -> Nil {
  assert_normal(
    "function outer(){let a=10;return(function(){return eval('a');})();} outer()",
    KNum(JFloat(10.0)),
  )
}

pub fn direct_eval_nested_closure_write_test() -> Nil {
  assert_normal(
    "function outer(){let a=5;(function(){eval('a=20');})();return a;} outer()",
    KNum(JFloat(20.0)),
  )
}

pub fn direct_eval_three_levels_deep_test() -> Nil {
  assert_normal(
    "function a(){let x=1;function b(){function c(){return eval('x');}return c();}return b();} a()",
    KNum(JFloat(1.0)),
  )
}

pub fn direct_eval_multiple_outer_vars_test() -> Nil {
  assert_normal(
    "function f(){let a=1,b=2,c=3;return(function(){return eval('a+b+c');})();} f()",
    KNum(JFloat(6.0)),
  )
}

pub fn direct_eval_var_injection_test() -> Nil {
  assert_normal(
    "function f(){eval('var y=1');return y;} f()",
    KNum(JFloat(1.0)),
  )
}

pub fn direct_eval_var_injection_strict_caller_test() -> Nil {
  assert_thrown("function f(){'use strict';eval('var y=1');return y;} f()")
}

pub fn direct_eval_var_injection_strict_eval_test() -> Nil {
  assert_thrown("function f(){eval('\"use strict\";var y=1');return y;} f()")
}

pub fn direct_eval_var_persistence_test() -> Nil {
  assert_normal(
    "function f(){eval('var y=1');eval('y++');return y;} f()",
    KNum(JFloat(2.0)),
  )
}

pub fn direct_eval_var_not_leaked_to_callee_test() -> Nil {
  assert_thrown(
    "function g(){return y;} function f(){eval('var y=1');return g();} f()",
  )
}

pub fn direct_eval_var_not_leaked_to_global_test() -> Nil {
  assert_normal(
    "function f(){eval('var y=1');} f(); typeof y",
    KStr("undefined"),
  )
}

pub fn direct_eval_var_write_then_read_test() -> Nil {
  assert_normal(
    "function f(){eval('var y=1');y=y+5;return y;} f()",
    KNum(JFloat(6.0)),
  )
}

pub fn direct_eval_var_survives_await_test() -> Nil {
  assert_promise_resolves(
    "async function f(){eval('var x=1');await 0;return x;} f()",
    KNum(JFloat(1.0)),
  )
}

pub fn direct_eval_var_typeof_test() -> Nil {
  assert_normal(
    "function f(){eval('var y=1');return typeof y;} f()",
    KStr("number"),
  )
}

pub fn direct_eval_var_survives_throw_test() -> Nil {
  assert_normal(
    "function f(){try{eval('var y=1;throw 0');}catch(e){}return y;} f()",
    KNum(JFloat(1.0)),
  )
}

pub fn default_derived_ctor_does_not_iterate_test() -> Nil {
  assert_normal(
    "
    var hits = 0;
    Array.prototype[Symbol.iterator] = function () {
      hits++;
      throw new Error('poisoned');
    };
    class A { constructor(a, b) { this.sum = a + b; } }
    class B extends A {}
    var b = new B(1, 2);
    var hitsAfterDefault = hits;
    var explicitThrew = false;
    class C extends A { constructor(...xs) { super(...xs); } }
    try { new C(3, 4); } catch (e) { explicitThrew = true; }
    '' + b.sum + ':' + hitsAfterDefault + ':' + explicitThrew;
    ",
    KStr("3:0:true"),
  )
}

pub fn super_member_destructuring_targets_test() -> Nil {
  assert_normal(
    "
    var log = [];
    class A { set x(v) { log.push('x=' + v); } }
    class B extends A {
      m() {
        [super.x] = [1];
        ({ p: super.x } = { p: 2 });
        [...super.x] = [3, 4];
        (super.x) = 5;
        for (super.x in { k: 0 }) log.push('body');
      }
    }
    new B().m();
    log.join('|');
    ",
    KStr("x=1|x=2|x=3,4|x=5|x=k|body"),
  )
}

// quasi must be sliced by bytes, not graphemes
pub fn template_quasi_combining_mark_after_substitution_test() -> Nil {
  assert_normal(
    "
    function tag(s) { return '' + s.raw[1].length + s[1].length; }
    tag`a${0}\u{0301}e`;
    ",
    KStr("22"),
  )
}

pub fn direct_eval_inside_with_reads_holder_test() -> Nil {
  assert_normal(
    "
    var o = { x: 41 };
    var out;
    with (o) { out = eval('x + 1'); }
    out;
    ",
    KNum(JFloat(42.0)),
  )
}

pub fn direct_eval_inside_with_in_function_test() -> Nil {
  assert_normal(
    "
    function f() {
      var q = 7;
      var p = { y: 5 };
      with (p) { return eval('y + q'); }
    }
    f();
    ",
    KNum(JFloat(12.0)),
  )
}

pub fn direct_eval_at_top_level_vars_go_global_test() -> Nil {
  assert_normal(
    "
    eval('var gg = 9');
    var ok = (gg === 9) && (delete gg === true) && (typeof gg === 'undefined');
    ok;
    ",
    KBool(True),
  )
}

pub fn reused_module_gaining_export_is_a_link_error_test() -> Nil {
  let spec = "/shared.js"
  let no_resolve = fn(_dep, _parent) { Error(loader.ResolveForbidden) }
  let no_load = fn(_resolved, _attributes) { Error(loader.LoadForbidden) }

  let assert Ok(first) =
    module.compile_bundle(spec, "export const x = 1;", no_resolve, no_load)
  let assert #(Ok(module.EvaluatedBundle(namespace: ns, ..)), st) =
    module.evaluate_bundle(agent(), first, rt_async.drain)

  let assert Ok(second) =
    module.compile_bundle(
      spec,
      "export const x = 1; export const y = 2;",
      no_resolve,
      no_load,
    )
  let assert #(Error(err), st) =
    module.link_for_evaluation_reusing(
      st,
      second,
      dict.from_list([#(spec, ns)]),
      dict.new(),
    )
  assert string.contains(
    rt_inspect.format_error(st, err),
    "was re-loaded with an export",
  )
  Nil
}

pub fn reused_module_gaining_reexport_is_a_link_error_test() -> Nil {
  let spec = "/shared.js"
  let no_resolve = fn(_dep, _parent) { Error(loader.ResolveForbidden) }
  let no_load = fn(_resolved, _attributes) { Error(loader.LoadForbidden) }

  let assert Ok(first) =
    module.compile_bundle(spec, "export const x = 1;", no_resolve, no_load)
  let assert #(Ok(module.EvaluatedBundle(namespace: ns, ..)), st) =
    module.evaluate_bundle(agent(), first, rt_async.drain)

  let dep_resolve = fn(dep, _parent) {
    case dep {
      "./dep.js" -> Ok("/dep.js")
      _ -> Error(loader.ResolveForbidden)
    }
  }
  let dep_load = fn(resolved, _attributes) {
    case resolved {
      "/dep.js" -> Ok(loader.SourceText("export const y = 2;"))
      _ -> Error(loader.LoadForbidden)
    }
  }
  let assert Ok(second) =
    module.compile_bundle(
      spec,
      "export const x = 1; export { y } from './dep.js';",
      dep_resolve,
      dep_load,
    )
  let assert #(Error(err), st) =
    module.link_for_evaluation_reusing(
      st,
      second,
      dict.from_list([#(spec, ns)]),
      dict.new(),
    )
  assert string.contains(
    rt_inspect.format_error(st, err),
    "was re-loaded with an export",
  )
  Nil
}
