//// The parser keeps the values of an array of constants in place of its elements

import arc/engine.{Returned}
import arc/parser
import arc/parser/ast
import arc/rt/types.{KStr}
import gleam/list
import gleam/set
import gleam/string
import rt_helpers

const elements =
  "0, -0, 1, -1, 2147483647, 2147483648, -2147483649, 1.5, -1.5, 1e400, -1e400, ~5, +7, 12n, -12n, 'a', 'grüße', '', true, !0, null, void 0"

const text =
  "function text(list) { return list.length + ':' + list.map(x => Object.is(x, -0) ? '-0' : typeof x + ' ' + x).join() }"

const expected =
  "22:number 0,-0,number 1,number -1,number 2147483647,number 2147483648,number -2147483649,number 1.5,number -1.5,number Infinity,number -Infinity,number -6,number 7,bigint 12,bigint -12,string a,string grüße,string ,boolean true,boolean true,object null,undefined undefined"

fn text_of(source: String) -> String {
  let assert Ok(#(Returned(value:), _)) = engine.eval(engine.new(), source)
  let assert KStr(text) = rt_helpers.classify(value)
  text
}

pub fn array_of_constants_where_it_is_written_test() {
  assert text_of(text <> "; text([" <> elements <> "])") == expected
}

// long enough that functions wait, packed, for their first call
pub fn array_of_constants_in_a_waiting_function_test() {
  let source =
    "/*"
    <> string.repeat(" ", 70_000)
    <> "*/"
    <> text
    <> "; function make() { return ["
    <> elements
    <> "] } text(make())"
  assert text_of(source) == expected
}

pub fn array_of_constants_is_new_each_time_test() {
  assert text_of(
      "function make() { return [[1, 2], [3, 'b']] }
       var one = make(); one[0].push(9); one[1][0] = 8; one.length = 1;
       JSON.stringify([one, make()])",
    )
    == "[[[1,2,9]],[[1,2],[3,\"b\"]]]"
}

pub fn array_of_constants_is_no_pattern_test() {
  use source <- list.each([
    "[1] = [2]", "({ a: [1] } = {})", "for ([1] of []);", "for ([1] in {});",
    "[[1]] = [[2]]", "[...[1]] = []", "([1]) => 1", "([1] = []) => 1", "[1]++",
    "[1] += 2",
  ])
  assert text_of("
    var name = 'none';
    try { Function(" <> string.inspect(source) <> ") } catch (e) { name = e.name }
    name") == "SyntaxError"
}

pub fn only_an_array_of_constants_is_kept_as_values_test() {
  let kept = fn(source) {
    let assert Ok(#(body, _)) =
      parser.parse_script_lazily(source, compile_now: set.new())
    case body {
      [
        ast.StmtWithLine(
          statement: ast.ExpressionStatement(
            expression: ast.ConstantArray(..),
            ..,
          ),
          ..,
        ),
      ] -> True
      _ -> False
    }
  }
  assert kept("[1, 'a', -2, null]")
  assert !kept("[]")
  assert !kept("[1, , 2]")
  assert !kept("[1, x]")
  assert !kept("[1, undefined]")
  assert !kept("[...'ab']")
}

pub fn array_of_constants_as_a_class_field_test() {
  assert text_of(
      "class A { list = [1, 2]; flags = [!0, void 0] }
       var a = new A, b = new A; a.list.push(3); JSON.stringify([a, b])",
    )
    == "[{\"list\":[1,2,3],\"flags\":[true,null]},{\"list\":[1,2],\"flags\":[true,null]}]"
}
