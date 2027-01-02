//// A function with many variables writes several of them at once after its first
//// runs. These look at the variables in every place where that could show, and
//// each function runs often enough to have been built for it.

import arc/engine.{Returned}
import gleam/int
import gleam/list
import gleam/string

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const helpers =
  "
  const add = (a, b) => a + b;
  const each = f => {
    const seen = [];
    for (let i = 0; i < 30; i++) seen.push(f(i % 3));
    return [...new Set(seen)].join(' ');
  };
"

// `body` can write v0 up to the last, and all are given back
fn function(count: Int, body: String) -> String {
  let names =
    int.range(from: 0, to: count, with: [], run: list.prepend)
    |> list.reverse
    |> list.map(fn(i) { "v" <> int.to_string(i) })
    |> string.join(", ")
  "function f(x) { let "
  <> names
  <> "; "
  <> body
  <> "; return ["
  <> names
  <> "].join(); }"
}

fn all_runs(count: Int, body: String) -> String {
  result(helpers <> function(count, body) <> " each(f)")
}

pub fn a_row_of_writes_in_every_size_of_frame_test() {
  use count <- list.each([12, 16, 17, 18, 23, 24, 25, 31, 40, 47, 58, 63, 70])
  let writes =
    int.range(from: 0, to: count, with: "", run: fn(acc, i) {
      acc <> "v" <> int.to_string(i) <> " = x + " <> int.to_string(i) <> "; "
    })
  let expected =
    list.map([0, 1, 2], fn(x) {
      int.range(from: x, to: x + count, with: [], run: list.prepend)
      |> list.reverse
      |> list.map(int.to_string)
      |> string.join(",")
    })
    |> string.join(" ")
  // the loop leaves the registers to others
  let body = "for (let i = 0; i < 2; i++) { " <> writes <> " }"
  assert all_runs(count, body) == "'" <> expected <> "'"
}

pub fn values_move_along_a_row_of_variables_test() {
  assert all_runs(
      20,
      "v10 = x; v11 = 1; v12 = 2; v13 = 3; v14 = 4; v15 = 5; v16 = 6;
       for (let i = 0; i < 4; i++) {
         v17 = v16; v16 = v15; v15 = v14; v14 = v13; v13 = v12; v12 = v11; v11 = v10; v10 = v17;
       }",
    )
    == "',,,,,,,,,,3,4,5,6,0,1,2,3,, ,,,,,,,,,,3,4,5,6,1,1,2,3,, ,,,,,,,,,,3,4,5,6,2,1,2,3,,'"
}

pub fn a_write_among_the_arguments_of_a_call_test() {
  assert all_runs(
      20,
      "for (let i = 0; i < 2; i++) {
         v1 = add(v2 = x + 1, v3 = v2 * 2);
         v4 = [v5 = 'a', v6 = 'b', v5 + v6, (v7 = 7, v8 = 8)].join('');
         v9 = { k: v10 = 10, l: v11 = 11 }.k;
         v12 = `${v13 = 13}-${v14 = 14}`;
       }",
    )
    == "',3,1,2,abab8,a,b,7,8,10,10,11,13-14,13,14,,,,, ,6,2,4,abab8,a,b,7,8,10,10,11,13-14,13,14,,,,, ,9,3,6,abab8,a,b,7,8,10,10,11,13-14,13,14,,,,,'"
}

pub fn writes_on_some_ways_only_test() {
  assert all_runs(
      20,
      "for (let i = 0; i < 2; i++) {
         v1 = 1; v2 = x ? (v3 = 'yes') : (v4 = 'no'); v5 = 5;
         v6 = x && (v7 = 7); v8 = 8; v9 = x === 1 || (v10 = 10); v11 = null ?? 11;
         if (x === 2) v12 = 12; v13 = 13; v14 = x?.y?.z; v15 = 15;
         switch (x) { case 0: v16 = 'zero'; case 1: v17 = 'one'; break; default: v18 = 'more'; }
         v19 = 19;
       }",
    )
    == "',1,no,,no,5,0,,8,10,10,11,,13,,15,zero,one,,19 ,1,yes,yes,,5,7,7,8,true,,11,,13,,15,,one,,19 ,1,yes,yes,,5,7,7,8,10,10,11,12,13,,15,,,more,19'"
}

pub fn loops_and_jumps_between_writes_test() {
  assert all_runs(
      20,
      "v1 = 0; v2 = 0; v3 = 0; v4 = 0;
       outer: for (v5 = 0; v5 < 4; v5++) {
         v6 = v5; v7 = v6 + 1;
         do { v8 = v7; v9 = v8 * 2; if (v9 === 6) continue outer; v7 = v9; v10 = v7; } while (v7 < 5);
         v11 = v5; v12 = v11 + x; if (v12 > 3) break; v13 = v12;
       }",
    )
    == "',0,0,0,0,4,3,8,4,8,8,3,3,3,,,,,, ,0,0,0,0,3,3,8,4,8,8,3,4,2,,,,,, ,0,0,0,0,3,3,8,4,8,8,3,5,3,,,,,,'"
}

pub fn a_catch_finds_what_was_written_before_the_throw_test() {
  assert all_runs(
      20,
      "for (let i = 0; i < 2; i++) {
         try { v1 = x; v2 = 2; v3 = x === 1 ? null.y : 3; v4 = 4; v5 = 5; }
         catch (e) { v6 = e.name; v7 = [v1, v2, v3].join('/'); }
         finally { v8 = 8; v9 = 9; }
       }",
    )
    == "',0,2,3,4,5,,,8,9,,,,,,,,,, ,1,2,,,,TypeError,1/2/,8,9,,,,,,,,,, ,2,2,3,4,5,,,8,9,,,,,,,,,,'"
}

pub fn closures_take_what_was_just_written_test() {
  assert result(helpers <> "
    function f(x) {
      const made = [];
      let a = 0, b = 0, c = 0, d = 0, e, g, h, i, j, k, l, m, n, o, p, q, r;
      for (let t = 0; t < 2; t++) {
        const one = x + t; const two = one + 1; e = two; g = e;
        made.push(() => one + ':' + two);
        h = g; i = h; j = i; k = j; made.push(() => k); k = k + 1; l = k;
        a = l; b = a; c = b; d = c; m = d; n = m; o = n; p = o; q = p; r = q;
      }
      return made.map(f => f()).concat(r).join();
    }
    each(f)") == "'0:1,3,1:2,3,3 1:2,4,2:3,4,4 2:3,5,3:4,5,5'"
}

pub fn generators_and_async_functions_test() {
  assert result(helpers <> "
    function* g(x) {
      let a, b, c, d, e, f, h, i, j, k, l, m, n, o, p, q, r;
      for (let t = 0; t < 2; t++) {
        a = x; b = a + 1; c = b + 1; d = yield c; e = d; f = e; h = f; i = h; j = i; k = j;
        l = k; m = l; n = m; o = yield [a, b, c, d, n].join('/'); p = o; q = p; r = q;
      }
      return r;
    }
    each(x => { const it = g(x), seen = []; for (let s = 0; s < 5; s++) seen.push(it.next(s).value); return seen.join(); })
  ") == "'2,0/1/2/1/1,2,0/1/2/3/3,4 3,1/2/3/1/1,3,1/2/3/3/3,4 4,2/3/4/1/1,4,2/3/4/3/3,4'"
}

// what `read` calls has the function run so often that the rest of this call,
// with some writes still to come, could go on in the newer code
pub fn a_function_finished_while_it_waits_test() {
  let names = "a, b, c, d, e, g, h, i, j, k, l, m, n, p, q, r, s, u"
  use read <- list.each(["o.again", "o + 1", "+o", "`${o}`", "o < 60", "call()"])
  assert result("
    let calls = 0;
    const call = () => { if (calls++ === 0) for (let i = 0; i < 40; i++) f(i); return 50; };
    const o = { get again() { return call(); }, valueOf: call, toString: call };
    function f(x) {
      let " <> names <> ";
      for (let t = 0; t < 2; t++) {
        a = x; b = 1; c = " <> read <> "; d = 3; e = 4; g = 5; h = 6; i = 7; j = 8; k = 9; l = 10;
        m = 11; n = 12; p = 13; q = 14; r = 15; s = 16; u = 17;
      }
      c = '';
      return [" <> names <> "].join();
    }
    f('x')") == "'x,1,,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17'"
}

// a function of a long script waits for its first call to be compiled. Here that of
// the second closure comes after the first one's code was built for its writes
pub fn a_closure_that_waited_until_the_code_was_built_test() {
  let names = "a, b, c, d, e, g, h, i, j, k, l, m, n, p, q, r, s, u"
  let source = "
    function make(o) {
      return function (x) {
        let " <> names <> ";
        for (let t = 0; t < 2; t++) {
          a = x; b = 1; c = o; d = 3; e = 4; g = 5; h = 6; i = 7; j = 8; k = 9; l = 10;
          m = 11; n = 12; p = 13; q = 14; r = 15; s = 16; u = 17;
        }
        return [" <> names <> "].join();
      };
    }
    const first = make('o'), second = make(2);
    for (let i = 0; i < 20; i++) first(i);
    second('x')"
  let long = "/*" <> string.repeat("-", 70_000) <> "*/"
  assert result(long <> source)
    == "'x,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17'"
}

// and a generator or an async function has such code from its first call on
pub fn a_generator_that_waited_for_its_first_call_test() {
  let names = "a, b, c, d, e, g, h, i, j, k, l, m, n, p, q, r, s, u"
  let body = "
      let " <> names <> ";
      for (let t = 0; t < 2; t++) {
        a = x; b = 1; c = 2; d = 3; e = 4; g = 5; h = 6; i = 7; j = 8; k = 9; l = 10;
        m = 11; n = 12; p = 13; q = 14; r = 15; s = 16; u = 17;
      }
      out = [" <> names <> "].join();"
  let long = "/*" <> string.repeat("-", 70_000) <> "*/ let out; "
  let expected = "'x,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17'"
  assert result(long <> "function* f(x) { " <> body <> " } f('x').next(); out")
    == expected
  assert result(long <> "async function f(x) { " <> body <> " } f('x'); out")
    == expected
}
