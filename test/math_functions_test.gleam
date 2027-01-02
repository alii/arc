//// Answers that Node 22 gives

import arc/engine.{Returned}
import gleam/string

const show =
  "
  var show = x => Object.is(x, -0) ? '-0' : String(x);
  var each = (f, ...xs) => xs.map(x => show(f(x))).join(' ');
"

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

pub fn cube_roots_of_cubes_are_whole_test() {
  assert run(show <> "var wrong = [];
       for (var k = -500; k <= 500; k++) if (Math.cbrt(k * k * k) !== k) wrong.push(k);
       wrong.join()") == "''"
  assert run(
      show <> "each(Math.cbrt, 2, 1e300, 1e-300, 5e-324, -0, 0.1, -Infinity)",
    )
    == "'1.2599210498948732 1e+100 1e-100 1.7031839360032603e-108 -0 0.4641588833612779 -Infinity'"
}

pub fn hypot_keeps_what_rounding_loses_test() {
  assert run(
      show
      <> "[Math.hypot(0.1, 0.2, 0.3), Math.hypot(1e-5, 1, 1e-5), Math.hypot(3, 4, 12, 84)].join(' ')",
    )
    == "'0.37416573867739417 1.0000000001 85'"
  assert run(
      show
      <> "[Math.hypot(NaN, 1, -Infinity), Math.hypot(-Infinity, NaN), Math.hypot(1, NaN), Math.hypot(-0)].join(' ')",
    )
    == "'Infinity Infinity NaN 0'"
}

pub fn rounding_near_zero_and_past_the_safe_integers_test() {
  assert run(
      show
      <> "each(Math.round, 0, -0, 0.4, 0.5, -0.4, -0.5, -0.6, 0.49999999999999994, 1e15 + 0.5, -1e15 - 0.5, 4503599627370495.5, 2 ** 53, 1e300, NaN, -Infinity)",
    )
    == "'0 -0 0 1 -0 -0 -1 0 1000000000000001 -1000000000000000 4503599627370496 9007199254740992 1e+300 NaN -Infinity'"
  assert run(
      show
      <> "each(Math.ceil, 0, -0, 0.4, 0.5, -0.4, -0.5, -0.6, 0.49999999999999994, 1e15 + 0.5, -1e15 - 0.5, 4503599627370495.5, 2 ** 53, 1e300, NaN, -Infinity)",
    )
    == "'0 -0 1 1 -0 -0 -0 1 1000000000000001 -1000000000000000 4503599627370496 9007199254740992 1e+300 NaN -Infinity'"
  assert run(
      show
      <> "each(Math.trunc, 0, -0, 0.4, 0.5, -0.4, -0.5, -0.6, 0.49999999999999994, 1e15 + 0.5, -1e15 - 0.5, 4503599627370495.5, 2 ** 53, 1e300, NaN, -Infinity)",
    )
    == "'0 -0 0 0 -0 -0 -0 0 1000000000000000 -1000000000000000 4503599627370495 9007199254740992 1e+300 NaN -Infinity'"
  assert run(
      show
      <> "each(Math.floor, 0, -0, 0.4, 0.5, -0.4, -0.5, -0.6, 0.49999999999999994, 1e15 + 0.5, -1e15 - 0.5, 4503599627370495.5, 2 ** 53, 1e300, NaN, -Infinity)",
    )
    == "'0 -0 0 0 -1 -1 -1 0 1000000000000000 -1000000000000001 4503599627370495 9007199254740992 1e+300 NaN -Infinity'"
}

pub fn at_the_edges_of_their_domain_test() {
  assert run(
      show
      <> "['sign','sin','cos','tan','asin','acos','atan','exp','expm1','log','log2','log10','log1p','sinh','cosh','tanh','asinh','acosh','atanh','fround','clz32']
        .map(n => n + ': ' + each(x => Math[n](x) && +Math[n](x).toPrecision(12), -Infinity, -2, -1, -0, 0, 1, Infinity, NaN)).join(' | ')",
    )
    == "'"
    <> string.join(
      [
        "sign: -1 -1 -1 -0 0 1 1 NaN",
        "sin: NaN -0.909297426826 -0.841470984808 -0 0 0.841470984808 NaN NaN",
        "cos: NaN -0.416146836547 0.540302305868 1 1 0.540302305868 NaN NaN",
        "tan: NaN 2.18503986326 -1.55740772465 -0 0 1.55740772465 NaN NaN",
        "asin: NaN NaN -1.57079632679 -0 0 1.57079632679 NaN NaN",
        "acos: NaN NaN 3.14159265359 1.57079632679 1.57079632679 0 NaN NaN",
        "atan: -1.57079632679 -1.10714871779 -0.785398163397 -0 0 0.785398163397 1.57079632679 NaN",
        "exp: 0 0.135335283237 0.367879441171 1 1 2.71828182846 Infinity NaN",
        "expm1: -1 -0.864664716763 -0.632120558829 -0 0 1.71828182846 Infinity NaN",
        "log: NaN NaN NaN -Infinity -Infinity 0 Infinity NaN",
        "log2: NaN NaN NaN -Infinity -Infinity 0 Infinity NaN",
        "log10: NaN NaN NaN -Infinity -Infinity 0 Infinity NaN",
        "log1p: NaN NaN -Infinity -0 0 0.69314718056 Infinity NaN",
        "sinh: -Infinity -3.62686040785 -1.17520119364 -0 0 1.17520119364 Infinity NaN",
        "cosh: Infinity 3.76219569108 1.54308063482 1 1 1.54308063482 Infinity NaN",
        "tanh: -1 -0.964027580076 -0.761594155956 -0 0 0.761594155956 1 NaN",
        "asinh: -Infinity -1.44363547518 -0.88137358702 -0 0 0.88137358702 Infinity NaN",
        "acosh: NaN NaN NaN NaN NaN 0 Infinity NaN",
        "atanh: NaN NaN -Infinity -0 0 Infinity NaN NaN",
        "fround: -Infinity -2 -1 -0 0 1 Infinity NaN",
        "clz32: 32 0 0 32 32 31 32 32",
      ],
      " | ",
    )
    <> "'"
}

pub fn arguments_are_converted_in_order_test() {
  assert run(
      show
      <> "var log = [], n = (v) => ({ valueOf() { log.push(v); return v } });
       var all = [Math.hypot(n(3), NaN, n('4')), Math.max(n(1), 'x', n(5)), Math.pow(n(2), n(10)), Math.imul(n(NaN), n(3), n(9)),
         Math.atan2(n(0), n(-1)), Math.sign(n(-3), n(8)), Math.max(), Math.min(), Math.hypot(), Math.imul(Infinity), Math.atan2(1), Math.round()];
       all.join(' ') + ' | ' + log.join(' ')",
    )
    == "'NaN NaN 1024 0 3.141592653589793 -1 -Infinity Infinity 0 0 NaN NaN | 3 4 1 5 2 10 NaN 3 0 -1 -3'"
}
