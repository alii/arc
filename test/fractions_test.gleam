// numbers that aren't whole, or came out whole, where whole ones have the quick ways

import arc/engine.{Returned}

@external(erlang, "rt_helpers_ffi", "reductions")
fn reductions(work: fn() -> a) -> Int

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

// the sum over all the results is what node gives
pub fn operators_and_keys_match_node_test() {
  assert run(
      "
const half = 0.5
const whole = (n) => n * 2 * half
const values = [0, -0, 3, -3, 1.5, -1.5, 0.3, -0.7, whole(7), whole(-8), 4294967295.5, -2147483648.5,
  2147483648.9, 4503599627370495.5, -4503599627370495.5, 9007199254740992, 1e15, 1e21, 1e300,
  -1e300, 5e-324, NaN, Infinity, -Infinity, '3.7', '', null, undefined, true]
const ops = ['|', '&', '^', '<<', '>>', '>>>', '===', '!==', '==', '!=', '<', '%', '-']
const show = (v) => Object.is(v, -0) ? '-0' : String(v)
const literal = (v) => typeof v === 'string' ? JSON.stringify(v) : show(v)
let out = ''
for (const op of ops) {
  const locals = new Function('x', 'y', `const r = x ${op} y; return r`)
  const stack = new Function('x', 'y', `return (0, x) ${op} (0, y)`)
  const branch = new Function('x', 'y', `if (x ${op} y) return 1; return 0`)
  for (const y of values) {
    const known = new Function('x', `return (0, x) ${op} ${literal(y)}`)
    const chosen = new Function('x', `return x ${op} ${literal(y)} ? 1 : 0`)
    for (const x of values) {
      const r = show(locals(x, y))
      if (show(stack(x, y)) !== r || show(known(x)) !== r) out += `${op} ${show(x)} ${show(y)} differs `
      if (branch(x, y) !== chosen(x)) out += `${op} ${show(x)} ${show(y)} branches `
      out += r + ' '
    }
  }
}
for (const x of values) {
  out += [~x, ~~x, -x, !x, x ? 1 : 0, x && 2, x || 3].map(show) + ' '
}
const keys = [whole(0), -whole(0), whole(2), 1.5, -1.5, whole(4294967294), whole(4294967295), 1e21, NaN]
for (const make of [() => [1, 2, 3], () => ({ 0: 1, 2: 3, 1.5: 4, '-1.5': 5 }), () => 'abc',
  () => new Uint8Array(3), () => new Float64Array(3), function () { return arguments }]) {
  for (const key of keys) {
    const o = make(1, 2, 3)
    out += show(o[key]) + ' '
    o[key] = 9
    out += show(o[key]) + Object.keys(o) + (key in Object(o) && 1) + ' '
  }
}
let sum = 7
for (let i = 0; i < out.length; i++) sum = (sum * 31 + out.charCodeAt(i)) | 0
;[out.length, sum, out.includes('differs'), out.includes('branches')].join(' ')
",
    )
    == "'57344 -384761070 false false'"
}

fn cost(expression: String, x: String) -> Int {
  let source =
    "(function (x, a) { let t; for (let i = 0; i < 20000; i++) t = "
    <> expression
    <> "; return t })("
    <> x
    <> ", [1, 2, 3, 4])"
  let eng = engine.new()
  use <- reductions
  engine.eval(eng, source)
}

pub fn a_fraction_costs_little_more_than_a_whole_number_test() {
  let compare = fn(expression) {
    assert cost(expression, "2.5") < 2 * cost(expression, "2")
  }
  compare("x | 0")
  compare("x >>> 0")
  compare("x === 7")
  compare("x ? 1 : 2")
  assert cost("a[x]", "1.5 * 2") < 3 * cost("a[x]", "3")
}
