//// builtins given far more arguments than a call usually has

import arc/engine.{Returned}

fn eval(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

pub fn max_and_min_test() {
  assert eval(
      "const show = x => Object.is(x, -0) ? '-0' : String(x), many = Array.from({ length: 2000 }, (_, i) => i * 7919 % 2003 - 1000);
      let asked = 0;
      const odd = { valueOf() { asked++; return 5000 } };
      [Math.max(...many), Math.min(...many), Math.max(...many, odd), Math.min(NaN, ...many, odd), Math.max(-0, -0, 0, -0), Math.min(0, 0, -0, 0),
        Math.max(-0, -0, -0), Math.max(7), Math.max('8', 7, 6), Math.min(1.5, Infinity, 2), Math.max(1, -Infinity, 0.5), asked].map(show).join()",
    )
    == "'1002,-1000,5000,NaN,0,-0,-0,7,8,1.5,1,2'"
}

pub fn push_test() {
  assert eval(
      "const wrong = [];
      for (const n of [0, 1, 7, 8, 9, 64, 70]) for (const m of [1, 32, 33, 64, 300, 1000]) {
        const a = Array.from({ length: n }, (_, i) => i), b = Array.from({ length: m }, (_, i) => -i);
        if (n > 1) delete a[1];
        const length = a.push(...b);
        a.push('last');
        if (length !== n + m || a.length !== n + m + 1 || a[n] !== 0 || a[n + m - 1] !== 1 - m || a.at(-1) !== 'last' || (n > 1 && 1 in a) || (n && a[0] !== 0)) wrong.push(n + '+' + m);
      }
      wrong.join()",
    )
    == "''"
}

pub fn arguments_with_a_negative_length_test() {
  assert eval(
      "function count() { return arguments.length }
      function pass(length) { arguments.length = length; return [count.apply(null, arguments), Math.max.apply(null, arguments), Reflect.apply(count, null, arguments), [...arguments].length, Array.from(arguments).length] }
      [pass(-1, 2), pass(-17, 2, 3), pass(1, 5)].join('|')",
    )
    == "'0,-Infinity,0,0,0|0,-Infinity,0,0,0|1,1,1,1,1'"
}
