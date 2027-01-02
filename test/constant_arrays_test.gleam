//// An array literal of nothing but constants is one instruction, and the arrays that it
//// makes share their elements until one is written to.

import arc/engine.{Returned}
import gleam/list
import gleam/string

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

pub fn each_run_makes_an_array_of_its_own_test() {
  assert result(
      "
  const make = () => [1, 2, 3], all = Array.from({ length: 9 }, make);
  all[0].push(4); all[1][0] = 'x'; all[2].length = 1; all[3].reverse(); all[4].shift();
  delete all[5][1]; all[6].name = 'n'; all[7].fill(0); Object.freeze(all[8]);
  const other = make(); other[2]++;
  [...all, other, make()].map(a => a.join('-') + (a.name ?? '') + Object.isFrozen(a)).join(' ')
  ",
    )
    == "'1-2-3-4false x-2-3false 1false 3-2-1false 2-3false 1--3false 1-2-3nfalse 0-0-0false 1-2-3true 1-2-4false 1-2-3false'"
}

pub fn a_long_one_in_a_loop_test() {
  let numbers = list.repeat("7", 100) |> string.join(",")
  assert result("
  let sum = 0;
  for (let i = 0; i < 5000; i++) { const a = [" <> numbers <> "]; a[i % 100] = i; a.push(i); sum += a[99] + a[0] + a.length; }
  sum
  ") == "824250"
}

pub fn every_kind_of_constant_test() {
  assert result(
      "
  const a = [1, -1, 1.5, -0, +3, ~5, 2 ** 31, 12n, -4n, 'text', '', \"caf\\u00e9\", true, !0, null, 1e400, -1e400];
  a.map(x => typeof x === 'bigint' ? x + 'n' : Object.is(x, -0) ? '-0' : String(x)).join()
  ",
    )
    == "'1,-1,1.5,-0,3,-6,2147483648,12n,-4n,text,,café,true,true,null,Infinity,-Infinity'"
}

pub fn elements_that_are_not_constants_test() {
  assert result(
      "
  const x = 5; let calls = 0; const f = () => ++calls;
  [[1, , 2], [, 1], [1, ,], [x, 1], [1, x], [...[1, 2], 3], [1, [2, [3]]], [f(), 1, f()], [undefined, 1], [], [-x, 1]]
    .map(a => a.length + ':' + JSON.stringify(a)).join(' ')
  ",
    )
    == "'3:[1,null,2] 2:[null,1] 2:[1,null] 2:[5,1] 2:[1,5] 3:[1,2,3] 2:[1,[2,[3]]] 3:[1,1,2] 2:[null,1] 0:[] 2:[-5,1]'"
}

pub fn where_literals_are_used_at_once_test() {
  assert result(
      "
  const f = (...rest) => rest.length + rest.join('');
  let [a, b = 9] = [1]; [a, b] = [b, a];
  function d(list = [1, 2]) { list.push(3); return list.length; }
  class C { own = [1]; static all = [2, 3]; }
  const c = new C(); c.own.push(5);
  let keys = ''; for (const k in ['x', 'y']) keys += k;
  let values = ''; for (const v of [7, 8]) values += v;
  [a, b, f(...[1, 2]), d(), d(), c.own, new C().own, C.all, keys, values, [3, 1, 2].sort(), [1, 2].includes(2), 'a-b'.split(['-']),
   ((x) => x`1${[1, 2]}`)((s, v) => v), [1, 2] + '', `${[1, 2]}`, [5] * 2].join(' ')
  ",
    )
    == "'9 1 212 3 3 1,5 1 2,3 01 78 1,2,3 true a,b 1,2 1,2 1,2 10'"
}
