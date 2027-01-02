//// Methods that make an array out of another one and may share its elements: neither array
//// sees what is later done to the other, and callbacks that change the source are seen as
//// they would be one element at a time.

import arc/engine.{Returned}

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const made =
  "
  const log = [];
  const show = v => Array.isArray(v) ? '[' + Array.from(v, (x, i) => i in v ? show(x) : '_').join() + ']' : v instanceof Map ? 'M' + show([...v]) : v instanceof Error ? v.name : typeof v === 'function' ? 'f' : v && typeof v === 'object' ? '{' + Object.keys(v).map(k => k + ':' + show(v[k])).join() + '}' : String(v);
  const attempt = f => { try { return show(f()); } catch (e) { return show(e); } };
  const digits = n => Array.from({ length: n }, (_, i) => i % 10);
"

pub fn copies_do_not_share_writes_test() {
  assert result(made <> "
  const out = [];
  for (const copy of [a => a.with(1, 'w'), a => a.toSpliced(1, 1, 's'), a => a.toSpliced(0, 2), a => a.toSpliced(-1), a => a.toReversed(), a => a.flat(), a => a.toSpliced()]) {
    const a = digits(70), b = copy(a), c = copy(a);
    a[1] = 'A'; a.push('more'); b[1] = 'B'; b.pop(); c.shift(); c.unshift('C', 'D');
    out.push([a, b, c].map(x => x.slice(0, 4).join('') + x.slice(-3).join('') + x.length).join(' '));
  }
  out.join('; ')
") == "'0A2389more71 0B2367869 CDw278971; 0A2389more71 0B2367869 CDs278971; 0A2389more71 2B4567867 CD3478969; 0A2389more71 0B2356768 CD1267870; 0A2389more71 9B7632169 CD8721071; 0A2389more71 0B2367869 CD1278971; 0A2389more71 0B2367869 CD1278971'"
}

pub fn holes_and_bounds_test() {
  assert result(made <> "
  const h = [1, , 3];
  [attempt(() => h.with(0, 9)), attempt(() => h.with(3, 1)), attempt(() => h.with(-4, 1)), attempt(() => h.toSpliced(0, 1)), attempt(() => h.toReversed()),
    attempt(() => h.flat()), attempt(() => [h, [h]].flat()), attempt(() => [h, [h]].flat(2)), attempt(() => h.flatMap(x => [x, , x])),
    attempt(() => Object.freeze([1, 2]).with(0, 5)), attempt(() => [1, 2].toSpliced(1, 0, 7, 8)), attempt(() => [[[1, [2]]]].flat(Infinity)), attempt(() => [[1]].flat(0)), attempt(() => [1].flatMap())].join(' ')
") == "'[9,undefined,3] RangeError RangeError [undefined,3] [3,undefined,1] [1,3] [1,3,[1,_,3]] [1,3,1,3] [1,1,3,3] [5,2] [1,7,8,2] [1,2] [[1]] TypeError'"
}

pub fn arrays_that_hold_themselves_test() {
  assert result(made <> "
  const a = [1]; a.push(a);
  let deep = []; for (let i = 0; i < 3000; i++) deep = [i, deep];
  [attempt(() => a.flat(Infinity)), a.flat(3).length, deep.flat(Infinity).length, deep.flat(4).length].join()
") == "'RangeError,5,3000,6'"
}

pub fn callbacks_that_change_the_source_test() {
  assert result(made <> "
  const out = [];
  for (const change of [a => a.push('p'), a => a.pop(), a => { a.length = 2; }, a => { a[3] = ['new']; }, a => { delete a[2]; }, a => Object.defineProperty(a, 3, { get() { log.push('get'); return 'got'; }, configurable: true }), a => a.shift()]) {
    for (const use of [(a, f) => a.flatMap(f), (a, f) => Map.groupBy(a, x => f(x)[0]), (a, f) => Object.groupBy(a, x => f(x)[0])]) {
      const a = [0, 1, 2, 3, 4]; let calls = 0;
      out.push(attempt(() => use(a, x => { if (calls++ === 1) change(a); return [x, calls]; })));
    }
  }
  out.join(' ') + log
") == "'[0,1,1,2,2,3,3,4,4,5] M[[0,[0]],[1,[1]],[2,[2]],[3,[3]],[4,[4]],[p,[p]]] {0:[0],1:[1],2:[2],3:[3],4:[4],p:[p]} [0,1,1,2,2,3,3,4] M[[0,[0]],[1,[1]],[2,[2]],[3,[3]]] {0:[0],1:[1],2:[2],3:[3]} [0,1,1,2] M[[0,[0]],[1,[1]]] {0:[0],1:[1]} [0,1,1,2,2,3,[new],4,4,5] M[[0,[0]],[1,[1]],[2,[2]],[[new],[[new]]],[4,[4]]] {0:[0],1:[1],2:[2],4:[4],new:[[new]]} [0,1,1,2,3,3,4,4] M[[0,[0]],[1,[1]],[undefined,[undefined]],[3,[3]],[4,[4]]] {0:[0],1:[1],3:[3],4:[4],undefined:[undefined]} [0,1,1,2,2,3,got,4,4,5] M[[0,[0]],[1,[1]],[2,[2]],[got,[got]],[4,[4]]] {0:[0],1:[1],2:[2],4:[4],got:[got]} [0,1,1,2,3,3,4,4] M[[0,[0]],[1,[1]],[3,[3]],[4,[4]]] {0:[0],1:[1],3:[3],4:[4]}get,get,get'"
}

pub fn what_callbacks_return_test() {
  assert result(made <> "
  class Sub extends Array {}
  const kept = [];
  const values = [[], [1], Sub.of(1, 2), new Proxy([1, 2], { get(t, k, r) { log.push(String(k)); return Reflect.get(t, k, r); } }), { length: 1, 0: 'x' }, 'ab', [[1]], [, 1]];
  const all = values.flatMap(x => x);
  const nested = [1, 2, 3].flatMap(x => { const r = [x, [x]]; kept.push(r); if (kept.length > 1) kept[0].push('late'); return r; });
  const from = Sub.from([1, [2]]);
  [show(all), show(nested), show(kept), from.flat() instanceof Sub, from.flatMap(x => x) instanceof Sub, from.with(0, 1) instanceof Sub, log.join()].join(' ')
") == "'[1,1,2,1,2,{0:x,length:1},ab,[1],1] [1,[1],2,[2],3,[3]] [[1,[1],late,late],[2,[2]],[3,[3]]] true true false length,0,1'"
}

pub fn keys_of_groups_test() {
  assert result(made <> "
  const keys = [0, -0, NaN, NaN, '0', null, undefined, undefined, 1.5, 'x', { toString() { log.push('s'); return 'x'; } }];
  const m = Map.groupBy(keys, k => k), o = Object.groupBy(keys, k => k);
  [m.size, show([...m.keys()].slice(0, 7)), Object.is([...m.keys()][0], 0), show(o), Object.getPrototypeOf(o), log.length,
    attempt(() => Map.groupBy([1], x => { throw new RangeError(); })), attempt(() => Object.groupBy([1], () => ({ toString() { throw new SyntaxError(); } }))), attempt(() => Map.groupBy(null, x => x)), attempt(() => Object.groupBy([], 1))].join(' ')
") == "'8 [0,NaN,0,null,undefined,1.5,x] true {0:[0,0,0],NaN:[NaN,NaN],null:[null],undefined:[undefined,undefined],1.5:[1.5],x:[x,{toString:f}]}  1 RangeError SyntaxError TypeError TypeError'"
}

pub fn many_elements_test() {
  assert result(made <> "
  const n = 3000, a = digits(n), sum = x => x.reduce((s, v) => s + v, 0);
  const pairs = a.flatMap((x, i) => [x, { i }]), groups = Map.groupBy(a, x => x % 3), named = Object.groupBy(a, x => 'k' + x);
  [pairs.length, pairs[5999].i, sum(pairs.filter(x => typeof x === 'number')), [...groups.values()].map(g => g.length).join('/'), Object.keys(named).join(''), sum(named.k7), sum(a.with(2999, 0)), sum(a.toSpliced(1500, 1000)), sum(a.toReversed()), a.map(x => [x]).flat().length].join()
") == "'6000,2999,13500,1200/900/900,k0k1k2k3k4k5k6k7k8k9,2100,13491,9000,13500,3000'"
}
