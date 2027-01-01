//// Comparators that subtract something of one argument from the same of the other,
//// which are not called where nothing could tell. The expected answers are Node's.

import arc/engine.{Returned}

const program =
  "
var out = []; const log = (...a) => out.push(JSON.stringify(a));
let calls = 0;
const items = []; for (let i = 0; i < 40; i++) items.push({ i, x: (i * 7919) % 11, y: (i * 31) % 7 / 2, v: { w: i % 3 ? i % 5 : -0 } });
const ids = a => a.map(o => o.i).join();
log(ids(items.slice().sort((a, b) => a.x - b.x))); log(ids(items.slice().sort((a, b) => b.x - a.x)));
log(ids(items.slice().sort(function (p, q) { return p.y - q.y; }))); log(ids(items.slice().sort((a, b) => a.v.w - b.v.w)));
log(ids(items.slice().sort((a, b) => b.v.w - a.v.w || a.x - b.x || b.i - a.i))); log(ids(items.slice().sort((a, b) => a.x - b.x || 0)));
 log(ids(items.toSorted((a, b) => a.x - b.x || a.y - b.y)));
log(ids(items.slice().sort((a, b) => a.x - a.x)));
const nums = [5, 1.5, -3, 1e300, -1e300, 0, 7, 7, 2, -0.5, 9007199254740991, 9007199254740990];
log(nums.slice().sort((a, b) => a - b)); log(nums.slice().sort((a, b) => b - a)); log(nums.slice().sort((x, y) => x - x));
log([3, 1, 2].sort((a, b) => a - b).concat([1].sort((a, b) => a - b), [].sort((a, b) => a - b)));
const z = [0, -0, 0, -0, -1, 1]; log(z.slice().sort((a, b) => a - b).map(v => Object.is(v, -0) ? '-0' : v)); log(z.slice().sort((a, b) => b - a).map(v => Object.is(v, -0) ? '-0' : v));
const zs = z.map((v, i) => ({ v, i })); log(ids(zs.slice().sort((a, b) => a.v - b.v))); log(ids(zs.slice().sort((a, b) => b.v - a.v))); log(ids(zs.slice().sort((a, b) => b.v - a.v || b.i - a.i)));
log([3, NaN, 1, 2].sort((a, b) => a - b)); log([3, Infinity, 1, -Infinity].sort((a, b) => a - b).map(String)); log(['10', '9', 8].sort((a, b) => a - b)); log([3, , 1, undefined, 2].sort((a, b) => a - b));
try { [1, 2n].sort((a, b) => a - b); } catch (e) { log(e.constructor.name); } log([3n, 1n, 2n].sort((a, b) => a < b ? -1 : 1).map(String));
log([[2, 'b'], [1, 'a'], [3, 'c']].sort((a, b) => a[0] - b[0])); log([['b', 2], ['a', 1], ['c', 3]].sort((a, b) => b[1] - a[1])); log(Object.entries({ q: 3, r: 1, s: 2 }).sort((a, b) => b[1] - a[1]));
log(['ccc', 'a', 'bb', '', 'dd'].sort((a, b) => a.length - b.length)); log([[1, 2], [], [3]].sort((a, b) => a.length - b.length)); log([[1, 2], [], [3]].sort((a, b) => b.length - a.length));
const seen = []; const spy = [3, 1, 2].map(v => ({ get v() { seen.push(v); return v; } })); spy.sort((a, b) => a.v - b.v); log(seen.length > 3, spy.map(s => s.v));
const px = [2, 1].map(v => new Proxy({ v }, { get(t, k) { calls++; return t[k]; } })); px.sort((a, b) => a.v - b.v); log(calls, px[0].v);
try { [{ v: 1 }, null].sort((a, b) => a.v - b.v); } catch (e) { log(e.constructor.name); } try { [{ v: {} }, {}].sort((a, b) => a.v.w.x - b.v.w.x); } catch (e) { log(e.constructor.name); }
log([{ v: '10' }, { v: 9 }].sort((a, b) => a.v - b.v)); log([{ v: null }, { v: -1 }, { v: true }].sort((a, b) => a.v - b.v));
class P { constructor(v) { this.v = v; } get w() { return -this.v; } } P.prototype.k = 4; const ps = [3, 1, 2].map(v => new P(v)); log(ps.slice().sort((a, b) => a.v - b.v)); log(ps.slice().sort((a, b) => a.w - b.w)); ps[1].k = 9; log(ps.slice().sort((a, b) => b.k - a.k));
function two(a) { var b; return a - b; } log([2, 1].sort(two)); function same(a, a) { return a - a; } log([2, 1].sort(same)); log([2, 1, 3].sort((a, ...b) => a - b)); log([2, 1, 3].sort((a, b = 5) => a - b)); log([2, 1, 3].sort((a, b, c) => a - b));
try { [2, 1].sort(class { constructor(a, b) { return a - b; } }); } catch (e) { log(e.constructor.name); } log([2, 1].sort(async (a, b) => a - b)); log([2, 1].sort(function* (a, b) { return a - b; }));
log(Array.from(new Float64Array([3, 1, -0, 0, 2]).sort((a, b) => b - a), v => Object.is(v, -0) ? '-0' : v)); log(Array.from(new Uint8Array([3, 1, 2]).sort((a, b) => a - b)));
const fz = Object.freeze({ v: 1 }); log([{ v: 2 }, fz].sort((a, b) => a.v - b.v)); const d = [new Date(5), new Date(3)]; log(d.sort((a, b) => a - b).map(Number));
const sy = Symbol(); log([{ [sy]: 2 }, { [sy]: 1 }].sort((a, b) => a[sy] - b[sy]).map(o => o[sy])); log([{ 0: 2 }, { 0: 1 }, [0]].sort((a, b) => a[0] - b[0])); log(Array.prototype.sort.call({ length: 3, 0: 3, 1: 1, 2: 2 }, (a, b) => a - b));
"

pub fn sort_by_key_test() {
  let assert Ok(#(_, eng)) = engine.eval(engine.new(), program)
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(eng, "out.join('|').replaceAll('\"', '`')")
  assert engine.inspect(eng, value)
    == "'[`0,11,22,33,10,21,32,9,20,31,8,19,30,7,18,29,6,17,28,39,5,16,27,38,4,15,26,37,3,14,25,36,2,13,24,35,1,12,23,34`]|[`1,12,23,34,2,13,24,35,3,14,25,36,4,15,26,37,5,16,27,38,6,17,28,39,7,18,29,8,19,30,9,20,31,10,21,32,0,11,22,33`]|[`0,7,14,21,28,35,5,12,19,26,33,3,10,17,24,31,38,1,8,15,22,29,36,6,13,20,27,34,4,11,18,25,32,39,2,9,16,23,30,37`]|[`0,3,5,6,9,10,12,15,18,20,21,24,25,27,30,33,35,36,39,1,11,16,26,31,2,7,17,22,32,37,8,13,23,28,38,4,14,19,29,34`]|[`19,29,4,14,34,8,28,38,13,23,22,32,7,17,37,2,11,31,16,26,1,33,0,21,10,20,9,30,18,39,6,27,5,15,36,25,3,35,24,12`]|[`0,11,22,33,10,21,32,9,20,31,8,19,30,7,18,29,6,17,28,39,5,16,27,38,4,15,26,37,3,14,25,36,2,13,24,35,1,12,23,34`]|[`0,33,22,11,21,10,32,31,20,9,19,8,30,7,29,18,28,17,6,39,5,38,27,16,26,15,4,37,14,3,36,25,35,24,13,2,12,1,34,23`]|[`0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31,32,33,34,35,36,37,38,39`]|[[-1e+300,-3,-0.5,0,1.5,2,5,7,7,9007199254740990,9007199254740991,1e+300]]|[[1e+300,9007199254740991,9007199254740990,7,7,5,2,1.5,0,-0.5,-3,-1e+300]]|[[5,1.5,-3,1e+300,-1e+300,0,7,7,2,-0.5,9007199254740991,9007199254740990]]|[[1,2,3,1]]|[[-1,0,`-0`,0,`-0`,1]]|[[1,0,`-0`,0,`-0`,-1]]|[`4,0,1,2,3,5`]|[`5,0,1,2,3,4`]|[`5,3,2,1,0,4`]|[[3,null,1,2]]|[[`-Infinity`,`1`,`3`,`Infinity`]]|[[8,`9`,`10`]]|[[1,2,3,null,null]]|[`TypeError`]|[[`1`,`2`,`3`]]|[[[1,`a`],[2,`b`],[3,`c`]]]|[[[`c`,3],[`b`,2],[`a`,1]]]|[[[`q`,3],[`s`,2],[`r`,1]]]|[[``,`a`,`bb`,`dd`,`ccc`]]|[[[],[3],[1,2]]]|[[[1,2],[3],[]]]|[true,[1,2,3]]|[2,1]|[`TypeError`]|[`TypeError`]|[[{`v`:9},{`v`:`10`}]]|[[{`v`:-1},{`v`:null},{`v`:true}]]|[[{`v`:1},{`v`:2},{`v`:3}]]|[[{`v`:3},{`v`:2},{`v`:1}]]|[[{`v`:1,`k`:9},{`v`:3},{`v`:2}]]|[[2,1]]|[[2,1]]|[[1,2,3]]|[[1,2,3]]|[[1,2,3]]|[`TypeError`]|[[2,1]]|[[2,1]]|[[3,2,1,`-0`,0]]|[[1,2,3]]|[[{`v`:1},{`v`:2}]]|[[3,5]]|[[1,2]]|[[[0],{`0`:1},{`0`:2}]]|[{`0`:1,`1`:2,`2`:3,`length`:3}]'"
}
