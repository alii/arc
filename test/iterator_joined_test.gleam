//// What flatMap goes into, Iterator.zip, Iterator.concat, chunks and windows, all at once
//// and one step at a time.

import arc/engine.{Returned}

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const made =
  "
  const log = [];
  const show = v => Array.isArray(v) ? '[' + v.map(show).join() + ']' : v && typeof v === 'object' ? 'done' in v ? '{' + show(v.value) + (v.done ? ' end}' : '}') : v.name || JSON.stringify(v) : String(v);
  const attempt = f => { try { return show(f()); } catch (e) { return show(e); } };
  function own(n, odd) {
    let i = 0;
    return { __proto__: Iterator.prototype,
      next() { log.push('n' + n); if (odd === 'next' && i === 2) throw 'broken'; return { get value() { log.push('v'); return i++; }, done: i >= n }; },
      return() { log.push('r' + n); if (odd === 'return') throw 'return broken'; return {}; } };
  }
  const uses = [it => it.toArray(), it => [...it], it => { const a = []; for (const v of it) a.push(v); return a; },
    it => { const a = []; let s; while (!(s = it.next()).done) a.push(s.value); return a; }, it => [it.next().value, ...it],
    it => it.reduce((a, v) => (a.push(v), a), [])];
  // what the first use gives, and how many ways the others differ from it
  const same = make => { const all = uses.map(u => attempt(() => u(make()))); return all[0] + new Set(all).size; };
"

pub fn what_flat_map_goes_into_test() {
  assert result(made <> "
  const inner = [v => [v, v], v => [], v => new Set([v]), v => new Map([[v, 1]]), v => [v, v].values(), v => own(2), v => [, v], v => new Uint8Array([v, 1]),
    v => (function* () { yield v; yield v + 1; })(), v => [v].values().map(x => x + 1), v => Object('ab'), v => 5, v => 'ab'];
  inner.map(f => same(() => [1, 2].values().flatMap(f))).join(' ')") == "'[1,1,2,2]1 []2 [1,2]1 [[1,1],[2,1]]1 [1,1,2,2]1 [0,1,0,1]1 [undefined,1,undefined,2]1 [1,1,2,1]1 [1,2,2,3]1 [2,3]1 [a,b,a,b]1 TypeError1 TypeError1'"
}

pub fn flat_map_left_half_way_test() {
  assert result(made <> "
  const out = [];
  for (const inner of [() => [1, 2, 3], () => own(3), () => own(3, 'return')]) {
    const it = own(4).flatMap(inner);
    out.push(it.next(), it.next(), attempt(() => it.return()), it.next());
  }
  const proto = Object.getPrototypeOf([].values());
  proto.return = function () { log.push('made later'); return {}; };
  const it = own(4).flatMap(() => [1, 2, 3]);
  out.push(it.next(), it.return());
  delete proto.return;
  const array = [1, 2, 3], grows = [0].values().flatMap(() => array);
  out.push(grows.next()); array.push(4); array[1] = 'new'; out.push(grows.toArray());
  show(out) + ' ' + log.join('')") == "'[{1},{2},{undefined end},{undefined end},{0},{1},{undefined end},{undefined end},{0},{1},return broken,{undefined end},{1},{undefined end},{1},[new,3,4]] n4vr4n4vn3vn3vr3r4n4vn3vn3vr3r4n4vmade laterr4'"
}

pub fn a_callback_of_flat_map_that_looks_test() {
  assert result(made <> "
  const out = [];
  for (const use of uses.slice(0, 4)) {
    let it;
    const source = [1, 2, 3, 4].values();
    it = source.flatMap((v, i) => { if (v === 2) log.push(attempt(() => it.next()), attempt(() => it.return()), show(source.next())); return [v, i]; });
    out.push(use(it));
    it = own(3, 'next').flatMap(v => [v]); out.push(attempt(() => use(it)), it.next());
    it = own(3).flatMap(v => { if (v === 1) throw 'mine'; return [v]; }); out.push(attempt(() => use(it)), it.next());
  }
  show(out) + ' ' + log.join(' ')") == "'[[1,0,2,1,4,2],broken,{undefined end},mine,{undefined end},[1,0,2,1,4,2],broken,{undefined end},mine,{undefined end},[1,0,2,1,4,2],broken,{undefined end},mine,{undefined end},[1,0,2,1,4,2],broken,{undefined end},mine,{undefined end}] TypeError TypeError {3} n3 v n3 v n3 n3 v n3 v r3 TypeError TypeError {3} n3 v n3 v n3 n3 v n3 v r3 TypeError TypeError {3} n3 v n3 v n3 n3 v n3 v r3 TypeError TypeError {3} n3 v n3 v n3 n3 v n3 v r3'"
}

pub fn zips_test() {
  assert result(made <> "
  const makes = [() => Iterator.zip([[1, 2, 3], new Set([4, 5])]), () => Iterator.zip([[1], own(3), 'ab'.split('')], { mode: 'longest', padding: [7] }),
    () => Iterator.zip([own(2), [1, 2], [3]], { mode: 'strict' }), () => Iterator.zip([[1, 2], [3, 4]], { mode: 'strict' }), () => Iterator.zip([]),
    () => Iterator.zipKeyed({ a: [1, 2], b: own(5) }), () => Iterator.zipKeyed({ a: [], b: [1, , 3] }, { mode: 'longest', padding: { a: 'none' } }),
    () => Iterator.zip([[1, 2, 3], own(5, 'next')]), () => Iterator.zip([[1, 2], own(5, 'return')]), () => Iterator.zip([[1, 2, 3, 4].values().map(v => { if (v === 3) throw 'mine'; return v; }), own(5)])];
  makes.map(same).join(' ') + ' ' + log.join('')") == "'[[1,4],[2,5]]1 [[1,0,a],[7,1,b],[7,2,undefined]]1 TypeError1 [[1,3],[2,4]]1 []2 [{\"a\":1,\"b\":0},{\"a\":2,\"b\":1}]1 [{\"a\":\"none\",\"b\":1},{\"a\":\"none\"},{\"a\":\"none\",\"b\":3}]1 broken1 return broken1 mine1 n3vn3vn3vn3n3vn3vn3vn3n3vn3vn3vn3n3vn3vn3vn3n3vn3vn3vn3n3vn3vn3vn3n2vn2vr2n2vn2vr2n2vn2vr2n2vn2vr2n2vn2vr2n2vn2vr2n5vn5vr5n5vn5vr5n5vn5vr5n5vn5vr5n5vn5vr5n5vn5vr5n5vn5vn5n5vn5vn5n5vn5vn5n5vn5vn5n5vn5vn5n5vn5vn5n5vn5vr5n5vn5vr5n5vn5vr5n5vn5vr5n5vn5vr5n5vn5vr5n5vn5vr5n5vn5vr5n5vn5vr5n5vn5vr5n5vn5vr5n5vn5vr5'"
}

pub fn joined_test() {
  assert result(made <> "
  const makes = [() => Iterator.concat([1, 2], own(2), new Map([[3, 4]]), new Set('a')), () => Iterator.concat(), () => Iterator.concat([], [], [5]),
    () => Iterator.concat([1], own(4, 'next'), [2]), () => Iterator.concat([1], { [Symbol.iterator]: () => 5 }), () => Iterator.concat([1], { [Symbol.iterator]() { throw 'mine'; } }),
    () => Iterator.concat([1, 2], [3].values().map(v => v * 2)).filter(v => v !== 2)];
  const it = Iterator.concat(own(3), own(3)), out = [it.next(), it.return(), it.next()];
  makes.map(same).join(' ') + ' ' + show(out) + ' ' + log.join('')") == "'[1,2,0,1,[3,4],a]1 []2 [5]1 broken1 TypeError1 mine1 [1,6]1 [{0},{undefined end},{undefined end}] n3vr3n2vn2vn2n2vn2vn2n2vn2vn2n2vn2vn2n2vn2vn2n2vn2vn2n4vn4vn4n4vn4vn4n4vn4vn4n4vn4vn4n4vn4vn4n4vn4vn4'"
}

pub fn chunks_and_windows_test() {
  assert result(made <> "
  const five = [() => [1, 2, 3, 4, 5].values(), () => own(5), () => [1, 2, 3, 4, 5].values().map(v => v)], out = [];
  if (!five[0]().chunks) 'none'; else {
  for (const size of [1, 2, 5, 6]) for (const make of five)
    out.push(same(() => make().chunks(size)), same(() => make().windows(size)), same(() => make().windows(size, 'allow-partial')));
  out.push(same(() => own(5, 'next').chunks(2)), same(() => [].values().windows(2, 'allow-partial')));
  out.join(' ');
  }") == "'[[1],[2],[3],[4],[5]]1 [[1],[2],[3],[4],[5]]1 [[1],[2],[3],[4],[5]]1 [[0],[1],[2],[3],[4]]1 [[0],[1],[2],[3],[4]]1 [[0],[1],[2],[3],[4]]1 [[1],[2],[3],[4],[5]]1 [[1],[2],[3],[4],[5]]1 [[1],[2],[3],[4],[5]]1 [[1,2],[3,4],[5]]1 [[1,2],[2,3],[3,4],[4,5]]1 [[1,2],[2,3],[3,4],[4,5]]1 [[0,1],[2,3],[4]]1 [[0,1],[1,2],[2,3],[3,4]]1 [[0,1],[1,2],[2,3],[3,4]]1 [[1,2],[3,4],[5]]1 [[1,2],[2,3],[3,4],[4,5]]1 [[1,2],[2,3],[3,4],[4,5]]1 [[1,2,3,4,5]]1 [[1,2,3,4,5]]1 [[1,2,3,4,5]]1 [[0,1,2,3,4]]1 [[0,1,2,3,4]]1 [[0,1,2,3,4]]1 [[1,2,3,4,5]]1 [[1,2,3,4,5]]1 [[1,2,3,4,5]]1 [[1,2,3,4,5]]1 []2 [[1,2,3,4,5]]1 [[0,1,2,3,4]]1 []2 [[0,1,2,3,4]]1 [[1,2,3,4,5]]1 []2 [[1,2,3,4,5]]1 broken1 []2'"
}

pub fn what_drop_and_take_leave_test() {
  assert result(made <> "
  const out = [], array = [1, 2, 3, 4, 5], some = array.values();
  out.push(some.take(2).toArray(), some.next(), some.take(9).toArray(), some.next());
  const source = { __proto__: Iterator.prototype, i: 0, next() { return { done: this.i >= 4, get value() { log.push('value'); return source.i; }, i: this.i++ }; } };
  out.push(source.drop(2).toArray());
  const rest = array.values(), dropped = rest.drop(3); out.push(dropped.next(), rest.next(), dropped.toArray());
  const gaps = [1, , 3, , 5]; out.push(gaps.values().drop(1).toArray(), gaps.values().take(2).toArray(), gaps.values().drop(9).toArray());
  out.push([1, 2].values().take(2).toArray(), [1, 2].values().drop(2).toArray(), [].values().take(1).toArray(), new Uint8Array([1, 2, 3]).values().drop(1).take(1).toArray());
  show(out) + ' ' + log.join()") == "'[[1,2],{3},[4,5],{undefined end},[3,4],{4},{5},[],[undefined,3,undefined,5],[1,undefined],[],[1,2],[],[],[2]] value,value'"
}
