//// Making collections, arrays and objects from something iterable.

import arc/engine.{Returned}

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

pub fn collections_from_collections_test() {
  assert result(
      "const m = new Map([['a', 1], ['b', 2], ['a', 3], [-0, 4]]);
  m.delete('b');
  const s = new Set([3, 1, 3, -0, 0]);
  [[...new Map(m)], [...new Map(m.entries())], [...new Set(m.keys())], [...new Set(s)],
   Array.from(s), Object.entries(Object.fromEntries(m)), [...new Map(s.entries())],
   Object.is([...s][2], 0)].join(' / ')",
    )
    == "'a,3,0,4 / a,3,0,4 / a,0 / 3,1,0 / 3,1,0 / 0,4,a,3 / 3,3,1,1,0,0 / true'"
}

pub fn an_iterator_is_used_up_test() {
  assert result(
      "const m = new Map([['a', 1], ['b', 2], ['c', 3]]), it = m.values();
  it.next();
  const rest = [...it];
  m.set('d', 4);
  rest + ' ' + [...it].length + ' ' + it.next().done",
    )
    == "'2,3 0 true'"
}

pub fn entries_that_are_not_plain_arrays_test() {
  assert result(
      "const log = [];
  const e = { get 0() { log.push('0'); return 'k'; }, get 1() { log.push('1'); return 'v'; } };
  const m = new Map([['a', 1], e, ['b']]);
  const o = Object.fromEntries([[{ toString: () => { log.push('key'); return 'x'; } }, 1], ['y', 2]]);
  [...m].join() + ' ' + Object.entries(o) + ' ' + log",
    )
    == "'a,1,k,v,b, x,1,y,2 0,1,key'"
  assert result(
      "const left = [];
  for (const f of [() => new Map([[1, 2], 3]), () => new Set(5), () => Object.fromEntries([1])]) {
    try { f(); } catch (e) { left.push(e.constructor === TypeError); }
  }
  left.join()",
    )
    == "'true,true,true'"
}

pub fn replaced_adders_are_called_test() {
  assert result(
      "const log = [], set = Map.prototype.set, add = Set.prototype.add;
  Map.prototype.set = function (k, v) { log.push(k); return set.call(this, k, v); };
  Set.prototype.add = function (v) { log.push(v); return add.call(this, v); };
  new Map([['a', 1]]);
  new Set(['b', 'c']);
  Map.prototype.set = set;
  Set.prototype.add = add;
  class Counted extends Map { set(k, v) { log.push('own ' + k); return super.set(k, v); } }
  log.join() + ' ' + new Counted([['d', 1]]).size + new Map([['e', 1]]).size + ' ' + log.join()",
    )
    == "'a,b,c 11 a,b,c,own d'"
}

const logging =
  "
  let log = [];
  const logged = f => {
    log = [];
    let end;
    try { end = JSON.stringify(f()) } catch (e) { end = e.constructor === Error ? e.message : e.name }
    return log.concat(end).join(' ');
  };
  const counting = (...results) => ({
    [Symbol.iterator]: () => ({
      next() { log.push('next'); return results.shift() },
      return() { log.push('return'); return {} },
    }),
  });
  const read = (value, done) => ({
    get done() { log.push('done'); return done },
    get value() { log.push('value'); return value },
  });
"

pub fn what_is_asked_of_an_iterator_test() {
  assert result(logging <> "['',
 logged(() => [...counting({ value: 1, done: false }, { value: 2 }, { done: 1, value: 3 })]),
 logged(() => Array.from(counting(read(1, false), read(2, 0), read(3, true)))),
 logged(() => [...counting({ done: false }, Object.create({ value: 4, done: false }), { done: true })]),
 logged(() => [...counting({ value: 1 }, 5)]),
 logged(() => Array.from(counting({ value: 1 }, { value: 2 }), (x, i) => { if (i) throw Error('mapped'); return x })),
 logged(() => [...new Set(counting({ value: 1 }, { value: 1 }, { done: true }))]),
 logged(() => [...new Map(counting({ value: [1, 2] }, { value: 3 }))]),
 logged(() => { const [a, ...rest] = counting({ value: 1 }, { value: 2 }, { value: 3 }, { done: true }); return rest }),
 logged(() => { function* g() { try { yield 1; yield 2; throw Error('thrown') } finally { log.push('finally') } } return [...g()] }),
 logged(() => { const g = (function* () { yield 1; yield [...g] })(); return Array.from(g) }),
 logged(() => { const a = [1, 2, 3]; return Array.from(a, (x, i) => { if (i === 0) a.push(9); if (i === 2) a.pop(); return x }) }),
 logged(() => { const m = new Map([[1, 1], [2, 2], [3, 3]]), seen = []; m.forEach((v, k) => { seen.push(k); if (k === 1) { m.delete(2); m.set(4, 4) } }); return seen }),
 logged(() => { const a = [1, , 3]; a.__proto__ = { __proto__: Array.prototype, 1: 'up' }; const [x, ...rest] = a; return rest }),
].join(' | ')") == "'"
    <> " | next next next [1,2]"
    <> " | next done value next done value next done [1,2]"
    <> " | next next next [null,4]"
    <> " | next next TypeError"
    <> " | next next return mapped"
    <> " | next next next [1]"
    <> " | next next return TypeError"
    <> " | next next next next [2,3]"
    <> " | finally thrown"
    <> " | TypeError"
    <> " | [1,2,3]"
    <> " | [1,3,4]"
    <> " | [\"up\",3]"
    <> "'"
}
