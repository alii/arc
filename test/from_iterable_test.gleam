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
