//// Maps and sets that change while something goes through or copies them, and the set
//// methods when a program changes what those go through.

import arc/engine.{Returned}

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const made =
  "
  const show = c => [...c].map(x => Array.isArray(x) ? x.join(':') : Object.is(x, -0) ? '-0' : String(x)).join();
"

pub fn changes_on_the_way_through_test() {
  assert result(made <> "
  const s = new Set([1, 2, 3, 4]), seen = [];
  for (const x of s) {
    seen.push(x);
    if (x === 1) s.delete(2);
    if (x === 3) { s.add(9); s.delete(1); s.add(1); }
  }
  const m = new Map([['a', 1], ['b', 2], ['c', 3]]), pairs = [];
  for (const [k, v] of m) {
    pairs.push(k + v);
    if (k === 'a') { m.set('b', 7); m.delete('c'); m.set('d', 4); }
    if (k === 'd') { m.clear(); m.set('e', 5); }
  }
  const values = [];
  for (const v of m.values()) { values.push(v); if (v < 8) m.set('k' + v, v + 1); }
  [seen, pairs, values].join(' ')") == "'1,3,4,9,1 a1,b7,d4,e5 5,6,7,8'"
}

pub fn for_each_sees_what_it_adds_test() {
  assert result(made <> "
  const s = new Set([1, 2]), m = new Map([['x', 1]]), log = [];
  s.forEach(function (v, k, c) { log.push(v, k === v, c === s, this.t); if (v < 4) s.add(v + 2); s.delete(v); }, { t: 5 });
  m.forEach((v, k, c) => { log.push(k + v, c === m); if (v < 3) m.set('x' + v, v + 1); });
  try { s.add(1).forEach(() => { throw 'stop'; }); } catch (e) { log.push(e); }
  log.join() + ' ' + show(s) + ' ' + show(m)") == "'1,true,true,5,2,true,true,5,3,true,true,5,4,true,true,5,5,true,true,5,x1,true,x12,true,x23,true,stop 1 x:1,x1:2,x2:3'"
}

pub fn copies_change_on_their_own_test() {
  assert result(made <> "
  const s = new Set([1, 2, 3]), t = new Set(s), m = new Map([[1, 'a'], [2, 'b']]), n = new Map(m);
  s.delete(1); t.add(4); s.add(1); m.set(1, 'z'); n.delete(2); n.set(3, 'c');
  const u = new Set(t); t.clear();
  const big = new Set(Array.from({ length: 500 }, (_, i) => i)), copy = new Set(big);
  for (let i = 0; i < 490; i++) copy.delete(i);
  big.add('end');
  [show(s), show(t), show(u), show(m), show(n), show(copy), big.size, [...big].pop()].join(' ')") == "'2,3,1  1,2,3,4 1:z,2:b 1:a,3:c 490,491,492,493,494,495,496,497,498,499 501 end'"
}

pub fn keys_of_all_kinds_test() {
  assert result(made <> "
  const o = {}, keys = [0, -0, NaN, NaN, '1', 1, 1n, 'h\\u00e9', 'h\\u00e9', null, undefined, true, 1.5, o, {}];
  const s = new Set(keys), m = new Map(keys.map((k, i) => [k, i]));
  const t = new Set([-0, NaN, 1n, 'h\\u00e9', o]);
  [s.size, m.size, show(s), show(m.values()), show(t), show(s.intersection(t)), show(t.intersection(s)),
   show(t.difference(s)), s.isSupersetOf(t), m.get(-0), m.get(NaN)].join(' ')") == "'12 12 0,NaN,1,1,1,hé,null,undefined,true,1.5,[object Object],[object Object] 1,3,4,5,6,8,9,10,11,12,13,14 0,NaN,1,hé,[object Object] 0,NaN,1,hé,[object Object] 0,NaN,1,hé,[object Object]  true 1 3'"
}

pub fn combining_sets_test() {
  assert result(made <> "
  const a = new Set([1, 2, 3, 4, 5]), b = new Set([7, 5, 3, 1]), c = new Set([1, 3]);
  [show(a.union(b)), show(a.intersection(b)), show(b.intersection(a)), show(a.intersection(c)),
   show(c.intersection(a)), show(a.difference(b)), show(a.difference(c)), show(a.symmetricDifference(b)),
   show(c.symmetricDifference(a)), c.isSubsetOf(a), a.isSubsetOf(c), a.isSupersetOf(c), c.isSupersetOf(a),
   a.isDisjointFrom(new Set([8, 9])), a.isDisjointFrom(b), show(a), show(b), show(c),
   show(a.union(new Map([[6, 'x']]))), show(a.intersection(new Map([[2, 'x'], [1, 'y']])))].join(' ')") == "'1,2,3,4,5,7 5,3,1 5,3,1 1,3 1,3 2,4 2,4,5 2,4,7 2,4,5 true false true false true false 1,2,3,4,5 7,5,3,1 1,3 1,2,3,4,5,6 2,1'"
}

pub fn combining_with_something_of_its_own_test() {
  assert result(made <> "
  const log = [], a = new Set([1, 2, 3]);
  class Loud extends Set {
    has(x) { log.push('has' + x); return super.has(x); }
    keys() { log.push('keys'); return super.keys(); }
    get size() { log.push('size'); return super.size; }
  }
  const loud = new Loud([2, 3, 4, 5]);
  const out = [show(a.union(loud)), show(a.intersection(loud)), show(a.difference(loud)), a.isSubsetOf(loud),
    show(a.symmetricDifference(loud)), loud.union(a) instanceof Loud];
  const own = new Set([1]);
  own.has = () => { log.push('own'); return true; };
  out.push(show(a.intersection(new Set([1]))), String(a.isSubsetOf(own)), show(new Set([9]).intersection(own)));
  Object.defineProperty(own, 'size', { value: NaN });
  try { a.union(own); } catch (e) { out.push(e.name); }
  out.join(' ') + ' ' + log.join()") == "'1,2,3,4,5 2,3 1 false 1,4,5 false 1 false 9 TypeError size,keys,size,has1,has2,has3,size,has1,has2,has3,size,has1,size,keys,own'"
}

pub fn combining_after_a_method_was_replaced_test() {
  assert result(made <> "
  const a = new Set([1, 2, 3]), b = new Set([2, 3, 4, 5]), log = [], out = [];
  const all = () => [show(a.union(b)), show(a.intersection(b)), show(a.difference(b)), a.isSubsetOf(b),
    a.isSupersetOf(b), a.isDisjointFrom(b), show(new Set(b))].join(' ');
  out.push(all());
  const has = Set.prototype.has, keys = Set.prototype.keys;
  Set.prototype.has = function (x) { log.push('h'); return has.call(this, x); };
  out.push(all());
  Set.prototype.has = has;
  Set.prototype.keys = function () { log.push('k'); return keys.call(this); };
  out.push(all());
  Set.prototype.keys = keys;
  const proto = Object.getPrototypeOf(new Set().keys()), next = proto.next;
  proto.next = function () { log.push('n'); return next.call(this); };
  out.push(all());
  proto.next = next;
  const size = Object.getOwnPropertyDescriptor(Set.prototype, 'size');
  Object.defineProperty(Set.prototype, 'size', { configurable: true, get() { log.push('s'); return size.get.call(this); } });
  out.push(all());
  Object.defineProperty(Set.prototype, 'size', size);
  out.push(all());
  new Set(out).size + ' ' + out[0] + ' ' + log.join('')") == "'1 1,2,3,4,5 2,3 1 false false false 2,3,4,5 hhhhhhhhhknnnnnnnnnnnnnnnnnnnnnnnnnnssssss'"
}

pub fn a_replaced_add_or_set_is_called_test() {
  assert result(made <> "
  const log = [], add = Set.prototype.add, set = Map.prototype.set, out = [];
  Set.prototype.add = function (x) { log.push('a' + x); return add.call(this, x); };
  Map.prototype.set = function (k, v) { log.push('s' + k); return set.call(this, k, v); };
  const s = new Set([1, 2]), m = new Map([[3, 4]]);
  out.push(show(new Set(s)), show(new Map(m)));
  Set.prototype.add = add; Map.prototype.set = set;
  class Odd extends Set { add(x) { return super.add(x * 2); } }
  out.push(show(new Odd(s)), show(new Set(s)), show(new Map(m)));
  out.join(' ') + ' ' + log.join()") == "'1,2 3:4 2,4 1,2 3:4 a1,a2,s3,a1,a2,s3'"
}

pub fn a_restored_engine_goes_on_test() {
  let assert Ok(#(Returned(_), eng)) =
    engine.eval(
      engine.new(),
      "var s = new Set([1, 2, 3]), t = new Set(s), m = new Map([[1, 2]]), it = s.values(), n = 0;
       it.next(); s.delete(2); for (const x of s) n += x; s.union(t)",
    )
  let assert Ok(image) = engine.serialize(eng)
  let assert Ok(eng) = engine.deserialize(image)
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(
      eng,
      "s.add(4); for (const [k, v] of new Map(m)) n += k * v;
       [n, it.next().value, [...s.union(t)], [...t.difference(s)]].join()",
    )
  assert engine.inspect(eng, value) == "'6,3,1,3,4,2,2'"
}

pub fn maps_and_sets_of_every_small_size_test() {
  assert result(
      "
  const wrong = [], same = (a, b, what) => { if (String(a) !== String(b)) wrong.push(what + ' ' + a + ' is not ' + b); };
  for (let n = 0; n <= 10; n++) {
    for (let gone = -1; gone < n; gone++) {
      const all = Array.from({ length: n }, (_, i) => ['k' + i, i]), left = all.filter((_, i) => i !== gone);
      const m = new Map(all), s = new Set(), at = n + ':' + gone;
      for (const [k] of all) s.add(k);
      m.delete('k' + gone); s.delete('k' + gone);
      const pairs = [], keys = [], values = [], each = [], names = [];
      for (const [k, v] of m) pairs.push([k, v]);
      for (const k of m.keys()) keys.push(k);
      for (const v of m.values()) values.push(v);
      for (const k of s) names.push(k);
      m.forEach((v, k) => each.push([k, v]));
      same(pairs, left, 'for of ' + at); same(each, left, 'forEach ' + at); same([...m], left, 'spread ' + at);
      same(keys, left.map(e => e[0]), 'keys ' + at); same(names, keys, 'set ' + at); same(values, left.map(e => e[1]), 'values ' + at);
      same([m.size, s.size], [left.length, left.length], 'size ' + at);
      for (let i = 0; i < n; i++) same([m.get('k' + i), m.has('k' + i), s.has('k' + i)], i === gone ? [undefined, false, false] : [i, true, true], 'get ' + i + ' ' + at);
      m.set('k' + gone, 'again'); s.add('k' + gone).add('k0');
      same([...m.keys()], [...left.map(e => e[0]), 'k' + gone], 'put back ' + at);
      same([...s], [...new Set([...left.map(e => e[0]), 'k' + gone, 'k0'])], 'added ' + at);
    }
  }
  wrong.join('; ')",
    )
    == "''"
}

pub fn a_small_map_used_as_a_queue_test() {
  assert result(
      "
  const m = new Map([[0, 0], [1, 1], [2, 2]]), seen = []; let n = 3;
  for (const [k, v] of m) {
    seen.push(k);
    m.delete(k);
    if (n < 30) { m.set(n, n); n++; }
    if (k === 20) { m.delete(21); m.delete(22); m.set(21, 'late'); }
  }
  seen.join() + ' ' + m.size",
    )
    == "'0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,23,21,24,25,26,27,28,29 0'"
}

/// all of them and what an iterator has left, after entries went
pub fn listing_keys_and_values_test() {
  assert result(
      "
const wrong = [], K = i => i % 5 === 0 ? 'k' + i : i % 5 === 1 ? i : i % 5 === 2 ? i + 0.5 : i % 5 === 3 ? -i : { i };
const same = (a, b) => a.length === b.length && a.every((x, i) => Object.is(x, b[i]));
for (const size of [0, 1, 2, 3, 7, 8, 9, 16, 17, 40, 64, 65, 300])
  for (const gone of ['none', 'first', 'last', 'some', 'most', 'all'])
    for (const again of [false, true]) {
      const m = new Map(), s = new Set(), keys = [], values = [];
      const put = (k, v) => { m.set(k, v); s.add(k); keys.push(k); values.push(v); };
      for (let i = 0; i < size; i++) put(K(i), [i]);
      const out = { none: () => false, first: i => i === 0, last: i => i === size - 1, some: i => i % 3 === 1, most: i => i % 8 !== 3, all: () => true }[gone];
      for (let i = size - 1; i >= 0; i--) if (out(i)) { m.delete(keys[i]); s.delete(keys[i]); keys.splice(i, 1); values.splice(i, 1); }
      if (again) { put(NaN, 'nan'); put(undefined, null); }
      const at = name => wrong.push([name, size, gone, again].join(' '));
      if (!same([...s], keys)) at('set'); if (!same([...m.keys()], keys)) at('keys'); if (!same([...m.values()], values)) at('values');
      if (!same([...s.values(), 'end'], [...keys, 'end'])) at('followed'); if (!same(Array.from(s), keys)) at('from'); if (!same(Array.from(m.values()), values)) at('from values');
      if (!same([...s.entries()].flat(), keys.flatMap(k => [k, k]))) at('pairs'); if (!same([...m].map(e => e[1]), values)) at('entries');
      if (!same([...new Set(s)], keys)) at('copy'); if (!same([...new Map(m).values()], values)) at('copied map'); if (!same([...new Set(keys)], keys)) at('of list');
      for (const begun of [1, 2, 9]) {
        const k = m.keys(), v = m.values(), e = s.entries(); for (let i = 0; i < begun; i++) { k.next(); v.next(); e.next(); }
        if (!same([...k], keys.slice(begun))) at('keys from ' + begun); if (!same([...v], values.slice(begun))) at('values from ' + begun);
        if (!same([...e].map(x => x[0]), keys.slice(begun))) at('pairs from ' + begun); const [...r] = k; if (r.length) at('over');
      }
    }
wrong.join()
",
    )
    == "''"
}
