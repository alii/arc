//// groupBy, weak collections made from a list and JSON.parse with a reviver, where keys
//// turn out to be the same or what is gone through changes on the way

import arc/engine.{Returned}

fn run(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

pub fn keys_that_are_the_same_property_test() {
  assert run(
      "
      const keys = ['b', 1, '1', -0, '0', 'b', null, 'null', 1.5, '1.5'];
      const g = Object.groupBy(keys.keys(), (i) => keys[i]);
      Object.getPrototypeOf(g) + ' ' + JSON.stringify(g)
      ",
    )
    == "'null {\"0\":[3,4],\"1\":[1,2],\"b\":[0,5],\"null\":[6,7],\"1.5\":[8,9]}'"
}

pub fn keys_that_a_map_tells_apart_test() {
  assert run(
      "
      const o = {}, keys = ['1', 1, -0, NaN, o, 0, 1.0, 0 / 0, 'long enough to be kept', o, 'long enough ' + 'to be kept'];
      const g = Map.groupBy(keys.keys(), (i) => keys[i]);
      [...g].map(([k, v]) => typeof k + ':' + v.join('+')).join(' ') + Object.is([...g.keys()][2], 0)
      ",
    )
    == "'string:0 number:1+6 number:2+5 number:3+7 object:4+9 string:8+10true'"
}

pub fn names_with_the_same_number_test() {
  assert run(
      "
      const g = Object.groupBy(['ksjeg0Fdv', 'blgsn3988', 'ksjeg0Fdv'], (x) => x);
      g.more = 1;
      JSON.stringify(g) + ('toString' in g) + delete g.blgsn3988 + Object.keys(g)
      ",
    )
    == "'{\"ksjeg0Fdv\":[\"ksjeg0Fdv\",\"ksjeg0Fdv\"],\"blgsn3988\":[\"blgsn3988\"],\"more\":1}falsetrueksjeg0Fdv,more'"
}

pub fn symbols_and_objects_as_groups_test() {
  assert run(
      "
      const s = Symbol('s'), o = { toString: () => 'text' };
      const g = Object.groupBy([1, 2, 3, 4], (x) => x % 2 ? s : x > 2 ? o : 'text');
      String(Reflect.ownKeys(g).map(String)) + g[s] + ' ' + g.text
      ",
    )
    == "'text,Symbol(s)1,3 2,4'"
}

pub fn weak_collections_from_a_list_test() {
  assert run(
      "
      const a = {}, b = [], log = [];
      const m = new WeakMap([[a, 1], [b, 2], [a, 3]]), s = new WeakSet(new Set([a, a]));
      log.push(m.get(a), m.get(b), s.has(a), s.has(b));
      for (const bad of [[[a, 1], [5, 2]], [[a, 1], 'ab'], 7])
        try { new WeakMap(bad); } catch (e) { log.push(e.name); }
      try { new WeakSet([a, 'text']); } catch (e) { log.push(e.name); }
      const set = WeakMap.prototype.set;
      WeakMap.prototype.set = function (k, v) { log.push('set ' + v); return set.call(this, k, v); };
      new WeakMap([[a, 1]]);
      WeakMap.prototype.set = 5;
      try { new WeakMap([]); } catch (e) { log.push(e.name); }
      log.join()
      ",
    )
    == "'3,2,true,false,TypeError,TypeError,TypeError,TypeError,set 1,TypeError'"
}

pub fn revivers_that_change_what_is_left_test() {
  assert run(
      "
      const t = '[{\"a\":1,\"b\":{\"c\":2},\"d\":[3,4]},{\"a\":5,\"b\":6,\"d\":7}]';
      const by = (f) => { const log = []; const r = JSON.parse(t, function (k, v) { log.push(k); return f.call(this, k, v); }); return JSON.stringify(r) + log.join(''); };
      [
        by((k, v) => v),
        by((k, v) => k === 'a' ? undefined : v),
        by((k, v) => typeof v === 'number' ? v * 2 : v),
        by(function (k, v) { if (k === 'a') delete this.b; return v; }),
        by(function (k, v) { if (k === 'a') this.d = [{ e: 1 }]; return v; }),
        by(function (k, v) { if (k === 'a') this.added = 1; return v; }),
        by(function (k, v) { if (Array.isArray(this) && k === '0') this.length = 1; return v; }),
        by(function (k, v) { if (k === 'a') Object.freeze(this); return k === 'd' ? 0 : v; }),
        by((k, v) => k === 'b' ? { z: [1] } : v),
      ].join(' ')
      ",
    )
    == "'[{\"a\":1,\"b\":{\"c\":2},\"d\":[3,4]},{\"a\":5,\"b\":6,\"d\":7}]acb01d0abd1 [{\"b\":{\"c\":2},\"d\":[3,4]},{\"b\":6,\"d\":7}]acb01d0abd1 [{\"a\":2,\"b\":{\"c\":4},\"d\":[6,8]},{\"a\":10,\"b\":12,\"d\":14}]acb01d0abd1 [{\"a\":1,\"d\":[3,4]},{\"a\":5,\"d\":7}]ab01d0abd1 [{\"a\":1,\"b\":{\"c\":2},\"d\":[{\"e\":1}]},{\"a\":5,\"b\":6,\"d\":[{\"e\":1}]}]acbe0d0abe0d1 [{\"a\":1,\"b\":{\"c\":2},\"d\":[3,4],\"added\":1},{\"a\":5,\"b\":6,\"d\":7,\"added\":1}]acb01d0abd1 [{\"a\":1,\"b\":{\"c\":2},\"d\":[3]}]acb01d01 [{\"a\":1,\"b\":{\"c\":2},\"d\":[3,4]},{\"a\":5,\"b\":6,\"d\":7}]acb01d0abd1 [{\"a\":1,\"b\":{\"z\":[1]},\"d\":[3,4]},{\"a\":5,\"b\":{\"z\":[1]},\"d\":7}]acb01d0abd1'"
}

pub fn revivers_of_deep_text_test() {
  assert run(
      "
      const deep = (n) => '['.repeat(n) + ']'.repeat(n);
      const log = [JSON.stringify(JSON.parse(deep(500), (k, v) => v)).length];
      try { JSON.parse('[1,2]', function (k, v) { return this[1] === 2 ? (this[1] = [[1, 2]], v) : v; }); log.push('ended'); } catch (e) { log.push(e.name); }
      try { JSON.parse('[1,2]', function (k, v) { if (k === '0') this[1] = [1, 2]; return v; }); log.push('ended'); } catch (e) { log.push(e.name); }
      log.join()
      ",
    )
    == "'1000,RangeError,RangeError'"
}
