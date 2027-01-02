//// Destructuring, spread and for-of when a program changes what iterating a built-in
//// goes through.

import arc/engine.{Returned}

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const made =
  "
  const iteratorOf = o => Object.getPrototypeOf(o[Symbol.iterator]());
  const m = new Map([['a', 1], ['b', 2]]);
  const log = [];
  function firsts(a) { const [x, y] = a; return x + '' + y; }
  function pairs(it) { let s = ''; for (const [k, v] of it) s += k + v; return s; }
  function spread(a) { return [...a].join(''); }
  // each as it is now, often enough to be remembered
  function all() {
    let s;
    for (let i = 0; i < 12; i++) {
      s = [firsts([1, 2, 3]), pairs(m), pairs(m.entries()), pairs([7, 8].entries()),
           spread([1, 2]), spread(new Set([3, 4]).keys()), spread('hi')].join();
    }
    return s;
  }
  function counted(object, key) {
    const was = object[key];
    let calls = 0;
    object[key] = function () { calls++; return was.call(this); };
    const s = all();
    object[key] = was;
    return s + ' ' + calls + ' ' + all();
  }
  all();
"

pub fn replaced_methods_are_called_test() {
  assert result(made <> "counted(iteratorOf([]), 'next')")
    == "'12,a1b2,a1b2,79,12,34,hi 276 12,a1b2,a1b2,79,12,34,hi'"
  assert result(made <> "counted(iteratorOf(m), 'next')")
    == "'12,a1b2,a1b2,79,12,34,hi 72 12,a1b2,a1b2,79,12,34,hi'"
  assert result(made <> "counted(Array.prototype, Symbol.iterator)")
    == "'12,a1b2,a1b2,79,12,34,hi 108 12,a1b2,a1b2,79,12,34,hi'"
  assert result(made <> "counted(Map.prototype, 'entries')")
    == "'12,a1b2,a1b2,79,12,34,hi 12 12,a1b2,a1b2,79,12,34,hi'"
  assert result(made <> "counted(Array.prototype, 'entries')")
    == "'12,a1b2,a1b2,79,12,34,hi 12 12,a1b2,a1b2,79,12,34,hi'"
  assert result(made <> "counted(Set.prototype, 'keys')")
    == "'12,a1b2,a1b2,79,12,34,hi 12 12,a1b2,a1b2,79,12,34,hi'"
  assert result(
      made <> "counted(Object.getPrototypeOf(iteratorOf([])), Symbol.iterator)",
    )
    == "'12,a1b2,a1b2,79,12,34,hi 36 12,a1b2,a1b2,79,12,34,hi'"
}

pub fn a_return_method_added_later_is_called_test() {
  assert result(made <> "(() => {
    for (const o of [iteratorOf([]), Object.getPrototypeOf(iteratorOf([])), Object.prototype]) {
      let calls = 0;
      o.return = () => { calls++; return {}; };
      log.push(all() + ' ' + calls);
      delete o.return;
      log.push(all() + ' ' + calls);
    }
    return log.join(' / ');
  })()") == "'12,a1b2,a1b2,79,12,34,hi 84 / 12,a1b2,a1b2,79,12,34,hi 84 / 12,a1b2,a1b2,79,12,34,hi 84 / 12,a1b2,a1b2,79,12,34,hi 84 / 12,a1b2,a1b2,79,12,34,hi 84 / 12,a1b2,a1b2,79,12,34,hi 84'"
}

pub fn another_prototype_for_an_iterator_test() {
  assert result(made <> "(() => {
    const proto = iteratorOf([]), above = Object.getPrototypeOf(proto);
    Object.setPrototypeOf(proto, { __proto__: above, return() { log.push('return'); return {}; } });
    log.push(firsts([1, 2, 3]), pairs(m));
    Object.setPrototypeOf(proto, above);
    log.push(firsts([1, 2, 3]), pairs(m));
    return log.join();
  })()") == "'return,return,return,12,a1b2,12,a1b2'"
}

pub fn pairs_of_entries_test() {
  assert result(made <> "(() => {
    for (const [k, v, more] of m) log.push(k, v, more);
    for (const [k] of m) log.push(k);
    for (const [] of m) log.push('none');
    for (const [k, ...rest] of m.entries()) log.push(k, rest.length);
    for (const pair of [5].entries()) log.push(Array.isArray(pair), pair.length, pair);
    for (const [k, v = 'missing'] of [, 6].entries()) log.push(k, v);
    for (const [v, same] of new Set(['s']).entries()) log.push(v, same);
    return log.join();
  })()") == "'a,1,,b,2,,a,b,none,none,a,1,b,1,true,2,0,5,0,missing,1,6,s,s'"
  assert result(made <> "(() => {
    Array.prototype[Symbol.iterator] = function* () { yield this.length; yield 'mine'; };
    for (const [k, v, more] of m) log.push(k, v, more);
    return log.join();
  })()") == "'2,mine,,2,mine,'"
}

pub fn a_restored_engine_iterates_test() {
  let assert Ok(#(_, eng)) =
    engine.eval(
      engine.new(),
      "function f(a) { const [x] = a; let s = x; for (const [k, v] of a.entries()) s += k + v; return s; }
  function g() { let s = ''; for (let i = 0; i < 30; i++) s = f([1, 2]); return s; }
  g()",
    )
  let assert Ok(image) = engine.serialize(eng)
  let assert Ok(eng) = engine.deserialize(image)
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(
      eng,
      "const before = g();
  Object.getPrototypeOf([].keys()).return = () => { n++; return {}; };
  var n = 0;
  before + ' ' + g() + ' ' + n",
    )
  assert engine.inspect(eng, value) == "'5 5 90'"
}

pub fn spread_of_short_and_long_texts_test() {
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(
      engine.new(),
      "const out = [];
  for (const s of ['', 'a', 'héé', '😀b', 'x'.repeat(40), 'ab'.repeat(32768), 'ab'.repeat(32769), 'é😀'.repeat(20000) + 'z']) {
    const a = [...s], b = [...s, 1, ...s], c = ['q', ...s], same = a.join('') === s;
    a.push('end'); a[0] = 'first';
    out.push(same, a.length, b.length, c.length, [...s].length);
  }
  String.prototype[Symbol.iterator] = function* () { yield 1; yield 2; };
  out.push([...'ab'.repeat(40000)].join('-')); out.join()",
    )
  assert engine.inspect(eng, value)
    == "'true,1,1,1,0,true,2,3,2,1,true,4,7,4,3,true,3,5,3,2,true,41,81,41,40,true,65537,131073,65537,65536,true,65539,131077,65539,65538,true,40002,80003,40002,40001,1-2'"
}
