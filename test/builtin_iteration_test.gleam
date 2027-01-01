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

pub fn typed_arrays_iterate_test() {
  assert result(
      "
  const log = [], sum = it => { let n = 0; for (const x of it) n += Number(x); return n };
  for (const T of [Int8Array, Uint8Array, Uint8ClampedArray, Int16Array, Uint16Array, Int32Array, Uint32Array,
                   Float32Array, Float64Array]) {
    const a = new T([1, -2, 300, 4.5]), [first, , ...rest] = a;
    log.push([...a].join(' '), sum(a), first, rest.length, Array.from(a.subarray(1, 3)).join(' '));
  }
  log.push(sum(new BigInt64Array([1n, -5n])), [...new BigUint64Array([7n])][0]);
  log.push([...new Float64Array([NaN, Infinity, -0, 1])].map(x => Object.is(x, -0) ? '-0' : x).join(' '));
  log.join()
  ",
    )
    == "'1 -2 44 4,47,1,2,-2 44,1 254 44 4,303,1,2,254 44,1 0 255 4,260,1,2,0 255,1 -2 300 4,303,1,2,-2 300,1 65534 300 4,65839,1,2,65534 300,1 -2 300 4,303,1,2,-2 300,1 4294967294 300 4,4294967599,1,2,4294967294 300,1 -2 300 4.5,303.5,1,2,-2 300,1 -2 300 4.5,303.5,1,2,-2 300,-4,7,NaN Infinity -0 1'"
}

pub fn iterating_a_typed_array_sees_what_happens_to_it_test() {
  assert result(
      "
  const log = [], through = (a, each) => {
    let n = 0;
    try { for (const x of a) { if (++n > 9) break; each(n, a); log.push(x) } } catch (e) { log.push(e.name) }
    log.push('|');
  };
  class Bytes extends Uint8Array {}
  const made = n => new Uint8Array(new ArrayBuffer(n, { maxByteLength: 20 }));
  through(new Uint8Array(4), (n, a) => { a[n] = n * 2 });
  through(new Bytes([1, 2]), () => {});
  through(made(3), (n, a) => { if (n === 1) a.buffer.resize(5) });
  through(made(5), (n, a) => { if (n === 2) a.buffer.resize(3) });
  through(new Uint8Array(made(8).buffer, 0, 8), (n, a) => { if (n === 2) a.buffer.resize(3) });
  through(made(5), (n, a) => { if (n === 2) a.buffer.transfer() });
  const gone = made(2); gone.buffer.transfer(); through(gone, () => {});
  Bytes.prototype[Symbol.iterator] = function* () { yield 'mine' };
  through(new Bytes(2), () => {});
  const own = new Uint8Array(2); own[Symbol.iterator] = function* () { yield 'own' };
  log.push([...own], ...[...new Bytes(3)], Math.max(...new Uint8Array([3, 9, 4])));
  const next = Object.getPrototypeOf([][Symbol.iterator]()); const was = next.next; let calls = 0;
  next.next = function () { calls++; return was.call(this) };
  through(new Uint8Array(2), () => {}); next.next = was; log.push(calls);
  Object.getPrototypeOf(Uint8Array.prototype)[Symbol.iterator] = function* () { yield 'shared' };
  through(new Uint8Array(3), () => {});
  log.join()
  ",
    )
    == "'0,2,4,6,|,1,2,|,0,0,0,0,0,|,0,0,0,|,0,0,TypeError,|,0,0,TypeError,|,TypeError,|,mine,|,own,mine,9,0,0,|,3,shared,|'"
}
