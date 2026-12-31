import arc/engine.{Returned}

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

// checks {...source} against the same copy written out with Reflect, twice so
// the second round finds the shapes the first one made
pub fn spread_agrees_with_a_copy_written_out_test() {
  assert run(
      "
  var sym = Symbol('s');
  class K { constructor() { this.x = 1; this.y = 2; } get z() { return 3; } }
  var hidden = Object.defineProperty({ a: 1 }, 'h', { value: 2, enumerable: false });
  var getter = { a: 1, get g() { return 'got'; }, b: 2 };
  var deleted = { a: 1, b: 2, c: 3 }; delete deleted.b;
  var many = {}; for (var i = 0; i < 100; i++) many['k' + i] = i;
  var proto = JSON.parse('{\"__proto__\": 1, \"a\": 2}');
  var log = [];
  var proxy = new Proxy({ p: 1, q: 2 }, { ownKeys(t) { log.push('keys'); return Reflect.ownKeys(t); }, get(t, k) { log.push(String(k)); return t[k]; } });
  var sources = [{}, { a: 1 }, { a: 1, b: 2, c: 3 }, { b: 2, a: 1 }, new K(), hidden, getter, deleted, many, proto, proxy,
    { [sym]: 's', a: 1 }, { 1: 'one', 0: 'zero', a: 'a' }, [1, 2], 'str', 5, null, undefined, true, Object.create({ up: 1 }),
    Object.freeze({ f: 1 }), function () {}, new Map([[1, 2]])];
  function copy(target, source) {
    if (source == null) return target;
    var from = Object(source), keys = Reflect.ownKeys(from);
    for (var i = 0; i < keys.length; i++) {
      var d = Reflect.getOwnPropertyDescriptor(from, keys[i]);
      if (d && d.enumerable) Object.defineProperty(target, keys[i], { value: from[keys[i]], writable: true, enumerable: true, configurable: true });
    }
    return target;
  }
  function show(o) {
    return Reflect.ownKeys(o).map(function (k) { var d = Reflect.getOwnPropertyDescriptor(o, k);
      return String(k) + '=' + String(d.value) + (d.writable ? 'w' : '') + (d.enumerable ? 'e' : '') + (d.configurable ? 'c' : ''); }).join() + '|' + (Object.getPrototypeOf(o) === Object.prototype);
  }
  var wrong = [];
  for (var round = 0; round < 3; round++) {
    for (var s = 0; s < sources.length; s++) {
      var src = sources[s];
      var cases = [[{ ...src }, copy({}, src)], [{ ...src, a: 'after' }, copy({}, src)], [{ a: 'before', z: 0, ...src }, copy({ a: 'before', z: 0 }, src)],
        [{ ...src, ...src }, copy(copy({}, src), src)], [{ ...src, ...{ a: 9, n: 1 } }, copy(copy({}, src), { a: 9, n: 1 })]];
      cases[1][1].a = 'after';
      for (var c = 0; c < cases.length; c++) if (show(cases[c][0]) !== show(cases[c][1])) wrong.push(round + ':' + s + ':' + c);
    }
  }
  var a = { x: 1, y: 2 }, b = { ...a }; b.x = 10; b.w = 3;
  wrong.push(a.x, Object.keys(a).join(''), b.x, Object.keys(b).join(''));
  wrong.join()
  ",
    )
    == "'1,xy,10,xyw'"
}

// one with more properties than a shape holds shares them with its copy
pub fn a_copy_of_a_large_object_is_its_own_test() {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(
      eng,
      "
  var big = {}; for (var i = 0; i < 100; i++) big['k' + i] = i;
  big[7] = 'seven'; delete big.k3; big.k3 = 'late';
  var copy = { ...big, k5: 'five', added: 1 };
  copy.k0 = 'zero'; delete copy.k1; big.k2 = 'two';
  var hidden = { ...big }; Object.defineProperty(hidden, 'k9', { enumerable: false });
  var frozen = { ...Object.freeze({ ...big }) }; frozen.k4 = 'thawed'; frozen.more = 1;
  var getter = { ...big }; Object.defineProperty(getter, 'k6', { get() { return this === getter; }, enumerable: true });
  var from = { ...getter }; delete getter.k6;
  var typed = { ...Object.setPrototypeOf({ ...big }, { up: 1 }) };
  [big.k0, big.k1, big.k5, 'added' in big, copy.k0, 'k1' in copy, copy.k2, copy.k5,
    Object.keys(copy).slice(-3), Object.keys(copy)[0], Object.keys(copy).length,
    'k9' in { ...hidden }, Object.keys({ ...hidden }).length, frozen.k4, frozen.more, Object.isFrozen(frozen),
    from.k6, Object.getOwnPropertyDescriptor(from, 'k6').value, typed.up,
    Object.keys(Object.assign({}, big)).length].join()
  ",
    )
  assert engine.inspect(eng, value)
    == "'0,1,5,false,zero,false,2,five,k99,k3,added,7,101,false,100,thawed,1,false,true,true,,101'"
}
