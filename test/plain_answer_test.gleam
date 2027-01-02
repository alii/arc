import arc/engine.{Returned}

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

// a direct call may be answered without the full call; the same function
// reached with arguments that are no array never is, so the two must agree
pub fn short_answers_agree_with_the_full_call_test() {
  assert run(
      "
  var obj = {}, sym = Symbol('s'), reg = Symbol.for('r');
  var wm = new WeakMap([[obj, 'held']]), m = new Map([['a', 1], [NaN, 'nan'], [0, 'zero'], [obj, 'o']]);
  var st = new Set(['a', NaN, 0, obj]);
  wm.set(sym, 'by symbol');
  var gone = new ArrayBuffer(8), onGone = new Uint8Array(gone); gone.transfer();
  var grow = new ArrayBuffer(4, { maxByteLength: 8 }), tracking = new Uint16Array(grow), fixed = new Uint8Array(grow, 0, 4);
  var revoked = Proxy.revocable([], {}); revoked.revoke();
  var receivers = [wm, m, st, 'héllo', 'abc', '', new String('xyz'), [1, 'a', NaN, obj], [1, , 3], [],
    new Uint8Array(3), onGone, tracking, fixed, obj, null, undefined, 5, new Proxy([], {}), revoked.proxy,
    new Proxy(m, {}), new WeakSet(), Object.create(m)];
  var args = [obj, sym, reg, 'a', NaN, 0, -0, 1, 2, -1, 1.5, 100, '1', undefined, null, {}, [], 1n,
    { valueOf() { return 1; } }];
  var lengthGetter = Object.getOwnPropertyDescriptor(Object.getPrototypeOf(Uint8Array.prototype), 'length').get;
  var wrong = [];
  function fully(f, self, args) { return Reflect.apply(f, self, { length: args.length, ...args }); }
  function same(name, direct, full) {
    var a, b;
    try { a = direct(); } catch (e) { a = e.constructor.name; }
    try { b = full(); } catch (e) { b = e.constructor.name; }
    if (!Object.is(a, b)) wrong.push(name + ' ' + String(a) + ' vs ' + String(b));
  }
  var methods = [[WeakMap.prototype, 'get'], [WeakMap.prototype, 'has'], [Map.prototype, 'get'], [Map.prototype, 'has'],
    [Set.prototype, 'has'], [String.prototype, 'charCodeAt'], [Array.prototype, 'includes'], [Array.prototype, 'indexOf']];
  function check() {
    for (var r = 0; r < receivers.length; r++) {
      for (var i = 0; i < methods.length; i++) {
        for (var a = 0; a < args.length; a++) {
          let recv = receivers[r], f = methods[i][0][methods[i][1]], arg = args[a];
          let holder = { f: f };
          same(methods[i][1] + ':' + r + ':' + a, function () { return f.call(recv, arg); }, function () { return fully(f, recv, [arg]); });
        }
      }
      let recv = receivers[r];
      same('isArray:' + r, function () { return Array.isArray(recv); }, function () { return fully(Array.isArray, null, [recv]); });
      if (recv != null) same('size:' + r, function () { return recv.size; }, function () { return Reflect.get(Object(recv), 'size', recv); });
      if (recv != null) same('size<:' + r, function () { var x = recv; return 1 < x.size; }, function () { return 1 < Reflect.get(Object(recv), 'size', recv); });
      if (recv != null) same('length<:' + r, function () { var x = recv; return 1 < x.length; }, function () { return 1 < Reflect.get(Object(recv), 'length', recv); });
      if (recv != null) same('length:' + r, function () { return recv.length; }, function () { return Reflect.get(Object(recv), 'length', recv); });
    }
  }
  check(); grow.resize(8); check(); grow.resize(1); check();
  // called as methods, which is the shape the loop answers
  wrong.push(wm.get(obj), wm.has(sym), wm.get(reg), m.get(NaN), m.get(-0), m.has('b'), st.has(obj), st.has(-0),
    'héllo'.charCodeAt(1), 'abc'.charCodeAt(3), 'abc'.charCodeAt(-1), [1, NaN].includes(NaN), [1, NaN].indexOf(NaN),
    [1, , 3].includes(undefined), [1, , 3].indexOf(undefined), Array.isArray([]), Array.isArray(new Proxy([], {})),
    new Uint8Array(3).length, onGone.length, tracking.length, fixed.length);
  wrong.join()
  ",
    )
    == "'held,true,,nan,zero,false,true,true,233,NaN,NaN,true,-1,true,-1,true,true,3,0,0,0'"
}

const compare =
  "
  var wrong = [], answers = 0;
  function outcome(f) { try { return f(); } catch (e) { return e.constructor.name; } }
  function fully(f, self, args) { return Reflect.apply(f, self, { length: args.length, ...args }); }
  function same(name, direct, full) {
    var a = outcome(direct), b = outcome(full);
    answers++;
    if (!Object.is(a, b)) wrong.push(name + ' ' + String(a) + ' vs ' + String(b));
  }"

pub fn number_builtins_agree_with_the_full_call_test() {
  assert run(compare <> "
  var texts = ['', ' ', '7', '-7', '+7', ' 42 ', '42 x', '12px', '0x1f', '-0x1f', '1f', 'zz', '-', '.5', '5.', '1.50', '1.2.3',
    '1e3', '1e', '-0', '-0.0', '00012', '123456789012345', '1234567890123456', '0.12345678901234', '0.123456789012345678',
    'Infinity', '-Infinity', 'Infinit', 'NaN', '0b11', '0o17', '1_0', '\\u00a07', '7\\u00a0', '7\\n', 'é', '１'];
  var values = texts.concat([0, -0, 1, -1, 1.5, -1.5, 0.5, -0.5, 1e-7, 1e15, -1e15, 1e21, 255, 2 ** 53, 2 ** 53 - 1, NaN, Infinity,
    -Infinity, undefined, null, true, [], ['8'], {}, 10n, Symbol(), { valueOf() { return 42; }, toString() { return '43'; } }]);
  var radixes = [undefined, 10, 16, 0, 2, 36, 1, 37, '16', 16.5, null, NaN];
  for (let v of values) {
    for (let f of [parseInt, parseFloat, isNaN, isFinite, Number, Number.isNaN, Number.isFinite, Number.isInteger, Number.isSafeInteger])
      same(f.name, () => f(v), () => fully(f, undefined, [v]));
    for (let r of radixes) {
      same('parseInt ' + String(r), () => parseInt(v, r), () => fully(parseInt, undefined, [v, r]));
      for (let f of [Number.prototype.toString, Number.prototype.toFixed, Number.prototype.toPrecision, Number.prototype.toExponential])
        same(f.name + ' ' + String(r), () => f.call(v, r), () => fully(f, v, [r]));
    }
  }
  same('none', () => [parseInt(), parseFloat(), isNaN(), isFinite(), Number.isInteger()].join(), () => 'NaN,NaN,true,false,false');
  wrong.concat(answers).join()") == "'4486'"
}

pub fn regexp_calls_agree_with_the_full_call_test() {
  assert run(compare <> "
  var makers = [() => /b(c)?/, () => /b/g, () => /b/y, () => /(?=b)b|(é)\\1/, () => /[^]/u, () => /(?<x>b)(?<y>c)?/dg, () => /$/g,
    () => { var r = /b/g; r.lastIndex = 2; return r; }, () => { var r = /b/g; r.lastIndex = '1'; return r; },
    () => { var r = /b/y; r.lastIndex = 1; return r; }, () => { var r = /b/gy; r.lastIndex = 1000; return r; },
    () => { var r = /b/y; r.lastIndex = { valueOf() { RegExp.input = 'seen'; return 1; } }; return r; },
    () => { var r = /b/g; r.extra = 1; return r; }, () => Object.freeze(/b/g), () => Object.freeze(/b/),
    () => { var r = /b/; r.exec = () => ({}); return r; }, () => new (class extends RegExp {})('b', 'g'),
    () => { var r = /b/; r[Symbol.match] = r[Symbol.search] = r[Symbol.replace] = () => 'own'; return r; },
    () => Object.setPrototypeOf(/b/, null), () => RegExp.prototype, () => ({ exec() { return null; } }), () => 'b', () => undefined];
  var calls = [
    [(r, s) => r.test(s), (r, s) => fully(r.test, r, [s])],
    [(r, s) => r.exec(s), (r, s) => fully(r.exec, r, [s])],
    [(r, s) => s.match(r), (r, s) => fully(String.prototype.match, s, [r])],
    [(r, s) => s.search(r), (r, s) => fully(String.prototype.search, s, [r])],
    [(r, s) => s.replace(r, '<$1$&>'), (r, s) => fully(String.prototype.replace, s, [r, '<$1$&>'])],
    [(r, s) => s.replace(r, 'é'), (r, s) => fully(String.prototype.replace, s, [r, 'é'])],
    [(r, s) => s.replace(r, x => x + x), (r, s) => fully(String.prototype.replace, s, [r, x => x + x])],
    [(r, s) => s.replaceAll(r, '<$1$&>'), (r, s) => fully(String.prototype.replaceAll, s, [r, '<$1$&>'])],
    [(r, s) => s.split(r), (r, s) => fully(String.prototype.split, s, [r])],
    ...[0, 1, 2 ** 32, -1, '2', undefined, null].map(n => [(r, s) => s.split(r, n), (r, s) => fully(String.prototype.split, s, [r, n])]),
    [(r, s) => [...s.matchAll(r)].map(m => m.concat(m.index)), (r, s) => [...fully(String.prototype.matchAll, s, [r])].map(m => m.concat(m.index))],
    [(r, s) => s.matchAll(r).next().value, (r, s) => fully(String.prototype.matchAll, s, [r]).next().value]];
  function after(r, v) {
    return [JSON.stringify(v), v && v.index, v && v.input, v && JSON.stringify(v.groups), v && JSON.stringify(v.indices),
      typeof r === 'object' && r.lastIndex, RegExp.lastMatch, RegExp.$1, RegExp.leftContext, RegExp.input].join();
  }
  function check() {
    for (let make of makers) for (let s of ['abc', 'xbéé', '', 'ééb', 'a'.repeat(100) + 'b', 5, null, undefined, { toString() { return 'b'; } }])
      for (let [direct, full] of calls) {
        let a = make(), b = make();
        if (direct !== calls[0][0] && direct !== calls[1][0] && typeof s !== 'string') continue;
        for (let again = 0; again < 3; again++) {
          /(q)/.test('pq');
          same(direct + String(s), () => after(a, direct(a, s)), () => after(b, full(b, s)));
        }
      }
  }
  check();
  var exec = RegExp.prototype.exec, replace = RegExp.prototype[Symbol.replace], called = 0;
  RegExp.prototype.exec = function (s) { called++; return exec.call(this, s); };
  check(); /b/.test('b');
  RegExp.prototype.exec = exec;
  RegExp.prototype[Symbol.replace] = function (s, x) { called++; return replace.call(this, s, x); };
  check(); 'b'.replace(/b/, '');
  RegExp.prototype[Symbol.replace] = replace;
  check();
  var made = 0, species = Object.getOwnPropertyDescriptor(RegExp, Symbol.species);
  Object.defineProperty(RegExp, Symbol.species, { get() { made++; return this; }, configurable: true });
  check(); [...'b'.matchAll(/b/g), ...'b'.split(/b/)];
  Object.defineProperty(RegExp, Symbol.species, species);
  RegExp.prototype.constructor = function (r, f) { made++; return new RegExp(r, f); };
  check(); [...'b'.matchAll(/b/g), ...'b'.split(/b/)];
  RegExp.prototype.constructor = RegExp;
  check();
  wrong.concat(answers > 30000, called > 100, made > 100).join()") == "'true,true,true'"
}

pub fn weak_collections_agree_with_the_full_call_test() {
  assert run(compare <> "
  var objects = [{}, [], () => 1, new WeakMap(), new WeakSet(), Symbol('s'), Symbol.iterator];
  var keys = objects.concat([Symbol.for('registered'), 'a', 1, 1.5, NaN, 2n ** 60n, 288230376151712740n, null, undefined, true]);
  var make = { map: () => new WeakMap([[objects[0], 0]]), set: () => new WeakSet([objects[0]]), not: () => new Map([[objects[0], 1]]) };
  var steps = [['get'], ['has'], ['set', 'v'], ['has'], ['get'], ['set'], ['get'], ['delete'], ['delete'], ['has'], ['add'], ['has'], ['delete'], ['get']];
  for (let kind in make) {
    const one = make[kind](), other = make[kind]();
    for (let from of [WeakMap.prototype, WeakSet.prototype])
      for (let key of keys)
        for (let [name, ...rest] of steps) {
          const f = from[name];
          if (!f) continue;
          const given = v => v === one || v === other ? 'itself' : v;
          same(kind + ' ' + name + ' ' + String(typeof key), () => given(f.call(one, key, ...rest)), () => given(fully(f, other, [key, ...rest])));
          same(kind + ' no ' + name, () => given(f.call(one)), () => given(fully(f, other, [])));
        }
  }
  const map = new WeakMap(), set = new WeakSet(), key = {};
  wrong.push(map.get(key), map.has(key), map.delete(key), map.set(key, 1) === map, map.get(key), map.has(key), map.delete(key), map.has(key),
    set.has(key), set.delete(key), set.add(key) === set, set.has(key), set.delete(key), set.has(key));
  wrong.concat(answers).join()") == "',false,false,true,1,true,true,false,false,false,true,true,true,false,2142'"
}

pub fn string_builtins_agree_with_the_full_call_test() {
  assert run(compare <> "
  var show = v => Array.isArray(v) ? '[' + v.map(x => typeof x + x).join('|') + ']' + Object.getOwnPropertyNames(v).length : typeof v + String(v);
  var long = 'a한'.repeat(40);
  var receivers = ['', 'a', 'abcabc', ' pad\\t', 'héllo wörld', '\\u00a0é ', 'ß한😀x', '$&a', 'BcD', 'x'.repeat(70) + 'b', long, new String('obj'), 5];
  var texts = ['', 'a', 'bc', 'é', '한', ' ', '$&', undefined, null, 1, { toString() { return 'b'; } }];
  var places = [0, 1, 2, 5, 33, 79, 100, -1, -3, 1.5, NaN, undefined, '1', -Infinity, 2 ** 32, { valueOf() { return 1; } }];
  var ones = [[], ...texts.map(t => [t]), ...places.map(p => [p])];
  var ranges = [], sought = [], padded = [], swapped = [];
  for (let p of places) for (let q of places) ranges.push([p, q]);
  for (let t of texts) for (let p of places) { sought.push([t, p]); if (p !== 2 ** 32) padded.push([p, t]); }
  for (let t of texts) for (let u of texts) swapped.push([t, u]);
  var groups = { one: [ones, ['charAt', 'at', 'charCodeAt', 'codePointAt', 'trim', 'trimStart', 'trimEnd', 'toLowerCase', 'toUpperCase',
      'toString', 'valueOf', 'isWellFormed', 'toWellFormed', 'concat', 'indexOf', 'lastIndexOf', 'includes', 'startsWith', 'endsWith', 'split', 'slice', 'substring', 'substr']],
    range: [ranges, ['slice', 'substring', 'substr']], seek: [sought, ['indexOf', 'lastIndexOf', 'includes', 'startsWith', 'endsWith', 'split']],
    pad: [padded, ['padStart', 'padEnd']], swap: [swapped, ['replace', 'replaceAll', 'concat']],
    some: [[[], [0], [3], [-1], [1.5], ['2']], ['repeat']], none: [[[], ['NFD'], ['x'], [undefined]], ['normalize']] };
  for (let [lists, names] of Object.values(groups)) for (let name of names) {
    let f = String.prototype[name];
    for (let s of receivers) for (let args of lists)
      same(name + ' ' + s + ' ' + args.length, () => show(f.call(s, ...args)), () => show(Reflect.apply(f, s, args)));
    for (let s of receivers.slice(0, 11)) for (let args of lists.filter(l => l.length < 3).slice(0, 20))
      same(name + ' of ' + s, () => show(args.length == 0 ? s[name]() : args.length == 1 ? s[name](args[0]) : s[name](args[0], args[1])), () => show(Reflect.apply(f, s, args)));
  }
  var codes = [0, 65, 127, 128, 233, 0xd55c, 0xd83d, 0xde00, 0xffff, 65601, 0x1f600, -1, 1.5, NaN, Infinity, '66', undefined, null, { valueOf() { return 66; } }, 2 ** 60];
  for (let c of codes) for (let f of [String, String.fromCharCode, String.fromCodePoint]) {
    same(f.name, () => f(c), () => Reflect.apply(f, undefined, [c]));
    for (let d of codes) same(f.name, () => f(c, d), () => Reflect.apply(f, undefined, [c, d]));
  }
  for (let v of [true, [1, [2]], {}, { toString() { return 1; } }, Symbol('s'), 10n]) same('String', () => String(v), () => Reflect.apply(String, undefined, [v]));
  wrong.slice(0, 9).concat(answers).join()") == "'50739'"
}

pub fn join_agrees_with_the_full_call_test() {
  assert run(compare <> "
  var own = [1, 2]; own.join2 = 1; var shifted = [1, 2, 3, 4]; shifted.shift(); var gone = [1, 2, 3]; delete gone[1];
  var getter = [1, 2]; Object.defineProperty(getter, 0, { get() { return 'got'; } });
  var longer = [1, 2]; longer.length = 4; var itself = [1]; itself.push(itself, [itself]);
  var lists = [[], [1], ['a', 'é', '한'], [1.5, -0, NaN, true, null, undefined, 1e21, 10n], own, shifted, gone, [, ,], getter, longer, itself,
    [[1, 2], { toString() { return 'o'; } }], [Symbol()], Object.freeze([1, 2]), new (class extends Array {})(3), new Proxy([1, 2], {}),
    { length: 2, 0: 'x', 1: 'y' }, 'abc', null, new Uint8Array(2), Array.from({ length: 50 }, (_, i) => i)];
  var join = Array.prototype.join;
  function check() {
    for (let l of lists) for (let args of [[], [','], [''], ['é'], [undefined], [null], [0], [{ toString() { return '+'; } }], [Symbol()], ['-', 1]])
      same('join', () => join.call(l, ...args), () => Reflect.apply(join, l, args));
  }
  check(); Array.prototype[1] = 'p'; check(); delete Array.prototype[1];
  wrong.slice(0, 9).concat(answers).join()") == "'420'"
}

pub fn arrays_become_strings_as_their_methods_say_test() {
  assert run(compare <> "
  function becomes(a, hint) {
    var own = a[Symbol.toPrimitive];
    if (own != null) return Reflect.apply(own, a, [hint]);
    for (let name of hint === 'string' ? ['toString', 'valueOf'] : ['valueOf', 'toString']) {
      let f = a[name], r = typeof f === 'function' ? Reflect.apply(f, a, []) : a;
      if (r === null || typeof r !== 'object' && typeof r !== 'function') return r;
    }
    throw new TypeError('x');
  }
  var own = [1, 2]; own.join = () => 'own join'; var text = [1, 2]; text.toString = () => 'own text'; var symbol = [1, 2]; symbol[Symbol.toPrimitive] = h => 'own ' + h;
  var bare = Object.setPrototypeOf([1, 2], null), plain = Object.setPrototypeOf([1, 2], Object.prototype), other = Object.setPrototypeOf([1], [2]);
  var lists = [[], [1], ['a', null, 2.5, 'é'], [, 1], [[1, 2], [3]], [{}], [Symbol()], own, text, symbol, bare, plain, other, Object.freeze([1, 2]), new (class extends Array { join() { return 'sub'; } })(2), new Proxy([1, 2], {})];
  function check(when) {
    for (let a of lists) {
      same(when + ' template', () => `${a}`, () => `${becomes(a, 'string')}`);
      same(when + ' String', () => String(a), () => String(becomes(a, 'string')));
      same(when + ' key', () => Object.keys({ [a]: 1 })[0], () => String(becomes(a, 'string')));
      same(when + ' plus', () => '' + a, () => '' + becomes(a, 'default'));
      same(when + ' times', () => a * 1, () => becomes(a, 'number') * 1);
      same(when + ' toString', () => a.toString(), () => Reflect.apply(a.toString, a, []));
    }
  }
  function changed(object, name, value) {
    var was = Object.getOwnPropertyDescriptor(object, name);
    Object.defineProperty(object, name, { configurable: true, ...value });
    check(String(name)); if (was) Object.defineProperty(object, name, was); else delete object[name];
  }
  var A = Array.prototype, O = Object.prototype;
  check('first');
  changed(A, 'join', { value: () => 'joined' }); changed(A, 'join', { get: () => () => 'got' }); changed(A, 'join', { value: undefined });
  changed(A, 'toString', { value: () => 'text' }); changed(A, 'toString', { value: 1 }); changed(A, 'toString', { get: () => A.join });
  changed(A, 'valueOf', { value: () => 7 }); changed(O, 'valueOf', { value: () => 8 }); changed(O, 'valueOf', { value: null });
  changed(A, Symbol.toPrimitive, { value: h => h }); changed(O, Symbol.toPrimitive, { value: h => 'O' + h }); changed(A, 1, { value: 'hole' });
  check('last'); var proto = Object.getPrototypeOf(A); Object.setPrototypeOf(A, { __proto__: O, [Symbol.toPrimitive]: () => 'between' }); check('between'); Object.setPrototypeOf(A, proto); check('again');
  wrong.slice(0, 9).concat(answers).join()") == "'1536'"
}
