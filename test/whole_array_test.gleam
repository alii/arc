//// Array.prototype's slice, concat, join, shift, unshift and splice take a whole array
//// at once. Each must agree with the steps of the specification, written out below

import arc/engine.{Returned}

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

const steps =
  "
  const A = Array.prototype;
  let log = '', wrong = '';
  const say = v => { log += v + ' ' };
  const put = (o, k, v) => { if (!Reflect.set(o, k, v, o)) throw new TypeError };
  const drop = (o, k) => { if (!Reflect.deleteProperty(o, k)) throw new TypeError };
  const own = (o, k, value) => { if (!Reflect.defineProperty(o, k, { value, writable: true, enumerable: true, configurable: true })) throw new TypeError };
  const whole = v => { v = Number(v); return v !== v ? 0 : Math.trunc(v) };
  const at = (v, n) => { v = whole(v); return v < 0 ? Math.max(n + v, 0) : Math.min(v, n) };
  const create = (o, n) => {
    if (!Array.isArray(o)) return new Array(n);
    let C = o.constructor;
    if (Object(C) === C) { C = C[Symbol.species]; if (C === null) C = undefined }
    return C === undefined ? new Array(n) : new C(n);
  };
  const move = (o, from, to) => { if (from in o) put(o, to, o[from]); else drop(o, to) };
  const spec = {
    slice(start, end) {
      const n = this.length, r = create(this, Math.max((end === undefined ? n : at(end, n)) - at(start, n), 0));
      let to = 0;
      for (let k = at(start, n); k < (end === undefined ? n : at(end, n)); k++, to++) if (k in this) own(r, to, this[k]);
      put(r, 'length', to);
      return r;
    },
    concat(...items) {
      const r = create(this, 0);
      let n = 0;
      for (const item of [this, ...items]) {
        const s = Object(item) === item ? item[Symbol.isConcatSpreadable] : false;
        if (s === undefined ? Array.isArray(item) : s) { for (let k = 0, l = item.length; k < l; k++, n++) if (k in item) own(r, n, item[k]) }
        else own(r, n++, item);
      }
      put(r, 'length', n);
      return r;
    },
    join(sep) {
      let r = '';
      const n = this.length;
      sep = sep === undefined ? ',' : String(sep);
      for (let k = 0; k < n; k++) { if (k) r += sep; const v = this[k]; if (v != null) r += String(v) }
      return r;
    },
    shift() {
      const n = this.length, first = this[0];
      if (n === 0) { put(this, 'length', 0); return }
      for (let k = 1; k < n; k++) move(this, k, k - 1);
      drop(this, n - 1);
      put(this, 'length', n - 1);
      return first;
    },
    unshift(...items) {
      const n = this.length, more = items.length;
      if (more) for (let k = n - 1; k >= 0; k--) move(this, k, k + more);
      for (let k = 0; k < more; k++) put(this, k, items[k]);
      put(this, 'length', n + more);
      return n + more;
    },
    splice(...given) {
      const n = this.length, start = at(given[0], n), items = given.slice(2), more = items.length;
      const less = given.length === 0 ? 0 : given.length === 1 ? n - start : Math.min(Math.max(whole(given[1]), 0), n - start);
      const r = create(this, less);
      for (let k = 0; k < less; k++) if (start + k in this) own(r, k, this[start + k]);
      put(r, 'length', less);
      if (more < less) {
        for (let k = start; k < n - less; k++) move(this, k + less, k + more);
        for (let k = n; k > n - less + more; k--) drop(this, k - 1);
      }
      if (more > less) for (let k = n - less; k > start; k--) move(this, k + less - 1, k + more - 1);
      for (let k = 0; k < more; k++) put(this, start + k, items[k]);
      put(this, 'length', n - less + more);
      return r;
    },
  };
  class Sub extends Array {}
  const made = (n, f = i => i) => { const r = []; for (let i = 0; i < n; i++) r.push(f(i)); return r };
  const queue = (n, gone) => { const r = made(n); while (gone--) A.shift.call(r); return r };
  const arrays = [() => [], () => [1], () => [1, 2, 3, 4, 5], () => [1, , 3], () => [, 1], () => new Array(4), () => ['a', null, undefined, 1.5, true, 'é'],
    () => [[1, 2], { toString: () => 'o' }, [[]]], () => made(63), () => made(64), () => made(65), () => made(300), () => queue(5, 2), () => queue(300, 20), () => queue(70, 69),
    () => Object.assign([1, 2, 3], { x: 1 }), () => Object.freeze([1, 2]), () => Object.freeze([]), () => Object.seal([1, 2]), () => Object.preventExtensions([1, 2, 3]),
    () => Object.defineProperty([1, 2, 3], 'length', { writable: false }), () => Object.defineProperty([1, 2, 3], 1, { get() { say('got'); return 7 }, configurable: true }),
    () => Object.defineProperty([1, 2, 3], 1, { value: 2, writable: false }), () => Sub.from([1, 2, 3]), () => Object.assign([1, 2, 3], { constructor: undefined }),
    () => Object.assign([1, 2, 3], { constructor: { [Symbol.species]: null } }), () => Object.assign([1, 2], { constructor: Object }), () => Object.setPrototypeOf([1, , 3], [7, 8, 9, 10]),
    () => Object.setPrototypeOf([1, 2, 3], { __proto__: A, set 3(v) { say('set ' + v) } }), () => Object.assign([1, 2], { [Symbol.isConcatSpreadable]: false }),
    () => Object.assign([1, 2], { length: 4 }), () => (function () { return arguments })(1, 2, 3), () => (function (a) { arguments.length = 2; return arguments })(1, 2, 3),
    () => (function () { 'use strict'; delete arguments[0]; return arguments })(1, 2), () => ({ length: 3, 0: 'x', 2: 'z' }),
    () => new Proxy([1, 2, 3], { has(t, k) { say('has ' + String(k)); return k in t } })];
  const show = (v, deep = 0) => Object(v) !== v ? typeof v + ' ' + String(v) : (Object.isFrozen(v) ? 'frozen ' : '') + Object.getPrototypeOf(v)?.constructor?.name
    + '{' + Reflect.ownKeys(v).map(k => String(k) + ':' + (deep > 2 || k === 'constructor' || k === 'callee' ? '' : show(v[k], deep + 1))) + '}';
  const check = (method, from, args, name) => {
    const [x, y] = [A[method], spec[method]].map(f => {
      log = '';
      const o = from();
      let r;
      try { r = show(f.apply(o, args())) } catch (e) { r = e.name }
      return [show(o), r, log].join(' ');
    });
    if (x !== y) wrong += method + ' ' + name + ' of ' + show(from()).slice(0, 60) + ': ' + x.slice(0, 200) + ' not ' + y.slice(0, 200) + '; ';
  };
  const all = (method, ...lists) => { for (const from of arrays) for (const args of lists) check(method, from, typeof args === 'function' ? args : () => args, String(args)) };
"

pub fn slice_test() {
  assert run(steps <> "
  const where = [undefined, 0, 1, 2, -1, -2, 64, -70, 1.5, NaN, null, '1', Infinity];
  all('slice', [], ...where.map(w => [w]), ...where.flatMap(w => [[1, w], [w, 3], [w, -1]]));
  wrong") == "''"
}

pub fn concat_test() {
  assert run(steps <> "
  const lists = [[], [1], ['a', undefined, null], ...arrays.flatMap(a => [() => [a()], () => [2, a(), a()]]), () => [{}, new Map, () => 1, Symbol.iterator, new Sub(3)]];
  for (const from of [...arrays.slice(0, 7), ...arrays.slice(11)]) for (const l of lists) check('concat', from, typeof l === 'function' ? l : () => l, String(l));
  for (const on of [A, Object.prototype]) {
    on[Symbol.isConcatSpreadable] = true; all('concat', [1, {}, [2]]); delete on[Symbol.isConcatSpreadable];
  }
  A.constructor = Object; all('concat', [[1]]); A.constructor = Array; all('concat', [[1]]);
  wrong") == "''"
}

pub fn join_test() {
  assert run(steps <> "
  all('join', [], [undefined], [''], ['é'], [', '], [null], [1], () => [{ toString: () => { say('sep'); return '-' } }]);
  wrong") == "''"
}

pub fn shift_and_unshift_test() {
  assert run(steps <> "
  const both = () => { all('shift', []); all('unshift', [], [1], [1, 2, undefined], made(70)) };
  both();
  A[1] = 'up'; both(); delete A[1];
  Object.defineProperty(Object.prototype, 3, { set(v) { say('set ' + v) }, get: () => 'G', configurable: true }); both(); delete Object.prototype[3];
  both();
  wrong") == "''"
}

pub fn splice_test() {
  assert run(steps <> "
  const lists = [[], [0], [1], [-1], [undefined], [1, undefined], [1, 1], [0, 1], [1, 0, 'x'], [2, 1, 'x'], [0, 2, 'x', 'y', 'z'], [-2, 9, 'x'], [1, -1], [1.5, '1'], [60, 2], [0, 0, ...made(70)], [9, 9, 9]];
  all('splice', ...lists);
  Object.defineProperty(Object.prototype, 3, { set(v) { say('set ' + v) }, get: () => 'G', configurable: true }); all('splice', ...lists); delete Object.prototype[3];
  all('splice', ...lists);
  wrong") == "''"
}

pub fn a_copy_is_its_own_array_test() {
  assert run(steps <> "
  const a = made(5), b = made(200), c = [a, b].map(x => x.slice()), d = [a, b].map(x => x.concat());
  a[0] = 'a'; b[0] = 'b'; c[0][1] = 'c'; c[1].push('c'); d[1].length = 3; d[0].shift();
  [a, b, ...c, ...d].map(x => x.slice(0, 3) + ':' + x.length).join(' ')") == "'a,1,2:5 b,1,2:200 0,c,2:5 0,1,2:201 1,2,3:4 0,1,2:3'"
}
