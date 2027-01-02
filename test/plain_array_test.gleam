//// An array with nothing but its items takes a small cell of its own, and some
//// methods work on those items alone. These look at where a program could tell.

import arc/engine.{Returned}

const start =
  "
  var out = [];
  const log = (...v) => { out.push(v.join(' ')); };
  const show = (a) => JSON.stringify(Array.from(a, (v, i) => i in a ? v : '_')) + a.length;
  const threw = (f) => { try { f(); return 'no'; } catch (e) { return e.name; } };
"

fn logged(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(engine.new(), start <> source <> ";out.join(', ')")
  engine.inspect(eng, value)
}

pub fn an_array_changes_form_and_back_test() {
  assert logged(
      "const a = [1, 2]; a.x = 1; a[2] = 3; log(show(a), Object.keys(a)); delete a.x; a.push(4); log(show(a), Object.keys(a));
  a.length = 6; log(show(a), 5 in a); a[5] = 9; log(show(a)); a[4] = 8; a.length = 2; log(show(a)); delete a[0]; log(show(a), 0 in a); a[0] = 7; log(show(a));
  a[40] = 1; log(a.length, a.indexOf(1), a.filter(() => true)); a.length = 0; log(show(a)); a[0] = 5; log(show(a));
  Object.defineProperty(a, 0, { get() { return 'got'; } }); log(show(a), a.pop === [].pop); a[1] = 1; log(show(a));",
    )
    == "'[1,2,3]3 0,1,2,x, [1,2,3,4]4 0,1,2,3, [1,2,3,4,\"_\",\"_\"]6 false, [1,2,3,4,\"_\",9]6, [1,2]2, [\"_\",2]2 false, [7,2]2, 41 40 7,2,1, []0, [5]1, [\"got\"]1 true, [\"got\",1]2'"
}

pub fn an_array_that_may_not_change_stays_as_it_is_test() {
  assert logged(
      "(function () { 'use strict';
  for (const fix of [Object.freeze, Object.seal, Object.preventExtensions, (a) => Object.defineProperty(a, 'length', { writable: false })]) {
    const a = fix([3, 1, 2]);
    log(...[(a) => { a[0] = 9; }, (a) => { a[3] = 9; }, (a) => a.push(1), (a) => a.pop(), (a) => a.shift(), (a) => a.unshift(0), (a) => a.fill(4), (a) => a.reverse(), (a) => a.splice(0, 1), (a) => { a.length = 1; }].map((f) => { const t = threw(() => f(a))[0]; return t + a; }));
  } })();",
    )
    == "'T3,1,2 T3,1,2 T3,1,2 T3,1,2 T3,1,2 T3,1,2 T3,1,2 T3,1,2 T3,1,2 T3,1,2, n9,1,2 T9,1,2 T9,1,2 T9,1,2 T1,2,2 T1,2,2 n4,4,4 n4,4,4 T4,4,4 T4,4,4, n9,1,2 T9,1,2 T9,1,2 n9,1 n1 T1 n4 n4 n n, n9,1,2 T9,1,2 T9,1,2 T9,1, T1,, T0,1, n4,4,4 n4,4,4 T4,4, T4,4,'"
}

pub fn holes_show_what_the_prototype_has_test() {
  assert logged(
      "const a = () => [1, , 3]; log(show(a().slice()), show(a().concat([4, , 6])), show(a().reverse()), a().join('-'), a().at(1));
  Array.prototype[1] = 'far';
  log(a()[1], show(a().slice()), show(a().concat([4, , 6])), a().join('-'), a().at(1), a().indexOf('far'));
  const s = a(); s.shift(); log(s.join()); const r = a(); r.reverse(); log(r.join()); const u = a(); u.unshift(0); log(u.join()); const p = a(); log(show(p.splice(0, 2)), p.join());
  const long = new Array(300); long[299] = 1; log(long.slice()[1], Object.hasOwn(long.slice(), 1), long.concat([2])[1]); delete Array.prototype[1]; log(1 in long.slice(0, 280));
  Object.defineProperty(Object.prototype, 2, { configurable: true, set(v) { log('set', v); } });
  const e = []; e.push(1, 2, 3); log(e.length, 2 in [1, 2], Object.hasOwn(e, 2)); new Array(3).fill(5); const q = [1, 2]; q.unshift(0); delete Object.prototype[2];",
    )
    == "'[1,\"_\",3]3 [1,\"_\",3,4,\"_\",6]6 [3,\"_\",1]3 1--3 , far [1,\"far\",3]3 [1,\"far\",3,4,\"far\",6]6 1-far-3 far 1, far,3, 3,far,1, 0,1,far,3, [1,\"far\"]2 3, far true far, false, set 3, 3 true false, set 5, set 2'"
}

pub fn a_class_says_what_its_methods_make_test() {
  assert logged(
      "class S extends Array {} const s = S.from([1, 2, 3]);
  log(s.slice(1) instanceof S, s.concat([4]) instanceof S, s.splice(0, 1) instanceof S, s.slice(1).length);
  const a = [1, 2, 3]; a.constructor = { [Symbol.species]: function (n) { return { made: n }; } }; log(a.slice(1).made, a.concat(1).length, a.splice(0, 2).made);
  Array.prototype.constructor = S; log([1].slice() instanceof S); Array.prototype.constructor = Array; log([1].slice() instanceof S);
  Object.defineProperty(Array, Symbol.species, { value: S, configurable: true }); log([1].concat() instanceof S);",
    )
    == "'true true true 1, 2 4 2, true, false, true'"
}

pub fn concat_asks_what_to_spread_test() {
  assert logged(
      "const like = { length: 2, 0: 'a', 1: 'b', [Symbol.isConcatSpreadable]: true }, not = [1, 2]; not[Symbol.isConcatSpreadable] = false;
  log([0].concat(like).length, [0].concat(not).length, not.concat([3]).length, [0].concat({ length: 2 }, 'ab', [1, [2]], new Proxy([5, 6], {})).length);
  Object.prototype[Symbol.isConcatSpreadable] = true; log([0].concat({ length: 1, 0: 7 })[1], [0].concat(() => 1).length); delete Object.prototype[Symbol.isConcatSpreadable];
  Array.prototype[Symbol.isConcatSpreadable] = false; log([0].concat([1, 2]).length); delete Array.prototype[Symbol.isConcatSpreadable]; log([0].concat([1, 2]).length);",
    )
    == "'3 2 2 7, 7 1, 2, 3'"
}

pub fn long_arrays_share_what_they_have_in_common_test() {
  assert logged(
      "for (const n of [0, 1, 16, 64, 65, 256, 257, 272, 273, 4096, 4097, 5000]) {
    const a = new Array(n).fill(7), b = Array.from({ length: n }, (_, i) => i); let sum = 0, bad = 0; for (const v of a) sum += v;
    const c = b.slice(), d = b.slice(0, n - 1), e = b.concat([n]), f = b.slice(1); c[0] = 'c'; d.push('d'); e[0] = 'e';
    for (let i = 1; i < n; i++) if (b[i] !== i || c[i] !== i || e[i] !== i || f[i - 1] !== i || (i < n - 1 && d[i] !== i)) bad++;
    a[n >> 1] = 1; log(n, sum / 7, bad, b.length, c.length, d.length, e.length, e[n], a.indexOf(1), a.lastIndexOf(7), a.length);
  }",
    )
    == "'0 0 0 0 1 1 1 e 0 -1 1, 1 1 0 1 1 1 2 1 0 -1 1, 16 16 0 16 16 16 17 16 8 15 16, 64 64 0 64 64 64 65 64 32 63 64, 65 65 0 65 65 65 66 65 32 64 65, 256 256 0 256 256 256 257 256 128 255 256, 257 257 0 257 257 257 258 257 128 256 257, 272 272 0 272 272 272 273 272 136 271 272, 273 273 0 273 273 273 274 273 136 272 273, 4096 4096 0 4096 4096 4096 4097 4096 2048 4095 4096, 4097 4097 0 4097 4097 4097 4098 4097 2048 4096 4097, 5000 5000 0 5000 5000 5000 5001 5000 2500 4999 5000'"
}

pub fn a_queue_keeps_its_order_test() {
  assert logged(
      "const q = []; let next = 0, want = 0, wrong = 0;
  for (let round = 0; round < 40; round++) { for (let i = 0; i < 9 + round; i++) q.push(next++); for (let i = 0; i < 8 + (round >> 1); i++) if (q.shift() !== want++) wrong++; if (round % 7 == 3) { q.unshift(-1, -2); if (q.shift() !== -1 || q.shift() !== -2) wrong++; } }
  log(wrong, q.length, next - want, q[0], q.at(-1)); while (q.length) if (q.shift() !== want++) wrong++; log(wrong, want, q.shift(), q.length);",
    )
    == "'0 440 440 700 1139, 0 1140  0'"
}

pub fn arguments_that_run_code_are_read_in_order_test() {
  assert logged(
      "const a = [1, 2, 3, 4], n = (v) => ({ valueOf() { log('n' + v); a.length = 3; return v; } });
  log(a.slice(n(1), n(9))); a.push(4); log(a.fill(0, n(2))); log(a.splice(n(0), n(2), 8), a); log([1, [2, [3]]].join({ toString() { log('sep'); return ':'; } }));
  log(show([1, 2, 3].slice(-2)), show([1, 2, 3].slice(1.7, '3')), show([1, 2, 3].splice(-1)), [1, 2, 3].at(-1), [1, 2, 3].at(3), [1, 2, 3].at('1'), [1, null, undefined, 2].join(), [1, 2].join(undefined));",
    )
    == "'n1, n9, 2,3,, n2, 1,2,0,0, n0, n2, 1,2 8,0,, sep, 1:2,3, [2,3]2 [2,3]2 [3]1 3  2 1,,,2 1,2'"
}
