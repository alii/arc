import arc/engine.{Returned}

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

// checks includes and indexOf against a plain loop using the spec's own
// comparisons, over arrays and values that compare in every different way
pub fn includes_and_index_of_agree_with_a_plain_loop_test() {
  assert run(
      "
  var obj = {}, sym = Symbol('s');
  var values = [0, -0, 1, 1.5, NaN, Infinity, -Infinity, '', 'a', 'é', '1', true, false, null,
    undefined, obj, {}, sym, Symbol('s'), 10n, 10, 4294967296, 1e21];
  var holey = [1, , 3, undefined]; var long = []; for (var i = 0; i < 100; i++) long.push(i % 7 === 0 ? 'x' + i : i);
  var withProp = [1, 2, 3]; withProp.extra = 1;
  var getter = [1, 2, 3]; Object.defineProperty(getter, 1, { get() { return 'got'; } });
  var inherited = [1, , 3]; Object.setPrototypeOf(inherited, Object.assign(Object.create(Array.prototype), { 1: 'up' }));
  var sparse = []; sparse[5000] = 'far';
  var arrays = [values, [], [NaN], [0], [-0], holey, long, withProp, getter, inherited, sparse,
    values.slice().reverse(), [1, 1.0, '1'], [obj, obj]];
  var searches = values.concat(['got', 'up', 'far', 'x98', 99, 'x0']);
  function sameValueZero(a, b) { return a === b || (a !== a && b !== b); }
  var wrong = [];
  for (var a = 0; a < arrays.length; a++) {
    for (var s = 0; s < searches.length; s++) {
      var arr = arrays[a], v = searches[s], inc = false, idx = -1;
      for (var i = 0; i < arr.length; i++) {
        if (!inc && sameValueZero(arr[i], v)) inc = true;
        if (idx < 0 && i in arr && arr[i] === v) idx = i;
      }
      if (arr.includes(v) !== inc) wrong.push('includes ' + a + ':' + String(v));
      if (arr.indexOf(v) !== idx) wrong.push('indexOf ' + a + ':' + String(v));
    }
  }
  wrong.push([1, 2, 3].includes(1, 1), [1, 2, 3].indexOf(3, -1), [1, 2].includes(), [undefined].includes(),
    Array.prototype.includes.call({ length: 2, 0: 'a', 1: 'b' }, 'b'), Array.prototype.indexOf.call('abc', 'c'));
  wrong.join()
  ",
    )
    == "'false,2,false,true,true,2'"
}

// the slots are compared some at a time
pub fn every_slot_is_looked_at_test() {
  assert run(
      "
  var obj = {}, long = 'long '.repeat(20), wrong = [], looked = 0;
  for (var [other, search] of [[1, 2], [1, 2.5], ['a', 1], [1, 'a'], ['a', 'b'], [{}, obj], [1, obj],
      [288230376151711744, obj], [obj, 288230376151711744], [1.5, -0], [null, undefined], [5n, 5], [5, 5n], [long + 1, 'long '.repeat(20)]]) {
    for (var n of [1, 7, 8, 9, 16, 17, 63, 64, 65, 80, 81, 200]) {
      var none = Array(n).fill(other);
      if (none.indexOf(search) !== -1 || none.includes(search)) wrong.push('found ' + String(search));
      for (var at = 0; at < n; at += n > 70 ? 3 : 1) {
        var a = none.slice(); a[at] = search; looked++;
        var hole = a.slice(); delete hole[at >> 1];
        if (a.indexOf(search) !== at || !a.includes(search) || a.indexOf(search, at) !== at || !a.includes(search, at)
          || a.indexOf(search, at + 1) !== -1 || a.includes(search, at + 1) || a.indexOf(search, at - n) !== at
          || hole.indexOf(search) !== (at ? at : -1) || !hole.includes(undefined))
          wrong.push([String(other), String(search), n, at].join(' '));
      }
    }
  }
  [looked, wrong.slice(0, 5).join(), [0].indexOf(-0), [-0].indexOf(0), [NaN].indexOf(NaN), [1, NaN].includes(NaN), [1, 2].indexOf(1, Infinity), [1, 2].indexOf(1, -Infinity), [].indexOf(1, 5)].join(' ')
  ",
    )
    == "'5194  0 0 -1 true -1 0 -1'"
}

pub fn the_largest_and_smallest_of_a_list_test() {
  assert run(
      "
  var wrong = [];
  for (var n of [1, 2, 3, 4, 5, 8, 9, 30]) for (var at = 0; at < n; at++) for (var v of [7, -7, 0, -0, 1.5, 3, NaN, Infinity, -Infinity, '9', 2 ** 60]) for (var rest of [0, -0, 3, 2.5]) {
    var a = Array(n).fill(rest), most = -Infinity, least = Infinity; a[at] = v;
    for (var x of a.map(Number)) {
      if (x !== x || most !== most) most = least = NaN;
      else {
        if (x > most || x === 0 && most === 0 && Object.is(most, -0)) most = x;
        if (x < least || x === 0 && least === 0 && Object.is(x, -0)) least = x;
      }
    }
    if (!Object.is(Math.max(...a), most) || !Object.is(Math.min(...a), least)) wrong.push([n, at, v, rest]);
  }
  wrong.join(' ') + Math.max(...[1, 2, 3, 4, 5, 6].map(x => ({ valueOf: () => x })))
  ",
    )
    == "'6'"
}

/// over holes, NaN, both zeros, long texts and elements kept with the names
pub fn last_index_of_agrees_with_a_plain_loop_test() {
  assert run(
      "
const values = [0, -0, 1, 1.5, NaN, Infinity, '', 'a', 'é', '1', true, false, null, undefined, {}, Symbol('s'), 10n, 10, 1e21, 2 ** 40, 'x'.repeat(100), 'é'.repeat(80)];
values.push('x'.repeat(50) + 'x'.repeat(50), 2n ** 70n, 2n ** 70n);
const long = (n, hole) => { const a = []; for (let i = 0; i < n; i++) { if (i % 9 || !hole) a[i] = values[(i * 7) % values.length]; else a.length = i + 1; } return a; };
const named = long(20); named.extra = 1;
const getter = long(20); Object.defineProperty(getter, 11, { get() { return 'got'; } });
const inherited = [1, , 3]; Object.setPrototypeOf(inherited, Object.assign(Object.create(Array.prototype), { 1: 'up' }));
const shifted = long(300); for (let i = 0; i < 40; i++) shifted.shift();
const sparse = [1]; sparse[5000] = 'far';
const arrays = [values, [], [NaN], [0], [-0], long(64), long(65), long(300), long(300, true), long(5000), named, getter, inherited, shifted, sparse, { length: 3, 1: 1 }];
const wrong = [];
arrays.forEach((a, n) => {
  for (const v of [...values, 'got', 'up', 'far', 99])
    for (const from of [[], [-1], [-a.length], [-a.length - 1], [0], [1], [17], [63], [64], [a.length], [a.length - 70], [undefined], ['3'], [Infinity], [-Infinity], [2.9]]) {
      let at = from.length ? Math.trunc(Number(from[0])) || 0 : a.length - 1, want = -1;
      at = at < 0 ? a.length + at : Math.min(at, a.length - 1);
      for (let i = at; i >= 0; i--) if (i in a && a[i] === v) { want = i; break; }
      const got = Array.prototype.lastIndexOf.call(a, v, ...from);
      if (got !== want) wrong.push([n, String(v).slice(0, 9), String(from), got, want].join(' '));
    }
});
wrong.join()
",
    )
    == "''"
}
