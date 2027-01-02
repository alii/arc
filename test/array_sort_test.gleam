import arc/engine.{Returned}

fn eval_string(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

pub fn a_comparator_sorts_any_length_and_keeps_ties_in_order_test() {
  assert eval_string(
      "var seed = 3, next = n => (seed = (seed * 16807) % 2147483647) % n, wrong = 0;
      for (var n = 0; n < 130; n++) {
        var a = Array.from({ length: n }, (_, i) => ({ k: next(9), i }));
        var b = a.toSorted((x, y) => x.k - y.k);
        a.sort((x, y) => y.k - x.k);
        if (a.length !== n || b.length !== n) wrong++;
        for (var i = 1; i < n; i++) {
          if (b[i - 1].k > b[i].k || a[i - 1].k < a[i].k) wrong++;
          if (b[i - 1].k === b[i].k && b[i - 1].i >= b[i].i) wrong++;
          if (a[i - 1].k === a[i].k && a[i - 1].i >= a[i].i) wrong++;
        }
      }
      wrong + ''",
    )
    == "'0'"
}

pub fn long_arrays_of_numbers_sort_like_short_ones_test() {
  // more than 32,768 numbers are sorted outside the heap. A function that can't be
  // followed gets called instead, for a second opinion
  assert eval_string(
      "var seed = 3, next = n => (seed = (seed * 16807) % 2147483647) % n, wrong = [];
      var count = 0, up = (x, y) => (count++, x - y), down = (x, y) => (count++, y - x);
      var kinds = [() => next(1e6) / 4 - 1e5, () => next(7) * 2 ** 52, i => -i];
      kinds.forEach((kind, k) => {
        var a = Array.from({ length: 32770 + k * 999 }, (_, i) => kind(i));
        var all = a.toSorted((x, y) => x - y), back = a.toSorted((x, y) => y - x);
        var b = k ? all : a.toSorted(up), c = k ? all.toReversed() : a.toSorted(down);
        var sum = a.reduce((x, y) => x + y), before = a.slice(0, 9).join();
        if (!all.every((v, i) => Object.is(v, b[i]) && (i === 0 || all[i - 1] <= v))) wrong.push(k, 'up');
        if (!back.every((v, i) => v === c[i])) wrong.push(k, 'down');
        if (all.length !== a.length || Math.abs(all.reduce((x, y) => x + y) - sum) > 1e-3 * Math.abs(sum)) wrong.push(k, 'sum');
        if (a.slice(0, 9).join() !== before || a.sort((x, y) => x < y ? 1 : -1) !== a || !a.every((v, i) => v === back[i])) wrong.push(k, 'in place');
        a.push(5); if (a.at(-1) !== 5 || a[32768] !== back[32768]) wrong.push(k, 'push');
      });
      wrong.join() + (count > 0)",
    )
    == "'true'"
}

pub fn without_a_comparator_everything_sorts_by_its_text_test() {
  assert eval_string(
      "var a = [10, 9, undefined, 'b', , 1, null, 'B', -1, , { toString: () => '95' }, true];
      var sorted = a.toSorted(), strings = ['b', 'a', 'C', '', 'aa'].sort();
      a.sort();
      [sorted.length, sorted.map(String).join(' '), a.length, Object.keys(a).length, a.map(String).join(' '), strings.join(' ')].join('|')",
    )
    == "'12|-1 1 10 9 95 B b null true undefined undefined undefined|12|10|-1 1 10 9 95 B b null true undefined  | C a aa b'"
}

pub fn typed_arrays_sort_by_number_test() {
  assert eval_string(
      "var show = a => Array.from(a, x => Object.is(x, -0) ? '-0' : String(x)).join(' ');
      [show(new Float64Array([NaN, 2, -0, 0, Infinity, -0, 1.5, -Infinity, NaN, 0]).sort()),
       show(new Float64Array([2.5, 10, -3, 0]).sort()),
       show(new Uint8Array([10, 9, 200, 1]).sort()),
       show(new BigInt64Array([3n, -5n, 1n]).sort()),
       show(new Int16Array([10, 9, 200, 1]).toSorted((a, b) => b - a))].join('|')",
    )
    == "'-Infinity -0 -0 0 0 1.5 2 Infinity NaN NaN|-3 0 2.5 10|1 9 10 200|-5 1 3|200 10 9 1'"
}

pub fn whole_numbers_sort_by_their_digits_test() {
  assert eval_string(
      "const own = [5, 10, 1, 100, 0, -1, -10, -2, 19, 2, 9007199254740991, 900719925474099, -9007199254740991, -900719925474099, 1e15, 1e16, 12345678901234567890, 10, -0],
        by = a => a.map(x => [String(x), x]).sort(([a], [b]) => a < b ? -1 : a > b ? 1 : 0).map(p => p[1]).join();
      const many = Array.from({ length: 9000 }, (_, i) => (i * 7919 % 9001 - 4500) * 10 ** (i % 12)), some = own.filter(x => Math.abs(x) < 1e16);
      [own.toSorted().join() === by(own), some.toSorted().join() === by(some), many.toSorted().join() === by(many), some.sort().join()].join(' ')",
    )
    == "'true true true -1,-10,-2,-900719925474099,-9007199254740991,0,0,1,10,10,100,1000000000000000,19,2,5,900719925474099,9007199254740991'"
}
