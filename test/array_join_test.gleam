//// long arrays are joined a piece at a time

import arc/engine.{Returned}

fn eval(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

pub fn long_arrays_join_like_short_ones_test() {
  assert eval(
      "const wrong = [], makers = [i => i, i => i / 2, i => 'k' + i, i => '\u{e9}' + i, i => [null, undefined, true, 1n, NaN][i % 5], i => 'x'.repeat(i % 300)];
      for (const n of [1024, 1025, 1536, 2100]) for (const [k, make] of makers.entries()) for (const sep of [',', '', '\u{fc}', 'and']) {
        const a = Array.from({ length: n }, (_, i) => make(i));
        let want = '';
        for (let i = 0; i < n; i++) want += (i ? sep : '') + (a[i] ?? '');
        if (a.join(sep) !== want || a.join(sep).length !== want.length) wrong.push(n + '/' + k + sep);
      }
      wrong.join()",
    )
    == "''"
}

pub fn holes_and_objects_late_in_a_long_array_test() {
  assert eval(
      "const a = Array.from({ length: 3000 }, (_, i) => i), log = [];
      a[1700] = { toString() { log.push('first'); a.length = 2000; return 'cut' } };
      a[1800] = { toString() { log.push('second'); return 'S' } };
      delete a[1750];
      Array.prototype[1750] = 'far';
      const parts = a.join().split(',');
      delete Array.prototype[1750];
      const shifted = Array.from({ length: 2000 }, (_, i) => i);
      shifted.shift();
      [parts.length, parts[1699], parts[1700], parts[1750], parts[1800], parts[1999], parts[2000] === '', log, shifted.join('-').length, shifted.join('-').slice(0, 9)].join('|')",
    )
    == "'3000|1699|cut|far|S|1999|true|first,second|8887|1-2-3-4-5'"
}

pub fn too_long_to_join_test() {
  assert eval(
      "try { new Array(3000).fill('x'.repeat(1e5)).join().length } catch (e) { e.name + ': ' + e.message }",
    )
    == "'RangeError: Invalid string length'"
}
