//// splice in the middle of long arrays, next to the same steps one element at a time

import arc/engine.{Returned}
import gleam/list

const program =
  "
(start => {
  let seed = start;
  const rnd = n => { seed = (Math.imul(seed, 1664525) + 1013904223) >>> 0; return (seed >>> 8) % n };
  // §23.1.3.31, where a gap stays a gap
  const slowly = (a, at, count, items) => {
    const gone = [], rest = [];
    for (let i = 0; i < count; i++) if (at + i in a) gone[i] = a[at + i];
    gone.length = count;
    const after = a.length - at - count;
    for (let i = 0; i < after; i++) if (at + count + i in a) rest[i] = a[at + count + i];
    a.length = at;
    for (const x of items) a.push(x);
    const from = a.length;
    a.length = from + after;
    for (let i = 0; i < after; i++) if (i in rest) a[from + i] = rest[i];
    return gone;
  };
  const same = (a, b) => {
    if (a.length !== b.length) return false;
    for (let i = 0; i < a.length; i++) if (a[i] !== b[i] || i in a !== i in b) return false;
    return true;
  };
  for (const size of [66, 80, 255, 256, 257, 600, 4094, 4096]) {
    for (const gaps of [false, true]) {
      const a = [];
      for (let i = 0; i < size; i++) if (gaps && i % 17 === 3) a.length++; else a.push(i);
      const b = a.slice();
      for (let k = 0; k < 12; k++) {
        const at = rnd(a.length), count = Math.min(rnd(6), a.length - at);
        const items = Array.from({ length: rnd(6) }, (_, i) => 'n' + k + i);
        const gone = a.splice(at, count, ...items), slow = slowly(b, at, count, items);
        if (!same(gone, slow)) return 'gone ' + [size, gaps, k, at, count, items.length];
        if (!same(a, b)) return 'kept ' + [size, gaps, k, at, count, items.length];
        a.push(k); b.push(k);
        if (k % 3 === 0) { a.pop(); b.pop() }
      }
    }
  }
  return 'same';
})"

pub fn splice_moves_what_comes_after_test() {
  use seed <- list.each(["1", "2", "3"])
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(engine.new(), program <> "(" <> seed <> ")")
  assert engine.inspect(eng, value) == "'same'"
}

// a gap has to be filled with what a prototype has there
pub fn splice_reads_gaps_from_prototypes_test() {
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(
      engine.new(),
      "const a = Array.from({ length: 600 }, (_, i) => i);
       delete a[500];
       Array.prototype[500] = 'above';
       a.splice(10, 0, 'new');
       const out = [a.length, a[10], a[501], Object.hasOwn(a, 501), Object.hasOwn(a, 500), a[500]];
       delete Array.prototype[500];
       out.join()",
    )
  assert engine.inspect(eng, value) == "'601,new,above,true,true,499'"
}
