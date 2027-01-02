import arc/engine.{Returned}

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

// a splice of a long array leaves what is before it where it is. Each is checked
// against an array that is built again by a plain loop
pub fn splices_of_long_arrays_test() {
  assert run(
      "
  var seed = 11;
  function rnd(n) { seed = Math.imul(seed, 1664525) + 1013904223 | 0; return (seed >>> 8) % n; }
  function rebuilt(a, start, removed, items) {
    var out = [];
    for (var i = 0; i < start; i++) if (i in a) out[i] = a[i];
    for (var j = 0; j < items.length; j++) out[start + j] = items[j];
    for (var k = start + removed; k < a.length; k++)
      if (k in a) out[k - removed + items.length] = a[k];
    out.length = a.length - removed + items.length;
    return out;
  }
  function same(a, b) {
    if (a.length !== b.length) return false;
    for (var i = 0; i < b.length; i++) if ((i in a) !== (i in b) || a[i] !== b[i]) return false;
    return true;
  }
  var wrong = [], sizes = [66, 80, 81, 255, 256, 257, 300, 1000, 4096, 4100];
  for (var size of sizes) for (var shifted = 0; shifted < 2; shifted++) {
    var a = [], b = [];
    for (var i = 0; i < size; i++) { a.push(i); if (!shifted || i > 2) b.push(i); }
    if (shifted) { a.shift(); a.shift(); a.shift(); }
    for (var step = 0; step < (size > 999 ? 12 : 40); step++) {
      var at = [rnd(a.length + 1), a.length - rnd(9), rnd(5), rnd(a.length) >> 4 << 4][rnd(4)];
      var n = Math.min(a.length - at, [0, 1, 1, 3, 16, rnd(30)][rnd(6)]), items = [];
      for (var i = [0, 1, 1, 2, 4, 16, 40][rnd(7)]; i; i--) items.push('v' + step + i);
      var gone = a.splice(at, n, ...items), c = b.slice(at, at + n);
      b = rebuilt(b, at, n, items);
      if (!same(gone, c) || !same(a, b)) { wrong.push([size, step, at, n, items.length]); break; }
      if (step % 3 == 0) { a.push(step); b[b.length] = step; }
      if (step % 5 == 0) { at = rnd(a.length); delete a[at]; delete b[at]; }
      if (step % 7 == 0) { at = rnd(a.length); a[at] = b[at] = -step; }
      if (step % 11 == 0) b.length = a.length -= 3;
    }
    if (!same(a, b) || a.join() !== b.join()) wrong.push(size);
  }
  var few = [1, 2, 3]; few.length = 100000;
  few.splice(99990, 1, 'x'); few.splice(50, 2);
  wrong.push(few.length, few[2], few[99988], Object.keys(few).join(' '));
  wrong.join()
  ",
    )
    == "'99998,3,x,0 1 2 99988'"
}
