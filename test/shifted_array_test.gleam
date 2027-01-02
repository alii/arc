import arc/engine.{Returned}
import gleam/int
import gleam/list

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

// a long array whose first elements are gone is kept from some slot on. Every method is
// checked against what it does with an array made afresh
pub fn methods_of_arrays_without_their_first_elements_test() {
  assert run(
      "
  function long(n) { var a = []; for (var i = 0; i < n; i++) a.push(i * 3 % 101); return a; }
  function shown(v) { return JSON.stringify(v) + (Array.isArray(v) ? v.length : ''); }
  var used = {
    reverse: a => a.reverse(), fill: a => a.fill(7), fillPart: a => a.fill(7, 2, 9),
    forIn: a => { var r = []; for (var k in a) r.push(k); return r; },
    forOf: a => { var r = []; for (var v of a) r.push(v); return r; },
    forInWithout: a => { var r = []; for (var k in a) { r.push(k); delete a[+k + 2]; } return r; },
    forOfShifting: a => { var r = []; for (var v of a) { r.push(v); a.shift(); } return r; },
    eachPopping: a => { var r = []; a.forEach((v, i) => { r.push(v, i); a.pop(); }); return r; },
    map: a => a.map((v, i) => v - i), filter: a => a.filter(v => v & 1),
    reduce: a => a.reduce((s, v) => s + v), some: a => a.some(v => v > 99),
    find: a => a.findIndex(v => v > 99), flatMap: a => a.flatMap(v => [v, v]),
    keys: a => Object.keys(a), values: a => Object.values(a), entries: a => Object.entries(a),
    names: a => Object.getOwnPropertyNames(a),
    apply: a => Math.max.apply(null, a) + (function () { return arguments.length; }).apply(null, a),
    spread: a => [...a, 1].concat([...a]), from: a => Array.from(a), concat: a => a.concat(a, 1),
    at: a => [a.at(0), a.at(-1), a.at(a.length), a.at(-a.length), a.at(-a.length - 1)],
    slice: a => [a.slice(), a.slice(1, 4), a.slice(-3), a.slice(5, 2)], flat: a => a.flat(),
    pop: a => { var r = []; while (a.length) r.push(a.pop()); a.push(1, 2); return r.concat(a); },
    push: a => { a.push('x'); a.push('y', 'z'); return a; }, toSpliced: a => a.toSpliced(1, 2, 'x'),
    hole: a => { delete a[3]; return [a.reverse(), a.splice(a.length - 5, 3), 3 in a, a.map(v => v)]; },
  };
  var wrong = [];
  for (var size of [65, 70, 81, 300, 1000]) for (var how of Object.keys(used)) {
    for (var gone of [1, 2, 16, 17, 40]) {
      var kept = long(size).slice(gone), a = long(size), b = long(size), c = kept.slice();
      for (var i = 0; i < gone; i++) a.shift();
      b.splice(0, 2); b.unshift(0, 3); b.splice(1, gone); b[0] = kept[0]; kept.shift(); b.shift();
      a.shift(); c.shift();
      var expected = shown(used[how](c));
      if (shown(used[how](a)) !== expected || shown(a) !== shown(c)) wrong.push([how, size, gone, 'a']);
      if (shown(used[how](b)) !== expected || shown(b) !== shown(c)) wrong.push([how, size, gone, 'b']);
    }
  }
  wrong.join(' ')
  ",
    )
    == "''"
}

// what is kept of a frozen one, or of one with a name or an inherited index
pub fn arrays_without_their_first_elements_that_are_not_plain_test() {
  assert run(
      "
  function long() { var a = []; for (var i = 0; i < 100; i++) a.push(i); a.shift(); a.splice(1, 1); return a; }
  var out = [], a = Object.freeze(long());
  for (var f of [a => a.reverse(), a => a.fill(1), a => a.pop(), a => a.push(1), a => a.splice(1, 1)])
    try { f(a); out.push('done'); } catch (e) { out.push(e.name); }
  out.push(a.length, a[1], [...a].length, a.slice(0, 2));
  var b = long(); b.name = 'b'; b.reverse(); out.push(b.name, b[0], b.at(-1), Object.keys(b).length);
  var c = long(); delete c[2]; Array.prototype[2] = 'up';
  out.push([...c][2], c.slice(1, 4), c.at(2), c.splice(1, 2)); var d = c.reverse(); delete Array.prototype[2];
  out.push(d.length, 2 in d);
  out.join()
  ",
    )
    == "'TypeError,TypeError,TypeError,TypeError,TypeError,98,3,98,1,3,b,99,1,99,up,3,up,5,up,3,up,96,true'"
}

@external(erlang, "rt_helpers_ffi", "reductions")
fn reductions(run: fn() -> a) -> Int

fn cost(setup: String, loop: String) -> Int {
  let eng = engine.new()
  let assert Ok(#(Returned(_), eng)) = engine.eval(eng, setup)
  let assert Ok(#(Returned(_), eng)) = engine.eval(eng, loop)
  // some of them have a collection, which walks the whole array
  let #(_, costs) = {
    use eng, loop <- list.map_fold(list.repeat(loop, 4), eng)
    let assert Ok(#(Returned(_), later)) = engine.eval(eng, loop)
    #(later, reductions(fn() { engine.eval(eng, loop) }))
  }
  list.fold(costs, 1_000_000_000, int.min)
}

// the few elements in front move instead of all the others
pub fn splice_near_the_front_costs_the_same_at_any_length_test() {
  let of = fn(size) {
    cost(
      "var a = []; for (var i = 0; i < " <> size <> "; i++) a.push(i);",
      "for (var i = 0; i < 200; i++) { a.splice(2, 1); a.push(i); }",
    )
  }
  assert of("64000") < 3 * of("1000")
}
