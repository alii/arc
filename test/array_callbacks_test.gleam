//// The array methods that take a callback, when the callback changes the array that
//// is being walked.

import arc/engine.{Returned}
import gleam/int
import gleam/list

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const made =
  "
  function seen(method, a, act, answer) {
    const log = [];
    const out = Array.prototype[method].call(a, (e, i) => {
      log.push(i + ':' + e);
      if (i === 3) act(a);
      return answer(e, i);
    });
    return [log.join(), out];
  }
  const numbers = n => Array.from({ length: n }, (_, i) => i);
  const methods = ['map', 'filter', 'forEach', 'some', 'every', 'find', 'findLastIndex'];
  // what the callbacks saw, once if all saw the same, and what map and filter made
  function all(make, act) {
    const runs = methods.map(m =>
      seen(m, make(), act, e => m === 'every' || m === 'filter' && e % 2));
    return [...new Set(runs.map(r => r[0])), runs[0][1], runs[1][1]].join(' / ');
  }
"

pub fn writes_ahead_of_the_walk_test() {
  assert result(
      made <> "all(() => numbers(6), a => { a[4] = 'new'; a[2] = 'old'; })",
    )
    == "'0:0,1:1,2:2,3:3,4:new,5:5 / 5:5,4:4,3:3,2:old,1:1,0:0 / false,false,false,false,false,false / 1,3,5'"
  assert result(
      made
      <> "seen('map', numbers(40), a => { a[20] = 'x'; a[35] = 'y'; }, e => e)[1].slice(20).join()",
    )
    == "'x,21,22,23,24,25,26,27,28,29,30,31,32,33,34,y,36,37,38,39'"
}

pub fn length_changes_during_the_walk_test() {
  assert result(made <> "all(() => numbers(6), a => { a.length = 5; })")
    == "'0:0,1:1,2:2,3:3,4:4 / 0:0,1:1,2:2,3:3,4:4,5:undefined / 5:5,4:4,3:3,2:2,1:1,0:0 / false,false,false,false,false, / 1,3'"
  assert result(made <> "all(() => numbers(6), a => { a.push('more'); })")
    == "'0:0,1:1,2:2,3:3,4:4,5:5 / 5:5,4:4,3:3,2:2,1:1,0:0 / false,false,false,false,false,false / 1,3,5'"
  assert result(made <> "all(() => numbers(6), a => { a.shift(); })")
    == "'0:0,1:1,2:2,3:3,4:5 / 0:0,1:1,2:2,3:3,4:5,5:undefined / 5:5,4:4,3:3,2:3,1:2,0:1 / false,false,false,false,false, / 1,3,5'"
  assert result(made <> "all(() => numbers(6), a => { a.unshift('first'); })")
    == "'0:0,1:1,2:2,3:3,4:3,5:4 / 5:5,4:4,3:3,2:1,1:0,0:first / false,false,false,false,false,false / 1,3,3'"
  assert result(made <> "all(() => numbers(6), a => { a.splice(1, 3); })")
    == "'0:0,1:1,2:2,3:3 / 0:0,1:1,2:2,3:3,4:undefined,5:undefined / 5:5,4:4,3:3,2:5,1:4,0:0 / false,false,false,false,, / 1,3'"
}

pub fn holes_and_what_they_inherit_test() {
  assert result(
      made <> "all(() => [0, , 2, 3, , 5], a => { Array.prototype[4] = 'far'; })
  + delete Array.prototype[4]",
    )
    == "'0:0,2:2,3:3,4:far,5:5 / 0:0,1:undefined,2:2,3:3,4:far,5:5 / 5:5,4:far,3:3,2:2,1:undefined,0:0 / false,,false,false,false,false / 3,5true'"
  assert result(made <> "all(() => numbers(6), a => { delete a[4]; })")
    == "'0:0,1:1,2:2,3:3,5:5 / 0:0,1:1,2:2,3:3,4:undefined,5:5 / 5:5,4:4,3:3,2:2,1:1,0:0 / false,false,false,false,,false / 1,3,5'"
}

pub fn accessors_that_appear_during_the_walk_test() {
  assert result(made <> "all(() => numbers(6), a => {
      Object.defineProperty(a, 5, { get: () => 'got', configurable: true });
    })") == "'0:0,1:1,2:2,3:3,4:4,5:got / 5:5,4:4,3:3,2:2,1:1,0:0 / false,false,false,false,false,false / 1,3'"
  assert result(made <> "all(() => numbers(6), a => { Object.freeze(a); })")
    == "'0:0,1:1,2:2,3:3,4:4,5:5 / 5:5,4:4,3:3,2:2,1:1,0:0 / false,false,false,false,false,false / 1,3,5'"
}

pub fn array_likes_test() {
  assert result(
      made
      <> "all(() => (function () { return arguments; })(0, 1, 2, 3, 4), a => { a[4] = 'new'; })",
    )
    == "'0:0,1:1,2:2,3:3,4:new / 4:4,3:3,2:2,1:1,0:0 / false,false,false,false,false / 1,3'"
  assert result(
      made
      <> "all(() => ({ length: 5, 0: 'a', 3: 'd', 4: 'e' }), a => { a[4] = 'new'; })",
    )
    == "'0:a,3:d,4:new / 0:a,1:undefined,2:undefined,3:d,4:new / 4:e,3:d,2:undefined,1:undefined,0:a / false,,,false,false / '"
  assert result(
      made
      <> "all(() => Object.assign(numbers(5), { name: 1 }), a => { a[4] = 'new'; })",
    )
    == "'0:0,1:1,2:2,3:3,4:new / 4:4,3:3,2:2,1:1,0:0 / false,false,false,false,false / 1,3'"
  assert result(made <> "all(() => 'hello', () => 0)")
    == "'0:h,1:e,2:l,3:l,4:o / 4:o,3:l,2:l,1:e,0:h / false,false,false,false,false / '"
}

pub fn reduce_during_changes_test() {
  assert result(
      made
      <> "['reduce', 'reduceRight'].map(m => numbers(40)[m]((p, e, i, a) => {
      if (i === 20) { a[21] = 'up'; a[19] = 'down'; a.length = 30; }
      return p + ',' + e;
    })).join(' ')",
    )
    == "'0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,up,22,23,24,25,26,27,28,29 39,38,37,36,35,34,33,32,31,30,29,28,27,26,25,24,23,22,21,20,down,18,17,16,15,14,13,12,11,10,9,8,7,6,5,4,3,2,1,0'"
  assert result(
      made
      <> "['reduce', 'reduceRight'].map(m => [, 1, , 2, ,][m]((p, e, i) => p + ',' + e + '@' + i, 's')).join(' ')",
    )
    == "'s,1@1,2@3 s,2@3,1@1'"
}

pub fn throws_leave_the_walk_test() {
  assert result(made <> "let last, made = '';
  for (const m of methods) {
    try { numbers(40)[m](e => { last = e; if (e === 20) throw m; return m === 'every'; }); }
    catch (e) { last += e; }
    made += last + ' ';
  }
  made") == "'20map 20filter 20forEach 20some 20every 20find 20findLastIndex '"
}

@external(erlang, "rt_helpers_ffi", "reductions")
fn reductions(run: fn() -> a) -> Int

/// long arrays are walked in stretches, and a function new to them is looked at
/// again on the way
pub fn long_walks_go_like_a_plain_loop_test() {
  assert result(
      "
      const acts = [() => {}, a => { a.push({ v: 1 }) }, a => { a.length = a.length >> 1 },
        a => { a[a.length - 1] = { v: 5 } }, a => { delete a[a.length - 2] }, a => { a.shift() }];
      const loops = {
        map(a, f) { const n = a.length, r = new Array(n); for (let i = 0; i < n; i++) if (i in a) r[i] = f(a[i], i); return r },
        filter(a, f) { const n = a.length, r = []; for (let i = 0; i < n; i++) if (i in a) { const v = a[i]; if (f(v, i)) r.push(v) } return r },
        find(a, f) { const n = a.length; for (let i = 0; i < n; i++) { const v = a[i]; if (f(v, i)) return v } },
        forEach(a, f) { const n = a.length; for (let i = 0; i < n; i++) if (i in a) f(a[i], i) },
      };
      const wrong = [];
      for (const n of [1, 9, 10, 11, 257, 266, 1000])
        for (const at of [0, 1, 9, 10, 255, 265, 520])
          for (const act of acts)
            for (const m in loops) {
              const go = walk => {
                let sum = 0;
                const a = Array.from({ length: n }, (_, i) => ({ v: i }));
                const r = walk(a, (x, i) => {
                  if (i === at) act(a);
                  sum += x ? x.v : 0.5;
                  return m === 'map' ? { w: x && x.v } : m === 'find' ? i > 700 : sum % 3;
                });
                return JSON.stringify([sum, r, a]);
              };
              if (go(loops[m]) !== go((a, f) => a[m](f))) wrong.push([n, at, acts.indexOf(act), m]);
            }
      wrong.join('; ')",
    )
    == "''"
}

/// the code that a function gets after its first calls is used for the rest of the walk
pub fn a_walk_costs_the_same_with_a_new_function_test() {
  let cost = fn(body) {
    let source =
      "(() => { const a = Array.from({ length: 20000 }, (_, i) => ({ v: i, w: 1 }));
         const m = new Set(a); let n = 0; "
      <> body
      <> " })()"
    let once = fn() {
      use <- reductions
      let assert Ok(#(Returned(..), _)) = engine.eval(engine.new(), source)
    }
    // collections fall differently each time, more so on a busy machine, and count too
    int.min(once(), int.min(once(), once()))
  }
  let _loads_what_it_needs = cost("")
  let made = cost("")
  use #(before, walk) <- list.each([
    #("x => x.v", "a.map(f)"),
    #("x => x.v > 5", "a.filter(f)"),
    #("(s, x) => s + x.w", "a.reduce(f, 0)"),
    #("x => { n += x.v }", "a.forEach(f)"),
    #("x => x.v < 0", "a.some(f)"),
    #("x => { n += x.v }", "m.forEach(f)"),
  ])
  let new = cost("const f = " <> before <> "; " <> walk) - made
  let known =
    cost(
      "const f = "
      <> before
      <> "; for (let i = 0; i < 20; i++) f(a[i], a[i]); "
      <> walk,
    )
    - made
  assert new < known + known / 4
}

// only the find methods ask about what isn't there
pub fn a_hole_at_the_start_test() {
  assert result(
      "const out = [];
       for (const a of [[, 1], Object.assign([], { 1: 3, 300: 4 })])
         for (const m of ['find', 'findIndex', 'some', 'map']) {
           const seen = [];
           a[m](function (v, i) { if (seen.length < 3) seen.push(v + '@' + i); });
           out.push(seen.join());
         }
       out.join(' ')",
    )
    == "'undefined@0,1@1 undefined@0,1@1 1@1 1@1 undefined@0,3@1,undefined@2 undefined@0,3@1,undefined@2 3@1,4@300 3@1,4@300'"
}

pub fn typed_arrays_that_change_during_the_walk_test() {
  let made =
    "
    const seen = (T, n, act, method = 'forEach') => {
      const a = T.from({ length: n }, (_, i) => i), log = [];
      a[method]((v, i) => { log.push(v); act(a, i); });
      return log.join();
    };
  "
  assert result(
      made <> "seen(Uint8Array, 20, (a, i) => { a[i + 2] = 100 + i; })",
    )
    == "'0,1,100,101,102,103,104,105,106,107,108,109,110,111,112,113,114,115,116,117'"
  assert result(
      made
      <> "seen(Int16Array, 20, (a, i) => { if (i === 15) a[3] = -1; if (i === 4) a[18] = -2; }, 'findLast') + ' ' +
      seen(Float64Array, 20, (a, i) => { if (i === 3) new Uint8Array(a.buffer).fill(0, 32); })",
    )
    == "'19,18,17,16,15,14,13,12,11,10,9,8,7,6,5,4,-1,2,1,0 0,1,2,3,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0'"
  assert result(
      "const buffer = new ArrayBuffer(40, { maxByteLength: 80 }), a = new Uint16Array(buffer), log = [];
      a.fill(7); a.forEach((v, i) => { log.push(v); if (i === 2) buffer.resize(10); if (i === 7) buffer.resize(20); }); log.join()",
    )
    == "'7,7,7,7,7,,,,0,0,,,,,,,,,,'"
  assert result(
      "const f = Float32Array.of(1.5, NaN, -Infinity, -0, Infinity, 2); [f.reduce((t, v) => t + '|' + (Object.is(v, -0) ? '-0' : v), ''), f.map(v => v * 2).join(), f.filter(v => v !== v).length].join()",
    )
    == "'|1.5|NaN|-Infinity|-0|Infinity|2,3,NaN,-Infinity,0,Infinity,4,1'"
}
