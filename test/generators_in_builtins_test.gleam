//// What built-ins get from a generator. What it has to be comes from Node

import arc/engine.{Returned}
import arc/host
import arc/rt/gc as rt_gc
import gleam/list

fn assert_gives(source: String, expected: String) -> Nil {
  // collecting often finds what was let go of too soon
  use threshold <- list.each([64, 30_000])
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(collecting_every(threshold), source)
  assert engine.inspect(eng, value) == "'" <> expected <> "'"
}

fn collecting_every(threshold: Int) -> engine.Engine(Nil) {
  let #(Nil, eng) = {
    use ctx <- engine.with_context(engine.new())
    #(
      Nil,
      host.Context(..ctx, agent: rt_gc.set_threshold(ctx.agent, threshold)),
    )
  }
  eng
}

pub fn what_they_give_test() {
  assert_gives(
    "const from = function* (n) { for (let i = 0; i < n; i++) yield i % 7; };
     const pairs = function* (n) { for (let i = 0; i < n; i++) yield ['k' + i % 5, { i }]; };
     [[...new Set(from(20))].join(), Array.from(from(9)).join(), Array.from(from(4), (x, i) => x * i).join(),
      new Uint8Array(from(5)).join(), Uint8Array.from(from(5)).join(), [...new Map(pairs(12))].map(([k, v]) => k + v.i).join(),
      JSON.stringify(Object.fromEntries(pairs(7))), new Set(from(0)).size, Array.from(from(0)).length,
      new Set(from(100000)).size, Array.from(from(100000)).reduce((a, b) => a + b)].join(' ')",
    "0,1,2,3,4,5,6 0,1,2,3,4,5,6,0,1 0,1,4,9 0,1,2,3,4 0,1,2,3,4 k010,k111,k27,k38,k49 {\"k0\":{\"i\":5},\"k1\":{\"i\":6},\"k2\":{\"i\":2},\"k3\":{\"i\":3},\"k4\":{\"i\":4}} 0 0 7 299995",
  )
}

pub fn zero_and_nan_test() {
  assert_gives(
    "const all = [...new Set((function* () { yield -0; yield NaN; yield 0; yield NaN; yield '0'; })())];
     all.map(x => Object.is(x, -0) ? '-0' : typeof x + x).join()",
    "number0,numberNaN,string0",
  )
}

pub fn handed_on_test() {
  assert_gives(
    "function* inner() { yield 1; const got = yield 2; return [got]; }
     function* outer() { yield 0; const r = yield* inner(); yield r.length; yield* [5, 6]; yield* 'ab'; yield* new Set([7]); return 9; }
     [[...new Set(outer())].join(), Array.from(outer()).join(), Array.from(outer(), x => x + '.').join()].join(' ')",
    "0,1,2,5,6,a,b,7 0,1,2,1,5,6,a,b,7 0.,1.,2.,1.,5.,6.,a.,b.,7.",
  )
}

pub fn a_throw_test() {
  assert_gives(
    "const log = [];
     const g = () => { const it = (function* () { try { yield 1; yield 2; throw 'no'; } finally { log.push('left'); } })(); log.push(it); return it; };
     for (const f of [x => new Set(x), x => Array.from(x), x => Array.from(x, y => y), x => new Map(x), x => new Uint8Array(x), x => Object.fromEntries(x), x => new WeakSet(x)]) {
       try { f(g()); log.push('fine'); } catch (e) { log.push(e === 'no' ? e : e.name); }
     }
     log.map(x => typeof x == 'string' ? x : JSON.stringify(x.next())).join(' ')",
    "{\"done\":true} left no {\"done\":true} left no {\"done\":true} left no {\"done\":true} left TypeError {\"done\":true} left no {\"done\":true} left TypeError {\"done\":true} left TypeError",
  )
}

pub fn one_that_runs_itself_test() {
  assert_gives(
    "let it;
     function* again(f) { yield 1; yield f(it); }
     [x => new Set(x), x => Array.from(x), x => new Map(x)].map(f => {
       it = again(f);
       try { f(it); return 'fine'; } catch (e) { return e.name + ' ' + it.next().done; }
     }).join()",
    "TypeError true,TypeError true,TypeError true",
  )
}

pub fn add_and_next_are_looked_up_once_test() {
  assert_gives(
    "const proto = Object.getPrototypeOf(function* () {}.prototype), next = proto.next, add = Set.prototype.add;
     const out = [];
     function* changing(change) { yield 1; change(); yield 2; yield 3; }
     const s1 = new Set(changing(() => { Set.prototype.add = function (x) { return add.call(this, -x); }; }));
     const s2 = new Set(changing(() => {}));
     Set.prototype.add = add;
     const s3 = new Set(changing(() => { proto.next = () => ({ done: true }); }));
     const a4 = Array.from(changing(() => {}));
     proto.next = next;
     const own = changing(() => {});
     own.next = () => ({ done: out.length > 2, value: out.push(0) });
     const s5 = new Set(own);
     [s1, s2, s3, a4, s5].map(x => [...x].join()).join(' ')",
    "1,2,3 -1,-2,-3 1,2,3  1,2,3",
  )
}

pub fn a_subclass_test() {
  assert_gives(
    "class Loud extends Set { add(x) { return super.add(x + '!'); } }
     class Quiet extends Set { constructor(x) { super(x); this.n = this.size; } }
     [[...new Loud((function* () { yield 1; yield 2; })())].join(), new Quiet((function* () { yield 1; yield 2; })()).n].join(' ')",
    "1!,2! 2",
  )
}

pub fn what_they_hold_test() {
  assert_gives(
    "function* made(n) { let last; for (let i = 0; i < n; i++) { const o = { i, last }; last = [o]; yield o; if (i % 3 == 0) last = null; } }
     const depth = o => { let d = 0; for (; o.last; o = o.last[0]) d++; return d; };
     const check = all => { let sum = 0, i = 0; for (const o of all) { if (o.i !== i++) return 'wrong at ' + i; sum += depth(o); } return i + ':' + sum; };
     [new Set(made(9000)), Array.from(made(9000)), Array.from(made(9000), o => o), new Map(Array.from(made(9000), o => [o, 1])).keys(),
      new Map((function* () { for (const o of made(9000)) yield [o.i, o]; })()).values()].map(check).join(' ')",
    "9000:8998 9000:8998 9000:8998 9000:8998 9000:8998",
  )
}

pub fn steps_before_and_after_test() {
  assert_gives(
    "const g = (function* () { let got = []; try { for (let i = 0; i < 6; i++) got.push(yield i); } finally { got.push('end'); } return got.length; })();
     const first = [g.next('a').value, g.next('b').value].join();
     [first, Array.from(g).join(), JSON.stringify(g.next()), [...new Set(g)].length].join(' ')",
    "0,1 2,3,4,5 {\"done\":true} 0",
  )
}
