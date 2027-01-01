//// what a call was given is let go of once the function has put something else
//// in the parameter, however long it runs on

import arc/engine
import arc/rt/call as rt_call
import arc/rt/gc as rt_gc
import arc/rt/types.{mk_int, mk_undefined}
import gleam/list
import rt_helpers

const cells = 20_000

// how many cells are left when `run` is about to end
fn left(source: String) -> Int {
  let list =
    "function list(n) { let l = null; for (let i = 0; i < n; i++) l = { next: l }; return l; }
     function work(n) { let s = 0; for (let i = 0; i < n; i++) s += [i].length; return s; }"
  let assert Ok(#(_, eng)) = engine.eval(engine.new(), list <> source)
  let st =
    rt_gc.collect(engine.agent(eng), []) |> rt_gc.set_threshold(threshold)
  let before = rt_gc.stats(st).live_count
  let #(f, st) = rt_helpers.global(st, "run")
  let assert #(rt_call.NormalCompletion(_), st) =
    rt_call.try_call(st, f, mk_undefined(), [mk_int(cells), mk_int(120_000)])
  rt_gc.stats(st).live_count - before
}

const threshold = 256

pub fn a_parameter_given_a_new_value_test() {
  use f <- list.each([
    "function f(l, n) { l = null; return work(n); }",
    "const f = (l, n) => { l = null; return work(n); };",
    "function f(l, n) { l = null; return [1].map(() => work(n))[0]; }",
    "function f(l, n, more) { while (l) l = l.next; more = more || 1; return work(n); }",
    "function f(l, n) { l = null; n = n + 1; return work(n); }",
    "class F { static m(l, n) { l = null; return work(n); } } const f = F.m;",
    "function f(l, n) { this.l = l; l = null; this.l = 0; return work(n); }
     f = f.bind({});",
  ])
  assert left(f <> "function run(k, n) { return f(list(k), n); }") < 1000
}

// what still asks for the arguments has them
pub fn arguments_are_there_for_who_reads_them_test() {
  let assert Ok(#(engine.Returned(value), eng)) =
    engine.eval(
      engine.new(),
      "const h = x => x;
       const fs = {
         rest(a, ...r) { a = h(0); return [a, r]; },
         args(a, b) { 'use strict'; a = h(0); return [a, ...arguments]; },
         sloppy(a, b) { const x = h(arguments.length); return [x, arguments[1]]; },
         pass(a, b) { a = h(5); return fs.rest.apply(this, arguments); },
         late(a, b) { a = h(1); return (() => [a, arguments[0], arguments.length])(); },
         optional(a, b) { b = b || h(7); return [a, b]; },
         named(a, b, c) { b = h(b) + 1; return [a, b, c]; },
         both(a, b) { a = h(b); b = h(a); return [a, b]; },
         five(a, b, c, d, e) { c = h(9); return [a, b, c, d, e]; },
       };
       class B { constructor(...a) { this.a = a; } }
       class D extends B {}
       const out = [];
       for (let i = 0; i < 12; i++) {
         const round = [];
         for (const k in fs) round.push(k, fs[k](), fs[k](1), fs[k](1, 2), fs[k](1, 2, 3, 4));
         round.push(new D(1, 2).a);
         out.push(JSON.stringify(round));
       }
       new Set(out).size + ' ' + out[0]",
    )
  assert engine.inspect(eng, value)
    == "'1 [\"rest\",[0,[]],[0,[]],[0,[2]],[0,[2,3,4]],\"args\",[0],[0,1],[0,1,2],[0,1,2,3,4],\"sloppy\",[0,null],[1,null],[2,2],[4,2],\"pass\",[0,[]],[0,[]],[0,[2]],[0,[2,3,4]],\"late\",[1,null,0],[1,1,1],[1,1,2],[1,1,4],\"optional\",[null,7],[1,7],[1,2],[1,2],\"named\",[null,null,null],[1,null,null],[1,3,null],[1,3,3],\"both\",[null,null],[null,null],[2,2],[2,2],\"five\",[null,null,9,null,null],[1,null,9,null,null],[1,2,9,null,null],[1,2,9,4,null],[1,2]]'"
}
