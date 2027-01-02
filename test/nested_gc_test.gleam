//// collections by code that a builtin, a job or the host waits for

import arc/engine
import arc/rt/call as rt_call
import arc/rt/gc as rt_gc
import arc/rt/types.{
  type Agent, type JsVal, KHandle, classify, mk_int, mk_undefined,
}
import gleam/int
import gleam/list
import rt_helpers

@external(erlang, "rt_helpers_ffi", "reductions")
fn reductions(run: fn() -> a) -> Int

const threshold = 256

// cells a run may leave behind: what it waits for, and a few collections' worth
const bound = 6000

fn load(source: String) -> Agent {
  let assert Ok(#(_, eng)) = engine.eval(engine.new(), source)
  rt_gc.collect(engine.agent(eng), [])
  |> rt_gc.set_threshold(threshold)
}

fn run(st: Agent, name: String, args: List(JsVal)) -> #(JsVal, Agent) {
  let #(f, st) = rt_helpers.global(st, name)
  let assert #(rt_call.NormalCompletion(v), st) =
    rt_call.try_call(st, f, mk_undefined(), args)
  #(v, st)
}

fn grown(source: String) -> Int {
  let st = load(source)
  let before = rt_gc.stats(st).live_count
  let #(v, st) = run(st, "run", [mk_int(40_000)])
  let assert types.KNum(_) = classify(v)
  rt_gc.stats(st).live_count - before
}

pub fn a_call_from_the_host_frees_its_garbage_test() {
  assert grown(
      "function run(n) { let s = 0; for (let i = 0; i < n; i++) s += [i].length; return s; }",
    )
    < bound
}

pub fn a_callback_frees_its_garbage_test() {
  assert grown(
      "function run(n) {
         let s = 0;
         [1, 2].forEach(() => { for (let i = 0; i < n / 2; i++) s += [i].length; });
         return s;
       }",
    )
    < bound
}

// a thousand cells are too few to collect for, unless they are this big
pub fn a_callback_frees_big_arrays_and_buffers_test() {
  use big <- list.each(["new Array(5000).fill(i)", "bytes.slice()"])
  assert grown("const bytes = new Uint8Array(50000);
       function run(n) {
         let s = 0;
         [1].forEach(() => { for (let i = 0; i < n / 40; i++) s += " <> big <> ".length; });
         return s;
       }") < 300
}

pub fn a_generator_frees_its_garbage_test() {
  assert grown(
      "function* g(n) { let s = 0; for (let i = 0; i < n; i++) { s += [i].length; if (i % 9000 === 0) yield s; } }
       function run(n) { let t = 0; for (const v of g(n)) t += v; return t; }",
    )
    < bound
}

pub fn an_async_function_frees_its_garbage_test() {
  assert grown(
      "async function f(n) { for (let i = 0; i < n; i++) [i]; }
       function run(n) { f(n); return 1; }",
    )
    < bound
}

pub fn what_grew_old_in_a_nested_run_is_freed_too_test() {
  assert grown(
      "function run(n) {
         let s = 0;
         for (let i = 0; i < 20; i++) {
           let list = null;
           for (let j = 0; j < n / 20; j++) list = { list };
           while (list) { s++; list = list.list; }
         }
         return s;
       }",
    )
    < bound + 4000
}

// each callback ends with little to collect, and what it left grew old in it
pub fn what_callbacks_leave_behind_is_freed_by_the_run_around_them_test() {
  assert grown(
      "function part(k) { let list = null; for (let j = 0; j < k; j++) list = { list }; return 1; }
       function run(n) {
         let s = 0;
         for (let i = 0; i < 8; i++) s += [n / 8].map(part)[0];
         return s;
       }",
    )
    < bound + 2 * 5000
}

// callbacks that each make far too little to collect by themselves
pub fn a_long_run_of_short_callbacks_frees_its_garbage_test() {
  use body <- list.each([
    "list.forEach(x => [x])", "list.some(x => { [x]; return false; })",
    "list.findLast(x => { [x]; return false; })",
    "list.reduce((sum, x) => [sum[0] + x], [0])",
    "list.reduceRight((sum, x) => [sum[0] + x], [0])",
    "list.filter(x => [x].length === 2)", "list.map(x => [x].length)",
    "list.slice(0, 4000).sort((a, b) => [b][0] - [a][0])",
    "list.flatMap(x => [x])", "Array.from(list, x => [x].length)",
    "Array.from(list.values(), x => [x].length)",
    "Array.from({ length: n }, (_, i) => [i].length)",
    "new Set(list).forEach(x => [x])",
    "new Map(list.entries()).forEach(x => [x])",
    "Map.groupBy(list, x => [x].length)",
    "Object.groupBy(list, x => [x].length)",
    "list.values().filter(x => [x].length).map(x => [x].length).forEach(x => [x])",
    "new Int8Array(n).forEach(x => [x])",
    "new Int8Array(n).map(x => [x].length)",
    "new Int8Array(n).reduce((sum, x) => [sum[0] + x], [0])",
    "new Int8Array(n).reduceRight((sum, x) => [sum[0] + x], [0])",
    "Int8Array.from(list, x => [x].length)",
    "'a'.repeat(n).replace(/a/g, x => [x].length)",
    "'a'.repeat(n).replaceAll('a', x => [x].length)",
    "JSON.parse(JSON.stringify(list), (k, v) => [v][0])",
    "JSON.parse(JSON.stringify([list, { list }]), (k, v) => [v][0])",
    "JSON.stringify(list, (k, v) => [v][0])",
    "JSON.stringify({ ...list }, (k, v) => [v][0])",
    "const g = function* () { for (const x of list) yield [x].length; }; [...g()]; new Set(g())",
    "new Map(function* () { for (const x of list) yield [x % 9, 1]; }())",
  ])
  let source = "function run(n) {
      const list = Array.from({ length: n }, (_, i) => i); " <> body <> "; return 1; }"
  assert grown(source) < bound
}

pub fn a_long_run_of_short_callbacks_keeps_what_it_gave_test() {
  let st =
    load(
      "const list = Array.from({ length: 3000 }, (_, i) => i);
       const junk = x => { for (let i = 0; i < 8; i++) [x, i]; return x; };
       function run(n) {
         const own = list.map(i => ({ i })), few = own.slice(0, 7);
         const wanted = {
           map: list.map(i => junk({ v: { i } })).every((o, i) => junk(o).v.i === i),
           same: list.map(i => junk(own[i % 7])).every((o, i) => o === own[i % 7]),
           filter: own.filter((o, i) => { own[i] = null; junk(o); return true; }).every((o, i) => o.i === i),
           reduce: list.reduce((all, i) => junk({ v: { i: all.v.i + i } }), { v: { i: 0 } }).v.i === 4498500,
           right: list.reduceRight((all, i) => junk([all, i]), null)[0][0][1] === 2,
           find: list.map(i => ({ i })).find(o => junk(o).i === 2900).i === 2900,
           flat: list.flatMap(i => junk([{ i }, { i }])).every((o, i) => o.i === i >> 1),
           flatter: list.slice(0, 900).flatMap(i => junk(few.concat(few, few, few, few).map((_, j) => ({ i: i * 35 + j })))).every((o, i) => junk(o).i === i),
           like: Array.from({ length: 3000 }, (_, i) => junk({ v: { i } })).every((o, i) => junk(o).v.i === i),
           from: Array.from(list, i => junk({ v: { i } })).every((o, i) => junk(o).v.i === i),
           walked: Array.from(list.values(), i => junk({ v: { i } })).every((o, i) => o.v.i === i),
           groups: Map.groupBy(list, i => junk(few[i % 7])).get(few[3])[2] === 17,
           names: Object.groupBy(list.map(i => ({ i })), o => junk(o).i % 9)[4][3].i === 31,
           steps: list.values().map(i => junk({ i })).filter(o => junk(o)).toArray().every((o, i) => o.i === i),
           typed: new Int8Array(3000).reduce((all, _, i) => junk({ v: { i: all.v.i + i } }), { v: { i: 0 } }).v.i === 4498500,
           back: new Int8Array(3000).reduceRight((all, _, i) => junk([all, i]), null)[0][0][1] === 2,
           pairs: new Map(list.map(i => [{ i }, { i }])).forEach((v, k) => { if (junk(v).i !== junk(k).i) few[0] = null; }) ?? few[0].i === 0,
           replaced: 'a'.repeat(3000).replace(/a/g, (a, i) => junk({ toString: () => i % 10 })).slice(-13) === '7890123456789',
           all: 'a'.repeat(3000).replaceAll('a', (a, i) => junk({ toString: () => i % 10 })).slice(-13) === '7890123456789',
           revived: JSON.parse(JSON.stringify(list.map(i => ({ i }))), (k, v) => junk(typeof v === 'object' ? { k, v } : v)).v.every((o, i) => junk(o).v.i === i),
           spread: [...function* () { for (const i of list) yield junk({ i }); }()].every((o, i) => o.i === i),
           sort: list.map(i => ({ v: { i } })).sort((a, b) => junk(b).v.i - junk(a).v.i).every((o, i) => o.v.i === 2999 - i),
         };
         return Object.keys(wanted).filter(k => !wanted[k]).join();
       }",
    )
  let #(wrong, _) = run(st, "run", [])
  assert wrong == types.mk_string("")
}

// objects that nothing but the walk through them has
pub fn json_keeps_what_it_goes_through_test() {
  let st =
    load(
      "const busy = () => { for (let i = 0; i < 9000; i++) [i]; };
       function run() {
         const seen = [];
         let root;
         JSON.parse('{\"a\":1,\"b\":0}', function (k, v) {
           if (k === 'a') { root = this; this.b = { c: 1, d: 2, e: { f: 3, g: [4, 5] } }; }
           if (k === 'c') root.b = 0;
           busy();
           seen.push(k + (typeof v === 'object' ? '' : v));
           return v;
         });
         return seen.join() + JSON.stringify([0, 6], (k, v) => {
           busy();
           return v === 0 ? { c: 1, d: { e: 2 }, f: [3, { g: 4 }] } : v;
         });
       }",
    )
  let #(said, _) = run(st, "run", [])
  assert said
    == types.mk_string(
      "a1,c1,d2,f3,04,15,g,e,b,[{\"c\":1,\"d\":{\"e\":2},\"f\":[3,{\"g\":4}]},6]",
    )
}

pub fn what_waits_for_a_run_keeps_its_values_test() {
  let st =
    load(
      "function make() { return { a: { b: 7 } }; }
       function busy(n) { for (let i = 0; i < n; i++) ({ i }); return n; }
       function held() {
         return [1, 2, 3].map(i => { const o = { i: { i } }; busy(20_000); return o; })
           .concat([4].flatMap(i => { busy(20_000); return [{ i: { i } }]; }))
           .map(o => o.i.i).join();
       }",
    )
  let #(v, st) = run(st, "make", [])
  let #(_, st) = run(st, "busy", [mk_int(50_000)])
  let assert KHandle(h) = classify(v)
  assert rt_gc.is_live(st, h)
  let #(a, st) = rt_helpers.get(st, v, "a")
  let #(b, st) = rt_helpers.get(st, a, "b")
  assert b == mk_int(7)
  let #(all, _) = run(st, "held", [])
  assert all == types.mk_string("1,2,3,4")
}

// past the first 16,384 ids, where the heap has grown a level
pub fn an_older_object_keeps_what_a_callback_gives_it_test() {
  let assert Ok(#(engine.Returned(value), eng)) =
    engine.eval(
      engine.new(),
      "(function () {
         const many = [];
         for (let i = 0; i < 20000; i++) many.push({ i });
         const holder = {};
         [1].forEach(() => { holder.x = { v: 7 }; for (let i = 0; i < 100000; i++) ({ i }); });
         return holder.x.v;
       })()",
    )
  assert engine.inspect(eng, value) == "7"
}

// the run around one that had a collection is asked whether it wants one too, and
// that has to cost nothing where there is next to nothing to free
pub fn async_functions_that_call_each_other_dont_each_collect_test() {
  let assert Ok(#(_, eng)) =
    engine.eval(engine.new(), "var f = async k => k ? 1 + await f(k - 1) : 0;")
  let cost = fn(depth) {
    use <- reductions
    let assert Ok(#(engine.Returned(_), _)) =
      engine.eval(eng, "f(" <> int.to_string(depth) <> ")")
  }
  let _gets_its_code = cost(10)
  let few = cost(1000)
  let many = cost(4000)
  assert many < 30 * few
}

// loops in which nothing but a step of the iterator, or an error that's caught, makes
// anything
pub fn a_loop_with_no_expression_that_makes_anything_frees_its_garbage_test() {
  use body <- list.each([
    "for (const m of 'a'.repeat(n).matchAll(/a/g));",
    "for (const m of 'ab'.repeat(n).matchAll(/(a)(b)/g)) m[1];",
    "for (const e of new Array(n).fill(1).entries());",
    "for (const e of new Uint8Array(n).entries());", "for (const e of numbers);",
    "for (const e of numbers.entries());",
    "for (const e of new Set(numbers.keys()).entries());",
    "for (const e of numbers.entries().filter(x => x));",
    "for (const e of numbers.entries().drop(1));",
    "for (let i = 0; i < n; i++) try { null.x } catch {}",
    "for (let i = 0; i < n; i++) try { null.x } catch (e) { e.message }",
    "for (let i = 0; i < n; i++) try { missing } catch {}",
    "for (let i = 0; i < n; i++) try { n() } catch {}",
    "for (let i = 0; i < n; i++) try { try { null.x } finally { i } } catch {}",
    "for (let i = 0; i < n; i++) { try { null.x } catch { continue } }",
    "for (const x of numbers.keys()) try { null.x } catch {}",
  ])
  let source = "function run(n) {
      const numbers = new Map();
      for (let i = 0; i < n; i++) numbers.set(i, 1);
      " <> body <> "; return 1; }"
  assert #(body, grown(source) < bound) == #(body, True)
}

// the second time it ends within the last merge
pub fn a_long_merge_of_a_sort_frees_what_the_calls_make_test() {
  use compare <- list.each(["compare", "compare.bind(null)"])
  assert grown("let calls = 0, last = 0;
       const compare = (a, b) => { if (++calls === last) throw 1; return [a][0] - [b][0]; };
       function run(n) {
         const numbers = Array.from({ length: n / 4 }, (_, i) => (i * 7919) % n);
         numbers.toSorted(" <> compare <> ");
         last = calls - 9; calls = 0;
         try { numbers.toSorted(" <> compare <> "); } catch (e) { return e; }
       }") < bound
}
