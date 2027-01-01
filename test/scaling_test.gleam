// work that should cost the same for each item however many there are. It is
// counted in reductions, which do not depend on the machine, and only the
// counts at two sizes are compared, so a faster or slower engine changes nothing.
// Time spent inside one bif or one =:= is not counted

import arc/engine.{type Engine, Returned}
import arc/host
import arc/rt/gc as rt_gc
import gleam/int

@external(erlang, "rt_helpers_ffi", "reductions")
fn reductions(run: fn() -> a) -> Int

const few = 1000

const many = 8000

// collecting often brings out at these sizes what would take far larger ones
fn collecting_often(start: Engine(Nil)) -> Engine(Nil) {
  let #(Nil, eng) = {
    use ctx <- engine.with_context(start)
    #(Nil, host.Context(..ctx, agent: rt_gc.set_threshold(ctx.agent, 64)))
  }
  eng
}

fn cost(start: Engine(Nil), body: String, n: Int) -> Int {
  cost_as_it_is(collecting_often(start), body, n)
}

fn cost_as_it_is(eng: Engine(Nil), body: String, n: Int) -> Int {
  let source =
    "function noop() {} (function (n) {"
    <> body
    <> "})("
    <> int.to_string(n)
    <> ")"
  use <- reductions
  let assert Ok(#(Returned(..), _)) = engine.eval(eng, source)
}

// eight times the items would be eight times the cost of each were it quadratic
fn assert_linear(body: String) -> Nil {
  assert_linear_from(engine.new(), body)
}

fn assert_linear_from(start: Engine(Nil), body: String) -> Nil {
  assert_linear_as_it_is(collecting_often(start), body)
}

fn assert_linear_as_it_is(eng: Engine(Nil), body: String) -> Nil {
  let _loads_what_it_needs = cost_as_it_is(eng, body, 1)
  let fixed = cost_as_it_is(eng, body, 0)
  let small = { cost_as_it_is(eng, body, few) - fixed } / few
  let large = { cost_as_it_is(eng, body, many) - fixed } / many
  assert large < small * 2
}

pub fn queueing_jobs_test() {
  assert_linear("for (let i = 0; i < n; i++) Promise.resolve(i).then(noop)")
}

pub fn jobs_that_queue_jobs_test() {
  assert_linear(
    "for (let i = 0; i < n; i++) Promise.resolve(i).then(v => [v]).then(noop)",
  )
}

pub fn reactions_on_one_promise_test() {
  assert_linear(
    "const p = new Promise(noop); for (let i = 0; i < n; i++) p.then(noop)",
  )
}

pub fn handling_rejections_late_test() {
  assert_linear(
    "const all = []; for (let i = 0; i < n; i++) all.push(Promise.reject(i));
     for (const p of all) p.catch(noop)",
  )
}

pub fn promise_all_test() {
  assert_linear(
    "const all = []; for (let i = 0; i < n; i++) all.push(Promise.resolve(i));
     Promise.all(all).then(noop)",
  )
}

pub fn filling_a_map_test() {
  assert_linear(
    "const m = new Map(); for (let i = 0; i < n; i++) m.set(i, { i })",
  )
}

pub fn filling_a_map_beside_much_that_is_kept_test() {
  let assert Ok(#(Returned(..), loaded)) =
    engine.eval(
      engine.new(),
      "var kept = []; for (var i = 0; i < 20000; i++) kept.push({ i })",
    )
  assert_linear_from(
    engine.keep_forever(loaded),
    "const m = new Map(); for (let i = 0; i < n; i++) m.set(i, { i })",
  )
}

pub fn overwriting_a_map_test() {
  assert_linear(
    "const m = new Map(); for (let i = 0; i < n; i++) m.set(i, 0);
     for (let i = 0; i < n; i++) m.set(i, { i })",
  )
}

pub fn filling_a_set_test() {
  assert_linear("const s = new Set(); for (let i = 0; i < n; i++) s.add({ i })")
}

// each step of the generator comes to where it may collect, as it loops
pub fn filling_a_map_from_a_generator_test() {
  let pairs =
    "function* pairs(n) { for (let i = 0; i < n; i++) yield [i, { i }] }"
  let filled_in = fn(body) { cost(engine.new(), pairs <> body, 20_000) }
  let by_a_loop =
    "const m = new Map(); for (const [k, v] of pairs(n)) m.set(k, v)"
  assert filled_in("new Map(pairs(n))") < filled_in(by_a_loop) * 2
}

pub fn filling_a_weak_map_test() {
  assert_linear(
    "const m = new WeakMap(), keys = [];
     for (let i = 0; i < n; i++) { const k = {}; keys.push(k); m.set(k, i) }",
  )
}

pub fn many_weak_containers_test() {
  assert_linear(
    "const all = [];
     for (let i = 0; i < n; i++) { const o = {}; all.push(o, new WeakRef(o), new WeakMap()) }",
  )
}

pub fn registering_finalizers_test() {
  assert_linear(
    "const r = new FinalizationRegistry(noop), all = [];
     for (let i = 0; i < n; i++) { const o = {}; all.push(o); r.register(o, i) }",
  )
}

pub fn queueing_on_an_async_generator_test() {
  assert_linear(
    "async function* g() { for (;;) yield [1] }
     const it = g(); for (let i = 0; i < n; i++) it.next()",
  )
}

pub fn deferring_disposals_test() {
  assert_linear(
    "const s = new DisposableStack();
     for (let i = 0; i < n; i++) s.defer(() => i); s.dispose()",
  )
}

pub fn for_in_inside_a_generator_test() {
  assert_linear(
    "const o = {}; for (let i = 0; i < n; i++) o['k' + i] = i;
     function* g() { for (const k in o) yield [k] } for (const x of g()) [x]",
  )
}

pub fn filling_an_object_test() {
  assert_linear("const o = {}; for (let i = 0; i < n; i++) o['k' + i] = { i }")
}

pub fn filling_an_array_test() {
  assert_linear("const a = []; for (let i = 0; i < n; i++) a.push({ i })")
}

pub fn making_garbage_beside_a_long_array_test() {
  assert_linear(
    "const a = []; for (let i = 0; i < n; i++) a.push(...Array(24).fill(0));
     for (let i = 0; i < n * 16; i++) [i]; a.length",
  )
}

pub fn making_garbage_beside_a_large_map_test() {
  assert_linear(
    "const m = new Map(); for (let i = 0; i < n * 8; i++) m.set(i, i);
     for (let i = 0; i < n * 32; i++) [i]; m.size",
  )
}

pub fn growing_a_string_test() {
  assert_linear("let s = ''; for (let i = 0; i < n; i++) s += 'ab'; s.length")
}

pub fn compiling_a_long_regexp_test() {
  assert_linear("new RegExp('ab'.repeat(n)).test('x')")
}

pub fn running_a_long_chain_of_reads_test() {
  assert_linear(
    "const o = {}; o.a = o;
     new Function('o', 'for (var i = 0; i < 20; i++) o = '
       + '('.repeat(n / 8) + 'o' + '.a)'.repeat(n / 8))(o)",
  )
}

pub fn writing_json_that_runs_code_test() {
  assert_linear(
    "var a = []; for (var i = 0; i < n; i++) a.push({ toJSON: () => i }, () => 1);
     JSON.stringify(a)",
  )
  assert_linear(
    "var o = {}; for (var i = 0; i < n; i++) o['k' + i] = new Map;
     JSON.stringify(o, null, 1)",
  )
  assert_linear("JSON.stringify(Array(n).fill(1), (k, v) => v)")
}

// a method call and a for...of loop each mark the prototypes they go past
pub fn writing_objects_that_were_used_test() {
  let rows =
    "class P { constructor(a) { this.a = a } m() {} }
     const v = Array.from({ length: n }, (_, i) => new P(i));"
  let writing = fn(setup) {
    let _loads_what_it_needs =
      cost(engine.new(), setup <> "JSON.stringify(v)", 1)
    cost(engine.new(), setup <> "JSON.stringify(v)", few)
    - cost(engine.new(), setup, few)
  }
  let unused = writing(rows)
  assert writing(rows <> "for (let i = 0; i < n; i++) v[i].m();") < unused * 2
  assert writing(rows <> "for (const p of v) p;") < unused * 2
}

// every other character of a tenth of these is not ascii, which takes an index to read
const text_of_n =
  "let text = 'é'; for (let i = 0; i < n; i += 10) text += 'word and é';"

pub fn adding_to_text_test() {
  assert_linear("let text = ''; for (let i = 0; i < n; i++) text += 'é'")
}

// half as many, as copying far more than this counts for more than the rest does
pub fn putting_text_in_front_test() {
  assert_linear(
    "let text = ''; for (let i = 0; i < n / 2; i++) text = 'é ' + text",
  )
}

pub fn reading_text_test() {
  assert_linear(
    text_of_n
    <> "let sum = 0; for (let i = 0; i < text.length; i++) sum += text.charCodeAt(i)",
  )
}

pub fn cutting_text_short_test() {
  assert_linear(text_of_n <> "while (text.length > 3) text = text.slice(3)")
}

pub fn matching_the_start_of_what_is_left_test() {
  assert_linear(text_of_n <> "const word = /^(?:\\w+|\\W+)(?<!x)/;
        while (text) text = text.slice(word.exec(text)[0].length)")
}

pub fn looking_at_a_place_in_text_test() {
  assert_linear(text_of_n <> "for (let i = 0; i < text.length; i++) {
          text.startsWith('word', i); text.endsWith('word', i); text.indexOf('é', i);
        }")
}

pub fn searching_backwards_test() {
  let search =
    "for (let at = text.length; at > 0;) at = text.lastIndexOf('a', at - 1)"
  assert_linear(text_of_n <> search)
  assert_linear("let text = 'word and '.repeat(n / 9);" <> search)
}

pub fn trimming_what_is_left_test() {
  assert_linear(text_of_n <> "text = ' '.concat(text, ' ');
        while (text.length > 9) text = text.slice(3, -3).trimStart().trimEnd()")
}

pub fn padding_and_joining_text_test() {
  // each round makes a new text, and that brings the next collection nearer
  assert_linear_as_it_is(
    engine.new(),
    "let text = 'é'; for (let i = 0; i < n; i++) text = text.padStart(i + 1, 'é')",
  )
  assert_linear(
    "let text = 'é'; for (let i = 0; i < n; i++) text = text.concat('a', 'é')",
  )
}

pub fn reading_a_string_object_test() {
  assert_linear(text_of_n <> "const object = new String(text);
        for (let i = 0; i < object.length; i++) object[i]")
}

pub fn listing_what_a_proxy_has_test() {
  assert_linear(
    "const o = {}; for (let i = 0; i < n; i++) o['k' + i] = i;
     const ownKeys = t => Reflect.ownKeys(t);
     Object.keys(new Proxy(o, { ownKeys })); Object.keys(new Proxy(Object.freeze(o), { ownKeys }))",
  )
}

pub fn writes_under_an_array_with_many_methods_test() {
  assert_linear(
    "const methods = Object.create(Array.prototype);
    for (let i = 0; i < n; i++) methods['m' + i] = noop;
    function List() { this.length = 0; this.name = 'list'; this['k' + this.length] = 1 }
    List.prototype = methods;
    for (let i = 0; i < n; i++) new List()",
  )
}

pub fn splicing_near_the_end_of_a_long_array_test() {
  assert_linear(
    "const a = []; for (let i = 0; i < n; i++) a.push(i); for (let i = 0; i < n; i++) { a.splice(a.length - 9, 1); a.splice(a.length - 3, 0, i) }",
  )
}
