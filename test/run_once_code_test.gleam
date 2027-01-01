import arc/engine.{type Engine, Returned}
import arc/rt/bytecode
import arc/rt/store as rt_store
import arc/rt/types.{BytecodeFn, KHandle, SObject}
import gleam/dict
import rt_helpers

fn run(eng: Engine(Nil), source: String) -> #(String, Engine(Nil)) {
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  #(engine.inspect(eng, value), eng)
}

fn template(eng: Engine(Nil), name: String) -> bytecode.FuncTemplate {
  let st = engine.agent(eng)
  let #(f, st) = rt_helpers.global(st, name)
  let assert KHandle(h) = types.classify(f)
  let assert SObject(kind: BytecodeFn(template:, ..), ..) =
    rt_store.cell_get(st, h)
  template
}

fn keeps_code(eng: Engine(Nil), name: String) -> Bool {
  bytecode.is_threaded(template(eng, name))
}

pub fn a_function_keeps_its_code_from_the_second_call_on_test() {
  let eng: Engine(Nil) = engine.new()
  let #(_, eng) =
    run(eng, "function f(o) { return o.a + 1 } function g() {} f({ a: 1 })")
  assert !keeps_code(eng, "f")
  let #(seen, eng) = run(eng, "f({ a: 2 })")
  assert seen == "3"
  assert keeps_code(eng, "f")
  let eng = engine.collect_garbage(eng)
  assert keeps_code(eng, "f")
  assert !keeps_code(eng, "g")
}

pub fn a_collection_between_the_first_calls_changes_nothing_test() {
  let eng: Engine(Nil) = engine.new()
  let #(_, eng) =
    run(
      eng,
      "function counter(from) {
         let n = from, seen = [];
         for (const k of [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]) seen.push({ k }.k);
         return { next: () => ++n, seen };
       }
       var a = counter(1); var first = a.next; 0",
    )
  let eng = engine.collect_garbage(eng)
  let #(_, eng) =
    run(eng, "var b = counter(10); var second = b.next; first(); second(); 0")
  let eng = engine.collect_garbage(eng)
  let #(seen, eng) = run(eng, "[first(), second(), a.seen.length, b.seen[9]]")
  assert seen == "[ 3, 12, 10, 10 ]"
  assert keeps_code(eng, "first")
  // one piece of code for both, though what made them was built twice
  assert template(eng, "first").id == template(eng, "second").id
}

pub fn what_runs_once_can_be_running_for_long_test() {
  let eng: Engine(Nil) = engine.new()
  let #(seen, eng) =
    run(
      eng,
      "function* each(n) { for (let i = 0; i < n; i++) yield { i } }
       function main() {
         let sum = 0, kept = [];
         for (const { i } of each(150000)) { sum += i; if (i % 1000 === 0) kept.push([i]) }
         return sum + kept.length;
       }
       var inner = (n) => n === 0 ? 0 : 1 + inner(n - 1);
       [main(), inner(500)]",
    )
  assert seen == "[ 11249925150, 500 ]"
  assert !keeps_code(eng, "main")
}

pub fn a_name_given_as_it_runs_stays_through_the_first_calls_test() {
  let eng: Engine(Nil) = engine.new()
  let #(seen, _) =
    run(
      eng,
      "var make = (key) => class { static [key]() { return key + 1 } }[key];
       var fs = [make('a'), make('b')];
       var seen = []; for (let i = 0; i < 3; i++) for (const f of fs) seen.push(f.name + f());
       seen.join()",
    )
  assert seen == "'aa1,bb1,aa1,bb1,aa1,bb1'"
}

pub fn constructors_and_coroutines_run_from_their_first_call_test() {
  let eng: Engine(Nil) = engine.new()
  let #(_, eng) =
    run(
      eng,
      "class A { #v; constructor(v) { this.#v = v } get v() { return this.#v } }
       class B extends A { constructor() { super(2); this.w = new.target === B } }
       function Old(x) { this.x = x }
       var log = [new A(1).v, new B().v, new B().w, new Old(3).x, Reflect.construct(Old, [4]).x];
       async function wait(v) { const got = await v; log.push(got); return got }
       function* gen() { const got = yield 1; log.push(got) }
       var g = gen(); g.next(); g.next('sent'); wait('first'); wait('second'); 0",
    )
  let eng = engine.collect_garbage(eng)
  let #(seen, _) = run(eng, "log.join()")
  assert seen == "'1,2,true,3,4,sent,first,second'"
}

pub fn functions_that_are_gone_are_forgotten_test() {
  let eng: Engine(Nil) = engine.new()
  let #(seen, eng) =
    run(
      eng,
      "var sum = 0;
       for (let i = 0; i < 6000; i++) sum += (0, eval)(`(function () { return ${i} })()`);
       sum",
    )
  assert seen == "17997000"
  assert dict.size(engine.agent(eng).store.meta.ran_before) < 5000
}
