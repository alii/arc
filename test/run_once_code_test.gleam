import arc/engine.{type Engine, OnFirstCall, Returned}
import arc/hints
import arc/rt/async as rt_async
import arc/rt/bytecode
import arc/rt/store as rt_store
import arc/rt/types.{BytecodeFn, ForAll, KHandle, LetGo, RanBy, SObject}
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

fn collect(eng: Engine(Nil), times: Int) -> Engine(Nil) {
  case times {
    0 -> eng
    _ -> {
      // does nothing when nothing was made since the last time
      let #(_, eng) = run(eng, "for (let i = 0; i < 3000; i++) ({ i }); 0")
      collect(engine.collect_garbage(eng), times - 1)
    }
  }
}

pub fn code_that_was_built_again_stays_for_longer_test() {
  let eng: Engine(Nil) = engine.new()
  let source =
    "function make() { return (n) => ({ n }).n + 1 }
     make()(1); make()(2); make()(3); var f = make(); 0"
  let #(_, eng) = run(eng, source)
  let id = template(eng, "f").id
  let has_code = fn(eng: Engine(Nil)) {
    let meta = engine.agent(eng).store.meta
    dict.has_key(meta.threaded, id) || dict.has_key(meta.threaded_before, id)
  }
  assert has_code(eng)
  let eng = collect(eng, 2)
  assert !has_code(eng)
  let #(_, eng) = run(eng, "f(1); make()(2); f = make(); 0")
  assert template(eng, "f").id == id
  let eng = collect(eng, 9)
  assert has_code(eng)
  let #(seen, eng) = run(eng, "f(4)")
  assert seen == "5"
  assert !has_code(collect(eng, 11))
}

// how many functions of a script have code that one function object ran, that
// went with the object, and that stays
fn codes(eng: Engine(Nil)) -> #(Int, Int, Int) {
  use #(by_one, gone, for_all), _, code <- dict.fold(
    engine.agent(eng).store.meta.lazy_code,
    #(0, 0, 0),
  )
  case code {
    RanBy(..) -> #(by_one + 1, gone, for_all)
    LetGo -> #(by_one, gone + 1, for_all)
    ForAll(..) -> #(by_one, gone, for_all + 1)
  }
}

pub fn code_made_on_a_first_call_goes_with_its_only_function_test() {
  let assert Ok(#(Returned(value), _script, eng)) =
    engine.eval_script(
      engine.new(),
      "var made = 0;
       function adder(a) { /* long enough to be worth leaving for later */
         return function (b) { /* long enough to be worth leaving for later */ return a + b }
       }
       function counted() { /* long enough to be worth leaving for later */
         var next = () => { /* long enough to be worth leaving for later */ return ++made }; return next()
       }
       var add = adder(1);
       add(1) + counted()",
      called: "script",
      compile_functions: OnFirstCall(hints.none()),
      function_text: engine.TextShown,
      drain: rt_async.drain,
    )
  assert engine.inspect(eng, value) == "3"
  let eng = engine.collect_garbage(eng)
  assert codes(eng) == #(3, 1, 0)
  // both inner functions are wanted again, one of them anew
  let #(seen, eng) =
    run(eng, "var ten = adder(10); [add(2), ten(2), counted()]")
  assert seen == "[ 3, 12, 2 ]"
  assert codes(eng) == #(2, 0, 2)
  let eng = engine.collect_garbage(eng)
  assert codes(eng) == #(2, 0, 2)
  let #(seen, _) = run(eng, "[adder(20)(3), counted()]")
  assert seen == "[ 23, 3 ]"
}

pub fn a_function_with_code_built_twice_goes_as_soon_as_others_test() {
  let assert Ok(#(Returned(_), _script, eng)) =
    engine.eval_script(
      engine.new(),
      "function f(a) { /* long enough to be worth leaving for later */ return a + 1 }
       f(1) + f(2)",
      called: "script",
      compile_functions: OnFirstCall(hints.none()),
      function_text: engine.TextShown,
      drain: rt_async.drain,
    )
  let built = fn(eng: Engine(Nil)) {
    dict.size(engine.agent(eng).store.meta.threaded_before)
  }
  let eng = collect(eng, 2)
  assert codes(eng) == #(1, 0, 0)
  // it has to be built again
  let #(seen, eng) = run(eng, "f(4) + f(5)")
  assert seen == "11"
  let eng = collect(eng, 3)
  assert codes(eng) == #(1, 0, 0)
  let eng = collect(eng, 1)
  assert codes(eng) == #(0, 1, 0)
  assert built(eng) == 0
  let #(seen, eng) = run(eng, "f(6)")
  assert seen == "7"
  assert codes(eng) == #(0, 0, 1)
}
