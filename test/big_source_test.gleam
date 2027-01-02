import arc/engine.{type Engine, AtLoad, Returned}
import arc/rt/async as rt_async
import arc/rt/bytecode
import arc/rt/store as rt_store
import arc/rt/types.{BytecodeFn, KHandle, SObject}
import gleam/dict
import gleam/int
import gleam/string
import rt_helpers

// what follows it is part of a source big enough to leave functions for later
fn filler() -> String {
  "/*" <> string.repeat("much more of a library ", 3000) <> "*/"
}

fn run(eng: Engine(Nil), source: String) -> #(String, Engine(Nil)) {
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  #(engine.inspect(eng, value), eng)
}

fn is_compiled(eng: Engine(Nil), name: String) -> Bool {
  let st = engine.agent(eng)
  let #(f, st) = rt_helpers.global(st, name)
  let assert KHandle(h) = types.classify(f)
  let assert SObject(kind: BytecodeFn(template:, ..), ..) =
    rt_store.cell_get(st, h)
  !bytecode.is_stub(template)
}

fn texts(eng: Engine(Nil)) -> Int {
  dict.size(engine.agent(eng).store.meta.unit_sources)
}

pub fn functions_of_a_big_script_wait_for_their_first_call_test() {
  let source =
    "function used(a) { const twice = (n) => { return n * 2; }; return twice(a) + 1; }
     function unused(a) { const thrice = (n) => { return n * 3; }; return thrice(a); }
     used(20)"
  let #(seen, small) = run(engine.new(), source)
  assert seen == "41"
  assert is_compiled(small, "unused")
  let #(seen, big) = run(engine.new(), filler() <> source)
  assert seen == "41"
  assert is_compiled(big, "used")
  assert !is_compiled(big, "unused")
  let #(seen, _) = run(big, "unused(2)")
  assert seen == "6"
}

pub fn a_function_has_its_name_in_a_stack_from_its_first_call_on_test() {
  let #(seen, _) = run(engine.new(), filler() <> "
function inner(a) { if (a) { return new Error('from the innermost').stack; } }
const outer = function () { const stack = inner(true); return stack; };
[outer(), outer()].map((stack) => stack.replaceAll('\\n', ' ')).join();")
  let stack =
    "Error: from the innermost     at inner (script:2)     at outer (script:3)     at script:4"
  assert seen == "'" <> stack <> "," <> stack <> "'"
}

pub fn a_big_function_made_from_strings_works_test() {
  let #(seen, _) =
    run(
      engine.new(),
      "var filler = '/*' + 'much more of a library '.repeat(3000) + '*/';
       var f = new Function('a', filler + 'function add(b) { return a + b + this.length + add.length; } return add.call([1, 2], 3);');
       var indirect = eval;
       indirect(filler + 'var made = function () { return typeof f + this.made.length; }; made()') + f(4)",
    )
  assert seen == "'function010'"
}

pub fn an_error_in_a_function_shows_before_anything_runs_test() {
  let source = filler() <> "globalThis.ran = true;
        function broken(a) { 'use strict'; return function inner(b) { let b = 1; return a; }; }"
  let assert Error(engine.ParseError(_)) = engine.eval(engine.new(), source)
}

// a comment whose text doesn't get much smaller
fn varied() -> String {
  let numbers = {
    use numbers, i <- int.range(from: 1, to: 12_000, with: "")
    numbers <> int.to_string(i * 2_654_435_761 % 4_294_967_296)
  }
  "/*" <> numbers <> "*/"
}

pub fn the_text_of_dead_scripts_goes_test() {
  let once =
    varied()
    <> "(function () { return function inner(a) { return a + 1; }(1); })()"
  let eng =
    run_times(engine.new(), once, 20)
    |> engine.collect_garbage
  assert texts(eng) == 0
  let #(_, eng) =
    run(
      eng,
      filler()
        <> "var keep = (function () { return function outer(a) { function inner(b) { return [a, b].join(); } return inner; }; })();",
    )
  let eng = run_times(eng, once, 20) |> engine.collect_garbage
  assert texts(eng) == 1
  let #(seen, _) = run(eng, "keep(1)(2)")
  assert seen == "'1,2'"
}

fn run_times(eng: Engine(Nil), source: String, times: Int) -> Engine(Nil) {
  case times {
    0 -> eng
    _ -> run_times(run(eng, source).1, source, times - 1)
  }
}

pub fn dead_text_goes_while_a_script_still_runs_test() {
  let #(seen, eng) =
    run(
      engine.new(),
      filler()
        <> "var gen = (function* () { const a = yield 1; const late = (b) => { return a + b + 'generator'; }; yield late(2); })();
            gen.next();
            (function () {
              const numbers = Array.from({ length: 12000 }, (_, i) => i * 2654435761 % 4294967296);
              const text = '/*' + numbers.join('') + '*/(function () { const made = (n) => { return [n, n]; }; return made(1).length; })()';
              let sum = 0;
              for (let i = 0; i < 60; i++) {
                sum += (0, eval)(text);
                for (let k = 0; k < 20000; k++) ({ k });
              }
              const later = (n) => { return n + ' from a function that nobody called until now'; };
              return later(sum) + gen.next(1).value;
            })()",
    )
  assert seen == "'120 from a function that nobody called until now3generator'"
  assert texts(eng) < 40
}

pub fn names_of_dead_evals_go_test() {
  let assert Ok(#(Returned(value), _, eng)) =
    engine.eval_script(
      engine.new(),
      "const kept = (0, eval)('() => new Error(\"kept\").stack');
       const error = (0, eval)('new Error(\"gone\")');
       let sum = 0;
       for (let i = 0; i < 40000; i++) sum += (0, eval)('1') + new Function('return 1')();
       [kept(), error.stack, sum].join().replaceAll('\\n', ' ')",
      called: "/app.js",
      compile_functions: AtLoad,
      function_text: engine.TextShown,
      drain: rt_async.drain,
    )
  assert engine.inspect(eng, value)
    == "'Error: kept     at <anonymous>     at /app.js:5,Error: gone     at <anonymous>:1     at /app.js:2,80000'"
  assert dict.size(engine.agent(eng).store.meta.unit_origins) < 40_000
}
