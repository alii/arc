import arc/engine.{type Engine, OnFirstCall, Returned}
import arc/hints
import arc/rt/async as rt_async
import arc/rt/bytecode
import arc/rt/store as rt_store
import arc/rt/types.{KHandle, SClosure}
import rt_helpers

fn load(source: String) -> Engine(Nil) {
  let assert Ok(#(Returned(_), _script, eng)) =
    engine.eval_script(
      engine.new(),
      source,
      called: "script",
      compile_functions: OnFirstCall(hints.none()),
      function_text: engine.TextShown,
      drain: rt_async.drain,
    )
  eng
}

fn run(eng: Engine(Nil), source: String) -> #(String, Engine(Nil)) {
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  #(engine.inspect(eng, value), eng)
}

// a full gc right after another finds nothing to do
fn collected(eng: Engine(Nil), times: Int) -> Engine(Nil) {
  case times {
    0 -> eng
    _ -> {
      let #(_, eng) = run(eng, "for (let i = 0; i < 5000; i++) ({ i })")
      collected(engine.collect_garbage(eng), times - 1)
    }
  }
}

// whether it is as it was before its first call, and still a small cell
fn waits(eng: Engine(Nil), name: String) -> Bool {
  let st = engine.agent(eng)
  let #(f, st) = rt_helpers.global(st, name)
  let assert KHandle(h) = types.classify(f)
  let assert SClosure(template:, ..) = rt_store.cell_kept(st, h)
  bytecode.is_stub(template)
}

pub fn code_that_rests_goes_once_test() {
  let eng =
    load(
      "var made = 0;
       function add(a, b) { /* long enough to be worth leaving for later */ made++; return a + b }
       function often(a) { /* long enough to be worth leaving for later */ return a * 2 }
       function never(a) { /* long enough to be worth leaving for later */ return a * 3 }
       add(1, 2); add(3, 4); often(1); often(2)",
    )
  assert !waits(eng, "add")
  assert !waits(eng, "often")
  assert waits(eng, "never")
  let #(_, eng) = run(collected(eng, 1), "often(3)")
  let #(_, eng) = run(collected(eng, 1), "often(4)")
  let eng = collected(eng, 1)
  assert !waits(eng, "add")
  let #(_, eng) = run(eng, "often(5)")
  let eng = collected(eng, 1)
  assert waits(eng, "add")
  assert !waits(eng, "often")
  // it is compiled again and then stays
  let #(seen, eng) =
    run(eng, "[add(5, 6), made, often(5), add.name, add.length]")
  assert seen == "[ 11, 3, 10, 'add', 2 ]"
  let eng = collected(eng, 6)
  assert !waits(eng, "add")
  assert waits(eng, "often")
  let #(seen, _) = run(eng, "[add(7, 8), often(6), never(1)]")
  assert seen == "[ 15, 12, 3 ]"
}

pub fn captures_and_properties_outlive_the_code_test() {
  let eng =
    load(
      "function shop(a, b, c, d, e, f) { /* long enough to be worth leaving for later */
         let sold = 0;
         function sell(n) { /* long enough to be worth leaving for later */ sold += n; return [a, b, c, d, e, f, sold, new.target === sell].join() }
         const left = () => { /* long enough to be worth leaving for later */ return this.stock - sold };
         sell.tag = 'kept'; sell.prototype.x = 1;
         class Till { /* long enough to be worth leaving for later */
           #n = 1; static made = 0; constructor() { /* long enough to be worth leaving for later */ Till.made++ }
           take(k) { /* long enough to be worth leaving for later */ return super.toString.call(this) + (this.#n += k) + sold } }
         function* turns(n) { /* long enough to be worth leaving for later */ while (true) { const got = yield [n, sold, a]; n += got } }
         return { sell, left, Till, turns };
       }
       var s = shop.call({ stock: 100 }, 1, 2, 3, 4, 5, 6), sell = s.sell;
       var till = new s.Till, turns = s.turns(1);
       var seen = [sell(1), sell(2), s.left(), s.left(), till.take(1), till.take(1), turns.next().value.join()]; 0",
    )
  let eng = collected(eng, 4)
  let #(seen, eng) =
    run(
      eng,
      "[seen.join('|'), sell(3), s.left(), till.take(1), turns.next(4).value.join(),
        s.turns(9).next().value.join(), sell.tag, sell.prototype.x, new sell(0).x, new s.Till().take(0), s.Till.made]",
    )
  assert seen
    == "[ '1,2,3,4,5,6,1,false|1,2,3,4,5,6,3,false|97|97|[object Object]23|[object Object]33|1,3,1', '1,2,3,4,5,6,6,false', 94, '[object Object]46', '5,6,1', '9,6,1', 'kept', 1, 1, '[object Object]16', 2 ]"
  let #(seen, _) =
    run(collected(eng, 4), "[sell(1), s.left(), till.take(0)].join('|')")
  assert seen == "'1,2,3,4,5,6,7,false|93|[object Object]47'"
}

pub fn a_call_site_that_knew_the_function_finds_it_again_test() {
  let eng =
    load(
      "class Point { constructor(x) { this.x = x }
         far(y) { /* long enough to be worth leaving for later */ return this.x + y } }
       var p = new Point(1);
       function total(n) { /* long enough to be worth leaving for later */ let t = 0; for (let i = 0; i < n; i++) t += p.far(i); return t }
       function plain(n) { /* long enough to be worth leaving for later */ let t = 0; for (let i = 0; i < n; i++) t += twice(i); return t }
       function twice(i) { /* long enough to be worth leaving for later */ return i * 2 }
       total(50); total(50); plain(50); plain(50)",
    )
  let #(seen, eng) = run(collected(eng, 1), "total(10) + plain(10)")
  assert seen == "145"
  let #(seen, eng) = run(collected(eng, 4), "total(10) + plain(10)")
  assert seen == "145"
  let #(seen, _) = run(collected(eng, 4), "total(100) + plain(100)")
  assert seen == "14950"
}

pub fn code_goes_while_a_program_runs_on_test() {
  let eng =
    load(
      "var log = [];
       function early(a) { /* long enough to be worth leaving for later */ return a + 1 }
       function main() { /* long enough to be worth leaving for later */
         log.push(early(1), early(2));
         let keep; for (let i = 0; i < 400000; i++) keep = { i };
         log.push(keep.i, early(3));
       }
       main(); main(); 0",
    )
  let #(seen, _) = run(eng, "log.join()")
  assert seen == "'2,3,399999,4,2,3,399999,4'"
}
