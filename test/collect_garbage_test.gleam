import arc/engine.{type Engine, Returned}
import arc/host
import arc/rt/gc as rt_gc
import arc/rt/types.{mk_undefined}

fn run(eng: Engine(Nil), source: String) -> #(String, Engine(Nil)) {
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  #(engine.inspect(eng, value), eng)
}

fn live(eng: Engine(Nil)) -> Int {
  rt_gc.stats(engine.agent(eng)).live_count
}

pub fn frees_what_small_collections_left_behind_test() {
  let eng = engine.collect_garbage(engine.new())
  // old enough to have outlived small collections, then dropped
  let #(_, eng) =
    run(
      eng,
      "var held = []; for (var i = 0; i < 20000; i++) held.push({ i: i }); var stays = { name: 'stays' }; 0",
    )
  let full = live(eng)
  let #(_, eng) = run(eng, "held = null; 0")
  let eng = engine.collect_garbage(eng)
  assert live(eng) < full - 19_000
  let #(seen, eng) = run(eng, "stays.name")
  assert seen == "'stays'"
  // nothing was made since, so the same engine comes back
  let again = engine.collect_garbage(eng)
  assert live(again) == live(eng)
}

pub fn a_stack_writer_keeps_nothing_of_when_it_was_set_test() {
  let eng =
    engine.new()
    |> engine.define_fn("writeStacks", 0, fn(ctx, _args, _this) {
      let writer = fn(ctx, _args, _this) { #(Ok(mk_undefined()), ctx) }
      #(Ok(mk_undefined()), host.write_stacks_with(ctx, writer))
    })
  let #(_, eng) =
    run(
      eng,
      "var weak; (() => { var left = {}; weak = new WeakRef(left); writeStacks() })();",
    )
  let eng = engine.collect_garbage(eng)
  assert run(eng, "String(weak.deref())").0 == "'undefined'"
}
