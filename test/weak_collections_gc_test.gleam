import arc/engine.{type Engine, Returned}
import arc/host.{Context}
import arc/rt/gc as rt_gc
import rt_helpers

fn run(eng: Engine(Nil), source: String) -> #(String, Engine(Nil)) {
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  #(engine.inspect(eng, value), eng)
}

fn full_gc(eng: Engine(Nil)) -> Engine(Nil) {
  let #(Nil, eng) =
    engine.with_context(eng, fn(ctx) {
      #(Nil, Context(..ctx, agent: rt_gc.collect(ctx.agent, [])))
    })
  eng
}

fn live(eng: Engine(Nil)) -> Int {
  rt_gc.stats(engine.agent(eng)).live_count
}

fn with_map() -> Engine(Nil) {
  let eng = engine.new() |> engine.with_host_hooks(rt_helpers.quiet_hooks())
  let #(_, eng) = run(eng, "var map = new WeakMap(), held = {}, refs = {}; 0")
  eng
}

const entries =
  "(function () {
    var watch = (name, target) => refs[name] = new WeakRef(target);
    var cycle = {}; map.set(cycle, { cycle }); watch('cycle', cycle);
    var closure = {}; map.set(closure, () => closure); watch('closure', closure);
    var x = {}, y = {}; map.set(x, y); map.set(y, x); watch('each other', x);
    var one = {}, other = new WeakMap(); map.set(one, other); other.set(one, { one }); watch('map in itself', other);

    var key = held.key = {}, value = { key }; map.set(key, value); watch('VALUE', value);
    var a = held.a = {}, b = {}, c = {}, d = [1];
    map.set(c, d); map.set(b, { c }); map.set(a, b); watch('CHAIN', d);
    var inner = new WeakMap(), deep = {}; map.set(a, [b, inner]); inner.set(a, deep); watch('INNER', deep);
    var later = {}, found = {}; inner.set(later, found); map.set(key, { value, later }); watch('FOUND', found);
    var asKey = held.asKey = new WeakMap(), own = {}; map.set(asKey, own); asKey.set(asKey, { own }); watch('OWN', own);
    var twice = {}, v1 = {}, v2 = {}; map.set(twice, v1); inner.set(twice, v2); map.set(held, twice);
    watch('V1', v1); watch('V2', v2);
    var named = {}; map.set(Symbol('s'), named); watch('SYMBOL', named);
  })();
  0"

const alive = "Object.keys(refs).filter(name => refs[name].deref()).join()"

const all_alive = "'VALUE,CHAIN,INNER,FOUND,OWN,V1,V2,SYMBOL'"

pub fn a_value_lives_only_if_its_key_does_test() {
  let #(_, eng) = run(with_map(), entries)
  let eng = full_gc(eng)
  let #(names, eng) = run(eng, alive)
  assert names == all_alive
  let #(names, _) = run(full_gc(eng), alive)
  assert names == all_alive
}

pub fn so_it_does_in_a_map_that_is_kept_for_good_test() {
  let #(_, eng) = run(engine.keep_forever(with_map()), entries)
  let #(names, eng) = run(full_gc(eng), alive)
  assert names == all_alive
  let #(names, _) = run(full_gc(eng), alive)
  assert names == all_alive
}

pub fn private_data_goes_with_its_objects_while_a_program_runs_test() {
  let count = fn(rounds) {
    let #(_, eng) =
      run(
        with_map(),
        "class Node { constructor() { map.set(this, { owner: this, run: () => this }) } }
         for (let i = 0; i < "
          <> rounds
          <> "; i++) new Node(); 0",
      )
    live(full_gc(eng))
  }
  assert count("30000") < count("10") + 10
}

// a round over every entry for each link would take minutes
pub fn a_long_chain_through_a_map_is_followed_in_one_go_test() {
  let #(_, eng) =
    run(
      with_map(),
      "held.first = {}; let count = 50000;
       for (let i = 0, last = held.first; i < count; i++) { let next = { i }; map.set(last, next); last = next; } 0",
    )
  let eng = full_gc(eng)
  let held = live(eng)
  let #(length, eng) =
    run(
      eng,
      "{ let n = 0; for (let node = held.first; node = map.get(node);) n++; n }",
    )
  assert length == "50000"
  let #(_, eng) = run(eng, "held.first = null")
  assert live(full_gc(eng)) < held - 49_000
}

pub fn a_finalization_registry_hears_of_targets_that_are_gone_test() {
  let #(_, eng) =
    run(
      with_map(),
      "var log = [], registry = new FinalizationRegistry(held => { log.push(held); if (held === 'throws') throw 1; });
       (function () {
         for (const held of ['one', 'throws', 'two']) registry.register({}, held);
         registry.register(held.stays = {}, 'stays');
         const token = {}; registry.register({}, 'unregistered', token); registry.unregister(token);
         const cycle = {}; map.set(cycle, { cycle }); registry.register(cycle, 'cycle');
         new FinalizationRegistry(() => log.push('registry gone')).register({}, 1);
       })();
       0",
    )
  let eng = full_gc(eng)
  let #(log, eng) = run(eng, "log.join()")
  assert log == "'one,throws,two,cycle'"
  let #(_, eng) = run(eng, "held.stays = null")
  let #(_, eng) = run(full_gc(eng), "0")
  let #(log, _) = run(eng, "log.join()")
  assert log == "'one,throws,two,cycle,stays'"
}

pub fn a_finalization_registry_is_called_while_a_program_runs_test() {
  let #(_, eng) =
    run(
      with_map(),
      "var calls = 0, registry = new FinalizationRegistry(() => calls++);
       (async () => { for (let i = 0; i < 60000; i++) { registry.register({}, i); await null; } })(); 0",
    )
  let #(all, _) = run(eng, "calls > 50000")
  assert all == "true"
}
