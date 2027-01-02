import arc/engine.{type Engine, Returned}
import arc/host.{Context}
import arc/rt/builtins
import arc/rt/gc as rt_gc
import arc/rt/realm as rt_realm
import arc/rt/store as rt_store
import arc/rt/types.{type Agent}
import arc/script
import gleam/list
import rt_helpers

fn run(eng: Engine(Nil), source: String) -> #(String, Engine(Nil)) {
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  #(engine.inspect(eng, value), eng)
}

fn change(eng: Engine(Nil), by: fn(Agent) -> Agent) -> Engine(Nil) {
  let #(Nil, eng) =
    engine.with_context(eng, fn(ctx) {
      #(Nil, Context(..ctx, agent: by(ctx.agent)))
    })
  eng
}

fn full_gc(eng: Engine(Nil)) -> Engine(Nil) {
  change(eng, rt_gc.collect(_, []))
}

fn new() -> Engine(Nil) {
  engine.new() |> engine.with_host_hooks(rt_helpers.quiet_hooks())
}

fn realms(eng: Engine(Nil)) -> Int {
  list.length(rt_store.realms(engine.agent(eng)))
}

fn live(eng: Engine(Nil)) -> Int {
  rt_gc.stats(engine.agent(eng)).live_count
}

// what a realm of its own takes, in cells
const one_realm = 900

pub fn a_realm_goes_with_the_last_that_names_it_test() {
  let #(_, eng) = run(new(), "var kept = new ShadowRealm(); 0")
  let before = live(full_gc(eng))
  let #(_, eng) =
    run(
      eng,
      "for (let i = 0; i < 20; i++) new ShadowRealm().evaluate(
         'var f = () => f, g = { f }, t = (x => x)`a`; let a = f; /b/.test(`b`); 1');
       0",
    )
  let eng = full_gc(eng)
  assert realms(eng) == 2
  assert live(eng) - before < 100
  let #(_, eng) = run(eng, "kept = null; 0")
  let eng = full_gc(eng)
  assert realms(eng) == 1
  assert before - live(eng) > one_realm
}

pub fn realms_made_in_one_run_go_before_it_ends_test() {
  let #(_, eng) =
    run(
      new(),
      "const count = () => { for (let i = 0; i < 200; i++) new ShadowRealm() };
       count(); 0",
    )
  assert live(eng) < 60 * one_realm
}

pub fn what_came_from_a_realm_keeps_it_test() {
  let #(_, eng) =
    run(
      new(),
      "var add = new ShadowRealm().evaluate(
         'let one = 1; (list) => [...list].map(x => Number(x) + one).join()');
       var abs = new ShadowRealm().evaluate('Object.setPrototypeOf(Math.abs, null)');
       var code = new ShadowRealm().evaluate('eval');
       var later = new ShadowRealm().evaluate(
         'const wait = async () => { await null; await null; [1].map(x => x); return 1 }; () => { wait() }');
       0",
    )
  let eng = full_gc(eng)
  assert realms(eng) == 5
  let #(said, eng) =
    run(
      eng,
      "later(); [add('123'), abs(-3), code('[1, 2].map(x => x * 2).join()')]",
    )
  assert said == "[ '2,3,4', 3, '2,4' ]"
  let eng = full_gc(eng)
  let #(said, _) = run(eng, "add('4')")
  assert said == "'5'"
}

pub fn a_host_keeps_a_realm_by_its_id_test() {
  let #(#(id, global), eng) = {
    use ctx <- engine.with_context(new())
    let #(id, global, agent) = script.new_realm(ctx.agent)
    let agent = rt_store.pin_root(agent, id)
    #(#(id, global), Context(..ctx, agent:))
  }
  let eng = full_gc(eng)
  let see = fn(agent: Agent) {
    use agent <- rt_realm.with_realm(agent, id)
    assert agent.realm.global_object == global
    #(Nil, agent)
  }
  let eng = change(eng, fn(agent) { see(agent).1 })
  assert realms(eng) == 2
  let eng = change(eng, rt_store.unpin_ids(_, [id])) |> full_gc
  assert realms(eng) == 1
}

// the next realm gets the same ids
pub fn nothing_of_a_realm_shows_in_the_next_test() {
  let script =
    "var said = new ShadowRealm().evaluate(
       'var before = RegExp.$1; /(.)b/.exec(`ab`); var tag = x => x; \\
        before + typeof globalThis.mine + tag`x`.seen; ');
     said"
  let #(first, eng) = run(new(), script)
  let #(_, eng) =
    run(
      full_gc(eng),
      "new ShadowRealm().evaluate('globalThis.mine = 1; for (const x of [1]) ; [].concat([1]); 1')",
    )
  let #(second, _) = run(full_gc(eng), script)
  assert first == "'undefinedundefined'"
  assert second == first
}

pub fn a_realm_is_saved_with_the_engine_test() {
  let #(_, eng) =
    run(
      new(),
      "var add = new ShadowRealm().evaluate('let one = 1; x => [x].map(y => y + one)[0]'); 0",
    )
  let assert Ok(saved) = engine.serialize(eng)
  let assert Ok(eng) = engine.deserialize(saved)
  let eng = full_gc(engine.with_host_hooks(eng, rt_helpers.quiet_hooks()))
  let #(said, eng) = run(eng, "add(2)")
  assert said == "3"
  let #(_, eng) = run(eng, "add = null; 0")
  assert realms(full_gc(eng)) == 1
}

pub fn a_new_realm_names_nothing_of_another_test() {
  let first = engine.agent(new())
  let #(realm, agent) = builtins.create_realm(first)
  assert agent.next_id - first.next_id == first_realm(first)
  assert names_outside(agent, first.next_id) == []
  assert types.handle_id(realm.id) >= first.next_id
}

// every cell of an engine that ran nothing yet is its realm's
fn first_realm(agent: Agent) -> Int {
  rt_gc.stats(agent).live_count
}

@external(erlang, "arc_rt_layout_root_ffi", "names_outside")
fn names_outside(agent: Agent, first: Int) -> List(Int)
