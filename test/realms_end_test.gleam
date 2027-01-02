import arc/engine.{type Engine, Returned}
import arc/host
import arc/rt/gc as rt_gc
import arc/rt/realm as rt_realm
import arc/rt/types
import gleam/list
import gleam/string

// $262.createRealm gives programs other realms
fn start() -> Engine(Nil) {
  let #(Nil, eng) =
    engine.with_context(engine.new(), fn(ctx) {
      let #(_, agent) = rt_realm.install_test262(ctx.agent, ctx.agent.realm)
      #(Nil, host.Context(..ctx, agent:))
    })
  eng
}

fn run(eng: Engine(Nil), source: String) -> #(String, Engine(Nil)) {
  let #(outcome, eng) = case engine.eval(eng, source) {
    Ok(#(Returned(value), eng)) -> #(engine.inspect(eng, value), eng)
    other -> panic as { source <> " gave " <> string.inspect(other) }
  }
  #(outcome, eng)
}

// after a full collection, also if little was made since the last
fn collected(eng: Engine(Nil)) -> Engine(Nil) {
  let #(Nil, eng) =
    engine.with_context(eng, fn(ctx) {
      #(Nil, host.Context(..ctx, agent: rt_gc.collect(ctx.agent, [])))
    })
  eng
}

fn realms(eng: Engine(Nil)) -> Int {
  list.length(engine.agent(eng).store.meta.realms)
}

fn live(eng: Engine(Nil)) -> Int {
  rt_gc.stats(engine.agent(eng)).live_count
}

pub fn a_realm_ends_when_nothing_has_anything_of_it_test() {
  let make =
    "for (let i = 0; i < 5; i++) {
       const { global, evalScript } = $262.createRealm();
       evalScript('let n = [1, 2]; class A { m() { return n } }; var f = s => s`a${new A().m()}b`; f(x => x)');
       new ShadowRealm().evaluate('globalThis.made = {}; 1');
       global.f(x => x);
     }
     0"
  let #(_, eng) = run(start(), make)
  let eng = collected(eng)
  assert realms(eng) == 1
  let before = live(eng)
  let #(_, eng) = run(eng, make)
  let eng = collected(eng)
  assert realms(eng) == 1
  assert live(eng) < before + 50
}

// gives the ids of what is gone to others
const more = "var more = Array.from({ length: 3000 }, (_, i) => ({ i })); 0"

// what a program keeps of a realm, and a later program's use of it
fn keeps(make: String, use_it: String) -> String {
  let #(_, eng) =
    run(
      start(),
      "var of = (source) => $262.createRealm().evalScript(source); var held = "
        <> make
        <> "; 0",
    )
  let eng = collected(eng)
  assert realms(eng) == 2
  let #(_, eng) = run(eng, more)
  let eng = collected(eng)
  let #(seen, _) = run(eng, use_it)
  seen
}

pub fn one_thing_of_a_realm_keeps_all_of_it_test() {
  assert keeps(
      "of('let n = 1; (function () { return [++n, [] instanceof Array, new Map([[1, 2]]).size, typeof globalThis.JSON.parse].join() })')",
      "held()",
    )
    == "'2,true,1,function'"
  assert keeps("of('let n = 5; ((x) => x + n).bind(null, 3)')", "held()") == "8"
  assert keeps(
      "of('let n = 1; (function* () { while (true) yield [n++] instanceof Array })()')",
      "held.next().value && held.next().value",
    )
    == "true"
  assert keeps("of('[3, 4]')", "held.map((x) => x + 1).join()") == "'4,5'"
  assert keeps("of('new TypeError(\\\"x\\\")')", "String(held)")
    == "'TypeError: x'"
  assert keeps(
      "of('class A { #p = 7; get p() { return this.#p } }; new A()')",
      "new held.constructor().p",
    )
    == "7"
  assert keeps("of('eval')", "held('[1].concat(2).length')") == "2"
  assert keeps("of('Function')", "held('return [1].concat(2).length')()") == "2"
  assert keeps("of('(s => s)`a${1}b`')", "held.raw.join()") == "'a,b'"
  assert keeps("$262.createRealm().evalScript", "held('[1].length')") == "1"
  assert keeps(
      "of('new Proxy(function () {}, { apply: () => [1, 2].length })')",
      "held()",
    )
    == "2"
}

pub fn a_shadow_realm_or_a_function_of_it_keeps_it_test() {
  assert keeps("new ShadowRealm()", "held.evaluate('[1, 2].length')") == "2"
  assert keeps(
      "new ShadowRealm().evaluate('let n = 1; () => [++n].join()')",
      "held()",
    )
    == "'2'"
}

pub fn a_builtin_cut_off_from_its_functions_lives_on_alone_test() {
  let #(_, eng) =
    run(
      start(),
      "var held = $262.createRealm().global.Array.prototype;
       for (const key of Reflect.ownKeys(held)) delete held[key];
       Object.setPrototypeOf(held, null); 0",
    )
  let eng = collected(eng)
  assert realms(eng) == 1
  let #(_, eng) = run(eng, more)
  let #(seen, _) =
    run(
      collected(eng),
      "held.push = [].push; held.push(3); held[2] = 4;
       Reflect.ownKeys(held).join() + [1].concat(held).length + Array.isArray(held)",
    )
  assert seen == "'0,2,length,push4true'"
}

pub fn a_waiting_job_or_promise_keeps_its_realm_test() {
  assert keeps(
      "{}; of('let n = 4; (async (wait) => { await wait; return [n].length + n })')(new Promise((r) => { held.go = r })).then((v) => { held.got = v })",
      "held.go(); 0",
    )
    == "0"
}

pub fn realms_end_while_one_program_runs_test() {
  let realms_now = fn(ctx: host.Context(Nil), _args, _this) {
    #(Ok(types.mk_int(list.length(ctx.agent.store.meta.realms))), ctx)
  }
  let #(seen, _) =
    run(
      engine.define_fn(start(), "realms", 0, realms_now),
      "let most = 0, n = 0;
       const first = $262.createRealm().evalScript('let z = {}; (function () { return z instanceof Object })');
       for (let i = 0; i < 100; i++) {
         n += $262.createRealm().evalScript('let q = [1, 2]; q.length');
         most = Math.max(most, realms());
       }
       [n, first(), most < 30].join()",
    )
  assert seen == "'200,true,true'"
}
