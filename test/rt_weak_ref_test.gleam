import arc/engine.{type Engine, Returned}
import arc/host.{Context}
import arc/interp/entry
import arc/rt/call as rt_call
import arc/rt/gc as rt_gc
import arc/rt/obj as rt_obj
import arc/rt/types.{
  type Agent, type Handle, type JsVal, KHandle, KUndef, UnitOrigin, classify,
  mk_object,
}
import arc/script
import rt_helpers.{agent, call_method, global}

fn handle(v: JsVal) -> Handle {
  let assert KHandle(h) = classify(v)
  h
}

fn new_weak_ref(st: Agent, target: JsVal) -> #(JsVal, Agent) {
  let #(ctor, st) = global(st, "WeakRef")
  let #(h, st) = rt_call.construct(st, ctor, [target], ctor)
  #(mk_object(h), st)
}

pub fn deref_returns_target_test() {
  let st = agent()
  let #(target, st) = rt_obj.new_object_literal(st)
  let #(ref, st) = new_weak_ref(st, target)
  let #(got, _st) = call_method(st, ref, "deref", [])
  assert got == target
}

pub fn target_is_weak_test() {
  let st = agent()
  let #(target, st) = rt_obj.new_object_literal(st)
  let #(ref, st) = new_weak_ref(st, target)
  let st = rt_gc.collect(st, [handle(ref), handle(target)])
  assert rt_gc.is_live(st, handle(target))
  let #(got, st) = call_method(st, ref, "deref", [])
  assert got == target
  let st = rt_gc.collect(rt_gc.end_job(st), [handle(ref)])
  assert !rt_gc.is_live(st, handle(target))
  let #(_fresh, st) = rt_obj.new_object_literal(st)
  let #(got, _st) = call_method(st, ref, "deref", [])
  assert classify(got) == KUndef
}

pub fn a_gc_asked_for_in_a_run_frees_what_was_made_before_it_test() {
  let st = agent()
  let #(target, st) = rt_obj.new_object_literal(st)
  let #(ref, st) = new_weak_ref(st, target)
  let st = rt_gc.end_job(st) |> rt_gc.collect_soon
  let st = rt_gc.collect_in_run(st, [handle(ref)], st.next_id)
  assert rt_gc.is_live(st, handle(target))
  let st = rt_gc.maybe_collect(st)
  assert !rt_gc.is_live(st, handle(target))
}

fn run(eng: Engine(Nil), source: String) -> #(String, Engine(Nil)) {
  let assert Ok(#(Returned(value:), eng)) = engine.eval(eng, source)
  #(engine.inspect(eng, value), eng)
}

// enough new objects for many collections, full ones among them
const churn = "var churn = () => { for (let i = 0; i < 50000; i++) ({}); };"

pub fn target_lives_until_the_job_ends_test() {
  let #(_, eng) = run(engine.new(), churn <> "var seen = [], refs = {};
      refs.made = new WeakRef({}); churn(); seen.push(typeof refs.made.deref());
      let many = []; for (let i = 0; i < 10000; i++) many.push(new WeakRef({ i }));
      seen.push(many.every((ref, i) => ref.deref().i === i));
      var later = Promise.resolve().then(() => {
        refs.inJob = new WeakRef({}); churn(); seen.push(typeof refs.inJob.deref());
      }).then(churn).then(() => seen.push(typeof refs.inJob.deref()));
      0")
  let #(seen, eng) = run(eng, "seen.join()")
  assert seen == "'object,true,object,undefined'"
  let #(seen, _) = run(engine.collect_garbage(eng), "typeof refs.made.deref()")
  assert seen == "'undefined'"
}

pub fn deref_holds_the_target_until_the_job_ends_test() {
  let #(_, eng) =
    run(engine.new(), churn <> "var held = {}, ref = new WeakRef(held); 0")
  let #(seen, eng) =
    run(
      eng,
      "ref.deref(); held = null; churn();
      const first = typeof ref.deref(); churn(); first + typeof ref.deref()",
    )
  assert seen == "'objectobject'"
  let #(seen, _) = run(engine.collect_garbage(eng), "typeof ref.deref()")
  assert seen == "'undefined'"
}

pub fn jobs_run_from_a_job_let_go_of_nothing_test() {
  let st = entry.link(agent())
  let #(target, st) = rt_obj.new_object_literal(st)
  let #(ref, st) = new_weak_ref(st, target)
  let origin = UnitOrigin(name: "test", first_line: 1, referrer: "test")
  let #(compiled, st) =
    script.compile(st, "Promise.resolve().then(() => 0); 0", origin)
  let assert Ok(compiled) = compiled
  let #(result, st) = script.with_own_jobs(st, script.run(_, compiled))
  let assert Ok(_) = result
  let st = rt_gc.collect(st, [handle(ref)])
  assert rt_gc.is_live(st, handle(target))
}

pub fn symbol_target_test() {
  let #(seen, _) =
    run(engine.new(), "new WeakRef(Symbol('s')).deref().description")
  assert seen == "'s'"
}

// several collections happen in the loop, and one in full
pub fn many_targets_live_until_the_job_ends_and_no_longer_test() {
  let count = "refs.filter(ref => ref.deref() !== undefined).length"
  let eng = engine.new() |> engine.with_host_hooks(rt_helpers.quiet_hooks())
  let assert Ok(#(Returned(alive), eng)) =
    engine.eval(eng, "var refs = [], kept = [];
       for (let i = 0; i < 20000; i++) {
         const target = { i };
         if (i % 100 === 0) kept.push(target);
         refs.push(new WeakRef(target));
       }
       " <> count)
  assert engine.inspect(eng, alive) == "20000"
  let #(Nil, eng) =
    engine.with_context(eng, fn(ctx) {
      #(Nil, Context(..ctx, agent: rt_gc.collect(ctx.agent, [])))
    })
  let assert Ok(#(Returned(alive), eng)) = engine.eval(eng, count)
  assert engine.inspect(eng, alive) == "200"
  let assert Ok(#(Returned(right), eng)) =
    engine.eval(eng, "refs.every((ref, i) => ref.deref() === kept[i / 100])")
  assert engine.inspect(eng, right) == "true"
}
