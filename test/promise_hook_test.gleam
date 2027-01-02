import arc/engine.{type Engine, Returned}
import arc/host
import arc/rt/types.{
  type PromiseEvent, PromiseAfter, PromiseBefore, PromiseMade, PromiseSettled,
  mk_string, mk_undefined,
}
import gleam/option.{None, Some}

fn name(event: PromiseEvent) -> String {
  case event {
    PromiseMade -> "made"
    PromiseBefore -> "before"
    PromiseAfter -> "after"
    PromiseSettled -> "settled"
  }
}

fn new_engine() -> Engine(Nil) {
  engine.new()
  |> engine.define_fn("watch", 1, fn(ctx, args, _this) {
    let listener = host.first_arg(args)
    let hook = fn(ctx, event, promise, parent) {
      let args = [mk_string(name(event)), promise, parent]
      host.call(ctx, listener, mk_undefined(), args)
    }
    #(Ok(mk_undefined()), host.watch_promises(ctx, Some(hook)))
  })
  |> engine.define_fn("unwatch", 0, fn(ctx, _args, _this) {
    #(Ok(mk_undefined()), host.watch_promises(ctx, None))
  })
}

const prelude =
  "
var log = [];
var known = [];
function number(promise) {
  if (!known.includes(promise)) known.push(promise);
  return known.indexOf(promise) + 1;
}
watch((event, promise, parent) => {
  log.push(event + ' ' + number(promise) + (parent ? ' of ' + number(parent) : ''));
});
"

fn eval_string(eng: Engine(Nil), source: String) -> #(String, Engine(Nil)) {
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  #(engine.inspect(eng, value), eng)
}

fn logged(source: String) -> String {
  let #(_, eng) = eval_string(new_engine(), prelude <> source)
  eval_string(eng, "log.join()").0
}

// what these say is what node's v8.promiseHooks gives for the same programs

pub fn then_test() {
  assert logged("Promise.resolve(1).then(() => { log.push('ran') });")
    == "'made 1,settled 1,made 2 of 1,before 2,ran,settled 2,after 2'"
}

pub fn await_test() {
  assert logged(
      "(async () => { log.push('start'); await null; log.push('on') })();",
    )
    == "'made 1,start,made 2 of 1,settled 2,made 3 of 2,before 3,on,settled 1,settled 3,after 3'"
}

pub fn rejection_test() {
  assert logged("Promise.reject(1).catch(() => { log.push('caught') });")
    == "'made 1,settled 1,made 2 of 1,before 2,caught,settled 2,after 2'"
}

pub fn resolved_with_a_promise_test() {
  assert logged(
      "var inner = Promise.resolve(1); new Promise((resolve) => resolve(inner));",
    )
    == "'made 1,settled 1,made 2,before 2,made 3 of 1,after 2,before 3,settled 2,settled 3,after 3'"
}

pub fn resolved_with_a_thenable_test() {
  assert logged(
      "Promise.resolve({ then(resolve) { log.push('then'); resolve(1) } });",
    )
    == "'made 1,before 1,then,settled 1,after 1'"
}

pub fn settles_once_test() {
  assert logged(
      "var settle; new Promise((resolve) => { settle = resolve }); settle(1); settle(2);",
    )
    == "'made 1,settled 1'"
}

pub fn stops_listening_test() {
  assert logged("unwatch(); Promise.resolve(1).then(() => {});") == "''"
}

pub fn awaits_that_began_unwatched_go_on_test() {
  assert logged(
      "
      unwatch();
      (async () => { await null; log.push('on') })();
      watch((event) => log.push(event));
      ",
    )
    == "'on,settled'"
}

pub fn keeps_nothing_of_when_it_was_set_test() {
  let #(_, eng) =
    eval_string(
      new_engine(),
      "var weak; (() => { var left = {}; weak = new WeakRef(left); watch(() => {}) })();",
    )
  let eng = engine.collect_garbage(eng)
  assert eval_string(eng, "String(weak.deref())").0 == "'undefined'"
}
