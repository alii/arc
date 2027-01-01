//// Promises, and who can tell how they were settled.

import arc/engine.{Returned}

// what the program logs, its jobs included
fn logged(source: String) -> String {
  let start = "var out = []; const log = (...a) => { out.push(a.join(' ')); };"
  let assert Ok(#(Returned(_), eng)) =
    engine.eval(engine.new(), start <> source)
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, "out.join(', ')")
  engine.inspect(eng, value)
}

pub fn combinators_of_engine_promises_test() {
  assert logged(
      "(async () => {
    log(JSON.stringify(await Promise.all([1, Promise.resolve(2), new Promise(r => r(3))])));
    log(JSON.stringify(await Promise.allSettled([1, Promise.reject('x')])));
    log(await Promise.any([Promise.reject(1), 5]), await Promise.race([new Promise(() => {}), 7]));
    log((await Promise.all([])).length);
    await Promise.any([Promise.reject(1), 2].slice(0, 1)).catch(e => log(e.name, e.message, e.errors.join()));
    await Promise.any([]).catch(e => log(e.errors.length));
    await Promise.all([1, Promise.reject('first'), Promise.reject('second')]).catch(log);
  })()",
    )
    == "'[1,2,3], [{\"status\":\"fulfilled\",\"value\":1},{\"status\":\"rejected\",\"reason\":\"x\"}], 5 7, 0, AggregateError All promises were rejected 1, 0, first'"
}

pub fn order_of_turns_test() {
  assert logged(
      "let p = Promise.resolve();
  for (let i = 1; i < 9; i++) p = p.then(() => log(i));
  Promise.all([1, Promise.resolve(1)]).then(() => log('all'));
  Promise.race([1]).then(() => log('race'));
  Promise.any([1]).then(() => log('any'));
  new Promise(r => r(Promise.resolve(1))).then(() => log('adopted'));
  (async () => { await 1; log('awaited'); return Promise.resolve(1); })().then(() => log('returned'));
  (async () => 1)().then(() => log('done'));",
    )
    == "'1, awaited, done, 2, all, race, any, 3, adopted, 4, returned, 5, 6, 7, 8'"
}

pub fn a_promise_is_resolved_once_test() {
  assert logged(
      "let no, yes;
  new Promise((a, b) => { a({ then(x, y) { yes = x; no = y; } }); a(1); b(2); }).then(v => log('a', v), log);
  Promise.resolve().then(() => { yes(3); no(4); yes(5); });
  new Promise((a, b) => a({ get then() { a(6); b(7); return undefined; } })).then(v => log('b', typeof v));
  const late = Promise.resolve({});
  Promise.prototype.then.call(late, v => { v.then = x => x('later'); });
  Promise.race([late, late.then(() => { throw 8; })]).then(v => log('c', v), e => log('d', e));",
    )
    == "'b object, a 3, c later'"
}

pub fn replaced_methods_are_called_test() {
  assert logged(
      "const { then } = Promise.prototype, { resolve } = Promise;
  Promise.prototype.then = function (...a) { log('then'); return then.apply(this, a); };
  Promise.resolve = function (v) { log('resolve'); return resolve.call(this, v); };
  Promise.all([1, 2]);
  (async () => Promise.reject(0))().catch(() => {});
  (async () => { await 1; log('awaited'); })();
  Promise.prototype.then = then;
  Promise.resolve = resolve;
  const own = Promise.resolve(3);
  own.then = function (a, b) { log('own'); return then.call(this, a, b); };
  Promise.all([own]);
  new Promise(r => r(own)).then(log);",
    )
    == "'resolve, then, resolve, then, then, own, then, awaited, own, 3'"
}

pub fn await_asks_a_promise_for_its_constructor_test() {
  assert logged(
      "class Sub extends Promise {}
  const changed = Promise.resolve(1);
  changed.constructor = Sub;
  const broken = Promise.resolve(2);
  Object.defineProperty(broken, 'constructor', { get() { throw 'broken'; } });
  (async () => {
    log(await changed, await new Sub(r => r(3)));
    try { await broken; } catch (e) { log(e); }
    try { for await (const x of (async function* () { yield 4; return broken; })()) log(x); } catch (e) { log('again', e); }
  })();
  Promise.resolve().then(() => log(1)).then(() => log(2)).then(() => log(3)).then(() => log(4)).then(() => log(5));",
    )
    == "'1, 2, 3, 4, 5, 1 3, broken, 4, again broken'"
}

pub fn async_generator_return_awaits_test() {
  assert logged(
      "async function* value() { yield 1; return Promise.resolve(2); }
  async function* error() { try { return Promise.reject(3); } catch (e) { log('caught', e); return 4; } finally { log('finally'); } }
  (async () => {
    const it = value();
    log((await it.next()).value, (await it.next()).value);
    log((await error().next()).value);
  })();",
    )
    == "'1 2, caught 3, finally, 4'"
}
