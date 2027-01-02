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

pub fn await_of_a_pending_promise_test() {
  assert logged(
      "let yes, no;
  const late = new Promise(r => { yes = r; }), bad = new Promise((_, r) => { no = r; });
  const wait = async (p, name) => { try { log(name, await p); } catch (e) { log(name, 'threw', e); } finally { log(name, 'done'); } };
  wait(late, 'a'); wait(bad, 'b'); late.then(v => log('then', v)); wait(late, 'c');
  Promise.resolve().then(() => { no('x'); yes('y'); wait(late, 'd'); wait(bad, 'e'); });",
    )
    == "'b threw x, b done, a y, a done, then y, c y, c done, d y, d done, e threw x, e done'"
}

pub fn await_when_promises_have_another_constructor_test() {
  assert logged(
      "const ticks = (p) => { for (let i = 1; i < 6; i++) p = p.then(() => log(i)); };
  const own = Promise.resolve('own');
  Object.defineProperty(Promise.prototype, 'constructor', { get() { log('asked'); return Promise; }, configurable: true });
  (async () => log(await own))();
  Object.defineProperty(Promise.prototype, 'constructor', { value: class extends Promise {}, configurable: true });
  (async () => log(await own, 'wrapped'))();
  Object.defineProperty(Promise.prototype, 'constructor', { value: Promise, configurable: true });
  ticks(Promise.resolve());",
    )
    == "'asked, own, 1, 2, own wrapped, 3, 4, 5'"
}

pub fn a_call_of_an_async_function_test() {
  assert logged(
      "const o = {
    async loose() { return typeof this; },
    async strict() { 'use strict'; await 0; return typeof this; },
    async fails(a) { if (a) throw a; await 0; throw a + 1; },
    async args(a, b = a + 1, ...c) { await 0; return [a, b, c.length, arguments.length, this === o]; },
  };
  const { loose, strict } = o;
  (async () => {
    log(await loose(), await loose.call(1), await strict(), await strict.call(1));
    for (const a of [0, 5]) try { await o.fails(a); } catch (e) { log('threw', e); }
    log(await o.args(1), await o.args(1, 2, 3, 4));
    let depth = 0;
    const deep = async () => { depth++; await deep(); };
    await deep().catch(e => log(e.name, depth > 100));
    const sum = async n => n ? n + await sum(n - 1) : 0;
    log(await sum(200));
  })();",
    )
    == "'object object undefined number, threw 1, threw 5, 1,2,0,1,true 1,2,2,4,true, RangeError true, 20100'"
}

// what is fulfilled already is counted in one turn for all of them, and every
// other job still sees the order that a turn for each of them gives
pub fn many_settled_promises_among_other_jobs_test() {
  assert logged(
      "const P=Promise, tick=(n,name)=>{let p=P.resolve();for(let i=0;i<n;i++)p=p.then(()=>{log(name,i)})};
const late=(v,n,bad)=>new P((f,r)=>{let p=P.resolve();for(let i=0;i<n;i++)p=p.then(()=>{});p.then(()=>bad?r(v):f(v))});
tick(4,'before');
P.all([1,P.resolve(2),'x',P.resolve({a:1})]).then(v=>log('all',JSON.stringify(v)));
tick(4,'mid');
P.all([1,P.resolve(2),late(3,2),P.resolve(4)]).then(v=>log('late',v));
P.all([1,P.reject('no'),P.resolve(2),P.reject('later')]).then(v=>log('?',v),e=>log('rejected',e));
P.all([late(1,3),P.resolve(2),P.reject('no2')]).catch(e=>log('rejected',e));
P.allSettled([1,P.reject('no'),P.resolve(2),late(5,3),late(6,1,true)]).then(v=>log('settled',JSON.stringify(v)));
P.allSettled([1,2]).then(v=>log('settled2',JSON.stringify(v)));
P.any([P.reject(1),P.resolve(2),3]).then(v=>log('any',v)); P.race([late(1,1),P.resolve(2),3]).then(v=>log('race',v));
tick(4,'after'); P.all([]).then(v=>log('none',v.length));
P.all(new Set([1,P.resolve(2)])).then(v=>log('set',v)); P.all([{then(f){log('then called');f(9)}},1]).then(v=>log('thenable',v));
class Q extends P{}; Q.all([1,2]).then(v=>log('sub',v)); P.all([Q.resolve(1),2]).then(v=>log('subvalue',v));
(async()=>{for(let i=0;i<3;i++){const r=await P.all([1,2,3].map(async x=>{if(x==2)await null;return x*i}));log('loop',r)}})();
(async()=>{try{await P.all([1,2,3].map(async x=>{if(x==2)throw new Error('e'+x);return x}))}catch(e){log('caught',e.message)}})();",
    )
    == "'before 0, mid 0, after 0, none 0, then called, before 1, all [1,2,\"x\",{\"a\":1}], mid 1, rejected no, rejected no2, settled2 [{\"status\":\"fulfilled\",\"value\":1},{\"status\":\"fulfilled\",\"value\":2}], any 2, race 2, after 1, set 1,2, sub 1,2, caught e2, before 2, mid 2, after 2, thenable 9,1, loop 0,0,0, before 3, mid 3, after 3, subvalue 1,2, late 1,2,3,4, settled [{\"status\":\"fulfilled\",\"value\":1},{\"status\":\"rejected\",\"reason\":\"no\"},{\"status\":\"fulfilled\",\"value\":2},{\"status\":\"fulfilled\",\"value\":5},{\"status\":\"rejected\",\"reason\":6}], loop 1,2,3, loop 2,4,6'"
}
