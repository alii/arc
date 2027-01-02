//// for await and async generators: what a program can tell of their steps.

import arc/engine.{Returned}
import gleam/bool

// what the program logs, its jobs included
fn logged(source: String) -> String {
  let start = "var out = []; const log = (...a) => { out.push(a.join(' ')); };"
  let assert Ok(#(Returned(_), eng)) =
    engine.eval(engine.new(), start <> source)
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, "out.join(', ')")
  engine.inspect(eng, value)
}

pub fn next_is_looked_up_once_and_done_read_each_step_test() {
  assert logged(
      "const made = (key) => { let i = 0; return { get next() { log('next'); return () => ({ get done() { log('done'); return i > 1; }, get value() { log('value'); return i++; } }); }, [key]() { return this; } }; };
  (async () => {
    for await (const x of made(Symbol.asyncIterator)) log(x);
    for await (const x of made(Symbol.iterator)) log(x);
  })();",
    )
    == "'next, done, value, 0, done, value, 1, done, next, done, value, 0, done, value, 1, done, value'"
}

pub fn leaving_a_loop_closes_its_iterator_test() {
  assert logged(
      "const made = (n) => { let i = 0; return { next() { return Promise.resolve({ done: false, value: i++ }); }, return(v) { log('closed', n, v); return Promise.resolve({}); }, [Symbol.asyncIterator]() { return this; } }; };
  async function* g() { try { for await (const x of made('g')) yield x; } finally { log('finally'); } }
  async function* labels() { outer: for await (const y of ['a', 'b']) for await (const x of made(y)) { if (x) continue outer; yield y; } }
  (async () => {
    const it = g(); await it.next(); await it.next();
    log(JSON.stringify(await it.return(7)));
    for await (const q of labels()) log(q);
    log(await (async () => { for await (const x of made('f')) return x; })());
    try { for await (const x of made('t')) throw 'thrown'; } catch (e) { log(e); }
    for await (const x of made('b')) break;
  })();",
    )
    == "'closed g , finally, {\"value\":7,\"done\":true}, a, closed a , b, closed b , closed f , 0, closed t , thrown, closed b '"
}

pub fn what_closing_throws_is_caught_around_the_loop_test() {
  assert logged(
      "const made = (close) => ({ [Symbol.asyncIterator]() { return { next: () => ({ done: false, value: 1 }), return: close }; } });
  const sync = (close) => ({ [Symbol.iterator]() { return { next: () => ({ done: false, value: 1 }), return: close }; } });
  const kinds = { three: 3, throws() { throw 'thrown'; }, rejects() { const p = Promise.reject('rejected'); p.catch(() => {}); return p; }, five: () => 5, none: undefined };
  (async () => {
    for (const k in kinds) for (const it of [made(kinds[k]), sync(kinds[k])]) {
      const f = async () => { try { for await (const q of it) return 'left'; } catch (e) { return e.name || e; } };
      const g = async function* () { try { for await (const q of it) yield q; } catch (e) { return e.name || e; } };
      const i = g(); await i.next();
      log(k, await f(), (await i.return('r')).value);
    }
  })();",
    )
    == "'three TypeError TypeError, three TypeError TypeError, throws thrown thrown, throws thrown thrown, rejects rejected rejected, rejects left r, five TypeError TypeError, five TypeError TypeError, none left r, none left r'"
}

pub fn turns_of_a_loop_among_other_jobs_test() {
  assert logged(
      "async function* own() { yield 1; yield Promise.resolve(2); return 3; }
  const made = (give) => ({ [Symbol.asyncIterator]() { let i = 0; return { next: () => give({ done: i > 1, value: i++ }) }; } });
  const loop = async (name, it) => { for await (const x of it) log(name + x); log(name); };
  loop('array', [1, Promise.resolve(2)]);
  loop('own', own());
  loop('plain', made(r => r));
  loop('promise', made(r => Promise.resolve(r)));
  loop('thenable', made(r => ({ then(a) { a(r); } })));
  let p = Promise.resolve();
  for (let i = 1; i < 12; i++) p = p.then(() => log(i));",
    )
    == "'plain0, promise0, 1, array1, own1, plain1, promise1, thenable0, 2, plain, promise, 3, array2, own2, thenable1, 4, 5, array, own, thenable, 6, 7, 8, 9, 10, 11'"
}

pub fn changes_a_loop_can_see_test() {
  assert logged(
      "async function* own() { yield 1; yield 2; }
  const run = async (name) => { const r = []; for await (const x of own()) r.push(x); for await (const x of [3, Promise.resolve(4)]) r.push(x); for await (const x of new Map([[5, 6]])) r.push(x); log(name, r.join()); };
  const { then, constructor } = Promise.prototype, { next } = own.prototype.__proto__;
  (async () => {
    await run('before');
    let n = 0;
    Promise.prototype.then = function (...a) { n++; return then.apply(this, a); };
    await run('then'); log(n);
    Promise.prototype.then = then; n = 0;
    Object.defineProperty(Promise.prototype, 'constructor', { get() { n++; return constructor; }, configurable: true });
    await run('constructor'); log(n);
    Object.defineProperty(Promise.prototype, 'constructor', { value: constructor, writable: true, configurable: true }); n = 0;
    Object.defineProperty(Object.prototype, 'then', { get() { n++; }, configurable: true });
    await run('object'); log(n);
    delete Object.prototype.then; n = 0;
    own.prototype.__proto__.next = function (...a) { n++; return next.apply(this, a); };
    await run('next'); log(n);
  })();",
    )
    == "'before 1,2,3,4,5,6, then 1,2,3,4,5,6, 0, constructor 1,2,3,4,5,6, 10, object 1,2,3,4,5,6, 9, next 1,2,3,4,5,6, 3'"
}

pub fn a_rejecting_promise_from_a_sync_iterator_test() {
  assert logged(
      "const boom = () => Promise.reject('boom');
  const made = { [Symbol.iterator]() { return { next: () => ({ done: false, value: boom() }) }; } };
  (async () => {
    for (const it of [[1, boom()], new Set([boom()]), made]) try { for await (const x of it) log(x); } catch (e) { log('caught', e); }
    const last = { [Symbol.iterator]() { let i = 0; return { next: () => i++ ? { done: true, value: Promise.reject('last') } : { done: false, value: 'one' } }; } };
    try { for await (const x of last) log(x); } catch (e) { log('caught', e); }
  })();",
    )
    == "'1, caught boom, caught boom, caught boom, one, caught last'"
}

pub fn requests_wait_for_their_turn_test() {
  assert logged(
      "async function* g() { log('got', yield 1); try { log('got', yield 2); } catch (e) { log('caught', e); yield 'c'; } finally { log('finally'); } return 9; }
  const it = g(), show = (n) => (r) => log(n, r.value, r.done);
  it.next('a').then(show('first')); it.next('b').then(show('second')); it.throw('t').then(show('third')); it.next().then(show('fourth')); it.next().then(show('fifth')); it.return(Promise.resolve('r')).then(show('sixth'));
  async function* self() { inner.next().then(show('inner')); yield 's'; yield 't'; }
  const inner = self(); inner.next().then(show('outer'));
  const shared = g();
  (async () => { for await (const x of shared) log('loop', x); })();
  shared.next('z').then(show('beside'));",
    )
    == "'got b, got z, first 1 false, caught t, outer s false, loop 1, got , finally, second 2 false, finally, inner t false, beside 2 false, third c false, fourth 9 true, fifth  true, sixth r true'"
}

pub fn what_a_generator_does_when_asked_comes_before_the_loop_test() {
  assert logged(
      "async function* early() { self.next().then((r) => log('inner', r.done)); Promise.resolve().then(() => log('job')); }
  const self = early(), throws = (async function* () { beside.next().then((r) => log('beside', r.done)); throw 'thrown'; })(), beside = throws;
  const { constructor } = Promise.prototype, reads = (get) => Object.defineProperty(Promise.prototype, 'constructor', { get, configurable: true });
  async function* changes(get, n) { reads(get); while (n--) yield n; }
  const loop = async (name, it) => { try { for await (const x of it) log(name, x); log(name); } catch (e) { log(name, 'caught', e); } };
  const turns = (n) => new Promise((r) => { const go = () => n-- ? then.call(tick, go) : r(); go(); }), { then } = Promise.prototype, tick = Promise.resolve();
  (async () => {
    loop('early', self); loop('throws', throws); await turns(20);
    for (const n of [0, 2]) {
      loop('read', changes(() => { log('constructor'); return constructor; }, n)); await turns(20);
      loop('other', changes(() => undefined, n)); loop('after', [1, tick]); then.call(tick, () => log('a')).then(() => log('b')); await turns(30);
      let left = 1; loop('throwing', changes(() => { if (left-- > 0) throw 'got'; return constructor; }, n)); loop('sync', [3]); await turns(20);
      const plain = { [Symbol.iterator]() { let i = 0; return { next() { reads(() => { log('late'); return constructor; }); if (i++) throw 'end'; return { done: false, value: i }; } }; } };
      reads(() => constructor); loop('plain', plain); await turns(20);
    }
  })();",
    )
    == "'job, inner true, early, beside true, throws caught thrown, constructor, constructor, constructor, read, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, a, b, other, after 1, after , after, throwing caught got, sync 3, sync, late, late, late, late, plain 1, late, late, late, plain caught end, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, constructor, constructor, constructor, constructor, read 1, constructor, constructor, constructor, constructor, constructor, read 0, constructor, constructor, constructor, read, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, constructor, a, b, other 1, after 1, other 0, after , other, after, throwing caught got, sync 3, sync, late, late, late, late, plain 1, late, late, late, plain caught end, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late, late'"
}

// an engine saved while loops wait, and taken up again
pub fn loops_wait_through_a_snapshot_test() {
  let assert Ok(#(Returned(_), eng)) =
    engine.eval(
      engine.new(),
      "var out = [], go = [];
  const log = (...a) => { out.push(a.join(' ')); }, later = (v) => new Promise(r => go.push(() => r(v)));
  async function* own() { try { yield later(1); log('sent', yield later(2)); await later(0); yield 3; } finally { log('finally'); } }
  async function* over(it) { for await (const x of it) yield x; }
  const made = { [Symbol.asyncIterator]() { let i = 0; return { next: () => later({ done: i > 1, value: i++ }) }; } };
  const loop = async (name, it) => { for await (const x of it) log(name, x); log(name); };
  loop('array', [later('a'), 'b', later('c')]); loop('own', own()); loop('over', over(own())); loop('made', made); loop('set', over(new Set([later('x'), 'y'])));
  const held = own(); held.next().then(r => log('held', r.value)); held.next().then(r => log('held', r.value)); held.return('r').then(r => log('held', r.value, r.done));",
    )
  let eng = take_turns(eng, 12)
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, "out.join(', ')")
  assert engine.inspect(eng, value)
    == "'made 0, array a, own 1, held 1, array b, over 1, set x, array c, array, set y, set, made 1, held 2, finally, own 2, sent , held r true, over 2, sent , made, own 3, finally, own, over 3, finally, over'"
}

fn take_turns(eng: engine.Engine(Nil), left: Int) -> engine.Engine(Nil) {
  use <- bool.guard(left == 0, eng)
  let assert Ok(saved) = engine.serialize(eng)
  let assert Ok(eng) = engine.deserialize(saved)
  let assert Ok(#(Returned(_), eng)) =
    engine.eval(eng, "for (const f of go.splice(0)) f();")
  take_turns(eng, left - 1)
}
