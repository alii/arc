//// Promise.prototype.then where the engine does it without leaving the loop, and
//// what makes it take the long way. The expected answers are Node's.

import arc/engine.{Returned}

const program =
  "
const out = [];
const log = x => out.push(x);
// order of jobs, adoption takes two more turns
Promise.resolve().then(() => log('a1')).then(() => log('a2')).then(() => log('a3')).then(() => log('a4')).then(() => log('a5'));
Promise.resolve().then(() => Promise.resolve('b')).then(log);
new Promise(r => r(Promise.resolve('c'))).then(log);
(async () => { await null; log('d1'); await null; log('d2'); })();
// what isn't callable passes on
Promise.resolve('e').then(undefined, 5).then(null).then({}).then().then(log);
Promise.reject('f').then(log).then(log, x => log('caught ' + x)).then(x => log(x));
// throwing, and throwing in the handler of a rejection
Promise.resolve(1).then(() => { throw 'g'; }).then(log).catch(x => { throw x + '!'; }).catch(log);
// a thenable and a promise with its own then
Promise.resolve(1).then(() => ({ then(r) { log('h called'); r('h'); } })).then(log);
const own = Promise.resolve('i'); own.then = function (f) { log('own then'); return Promise.prototype.then.call(this, f); };
Promise.resolve(1).then(() => own).then(log);
// two reactions on one pending promise run in order
let go; const p = new Promise(r => { go = r; }); p.then(x => log('j1' + x)); p.then(x => log('j2' + x)); p.then(undefined, log); go(7);
// a child resolved with itself
const self = Promise.resolve(1).then(() => self); self.catch(e => log(e.constructor.name + ' ' + e.message));
// subclass and species
class P extends Promise { then(...a) { log('P then'); return super.then(...a); } }
const sub = P.resolve(1).then(x => x); log(sub instanceof P);
// child with a property, and a child resolved with a function
const child = Promise.resolve('k').then(x => x); child.extra = 1; child.then(log);
Promise.resolve(1).then(() => function named() {}).then(f => log(f.name));
// native, bound and async callbacks
Promise.resolve([1, 2]).then(Array.isArray).then(log);
Promise.resolve(2).then(Math.pow.bind(null, 3)).then(log);
Promise.resolve(3).then(async x => { await null; return x + 1; }).then(log);
Promise.resolve(3).then(class {}).catch(e => log(e.constructor.name));
setTimeoutLike();
function setTimeoutLike() { let q = Promise.resolve(); for (let i = 0; i < 40; i++) q = q.then(() => {}); q.then(() => {
  // the prototype's then and the species changed while jobs wait
  const was = Promise.prototype.then; const inner = Promise.resolve('l');
  const r = Promise.resolve(0).then(() => inner);
  r.then(x => { log(x); });
  Promise.prototype.then = function (...a) { log('patched'); return was.apply(this, a); };
  Promise.resolve(0).then(() => { Promise.prototype.then = was; log('back'); });
  let q2 = Promise.resolve(); for (let i = 0; i < 20; i++) q2 = was.call(q2, () => {}); was.call(q2, () => {
    Object.defineProperty(Promise, Symbol.species, { get() { return P; } });
    const s = Promise.resolve(1).then(x => x); out.push(s instanceof P);
    globalThis.result = out.join('|');
  });
}); }
"

pub fn then_runs_everything_in_order_test() {
  let assert Ok(#(_, eng)) = engine.eval(engine.new(), program)
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, "result")
  assert engine.inspect(eng, value)
    == "'P then|true|a1|d1|j17|j27|a2|d2|caught f|h called|own then|TypeError Chaining cycle detected for promise|k|named|true|9|TypeError|a3|c|9|h|a4|b|g!|i|4|a5|e|patched|back|patched|l|true'"
}

const catch_and_finally =
  "
var out = []; const log = (...a) => out.push(a.join(' '));
const R = x => Promise.reject(x), P = x => Promise.resolve(x);
function ticks(n, name) { let p = P(); for (let i = 1; i <= n; i++) p = p.then(() => log(name + i)); }
ticks(9, 't');
P(1).finally(() => log('f1')).then(v => log('v1', v));
R(2).finally(() => log('f2')).catch(v => log('v2', v));
P(3).finally(() => { throw 33; }).then(v => log('bad'), v => log('v3', v));
R(4).finally(() => R(44)).catch(v => log('v4', v));
P(5).finally(() => P('ignored')).then(v => log('v5', v));
P(6).finally(() => ({ then(r) { log('then6'); r(); } })).then(v => log('v6', v));
P(7).finally().then(v => log('v7', v)); R(8).finally(8).catch(v => log('v8', v));
P(9).catch(() => log('bad')).then(v => log('v9', v)); R(10).catch().catch(v => log('v10', v));
R(11).catch(v => { throw v + 1; }).catch(v => log('v11', v)); R(12).then(log).then(log).catch(v => log('v12', v));
R(13).then(undefined, v => R(v + 1)).catch(v => log('v13', v));
const late = R(14); late.catch(v => log('v14', v)); late.catch(v => log('v14b', v)); late.finally(() => log('f14')).catch(() => 0);
let give, fail; const wait = new Promise((a, b) => { give = a; fail = b; });
wait.catch(v => log('v15', v)).then(v => log('v15b', v)); wait.finally((...a) => log('f15', a.length)).catch(v => log('v15c', v)); wait.then(log, v => log('v15d', v));
P().then(() => fail(15));
class Sub extends Promise {} const s = new Sub((_, r) => r(16)); const c = s.catch(v => log('v16', v)); const sf = s.finally(() => 0); log(c instanceof Sub, sf instanceof Sub); sf.catch(() => 0); s.catch(() => 0); c.finally(() => log('f16'));
const own = R(17); own.then = function (a, b) { log('own then', typeof a, typeof b); return 'mine'; }; log(own.catch(() => 0), own.finally(() => 0)); Promise.prototype.then.call(own, 0, () => 0);
for (const bad of [1, undefined, {}]) for (const k of ['catch', 'finally']) try { Promise.prototype[k].call(bad, () => 0); } catch (e) { log(k, e.constructor.name); }
R(18).finally(async () => { await 1; log('f18'); await 2; }).catch(v => log('v18', v));
P(19).finally(() => { Promise.prototype.then = function (a, b) { log('patched', typeof a, typeof b); Promise.prototype.then = T; return T.call(this, a, b); }; return P(0); }).then(v => log('v19', v)); const T = Promise.prototype.then;
P(20).then(() => P(20).finally(() => 1)).then(v => log('v20', v));
log(Promise.prototype.catch.length, Promise.prototype.finally.length);
"

pub fn catch_and_finally_test() {
  let assert Ok(#(_, eng)) = engine.eval(engine.new(), catch_and_finally)
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, "out.join('|')")
  assert engine.inspect(eng, value)
    == "'true true|own then undefined function|own then function function|mine mine|catch TypeError|finally TypeError|catch TypeError|finally TypeError|catch TypeError|finally TypeError|1 1|t1|f1|f2|v14 14|v14b 14|f14|v16 16|patched function undefined|t2|v3 33|then6|v7 7|v8 8|v9 9|v10 10|v11 12|v15 15|f15 0|v15d 15|f16|f18|t3|v12 12|v15b 28|t4|v1 1|v2 2|v4 44|v5 5|v13 14|v19 19|t5|v6 6|v15c 15|t6|v18 18|v20 20|t7|t8|t9'"
}
