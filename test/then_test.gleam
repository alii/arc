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
