//// The engine leaves out promises, jobs and functions that no program can see. What
//// does show, such as the turn that each step takes, is as in Node

import arc/engine.{Returned}

const program =
  "
var out = [];
const show = v => { try { return v === null ? 'null' : typeof v === 'object' ? (Array.isArray(v) ? '[' + v.map(show).join(',') + ']' : v instanceof Error ? v.name + ':' + v.message + (v.errors ? show(v.errors) : '') : '{' + Object.keys(v).map(k => k + ':' + show(v[k])).join(',') + '}') : typeof v === 'function' ? 'fn' : String(v) } catch (e) { return 'E' + e } };
const log = (...a) => out[out.length - 1] += ' | ' + a.map(show).join(' ');
const sleep = n => { let p = Promise.resolve(); for (let i = 0; i < n; i++) p = p.then(() => {}); return p };
const ticks = async (name, n) => { for (let i = 0; i < n; i++) { await 0; log(name + i) } };
const cases = [];
const add = (name, f) => cases.push([name, f]);
const P = Promise, proto = P.prototype, then0 = proto.then, fin0 = proto.finally, catch0 = proto.catch;
const results = { undef: () => undefined, ful: () => P.resolve(5), rej: () => P.reject('r'), pend: () => sleep(2), thr: () => { throw 't' }, thenable: () => ({ then(f) { log('thenable'); f(3) } }) };
const values = { num: 1, obj: { x: 1 }, late: null, getter: null };
for (const r in results) for (const v in values) add('finally ' + r + ' ' + v, async () => {
  let val = values[v];
  if (v === 'late') { val = { l: 1 } }
  if (v === 'getter') { let n = 0; val = { get then() { log('v.then' + n++); return undefined } } }
  const p = (async () => { await 0; if (v === 'late') sleep(4).then(() => { val.then = f => { log('late then'); f('late') } }); return val })();
  p.finally(results[r]).then(x => log('ok', x), e => log('bad', e));
  ticks('t', 9);
  P.reject(val).finally(results[r]).then(x => log('rok', x), e => log('rbad', e === val));
  await sleep(14);
});
const made = { f: () => P.resolve(1), o: () => P.resolve({ k: 1 }), n: () => 4, p: () => sleep(1).then(() => 'p'), q: () => sleep(3).then(() => 'q'), r: () => P.reject('r'), s: () => sleep(2).then(() => { throw 's' }), x: () => { const a = P.resolve('x'); a.extra = 1; return a }, t: () => ({ then(f) { log('T'); f('T') } }), c: () => (class Q extends P {}).resolve('c'), h: () => (() => { const a = P.reject('h'); a.catch(() => {}); return a })() };
const mixes = ['fn', 'fp', 'pf', 'fr', 'rp', 'fsp', 'nnnn', 'xfp', 'cf'];
for (const way of ['all', 'allSettled']) for (const m of mixes) add(way + ' ' + m, async () => {
  ticks('t', 9);
  const items = [...m].map(c => made[c]());
  P[way](items).then(x => log('ok', x), e => log('bad', e));
  await sleep(1);
  P[way](new Set(items)).then(x => log('ok2', x), e => log('bad2', e));
  await sleep(14);
});
const execs = { zero() { return new P(function () { log(arguments.length, typeof arguments[0], typeof arguments[1]) }) }, one: () => new P(r => r(1)), rest: () => new P((...a) => { log(a.length); a[1]('no') }), args2: () => new P(function (r) { const g = () => arguments[1]; g()('arrow') }), onethrow: () => new P(r => { r(3); throw 'late' }), onlyj: () => new P((_, j) => j('j')) };
for (const e in execs) add('executor ' + e, async () => { ticks('t', 5); for (let i = 0; i < 3; i++) execs[e]().then(x => log('ok', typeof x === 'function' ? 'fn' : x), x => log('bad', x)); await sleep(8) });
add('patched then', async () => {
  const p = sleep(3).then(() => 'v').finally(() => { proto.then = function (...a) { log('then called'); return then0.apply(this, a) } });
  ticks('t', 9); const q = P.all([1, P.resolve(2), sleep(6)]);
  await sleep(4); log(await p); log(await q); log(await P.resolve(1).finally(() => 1)); log(await P.all([P.resolve(3)]));
  proto.then = then0; log(await P.resolve(1).finally(() => 1));
});
add('patched then between', async () => {
  P.resolve('v').finally(() => { P.resolve().then(() => {}); queue(() => { proto.then = function (...a) { log('then called'); return then0.apply(this, a) } }) }).then(x => log('got', x));
  await 0; await 0; await 0; await 0; await 0; await 0; await 0; proto.then = then0; log('end');
});
add('constructor getter', async () => {
  P.resolve('v').finally(() => { queue(() => { Object.defineProperty(proto, 'constructor', { configurable: true, get() { log('ctor'); return P } }) }) }).then(x => log('got', x));
  for (let i = 0; i < 9; i++) await 0;
  log(await P.all([P.resolve(1), P.resolve(2)])); log(await P.resolve(4)); log(await (async () => P.resolve(5))());
  Object.defineProperty(proto, 'constructor', { configurable: true, writable: true, value: P }); log('end', await P.resolve(6));
});
add('species', async () => {
  const d = Object.getOwnPropertyDescriptor(P, Symbol.species);
  Object.defineProperty(P, Symbol.species, { configurable: true, get() { log('species'); return P } });
  log(await P.resolve(1).then(x => x + 1)); log(await P.resolve(1).finally(() => 2)); log(await P.reject(3).catch(x => x)); log(await P.all([P.resolve(1)]));
  Object.defineProperty(P, Symbol.species, d); log(await P.resolve(1).finally(() => 2));
});
add('resolve patched', async () => { const r = P.resolve; P.resolve = function (x) { log('resolve', x); return r.call(this, x) }; log(await P.all([1, 2])); log(await r.call(P, 1).finally(() => 3)); P.resolve = r; log(await P.all([1, 2])) });
add('then on object prototype', async () => { Object.prototype.then = function (f) { log('op then'); delete Object.prototype.then; f('op') }; log(await { a: 1 }); log(await (async () => ({ a: 2 }))()) });
const queue = f => P.resolve().then(f);
(async () => { for (const [name, f] of cases) { out.push('# ' + name); try { await f() } catch (e) { log('threw', e) } } })();
"

pub fn steps_are_taken_in_the_same_turns_test() {
  let assert Ok(#(_, eng)) = engine.eval(engine.new(), program)
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, "out.join('\\n')")
  assert engine.inspect(eng, value)
    == "'"
    <> "# finally undef num | t0 | t1 | t2 | t3 | rbad true | ok 1 | t4 | t5 | t6 | t7 | t8\\n"
    <> "# finally undef obj | t0 | t1 | t2 | t3 | rbad true | ok {x:1} | t4 | t5 | t6 | t7 | t8\\n"
    <> "# finally undef late | t0 | t1 | t2 | t3 | rbad true | ok {l:1} | t4 | t5 | t6 | t7 | t8\\n"
    <> "# finally undef getter | v.then0 | t0 | t1 | v.then1 | t2 | v.then2 | t3 | rbad true | ok {then:undefined} | t4 | t5 | t6 | t7 | t8\\n"
    <> "# finally ful num | t0 | t1 | t2 | t3 | rbad true | ok 1 | t4 | t5 | t6 | t7 | t8\\n"
    <> "# finally ful obj | t0 | t1 | t2 | t3 | rbad true | ok {x:1} | t4 | t5 | t6 | t7 | t8\\n"
    <> "# finally ful late | t0 | t1 | t2 | t3 | rbad true | ok {l:1} | t4 | t5 | t6 | t7 | t8\\n"
    <> "# finally ful getter | v.then0 | t0 | t1 | v.then1 | t2 | v.then2 | t3 | rbad true | ok {then:undefined} | t4 | t5 | t6 | t7 | t8\\n"
    <> "# finally rej num | t0 | t1 | t2 | t3 | rbad false | bad r | t4 | t5 | t6 | t7 | t8\\n"
    <> "# finally rej obj | t0 | t1 | t2 | t3 | rbad false | bad r | t4 | t5 | t6 | t7 | t8\\n"
    <> "# finally rej late | t0 | t1 | t2 | t3 | rbad false | bad r | t4 | t5 | t6 | t7 | t8\\n"
    <> "# finally rej getter | v.then0 | t0 | t1 | t2 | t3 | rbad false | bad r | t4 | t5 | t6 | t7 | t8\\n"
    <> "# finally pend num | t0 | t1 | t2 | t3 | t4 | t5 | rbad true | ok 1 | t6 | t7 | t8\\n"
    <> "# finally pend obj | t0 | t1 | t2 | t3 | t4 | t5 | rbad true | ok {x:1} | t6 | t7 | t8\\n"
    <> "# finally pend late | t0 | t1 | t2 | t3 | t4 | t5 | rbad true | late then | t6 | ok late | t7 | t8\\n"
    <> "# finally pend getter | v.then0 | t0 | t1 | t2 | t3 | v.then1 | t4 | v.then2 | t5 | rbad true | ok {then:undefined} | t6 | t7 | t8\\n"
    <> "# finally thr num | t0 | t1 | rbad false | bad t | t2 | t3 | t4 | t5 | t6 | t7 | t8\\n"
    <> "# finally thr obj | t0 | t1 | rbad false | bad t | t2 | t3 | t4 | t5 | t6 | t7 | t8\\n"
    <> "# finally thr late | t0 | t1 | rbad false | bad t | t2 | t3 | t4 | t5 | t6 | t7 | t8\\n"
    <> "# finally thr getter | v.then0 | t0 | t1 | rbad false | bad t | t2 | t3 | t4 | t5 | t6 | t7 | t8\\n"
    <> "# finally thenable num | t0 | t1 | thenable | thenable | t2 | t3 | t4 | rbad true | ok 1 | t5 | t6 | t7 | t8\\n"
    <> "# finally thenable obj | t0 | t1 | thenable | thenable | t2 | t3 | t4 | rbad true | ok {x:1} | t5 | t6 | t7 | t8\\n"
    <> "# finally thenable late | t0 | t1 | thenable | thenable | t2 | t3 | t4 | rbad true | ok {l:1,then:fn} | t5 | t6 | t7 | t8\\n"
    <> "# finally thenable getter | v.then0 | t0 | t1 | thenable | thenable | t2 | v.then1 | t3 | v.then2 | t4 | rbad true | ok {then:undefined} | t5 | t6 | t7 | t8\\n"
    <> "# all fn | t0 | t1 | ok [1,4] | t2 | t3 | ok2 [1,4] | t4 | t5 | t6 | t7 | t8\\n"
    <> "# all fp | t0 | t1 | t2 | t3 | ok [1,p] | ok2 [1,p] | t4 | t5 | t6 | t7 | t8\\n"
    <> "# all pf | t0 | t1 | t2 | t3 | ok [p,1] | ok2 [p,1] | t4 | t5 | t6 | t7 | t8\\n"
    <> "# all fr | t0 | t1 | bad r | t2 | t3 | bad2 r | t4 | t5 | t6 | t7 | t8\\n"
    <> "# all rp | t0 | t1 | bad r | t2 | t3 | bad2 r | t4 | t5 | t6 | t7 | t8\\n"
    <> "# all fsp | t0 | t1 | t2 | t3 | t4 | bad s | bad2 s | t5 | t6 | t7 | t8\\n"
    <> "# all nnnn | t0 | t1 | ok [4,4,4,4] | t2 | t3 | ok2 [4] | t4 | t5 | t6 | t7 | t8\\n"
    <> "# all xfp | t0 | t1 | t2 | t3 | ok [x,1,p] | ok2 [x,1,p] | t4 | t5 | t6 | t7 | t8\\n"
    <> "# all cf | t0 | t1 | t2 | t3 | ok [c,1] | t4 | t5 | ok2 [c,1] | t6 | t7 | t8\\n"
    <> "# allSettled fn | t0 | t1 | ok [{status:fulfilled,value:1},{status:fulfilled,value:4}] | t2 | t3 | ok2 [{status:fulfilled,value:1},{status:fulfilled,value:4}] | t4 | t5 | t6 | t7 | t8\\n"
    <> "# allSettled fp | t0 | t1 | t2 | t3 | ok [{status:fulfilled,value:1},{status:fulfilled,value:p}] | ok2 [{status:fulfilled,value:1},{status:fulfilled,value:p}] | t4 | t5 | t6 | t7 | t8\\n"
    <> "# allSettled pf | t0 | t1 | t2 | t3 | ok [{status:fulfilled,value:p},{status:fulfilled,value:1}] | ok2 [{status:fulfilled,value:p},{status:fulfilled,value:1}] | t4 | t5 | t6 | t7 | t8\\n"
    <> "# allSettled fr | t0 | t1 | ok [{status:fulfilled,value:1},{status:rejected,reason:r}] | t2 | t3 | ok2 [{status:fulfilled,value:1},{status:rejected,reason:r}] | t4 | t5 | t6 | t7 | t8\\n"
    <> "# allSettled rp | t0 | t1 | t2 | t3 | ok [{status:rejected,reason:r},{status:fulfilled,value:p}] | ok2 [{status:rejected,reason:r},{status:fulfilled,value:p}] | t4 | t5 | t6 | t7 | t8\\n"
    <> "# allSettled fsp | t0 | t1 | t2 | t3 | t4 | ok [{status:fulfilled,value:1},{status:rejected,reason:s},{status:fulfilled,value:p}] | ok2 [{status:fulfilled,value:1},{status:rejected,reason:s},{status:fulfilled,value:p}] | t5 | t6 | t7 | t8\\n"
    <> "# allSettled nnnn | t0 | t1 | ok [{status:fulfilled,value:4},{status:fulfilled,value:4},{status:fulfilled,value:4},{status:fulfilled,value:4}] | t2 | t3 | ok2 [{status:fulfilled,value:4}] | t4 | t5 | t6 | t7 | t8\\n"
    <> "# allSettled xfp | t0 | t1 | t2 | t3 | ok [{status:fulfilled,value:x},{status:fulfilled,value:1},{status:fulfilled,value:p}] | ok2 [{status:fulfilled,value:x},{status:fulfilled,value:1},{status:fulfilled,value:p}] | t4 | t5 | t6 | t7 | t8\\n"
    <> "# allSettled cf | t0 | t1 | t2 | t3 | ok [{status:fulfilled,value:c},{status:fulfilled,value:1}] | t4 | t5 | ok2 [{status:fulfilled,value:c},{status:fulfilled,value:1}] | t6 | t7 | t8\\n"
    <> "# executor zero | 2 function function | 2 function function | 2 function function | t0 | t1 | t2 | t3 | t4\\n"
    <> "# executor one | t0 | ok 1 | ok 1 | ok 1 | t1 | t2 | t3 | t4\\n"
    <> "# executor rest | 2 | 2 | 2 | t0 | bad no | bad no | bad no | t1 | t2 | t3 | t4\\n"
    <> "# executor args2 | t0 | bad arrow | bad arrow | bad arrow | t1 | t2 | t3 | t4\\n"
    <> "# executor onethrow | t0 | ok 3 | ok 3 | ok 3 | t1 | t2 | t3 | t4\\n"
    <> "# executor onlyj | t0 | bad j | bad j | bad j | t1 | t2 | t3 | t4\\n"
    <> "# patched then | t0 | t1 | t2 | t3 | then called | t4 | then called | t5 | t6 | v | t7 | [1,2,undefined] | then called | t8 | then called | then called | 1 | then called | [3] | 1\\n"
    <> "# patched then between | got v | end\\n"
    <> "# constructor getter | ctor | got v | ctor | ctor | ctor | ctor | ctor | [1,2] | ctor | 4 | ctor | ctor | 5 | end 6\\n"
    <> "# species | species | 2 | species | species | species | species | 1 | species | 3 | species | [1] | 1\\n"
    <> "# resolve patched | resolve 1 | resolve 2 | [1,2] | 1 | [1,2]\\n"
    <> "# then on object prototype | op then | op | {a:2}"
    <> "'"
}
