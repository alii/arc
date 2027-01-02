//// Promises made with new, and the functions that settle them. The expected answers
//// are Node's.

import arc/engine.{Returned}
import arc/rt/arena
import arc/rt/types.{BirthPending, KHandle, NativeFn, SObject, classify}
import gleam/option.{Some}

const program =
  "
var out = [];
const log = (...a) => { out.push(a.map(x => typeof x === 'object' ? JSON.stringify(x) : String(x)).join(' ')); };
new Promise(() => { throw 'early'; }).catch(e => log('1', e));
new Promise(r => { r('kept'); throw 'late'; }).then(v => log('2', v), e => log('2 bad', e));
new Promise((r, j) => { j('no'); r('yes'); r(1); j(2); }).then(v => log('3 bad', v), e => log('3', e));
new Promise((r, j) => { r({ then(f) { log('4 then'); f('thenable'); f('again'); } }); r(1); j(2); }).then(v => log('4', v));
{ let r; const p = new Promise(a => { r = a; }); r(p); p.catch(e => log('5', e.constructor.name)); }
{ let r; const p = new Promise(a => { r = a; }); p.then(v => log('6a', v)); p.then(v => log('6b', v)); log('6', r('x'), r('y')); }
new Promise(function () { log('7', this === undefined || this === globalThis, arguments.length, typeof arguments[0], typeof arguments[1]); return 7; });
class P extends Promise { constructor(f) { super(f); this.tag = 'P'; } }
{ const p = new P(r => r(8)); log('8', p instanceof P, p.tag); p.then(v => log('8', v)); }
try { new Promise(); } catch (e) { log('9', e.constructor.name); }
try { new Promise({}); } catch (e) { log('9', e.constructor.name); }
try { Promise(() => {}); } catch (e) { log('9', e.constructor.name); }
new Promise(Object.is).then(v => log('10 bad', v)); new Promise(Reflect.apply).catch(e => log('10', e.constructor.name));
new Promise(((a, r) => r(a)).bind(null, 'bound')).then(v => log('11', v));
new Promise(async r => { await null; r('async'); }).then(v => log('12', v));
new Promise(r => new Promise(s => { s('in'); r('out'); }).then(v => log('13', v))).then(v => log('13', v));
new Promise(r => r(Promise.reject('inner'))).catch(e => log('14', e));
new Promise(r => r()).then(v => log('15', v));
new Promise(r => r(() => 1)).then(v => log('16', typeof v));
function deep(n) { return new Promise(r => r(n ? deep(n - 1) : 'deep')); }
deep(50).then(v => log('17', v));
const own = f => Object.getOwnPropertyNames(f).join() + ' ' + f.name.length + ' ' + f.length;
{ let r, j; new Promise((a, b) => { r = a; j = b; }); log('18', own(r), own(j), r === j, 'prototype' in r);
  delete r.name; log('18', own({ name: '', length: 0, ...r }), Object.getOwnPropertyNames(r)); j.length = 5; j.more = 1; log('18', j.length, Object.keys(j), Reflect.ownKeys(j).length);
  try { new r(); } catch (e) { log('18', e.constructor.name); } }
{ const R = Reflect.construct(Promise, [r => r(19)], Array); log('19', Array.isArray(R), R instanceof Array); }
"

pub fn new_promise_test() {
  let assert Ok(#(_, eng)) = engine.eval(engine.new(), program)
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, "out.join('|')")
  assert engine.inspect(eng, value)
    == "'6 undefined undefined|7 true 2 function function|8 true P|9 TypeError|9 TypeError|9 TypeError|18 length,name 0 1 length,name 0 1 false false|18 name,length 0 0 [\"length\"]|18 1 [\"more\"] 3|18 TypeError|19 false true|1 early|2 kept|3 no|4 then|5 TypeError|6a x|6b x|8 8|10 TypeError|11 bound|13 in|13 out|15 undefined|16 function|4 thenable|12 async|14 inner|17 deep'"
}

// nothing but what they are for is kept of them until something asks for more
pub fn settling_functions_are_small_test() {
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(
      engine.new(),
      "var r; new Promise(a => { r = a; }); r.name; r.length; r",
    )
  let agent = engine.agent(eng)
  let assert KHandle(handle) = classify(value)
  let assert Some(SObject(kind: NativeFn(birth: BirthPending(_), ..), ..)) =
    arena.get_option(types.handle_id(handle), agent.cells)
}
