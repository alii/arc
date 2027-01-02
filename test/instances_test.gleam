//// Instances of the built-in classes, which share what they have in common.

import arc/engine.{Returned}

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const classes =
  "
  const making = {
    Date: [5], RegExp: ['a', 'g'], String: ['s'], Number: [1], Boolean: [true], Map: [], Set: [],
    WeakRef: [{}], ArrayBuffer: [8], SharedArrayBuffer: [8], DataView: [new ArrayBuffer(8)],
    Uint8Array: [3], Float64Array: [3], FinalizationRegistry: [() => {}],
  };
  const wrong = [];
  const each = f => { for (const name in making) if (!f(globalThis[name], making[name])) wrong.push(name); };
"

pub fn the_prototype_of_an_instance_test() {
  assert result(classes <> "
  each((C, args) => Object.getPrototypeOf(new C(...args)) === C.prototype);
  each((C, args) => { class Sub extends C {} const made = new Sub(...args); return Object.getPrototypeOf(made) === Sub.prototype && made instanceof C; });
  each((C, args) => { const proto = {}; function F() {} F.prototype = proto; return Object.getPrototypeOf(Reflect.construct(C, args, F)) === proto; });
  each((C, args) => { function F() {} F.prototype = 1; return Object.getPrototypeOf(Reflect.construct(C, args, F)) === C.prototype; });
  each((C, args) => { const bound = C.bind(null, ...args); return Object.getPrototypeOf(new bound()) === C.prototype; });
  each((C, args) => { let asked = 0; const P = new Proxy(C, { get(t, k) { asked += k === 'prototype'; return t[k]; } }); return Object.getPrototypeOf(new P(...args)) === C.prototype && asked === 1; });
  each((C, args) => { const a = new C(...args), b = new C(...args); Object.setPrototypeOf(a, null); return Object.getPrototypeOf(b) === C.prototype; });
  wrong.join()") == "''"
}

pub fn a_prototype_that_throws_test() {
  assert result(classes <> "
  each((C, args) => { const F = function () {}.bind(); Object.defineProperty(F, 'prototype', { get() { throw 'asked'; } }); try { Reflect.construct(C, args, F); } catch (e) { return e === 'asked'; } });
  wrong.join()") == "''"
}

pub fn last_index_of_each_regexp_test() {
  assert result(
      "
  const make = () => /a/g, a = make(), b = make(), c = new RegExp(a);
  a.test('xa'); b.extra = 1; c.lastIndex = 'x';
  const d = make(); Object.defineProperty(d, 'lastIndex', { writable: false });
  let caught; try { d.test('a'); } catch (e) { caught = e.name; }
  const e = make(); Object.freeze(e);
  [a.lastIndex, b.lastIndex, c.lastIndex, make().lastIndex, caught, Object.keys(b), Reflect.ownKeys(b), Object.isFrozen(e), Object.isFrozen(make()),
   JSON.stringify(Object.getOwnPropertyDescriptor(make(), 'lastIndex')), delete make().lastIndex].join(' ')",
    )
    == "'2 0 x 0 TypeError extra lastIndex,extra true false {\"value\":0,\"writable\":true,\"enumerable\":false,\"configurable\":false} false'"
}

pub fn times_of_dates_test() {
  assert result(
      "
  const show = d => [d.getTime(), +d, `${d}`.slice(0, 15), JSON.stringify(d), d.getUTCFullYear(), new Date(d).getTime(), d < new Date(1), Object.prototype.toString.call(d)].join();
  const late = new Date(8.64e15), none = new Date(8.64e15 + 1), moved = new Date(0);
  moved.setTime(NaN);
  const back = new Date(NaN); back.setUTCFullYear(2000);
  const zero = new Date(-0);
  [new Date(0), late, none, moved, back, new Date(-1.9)].map(show).join(' | ') + Object.is(zero.getTime(), 0)",
    )
    == "'0,0,Thu Jan 01 1970,\"1970-01-01T00:00:00.000Z\",1970,0,true,[object Date] | 8640000000000000,8640000000000000,Sat Sep 13 2757,\"+275760-09-13T00:00:00.000Z\",275760,8640000000000000,false,[object Date] | NaN,NaN,Invalid Date,null,NaN,NaN,false,[object Date] | NaN,NaN,Invalid Date,null,NaN,NaN,false,[object Date] | 946684800000,946684800000,Sat Jan 01 2000,\"2000-01-01T00:00:00.000Z\",2000,946684800000,false,[object Date] | -1,-1,Wed Dec 31 1969,\"1969-12-31T23:59:59.999Z\",1969,-1,true,[object Date]true'"
}
