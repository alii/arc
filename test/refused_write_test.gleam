import arc/engine.{Returned}

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

// programs look for these words, so they are v8's
pub fn a_refused_write_says_what_v8_says_test() {
  assert run(
      "
  'use strict';
  var said = [];
  function t(f) { try { f(); said.push('ok'); } catch (e) { said.push(e.message); } }
  var s = Symbol('s');
  var o = Object.freeze({ a: 1, [s]: 2 });
  t(() => { o.a = 2; });
  t(() => { o[s] = 2; });
  t(() => { o.b = 2; });
  t(() => { delete o.a; });
  t(() => { delete o[s]; });
  var list = Object.freeze([1, 2]);
  t(() => { list[0] = 3; });
  t(() => { list.pop(); });
  class P { get x() { return 1; } }
  t(() => { new P().x = 1; });
  class Q { get x() { return 1; } get [Symbol.toStringTag]() { return 'no'; } toString() { return 'never asked'; } }
  Object.defineProperty(Q.prototype, Symbol.toStringTag, { value: 'Quiet' });
  t(() => { new Q().x = 1; });
  t(() => { 'abc'[0] = 'x'; });
  t(() => { 'abc'.foo = 'x'; });
  t(() => { (5)['x'] = 1; });
  t(() => { Object.defineProperty(new TypeError('m'), 'i', { value: 1 }).i = 2; });
  t(() => { Object.defineProperty(Object.create(null), 'z', { value: 1 }).z = 2; });
  t(() => { Object.create(o).a = 1; });
  t(() => { Object.defineProperty(new Date(0), 'x', { value: 1 }).x = 1; });
  t(() => { new Proxy({}, { set() { return false; } }).x = 1; });
  t(() => { delete new Proxy({}, { deleteProperty() { return false; } }).x; });
  t(() => { NaN = 1; });
  Object.defineProperty(globalThis, 'half', { get() { return 1; }, configurable: true });
  t(() => { half = 1; });
  said.join('|').replaceAll('\\'', '`')
  ",
    )
    == "'Cannot assign to read only property `a` of object `#<Object>`|Cannot assign to read only property `Symbol(s)` of object `#<Object>`|Cannot add property b, object is not extensible|Cannot delete property `a` of #<Object>|Cannot delete property `Symbol(s)` of #<Object>|Cannot assign to read only property `0` of object `[object Array]`|Cannot delete property `1` of [object Array]|Cannot set property x of #<P> which has only a getter|Cannot set property x of [object Quiet] which has only a getter|Cannot assign to read only property `0` of string `abc`|Cannot create property `foo` on string `abc`|Cannot create property `x` on number `5`|Cannot assign to read only property `i` of object `TypeError: m`|Cannot assign to read only property `z` of object `[object Object]`|Cannot assign to read only property `a` of object `#<Object>`|Cannot assign to read only property `x` of object `[object Date]`|`set` on proxy: trap returned falsish for property `x`|`deleteProperty` on proxy: trap returned falsish for property `x`|Cannot assign to read only property `NaN` of object `#<Object>`|Cannot set property half of #<Object> which has only a getter'"
}
