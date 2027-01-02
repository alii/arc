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

fn says(source: String) -> String {
  run(
    "(() => { try { "
    <> source
    <> "; return 'ok' } catch (e) { return (e.name + ': ' + e.message).replaceAll('\\'', '`') } })()",
  )
}

pub fn a_wrong_length_or_offset_is_in_the_message_test() {
  assert says("new Uint8Array(-1)")
    == "'RangeError: Invalid typed array length: -1'"
  assert says("new Uint8Array(1e300)")
    == "'RangeError: Invalid typed array length: 1e+300'"
  assert says("new Uint8Array(new ArrayBuffer(8), 1, 8)")
    == "'RangeError: Invalid typed array length: 8'"
  assert says("new Uint8Array(new ArrayBuffer(8), 9)")
    == "'RangeError: Start offset 9 is outside the bounds of the buffer'"
  assert says("new DataView(new ArrayBuffer(8), 0, 9)")
    == "'RangeError: Invalid DataView length 9'"
  assert says("new DataView(new ArrayBuffer(8)).getInt8(-1)")
    == "'RangeError: Offset is outside the bounds of the DataView'"
}

pub fn a_value_that_is_no_number_is_in_the_message_test() {
  assert says("+Symbol()")
    == "'TypeError: Cannot convert a Symbol value to a number'"
  assert says("+1n") == "'TypeError: Cannot convert a BigInt value to a number'"
  assert says("BigInt.asIntN(8, 1)")
    == "'TypeError: Cannot convert 1 to a BigInt'"
}

pub fn a_proxy_that_breaks_a_rule_is_told_which_values_test() {
  assert says("new Proxy(Object.freeze({ a: 1 }), { get: () => 2 }).a")
    == "'TypeError: `get` on proxy: property `a` is a read-only and non-configurable data property on the proxy target but the proxy did not return its actual value (expected `1` but got `2`)'"
  assert says("Object.keys(new Proxy([], { ownKeys: () => [] }))")
    == "'TypeError: `ownKeys` on proxy: trap result did not include `length`'"
  assert says("new Proxy({}, { get: {} }).a")
    == "'TypeError: `#<Object>` returned for property `get` of object `#<Object>` is not a function'"
  assert says(
      "Object.preventExtensions(new Proxy({}, { preventExtensions: () => false }))",
    )
    == "'TypeError: `preventExtensions` on proxy: trap returned falsish'"
}

pub fn a_private_member_says_why_it_cannot_be_written_test() {
  assert says("class A { #m() {} go() { this.#m = 1 } } new A().go()")
    == "'TypeError: Private method `#m` is not writable'"
  assert says(
      "class A { get #m() { return 1 } go() { this.#m = 1 } } new A().go()",
    )
    == "'TypeError: `#m` was defined without a setter'"
  assert says("class A { #m; static has(o) { return #m in o } } A.has(1)")
    == "'TypeError: Cannot use `in` operator to search for `#m` in 1'"
}
