//// Writes to objects that inherit from an array, before and after the array
//// gets something to say about them. The answers are Node's.

import arc/engine.{Returned}

const writes =
  "
var out = [];
function t(f) { try { return f() } catch (e) { return e.name } }
function names(o) { return Object.getOwnPropertyNames(o).join() }
function write(o) { 'use strict'; o.length = 4; o.a = 1; o.b = 2; return names(o) }
function each(label, above, change) {
  function C() {} C.prototype = Object.create(above); C.prototype.m = 1;
  var make = [() => new C(), () => Object.setPrototypeOf({ z: 0 }, above), () => Object.create(C.prototype)];
  var before = make.map(m => t(() => write(m()))).join(' ');
  t(change);
  out.push(label + ': ' + before + ' then ' + make.map(m => t(() => write(m()))).join(' '));
}
var p;
each('plain', p = [1, 2], () => p.push(3));
each('named', p = Object.assign([1], { a: 1 }), () => { p.b = 1 });
each('no write to length', p = [1, 2], () => Object.defineProperty(p, 'length', { writable: false }));
each('none from the start', p = Object.defineProperty([], 'length', { writable: false }), () => 0);
each('frozen', p = [1], () => Object.freeze(p));
each('frozen with a', p = Object.assign([1], { a: 1 }), () => Object.freeze(p));
each('sealed', p = Object.assign([1], { a: 1 }), () => Object.seal(p));
each('read-only a', p = [1], () => Object.defineProperty(p, 'a', { value: 1 }));
each('setter b', p = [1], () => Object.defineProperty(p, 'b', { set(v) { this.c = v } }));
each('other prototype', p = [1], () => Object.setPrototypeOf(p, Object.freeze({ a: 1 })));
each('function', p = function () {}, () => Object.defineProperty(p, 'length', { writable: true }));
each('proxy', p = new Proxy([], { set(o, k, v, r) { return k === 'a' || Reflect.set(o, k, v, r) } }), () => 0);
each('proxy above', p = Object.setPrototypeOf([], new Proxy({}, { set(o, k) { return k !== 'b' } })), () => 0);
each('Array.prototype', Array.prototype, () => Object.defineProperty(Array.prototype, 'a', { get() {}, configurable: true }));
delete Array.prototype.a;
each('Array.prototype again', Array.prototype, () => 0);
class L extends Array { constructor() { super(); this.a = 1; this.length = 3; this.b = 2 } }
out.push(names(new L()));
out.join('\\n')
"

pub fn writes_under_an_array_test() {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), writes)
  assert engine.inspect(eng, value)
    == "'"
    <> "plain: length,a,b z,length,a,b length,a,b then length,a,b z,length,a,b length,a,b\\n"
    <> "named: length,a,b z,length,a,b length,a,b then length,a,b z,length,a,b length,a,b\\n"
    <> "no write to length: length,a,b z,length,a,b length,a,b then TypeError TypeError TypeError\\n"
    <> "none from the start: TypeError TypeError TypeError then TypeError TypeError TypeError\\n"
    <> "frozen: length,a,b z,length,a,b length,a,b then TypeError TypeError TypeError\\n"
    <> "frozen with a: length,a,b z,length,a,b length,a,b then TypeError TypeError TypeError\\n"
    <> "sealed: length,a,b z,length,a,b length,a,b then length,a,b z,length,a,b length,a,b\\n"
    <> "read-only a: length,a,b z,length,a,b length,a,b then TypeError TypeError TypeError\\n"
    <> "setter b: length,a,b z,length,a,b length,a,b then length,a,c z,length,a,c length,a,c\\n"
    <> "other prototype: length,a,b z,length,a,b length,a,b then TypeError TypeError TypeError\\n"
    <> "function: TypeError TypeError TypeError then length,a,b z,length,a,b length,a,b\\n"
    <> "proxy: length,b z,length,b length,b then length,b z,length,b length,b\\n"
    <> "proxy above: TypeError TypeError TypeError then TypeError TypeError TypeError\\n"
    <> "Array.prototype: length,a,b z,length,a,b length,a,b then TypeError TypeError TypeError\\n"
    <> "Array.prototype again: length,a,b z,length,a,b length,a,b then length,a,b z,length,a,b length,a,b\\n"
    <> "length,a,b'"
}
