//// Functions, which the heap keeps small for as long as nothing changes them.

import arc/engine.{Returned}
import arc/rt/arena
import arc/rt/types.{type Agent, type Cell, KHandle, SClosure, SObject, classify}
import gleam/option.{None, Some}

fn run(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

// the cell of the function `source` gives, as the heap keeps it
fn cell_of(source: String) -> Cell {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  let agent: Agent = engine.agent(eng)
  let assert KHandle(handle) = classify(value)
  let assert Some(cell) = arena.get_option(types.handle_id(handle), agent.cells)
  cell
}

pub fn unchanged_functions_are_small_test() {
  let assert SClosure(home_object: None, ..) = cell_of("(a => a)")
  let assert SClosure(..) = cell_of("(function f(a, b) { return f; })")
  let assert SClosure(..) = cell_of("(async () => 1)")
  let assert SClosure(..) = cell_of("let x = 1; function f() { return x; } f")
  let assert SClosure(home_object: Some(_), ..) =
    cell_of("({ m() { return super.toString; } }).m")
  let assert SClosure(..) =
    cell_of("let f = () => 1; for (let i = 0; i < 9; i++) f(); f.call(); f")
  let assert SClosure(..) =
    cell_of("let f = () => 1; f.name; f.length; typeof f; 'x' in f; f")
}

pub fn changed_functions_are_objects_test() {
  let assert SObject(..) = cell_of("let f = () => 1; f.x = 1; f")
  let assert SObject(..) = cell_of("let f = function () {}; new f; f")
  let assert SObject(..) = cell_of("let f = function () {}; f.prototype; f")
  let assert SObject(..) = cell_of("Object.freeze(() => 1)")
  let assert SObject(..) = cell_of("Object.setPrototypeOf(() => 1, null)")
  let assert SObject(..) = cell_of("let f = () => 1; delete f.name; f")
  let assert SObject(..) = cell_of("(class {})")
  let assert SObject(..) = cell_of("(function* () {})")
}

pub fn what_a_small_function_has_test() {
  assert run(
      "const show = f => [
         Object.getOwnPropertyNames(f).join(), f.name, f.length, typeof f,
         Object.getPrototypeOf(f) === Function.prototype, Object.isExtensible(f),
         f.hasOwnProperty('prototype'), 'prototype' in f, 'call' in f, 'nope' in f,
         f instanceof Function, f instanceof Object, JSON.stringify(f), JSON.stringify([f]),
         JSON.stringify({ f }), String(f.nope), Object.keys(f).length,
       ].join(' ');
       [show((a, b) => 1), show(function g(a) {}), show(async () => 1), show({ m(a, b = 1) {} }.m)].join('|')",
    )
    == "'length,name  2 function true true false false true false true true  [null] {} undefined 0|length,name,prototype g 1 function true true true true true false true true  [null] {} undefined 0|length,name  0 function false true false false true false true true  [null] {} undefined 0|length,name m 1 function true true false false true false true true  [null] {} undefined 0'"
}

pub fn first_changes_to_a_small_function_test() {
  assert run(
      "const out = [];
       const names = f => out.push(Object.getOwnPropertyNames(f).join());
       const a = () => 1; a.x = 1; a.x++; names(a); out.push(a.x, a());
       const b = function () {}; b.y = 2; names(b); out.push(new b() instanceof b);
       const c = () => 1; out.push(delete c.length, c.length, delete c.name, c.name); names(c);
       const d = () => 1; Object.defineProperty(d, 'name', { value: 'e' }); out.push(d.name); names(d);
       const e = function () {}; e.prototype = { z: 3 }; out.push(new e().z); names(e);
       const g = () => 1; Object.setPrototypeOf(g, { w: 4, __proto__: Function.prototype });
       out.push(g.w, g.call(), g.nope); names(g);
       const h = () => 1; Object.preventExtensions(h); h.x = 1; out.push(h.x, Object.isFrozen(h)); names(h);
       const i = () => 1; i.length = 9; i.name = 'no'; out.push(i.length, i.name);
       const j = () => 1; j[0] = 'zero'; j[Symbol.iterator] = 1; out.push(j[0], j[Symbol.iterator]); names(j);
       const k = () => 1; Object.assign(k, { p: 1, q: 2 }); out.push(k.p + k.q); names(k);
       const l = function () {}; l.prototype.m = () => 'm'; out.push(new l().m(), l.prototype.constructor === l);
       out.join(' ')",
    )
    == "'length,name,x 2 1 length,name,prototype,y true true 0 true   e length,name 3 length,name,prototype 4 1  length,name  false length,name 0 i zero 1 0,length,name 3 length,name,p,q m true'"
}

pub fn calls_of_small_functions_test() {
  assert run(
      "const out = [];
       const sloppy = function () { return this === globalThis; };
       const strict = function () { 'use strict'; return this; };
       const add = (a, b) => a + b;
       for (let i = 0; i < 4; i++) {
         out.push(sloppy(), strict(), strict.call(i), add.apply(null, [i, 1]), add.bind(0, i)(2));
         out.push(Reflect.apply(add, 0, [i, 3]), [3, 1, 2].sort((a, b) => a - b).join(''));
       }
       const made = [];
       for (let i = 0; i < 4; i++) made.push(() => i, function () { return i * 2; });
       out.push(made.map(f => f()).join(''));
       function Old(x) { this.x = x; }
       Old.prototype.get = function () { return this.x; };
       function Newer(x) { Old.call(this, x); }
       Newer.prototype = Object.create(Old.prototype);
       for (let i = 0; i < 4; i++) out.push(new Newer(i).get(), new Newer(i) instanceof Old);
       const counter = (() => { let n = 0; return { up() { return ++n; }, get n() { return n; } }; })();
       counter.up(); counter.up(); out.push(counter.n);
       class A { static s = () => this; m() { return () => super.toString === Object.prototype.toString; } }
       out.push(A.s() === A, new A().m()());
       const o = { m() { return super.hasOwnProperty('m'); } };
       out.push(o.m(), o.m.call({}));
       out.join(' ')",
    )
    == "'true  0 1 2 3 123 true  1 2 3 4 123 true  2 3 4 5 123 true  3 4 5 6 123 00122436 0 true 1 true 2 true 3 true 2 true true true false'"
}

pub fn functions_survive_a_snapshot_test() {
  let setup =
    "var n = 0;
     var small = () => ++n;
     var changed = () => ++n; changed.x = 1;
     function Made(v) { this.v = v; }
     Made.prototype.get = function () { return this.v; };
     var made = new Made(5);
     var K = class K { static s() { return super.name; } m() { return 'm'; } }
     var later = (function* () { const own = () => 'own'; yield own; yield own() + small(); })();
     var own = later.next().value;
     var parts = [0, 1, 2].map(i => () => i);"
  let assert Ok(#(Returned(_), eng)) = engine.eval(engine.new(), setup)
  let assert Ok(image) = engine.serialize(eng)
  let assert Ok(eng) = engine.deserialize(image)
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(
      eng,
      "[small(), changed(), changed.x, made.get(), new Made(6).get(), new K().m(), K.name,
        own(), later.next().value, later.next().done, parts.map(f => f()), small.name,
        small instanceof Function, Object.getPrototypeOf(small) === Function.prototype].join(' ')",
    )
  assert engine.inspect(eng, value)
    == "'1 2 1 5 6 m K own own3 true 0,1,2 small true true'"
}

// §10.4.1.3 step 1
pub fn a_bound_function_has_the_prototype_of_its_target_test() {
  assert run(
      "const out = [];
       class Base { constructor(t) { this.t = t; } }
       class D extends Base {}
       const d = D.bind(null, 3);
       out.push(Object.getPrototypeOf(d) === Base, d.prototype === Base.prototype);
       class Z extends d {}
       out.push(new Z().t, new Z() instanceof Base, Object.getPrototypeOf((() => 1).bind()) === Function.prototype);
       const bind = Function.prototype.bind;
       out.push(Object.getPrototypeOf(bind.call(Object.setPrototypeOf(() => 1, null))));
       const trap = h => bind.call(new Proxy(function f(a) {}, h));
       out.push(Object.getPrototypeOf(trap({ getPrototypeOf() { out.push('trap'); return Base; } })) === Base);
       try { trap({ getPrototypeOf() { throw 'no'; } }); } catch (e) { out.push(e); }
       out.join()",
    )
    == "'true,true,3,true,true,,trap,true,no'"
}

pub fn what_a_bound_function_takes_over_test() {
  let source =
    "const out = [], told = (f, ...args) => {
       const b = f.bind(null, ...args);
       out.push([b.name, b.length, Object.getPrototypeOf(b) === Object.getPrototypeOf(f)].join());
     };
     told(function named(a, b, c) {}, 1);
     told(function named(a) {}, 1, 2, 3);
     told((() => () => 1)());
     told(async (a) => a);
     told(class Made { constructor(a, b) {} });
     const called = (a, b) => a + b;
     called(1, 2);
     told(called, 1);
     const changed = (a, b) => a;
     Object.defineProperty(changed, 'length', { value: 7 });
     Object.defineProperty(changed, 'name', { value: 'other' });
     told(changed, 1);
     const less = (a, b) => a;
     delete less.length;
     delete less.name;
     told(less);
     out.join(';')"
  assert run(source)
    == "'bound named,2,true;bound named,0,true;bound ,0,true;bound ,1,true;"
    <> "bound Made,2,true;bound called,1,true;bound other,6,true;bound ,0,true'"
}

// the first call leaves it with other code than the function was made with
pub fn callbacks_made_on_the_spot_test() {
  let source =
    "const out = [];
     out.push([3, 1, 2].sort((a, b) => b - a).join(''));
     out.push(Array.from({ length: 3 }, (_, i) => i * 2).join(''));
     out.push([1, 2, 3].map(function (x) { 'use strict'; return this.k + x; }, { k: 1 }).join(''));
     out.push([1].map(function () { return typeof this; }, 'boxed')[0]);
     const f = (v, k) => { f.calls = (f.calls || 0) + 1; out.push(k + v + f.calls); };
     new Map([['a', 1], ['b', 2], ['c', 3]]).forEach(f);
     try { [2, 1].sort(() => { throw 'thrown'; }); } catch (e) { out.push(e); }
     try { [2, 1].sort(class {}); } catch (e) { out.push(e.name); }
     out.join()"
  assert run(source) == "'321,024,234,object,a11,b22,c33,thrown,TypeError'"
}
