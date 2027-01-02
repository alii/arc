const out = [], note = (name, x) => out.push(name + '=' + String(x));
const o = { v: 1, get a() { return this.v; }, set a(x) { this.v = x; return 'ignored'; }, get only() { return 'r'; }, set w(x) { this.v = x * 2; } };
note('get', o.a); note('set', (o.a = 5)); note('v', o.v);
const child = Object.create(o); child.a = 9;
note('child', [child.a, o.a, Object.keys(child)]);
note('undefined', o.w);
o.only = 3; note('sloppy', o.only);
(function () { 'use strict'; try { o.only = 3; } catch (e) { note('strict', e.name); } try { 'abc'.length = 1; } catch (e) { note('text', e.name); } })();
const key = 'a'; note('computed', [o[key], (o[key] = 7), o[key]]);
o.a++; o.a += 2; note('steps', o.a);
Object.defineProperty(Number.prototype, 'me', { configurable: true, get() { 'use strict'; return typeof this + this; } });
Object.defineProperty(String.prototype, 'you', { configurable: true, get() { return typeof this; }, set(x) { note('setter', x + typeof this); } });
note('number', (5).me); note('string', 'x'.you); 'x'.you = 4;
delete Number.prototype.me; delete String.prototype.you;
class C { static #n = 0; static get n() { return ++C.#n; } static set n(x) { C.#n = x; } get 2() { return 'two'; } get [Symbol.toStringTag]() { return 'Cee'; } }
note('static', [C.n, C.n, (C.n = 10), C.n]); note('index', new C()[2]); note('tag', new C());
class D extends C { get up() { return super[2] + 'up'; } }
note('super', new D().up);
const bad = { get x() { throw 'got'; }, set x(v) { throw 'set' + v; } };
try { bad.x; } catch (e) { note('thrown', e); } try { bad.x = 1; } catch (e) { note('thrown', e); }
const list = [1, 2, 3]; Object.defineProperty(list, 1, { get() { return 'mid' + this.length; } });
note('element', list.map(String)); note('lengthens', list[1]);
const many = {}; for (let i = 0; i < 40; i++) Object.defineProperty(many, 'k' + i, { get() { return i; }, enumerable: true });
let sum = 0; for (const k in many) sum += many[k]; note('many', sum);
const bound = { f: function () { return this.q; }.bind({ q: 'held' }) };
Object.defineProperty(bound, 'g', { get: bound.f }); note('bound', bound.g);
Object.defineProperty(bound, 'size', { get: Object.getOwnPropertyDescriptor(Map.prototype, 'size').get });
try { bound.size; } catch (e) { note('native', e.name); }
console.log(out.join('\n'));
