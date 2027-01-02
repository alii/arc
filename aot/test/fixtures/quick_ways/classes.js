const out = [], note = (name, x) => out.push(name + '=' + String(x));
const fails = (name, f) => { try { note(name, f()); } catch (e) { note(name, e.name); } };
class A { a = 1; constructor(...r) { this.n = r.length; this.t = new.target.name; } hi() { return 'A' + this.n; } static make() { return new this(1, 2); } }
class B extends A { b = this.a + 1; ['c' + 1] = this.n; }
class C extends B { constructor(x) { const before = x * 2; super(before, 1, 1); this.x = before; } hi() { return super.hi() + 'C'; } }
const all = (o) => Object.entries(o).join(';');
note('a', all(new A())); note('b', all(new B(1, 2))); note('c', all(new C(4)) + new C(1).hi()); note('made', all(C.make()));
class Ret extends A { constructor(r) { super(); return r; } }
note('object', new Ret([1, 2]).length); note('undefined', new Ret().t); fails('number', () => new Ret(5)); fails('null', () => new Ret(null));
class Early extends A { constructor(m) { if (m === 1) this.x = 1; if (m === 2) return; super(); if (m === 3) super(); } }
fails('this', () => new Early(1)); fails('never', () => new Early(2)); fails('again', () => new Early(3)); fails('fine', () => new Early(4).n);
class Lazy extends A { constructor() { const f = () => { super('x'); return this.n; }; f(); this.late = f.name; } }
note('arrow', all(new Lazy()));
class M extends Map { get(k) { return super.get(k) + '!'; } } const m = new M([[1, 2]]); note('map', [m.get(1), m.size, m instanceof M]);
class L extends Array { last() { return this[this.length - 1]; } } const l = new L(1, 2, 3); note('array', [l.last(), l.length, l.map((v) => v * 2) instanceof L, new L(4).length]);
class E extends TypeError { constructor(m) { super(m); this.name = 'E'; } } note('error', [new E('x'), new E('y') instanceof TypeError]);
class N extends null { static s = 5; } note('null', N.s); fails('new null', () => new N());
fails('call', () => A()); fails('arrow new', () => new (() => 1)()); fails('undefined new', () => new (void 0)()); fails('method new', () => new ({ f() {} }).f());
function F(x) { this.x = x; if (x === 2) return { y: 1 }; if (x === 3) return 7; } F.prototype.z = 'z';
note('functions', [1, 2, 3].map((x) => all(new F(x)) + new F(x).z));
const G = F.bind(null, 9); note('bound', new G().x + String(new G() instanceof F));
class P extends new Proxy(A, {}) {} note('proxy', all(new P(1)));
note('reflect', all(Reflect.construct(B, [1], F)) + (Reflect.construct(B, [], F) instanceof F));
fails('fields', () => new (class { x = (() => { throw new RangeError(); })(); })());
note('accessor', new (class { #p = 2; get p() { return this.#p; } q = this.p * 2; })().q);
F.prototype = 5; note('odd', Object.getPrototypeOf(new F(1)) === Object.prototype);
console.log(out.join('\n'));
