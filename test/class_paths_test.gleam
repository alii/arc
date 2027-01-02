//// Setters, super.name and what a derived constructor returns. The expected answers are
//// Node's.

import arc/engine.{Returned}

const program =
  "
var out = []; const log = (...v) => out.push(JSON.stringify(v).replaceAll('\"', '`')); const threw = f => { try { return f(); } catch (e) { return e.constructor.name; } };
class A {
  constructor(x) { this.x = x; } get y() { return this.x * 2; } set y(v) { this.x = v; return 99; } m(k) { return this.x + (k || 0); } '0'() { return 'zero'; } set bad(v) { throw new RangeError(v); }
}
class B extends A {
  constructor(x) { super(x); this.z = 1; } m(k) { return 10 * super.m(k); } get y() { return super.y + 1; } set y(v) { super.y = v + 1; } zero() { return super[0]() + super['0'](); }
  none() { return super.none === undefined; } arrow() { const f = () => super.m(1) + super.y; return f(); } bad2() { super.bad = 5; } own() { super.fresh = 4; return Object.keys(this); }
}
for (let r = 0; r < 4; r++) {
  const a = new A(r), b = new B(r); log(a.y = 5, a.x, a.y, b.y = 6, b.x, b.y, b.m(), b.m(2), b.zero(), b.none(), b.arrow(), b.own());
  log(threw(() => b.bad2()), threw(() => { a.bad = 3; }), threw(() => a.bad = 3)); let v = (a.y = 7) + (b.y = 8); log(v, a.x, b.x, [a.y = 1, b.y = 2, a.y, b.y]);
}
class C extends A {
  constructor(k) {
    if (k === 0) return; if (k === 1) return { own: 1 }; if (k === 2) return 5; if (k === 3) { super(1); return undefined; } if (k === 4) { super(1); return 7; } if (k === 5) { const f = () => super(9); f(); return; }
    if (k === 6) { super(1); super(2); } if (k === 7) { super(3); return null; } if (k === 8) { try { super(4); return; } finally { this.fin = 1; } } if (k === 9) { super(1); return new A(44); } const f = () => this; log(threw(f)); super(8); log(f() === this);
  }
}
for (let r = 0; r < 2; r++) for (let k = 0; k < 11; k++) log(k, threw(() => { const c = new C(k); return [c, c instanceof C]; }));
const o = { __proto__: { get p() { return this.v; }, set p(v) { this.v = v * 2; }, f() { return this.v; } }, v: 1, f() { return super.f() + super.p; }, r(x) { super.p = x; return this.v; } }; log(o.f(), o.r(4), o.v, (o.p = 3), o.v, o.f());
const bare = { __proto__: null, f() { return super.x; } }; log(threw(() => bare.f()));
out.join('\\n')
"

pub fn classes_test() {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), program)
  assert engine.inspect(eng, value)
    == "'"
    <> "[5,5,10,6,7,15,70,90,`zerozero`,true,22,[`x`,`z`,`fresh`]]\\n"
    <> "[`RangeError`,`RangeError`,`RangeError`]\\n"
    <> "[15,7,9,[1,2,2,7]]\\n"
    <> "[5,5,10,6,7,15,70,90,`zerozero`,true,22,[`x`,`z`,`fresh`]]\\n"
    <> "[`RangeError`,`RangeError`,`RangeError`]\\n"
    <> "[15,7,9,[1,2,2,7]]\\n"
    <> "[5,5,10,6,7,15,70,90,`zerozero`,true,22,[`x`,`z`,`fresh`]]\\n"
    <> "[`RangeError`,`RangeError`,`RangeError`]\\n"
    <> "[15,7,9,[1,2,2,7]]\\n"
    <> "[5,5,10,6,7,15,70,90,`zerozero`,true,22,[`x`,`z`,`fresh`]]\\n"
    <> "[`RangeError`,`RangeError`,`RangeError`]\\n"
    <> "[15,7,9,[1,2,2,7]]\\n"
    <> "[0,`ReferenceError`]\\n"
    <> "[1,[{`own`:1},false]]\\n"
    <> "[2,`TypeError`]\\n"
    <> "[3,[{`x`:1},true]]\\n"
    <> "[4,`TypeError`]\\n"
    <> "[5,[{`x`:9},true]]\\n"
    <> "[6,`ReferenceError`]\\n"
    <> "[7,`TypeError`]\\n"
    <> "[8,[{`x`:4,`fin`:1},true]]\\n"
    <> "[9,[{`x`:44},false]]\\n"
    <> "[`ReferenceError`]\\n"
    <> "[true]\\n"
    <> "[10,[{`x`:8},true]]\\n"
    <> "[0,`ReferenceError`]\\n"
    <> "[1,[{`own`:1},false]]\\n"
    <> "[2,`TypeError`]\\n"
    <> "[3,[{`x`:1},true]]\\n"
    <> "[4,`TypeError`]\\n"
    <> "[5,[{`x`:9},true]]\\n"
    <> "[6,`ReferenceError`]\\n"
    <> "[7,`TypeError`]\\n"
    <> "[8,[{`x`:4,`fin`:1},true]]\\n"
    <> "[9,[{`x`:44},false]]\\n"
    <> "[`ReferenceError`]\\n"
    <> "[true]\\n"
    <> "[10,[{`x`:8},true]]\\n"
    <> "[2,8,8,3,6,12]\\n"
    <> "[`TypeError`]"
    <> "'"
}

fn printed(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

pub fn fields_come_before_the_defaults_of_parameters_test() {
  assert printed(
      "
var log = []; const t = v => (log.push(v), v);
class A { a = t('field'); constructor(p = t('param')) { t('body'); } }
class B extends A { b = t('own'); constructor(p = t('p')) { t('before'); super(); t('after'); } }
new B();
class C { x = 1; constructor(y = this.x) { this.y = y; } }
log.join() + new C().y",
    )
    == "'p,before,field,param,body,own,after1'"
}

pub fn super_in_an_eval_makes_the_fields_test() {
  assert printed(
      "
class A { a = 1 }
class B extends A { b = 2; constructor() { eval('super()'); } }
class C extends A { #c = 3; constructor() { eval('(() => super())()'); } c() { return this.#c } }
class D extends A { constructor() { eval('super()'); } }
class E extends A { constructor() { eval('(() => super())()'); } }
JSON.stringify([new B(), new C().c(), new D(), new E()])",
    )
    == "'[{\"a\":1,\"b\":2},3,{\"a\":1},{\"a\":1}]'"
}

pub fn fields_of_plain_values_test() {
  let program =
    "
class A { a = -1; 'b c' = [1, , { z: null }]; 10 = `t`; u; v = { k: [] }; constructor() { this.a--; } }
class S { set x(v) { throw v } get y() { return 1 } }
class B extends S { x = 1; y = 2 }
function R() { return new Proxy({}, { defineProperty(t, k, d) { seen.push(k); return Reflect.defineProperty(t, k, d); } }); }
class P extends R { m = 1; n = 'x' }
function F() { return Object.freeze({}) }
class G extends F { m = 1 }
class T { x = 1; x = 2; y = 'q'; constructor(y) { this.y = y; this.x += y; } }
class Q { a = 1; b = 2; constructor(c, d) { this.c = c; this.d = d; } }
class W { a = 1; constructor(b, c, d) { this.b = b; this.c = c; this.d = d; } }
var seen = [], out = [];
for (let i = 0; i < 12; i++) {
  const a1 = new A(), a2 = new A(); a1.v.k.push(i); a1['b c'].push(3);
  let frozen; try { new G() } catch (e) { frozen = e.name }
  out.push(JSON.stringify([a1, a2, 'u' in a1, new B(), new P().n, frozen, new T(i).y, new Q(i, 3), new W(i, 4, 5)]).replaceAll(i, 'i'));
}
out = [...new Set(out.slice(6, 10))];
out.length + out[0] + seen.length"
  assert printed(program)
    == "'1[{\"10\":\"t\",\"a\":-2,\"b c\":[1,null,{\"z\":null},3],\"v\":{\"k\":[i]}},{\"10\":\"t\",\"a\":-2,\"b c\":[1,null,{\"z\":null}],\"v\":{\"k\":[]}},true,{\"x\":1,\"y\":2},\"x\",\"TypeError\",i,{\"a\":1,\"b\":2,\"c\":i,\"d\":3},{\"a\":1,\"b\":i,\"c\":4,\"d\":5}]24'"
}
