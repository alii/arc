const out = [], note = (name, x) => out.push(name + '=' + String(x));
const keys = (o, each = () => {}) => { const ks = []; for (const k in o) { ks.push(k); each(k, o); } return ks; };
note('order', keys({ b: 1, 2: 1, a: 1, 1: 1 })); note('deleted', keys({ a: 1, b: 2, c: 3, d: 4 }, (k, o) => { delete o.b; delete o.d; })); note('added', keys({ a: 1 }, (k, o) => { o.z = 1; }).length > 0);
const big = {}; for (let i = 0; i < 50; i++) big['k' + i] = i; note('big', keys(big, (k, o) => { if (k === 'k3') for (let i = 4; i < 48; i++) delete o['k' + i]; }));
note('list', keys([5, , 7])); note('shrinks', keys([1, 2, 3, 4], (k, l) => { l.length = 2; })); note('text', keys('héy')); note('none', [keys(null), keys(undefined), keys(5), keys({})].join('|'));
const proto = { p: 1, hidden: 1, own: 1 }, child = Object.create(proto, { hidden: { value: 1 } }); child.own = 2; note('inherited', keys(child)); note('inherited deleted', keys(child, () => { delete proto.p; }));
note('restored', keys({ a: 1, b: 2 }, (k, o) => { delete o.b; o.b = 3; })); note('bytes', keys(new Uint8Array(3)));
function F() { this.x = 1; } F.prototype.y = 2; note('class', keys(new F())); note('function', keys(Object.assign(() => {}, { q: 1 })));
note('proxy', keys(new Proxy({ a: 1, b: 2 }, { ownKeys: () => ['b', 'a', 'c'] })));
let k; for (k in { left: 1, over: 2 }); note('left', k); const t = {}; for (t.at in { one: 1, two: 2 }); note('member', t.at); for (var [c] in { xy: 1, zw: 2 }); note('pattern', c);
outer: for (const a in { 1: 0, 2: 0 }) for (const b in { 3: 0, 4: 0 }) { if (b === '4') continue outer; if (a === '2') break outer; note('pair', a + b); }
function* slowly(o) { for (const k in o) { yield k; } } const g = slowly(big), got = []; for (const v of g) { got.push(v); delete big.k49; } note('generator', got);
const fns = []; for (const k in { u: 1, v: 2 }) fns.push(() => k); note('closures', fns.map((f) => f()));
(async () => { const o = { a: 1, b: 2, c: 3 }, ks = []; for (const k in o) { ks.push(await k); delete o.b; } note('async', ks); console.log(out.join('\n')); })();
