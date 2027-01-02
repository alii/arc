//// Loops over Object.entries(o), which do without the array of arrays where nobody can
//// tell. The expected answers are Node's.

import arc/engine.{Returned}

const loops =
  "
var out = []; const log = f => { let v; try { v = f(); } catch (e) { v = e.constructor.name; } out.push(JSON.stringify(v).replaceAll('\"', '`')); };
const o = { a: 1, b: { c: 2 }, 3: 'x', d: 6 };
const each = (x, f) => { const r = []; for (const e of Object.entries(x)) f(r, e); return r; };
log(() => { const r = []; for (const [k, v] of Object.entries(o)) r.push(k, v); return r; });
log(() => each(o, (r, e) => { e.push(Array.isArray(e)); r.push(e); }));
log(() => { const r = []; for (const [k, ...v] of Object.entries(o)) r.push(k, v); for (const [, , third = 'none'] of Object.entries(o)) r.push(third); return r; });
log(() => { const r = [], p = { a: 1, b: 2, c: 3 }; for (const [k, v] of Object.entries(p)) { p.z = 1; delete p.c; p.b = 9; r.push(k, v); } return r; });
log(() => { const r = []; for (const [k, v] of Object.entries({ w: 1, x: 2 })) for (const [l, m] of Object.entries({ k, v })) r.push(l, m); return r; });
log(() => { function* g(x) { for (const [k, v] of Object.entries(x)) { yield k; yield v; } } return [...g({ a: 1, b: 2 })]; }); log(() => { function* g(x) { yield* Object.entries(x); } return [...g({ a: 1, b: 2 })]; });
log(() => { const [a, ...b] = Object.entries({ p: 1, q: 2, r: 3 }); return [b, a]; }); log(() => each('hi', (r, e) => r.push(e))); log(() => each(null, () => 0)); log(() => each(new Proxy({ a: 1 }, {}), (r, e) => r.push(e)));
log(() => { const big = {}; for (let i = 0; i < 200; i++) big['k' + i] = { i }; let s = 0; for (let q = 0; q < 100; q++) for (const [k, v] of Object.entries(big)) { const junk = [k, { v }]; s += v.i + junk.length; } return s; });
// the array's iterator can still be seen once somebody gave it a return method
log(() => { const p = Object.getPrototypeOf([][Symbol.iterator]()), r = []; p.return = function () { r.push([...this]); return {}; }; try { for (const [k] of Object.entries({ a: 1, b: 2, c: 3 })) { r.push(k); break; } for (const e of Object.entries({ a: 1, b: 2, c: 3 })) { r.push(e); if (r.length > 4) break; } } finally { delete p.return; } return r; });
log(() => { const p = Array.prototype, it = p[Symbol.iterator], r = []; p[Symbol.iterator] = function* () { r.push('asked'); for (let i = 0; i < this.length; i++) yield this[i]; }; try { for (const [k, v] of Object.entries({ a: 1, b: 2 })) r.push(k, v); } finally { p[Symbol.iterator] = it; } return r; });
log(() => { const entries = Object.entries, r = []; Object.entries = () => [['mine', 1]]; for (const [k] of Object.entries({ a: 1 })) r.push(k); Object.entries = entries; return r; });
out.join('\\n')
"

pub fn loop_over_entries_test() {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), loops)
  assert engine.inspect(eng, value)
    == "'"
    <> "[`3`,`x`,`a`,1,`b`,{`c`:2},`d`,6]\\n"
    <> "[[`3`,`x`,true],[`a`,1,true],[`b`,{`c`:2},true],[`d`,6,true]]\\n"
    <> "[`3`,[`x`],`a`,[1],`b`,[{`c`:2}],`d`,[6],`none`,`none`,`none`,`none`]\\n"
    <> "[`a`,1,`b`,2,`c`,3]\\n"
    <> "[`k`,`w`,`v`,1,`k`,`x`,`v`,2]\\n"
    <> "[`a`,1,`b`,2]\\n"
    <> "[[`a`,1],[`b`,2]]\\n"
    <> "[[[`q`,2],[`r`,3]],[`p`,1]]\\n"
    <> "[[`0`,`h`],[`1`,`i`]]\\n"
    <> "`TypeError`\\n"
    <> "[[`a`,1]]\\n"
    <> "2030000\\n"
    <> "[[1],`a`,[[`b`,2],[`c`,3]],[`a`,1],[`b`,2],[[`c`,3]]]\\n"
    <> "[`asked`,`asked`,`a`,1,`asked`,`b`,2]\\n"
    <> "[`mine`]"
    <> "'"
}
