//// Positions that are not there, lengths set by hand, keys of nothing and primitives
//// taken apart, each answered as Node does

import arc/engine.{Returned}

const program =
  "
var out = [];
function t(name, f) { let r; try { r = f(); r = typeof r === 'string' ? r : JSON.stringify(r) ?? String(r) } catch (e) { r = e.name } out.push(name + ': ' + r) }
function rep(name, f) { t(name, () => { let r; for (let i = 0; i < 4; i++) r = f(i); return r }) }
function hide(o, k, d) { Object.defineProperty(o, k, { configurable: true, ...d }) }
// reading where nothing is
const at = (o, i) => o[i];
for (const [name, o] of [['list', [1, 2, 3]], ['empty', []], ['holes', [1, , 3]], ['odd', Object.assign([1, 2], { x: 1 })], ['locked', Object.freeze([1, 2])], ['long', Array.from({ length: 100 }, (_, i) => i)], ['text', 'abc'], ['wide', 'a\\u00e9\\u4e2d'], ['object', { 0: 'z', 5: 'five' }], ['typed', new Uint8Array([7, 8])], ['args', (function () { return arguments })(4, 5)], ['odd args', (function () { arguments.x = 1; delete arguments[0]; return arguments })(4, 5)], ['number', 5], ['symbol', Symbol.iterator], ['boxed', Object('xy')]]) {
  rep(name, () => [-1, -2, 0, 1, 2, 3, 5, 100, 4294967294, 4294967295, 4294967296, -4294967296].map(i => encodeURIComponent(String(at(o, i)))).join());
}
rep('with a prototype that has them', () => {
  hide(Array.prototype, 7, { value: 'a7' }); hide(Array.prototype, '-1', { value: 'a-1' });
  hide(String.prototype, 7, { value: 's7' }); hide(String.prototype, '-1', { get() { return 's-1' + typeof this } });
  hide(Object.prototype, 8, { value: 'o8' }); hide(Object.prototype, '-2', { get() { return 'o-2' + Object.prototype.toString.call(this) } });
  const r = [[1], 'abc', { a: 1 }, (function () { return arguments })(1), new Uint8Array(1)].map(o => [7, -1, 8, -2, 9].map(i => String(at(o, i))).join()).join('|');
  delete Array.prototype[7]; delete Array.prototype['-1']; delete String.prototype[7]; delete String.prototype['-1']; delete Object.prototype[8]; delete Object.prototype['-2'];
  return r + [[1], 'abc', {}].map(o => [7, -1, 8, -2].map(i => String(at(o, i))).join()).join('|');
});
rep('a list whose prototype is a list', () => { const a = [1]; Object.setPrototypeOf(a, [10, 20, 30]); return [0, 1, 2, 3, -1].map(i => String(at(a, i))).join() });
rep('a list whose prototype is a proxy', () => { const seen = [], a = [1]; Object.setPrototypeOf(a, new Proxy([], { get(t, k) { seen.push(String(k)); return 'p' } })); return [0, 1, -1].map(i => at(a, i)).join() + seen });
// writing there
const set = (o, i, v) => { o[i] = v; return o };
rep('negative positions', () => { const a = set(set([1, 2], -1, 'x'), -2, 'y'); return JSON.stringify(Object.entries(a)) + a.length + at(a, -1) + at(a, -2) });
rep('negative on an object', () => JSON.stringify(set(set({}, -1, 'x'), -1, 'y')));
rep('negative on a frozen list', () => at(set(Object.freeze([1]), -1, 'x'), -1));
t('negative on a frozen list, strict', () => { 'use strict'; Object.freeze([1])[-1] = 3 });
rep('negative on a typed list', () => JSON.stringify(Object.keys(set(new Uint8Array(1), -1, 5))) + at(new Uint8Array(1), -1));
rep('a gap', () => { const a = set([1, 2], 5, 'z'); return JSON.stringify(a) + a.length + (3 in a) + Object.keys(a) });
rep('a big gap', () => { const a = set([1, 2], 5000, 'z'); return a.length + Object.keys(a).join() + at(a, 4000) });
rep('a huge gap', () => { const a = set([1, 2], 4294967294, 'z'); return a.length + Object.keys(a).join() });
rep('not a position', () => { const a = set([1, 2], 4294967295, 'z'); return a.length + Object.keys(a).join() });
rep('a gap that a setter watches', () => { const seen = []; hide(Array.prototype, 4, { set(v) { seen.push(v, this.length) } }); const a = set(set([1], 4, 'w'), 6, 'u'); delete Array.prototype[4]; return seen.join() + a.length + Object.keys(a) });
// the length
const len = (a, n) => { a.length = n; return a };
rep('to nothing', () => { const a = len([1, 2, 3], 0); a.push(4); return JSON.stringify(a) + a.length });
rep('shorter', () => JSON.stringify(len([1, 2, 3], 2)) + JSON.stringify(len([1, 2, 3], 3)) + JSON.stringify(len([1, , , 4], 2)));
rep('longer', () => { const a = len([1], 4); return JSON.stringify(a) + a.length + (2 in a) });
rep('long and shorter', () => { const a = Array.from({ length: 300 }, (_, i) => i); let r = ''; for (const n of [299, 257, 256, 255, 100, 17, 16, 15, 1, 0]) { len(a, n); r += a.length + ':' + a.reduce((x, y) => x + y, 0) + ' ' + at(a, n) + ' '; a.push(7); r += a.length + ' '; a.pop() } return r });
rep('with more on it', () => { const a = Object.assign([1, 2, 3], { x: 1 }); len(a, 1); return JSON.stringify(Object.entries(a)) });
rep('a fixed element', () => { const a = [1, 2, 3, 4]; Object.defineProperty(a, 1, { value: 9, configurable: false }); return len(a, 0).length + JSON.stringify(a) });
t('a fixed element, strict', () => { 'use strict'; const a = [1, 2, 3]; Object.defineProperty(a, 1, { value: 9, configurable: false }); a.length = 0 });
rep('frozen', () => len(Object.freeze([1, 2]), 0).length + '' + len(Object.freeze([1, 2]), 2).length);
for (const n of [-1, 1.5, '2', '2x', null, true, NaN, 4294967296, { valueOf() { return 1 } }, 1n]) rep('length = ' + typeof n + String(n), () => JSON.stringify(len([1, 2, 3], n)));
t('length = {}', () => len([1], {}));
rep('a list under another', () => { const a = Object.create([1, 2]); len(a, 0); return a.length + JSON.stringify(Object.keys(a)) + Object.getPrototypeOf(a).length });
rep('while it is walked', () => { const a = [1, 2, 3, 4]; let r = ''; for (const x of a) { r += x; if (x === 2) a.length = 0 } a.push(5); return r + a });
// keys of nothing
rep('keys of nothing', () => { let n = 0; for (const k in null) n++; for (const k in undefined) n++; for (const k in 5) n++; for (const k in 'ab') n++; for (const k in false) n++; return n });
// taking primitives apart
hide(String.prototype, 'kind', { get() { 'use strict'; return typeof this } });
hide(Number.prototype, 'kind', { get() { 'use strict'; return typeof this } });
hide(Boolean.prototype, 'kind', { get() { return typeof this } });
rep('a string', () => { const { length, kind, 0: first, [1]: second, none = 'd', ...rest } = 'abc'; return [length, kind, first, second, none, JSON.stringify(rest)].join() });
rep('a string without the rest', () => { const { length, kind, 0: first, [length - 1]: last, none = 'd' } = 'abc'; return [length, kind, first, last, none].join() });
rep('others', () => { const { kind, toFixed } = 5, { kind: b } = true, { description } = Symbol('s'), { constructor: { name } } = 5n; return [kind, typeof toFixed, b, description, name].join() });
rep('assigning', () => { let a, b, c; ({ length: a, kind: b, ...c } = 'xy'); ({ kind: b } = 7); return [a, b, JSON.stringify(c)].join() });
rep('parameters', () => (({ length }, { kind }) => length + kind)('abc', 1));
for (const v of [null, undefined]) { const r = f => { try { f(); return 'fine' } catch (e) { return e.name } }; t('nothing ' + v, () => [r(() => { const {} = v }), r(() => { const { a } = v }), r(() => { const { ...a } = v }), r(() => { ({} = v) }), r(() => { (({ a }) => a)(v) }), r(() => { for (const { a } of [v]); })].join()) }
t('order', () => { const seen = []; try { const { [seen.push('key')]: x } = null } catch (e) { seen.push(e.name) } return seen.join() });
t('a name not ready', () => { const { a } = b; const b = 1 });
// comparing kinds
const things = [undefined, null, true, false, 0, -0, 1, 1.5, NaN, Infinity, '', '0', '1', 'a', 'undefined', 1n, 0n, {}, [], [1], () => 1, Symbol.iterator, 2 ** 53, 'x'.repeat(300), 'x'.repeat(300)];
rep('=== and ==', () => things.map(a => things.map(b => (a === b ? 1 : 0) + (a == b ? 2 : 0) + (a !== b ? 4 : 0) + (a != b ? 8 : 0)).map(n => n.toString(16)).join('')).join('\\n'));
rep('=== as a value', () => things.map(a => things.map(b => { const e = a === b, l = a == b; return +e + 2 * l }).join('')).join('\\n'));
rep('=== with fixed ones', () => things.map(a => { let r = ''; if (a === 1) r += 1; if (a === '1') r += 2; if (a === null) r += 3; if (a === undefined) r += 4; if (a === true) r += 5; if (a === 1.5) r += 6; if (a == 1) r += 7; if (a == '1') r += 8; if (a == null) r += 9; if (a == true) r += 'a'; if (a == 1.5) r += 'b'; if (a === 'undefined') r += 'c'; return r }).join());
t('not ready yet', () => { const f = () => x === undefined; const r = (() => { try { return f() } catch (e) { return e.name } })(); let x; return r + f() });
t('not ready yet 2', () => { const f = y => y === x; const r = (() => { try { return f(undefined) } catch (e) { return e.name } })(); let x; return r + f() });
out.join('\\n')
"

pub fn edges_of_lists_test() {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), program)
  assert engine.inspect(eng, value)
    == "'"
    <> "list: undefined,undefined,1,2,3,undefined,undefined,undefined,undefined,undefined,undefined,undefined\\n"
    <> "empty: undefined,undefined,undefined,undefined,undefined,undefined,undefined,undefined,undefined,undefined,undefined,undefined\\n"
    <> "holes: undefined,undefined,1,undefined,3,undefined,undefined,undefined,undefined,undefined,undefined,undefined\\n"
    <> "odd: undefined,undefined,1,2,undefined,undefined,undefined,undefined,undefined,undefined,undefined,undefined\\n"
    <> "locked: undefined,undefined,1,2,undefined,undefined,undefined,undefined,undefined,undefined,undefined,undefined\\n"
    <> "long: undefined,undefined,0,1,2,3,5,undefined,undefined,undefined,undefined,undefined\\n"
    <> "text: undefined,undefined,a,b,c,undefined,undefined,undefined,undefined,undefined,undefined,undefined\\n"
    <> "wide: undefined,undefined,a,%C3%A9,%E4%B8%AD,undefined,undefined,undefined,undefined,undefined,undefined,undefined\\n"
    <> "object: undefined,undefined,z,undefined,undefined,undefined,five,undefined,undefined,undefined,undefined,undefined\\n"
    <> "typed: undefined,undefined,7,8,undefined,undefined,undefined,undefined,undefined,undefined,undefined,undefined\\n"
    <> "args: undefined,undefined,4,5,undefined,undefined,undefined,undefined,undefined,undefined,undefined,undefined\\n"
    <> "odd args: undefined,undefined,undefined,5,undefined,undefined,undefined,undefined,undefined,undefined,undefined,undefined\\n"
    <> "number: undefined,undefined,undefined,undefined,undefined,undefined,undefined,undefined,undefined,undefined,undefined,undefined\\n"
    <> "symbol: undefined,undefined,undefined,undefined,undefined,undefined,undefined,undefined,undefined,undefined,undefined,undefined\\n"
    <> "boxed: undefined,undefined,x,y,undefined,undefined,undefined,undefined,undefined,undefined,undefined,undefined\\n"
    <> "with a prototype that has them: a7,a-1,o8,o-2[object Array],undefined|s7,s-1object,o8,o-2[object String],undefined|undefined,undefined,o8,o-2[object Object],undefined|undefined,undefined,o8,o-2[object Arguments],undefined|undefined,undefined,undefined,undefined,undefinedundefined,undefined,undefined,undefined|undefined,undefined,undefined,undefined|undefined,undefined,undefined,undefined\\n"
    <> "a list whose prototype is a list: 1,20,30,undefined,undefined\\n"
    <> "a list whose prototype is a proxy: 1,p,p1,-1\\n"
    <> "negative positions: [[\"0\",1],[\"1\",2],[\"-1\",\"x\"],[\"-2\",\"y\"]]2xy\\n"
    <> "negative on an object: {\"-1\":\"y\"}\\n"
    <> "negative on a frozen list: undefined\\n"
    <> "negative on a frozen list, strict: TypeError\\n"
    <> "negative on a typed list: [\"0\"]undefined\\n"
    <> "a gap: [1,2,null,null,null,\"z\"]6false0,1,5\\n"
    <> "a big gap: 50010,1,5000undefined\\n"
    <> "a huge gap: 42949672950,1,4294967294\\n"
    <> "not a position: 20,1,4294967295\\n"
    <> "a gap that a setter watches: w,170,6\\n"
    <> "to nothing: [4]1\\n"
    <> "shorter: [1,2][1,2,3][1,null]\\n"
    <> "longer: [1,null,null,null]4false\\n"
    <> "long and shorter: 299:44551 undefined 300 257:32896 undefined 258 256:32640 undefined 257 255:32385 undefined 256 100:4950 undefined 101 17:136 undefined 18 16:120 undefined 17 15:105 undefined 16 1:0 undefined 2 0:0 undefined 1 \\n"
    <> "with more on it: [[\"0\",1],[\"x\",1]]\\n"
    <> "a fixed element: 2[1,9]\\n"
    <> "a fixed element, strict: TypeError\\n"
    <> "frozen: 22\\n"
    <> "length = number-1: RangeError\\n"
    <> "length = number1.5: RangeError\\n"
    <> "length = string2: [1,2]\\n"
    <> "length = string2x: RangeError\\n"
    <> "length = objectnull: []\\n"
    <> "length = booleantrue: [1]\\n"
    <> "length = numberNaN: RangeError\\n"
    <> "length = number4294967296: RangeError\\n"
    <> "length = object[object Object]: [1]\\n"
    <> "length = bigint1: TypeError\\n"
    <> "length = {}: RangeError\\n"
    <> "a list under another: 0[\"length\"]2\\n"
    <> "while it is walked: 125\\n"
    <> "keys of nothing: 2\\n"
    <> "a string: 3,string,a,b,d,{\"2\":\"c\"}\\n"
    <> "a string without the rest: 3,string,a,c,d\\n"
    <> "others: number,function,object,s,BigInt\\n"
    <> "assigning: 2,number,{\"0\":\"x\",\"1\":\"y\"}\\n"
    <> "parameters: 3number\\n"
    <> "nothing null: TypeError,TypeError,TypeError,TypeError,TypeError,TypeError\\n"
    <> "nothing undefined: TypeError,TypeError,TypeError,TypeError,TypeError,TypeError\\n"
    <> "order: TypeError\\n"
    <> "a name not ready: ReferenceError\\n"
    <> "=== and ==: 36ccccccccccccccccccccccc\\n"
    <> "63ccccccccccccccccccccccc\\n"
    <> "cc3ccc6ccccc6cc6ccc6ccccc\\n"
    <> "ccc366cccc66cccc6c6cccccc\\n"
    <> "ccc633cccc66cccc6c6cccccc\\n"
    <> "ccc633cccc66cccc6c6cccccc\\n"
    <> "cc6ccc3ccccc6cc6ccc6ccccc\\n"
    <> "ccccccc3ccccccccccccccccc\\n"
    <> "ccccccccccccccccccccccccc\\n"
    <> "ccccccccc3ccccccccccccccc\\n"
    <> "ccc666cccc3ccccc6c6cccccc\\n"
    <> "ccc666ccccc3cccc6cccccccc\\n"
    <> "cc6ccc6ccccc3cc6ccc6ccccc\\n"
    <> "ccccccccccccc3ccccccccccc\\n"
    <> "cccccccccccccc3cccccccccc\\n"
    <> "cc6ccc6ccccc6cc3ccc6ccccc\\n"
    <> "ccc666cccc66cccc3c6cccccc\\n"
    <> "ccccccccccccccccc3ccccccc\\n"
    <> "ccc666cccc6ccccc6c3cccccc\\n"
    <> "cc6ccc6ccccc6cc6ccc3ccccc\\n"
    <> "cccccccccccccccccccc3cccc\\n"
    <> "ccccccccccccccccccccc3ccc\\n"
    <> "cccccccccccccccccccccc3cc\\n"
    <> "ccccccccccccccccccccccc33\\n"
    <> "ccccccccccccccccccccccc33\\n"
    <> "=== as a value: 3200000000000000000000000\\n"
    <> "2300000000000000000000000\\n"
    <> "0030002000002002000200000\\n"
    <> "0003220000220000202000000\\n"
    <> "0002330000220000202000000\\n"
    <> "0002330000220000202000000\\n"
    <> "0020003000002002000200000\\n"
    <> "0000000300000000000000000\\n"
    <> "0000000000000000000000000\\n"
    <> "0000000003000000000000000\\n"
    <> "0002220000300000202000000\\n"
    <> "0002220000030000200000000\\n"
    <> "0020002000003002000200000\\n"
    <> "0000000000000300000000000\\n"
    <> "0000000000000030000000000\\n"
    <> "0020002000002003000200000\\n"
    <> "0002220000220000302000000\\n"
    <> "0000000000000000030000000\\n"
    <> "0002220000200000203000000\\n"
    <> "0020002000002002000300000\\n"
    <> "0000000000000000000030000\\n"
    <> "0000000000000000000003000\\n"
    <> "0000000000000000000000300\\n"
    <> "0000000000000000000000033\\n"
    <> "0000000000000000000000033\\n"
    <> "=== with fixed ones: 49,39,578a,,,,178a,6b,,,,,278a,,c,78a,,,,78a,,,,,\\n"
    <> "not ready yet: ReferenceErrortrue\\n"
    <> "not ready yet 2: ReferenceErrortrue"
    <> "'"
}
