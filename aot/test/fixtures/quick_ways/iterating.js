const out = [], say = (...a) => out.push(a.map(String).join(' '));
const tries = (name, f) => { try { say(name, f()); } catch (e) { say(name, 'threw', e instanceof Error ? e.name : e); } };
const from = (step, more) => ({ [Symbol.iterator]() { let i = 0; return { next() { return step(i++, this); }, return() { say('closed', i); return {}; }, ...more }; } });
const upTo = (n) => (i) => ({ value: i, done: i >= n });
const total = (it) => { let s = ''; for (const x of it) s += x + ','; return s; };
tries('plain', () => total(from(upTo(3))));
tries('turned round', () => total(from((i) => ({ done: i > 2, value: i * 2 }))));
tries('no done', () => total(from((i) => i < 2 ? { value: i } : { done: 1 })));
tries('getters', () => total(from((i) => ({ get done() { say('done?'); return i > 1; }, get value() { say('value?'); return i; } }))));
tries('not an object', () => total(from((i) => i)));
tries('throws', () => total(from((i) => { if (i > 1) throw 'mine'; return { value: i, done: false }; })));
tries('left early', () => { for (const x of from(upTo(9))) if (x > 2) return x; });
tries('thrown out of', () => { for (const x of from(upTo(9))) if (x > 1) throw 'body'; });
tries('spread', () => [...from(upTo(3))].length + Math.max(...from(upTo(4))));
tries('unpacked', () => { const [a, , b = 7, ...c] = from(upTo(5)); return [a, b, c.length]; });
tries('a native next', () => { const it = [5, 6][Symbol.iterator](); return total({ [Symbol.iterator]: () => ({ next: it.next.bind(it) }) }); });
tries('next of another', () => total({ [Symbol.iterator]: () => ({ next: function () { return this.left-- ? { value: this.left } : { done: true }; }, left: 2 }) }));
function* who() { yield typeof this; yield this === globalThis; }
function* strictly() { 'use strict'; yield typeof this; yield String(this); }
tries('this of a generator', () => [...who(), ...who.call(5), ...strictly(), ...strictly.call(5)].join());
function* passes() { const got = yield* strictly(); return yield got; }
tries('handed on', () => { const g = passes(); return [g.next().value, g.next().value, g.next().done, g.next(4).value, g.next().done]; });
tries('made its own', () => { function* g() { yield 1; } g.prototype.next = function () { return { done: this.was, value: this.was = true }; }; return total(g()); });
tries('another prototype', () => { function* g() { yield 1; } g.prototype = null; const i = g(); return Object.getPrototypeOf(i) === Object.getPrototypeOf(g.prototype ?? who.prototype) && total(i); });
tries('with a property', () => { function* g() { yield 1; yield 2; } g.prototype.extra = 3; const i = g(); i.own = 4; return total(i) + i.extra + i.own; });
tries('from within', () => { let g; function* f() { yield 1; yield total(g); } g = f(); return total(g); });
tries('generator without end', () => { function* g(a = [...g()]) { yield a; } return g(); });
tries('iterator without end', () => { const o = { [Symbol.iterator]() { return this; }, next() { return total(o); } }; return total(o); });
async function later(x) { 'use strict'; say('in', x, typeof this); await null; say('after', x); return x; }
async function fails(x = missing) { return x; }
const ends = (name, p) => p.then((v) => say(name, 'gave', v), (e) => say(name, 'failed', e.name));
ends('later', later.call(5, 1)); ends('fails', fails()); ends('arrow', (async (x) => x + 1)(2));
ends('awaited', (async () => { let s = 0; for (const x of from(upTo(3))) s += await x; return s; })());
(async () => { for (let i = 0; i < 40; i++) await null; console.log(out.join('\n')); })();
