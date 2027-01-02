const out = [], note = (name, x) => out.push(name + '=' + String(x));
const fails = (name, f) => { try { note(name, f()); } catch (e) { note(name, e && e.name || e); } };
const show = (r) => r.value + (r.done ? '.' : '');
function* g(a) { try { const x = yield a; const y = yield x + a; return x + y; } catch (e) { yield 'caught ' + e; } finally { out.push('finally'); } return 'after'; }
let i = g(1); note('steps', [show(i.next('lost')), show(i.next(2)), show(i.next(3)), show(i.next())]);
i = g(1); i.next(); note('throw', [show(i.throw('t')), show(i.next()), show(i.next())]);
i = g(1); i.next(); note('return', [show(i.return(7)), show(i.next())]);
i = g(1); fails('early throw', () => i.throw('early')); note('ended', show(i.next()));
let self; function* again() { fails('inside', () => self.next()); yield 1; } self = again(); note('again', show(self.next()));
function* breaks() { yield 1; throw 'broke'; } i = breaks(); i.next(); fails('broke', () => i.next()); note('then', show(i.next()));
i = g(5); i.extra = 1; note('extra', [show(i.next()), i.extra, show(i.next(1))]);
i = g(5); i.next = () => ({ value: 'own', done: true }); note('own next', show(i.next()));
let turns = 0; i = g(1); i.next = function () { turns++; return Object.getPrototypeOf(g.prototype).next.call(this); }; for (const v of i) note('own', v); note('turns', turns);
function* many(n) { for (let k = 0; k < n; k++) yield k; } let s = 0; for (const v of many(50)) s += v; note('sum', s);
note('spread', [...many(4), ...many(0)]); const [p, , q, ...rest] = many(6); note('pattern', [p, q, rest]);
for (const v of g('loop')) { note('v', v); break; }
function* outer() { const r = yield* g(2); yield r; yield* [8, 9]; } i = outer(); note('inner', [show(i.next()), show(i.next(1)), show(i.next(2)), show(i.next()), show(i.next()), show(i.next())]);
fails('not one', () => many(1).next.call({}));
const o = { *m() { yield this.k; }, k: 'kay' }; note('method', show(o.m().next()));
const odd = [NaN, null, undefined, false, -0, 3n]; function* all() { for (const v of odd) yield v; } note('odd', [...all()].map(String));
Array.prototype[Symbol.iterator].call([]).constructor; note('kept', typeof many.prototype);
console.log(out.join('\n'));
