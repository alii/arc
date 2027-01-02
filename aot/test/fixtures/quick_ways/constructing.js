console.log((() => {
const show = a => [Array.isArray(a), a.length, Object.keys(a).join(), Object.getPrototypeOf(a) === Array.prototype].join();
const attempt = f => { try { return show(f()) } catch (e) { return e.name } };
const lists = [[], [0], [3], [-0], [1.5], [-1], [4294967295], [4294967296], ['3'], [undefined], [null], [[3]], [NaN], [2n], [1, 2], [undefined, undefined]];
const odd = lists.map(l => attempt(() => new Array(...l)) + ' ' + attempt(() => Array(...l)) + ' ' + attempt(() => Reflect.construct(Array, l)))
  .filter(s => new Set(s.split(' ')).size > 1);
class Own extends Array {}
const a = new Array(3), b = new Array(70);
a[1] = 'x'; b[69] = 1; b.push(2);
return [odd.length, lists.map(l => attempt(() => new Array(...l))).join('|'), attempt(() => a), b.length, 1 in b, new Own(3).length, new Own(1, 2) instanceof Own,
  new Array(3).fill(0).join(), [...new Array(2)].length, new Array(2).concat([1]).length].join(' ');
})());
console.log((() => {
class Base { constructor(a, b) { this.a = a; this.b = b; this.target = new.target.name; this.count = arguments.length } }
class Derived extends Base { constructor(...args) { super(...args); this.derived = true } }
function Plain(a) { this.a = a; if (a === 'object') return { replaced: true }; if (a === 'throws') throw new RangeError('no') }
function Target() {}
Target.prototype = { from: 'target' };
const odd = function odd() {}; odd.prototype = 5;
const arrow = () => {}, bound = Base.bind(null, 'bound');
const show = o => JSON.stringify(o) + (o.from || '') + [Base, Derived, Plain, Array, Map].filter(c => o instanceof c).map(c => c.name);
const attempt = f => { try { return show(f()) } catch (e) { return e.name } };
const args = [[], [1, 2], [1, , 3], { length: 2, 0: 'x' }, { length: '1', 0: 'y' }, new Set([1]), 'ab', undefined, null, 5, new Proxy([1, 2], {}),
  (function () { return arguments })(7, 8), Object.freeze([9])];
const out = args.map(list => attempt(() => Reflect.construct(Base, list)));
for (const of of [Base, Derived, Plain, bound, Array, Map, arrow, Math.max, Base.prototype, undefined, new Proxy(Base, {})])
  for (const target of [Base, Derived, Target, odd, Array, bound, arrow, Math.max, {}, undefined, new Proxy(Target, {})])
    out.push(attempt(() => Reflect.construct(of, [], target)));
out.push(attempt(() => Reflect.construct(Plain, ['object'])), attempt(() => Reflect.construct(Plain, ['throws'])), attempt(() => Reflect.construct(Plain)));
out.push(attempt(() => Reflect.construct(Base, { get length() { throw new SyntaxError('l') } })));
return out.join(' ');
})());
