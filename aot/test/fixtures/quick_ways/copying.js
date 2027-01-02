console.log((() => {
const wrong = [];
const ways = { from: a => Array.from(a), slice: a => a.slice(), concat: a => [].concat(a), spread: a => [...a], iter: a => Array.from(a.values()), flat: a => a.flat() };
const changes = { set: a => { a[1] = 'w' }, push: a => a.push('p'), pop: a => a.pop(), shift: a => a.shift(), unshift: a => a.unshift('u'), splice: a => a.splice(1, 2, 's'),
  length: a => { a.length = 2 }, sort: a => a.sort((x, y) => y - x), reverse: a => a.reverse(), fill: a => a.fill('f', 1, 3), freeze: a => Object.freeze(a), name: a => { a.name = 1 },
  define: a => Object.defineProperty(a, 0, { get: () => 'got' }), remove: a => { delete a[0] } };
const text = a => JSON.stringify(a) + Object.keys(a);
for (const size of [0, 1, 3, 16, 64, 65, 80, 300])
  for (const way in ways)
    for (const change in changes) {
      const list = Array.from({ length: size }, (_, i) => i), whole = text(list);
      const copy = ways[way](list);
      if (text(copy) !== whole) wrong.push(way + size);
      changes[change](list);
      if (text(copy) !== whole) wrong.push(way + size + change);
      const changed = text(list), again = ways[way](copy);
      changes[change](again);
      if (text(copy) !== whole || text(list) !== changed) wrong.push(way + size + change + 'copy');
    }
const own = [1, 2], names = Array.from(own);
return wrong.join() + [names === own, Array.from([1, , 3]).hasOwnProperty(1), [1, , 3].slice().hasOwnProperty(1), [].concat([1, , 3]).hasOwnProperty(1)];
})());
console.log((() => {
const attempt = f => { try { const r = f(); return JSON.stringify(r) + Object.keys(r) } catch (e) { return e.name } };
class Own extends Array {}
const nested = [1, [2, , [3, [4, [5]]]], , Own.of(6, [7])];
const depths = [undefined, 0, -1, 1, 2, 3, Infinity, '1', 'x', null, 1.9, {}, Symbol(), 2n];
const big = Array.from({ length: 100 }, (_, i) => [i, [i]]);
return [...depths.map(d => attempt(() => nested.flat(d))), attempt(() => nested.flat()), attempt(() => [].flat()), big.flat().length, big.flat(2).length,
  Own.of([1]).flat() instanceof Own, attempt(() => [new Proxy([1, [2]], {}), { length: 1, 0: 3 }, 'ab'].flat())].join(' ');
})());
