console.log((() => {
const attempt = f => { try { return String(f()) } catch (e) { return e.name } };
const values = [{ a: 1, b: [1, , 'é"'], c: undefined, d: () => 1 }, [], {}, null, undefined, () => 1, Symbol(), 1n, NaN, -0, 'x\u2028', new Date(0), { toJSON() { return { k: this === values[12] } } },
  { toJSON(k) { return [k] } }, new Map([[1, 2]]), new Number(3), { get g() { throw new RangeError('g') } }, [[[1]]], new Proxy([1, { a: 2 }], {})];
const circle = {}; circle.self = circle; values.push(circle);
const alone = values.map(v => attempt(() => JSON.stringify(v)));
const same = [[undefined], [undefined, undefined], [null, null], [null, ''], [null, 0], [{}, {}], [5, null], ['a', null]]
  .filter(more => values.some((v, i) => attempt(() => JSON.stringify(v, ...more)) !== alone[i]));
return [same.length, alone.join(' '), attempt(() => JSON.stringify()), JSON.stringify({ a: [1] }, null, 1), JSON.stringify({ a: 1, b: 2 }, ['b']), JSON.stringify({ a: 1 }, (k, v) => k ? v + 1 : v)].join(' ');
})());
