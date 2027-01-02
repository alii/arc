const out = [], note = (name, x) => out.push(name + '=' + x);
const words = ['b', 'a', 'é', 'B', '10', '9', ''];
note('texts', words.sort().join('|'));
note('numbers', [10, 9, 1, -1, 2.5, 100].sort());
note('by', [10, 9, 1, -1, 2.5, 100].sort((a, b) => a - b));
note('down', [10, 9, 1, -1, 2.5, 100].sort((a, b) => b - a));
note('mixed', [3, undefined, 'x', null, true, 1].sort().map(String));
note('last', [3, undefined, 1, undefined, 2].sort((a, b) => b - a).map(String));
const rows = [];
for (let i = 0; i < 40; i++) rows.push({ k: i * 7 % 5, i });
note('stable', rows.sort((a, b) => a.k - b.k).map((r) => r.k + ':' + r.i));
note('texted', rows.toSorted((a, b) => (a.i < b.i ? '-1' : 1)).slice(0, 5).map((r) => r.i));
note('nan', [3, 1, 2].sort(() => NaN));
note('objects', [1, 2, 3].sort((a, b) => ({ valueOf() { return b - a; } })));
note('locale', ['c', 'a', 'b'].sort((a, b) => a.localeCompare(b)));
try { [2, 1].sort(() => { throw 'no'; }); } catch (e) { note('thrown', e); }
try { [2, 1].sort((a, b) => 1n); } catch (e) { note('big', e.name); }
try { [2, 1].sort('x'); } catch (e) { note('not', e.name); }
const a = [3, 1, 2], b = a.toSorted();
note('copies', a + ' ' + b + ' ' + (a.sort() === a) + ' ' + [].sort().length);
const many = [];
for (let i = 0; i < 200; i++) many.push((i * 7919) % 211);
note('many', many.sort((x, y) => x - y).every((v, i) => i === 0 || many[i - 1] <= v));
const holes = [3, , 1]; holes.sort();
note('holes', holes.length + ' ' + (2 in holes) + holes);
console.log(out.join('\n'));
