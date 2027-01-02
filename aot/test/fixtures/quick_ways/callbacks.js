'use strict';
const out = [], show = (x) => Array.isArray(x) ? '[' + x.map(show).join() + ']' : Object.is(x, -0) ? '-0' : String(x);
const note = (name, x) => out.push(name + '=' + show(x));
const a = [3, 1, 2], odd = [true, false, null, undefined, NaN, Infinity, -Infinity, -0, 'x', 5n];
note('map', a.map((v, i, all) => v * 10 + i + all.length));
note('this', a.map(function (v) { return v + this.by; }, { by: 5 }));
note('filter', odd.filter((v) => v));
note('kept', odd.filter((v) => !v));
note('results', a.filter((v) => [0, 'no', null][v - 1]));
note('odd', odd.map((v) => v));
note('some', [a.some((v) => v > 2), a.some((v) => v > 3), odd.some((v) => v === null)]);
note('every', [a.every((v) => v), a.every((v) => v - 1), [].every((v) => v)]);
note('find', [a.find((v) => v < 3), a.find((v) => v > 9), a.findIndex((v) => v === 2), odd.findIndex((v) => v !== v)]);
note('reduce', [a.reduce((s, v, i) => s + v * i), a.reduce((s, v) => s + v, ''), [7].reduce((s, v) => s + v)]);
try { [].reduce((s, v) => s + v); } catch (e) { note('empty', e.name); }
let seen = [];
[1, , 3].forEach((v, i, all) => { seen.push(v, i); if (i === 0) all.push(4); });
note('hole', seen);
note('gaps', [1, , 3].map((v) => v + 1).hasOwnProperty(1));
seen = [];
const shrinking = [1, 2, 3, 4];
shrinking.forEach((v) => { seen.push(v); shrinking.pop(); });
note('shrinks', seen);
const changed = [1, 2, 3];
note('changes', changed.map((v, i) => { changed[2] = 9; return changed[i]; }));
try { a.map((v) => { if (v === 1) throw 'stop' + v; return v; }); } catch (e) { note('thrown', e); }
try { a.map(1); } catch (e) { note('not', e.name); }
note('made', a.map((v) => () => v).map((f) => f()));
note('nested', a.map((v) => a.filter((w) => w < v).reduce((s, w) => s + w, 0)));
note('native', ['1', '2', '3'].map(Number).concat(['a', ''].filter(Boolean), [4, 5].map(String)));
note('bound', a.map(function (v) { return this + v; }.bind(10)));
class Kept { constructor(v) { this.v = v; } get twice() { return this.v * 2; } }
note('objects', a.map((v) => new Kept(v)).map((k) => k.twice));
const word = /(\w)(x)?-/g;
note('replace', ['a-b-', '', 'é'].map((t) => t.replace(word, (m, c, x, at, s) => [c, x, at, s.length])));
note('global', ['a-b-'.replaceAll(/-/g, (m, at) => at), 'a-b-'.replace(/-/, () => '$&'), '\n\na'.replace(/^\n/g, () => '')]);
try { 'a-b-'.replace(word, (m) => { throw 'stop' + m; }); } catch (e) { note('thrown', [e, word.lastIndex]); }
try { 'a'.replaceAll(/a/, () => 1); } catch (e) { note('not', e.name); }
function down() { return 'a'.replace(/a/, down); }
try { down(); } catch (e) { note('deep', e.name); }
console.log(out.join('\n'));
