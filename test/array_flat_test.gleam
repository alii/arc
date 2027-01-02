//// Array.prototype.flat and flatMap. The expected answers are Node's.

import arc/engine.{Returned}

const program =
  "
var out = []; const log = f => { let v; try { v = f(); } catch (e) { v = e.constructor.name; } out.push(JSON.stringify(v, (k, x) => x === undefined ? 'U' : x).replaceAll('\"', '`')); };
const nested = [1, [2, [3, [4, [5, []]]]], [], [[]], [6, 7], [8, [9]]];
for (const depth of [undefined, 0, 1, 2, 3, Infinity, -1, '2', 1.9]) log(() => nested.flat(depth));
log(() => [[1, , 2], , 3].flat()); log(() => [[1, 2], [3, , 4]].flat(2).length); log(() => [new Proxy([1, 2], {}), 3].flat()); log(() => [{ length: 1, 0: 1 }, [{}]].flat());
log(() => { const self = [1]; self.push(self); return [self.flat().length, self.flat(20).length]; }); log(() => { const self = [1]; self.push(self); return self.flat(Infinity); });
log(() => Array.from({ length: 3000 }, (_, i) => [i, [i + 1, i + 2, i + 3]]).flat(2).reduce((a, b) => a + b)); log(() => [Array.from({ length: 40 }, (_, i) => i), [1, 2, 3], [4]].flat().join());
log(() => { class List extends Array { } const f = List.from([[1], [2, 3]]).flat(); return [f instanceof List, f.length]; }); log(() => { Array.prototype[1] = 9; try { return [[1, , 2], [4]].flat(); } finally { delete Array.prototype[1]; } });
log(() => [1, 2, 3].flatMap(x => [x, [x]])); log(() => [1, 2, 3].flatMap(x => x % 2 ? [] : x)); log(() => [1, 2].flatMap(x => [x, , x])); log(() => [1, 2].flatMap(x => ({ x }))); log(() => [1, 2].flatMap(x => new Proxy([x, x], {})));
log(() => [1, 2].flatMap(() => 'ab')); log(() => [1, 2].flatMap(x => Array.from({ length: 20 }, (_, i) => i * x))); log(() => { const a = [1, 2, 3]; return a.flatMap((x, i) => { if (i === 0) a.push(4); if (i === 1) a.length = 2; return [x]; }); });
out.join('\\n')
"

fn value_of(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

pub fn flat_test() {
  assert value_of(program)
    == "'"
    <> "[1,2,[3,[4,[5,[]]]],[],6,7,8,[9]]\\n"
    <> "[1,[2,[3,[4,[5,[]]]]],[],[[]],[6,7],[8,[9]]]\\n"
    <> "[1,2,[3,[4,[5,[]]]],[],6,7,8,[9]]\\n"
    <> "[1,2,3,[4,[5,[]]],6,7,8,9]\\n"
    <> "[1,2,3,4,[5,[]],6,7,8,9]\\n"
    <> "[1,2,3,4,5,6,7,8,9]\\n"
    <> "[1,[2,[3,[4,[5,[]]]]],[],[[]],[6,7],[8,[9]]]\\n"
    <> "[1,2,3,[4,[5,[]]],6,7,8,9]\\n"
    <> "[1,2,[3,[4,[5,[]]]],[],6,7,8,[9]]\\n"
    <> "[1,2,3]\\n"
    <> "4\\n"
    <> "[1,2,3]\\n"
    <> "[{`0`:1,`length`:1},{}]\\n"
    <> "[3,22]\\n"
    <> "`RangeError`\\n"
    <> "18012000\\n"
    <> "`0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31,32,33,34,35,36,37,38,39,1,2,3,4`\\n"
    <> "[true,3]\\n"
    <> "[1,9,2,4]\\n"
    <> "[1,[1],2,[2],3,[3]]\\n"
    <> "[2]\\n"
    <> "[1,1,2,2]\\n"
    <> "[{`x`:1},{`x`:2}]\\n"
    <> "[1,1,2,2]\\n"
    <> "[`ab`,`ab`]\\n"
    <> "[0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,0,2,4,6,8,10,12,14,16,18,20,22,24,26,28,30,32,34,36,38]\\n"
    <> "[1,2]"
    <> "'"
}

/// arrays, callbacks and prototypes that change on the way
pub fn flat_map_when_things_change_test() {
  assert value_of(
      "
const out = [], show = x => JSON.stringify(x, (k, v) => v === undefined ? 'U' : v).replaceAll('\"', '`');
const log = f => { let v; try { v = f(); } catch (e) { v = e instanceof Error ? e.constructor.name : e; } out.push(show(v)); };
const pairs = (x, i) => i % 3 ? [x, i] : x, long = Array.from({ length: 200 }, (_, i) => i);
log(() => long.flatMap(pairs).length + ':' + long.flatMap(pairs).slice(60, 70)); log(() => long.flatMap((x, i, all) => all.length === 200 && x === i ? [] : 1)); log(() => [1, , 3].flatMap((x, i) => [i]));
log(() => { const a = [1, 2, 3]; return a.flatMap(x => { if (x === 1) a[1] = 'new'; if (x === 'new') delete a[2]; return [x]; }); });
log(() => { const a = [1, 2, 3, 4]; return a.flatMap(x => { a.length = 2; return [x, a.length]; }); });
log(() => { const a = [1, 2, 3]; a.name = 'n'; return a.flatMap(x => [x, [x]]); });
log(() => { try { return [1, , 3].flatMap(x => { Array.prototype[1] = 'up'; return x; }); } finally { delete Array.prototype[1]; } });
log(() => [1, 2].flatMap(function (x) { return [this.by * x]; }, { by: 5 })); log(() => [3, 4].flatMap(x => { if (x === 4) throw 'at ' + x; return x; }));
log(() => { class List extends Array { } const l = List.from([1, 2]).flatMap(x => [x, x]); return [l instanceof List, l.length]; });
log(() => [1, 2].flatMap(x => { const r = [x, , x]; r.extra = 1; return r; })); log(() => [1, 2].flatMap(x => long.slice(0, 70)).length); log(() => [1, 2].flatMap(x => Object.freeze([x])));
log(() => { const r = [7]; return [1, 2, 3].flatMap(x => { r.push(x); return r; }); });
log(() => long.map(x => [x]).flat().length); log(() => long.map(x => [x, , x]).flat().length); log(() => [[1], [[2]], [[[3]]]].flat(2));
log(() => { const p = [1, 2, 3].flatMap(async x => x); return p.length; }); log(() => [1].flatMap(5));
out.join('\\n')
",
    )
    == "'"
    <> "`333:36,37,37,38,38,39,40,40,41,41`\\n"
    <> "[]\\n"
    <> "[0,2]\\n"
    <> "[1,`new`]\\n"
    <> "[1,2,2,2]\\n"
    <> "[1,[1],2,[2],3,[3]]\\n"
    <> "[1,`up`,3]\\n"
    <> "[5,10]\\n"
    <> "`at 4`\\n"
    <> "[true,4]\\n"
    <> "[1,1,2,2]\\n"
    <> "140\\n"
    <> "[1,2]\\n"
    <> "[7,1,7,1,2,7,1,2,3]\\n"
    <> "200\\n"
    <> "400\\n"
    <> "[1,2,[3]]\\n"
    <> "3\\n"
    <> "`TypeError`"
    <> "'"
}
