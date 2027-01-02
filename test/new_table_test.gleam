//// new Map and new Set from nothing, from lists and from what else can be iterated,
//// before and after a program changes what they look up. The answers are Node's.

import arc/engine.{Returned}

const tables =
  "
var out = [];
function t(f) { try { var r = f(); return JSON.stringify(r instanceof Map ? ['M', ...r] : r instanceof Set ? ['S', ...r] : r) } catch (e) { return 'threw ' + e.name } }
function log(...a) { out.push(a.join(' ').replace(/\"/g, '`')) }
var froms = {
  none: () => undefined, nul: () => null, empty: () => [], nums: () => [1, 2, 2, -0, 0, NaN, NaN], strs: () => ['a', 'b', 'a', 'a' + 'b'.slice(1)],
  pairs: () => [[1, 2], [3, 4], [1, 5]], half: () => [[1], []], bad: () => [1, [2, 3]], str: () => 'abca', map: () => new Map([['x', 1]]), set: () => new Set([[7, 8]]),
  gen: () => (function* () { yield [1, 2]; yield [3, 4] })(), holes: () => [, [1, 2]], number: () => 5, obj: () => ({}), many: () => Array.from({ length: 70 }, (_, i) => [i % 50, i]),
};
function all(tag) { for (var k in froms) log(tag, k, t(() => new Map(froms[k]())).slice(0, 90), t(() => new Set(froms[k]())).slice(0, 90)); }
all('at first'); all('again');
log(t(() => new Map().size), t(() => { var m = new Map(); m.x = 1; m.set(1, 2); return [m.x, m.size, Object.getPrototypeOf(m) === Map.prototype] }), t(() => { var s = new Set; s.add(1); s.delete(1); return s.size }));
log([...new Set([-0])].map(x => 1 / x), [...new Set([1.5, -0, 2])].map(x => 1 / x), [...new Map([[-0, -0]])].map(([a, b]) => [1 / a, 1 / b]));
log(t(() => Map()), t(() => new Map(1)), t(() => Reflect.construct(Map, [[[1, 2]]], Set) instanceof Set));
class M extends Map { get kind() { return 'mine' } } log(t(() => new M([[1, 2]]).kind), t(() => new M().size));
var set = Map.prototype.set, add = Set.prototype.add;
Map.prototype.set = function (k, v) { return set.call(this, k, v * 10) }; Set.prototype.add = function (v) { return add.call(this, 'v' + v) };
all('changed'); delete Map.prototype.set; delete Set.prototype.add; all('without');
Map.prototype.set = set; Set.prototype.add = add; all('back');
var it = Array.prototype[Symbol.iterator]; Array.prototype[Symbol.iterator] = function* () { yield [9, 9] }; all('other iterator'); Array.prototype[Symbol.iterator] = it; all('back');
out.join('\\n')
"

pub fn tables_test() {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), tables)
  assert engine.inspect(eng, value)
    == "'"
    <> "at first none [`M`] [`S`]\\n"
    <> "at first nul [`M`] [`S`]\\n"
    <> "at first empty [`M`] [`S`]\\n"
    <> "at first nums threw TypeError [`S`,1,2,0,null]\\n"
    <> "at first strs threw TypeError [`S`,`a`,`b`]\\n"
    <> "at first pairs [`M`,[1,5],[3,4]] [`S`,[1,2],[3,4],[1,5]]\\n"
    <> "at first half [`M`,[1,null],[null,null]] [`S`,[1],[]]\\n"
    <> "at first bad threw TypeError [`S`,1,[2,3]]\\n"
    <> "at first str threw TypeError [`S`,`a`,`b`,`c`]\\n"
    <> "at first map [`M`,[`x`,1]] [`S`,[`x`,1]]\\n"
    <> "at first set [`M`,[7,8]] [`S`,[7,8]]\\n"
    <> "at first gen [`M`,[1,2],[3,4]] [`S`,[1,2],[3,4]]\\n"
    <> "at first holes threw TypeError [`S`,null,[1,2]]\\n"
    <> "at first number threw TypeError threw TypeError\\n"
    <> "at first obj threw TypeError threw TypeError\\n"
    <> "at first many [`M`,[0,50],[1,51],[2,52],[3,53],[4,54],[5,55],[6,56],[7,57],[8,58],[9,59],[10,60],[11,61] [`S`,[0,0],[1,1],[2,2],[3,3],[4,4],[5,5],[6,6],[7,7],[8,8],[9,9],[10,10],[11,11],[12,12],[\\n"
    <> "again none [`M`] [`S`]\\n"
    <> "again nul [`M`] [`S`]\\n"
    <> "again empty [`M`] [`S`]\\n"
    <> "again nums threw TypeError [`S`,1,2,0,null]\\n"
    <> "again strs threw TypeError [`S`,`a`,`b`]\\n"
    <> "again pairs [`M`,[1,5],[3,4]] [`S`,[1,2],[3,4],[1,5]]\\n"
    <> "again half [`M`,[1,null],[null,null]] [`S`,[1],[]]\\n"
    <> "again bad threw TypeError [`S`,1,[2,3]]\\n"
    <> "again str threw TypeError [`S`,`a`,`b`,`c`]\\n"
    <> "again map [`M`,[`x`,1]] [`S`,[`x`,1]]\\n"
    <> "again set [`M`,[7,8]] [`S`,[7,8]]\\n"
    <> "again gen [`M`,[1,2],[3,4]] [`S`,[1,2],[3,4]]\\n"
    <> "again holes threw TypeError [`S`,null,[1,2]]\\n"
    <> "again number threw TypeError threw TypeError\\n"
    <> "again obj threw TypeError threw TypeError\\n"
    <> "again many [`M`,[0,50],[1,51],[2,52],[3,53],[4,54],[5,55],[6,56],[7,57],[8,58],[9,59],[10,60],[11,61] [`S`,[0,0],[1,1],[2,2],[3,3],[4,4],[5,5],[6,6],[7,7],[8,8],[9,9],[10,10],[11,11],[12,12],[\\n"
    <> "0 [1,1,true] 0\\n"
    <> "Infinity 0.6666666666666666,Infinity,0.5 Infinity,-Infinity\\n"
    <> "threw TypeError threw TypeError threw TypeError\\n"
    <> "`mine` 0\\n"
    <> "changed none [`M`] [`S`]\\n"
    <> "changed nul [`M`] [`S`]\\n"
    <> "changed empty [`M`] [`S`]\\n"
    <> "changed nums threw TypeError [`S`,`v1`,`v2`,`v0`,`vNaN`]\\n"
    <> "changed strs threw TypeError [`S`,`va`,`vb`]\\n"
    <> "changed pairs [`M`,[1,50],[3,40]] [`S`,`v1,2`,`v3,4`,`v1,5`]\\n"
    <> "changed half [`M`,[1,null],[null,null]] [`S`,`v1`,`v`]\\n"
    <> "changed bad threw TypeError [`S`,`v1`,`v2,3`]\\n"
    <> "changed str threw TypeError [`S`,`va`,`vb`,`vc`]\\n"
    <> "changed map [`M`,[`x`,100]] [`S`,`vx,10`]\\n"
    <> "changed set threw TypeError [`S`,`vv7,8`]\\n"
    <> "changed gen [`M`,[1,20],[3,40]] [`S`,`v1,2`,`v3,4`]\\n"
    <> "changed holes threw TypeError [`S`,`vundefined`,`v1,2`]\\n"
    <> "changed number threw TypeError threw TypeError\\n"
    <> "changed obj threw TypeError threw TypeError\\n"
    <> "changed many [`M`,[0,500],[1,510],[2,520],[3,530],[4,540],[5,550],[6,560],[7,570],[8,580],[9,590],[10,6 [`S`,`v0,0`,`v1,1`,`v2,2`,`v3,3`,`v4,4`,`v5,5`,`v6,6`,`v7,7`,`v8,8`,`v9,9`,`v10,10`,`v11,1\\n"
    <> "without none [`M`] [`S`]\\n"
    <> "without nul [`M`] [`S`]\\n"
    <> "without empty threw TypeError threw TypeError\\n"
    <> "without nums threw TypeError threw TypeError\\n"
    <> "without strs threw TypeError threw TypeError\\n"
    <> "without pairs threw TypeError threw TypeError\\n"
    <> "without half threw TypeError threw TypeError\\n"
    <> "without bad threw TypeError threw TypeError\\n"
    <> "without str threw TypeError threw TypeError\\n"
    <> "without map threw TypeError threw TypeError\\n"
    <> "without set threw TypeError threw TypeError\\n"
    <> "without gen threw TypeError threw TypeError\\n"
    <> "without holes threw TypeError threw TypeError\\n"
    <> "without number threw TypeError threw TypeError\\n"
    <> "without obj threw TypeError threw TypeError\\n"
    <> "without many threw TypeError threw TypeError\\n"
    <> "back none [`M`] [`S`]\\n"
    <> "back nul [`M`] [`S`]\\n"
    <> "back empty [`M`] [`S`]\\n"
    <> "back nums threw TypeError [`S`,1,2,0,null]\\n"
    <> "back strs threw TypeError [`S`,`a`,`b`]\\n"
    <> "back pairs [`M`,[1,5],[3,4]] [`S`,[1,2],[3,4],[1,5]]\\n"
    <> "back half [`M`,[1,null],[null,null]] [`S`,[1],[]]\\n"
    <> "back bad threw TypeError [`S`,1,[2,3]]\\n"
    <> "back str threw TypeError [`S`,`a`,`b`,`c`]\\n"
    <> "back map [`M`,[`x`,1]] [`S`,[`x`,1]]\\n"
    <> "back set [`M`,[7,8]] [`S`,[7,8]]\\n"
    <> "back gen [`M`,[1,2],[3,4]] [`S`,[1,2],[3,4]]\\n"
    <> "back holes threw TypeError [`S`,null,[1,2]]\\n"
    <> "back number threw TypeError threw TypeError\\n"
    <> "back obj threw TypeError threw TypeError\\n"
    <> "back many [`M`,[0,50],[1,51],[2,52],[3,53],[4,54],[5,55],[6,56],[7,57],[8,58],[9,59],[10,60],[11,61] [`S`,[0,0],[1,1],[2,2],[3,3],[4,4],[5,5],[6,6],[7,7],[8,8],[9,9],[10,10],[11,11],[12,12],[\\n"
    <> "other iterator none [`M`] [`S`]\\n"
    <> "other iterator nul [`M`] [`S`]\\n"
    <> "other iterator empty [`M`,[9,9]] [`S`,[9,9]]\\n"
    <> "other iterator nums [`M`,[9,9]] [`S`,[9,9]]\\n"
    <> "other iterator strs [`M`,[9,9]] [`S`,[9,9]]\\n"
    <> "other iterator pairs [`M`,[9,9]] [`S`,[9,9]]\\n"
    <> "other iterator half [`M`,[9,9]] [`S`,[9,9]]\\n"
    <> "other iterator bad [`M`,[9,9]] [`S`,[9,9]]\\n"
    <> "other iterator str threw TypeError [`S`,`a`,`b`,`c`]\\n"
    <> "other iterator map [`M`,[9,9]] [`S`,[9,9]]\\n"
    <> "other iterator set [`M`,[9,9]] [`S`,[9,9]]\\n"
    <> "other iterator gen [`M`,[1,2],[3,4]] [`S`,[1,2],[3,4]]\\n"
    <> "other iterator holes [`M`,[9,9]] [`S`,[9,9]]\\n"
    <> "other iterator number threw TypeError threw TypeError\\n"
    <> "other iterator obj threw TypeError threw TypeError\\n"
    <> "other iterator many [`M`,[9,9]] [`S`,[9,9]]\\n"
    <> "back none [`M`] [`S`]\\n"
    <> "back nul [`M`] [`S`]\\n"
    <> "back empty [`M`] [`S`]\\n"
    <> "back nums threw TypeError [`S`,1,2,0,null]\\n"
    <> "back strs threw TypeError [`S`,`a`,`b`]\\n"
    <> "back pairs [`M`,[1,5],[3,4]] [`S`,[1,2],[3,4],[1,5]]\\n"
    <> "back half [`M`,[1,null],[null,null]] [`S`,[1],[]]\\n"
    <> "back bad threw TypeError [`S`,1,[2,3]]\\n"
    <> "back str threw TypeError [`S`,`a`,`b`,`c`]\\n"
    <> "back map [`M`,[`x`,1]] [`S`,[`x`,1]]\\n"
    <> "back set [`M`,[7,8]] [`S`,[7,8]]\\n"
    <> "back gen [`M`,[1,2],[3,4]] [`S`,[1,2],[3,4]]\\n"
    <> "back holes threw TypeError [`S`,null,[1,2]]\\n"
    <> "back number threw TypeError threw TypeError\\n"
    <> "back obj threw TypeError threw TypeError\\n"
    <> "back many [`M`,[0,50],[1,51],[2,52],[3,53],[4,54],[5,55],[6,56],[7,57],[8,58],[9,59],[10,60],[11,61] [`S`,[0,0],[1,1],[2,2],[3,3],[4,4],[5,5],[6,6],[7,7],[8,8],[9,9],[10,10],[11,11],[12,12],["
    <> "'"
}
