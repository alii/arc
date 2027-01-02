//// Classes that extend Array, Map and Set, where what the class changes has to show.

import arc/engine.{Returned}

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

pub fn what_the_methods_of_a_list_make_test() {
  assert result(
      "
  class List extends Array { tag = 't' }
  const a = List.from([3, 1, 2]), b = List.from([1, , 2]);
  [a.map(x => x * 2), a.filter(x => x > 1), a.slice(1), a.concat([4, , 5], a, 6), a.flat(), a.flatMap(x => [x, x]), a.splice(1, 2), a].map(l => l instanceof List && l.tag + l.length + l.join()).join(' ')
  + b.length + (1 in b) + (2 in b.concat([1, , 2])) + Object.keys(a.map(x => x))",
    )
    == "'t36,2,4 t23,2 t21,2 t103,1,2,4,,5,3,1,2,6 t33,1,2 t63,3,1,1,2,2 t21,2 t133truetrue0,tag'"
}

pub fn a_species_that_is_no_usual_list_test() {
  assert result(
      "
  const into = made => { class L extends Array { static get [Symbol.species]() { return function () { return made() } } } return L.of(1, 2, 3) };
  const tried = (made, f) => { let target; try { const r = f(into(() => target = made())); return JSON.stringify([r, r.length, Object.keys(r)]) } catch (e) { return e.name + JSON.stringify(target) } };
  const fixed = k => { const a = [8, 8]; Object.defineProperty(a, k, { writable: false }); return a };
  [() => [7, 7, 7, 7, 7], () => ({ length: 9 }), () => Object.preventExtensions([]), () => fixed('length'), () => fixed(1), () => Object.defineProperty([], 1, { get() { return 'g' }, configurable: true }), () => Object.freeze([1]), () => new Array(6)]
    .map(made => [a => a.map(x => x), a => a.slice(1), a => a.concat([4], 5), a => a.filter(x => x > 2)].map(f => tried(made, f)).join(' ')).join(' ; ')",
    )
    == "'[[1,2,3,7,7],5,[\"0\",\"1\",\"2\",\"3\",\"4\"]] [[2,3],2,[\"0\",\"1\"]] [[1,2,3,4,5],5,[\"0\",\"1\",\"2\",\"3\",\"4\"]] [[3,7,7,7,7],5,[\"0\",\"1\",\"2\",\"3\",\"4\"]] ; [{\"0\":1,\"1\":2,\"2\":3,\"length\":9},9,[\"0\",\"1\",\"2\",\"length\"]] [{\"0\":2,\"1\":3,\"length\":2},2,[\"0\",\"1\",\"length\"]] [{\"0\":1,\"1\":2,\"2\":3,\"3\":4,\"4\":5,\"length\":5},5,[\"0\",\"1\",\"2\",\"3\",\"4\",\"length\"]] [{\"0\":3,\"length\":9},9,[\"0\",\"length\"]] ; TypeError[] TypeError[] TypeError[] TypeError[] ; TypeError[1,2] TypeError[2,3] TypeError[1,2] [[3,8],2,[\"0\",\"1\"]] ; [[1,2,3],3,[\"0\",\"1\",\"2\"]] [[2,3],2,[\"0\",\"1\"]] [[1,2,3,4,5],5,[\"0\",\"1\",\"2\",\"3\",\"4\"]] [[3,8],2,[\"0\",\"1\"]] ; [[1,2,3],3,[\"0\",\"1\",\"2\"]] [[2,3],2,[\"0\",\"1\"]] [[1,2,3,4,5],5,[\"0\",\"1\",\"2\",\"3\",\"4\"]] [[3,\"g\"],2,[\"0\"]] ; TypeError[1] TypeError[1] TypeError[1] TypeError[1] ; [[1,2,3,null,null,null],6,[\"0\",\"1\",\"2\"]] [[2,3],2,[\"0\",\"1\"]] [[1,2,3,4,5],5,[\"0\",\"1\",\"2\",\"3\",\"4\"]] [[3,null,null,null,null,null],6,[\"0\"]]'"
}

pub fn a_setter_further_up_is_not_called_test() {
  assert result(
      "
  const seen = []; class L extends Array { set 0(v) { seen.push(v) } }
  const a = new L(); a.length = 2; a[1] = 1; const b = a.map(x => x + 1);
  a[0] = 'set'; [b.length, b[1], 0 in b, seen].join() + L.from([1, 2]).slice(0)",
    )
    == "'2,2,true,set1,2'"
}

pub fn going_through_a_list_test() {
  assert result(
      "
  class Plain extends Array {} class Own extends Array { *[Symbol.iterator]() { yield 'own' } } class Deep extends Plain {}
  const all = l => { const r = [...l], [x, ...rest] = l; for (const v of l) r.push(v); return [r, x, rest, [...new Set(l)], Array.from(l), Math.max(...l)].join('/') };
  const before = [Plain, Own, Deep].map(L => all(L.from([1, 2]))).join(' ');
  Deep.prototype[Symbol.iterator] = function* () { yield 'late' };
  const after = all(Deep.from([1, 2]));
  Plain.prototype[Symbol.iterator] = function* () { yield 'later' }; delete Deep.prototype[Symbol.iterator];
  before + ' | ' + after + ' | ' + all(Deep.from([1, 2])) + all(Plain.from([1, 2]))",
    )
    == "'1,2,1,2/1/2/1,2/1,2/2 own,own/own//own/own/NaN 1,2,1,2/1/2/1,2/1,2/2 | late,late/late//late/late/NaN | later,later/later//later/later/NaNlater,later/later//later/later/NaN'"
}

pub fn making_maps_and_sets_test() {
  assert result(
      "
  const log = []; class M extends Map {} class N extends Map { set(k, v) { log.push(k); return super.set(k, v) } } class O extends N {} class S extends Set {} class T extends Set { add(v) { log.push(v); return super.add(v) } }
  const e = [[1, 2], [3, 4], [1, 5]];
  const show = c => c.constructor.name + c.size + [...c].join();
  const r = [new M(e), new M(new M(e)), new M(), new M(null), new N(e), new O(new M(e)), new S('abca'), new S([1, 1]), new S(new S([2])), new T([1, 1]), new S()].map(show);
  M.prototype.set = function (k, v) { log.push('late'); return Map.prototype.set.call(this, k, v) }; S.prototype.add = undefined;
  r.push(show(new M(e))); try { new S([1]) } catch (x) { r.push(x.name) } r.push(show(new S()));
  r.join(' ') + log",
    )
    == "'M21,5,3,4 M21,5,3,4 M0 M0 N21,5,3,4 O21,5,3,4 S3a,b,c S11 S12 T11 S0 M21,5,3,4 TypeError S01,3,1,1,3,1,1,late,late,late'"
}

pub fn going_through_maps_and_sets_test() {
  assert result(
      "
  class M extends Map {} class S extends Set {} class V extends Map { entries() { return [['own', 1]][Symbol.iterator]() } } class I extends Set { *[Symbol.iterator]() { yield 'own' } }
  const e = [[1, 2], [3, 4]], all = c => { const r = [...c]; for (const x of c) r.push(x); return [r, [...c.keys()], [...c.values()], [...c.entries()], Array.from(c)].join('/') };
  [new M(e), new S([5, 6]), new V(e), new I([5])].map(all).join(' ') + [...new Map(new V(e))] + [...new Set(new I([5]))]",
    )
    == "'1,2,3,4,1,2,3,4/1,3/2,4/1,2,3,4/1,2,3,4 5,6,5,6/5,6/5,6/5,5,6,6/5,6 1,2,3,4,1,2,3,4/1,3/2,4/own,1/1,2,3,4 own,own/5/5/5,5/own1,2,3,4own'"
}
