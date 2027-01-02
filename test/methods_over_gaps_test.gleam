//// Array methods where elements are missing, and objects made of an array.

import arc/engine.{Returned}

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

pub fn gaps_are_skipped_or_seen_as_undefined_test() {
  assert result(
      "
  const far = []; far[500] = 'z'; far[2] = 'b'; far[300] = 'm';
  const late = [0, , 2, , , 5, ,]; late.shift();
  [[1, , 3, , , 6, ,], far, late, new Array(3), { length: 9, 4: 'e', 1: 'a' }].map(a => {
    const call = (name, answer, ...rest) => { const at = []; const r = Array.prototype[name].call(a, (...x) => { const i = x[x.length - 2]; at.push(i); return answer(...x) }, ...rest); return name + ':' + (at.length > 9 ? at.length + '/' + at.at(-1) : at) + '=' + (Array.isArray(r) ? r.length + '/' + Object.keys(r) : r) };
    return [call('forEach', x => x), call('map', x => x + 'm'), call('filter', x => true), call('some', x => false), call('every', x => true), call('reduce', (s, x) => s + x, ''), call('reduceRight', (s, x) => s + x, ''), call('flatMap', x => [x, , x]), call('find', x => x === 'none'), call('findLast', x => x === undefined), call('findIndex', x => x === undefined), call('findLastIndex', x => x !== undefined)].join(' ')
  }).join('; ')",
    )
    == "'forEach:0,2,5=undefined map:0,2,5=7/0,2,5 filter:0,2,5=3/0,1,2 some:0,2,5=false every:0,2,5=true reduce:0,2,5=136 reduceRight:5,2,0=631 flatMap:0,2,5=6/0,1,2,3,4,5 find:0,1,2,3,4,5,6=undefined findLast:6=undefined findIndex:0,1=1 findLastIndex:6,5=5; forEach:2,300,500=undefined map:2,300,500=501/2,300,500 filter:2,300,500=3/0,1,2 some:2,300,500=false every:2,300,500=true reduce:2,300,500=bmz reduceRight:500,300,2=zmb flatMap:2,300,500=6/0,1,2,3,4,5 find:501/500=undefined findLast:500,499=undefined findIndex:0=0 findLastIndex:500=500; forEach:1,4=undefined map:1,4=6/1,4 filter:1,4=2/0,1 some:1,4=false every:1,4=true reduce:1,4=25 reduceRight:4,1=52 flatMap:1,4=4/0,1,2,3 find:0,1,2,3,4,5=undefined findLast:5=undefined findIndex:0=0 findLastIndex:5,4=4; forEach:=undefined map:=3/ filter:=0/ some:=false every:=true reduce:= reduceRight:= flatMap:=0/ find:0,1,2=undefined findLast:2=undefined findIndex:0=0 findLastIndex:2,1,0=-1; forEach:1,4=undefined map:1,4=9/1,4 filter:1,4=2/0,1 some:1,4=false every:1,4=true reduce:1,4=ae reduceRight:4,1=ea flatMap:1,4=4/0,1,2,3 find:0,1,2,3,4,5,6,7,8=undefined findLast:8=undefined findIndex:0=0 findLastIndex:8,7,6,5,4=4'"
}

pub fn what_a_callback_changes_shows_test() {
  assert result(
      "
  let seen = '';
  const go = (name, a, change, at = 0) => { let s = '', n = 0; a[name]((x, i) => { s += i + '' + x + ','; if (n++ === at) change(a) }); seen += name + s + '; ' };
  go('forEach', [1, , , 4], a => { a[2] = 'new' }); go('forEach', [1, , , 4], a => { a.length = 2 }); go('map', [1, , , 4], a => { Array.prototype[1] = 'up' }); delete Array.prototype[1];
  go('filter', [1, , , 4], () => Object.defineProperty(Object.prototype, 2, { get() { return 'got' }, configurable: true })); delete Object.prototype[2];
  go('find', [1, , , 4], a => { a[1] = 'new' }); go('findLast', [1, , , 4], a => { a[1] = 'new'; Array.prototype[2] = 'up' }); delete Array.prototype[2];
  go('forEach', [1, , , 4], a => Object.setPrototypeOf(a, { __proto__: Array.prototype, 2: 'parent' })); go('forEach', [1, , , 4], a => { a[2] = 1; delete a[3] });
  seen",
    )
    == "'forEach01,2new,34,; forEach01,; map01,1up,34,; filter01,2got,34,; find01,1new,2undefined,34,; findLast34,2up,1new,01,; forEach01,2parent,34,; forEach01,21,; '"
}

pub fn a_gap_of_billions_test() {
  assert result(
      "
  const a = [1, , 3]; a.length = 4294967295; let n = 0;
  a.forEach(() => n++); const some = a.some(x => x === 3); a[4294967290] = 9;
  [n, some, a.reduce((s, x) => s + x), a.reduceRight((s, x) => s + '-' + x), a.indexOf(9), a.indexOf(4), a.lastIndexOf(3), a.lastIndexOf(4)].join(' ')",
    )
    == "'2 true 13 9-3-1 4294967290 -1 2 -1'"
}

pub fn an_array_put_into_an_object_test() {
  assert result(
      "
  const named = [1, 2]; named.name = 'n'; const closed = Object.freeze([1, 2]);
  const hidden = Object.defineProperty([1, 2, 3], 1, { enumerable: false }), got = Object.defineProperty([1, 2], 1, { get: () => 'got', enumerable: true });
  const big = Array.from({ length: 70 }, (_, i) => i), m = /(a)(b)?/.exec('ab');
  const all = [[1, 2, 3], [1, , 3], [, ,], named, closed, hidden, got, big, m].flatMap(a => [{ ...a }, { x: 1, ...a }, Object.assign({}, a), Object.assign([], a), Object.assign([7, 8, 9], a)].map(o => { o[1] = 'mine'; o[5] = 'far'; delete o[0]; return Object.keys(o).length + Object.keys(o).slice(0, 5).join('') + o[2] + (Array.isArray(o) ? o.length : '') }).concat(a.length + (Object.keys(a).join('').slice(0, 9)) + a[1]));
  all.join(' ')",
    )
    == "'31253 4125x3 31253 312536 312536 30122 31253 4125x3 31253 312536 312536 302undefined 215undefined 315xundefined 215undefined 215undefined6 312596 2undefined 315nameundefined 415xnameundefined 315nameundefined 315nameundefined6 4125name96 201name2 215undefined 315xundefined 215undefined 215undefined6 312596 2012 31253 4125x3 31253 312536 312536 3022 215undefined 315xundefined 215undefined 215undefined6 312596 201got 69123452 70123452 69123452 6912345270 6912345270 700123456781 6125indexinputb 7125xindexb 6125indexinputb 6125indexinputb6 6125indexinputb6 3012indexia'"
}

pub fn an_array_assigned_where_writes_are_seen_test() {
  assert result(
      "
  let seen = ''; const up = Object.create({ set 1(v) { seen += v } }); Object.assign(up, [1, 2, 3]);
  Object.defineProperty(Object.prototype, 1, { set(v) { seen += 'o' + v }, get() {}, configurable: true });
  const a = Object.assign({}, [4, 5, 6]), b = Object.assign([], [7, 8, 9]), c = { ...[1, 2] }; delete Object.prototype[1];
  const shut = []; Object.defineProperty(shut, 'length', { writable: false }); let error; try { Object.assign(shut, [1]) } catch (e) { error = e.name }
  [seen, Object.keys(up), Object.keys(a), Object.keys(b) + b.length, Object.keys(c), error].join(' ')",
    )
    == "'2o5o8 0,2 0,2 0,23 0,1 TypeError'"
}

pub fn numbers_too_large_for_an_index_test() {
  assert result(
      "
  const near = { length: 4294967297, 4294967295: 'n', 4294967294: 'i', __proto__: { 4294967296: 'up' } };
  const back = []; try { Array.prototype.reduceRight.call(near, (s, x, i) => { back.push(s + x + i); if (back.length === 2) throw 0; return s }) } catch (e) { }
  [back, Array.prototype.lastIndexOf.call(near, 'n'), Array.prototype.lastIndexOf.call(near, 'up'), Array.prototype.indexOf.call(near, 'i', 4294967290), Array.prototype.indexOf.call(near, 'up', 4294967290)].join(' ')",
    )
    == "'upn4294967295,upi4294967294 4294967295 4294967296 4294967294 4294967296'"
}
