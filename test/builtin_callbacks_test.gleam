//// Builtins other than the array methods that call back once per value.

import arc/engine.{Returned}

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const counted =
  "
  const log = [];
  // counts to n, and says when it is closed
  const upTo = n => ({
    i: 0,
    [Symbol.iterator]() { return this; },
    next() { return { value: this.i, done: this.i++ >= n }; },
    return() { log.push('closed'); return {}; },
  });
  const caught = f => { try { f(); } catch (e) { log.push(e.name ?? e); } };
  const thrower = at => x => { if (x === at) throw 'thrown at ' + at; return x; };
"

pub fn a_map_or_set_changed_while_it_is_walked_test() {
  assert result(
      "const seen = [], m = new Map([['a', 1], ['b', 2], ['c', 3]]);
  m.forEach((v, k, all) => {
    seen.push(k + v + (all === m));
    if (k === 'a') { m.delete('b'); m.set('d', 4); m.set('c', 5); }
    if (k === 'd') m.clear(), m.set('e', 6);
  });
  const s = new Set([1, 2, 3]);
  s.forEach(v => { seen.push(v); if (v < 3) { s.delete(v); s.add(v + 10); } });
  seen.join()",
    )
    == "'a1true,c5true,d4true,e6true,1,2,3,11,12'"
}

pub fn what_a_callback_is_given_test() {
  assert result(
      "const seen = [];
  function plain() { seen.push(typeof this + arguments.length); return 1; }
  function strict() { 'use strict'; seen.push(typeof this + arguments.length); return 1; }
  for (const f of [plain, strict, strict.bind('x', 0)]) {
    new Map([[1, 2]]).forEach(f); new Set([1]).forEach(f, 5);
    Array.from([1], f); Array.from({ length: 1 }, f, 5); Map.groupBy([1], f);
    [1].flatMap(f, 5); [1].values().map(f).toArray(); new Int8Array(1).map(f, 5);
    new Int8Array(2).reduce(f); Int8Array.from([1], f);
  }
  seen.join()",
    )
    == "'object3,object3,object2,object2,object2,object3,object2,object3,object4,object2,undefined3,number3,undefined2,number2,undefined2,number3,undefined2,number3,undefined4,undefined2,string4,string4,string3,string3,string3,string4,string3,string4,string5,string3'"
}

pub fn a_callback_that_throws_closes_the_iterator_test() {
  assert result(counted <> "caught(() => Array.from(upTo(5), thrower(2)));
  caught(() => Map.groupBy(upTo(5), thrower(1)));
  caught(() => Object.groupBy(upTo(5), () => ({ toString() { throw 'no key'; } })));
  caught(() => Iterator.from(upTo(5)).map(thrower(3)).toArray());
  caught(() => Iterator.from(upTo(5)).filter(x => x % 2).forEach(thrower(3)));
  caught(() => Iterator.from(upTo(5)).flatMap(x => [x, x]).reduce((a, x) => thrower(2)(x)));
  caught(() => Int8Array.from(upTo(2), thrower(1)));
  log.join()") == "'closed,thrown at 2,closed,thrown at 1,closed,no key,closed,thrown at 3,closed,thrown at 3,closed,thrown at 2,thrown at 1'"
}

pub fn array_from_makes_what_it_is_called_on_test() {
  assert result(
      "const log = [];
  function Box(...args) { log.push(args.length + ':' + args[0]); }
  class List extends Array {}
  const show = o => o.constructor.name + Object.entries(o).join('/') + '#' + o.length;
  const at = Array.from;
  [show(at.call(Box, [5, 6], x => x * 2)), show(at.call(Box, { length: 2, 0: 'a' })),
   show(at.call(List, new Set([1, 2]), (x, i) => x + i)), show(at.call(5, 'ab')),
   show(Array.of.call(Box, 1, 2)), show(at([1, , 3])), show(at({ length: 2 }, (x, i) => i)), log].join(' ')",
    )
    == "'Box0,10/1,12/length,2#2 Box0,a/1,/length,2#2 List0,1/1,3#2 Array0,a/1,b#2 Box0,1/1,2/length,2#2 Array0,1/1,/2,3#3 Array0,0/1,1#2 0:undefined,1:2,1:2'"
}

pub fn array_from_an_array_that_its_mapper_changes_test() {
  assert result(
      "const a = [1, 2, 3], b = [1, 2, 3, 4];
  [Array.from(a, (x, i) => { if (i < 3) a.push(x * 10); return x; }),
   Array.from(b, x => { b.length = 2; return x; }),
   Array.from({ length: 3, 0: 'x', 2: 'z' }, x => x ?? 'none')].join(' ')",
    )
    == "'1,2,3,10,20,30 1,2 x,none,z'"
}

pub fn an_array_iterator_whose_next_changes_midway_test() {
  assert result(
      "const proto = Object.getPrototypeOf([].values()), next = proto.next, log = [];
  const swap = x => { if (x === 2) proto.next = function () { log.push('own'); return next.call(this); }; return x; };
  // the walk read `next` before it began
  log.push(Array.from([1, 2, 3].values(), swap));
  log.push(Array.from([1, 2].values()).join('+'));
  proto.next = next;
  log.push(Array.from([7, 8].values()).join('+'));
  log.join()",
    )
    == "'1,2,3,own,own,own,1+2,7+8'"
}

pub fn flat_map_opens_arrays_and_nothing_else_test() {
  assert result(
      "function args() { return arguments; }
  const show = list => list.map(x => Array.isArray(x) ? '[' + x + ']' : x === undefined ? '-' : typeof x === 'object' ? 'o' : x).join(' ');
  [show([1, 2].flatMap(x => [x, [x]])), show([1].flatMap(() => [1, , 3])),
   show([1].flatMap(() => args(1, 2))), show([1].flatMap(() => new Proxy([5, 6], {}))),
   show([1].flatMap(() => new Set([1]))), show([1].flatMap(() => 'ab')),
   show([1, , 3].flatMap((x, i) => i)), show([1].flatMap(() => Object.freeze([7, 8]))),
   show([[1, [2, [3]]], args(4)].flat(Infinity))].join(' | ')",
    )
    == "'1 [1] 2 [2] | 1 3 | o | 5 6 | o | ab | 0 2 | 7 8 | 1 2 3 o'"
}

pub fn groups_keep_their_order_test() {
  assert result(
      "const k = {};
  const byKey = Map.groupBy([1, 2, 3, 4, -0, 0], x => x === 0 ? x : x % 2 ? k : 'even');
  const byName = Object.groupBy(new Set(['bb', 'a', 'cc', 'ddd']), (x, i) => x.length);
  const odd = Object.groupBy([1, 2], x => x === 1 ? Symbol.iterator : '__proto__');
  [[...byKey.keys()].map(x => x === k ? 'k' : x), [...byKey.values()].map(v => v.join('+')),
   Object.is([...byKey.keys()][2], 0), JSON.stringify(byName), Object.getPrototypeOf(byName),
   Reflect.ownKeys(odd).map(String)].join(' ')",
    )
    == "'k,even,0 1+3,2+4,0+0 true {\"1\":[\"a\"],\"2\":[\"bb\",\"cc\"],\"3\":[\"ddd\"]}  __proto__,Symbol(Symbol.iterator)'"
}

pub fn iterator_helpers_over_each_other_test() {
  assert result(
      counted
      <> "const chain = () => Iterator.from(upTo(9)).filter(x => x % 2).map((x, i) => x * 10 + i);
  log.push(chain().toArray(), [...chain().drop(1).take(2)]);
  for (const x of chain()) { log.push('of' + x); if (x > 30) break; }
  const [first] = chain();
  log.push(first, chain().some(x => x > 30), chain().every(x => x < 30), chain().find(x => x > 50));
  const h = chain();
  h.next(); h.return();
  log.push(h.next().done, [1, 2].values().flatMap(x => upTo(x)).toArray().join('+'));
  log.join()",
    )
    == "'closed,10,31,52,73,31,52,of10,of31,closed,closed,closed,closed,closed,10,true,false,52,closed,true,0+0+1'"
}

pub fn a_helper_that_steps_itself_test() {
  assert result(counted <> "const h = [1, 2].values().map(() => h.next());
  caught(() => h.next());
  const g = [1, 2, 3].values().filter(() => { caught(() => g.return()); return true; });
  log.push(g.next().value, h.next().done);
  log.join()") == "'TypeError,TypeError,1,true'"
}

pub fn typed_arrays_changed_while_they_are_walked_test() {
  assert result(
      "const seen = [], buffer = new ArrayBuffer(4, { maxByteLength: 8 }), t = new Uint8Array(buffer);
  t.set([1, 2, 3, 4]);
  t.forEach((x, i) => { seen.push(x); if (i === 0) t[2] = 9; if (i === 1) buffer.resize(3); });
  seen.push('|', t.map(x => x * 100), '|', t.filter(x => x > 1), '|', t.reduceRight((a, x) => a + '-' + x, ''));
  let count = 0;
  seen.push('|', new Float64Array(3).fill(2).reduce((a, x, i, all) => a * x + i + all.length));
  seen.push('|', Int16Array.from({ length: 3 }, (x, i) => i * 1000), '|', t.findLast(x => x < 9));
  seen.join()",
    )
    == "'1,2,9,,|,100,200,132,|,2,9,|,-9-2-1,|,21,|,0,1000,2000,|,2'"
}

pub fn callbacks_that_never_stop_calling_test() {
  let too_deep = "'RangeError'"
  assert result(
      "function f() { new Map([[1, 1]]).forEach(f); } try { f(); } catch (e) { e.name }",
    )
    == too_deep
  assert result(
      "function f() { return Array.from([1], f); } try { f(); } catch (e) { e.name }",
    )
    == too_deep
  assert result(
      "function f() { return new Int8Array(1).map(f); } try { f(); } catch (e) { e.name }",
    )
    == too_deep
  assert result(
      "function f() { [1].values().map(f).toArray(); } try { f(); } catch (e) { e.name }",
    )
    == too_deep
}
