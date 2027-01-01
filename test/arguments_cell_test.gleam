//// Arguments objects, which the heap keeps small for as long as nothing but
//// their elements changes.

import arc/engine.{Returned}
import arc/rt/arena
import arc/rt/types.{
  type Agent, type Cell, KHandle, SArguments, SObject, classify,
}
import gleam/option.{Some}

fn run(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

// the cell of the object `source` gives, as the heap keeps it
fn cell_of(source: String) -> Cell {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  let agent: Agent = engine.agent(eng)
  let assert KHandle(handle) = classify(value)
  let assert Some(cell) = arena.get_option(types.handle_id(handle), agent.cells)
  cell
}

const args =
  "function args() { return arguments }
  function strict() { 'use strict'; return arguments }
  const a = args(1, 2, 3), b = strict(1, 2, 3);"

pub fn arguments_are_small_test() {
  let assert SArguments(..) = cell_of(args <> "a")
  let assert SArguments(..) = cell_of(args <> "b")
  let assert SArguments(..) = cell_of(args <> "args()")
  let assert SArguments(..) =
    cell_of(args <> "args(...Array.from({ length: 200 }, (_, i) => i))")
  let assert SArguments(..) = cell_of(args <> "a[0] = 9; a[2]++; b[1] = 9; a")
  let assert SArguments(..) =
    cell_of(
      args
      <> "a.length; a[0]; a.callee; a.nope; [...a]; [].slice.call(a); Array.from(a);
          Math.max.apply(null, a); for (const x of a); Object.keys(a); typeof a;
          JSON.stringify(a); String(a); const [x, y] = a; 1 in a; a",
    )
}

pub fn changed_arguments_are_objects_test() {
  let assert SObject(..) = cell_of(args <> "a.length = 2; a")
  let assert SObject(..) = cell_of(args <> "a[3] = 2; a")
  let assert SObject(..) = cell_of(args <> "delete a[1]; a")
  let assert SObject(..) = cell_of(args <> "a.x = 1; a")
  let assert SObject(..) = cell_of(args <> "Object.freeze(a)")
  let assert SObject(..) = cell_of(args <> "Object.setPrototypeOf(b, null)")
}

pub fn what_arguments_have_test() {
  assert run(
      "function args() { return arguments }
       function strict() { 'use strict'; return arguments }
       const flags = (o, k) => {
         const d = Object.getOwnPropertyDescriptor(o, k);
         return [k, 'value' in d, d.writable, d.enumerable, d.configurable].map(String).join(':');
       };
       const show = a => [
         Object.getOwnPropertyNames(a).join(), Object.getOwnPropertySymbols(a).length,
         flags(a, 0), flags(a, 'length'), flags(a, 'callee'), flags(a, Symbol.iterator),
         a.length, typeof a, String(a), Array.isArray(a), a instanceof Array, a instanceof Object,
         Object.getPrototypeOf(a) === Object.prototype, Object.isExtensible(a),
         a[Symbol.iterator] === Array.prototype.values, 0 in a, 3 in a, 'length' in a, 'nope' in a,
         a[3], a[-1], a['1'], a[1.5], a.toString === Object.prototype.toString, a.hasOwnProperty(2),
         JSON.stringify(a), JSON.stringify([a]), JSON.stringify({ a }),
       ].join(' ');
       [show(args(1, 2, 3)), show(strict('x', null, undefined))].join('|')",
    )
    == "'0,1,2,length,callee 1 0:true:true:true:true length:true:true:false:true callee:true:true:false:true Symbol(Symbol.iterator):true:true:false:true 3 object [object Arguments] false false true true true true true false true false   2  true true {\"0\":1,\"1\":2,\"2\":3} [{\"0\":1,\"1\":2,\"2\":3}] {\"a\":{\"0\":1,\"1\":2,\"2\":3}}|0,1,2,length,callee 1 0:true:true:true:true length:true:true:false:true callee:false:undefined:false:false Symbol(Symbol.iterator):true:true:false:true 3 object [object Arguments] false false true true true true true false true false     true true {\"0\":\"x\",\"1\":null} [{\"0\":\"x\",\"1\":null}] {\"a\":{\"0\":\"x\",\"1\":null}}'"
  assert run(
      "function args() { return arguments }
       function strict() { 'use strict'; return arguments }
       function simple(a = 1) { return arguments }
       const kind = f => { try { return typeof f().callee } catch (e) { return e.name } };
       const thrower = f => Object.getOwnPropertyDescriptor(f(), 'callee').get;
       const own = args();
       [kind(args), kind(strict), kind(simple), own.callee === args, args(7).callee(8)[0],
        thrower(strict) === thrower(simple), typeof thrower(strict),
        (function () { const g = () => arguments.callee; return g() === arguments.callee })(),
        (function f() { const g = () => f; return arguments.callee === f && g() === f })()].join()",
    )
    == "'function,TypeError,TypeError,true,8,true,function,true,true'"
}

pub fn listing_and_copying_arguments_test() {
  assert run(
      "function args() { return arguments }
       const a = args('x', undefined, null, 4), many = args(...Array.from({ length: 70 }, (_, i) => i * 2));
       const list = o => [Object.keys(o).join(), Object.values(o).join(), Object.entries(o).join(';')].join(' ');
       const forIn = o => { const ks = []; for (const k in o) ks.push(k); return ks.join() };
       const values = Object.values(a); values[0] = 'new';
       const { 1: one, length, ...rest } = a;
       [list(a), list(args()), forIn(a), forIn(args()), a[0], JSON.stringify({ ...a }),
        JSON.stringify(Object.assign([], a)), JSON.stringify(rest), length,
        Object.keys(many).length, Object.values(many).slice(-2).join(), many.length, many[69],
        [].concat(a).length, [].concat.apply([], a).length, [].map.call(a, String).join(),
        [].indexOf.call(a, null), [].includes.call(a, 4), Reflect.ownKeys(a).length,
        new Map([args(1, 2), args(3, 4)]).get(3), new Set(a).size, Object.fromEntries([args('k', 'v')]).k,
        String.raw.apply(null, args({ raw: args('p', 'q') }, '-')),
        Promise.all.length, Array.from(a, String).join(), [...a.entries ? [] : a].length].join('|')",
    )
    == "'0,1,2,3 x,,,4 0,x;1,;2,;3,4|  |0,1,2,3||x|{\"0\":\"x\",\"2\":null,\"3\":4}|[\"x\",null,null,4]|{\"0\":\"x\",\"2\":null,\"3\":4}|4|70|136,138|70|138|1|4|x,undefined,null,4|2|true|7|4|4|v|p-q|1|x,undefined,null,4|4'"
}

pub fn first_changes_to_arguments_test() {
  assert run(
      "function args() { return arguments }
       const out = [];
       const show = a => out.push([Object.getOwnPropertyNames(a).join(), [].slice.call(a).join(), a.length].join(' '));
       const to = change => { const a = args('p', 'q', 'r'); try { out.push(String(change(a))) } catch (e) { out.push(e.name) } show(a) };
       to(a => a.length = 1);
       to(a => a.length++);
       to(a => a[5] = 's');
       to(a => a[3] = 's');
       to(a => a.extra = 1);
       to(a => a.callee = 1);
       to(a => delete a.callee);
       to(a => delete a[0]);
       to(a => delete a.length);
       to(a => delete a.nope);
       to(a => Object.defineProperty(a, 1, { value: 't', enumerable: false }) === a);
       to(a => Object.defineProperty(a, 0, { get() { return 'got' } })[0]);
       to(a => Object.freeze(a) === a && Object.isFrozen(a));
       to(a => Object.seal(a) === a && Object.isSealed(a));
       to(a => Object.preventExtensions(a) === a && !Object.isExtensible(a));
       to(a => Object.setPrototypeOf(a, Array.prototype).join('-'));
       to(a => Object.assign(a, { 1: 'u', w: 2 }).w);
       to(a => [].push.call(a, 's', 't'));
       to(a => [].pop.call(a));
       to(a => [].shift.call(a));
       to(a => [].unshift.call(a, 'o'));
       to(a => [].splice.call(a, 1, 1, 'm', 'n').join());
       to(a => [].reverse.call(a) === a);
       to(a => [].sort.call(a, (x, y) => x < y ? 1 : -1) === a);
       to(a => [].fill.call(a, 0) === a);
       to(a => { a[0] = a; return a[0] === a && (a[0] = 1) });
       to(a => { a[Symbol.iterator] = function* () { yield 4; yield 5 }; return [...a, Math.max(...a)] });
       to(a => { a[Symbol.toStringTag] = 'Tag'; return String(a) });
       to(a => { (function () { 'use strict'; a.length = 2; a[1] = 'z'; delete a[0] })(); return a[1] });
       out.join('|')",
    )
    == "'1|0,1,2,length,callee p 1|3|0,1,2,length,callee p,q,r, 4|s|0,1,2,5,length,callee p,q,r 3|s|0,1,2,3,length,callee p,q,r 3|1|0,1,2,length,callee,extra p,q,r 3|1|0,1,2,length,callee p,q,r 3|true|0,1,2,length p,q,r 3|true|1,2,length,callee ,q,r 3|true|0,1,2,callee  |true|0,1,2,length,callee p,q,r 3|true|0,1,2,length,callee p,t,r 3|got|0,1,2,length,callee got,q,r 3|true|0,1,2,length,callee p,q,r 3|true|0,1,2,length,callee p,q,r 3|true|0,1,2,length,callee p,q,r 3|p-q-r|0,1,2,length,callee p,q,r 3|2|0,1,2,length,callee,w p,u,r 3|5|0,1,2,3,4,length,callee p,q,r,s,t 5|r|0,1,length,callee p,q 2|p|0,1,length,callee q,r 2|4|0,1,2,3,length,callee o,p,q,r 4|q|0,1,2,3,length,callee p,m,n,r 4|true|0,1,2,length,callee r,q,p 3|true|0,1,2,length,callee r,q,p 3|true|0,1,2,length,callee 0,0,0 3|1|0,1,2,length,callee 1,q,r 3|4,5,5|0,1,2,length,callee p,q,r 3|[object Tag]|0,1,2,length,callee p,q,r 3|z|1,2,length,callee ,z 2'"
}

pub fn arguments_keep_the_first_values_function_test() {
  assert run(
      "function args() { return arguments }
       const out = [], real = Array.prototype[Symbol.iterator];
       const before = args(1, 2);
       Array.prototype[Symbol.iterator] = function* () { yield 'changed' };
       const during = args(3, 4);
       for (const x of before) out.push(x);
       for (const x of during) out.push(x);
       const made = Array.from(during);
       out.push(Reflect.apply(Math.max, null, during), made.length, during[Symbol.iterator] === real);
       delete Array.prototype[Symbol.iterator];
       const after = args(5, 6);
       for (const x of after) out.push(x);
       out.push(after[Symbol.iterator] === real, typeof [][Symbol.iterator]);
       Array.prototype[Symbol.iterator] = real;
       const proto = Object.getPrototypeOf([][Symbol.iterator]()), next = proto.next;
       let steps = 0;
       proto.next = function () { steps++; return next.call(this) };
       for (const x of args(7, 8)) out.push(x);
       const [p, q] = args(9, 10);
       proto.next = next;
       out.push(steps, p, q);
       out.join()",
    )
    == "'1,2,3,4,4,2,true,5,6,true,undefined,7,8,5,9,10'"
}

pub fn a_loop_over_arguments_sees_changes_test() {
  assert run(
      "function args() { return arguments }
       const over = (change, ...of) => {
         const a = args(...of), seen = [];
         for (const x of a) { seen.push(x); if (seen.length > 8) break; change(a, x) }
         return seen.join();
       };
       [over((a, x) => { a[1] = 'b' + x }, 1, 2, 3),
        over((a, x) => { if (x === 1) a.length = 2 }, 1, 2, 3),
        over((a, x) => { a[a.length++] = x }, 1, 2),
        over((a, x) => { delete a[1] }, 1, 2, 3),
        over((a, x) => { a.length = 'no' }, 1, 2, 3),
        over((a, x) => { Object.defineProperty(a, 'length', { get: () => 2.9 }) }, 1, 2, 3),
        over((a, x) => { a.x = 1 }, 1, 2, 3),
        over((a, x) => { Object.freeze(a) }, 1, 2, 3)].join('|')",
    )
    == "'1,b1,3|1,2|1,2,1,2,1,2,1,2,1|1,,3|1|1,2|1,2,3|1,2,3'"
}

pub fn elements_objects_list_test() {
  assert run(
      "const lists = o => [Object.keys(o).join(), Object.values(o).join(), Object.entries(o).join(';')].join(' ');
       const gap = [1, , 3], grown = []; grown[4] = 1;
       const values = Object.values(gap); values.push(4); gap.push(5);
       const shared = [1, 2], copy = Object.values(shared); copy[0] = 9; shared[1] = 8;
       const named = [1, 2]; named.x = 3;
       const frozen = Object.freeze([1, 2]);
       const hidden = [1, 2]; Object.defineProperty(hidden, 0, { enumerable: false });
       [lists([]), lists([1, 2]), lists(gap), lists(grown), values.join(), shared.join(), copy.join(),
        lists(named), lists(frozen), lists(hidden), typeof Object.keys([1])[0],
        Object.keys(Array.from({ length: 300 })).slice(-3).join()].join('|')",
    )
    == "'  |0,1 1,2 0,1;1,2|0,2,3 1,3,5 0,1;2,3;3,5|4 1 4,1|1,3,4|1,8|9,2|0,1,x 1,2,3 0,1;1,2;x,3|0,1 1,2 0,1;1,2|1 2 1,2|string|297,298,299'"
}

pub fn arguments_survive_being_stored_test() {
  let source =
    "function args() { return arguments }
     function strict() { 'use strict'; return arguments }
     var a = args(1, 2, 3), b = strict(4, 5), c = args(6); c.length = 0; a[1] = 'two';"
  let assert Ok(#(Returned(_), eng)) = engine.eval(engine.new(), source)
  let assert Ok(saved) = engine.serialize(eng)
  let assert Ok(back) = engine.deserialize(saved)
  let assert Ok(#(Returned(value), back)) =
    engine.eval(
      back,
      "let thrown; try { b.callee } catch (e) { thrown = e.name }
       [[...a], [...b], [...c], a.callee === args, a.length, thrown, args(7)[0], String(b)].join()",
    )
  assert engine.inspect(back, value)
    == "'1,two,3,4,5,,true,3,TypeError,7,[object Arguments]'"
}
