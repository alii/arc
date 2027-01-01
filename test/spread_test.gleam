//// `...x` in calls and array literals, rest elements, and going through typed
//// arrays.

import arc/engine.{Returned}
import arc/rt/types.{KStr}
import rt_helpers

fn eval_string(source: String) -> String {
  let eng: engine.Engine(Nil) = engine.new()
  let assert Ok(#(Returned(value:), _)) = engine.eval(eng, source)
  let assert KStr(text) = rt_helpers.classify(value)
  text
}

pub fn spreads_among_other_values_test() {
  assert eval_string(
      "var a = [1, 2], f = (...r) => r, o = { f(...r) { return [this === o, r] } };
       class A { constructor(...r) { this.r = r; this.t = new.target.name } }
       class B extends A {}
       class C extends B { constructor(...r) { super(0, ...r, 9) } }
       JSON.stringify([[...a], [0, ...a], [...a, 3, 4], [0, ...a, 3, ...a, 4], [...[]], [...'aé😀'],
         [...new Set(a), ...new Map([a])],
         f(...a), f(0, ...a), f(...a, 3, 4), f(0, ...a, 3, ...a, 4), f(...''),
         o.f(...a, 3), o['f'](0, ...a), o?.f(...a), new A(...a), new B(...a, 3), new C(...a),
         Math.max(...a, 7), String.fromCharCode(...a.map(x => x + 64), 67)])",
    )
    == "[[1,2],[0,1,2],[1,2,3,4],[0,1,2,3,1,2,4],[],[\"a\",\"é\",\"😀\"],[1,2,[1,2]],[1,2],[0,1,2],[1,2,3,4],[0,1,2,3,1,2,4],[],[true,[1,2,3]],[true,[0,1,2]],[true,[1,2]],{\"r\":[1,2],\"t\":\"A\"},{\"r\":[1,2,3],\"t\":\"B\"},{\"r\":[0,1,2,9],\"t\":\"C\"},7,\"ABC\"]"
}

// one in the literal stays one, one that is gone over is undefined
pub fn holes_test() {
  assert eval_string(
      "var x = [, ...[1, , 3], , , ...[], 5, , ];
       JSON.stringify([x.length, Object.keys(x), ((...r) => r.length + ',' + (1 in r))(...[1, , 3])])",
    )
    == "[8,[\"1\",\"2\",\"3\",\"6\"],\"3,true\"]"
}

// around the lengths where an array's elements change their form
pub fn long_arrays_test() {
  assert eval_string(
      "var wrong = [], range = (from, n) => Array.from({ length: n }, (_, i) => from + i);
       for (var n of [0, 1, 15, 16, 17, 63, 64, 65, 80, 300])
         for (var m of [0, 1, 2, 15, 16, 17, 70]) {
           var a = range(0, n), want = range(0, n + m).join();
           var more = range(n, m), list = '[...a,' + more.join() + ']';
           for (var got of [[...a, ...more], eval(list), ((...r) => r)(...a, ...more)]) {
             if (got.join() !== want || got.length !== n + m) wrong.push(n, m);
             got.push('x'); got[0] = 'y';
             if (got.length !== n + m + 1 || got.at(-1) !== (n + m ? 'x' : 'y')) wrong.push(n, m, 'after');
           }
           if (a.join() !== range(0, n).join()) wrong.push(n, m, 'source');
         }
       wrong.join()",
    )
    == ""
}

pub fn each_value_is_taken_in_turn_test() {
  assert eval_string(
      "var log = [], p = n => (log.push(n), n), a = [1, 2];
       var it = n => ({ [Symbol.iterator]() { log.push('start ' + n); var k = 0;
         return { next() { log.push('next ' + n); return { done: k++ > 0, value: n } } } } });
       var r = [p(1), ...it('a'), p(2), p(3), ...it('b'), p(4)];
       var s = ((...r) => r)(...a, a.push(3), ...a);
       var stopped = {}, c = 0;
       stopped[Symbol.iterator] = () => ({ next() { if (c++ > 1) throw new Error('stop'); return { value: c } },
         return() { log.push('closed') } });
       try { [0, ...stopped] } catch (e) { log.push(e.message) }
       try { Math.max(...5) } catch (e) { log.push(e.name) }
       try { Math.max(...undefined) } catch (e) { log.push(e.name) }
       [r, s, log].join(';')",
    )
    == "1,a,2,3,b,4;1,2,3,1,2,3;1,start a,next a,next a,2,3,start b,next b,next b,4,stop,TypeError,TypeError"
}

// the implicit constructor passes its arguments on without going over them
pub fn changed_array_iterator_test() {
  assert eval_string(
      "var kept = Array.prototype[Symbol.iterator], n = 0;
       class A { constructor(...r) { this.r = r } }
       class B extends A {}
       Array.prototype[Symbol.iterator] = function () { n++; return kept.call(this.map(x => x * 2)) };
       var b = new B(1, 2).r, seen = n, a = [...b], c = Math.max(...b);
       Array.prototype[Symbol.iterator] = kept;
       [b, seen, a, c, n].join(';')",
    )
    == "1,2;0;2,4;4;2"
}

pub fn suspended_between_spreads_test() {
  assert eval_string(
      "function* g(...a) { return [((...r) => r)(...a, yield 1, ...a), [...a, yield 2, , ...[yield 3]]] }
       var i = g({ x: 1 }, 'b'), churn = () => { for (var k = 0, o; k < 30000; k++) o = { k }; };
       i.next(); churn(); i.next('p'); churn(); i.next('q'); churn();
       var held = ((...r) => r)(...[{ y: 1 }, { y: 2 }], churn(), ...[[3]]);
       JSON.stringify([i.next('r').value, held])",
    )
    == "[[[{\"x\":1},\"b\",\"p\",{\"x\":1},\"b\"],[{\"x\":1},\"b\",\"q\",null,\"r\"]],[{\"y\":1},{\"y\":2},null,[3]]]"
}

pub fn tail_call_with_a_spread_test() {
  assert eval_string(
      "(function () { 'use strict';
         var f = (n, ...r) => n === 0 ? r : f(...[n - 1, ...r]);
         return f(20000, 1, 2).join() })()",
    )
    == "1,2"
}

fn run(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

pub fn arguments_keep_their_places_test() {
  assert run(
      "var h = (...a) => a.join(), a = [1, 2];
       [h(...a), h(0, ...a), h(...a, 3), h(0, ...a, 9, ...a, ...'xy'), h(...[])].join(' ')",
    )
    == "'1,2 0,1,2 1,2,3 0,1,2,9,1,2,x,y '"
  assert run(
      "class A { constructor(...a) { this.a = a.join(); this.t = new.target.name } }
       class B extends A {}
       class C extends A { constructor(...a) { super(0, ...a) } }
       var o = { k: 7, m(...a) { return [this.k, ...a].join() } };
       var b = new B(...[1, 2], 3), c = new C(...[1, 2]);
       [o.m(...[1], 2), b.a, b.t, c.a, c.t, new B(4, 5).a].join(' ')",
    )
    == "'7,1,2 1,2,3 B 0,1,2 C 4,5'"
}

pub fn holes_read_as_undefined_test() {
  assert run(
      "var a = [1, 2], x = [...a, , 5], y = [, ...a], z = [...[1, , 3]];
       [x.length, 2 in x, 3 in x, y.length, 0 in y, 1 in z, [...a, , ].length, [, , ].length].join()",
    )
    == "'4,false,true,3,false,true,3,2'"
  assert run(
      "Array.prototype[1] = 'up'; var z = [...[1, , 3]]; delete Array.prototype[1]; z.join()",
    )
    == "'1,up,3'"
  assert run(
      "var a = Array.from({ length: 100 }, (_, i) => i); delete a[77];
       var b = [...a, 1]; [b.length, 77 in b, b[77], b[78]].join()",
    )
    == "'101,true,,78'"
}

pub fn a_copy_is_a_copy_test() {
  assert run(
      "var a = Array.from({ length: 300 }, (_, i) => i), b = [...a], c = [...a, 'end'];
       b[5] = 'b'; c[6] = 'c'; a[7] = 'a'; a.push('more');
       [a[5], b[5], b[6], c[6], b[7], c[7], b.length, c.length, c[300]].join()",
    )
    == "'5,b,6,c,7,7,300,301,end'"
}

pub fn iterators_are_stepped_in_turn_test() {
  assert run(
      "var log = [];
       var it = { [Symbol.iterator]() { log.push('start'); var i = 0; return {
         next() { log.push('next'); return { done: i > 1, value: i++ } },
         return() { log.push('return') } } } };
       var r = [log.push('before'), ...it, log.push('after')];
       var [first, ...rest] = it;
       log.join() + ' ' + r.join() + ' ' + first + ' ' + rest.join()",
    )
    == "'before,start,next,next,next,after,start,next,next,next 1,0,1,6 0 1'"
  assert run(
      "function* g() { var x = [...[1], yield 2, ...h(2), yield 3]; return x.join() }
       function* h(n) { for (var i = 0; i < n; i++) yield i }
       var i = g(); i.next(); i.next('a'); i.next('b').value",
    )
    == "'1,a,0,1,b'"
}

pub fn a_throw_in_next_does_not_close_test() {
  assert run(
      "var log = [];
       var bad = { [Symbol.iterator]() { return {
         next() { throw new RangeError('no') }, return() { log.push('return') } } } };
       try { [1, ...bad, log.push('never')] } catch (e) { log.push(e.name) }
       try { [...5] } catch (e) { log.push(e.name) }
       try { Math.max(...null) } catch (e) { log.push(e.name) }
       log.join()",
    )
    == "'RangeError,TypeError,TypeError'"
}

pub fn views_test() {
  assert run(
      "var m = new Map([[1, 'a'], [2, 'b']]), a = ['x', , 'z'];
       var s = x => JSON.stringify(x);
       [s([...m.keys()]), s([...m.values()]), s([...m.entries()]), s([...a.keys()]),
        s([...a.entries()]), s([...new Set([4]).entries()]), s([...[].values()])].join(' ')",
    )
    == "'[1,2] [\"a\",\"b\"] [[1,\"a\"],[2,\"b\"]] [0,1,2] [[0,\"x\"],[1,null],[2,\"z\"]] [[4,4]] []'"
}

pub fn changed_iteration_is_noticed_test() {
  assert run(
      "var P = Object.getPrototypeOf([][Symbol.iterator]()), next = P.next, count = 0, a = [1, 2];
       var b = [...a];
       P.next = function () { count++; return next.call(this) };
       var c = [...a, ...new Uint8Array(1)], n = count;
       P.next = next;
       var values = Array.prototype[Symbol.iterator];
       Array.prototype[Symbol.iterator] = function* () { yield 'own' };
       var d = [...a].join();
       Array.prototype[Symbol.iterator] = values;
       [b, c, n, d, [...a]].join(' ')",
    )
    == "'1,2 1,2,0 5 own 1,2'"
}

pub fn typed_arrays_test() {
  assert run(
      "var out = [];
       for (var T of [Uint8Array, Int16Array, Float64Array]) {
         var t = new T([1, -2, 300]); out.push([...t].join(), Array.from(t).join());
         for (var x of t) out.push(x);
       }
       out.push([...new Float32Array([NaN, 1.5, Infinity])].join());
       out.join(' ')",
    )
    == "'1,254,44 1,254,44 1 254 44 1,-2,300 1,-2,300 1 -2 300 1,-2,300 1,-2,300 1 -2 300 NaN,1.5,Infinity'"
  assert run(
      "class S extends Uint8Array { *[Symbol.iterator]() { yield 'mine' } }
       var o = new Uint8Array([1, 2]); o[Symbol.iterator] = function* () { yield 'own' };
       [[...new S(2)], [...o]].join(' ')",
    )
    == "'mine own'"
}

pub fn a_typed_array_can_change_on_the_way_test() {
  assert run(
      "var b = new ArrayBuffer(4, { maxByteLength: 8 });
       var auto = new Uint8Array(b), fixed = new Uint8Array(b, 0, 4), seen = [];
       for (var x of auto) { seen.push(x); if (seen.length == 2) b.resize(6) }
       var out = [seen.length], n = 0;
       try { for (var x of fixed) if (++n == 2) b.resize(3) } catch (e) { out.push(n, e.name) }
       try { [...fixed] } catch (e) { out.push(e.name) }
       out.join()",
    )
    == "'6,2,TypeError,TypeError'"
}

pub fn a_spread_call_in_tail_position_test() {
  assert run(
      "(function () { 'use strict';
         function f(n) { return n ? f(...[n - 1]) : 'end' }
         return f(100000) })()",
    )
    == "'end'"
}

pub fn arrays_of_holes_test() {
  assert run(
      "var a = Array(4); a[2] = 7;
       JSON.stringify([[...Array(3)], [...a], Array.from(Array(2)), [...Array(2).keys()]])",
    )
    == "'[[null,null,null],[null,null,7,null],[null,null],[0,1]]'"
}

pub fn an_iterator_that_threw_is_not_closed_test() {
  assert run(
      "var IP = Object.getPrototypeOf([].values()), out = [];
       IP.return = function () { out.push('closed'); return {} };
       function t(f) { try { f() } catch (e) { out.push(e.name || e) } }
       t(() => { for (var x of [1, 2]) throw 'body' });
       var b = new ArrayBuffer(4, { maxByteLength: 8 }), view = new Uint8Array(b, 0, 4);
       t(() => { for (var x of view) b.resize(3) });
       Object.defineProperty(Array.prototype, 1, { configurable: true, get() { throw 'get' } });
       t(() => { for (var x of [1, , 3]); });
       t(() => { var [p, q] = [1, , 3] });
       t(() => { for (var x of [1, , 3].entries()); });
       delete Array.prototype[1]; delete IP.return;
       out.join()",
    )
    == "'closed,body,TypeError,get,get,get'"
}

pub fn a_target_is_not_taken_for_the_iterator_test() {
  assert run(
      "var out = [], o = { set s(v) { out.push('set'); throw 's' }, return() { out.push('wrong') } };
       function from(bad) {
         var k = 0;
         return { [Symbol.iterator]: () => ({
           next() { if (k == bad) throw 'next'; return { value: k++, done: false } },
           return() { out.push('closed'); return {} } }) }
       }
       function t(f) { try { f() } catch (e) { out.push(e) } }
       t(() => { [o.p, o['q']] = from(9) });
       t(() => { [o.p] = from(0) });
       t(() => { [o['p']] = from(0) });
       t(() => { [o.p, o['q' + 1]] = from(1) });
       t(() => { [o.s] = from(9) });
       t(() => { [o['s']] = from(9) });
       out.push(Object.keys(o));
       out.join()",
    )
    == "'closed,next,next,next,set,closed,s,set,closed,s,s,return,p,q'"
}

pub fn the_rest_of_a_text_test() {
  assert eval_string(
      "var of = s => { var [...all] = s, [a, ...b] = s, [, , ...c] = s; return [all, a, b, c] },
         long = ''; for (let i = 0; i < 40; i++) long += i;
       var [x, y, ...z] = long;
       JSON.stringify([of(''), of('a'), of('ab'), of('aé😀b'), of(new String('abc')), [y, z.length, z[3]]])",
    )
    == "[[[],null,[],[]],[[\"a\"],\"a\",[],[]],[[\"a\",\"b\"],\"a\",[\"b\"],[]],[[\"a\",\"é\",\"😀\",\"b\"],\"a\",[\"é\",\"😀\",\"b\"],[\"😀\",\"b\"]],[[\"a\",\"b\",\"c\"],\"a\",[\"b\",\"c\"],[\"c\"]],[\"1\",68,\"5\"]]"
}
