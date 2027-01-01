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
