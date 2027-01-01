import arc/engine

fn value_of(source: String) -> String {
  let assert Ok(#(engine.Returned(value:), engine)) =
    engine.eval(engine.new(), source)
  engine.inspect(engine, value)
}

/// a class of its own takes the long way, so both ways have to agree
pub fn it_gives_what_it_gives_to_a_class_test() {
  assert value_of(
      "class Own extends Array {}
       const sources = [
         () => [], () => [1, 2, 3], () => [1, , 3], () => new Array(70), () => 'aé😀b',
         () => [1, 2, 3].keys(), () => [1, , 3].values(), () => [1, 2].entries(),
         () => { const i = [1, 2, 3][Symbol.iterator](); i.next(); return i },
         () => ({ length: 3 }), () => ({ length: 2, 0: 'a', 1: 'b' }), () => ({ length: '2', 1: 1 }),
         () => ({ length: -1 }), () => ({ get length() { return 2 }, get 0() { return 'g' } }),
         () => Object.assign(Object.create({ 1: 'inherited' }), { length: 2 }),
         () => new Set([1, 2]), () => new Map([[1, 2]]), () => new Map([[1, 2]]).keys(),
         () => new Uint8Array([1, 2]), () => (function () { return arguments })(1, 2), () => 5,
         () => ({ *[Symbol.iterator]() { yield 1; yield 2 } }), () => new Own(1, 2),
         () => Array.from({ length: 600 }, (_, i) => i), () => new Proxy([1, 2], {}),
       ];
       const calls = {
         none: () => undefined,
         pair: () => (v, i) => [v, i],
         self: () => function (v, i) { return arguments.length + typeof this },
         grows: (o) => (v, i) => { if (i < 3 && o.push) o.push(i); return v },
         shrinks: (o) => (v, i) => { if (o && o.length) try { o.length = 1 } catch {} return v },
         deletes: (o) => (v, i) => { if (i === 0) try { delete o[1] } catch {} return v },
         shadows: (o) => (v, i) => { if (i === 0) Array.prototype[1] = 'seen'; return v },
       };
       const wrong = [];
       for (const source of sources)
         for (const name in calls) {
           const run = (To) => {
             const from = source();
             try { return JSON.stringify(To.from(from, calls[name](from))) + JSON.stringify(from) }
             catch (e) { return String(e) }
             finally { delete Array.prototype[1] }
           };
           if (run(Array) !== run(Own)) wrong.push(source + name);
         }
       wrong.join()",
    )
    == "''"
}

pub fn holes_come_out_as_undefined_test() {
  assert value_of(
      "const a = Array.from({ length: 3 }), b = Array.from(new Array(2)), c = Array.from([1, , 2], (x) => x);
       [0 in a, 2 in a, a.length, 0 in b, 1 in b, 1 in c, c[1]].join()",
    )
    == "'true,true,3,true,true,true,'"
}

/// an array's iterator has no `return`, unless somebody gives it one
pub fn a_throw_closes_the_iterator_test() {
  assert value_of(
      "const proto = Object.getPrototypeOf([][Symbol.iterator]()), seen = [];
       const run = () => {
         try { Array.from([1, 2, 3], (v) => { if (v === 2) throw 'stop'; return v }) }
         catch (e) { seen.push(e) }
       };
       run();
       proto.return = function () { seen.push('closed', this.next().value); return {} };
       run();
       delete proto.return;
       const keys = [1, 2, 3].keys();
       try { Array.from(keys, () => { throw 'early' }) } catch (e) { seen.push(e) }
       seen.push(keys.next().value);
       seen.join()",
    )
    == "'stop,closed,3,stop,early,1'"
}

pub fn a_changed_iterator_is_used_test() {
  assert value_of(
      "const proto = Object.getPrototypeOf([][Symbol.iterator]()), next = proto.next;
       let calls = 0;
       proto.next = function () { calls++; return next.call(this) };
       const out = Array.from([1, 2], (x) => x * 2).concat(Array.from([5].keys()));
       proto.next = next;
       const own = [1, 2];
       own[Symbol.iterator] = function* () { yield 9 };
       [out, calls, Array.from(own, (x) => x)].join('|')",
    )
    == "'2,4,0|5|9'"
}

pub fn arguments_and_functions_on_the_way_are_looked_at_test() {
  assert value_of(
      "const args = (function () { return arguments })('x', 'y', 'z');
       const a = Object.setPrototypeOf([, , , 4], args);
       Array.prototype.reverse.call(a);
       const f = Object.setPrototypeOf(function (a, b) {}, args);
       const plain = Array.from(function (a, b) {}).length;
       Object.prototype[1] = 'up';
       const up = Array.from(function (a, b) {});
       delete Object.prototype[1];
       [Object.values(a), Array.from(f), plain, up].join('|')",
    )
    == "'4,z,y,x|x,y|2|,up'"
}
