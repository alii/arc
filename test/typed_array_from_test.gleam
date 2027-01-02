//// TypedArray.from with a function, which makes the array's bytes before the array

import arc/engine.{Returned}

fn run(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const prelude =
  "
  const tried = (f) => { try { return String(f()); } catch (e) { return e.name; } };
  "

pub fn it_converts_each_value_to_its_kind_test() {
  assert run("Uint8Array.from({ length: 5 }, (_, i) => i * 100).join()")
    == "'0,100,200,44,144'"
  assert run(
      "[Float64Array.from([1, 2], x => x / 4), Int8Array.from(new Set([200, -1.9]), x => x), Uint8ClampedArray.from('19é', x => x + '5'), Float32Array.from([1, 2, 3], x => [NaN, Infinity, -0][x - 1])].map(a => Array.from(a, x => Object.is(x, -0) ? '-0' : String(x)).join()).join('|')",
    )
    == "'0.25,0.5|-56,-1|15,95,0|NaN,Infinity,-0'"
  assert run(
      prelude
      <> "tried(() => BigInt64Array.from([1n, 2n], x => x * -3n).join()) + tried(() => BigUint64Array.from(['7', true], x => x).join()) + tried(() => BigInt64Array.from([1], x => x)) + tried(() => Int8Array.from([1n], x => x)) + tried(() => Int8Array.from([1], () => Symbol()))",
    )
    == "'-3,-67,1TypeErrorTypeErrorTypeError'"
}

pub fn each_value_is_converted_before_the_next_call_test() {
  assert run(
      "const log = []; const a = Uint8Array.from([1, 2, 3], (x, i) => { log.push('call' + i); return { valueOf() { log.push('value' + i); return x * 2; } }; }); a + ' ' + log",
    )
    == "'2,4,6 call0,value0,call1,value1,call2,value2'"
  assert run(
      "const log = []; try { Uint8Array.from({ length: 3, get 0() { log.push('get0'); return 1; }, get 2() { log.push('get2'); return 1; } }, (x, i) => { log.push(i + ':' + x); if (i == 2) throw new Error('stop'); return x; }); } catch (e) { log.push(e.message); } log.join()",
    )
    == "'get0,0:1,1:undefined,get2,2:1,stop'"
}

pub fn the_source_can_be_anything_test() {
  assert run(
      "class Mine extends Uint16Array {} const m = Mine.from([1, 2], x => x + 1); const it = { *[Symbol.iterator]() { yield 4; yield 5; } }; [m.constructor === Mine, m, Uint8Array.from(it, x => x), Uint8Array.from(7, x => x).length, Uint8Array.from('', x => x).length, Uint8Array.from([1, , 3], x => x === undefined ? 9 : x), Uint8Array.from(new Map([[1, 2]]), ([k, v]) => k + v), Uint8Array.from(Uint8Array.of(1, 2), function (x) { return x + this.by; }, { by: 5 })].join('|')",
    )
    == "'true|2,3|4,5|0|0|1,9,3|3|6,7'"
  assert run(
      "const s = { length: 2, 0: 1, 1: 2 }; String(Uint8Array.from(s, (x, i) => { s[1] = 50; s.length = 9; return x; }))",
    )
    == "'1,50'"
  assert run(
      "const s = [1, 2, 3]; String(Uint8Array.from(s, (x, i) => { s[1] = 50; s.length = 9; return x; }))",
    )
    == "'1,2,3'"
}

pub fn many_values_test() {
  assert run(
      "const a = Uint16Array.from({ length: 20000 }, (_, i) => i); const b = Uint16Array.from(a, x => x ^ 1); let ok = a.length === 20000 && b.length === 20000; for (let i = 0; i < 20000; i++) ok = ok && a[i] === i && b[i] === (i ^ 1); ok",
    )
    == "true"
  assert run(
      "const a = Float64Array.from({ length: 5000, get 4500() { return 7; } }, (x, i) => ({ valueOf: () => x === undefined ? i : x * 1000 })); [a.length, a[0], a[4096], a[4500], a[4999]].join()",
    )
    == "'5000,0,4096,7000,4999'"
}

pub fn what_is_refused_test() {
  assert run(
      prelude
      <> "[() => Uint8Array.from({ length: 1, [Symbol.iterator]: 5 }, x => x), () => Uint8Array.from({ length: 1, [Symbol.iterator]: 5 }), () => new Uint8Array({ length: 1, [Symbol.iterator]: 5 }), () => Uint8Array.from({ length: 1, [Symbol.iterator]: null }, () => 3), () => Uint8Array.from([1], 5), () => Uint8Array.from(null, x => x), () => Uint8Array.from({ length: 2 ** 53 }, () => { throw new SyntaxError(); }), () => Uint8Array.from.call(Array, [1], x => x)].map(tried).join()",
    )
    == "'TypeError,TypeError,TypeError,3,TypeError,TypeError,RangeError,TypeError'"
}
