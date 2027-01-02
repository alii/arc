//// the methods of typed arrays that take all the elements at once, on both sides
//// of the sizes at which they work in pieces

import arc/engine.{Returned}

fn eval(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const every_kind =
  "
  const kinds = [Int8Array, Uint8Array, Uint8ClampedArray, Int16Array, Uint16Array, Int32Array,
    Uint32Array, Float16Array, Float32Array, Float64Array, BigInt64Array, BigUint64Array];
  const same = (a, b) => a.length === b.length && a.every((x, i) => Object.is(x, b[i]));
  const made = (K, n, f) => K.from({ length: n }, (_, i) => K.name.startsWith('Big') ? BigInt(f(i)) : f(i));
"

pub fn sort_across_runs_test() {
  assert eval(every_kind <> "const wrong = [];
      for (const K of kinds) for (const n of [4096, 4097, 9000]) {
        const a = made(K, n, i => i * 7919 % 6007 - 3000), want = [...a];
        want.sort((x, y) => x < y ? -1 : x > y ? 1 : 0);
        if (!same(a.toSorted(), want) || !same(a.sort(), want)) wrong.push(K.name + n);
      }
      wrong.join()") == "''"
}

pub fn sort_puts_apart_what_has_no_order_test() {
  assert eval(
      "const odd = [NaN, -0, 0, Infinity, -Infinity, 2, -2];
      const a = Float64Array.from({ length: 14000 }, (_, i) => odd[i % 7]).sort(), seen = [];
      for (let i = 0; i < 14000; i += 1000) seen.push(Object.is(a[i], -0) ? '-0' : a[i], Object.is(a[i + 999], -0) ? '-0' : a[i + 999]);
      seen.join()",
    )
    == "'-Infinity,-Infinity,-Infinity,-Infinity,-2,-2,-2,-2,-0,-0,-0,-0,0,0,0,0,2,2,2,2,Infinity,Infinity,Infinity,Infinity,NaN,NaN,NaN,NaN'"
}

pub fn reversed_test() {
  assert eval(every_kind <> "const wrong = [];
      for (const K of kinds) for (const n of [0, 1, 2, 3, 5, 511, 512, 513, 1027]) {
        const a = made(K, n, i => i * 31), want = [...a].reverse();
        if (!same(a.toReversed(), want) || !same(a.reverse(), want)) wrong.push(K.name + n);
      }
      wrong.join()") == "''"
}

pub fn converted_like_single_writes_test() {
  assert eval(every_kind <> "const wrong = [];
      const source = Float64Array.from({ length: 1100 }, (_, i) =>
        [NaN, -0, Infinity, -Infinity, 0.5, 1.5, 254.5, -1.5, 2 ** 31, 2 ** 32 + 5, -(2 ** 53), 1e39, 1e-310, i, -i][i % 15]);
      for (const K of kinds.slice(0, 10)) {
        const want = new K(1100);
        for (let i = 0; i < 1100; i++) want[i] = source[i];
        const set = new K(1102);
        set.set(source, 2);
        if (![new K(source), K.from(source), new K([...source]), K.from(source.values()), set.subarray(2)]
          .every(got => same(got, want))) wrong.push(K.name);
      }
      wrong.join()") == "''"
}

pub fn from_what_is_not_plain_numbers_test() {
  assert eval(
      "let calls = 0;
      const hole = [1, , 3], odd = ['4', null, true, undefined, { valueOf() { calls++; return 9 } }];
      const shifted = Array.from({ length: 100 }, (_, i) => i);
      shifted.shift();
      let failed = [];
      for (const bad of [[1n], [Symbol()], [1, 2n]]) try { new Int8Array(bad) } catch (e) { failed.push(e.name) }
      try { new BigInt64Array([1]) } catch (e) { failed.push(e.name) }
      [new Float64Array(hole), new Uint8Array(odd), calls, Int16Array.from(shifted).subarray(95), failed].join('|')",
    )
    == "'1,NaN,3|4,0,1,0,9|1|96,97,98,99|TypeError,TypeError,TypeError,TypeError'"
}

pub fn patched_iteration_is_seen_test() {
  assert eval(
      "const a = new Uint8Array([1, 2, 3]), out = [];
      const show = () => out.push([...a].join('') + Array.from(a).join('') + new Int8Array([7, 8]).join('') + Float32Array.from(a).join(''));
      show();
      a[Symbol.iterator] = function* () { yield 5 };
      show();
      delete a[Symbol.iterator];
      const Up = Object.getPrototypeOf(Uint8Array.prototype), values = Up[Symbol.iterator];
      Up[Symbol.iterator] = function* () { yield 6 };
      show();
      Up[Symbol.iterator] = values;
      const step = Object.getPrototypeOf(a.values()), next = step.next;
      let steps = 0;
      step.next = function () { steps++; return next.call(this) };
      show();
      step.next = next;
      show();
      out.join() + ' ' + steps",
    )
    == "'12312378123,55785,66786,12312378123,12312378123 15'"
}

pub fn join_reads_after_the_separator_test() {
  assert eval(
      "const shrinking = new Uint8Array(new ArrayBuffer(4, { maxByteLength: 8 })).fill(7), gone = new Int16Array(3);
      [shrinking.join({ toString() { shrinking.buffer.resize(2); return '-' } }),
        gone.join({ toString() { gone.buffer.transfer(); return '+' } }),
        new Uint8Array(3).join('\u{e9}').length, new Uint8Array(0).join('x').length, new Float32Array([0.1, NaN]).join()].join(' ')",
    )
    == "'7-7-- ++ 5 0 0.10000000149011612,NaN'"
}

pub fn join_past_the_longest_string_test() {
  assert eval(
      "try { new Uint8Array(70000).join('x'.repeat(65536)).length } catch (e) { e.name + ': ' + e.message }",
    )
    == "'RangeError: Invalid string length'"
}

pub fn filter_keeps_what_is_gone_as_undefined_test() {
  assert eval(
      "const filtered = (K, S) => {
        const a = new K(new ArrayBuffer(32, { maxByteLength: 32 })).fill(K === BigInt64Array ? 1n : 1);
        a.constructor = { [Symbol.species]: S };
        try { return a.filter((x, i) => { if (i === 1) a.buffer.resize(16); return true }).join() } catch (e) { return e.name }
      };
      [filtered(Float64Array, Float64Array), filtered(Float64Array, Uint8Array), filtered(Int32Array, Float32Array), filtered(BigInt64Array, BigInt64Array)].join(' ')",
    )
    == "'1,1,NaN,NaN 1,1,0,0 1,1,1,1,NaN,NaN,NaN,NaN TypeError'"
}

pub fn hex_and_base64_in_groups_test() {
  assert eval(
      "const bytes = Uint8Array.from({ length: 1000 }, (_, i) => i * 37 ^ i >> 3), hex = bytes.toHex(), b64 = bytes.toBase64();
      const same = a => a.length === bytes.length && a.every((x, i) => x === bytes[i]);
      const part = new Uint8Array(5), tried = [];
      const hexed = part.setFromHex('0102030405060708'), sixed = new Uint8Array(4).setFromBase64('AQIDBAUG');
      const bad = f => { try { return f() } catch (e) { return e.name } };
      const torn = new Uint8Array(8);
      [same(Uint8Array.fromHex(hex)), same(Uint8Array.fromHex(hex.toUpperCase())), same(Uint8Array.fromBase64(b64)),
        same(Uint8Array.fromBase64(b64.replace(/(.{76})/g, '$1\\n'))), same(Uint8Array.fromBase64(bytes.toBase64({ alphabet: 'base64url' }), { alphabet: 'base64url' })),
        hexed.read, hexed.written, sixed.read, sixed.written, bad(() => torn.setFromHex('0102030405zz')), torn.join(''),
        bad(() => Uint8Array.fromBase64('AQID-_')), bad(() => torn.setFromBase64('CQkJCQ*=')), torn.join('')].join()",
    )
    == "'true,true,true,true,true,10,5,4,3,SyntaxError,12345000,SyntaxError,SyntaxError,99945000'"
}

pub fn fill_of_any_length_test() {
  assert eval(every_kind <> "const wrong = [];
      for (const K of kinds) for (const n of [0, 1, 1023, 1024, 1025, 5000]) {
        const v = K.name.startsWith('Big') ? 9n : 9, a = new K(n + 4).fill(v, 1, -3), want = new K(n + 4);
        for (let i = 1; i < n + 1; i++) want[i] = v;
        if (!same(a, want)) wrong.push(K.name + n);
      }
      wrong.join()") == "''"
}

// the answers are node's
pub fn half_floats_test() {
  assert eval(
      "const bits = new Uint16Array(65536).map((_, i) => i), all = new Float16Array(bits.buffer);
       let sum = 0, back = 0;
       const copy = new Uint16Array(new Float16Array([...all]).buffer);
       for (let i = 0; i < 65536; i++) {
         const v = all[i];
         sum = (sum * 31 + (v === v ? v * 2 ** 24 : 7)) % 1000003 || 0;
         if (v === v && copy[i] !== i) back++;
       }
       // halfway cases go to the even one, and nothing is rounded twice
       const odd = [65504, 65519.99, 65520, -65520, 2 ** -24, 2 ** -25, 2 ** -25 * (1 + 2 ** -52), 1 + 2 ** -11,
         1 + 2 ** -11 + 2 ** -40, 1 + 3 * 2 ** -11, 2 ** -14 - 2 ** -26, 1e-310, -0, 2049, 2051, 1e300, NaN, -Infinity];
       const show = (x) => Object.is(x, -0) ? '-0' : `${x}`;
       const one = new Float16Array(1);
       const ways = odd.map((x) => {
         one[0] = x;
         return [one[0], Math.f16round(x), Float16Array.of(x)[0], new Float16Array([x]).at(0)].map(show);
       });
       [sum, back, ways.every((w) => new Set(w).size === 1), ways.map((w) => w[0]).join(), Float16Array.BYTES_PER_ELEMENT,
         new Float16Array([3, -0, 0, NaN, -Infinity, 1.5]).sort().map((x) => x).join(), Object.prototype.toString.call(one)].join('|')",
    )
    == "'764470|0|true|65504,65504,Infinity,-Infinity,5.960464477539063e-8,0,5.960464477539063e-8,1,1.0009765625,1.001953125,0.00006103515625,0,-0,2048,2052,Infinity,NaN,-Infinity|2|-Infinity,0,0,1.5,3,NaN|[object Float16Array]'"
}

pub fn where_the_bytes_of_a_view_are_test() {
  assert eval(
      "const buffer = new ArrayBuffer(32, { maxByteLength: 64 });
      const where = v => [v.length, v.byteLength, v.byteOffset, v.buffer === buffer].join();
      const fixed = new Int32Array(buffer, 8, 3), rest = new Float64Array(buffer, 16), of = [fixed, rest];
      const first = of.map(where);
      buffer.resize(64);
      const larger = of.map(where);
      buffer.resize(12);
      const cut = of.map(where);
      const gone = new Uint8Array(new ArrayBuffer(8), 2);
      const old = gone.buffer;
      old.transfer();
      let error;
      try { Object.getOwnPropertyDescriptor(Object.getPrototypeOf(Int8Array.prototype), 'byteLength').get.call([]); }
      catch (e) { error = e.name; }
      [first, larger, cut, [gone.length, gone.byteLength, gone.byteOffset, gone.buffer === old],
        error].map(String).join('; ')",
    )
    == "'3,12,8,true,2,16,16,true; 3,12,8,true,6,48,16,true; 0,0,0,true,0,0,0,true; 0,0,0,true; TypeError'"
}

pub fn fill_of_any_length_test() {
  assert eval(every_kind <> "const wrong = [];
      for (const K of kinds) for (const n of [0, 1, 1023, 1024, 1025, 5000]) {
        const v = K.name.startsWith('Big') ? 9n : 9, a = new K(n + 4).fill(v, 1, -3), want = new K(n + 4);
        for (let i = 1; i < n + 1; i++) want[i] = v;
        if (!same(a, want)) wrong.push(K.name + n);
      }
      wrong.join()") == "''"
}
