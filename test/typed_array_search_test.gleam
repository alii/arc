//// indexOf, lastIndexOf and includes of typed arrays, which go by an array's bytes

import arc/engine.{Returned}

fn run(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

pub fn a_value_of_another_kind_is_nowhere_test() {
  assert run(
      "const a = Uint8Array.of(0, 1, 44, 255, 1); [1, 300, 1.5, -1, '1', true, null, undefined, 255, 1n, {}, NaN, -0, Infinity].map(v => [a.indexOf(v), a.lastIndexOf(v), +a.includes(v)].join()).join(' ')",
    )
    == "'1,4,1 -1,-1,0 -1,-1,0 -1,-1,0 -1,-1,0 -1,-1,0 -1,-1,0 -1,-1,0 3,3,1 -1,-1,0 -1,-1,0 -1,-1,0 0,0,1 -1,-1,0'"
  assert run(
      "const a = BigInt64Array.of(5n, -1n, 5n); [5n, -1n, 2n ** 64n - 1n, 5].map(v => [a.indexOf(v), a.lastIndexOf(v), +a.includes(v)].join()).join(' ')",
    )
    == "'0,2,1 1,1,1 -1,-1,0 -1,-1,0'"
}

pub fn floats_test() {
  assert run(
      "const a = Float64Array.of(-0, 0.1, NaN, Infinity, 0, -Infinity, 2); [0, -0, 0.1, NaN, Infinity, -Infinity, 2, 3].map(v => [a.indexOf(v), a.lastIndexOf(v), +a.includes(v)].join()).join(' ')",
    )
    == "'0,4,1 0,4,1 1,1,1 -1,-1,1 3,3,1 5,5,1 6,6,1 -1,-1,0'"
  assert run(
      "const a = Float32Array.of(0.1, 0.5, 1e300, NaN); [0.1, Math.fround(0.1), 0.5, 1e300, Infinity, NaN].map(v => [a.indexOf(v), a.lastIndexOf(v), +a.includes(v)].join()).join(' ')",
    )
    == "'-1,-1,0 0,0,1 1,1,1 -1,-1,0 2,2,1 -1,-1,1'"
}

pub fn where_to_start_test() {
  assert run(
      "const a = Int16Array.of(7, 8, 7, 8, 7); [0, 1, 2, 4, 5, 9, -1, -2, -9, Infinity, -Infinity, undefined, '3'].map(i => [a.indexOf(7, i), a.lastIndexOf(7, i), +a.includes(8, i)].join()).join(' ')",
    )
    == "'0,0,1 2,0,1 2,2,1 4,4,0 -1,4,0 -1,4,0 4,4,0 4,2,1 0,-1,1 -1,4,0 0,-1,1 0,0,1 4,2,1'"
  assert run(
      "const e = new Int8Array(0); [e.indexOf(0), e.lastIndexOf(0), e.includes(0), e.includes(undefined), new Int8Array(3).lastIndexOf(0), new Int8Array(3).lastIndexOf(0, undefined)].join()",
    )
    == "'-1,-1,false,false,2,0'"
}

pub fn bytes_of_two_elements_are_no_element_test() {
  assert run(
      "const a = new Uint16Array(500).fill(1); a[490] = 256; const b = Uint32Array.of(0x01020304, 0x05060708, 0x03040506); const c = new Uint8Array(a.buffer, 3, 20); [a.indexOf(256), a.lastIndexOf(256), a.includes(257), b.indexOf(0x07080102), b.indexOf(0x03040506), c.indexOf(1), c.lastIndexOf(1), a.subarray(491).indexOf(256), a.subarray(400, 495).lastIndexOf(256)].join()",
    )
    == "'490,490,false,-1,2,1,19,-1,90'"
}

pub fn the_array_gets_shorter_on_the_way_test() {
  assert run(
      "const sized = (f) => { const b = new ArrayBuffer(8, { maxByteLength: 16 }); const a = new Uint8Array(b); a.fill(3); return f(a, { valueOf() { b.resize(4); return 0; } }, { valueOf() { b.resize(4); return 7; } }); }; [sized((a, i) => a.indexOf(3, i)), sized((a, i) => a.indexOf(undefined, i)), sized((a, i) => a.includes(undefined, i)), sized((a, i) => a.includes(3, i)), sized((a, _, i) => a.lastIndexOf(3, i)), sized((a, _, i) => a.indexOf(3, i)), sized((a) => a.includes(undefined))].join()",
    )
    == "'0,-1,true,true,3,-1,false'"
  assert run(
      "const b = new ArrayBuffer(8, { maxByteLength: 16 }); const a = new Uint8Array(b, 2, 4); const i = { valueOf() { b.resize(5); return 0; } }; [a.indexOf(0, i), (b.resize(8), a.includes(0, i)), (b.resize(8), a.includes(undefined, i)), (b.resize(8), a.lastIndexOf(0, { valueOf() { b.resize(5); return 3; } }))].join()",
    )
    == "'-1,false,true,-1'"
}
