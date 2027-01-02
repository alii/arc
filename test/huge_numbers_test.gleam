// Numbers and BigInts around and beyond what the machine has integers for. What each
// program gives is what Node gives

import arc/engine.{Returned}

fn run(body: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(eng, "(() => {" <> body <> "})()")
  engine.inspect(eng, value)
}

pub fn a_bigint_that_is_too_large_throws_test() {
  assert run(
      "const message = f => { try { return String(f()).slice(0, 20); } catch (e) { return e.name + ': ' + e.message; } };
       let grown = 1n << 1000000n;
       return [() => 2n ** (2n ** 40n), () => 1n << (2n ** 40n), () => 1n >> -(2n ** 40n), () => BigInt.asUintN(2 ** 40, -1n), () => { for (;;) grown *= grown; }, () => { for (;;) grown <<= 100000000n; }].map(message).join(' / ');",
    )
    == "'RangeError: Maximum BigInt size exceeded / RangeError: Maximum BigInt size exceeded / RangeError: Maximum BigInt size exceeded / RangeError: Maximum BigInt size exceeded / RangeError: Maximum BigInt size exceeded / RangeError: Maximum BigInt size exceeded'"
}

pub fn powers_and_wrapping_of_bigints_test() {
  assert run(
      "return [0n ** 0n, 5n ** 1n, (-2n) ** 3n, 2n ** 64n, 3n ** 41n, 1n ** (2n ** 70n), (-1n) ** (2n ** 70n + 1n),
         ...[1, 8, 64, 2 ** 40].flatMap(b => [-129n, -128n, -1n, 0n, 127n, 128n, 255n, 2n ** 63n].map(n => BigInt.asIntN(b, n))),
         ...[1, 8, 64].flatMap(b => [-129n, -1n, 255n, 256n].map(n => BigInt.asUintN(b, n))), BigInt.asUintN(2 ** 40, 5n)].join(' ');",
    )
    == "'1 5 -8 18446744073709551616 36472996377170786403 1 -1 -1 0 -1 0 -1 0 -1 0 127 -128 -1 0 127 -128 -1 0 -129 -128 -1 0 127 128 255 -9223372036854775808 -129 -128 -1 0 127 128 255 9223372036854775808 1 1 1 0 127 255 255 0 18446744073709551487 18446744073709551615 255 256 5'"
}

pub fn huge_numbers_as_positions_test() {
  assert run(
      "const a = [1, 2, 3], big = [1e300, -1e300, 2 ** 63, -(2 ** 64), Number.MAX_VALUE];
       return big.map(n => [a.slice(n), a.at(n), a.indexOf(1, n), a[n], 'abc'.slice(n), 'abc'.charAt(n), 'abc'.substring(n), 'abc'.at(n), new Uint8Array(a).slice(n), [...a].fill(9, n), ({ [n]: 1 })[n]].join('|')).join(' ');",
    )
    == "'||-1|||||||1,2,3|1 1,2,3||0||abc||abc||1,2,3|9,9,9|1 ||-1|||||||1,2,3|1 1,2,3||0||abc||abc||1,2,3|9,9,9|1 ||-1|||||||1,2,3|1'"
}

pub fn huge_numbers_as_integers_test() {
  assert run(
      "return [1e300, -1e300, 2 ** 63, -(2 ** 64), 2 ** 53 + 2, 1e20, -1.5e10].map(n => [n | 0, n >>> 0, ~n, n << 1, Math.trunc(n), Math.floor(n), Math.ceil(n), Math.round(n), Number.isInteger(n), Number.isSafeInteger(n), new Int8Array([n]), new Uint32Array([n]), Uint16Array.of(n), Math.clz32(n), Math.imul(n, 3), n > 10n, n < 10n, n == 10n, String.fromCharCode(n).length].join()).join(' ');",
    )
    == "'0,0,-1,0,1e+300,1e+300,1e+300,1e+300,true,false,0,0,0,32,0,true,false,false,1 0,0,-1,0,-1e+300,-1e+300,-1e+300,-1e+300,true,false,0,0,0,32,0,false,true,false,1 0,0,-1,0,9223372036854776000,9223372036854776000,9223372036854776000,9223372036854776000,true,false,0,0,0,32,0,true,false,false,1 0,0,-1,0,-18446744073709552000,-18446744073709552000,-18446744073709552000,-18446744073709552000,true,false,0,0,0,32,0,false,true,false,1 2,2,-3,4,9007199254740994,9007199254740994,9007199254740994,9007199254740994,true,false,2,2,2,30,6,true,false,false,1 1661992960,1661992960,-1661992961,-970981376,100000000000000000000,100000000000000000000,100000000000000000000,100000000000000000000,true,false,0,1661992960,0,1,691011584,true,false,false,1 -2115098112,2179869184,2115098111,64771072,-15000000000,-15000000000,-15000000000,-15000000000,true,true,0,2179869184,10752,0,-2050327040,false,true,false,1'"
}
