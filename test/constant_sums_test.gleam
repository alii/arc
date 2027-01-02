import arc/engine.{Returned}

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

pub fn sums_of_number_literals_test() {
  assert run(
      "
  [
    60 * 60 * 1000, 2 ** 32 - 1, 2 ** 53, 2 ** 53 - 1, 2 ** 64, 2 ** -1, 0 ** 0,
    (1 - 3) ** 3, 1 - 3 - 5, 9007199254740991 + 1, 9007199254740991 * 3,
    7 / 2, 7 % 4, 1 << 31, 0.1 + 0.2, 1e3 * 1e3, 10 ** 15, 10 ** 16,
  ].join()
  ",
    )
    == "'3600000,4294967295,9007199254740992,9007199254740991,18446744073709552000,0.5,1,-8,-7,9007199254740992,27021597764222972,3.5,3,-2147483648,0.30000000000000004,1000000,1000000000000000,10000000000000000'"
}

pub fn a_zero_keeps_its_sign_test() {
  assert run(
      "
  [0 * (1 - 2), (1 - 2) * 0, 0 * 5, 1 - 1, (1 - 2) * 0 + 0, 0 * (1 - 1)]
    .map((x) => (Object.is(x, -0) ? '-0' : String(x))).join()
  ",
    )
    == "'-0,-0,0,0,0,0'"
}

pub fn sums_with_something_else_in_them_test() {
  assert run(
      "
  const a = 1; let s = 'x';
  [a + 2 * 3, 2 * 3 + a, s + 1 + 2, 1 + 2 + s, 1 + 2 * 3 + s + 4 * 5, a + 1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11,
   (a ? 1 : 2) + 3, 4 * (a ? 1 : 2), (a, 2) * (s, 3), (a && 2) + 3, 2 - (a || 3), (s = 5, 6) + 7 + s].join()
  ",
    )
    == "'7,7,x12,3x,7x20,67,4,4,6,5,1,18'"
}
