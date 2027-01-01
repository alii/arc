//// RFC 8032's signatures with a context, which Erlang's crypto doesn't make

import gleam/bit_array
import gleam/bool
import gleam/int
import gleam/option
import gleam/result
import spark/crypto/digest
import spark/crypto/key.{type Key, Ed25519, Ed448, Edwards}
import spark/crypto/sponge

/// x and y over z, where a * x^2 + y^2 = 1 + d * x^2 * y^2
type Point {
  Point(x: Int, y: Int, z: Int)
}

type Curve {
  Curve(
    p: Int,
    a: Int,
    d: Int,
    order: Int,
    base: Point,
    /// of a key, and of half a signature
    size: Int,
    hash: fn(BitArray) -> BitArray,
    /// which bits of the secret number are as they come
    clamp: fn(Int) -> Int,
  )
}

/// the error is that this kind of key doesn't do that
pub fn sign(
  key: Key,
  context: BitArray,
  message: BitArray,
) -> Result(BitArray, Nil) {
  use #(curve, public, private) <- result.try(case key {
    Edwards(kind:, public:, private: option.Some(private)) ->
      curve(kind) |> result.map(fn(curve) { #(curve, public, private) })
    _ -> Error(Nil)
  })
  let domain = domain(curve, context)
  let size = curve.size
  case curve.hash(private) {
    <<secret:bytes-size(size), prefix:bytes>> -> {
      let secret = curve.clamp(little(secret))
      let random =
        little(curve.hash(<<domain:bits, prefix:bits, message:bits>>))
        % curve.order
      let commitment = written(curve, times(curve, random, curve.base))
      let challenge = challenge(curve, domain, commitment, public, message)
      let answer = { random + challenge * secret } % curve.order
      Ok(<<commitment:bits, answer:little-size(size)-unit(8)>>)
    }
    _ -> Error(Nil)
  }
}

pub fn verify(
  key: Key,
  context: BitArray,
  message: BitArray,
  signature: BitArray,
) -> Result(Bool, Nil) {
  use #(curve, public) <- result.map(case key {
    Edwards(kind:, public:, ..) ->
      curve(kind) |> result.map(fn(curve) { #(curve, public) })
    _ -> Error(Nil)
  })
  let size = curve.size
  let fits = {
    use <- bool.guard(is_weak(key, signature), Error(Nil))
    use #(commitment, answer) <- result.try(case signature {
      <<commitment:bytes-size(size), answer:little-size(size)-unit(8)>> ->
        Ok(#(commitment, answer))
      _ -> Error(Nil)
    })
    use <- bool.guard(answer >= curve.order, Error(Nil))
    use point <- result.map(read(curve, public))
    let challenge =
      challenge(curve, domain(curve, context), commitment, public, message)
    let back = Point(..point, x: curve.p - point.x)
    let expected =
      add(
        curve,
        times(curve, answer, curve.base),
        times(curve, challenge, back),
      )
    written(curve, expected) == commitment
  }
  result.unwrap(fits, False)
}

/// node refuses a signature or a key that starts with one of the few points that
/// give up their place after eight steps, since those fit more than one message
pub fn is_weak(key: Key, signature: BitArray) -> Bool {
  case key {
    Edwards(kind: Ed25519, public:, ..) ->
      is_near_start(signature, 32) || is_near_start(public, 32)
    Edwards(kind: Ed448, public:, ..) ->
      is_near_start(signature, 57) || is_near_start(public, 57)
    _ -> False
  }
}

fn is_near_start(bytes: BitArray, size: Int) -> Bool {
  case size, bytes {
    32, <<point:bytes-size(32), _:bytes>> -> {
      let p = bit(255) - 19
      let y = little(point) % bit(255) % p
      y <= 1
      || y == p - 1
      || y == 0x7a03ac9277fdc74ec6cc392cfa53202a0f67100d760b3cba4fd84d3d706a17c7
      || y == 0x05fc536d880238b13933c6d3acdff5d098eff289f4c345b027b2c28f95e826
    }
    57, <<point:bytes-size(57), _:bytes>> -> {
      let y = little(point)
      y <= 1 || y == bit(448) - bit(224) - 2 || y == bit(455)
    }
    _, _ -> False
  }
}

fn challenge(
  curve: Curve,
  domain: BitArray,
  commitment: BitArray,
  public: BitArray,
  message: BitArray,
) -> Int {
  let hashed =
    curve.hash(<<domain:bits, commitment:bits, public:bits, message:bits>>)
  little(hashed) % curve.order
}

fn domain(curve: Curve, context: BitArray) -> BitArray {
  let name = case curve.size {
    32 -> "SigEd25519 no Ed25519 collisions"
    _ -> "SigEd448"
  }
  <<name:utf8, 0, bit_array.byte_size(context), context:bits>>
}

fn curve(kind: key.EdwardsKind) -> Result(Curve, Nil) {
  case kind {
    Ed25519 -> Ok(curve25519())
    Ed448 -> Ok(curve448())
    _ -> Error(Nil)
  }
}

fn curve25519() -> Curve {
  let p = bit(255) - 19
  Curve(
    p:,
    a: p - 1,
    d: 0x52036cee2b6ffe738cc740797779e89800700a4d4141d8ab75eb4dca135978a3,
    order: bit(252) + 27_742_317_777_372_353_535_851_937_790_883_648_493,
    base: Point(
      0x216936d3cd6e53fec0a4e231fdd6dc5c692cc7609525a7b2c9562d608f25d51a,
      0x6666666666666666666666666666666666666666666666666666666666666658,
      1,
    ),
    size: 32,
    hash: fn(data) {
      let assert Ok(algorithm) = digest.algorithm("sha512")
      digest.hash(algorithm, data)
    },
    clamp: fn(secret) { bit(254) + secret % bit(254) / 8 * 8 },
  )
}

fn curve448() -> Curve {
  let p = bit(448) - bit(224) - 1
  Curve(
    p:,
    a: 1,
    d: p - 39_081,
    order: bit(446)
      - 13_818_066_809_895_115_352_007_386_748_515_426_880_336_692_474_882_178_609_894_547_503_885,
    base: Point(
      224_580_040_295_924_300_187_604_334_099_896_036_246_789_641_632_564_134_246_125_461_686_950_415_467_406_032_909_029_192_869_357_953_282_578_032_075_146_446_173_674_602_635_247_710,
      298_819_210_078_481_492_676_017_930_443_930_673_437_544_040_154_080_242_095_928_241_372_331_506_189_835_876_003_536_878_655_418_784_733_982_303_233_503_462_500_531_545_062_832_660,
      1,
    ),
    size: 57,
    hash: sponge.cshake(sponge.Bits256, <<>>, <<>>, _, 114),
    clamp: fn(secret) { bit(447) + secret % bit(447) / 4 * 4 },
  )
}

fn bit(at: Int) -> Int {
  int.bitwise_shift_left(1, at)
}

fn little(bytes: BitArray) -> Int {
  let size = bit_array.byte_size(bytes)
  case bytes {
    <<number:little-size(size)-unit(8)>> -> number
    _ -> 0
  }
}

// ---- points ----

// this holds for any two points, also for one and itself
fn add(curve: Curve, one: Point, other: Point) -> Point {
  let Curve(p:, a:, d:, ..) = curve
  let z = one.z * other.z % p
  let xs = one.x * other.x % p
  let ys = one.y * other.y % p
  let squared = z * z % p
  let product = d * xs % p * ys % p
  let less = squared - product + p
  let more = squared + product
  let crossed = { one.x + one.y } * { other.x + other.y } - xs - ys
  Point(
    x: z * less % p * { crossed % p } % p,
    y: z * more % p * { { ys - a * xs } % p + p } % p,
    z: less * more % p,
  )
}

fn times(curve: Curve, number: Int, point: Point) -> Point {
  times_loop(curve, number, point, Point(0, 1, 1))
}

fn times_loop(curve: Curve, number: Int, point: Point, sum: Point) -> Point {
  use <- bool.guard(number == 0, sum)
  let sum = case number % 2 {
    1 -> add(curve, sum, point)
    _ -> sum
  }
  times_loop(curve, number / 2, add(curve, point, point), sum)
}

/// y, and the lowest bit of x as the highest one of all
fn written(curve: Curve, point: Point) -> BitArray {
  let Curve(p:, size:, ..) = curve
  let inverse = key.power(point.z, p - 2, p)
  let x = point.x * inverse % p
  let y = point.y * inverse % p
  let written = x % 2 * bit(size * 8 - 1) + y
  <<written:little-size(size)-unit(8)>>
}

fn read(curve: Curve, bytes: BitArray) -> Result(Point, Nil) {
  let Curve(p:, a:, d:, size:, ..) = curve
  let top = bit(size * 8 - 1)
  let number = little(bytes)
  let y = number % top
  use <- bool.guard(y >= p, Error(Nil))
  // x^2 = (y^2 - 1) / (d * y^2 - a)
  let squared = y * y % p
  let below = { d * squared - a + p } % p
  let wanted = { squared + p - 1 } * key.power(below, p - 2, p) % p
  let root = case p % 8 {
    5 -> {
      let root = key.power(wanted, { p + 3 } / 8, p)
      case root * root % p == wanted {
        True -> root
        False -> root * key.power(2, { p - 1 } / 4, p) % p
      }
    }
    _ -> key.power(wanted, { p + 1 } / 4, p)
  }
  use <- bool.guard(root * root % p != wanted, Error(Nil))
  let is_odd = number / top
  use <- bool.guard(root == 0 && is_odd == 1, Error(Nil))
  case root % 2 == is_odd {
    True -> Ok(Point(root, y, 1))
    False -> Ok(Point(p - root, y, 1))
  }
}
