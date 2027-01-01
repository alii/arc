//// signatures on the one curve that openssl has and doesn't let the vm use. It
//// has its own kind (GB/T 32918), and works with ecdsa too

import gleam/bit_array
import gleam/int
import gleam/result
import spark/crypto/curve.{type Curve}
import spark/crypto/digest
import spark/crypto/key
import spark/crypto/prime
import spark/tls/der

/// what goes before a message: a digest of the curve and the public key, for
/// somebody who hasn't said who they are
pub fn identity(curve: Curve, point: BitArray) -> Result(BitArray, Nil) {
  use sm3 <- result.try(digest.algorithm("sm3"))
  use point <- result.map(curve.whole_point(curve, point))
  let coordinates = fn(point) {
    bit_array.slice(point, 1, 64) |> result.unwrap(<<>>)
  }
  digest.hash(sm3, <<
    0:16,
    curve.a:bits,
    curve.b:bits,
    coordinates(curve.base):bits,
    coordinates(point):bits,
  >>)
}

/// the two numbers of a signature of its own kind
pub fn sign(curve: Curve, private: Int, digest: BitArray) -> #(Int, Int) {
  let n = curve.order
  let once = 1 + prime.random_below(n - 1)
  let assert Ok(#(x, _)) = curve.sum(curve, [#(curve.base, once)])
  let r = { der.number(digest) + x } % n
  // what's subtracted is less than the square of the order
  let s = key.power(1 + private, n - 2, n) * { once + n * n - r * private } % n
  case r == 0 || r + once == n || s == 0 {
    True -> sign(curve, private, digest)
    False -> #(r, s)
  }
}

pub fn verify(
  curve: Curve,
  point: BitArray,
  digest: BitArray,
  r: Int,
  s: Int,
) -> Bool {
  let n = curve.order
  let t = { r + s } % n
  case is_within(r, n) && is_within(s, n) && t != 0 {
    True ->
      case sum(curve, s, point, t) {
        Ok(x) -> { der.number(digest) + x } % n == r
        Error(Nil) -> False
      }
    False -> False
  }
}

/// the same two for ecdsa
pub fn sign_ecdsa(curve: Curve, private: Int, digest: BitArray) -> #(Int, Int) {
  let n = curve.order
  let once = 1 + prime.random_below(n - 1)
  let assert Ok(#(x, _)) = curve.sum(curve, [#(curve.base, once)])
  let r = x % n
  let s =
    key.power(once, n - 2, n) * { first_bits(digest, n) + r * private } % n
  case r == 0 || s == 0 {
    True -> sign_ecdsa(curve, private, digest)
    False -> #(r, s)
  }
}

pub fn verify_ecdsa(
  curve: Curve,
  point: BitArray,
  digest: BitArray,
  r: Int,
  s: Int,
) -> Bool {
  let n = curve.order
  case is_within(r, n) && is_within(s, n) {
    True -> {
      let w = key.power(s, n - 2, n)
      let found = sum(curve, first_bits(digest, n) * w % n, point, r * w % n)
      result.map(found, fn(x) { x % n == r }) |> result.unwrap(False)
    }
    False -> False
  }
}

fn is_within(number: Int, n: Int) -> Bool {
  number > 0 && number < n
}

// as many as the order of the curve has
fn first_bits(digest: BitArray, n: Int) -> Int {
  let spare = bit_array.bit_size(digest) - key.bit_size(der.unsigned_bytes(n))
  int.bitwise_shift_right(der.number(digest), int.max(spare, 0))
}

// where one times the curve's base and the other times a point end up
fn sum(
  curve: Curve,
  one: Int,
  point: BitArray,
  other: Int,
) -> Result(Int, Nil) {
  use #(x, _) <- result.map(
    curve.sum(curve, [#(curve.base, one), #(point, other)]),
  )
  x
}
