//// the points of a curve over a prime field whose `a` is -3, for the one that
//// openssl doesn't let the vm use. How long this takes depends on the numbers

import gleam/bool
import gleam/int

/// it's at x / z^2 and y / z^3, and at no place at all if z is 0
pub type Point {
  Point(x: Int, y: Int, z: Int)
}

pub const nowhere = Point(1, 1, 0)

/// where it is, in a field of `p`
pub fn place(point: Point, p: Int) -> Result(#(Int, Int), Nil) {
  let Point(x:, y:, z:) = point
  use <- bool.guard(z == 0, Error(Nil))
  let inverse = power(z, p - 2, p)
  let square = inverse * inverse % p
  Ok(#(x * square % p, y * { square * inverse % p } % p))
}

pub fn multiply(point: Point, number: Int, p: Int) -> Point {
  multiply_loop(point, int.to_base2(number), nowhere, p)
}

fn multiply_loop(point: Point, bits: String, sum: Point, p: Int) -> Point {
  case bits {
    "0" <> rest -> multiply_loop(point, rest, twice(sum, p), p)
    "1" <> rest -> multiply_loop(point, rest, add(twice(sum, p), point, p), p)
    _ -> sum
  }
}

fn reduced(number: Int, p: Int) -> Int {
  case number % p {
    rest if rest < 0 -> rest + p
    rest -> rest
  }
}

// for a curve whose `a` is -3
fn twice(point: Point, p: Int) -> Point {
  let Point(x:, y:, z:) = point
  let delta = z * z % p
  let gamma = y * y % p
  let beta = x * gamma % p
  let alpha = reduced(3 * { x - delta } * { x + delta }, p)
  let x = reduced(alpha * alpha - 8 * beta, p)
  Point(
    x:,
    y: reduced(alpha * { 4 * beta - x } - 8 * gamma * gamma, p),
    z: reduced({ y + z } * { y + z } - gamma - delta, p),
  )
}

pub fn add(one: Point, other: Point, p: Int) -> Point {
  use <- bool.guard(one.z == 0, other)
  use <- bool.guard(other.z == 0, one)
  let one_square = one.z * one.z % p
  let other_square = other.z * other.z % p
  let u = one.x * other_square % p
  let s = one.y * { other.z * other_square % p } % p
  let h = reduced(other.x * one_square - u, p)
  let r = reduced(other.y * { one.z * one_square % p } - s, p)
  case h, r {
    0, 0 -> twice(one, p)
    0, _ -> nowhere
    _, _ -> {
      let square = h * h % p
      let cube = h * square % p
      let v = u * square % p
      let x = reduced(r * r - cube - 2 * v, p)
      Point(
        x:,
        y: reduced(r * { v - x } - s * cube, p),
        z: h * one.z * other.z % p,
      )
    }
  }
}

fn power(base: Int, exponent: Int, modulus: Int) -> Int {
  mod_pow(base, exponent, modulus) |> decode_unsigned
}

@external(erlang, "crypto", "mod_pow")
fn mod_pow(base: Int, exponent: Int, modulus: Int) -> BitArray

@external(erlang, "binary", "decode_unsigned")
fn decode_unsigned(bytes: BitArray) -> Int
