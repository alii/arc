//// what ML-KEM and ML-DSA have in common: polynomials of 256 numbers below a
//// prime, lowest power first, and a quick way to multiply them

import gleam/bit_array
import gleam/int
import gleam/list

pub type Poly =
  List(Int)

/// the numbers that `forward` multiplies by, in the order that it needs them,
/// and what undoes each
pub type Twiddles {
  Twiddle(forward: Int, backward: Int, low: Twiddles, high: Twiddles)
  End
}

/// halves a polynomial so many times. `root` to the power of 2^(levels + 1) is 1
pub fn twiddles(root: Int, q: Int, levels: Int) -> Twiddles {
  let half = int.bitwise_shift_left(1, levels - 1)
  make_twiddles(root, q, half, half, levels)
}

fn make_twiddles(
  root: Int,
  q: Int,
  half: Int,
  exponent: Int,
  levels: Int,
) -> Twiddles {
  case levels {
    0 -> End
    _ ->
      Twiddle(
        forward: power(root, exponent, q, 1),
        backward: power(root, half * 4 - exponent, q, 1),
        low: make_twiddles(root, q, half, exponent / 2, levels - 1),
        high: make_twiddles(root, q, half, exponent / 2 + half, levels - 1),
      )
  }
}

fn power(base: Int, exponent: Int, q: Int, done: Int) -> Int {
  case exponent {
    0 -> done
    _ if exponent % 2 == 1 ->
      power(base * base % q, exponent / 2, q, done * base % q)
    _ -> power(base * base % q, exponent / 2, q, done)
  }
}

/// to what polynomials can be multiplied as, piece by piece (the
/// number-theoretic transform). The numbers can come out above q or below 0
pub fn forward(poly: Poly, tree: Twiddles, q: Int) -> Poly {
  forward_loop(poly, 256, tree, q, [])
}

fn forward_loop(
  poly: Poly,
  size: Int,
  tree: Twiddles,
  q: Int,
  after: Poly,
) -> Poly {
  case tree {
    End -> list.append(poly, after)
    Twiddle(forward: factor, low:, high:, ..) -> {
      let half = size / 2
      let #(one, other) = list.split(poly, half)
      let other = scale(other, factor, q)
      let after = forward_loop(subtract(one, other), half, high, q, after)
      forward_loop(add(one, other), half, low, q, after)
    }
  }
}

/// back again, but each number is 2^levels times as much
pub fn backward(poly: Poly, tree: Twiddles, q: Int) -> Poly {
  backward_loop(poly, 256, tree, q)
}

fn backward_loop(poly: Poly, size: Int, tree: Twiddles, q: Int) -> Poly {
  case tree {
    End -> poly
    Twiddle(backward: factor, low:, high:, ..) -> {
      let half = size / 2
      let #(one, other) = list.split(poly, half)
      let one = backward_loop(one, half, low, q)
      let other = backward_loop(other, half, high, q)
      let differences = scale(subtract(one, other), factor, q)
      list.append(add(one, other), differences)
    }
  }
}

pub fn add(one: Poly, other: Poly) -> Poly {
  case one, other {
    [a, ..one], [b, ..other] -> [a + b, ..add(one, other)]
    _, _ -> []
  }
}

pub fn subtract(one: Poly, other: Poly) -> Poly {
  case one, other {
    [a, ..one], [b, ..other] -> [a - b, ..subtract(one, other)]
    _, _ -> []
  }
}

pub fn scale(poly: Poly, factor: Int, q: Int) -> Poly {
  case poly {
    [number, ..rest] -> [number * factor % q, ..scale(rest, factor, q)]
    [] -> []
  }
}

/// the numbers from 0 up to q
pub fn reduce(poly: Poly, q: Int) -> Poly {
  case poly {
    [number, ..rest] -> [modulo(number, q), ..reduce(rest, q)]
    [] -> []
  }
}

pub fn modulo(number: Int, q: Int) -> Int {
  case number % q {
    left if left < 0 -> left + q
    left -> left
  }
}

// ---- as bytes ----

/// the numbers with so many bits each, lowest bit first
pub fn pack(poly: Poly, bits: Int) -> BitArray {
  let packed =
    list.fold(list.reverse(poly), <<>>, fn(done, number) {
      <<done:bits, number:size(bits)>>
    })
  turned(packed)
}

pub fn unpack(bytes: BitArray, bits: Int) -> Poly {
  unpack_loop(turned(bytes), bits, [])
}

fn unpack_loop(bytes: BitArray, bits: Int, done: Poly) -> Poly {
  case bytes {
    <<number:size(bits), rest:bits>> ->
      unpack_loop(rest, bits, [number, ..done])
    _ -> done
  }
}

// the last byte first
fn turned(bytes: BitArray) -> BitArray {
  <<decode_unsigned(bytes, Little):size({ bit_array.bit_size(bytes) })>>
}

type Endianness {
  Little
}

@external(erlang, "binary", "decode_unsigned")
fn decode_unsigned(bytes: BitArray, endianness: Endianness) -> Int

/// bytes cut into pieces of a size
pub fn pieces(bytes: BitArray, size: Int) -> List(BitArray) {
  case bytes {
    <<piece:bytes-size(size), rest:bytes>> -> [piece, ..pieces(rest, size)]
    _ -> []
  }
}

// ---- made up from a seed ----

pub type Shake {
  Shake128
  Shake256
}

pub fn shake(kind: Shake, data: BitArray, size: Int) -> BitArray {
  hash_xof(kind, data, size * 8)
}

@external(erlang, "crypto", "hash_xof")
fn hash_xof(kind: Shake, data: BitArray, bits: Int) -> BitArray

/// a polynomial that `read` makes out of as many bytes as it takes. It gives an
/// error when there weren't enough
pub fn sample(
  kind: Shake,
  seed: BitArray,
  size: Int,
  read: fn(BitArray) -> Result(Poly, Nil),
) -> Poly {
  case read(shake(kind, seed, size)) {
    Ok(poly) -> poly
    Error(Nil) -> sample(kind, seed, size * 2, read)
  }
}
