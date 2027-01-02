//// ML-KEM, FIPS 203: how two agree on a secret that a quantum computer can't
//// work out either. One makes a secret and hides it so that only the other's
//// private key finds it again

import gleam/bit_array
import gleam/bool
import gleam/int
import gleam/list
import gleam/result
import spark/crypto/digest
import spark/crypto/lattice.{
  type Poly, type Twiddles, End, Shake128, Shake256, Twiddle,
}

const q = 3329

pub type Kind {
  MlKem512
  MlKem768
  MlKem1024
}

type Shape {
  Shape(
    /// polynomials in a secret (k)
    rank: Int,
    /// how far from 0 the numbers of a secret are at most (η1)
    reach: Int,
    /// bits that are left of a hidden number, and of one that holds the message
    /// (du and dv)
    bits: Int,
    message_bits: Int,
  )
}

// how far from 0 the other made-up numbers are at most (η2)
const noise = 2

fn shape(kind: Kind) -> Shape {
  case kind {
    MlKem512 -> Shape(rank: 2, reach: 3, bits: 10, message_bits: 4)
    MlKem768 -> Shape(rank: 3, reach: 2, bits: 10, message_bits: 4)
    MlKem1024 -> Shape(rank: 4, reach: 2, bits: 11, message_bits: 5)
  }
}

pub fn public_size(kind: Kind) -> Int {
  384 * shape(kind).rank + 32
}

pub fn private_size(kind: Kind) -> Int {
  768 * shape(kind).rank + 96
}

fn hidden_size(kind: Kind) -> Int {
  let shape = shape(kind)
  32 * { shape.bits * shape.rank + shape.message_bits }
}

// ---- keys ----

/// the public key and the private one that 64 random bytes make
pub fn keys(kind: Kind, seed: BitArray) -> #(BitArray, BitArray) {
  let shape = shape(kind)
  let #(start, spare) = cut(seed, 32)
  let #(start, secret_seed) =
    cut(hash("sha3-512", <<start:bits, shape.rank>>), 32)
  let tree = twiddles()
  let secret =
    made(shape.rank, secret_seed, 0, shape.reach) |> list.map(forward(_, tree))
  let errors =
    made(shape.rank, secret_seed, shape.rank, shape.reach)
    |> list.map(forward(_, tree))
  let places = places(tree)
  let sums = {
    use row, error <- list.map2(matrix(shape, start), errors)
    product(row, secret, places) |> lattice.add(error) |> lattice.reduce(q)
  }
  let public = <<packed(sums, 12):bits, start:bits>>
  let private = <<
    packed(secret, 12):bits,
    public:bits,
    hash("sha3-256", public):bits,
    spare:bits,
  >>
  #(public, private)
}

/// the public key that's part of a private one. The error is for one that
/// doesn't hold together
pub fn public_of(kind: Kind, private: BitArray) -> Result(BitArray, Nil) {
  use opened <- result.try(open(kind, private))
  let is_sound =
    list.all(unpacked(opened.secret, 12), is_below)
    && is_public(kind, opened.public)
    && hash("sha3-256", opened.public) == opened.digest
  case is_sound {
    True -> Ok(opened.public)
    False -> Error(Nil)
  }
}

/// whether this can be a public key
pub fn is_public(kind: Kind, public: BitArray) -> Bool {
  let size = public_size(kind)
  use <- bool.guard(bit_array.byte_size(public) != size, False)
  let #(sums, _) = cut(public, size - 32)
  list.all(unpacked(sums, 12), is_below)
}

fn is_below(poly: Poly) -> Bool {
  list.all(poly, fn(number) { number < q })
}

type Opened {
  Opened(secret: BitArray, public: BitArray, digest: BitArray, spare: BitArray)
}

fn open(kind: Kind, private: BitArray) -> Result(Opened, Nil) {
  let size = 384 * shape(kind).rank
  let public_size = public_size(kind)
  case private {
    <<
      secret:bytes-size(size),
      public:bytes-size(public_size),
      digest:bytes-size(32),
      spare:bytes-size(32),
    >> -> Ok(Opened(secret:, public:, digest:, spare:))
    _ -> Error(Nil)
  }
}

// ---- secrets ----

/// a secret that 32 random bytes make, and that secret hidden
pub fn encapsulate(
  kind: Kind,
  public: BitArray,
  random: BitArray,
) -> #(BitArray, BitArray) {
  let made = hash("sha3-512", <<random:bits, hash("sha3-256", public):bits>>)
  let #(secret, seed) = cut(made, 32)
  #(hide(shape(kind), public, random, seed), secret)
}

/// the secret again. What wasn't hidden for this key gives one that nobody knows
pub fn decapsulate(
  kind: Kind,
  private: BitArray,
  hidden: BitArray,
) -> Result(BitArray, Nil) {
  let shape = shape(kind)
  use opened <- result.try(open(kind, private))
  use <- bool.guard(
    bit_array.byte_size(hidden) != hidden_size(kind),
    Error(Nil),
  )
  let message = find(shape, opened.secret, hidden)
  let made = hash("sha3-512", <<message:bits, opened.digest:bits>>)
  let #(secret, seed) = cut(made, 32)
  let other = lattice.shake(Shake256, <<opened.spare:bits, hidden:bits>>, 32)
  // both are worked out, and compared in the same time whatever they are
  Ok(case hash_equals(hide(shape, opened.public, message, seed), hidden) {
    True -> secret
    False -> other
  })
}

@external(erlang, "crypto", "hash_equals")
fn hash_equals(one: BitArray, other: BitArray) -> Bool

fn hide(
  shape: Shape,
  public: BitArray,
  message: BitArray,
  seed: BitArray,
) -> BitArray {
  let #(sums, start) = cut(public, 384 * shape.rank)
  let tree = twiddles()
  let places = places(tree)
  let secret =
    made(shape.rank, seed, 0, shape.reach) |> list.map(forward(_, tree))
  let errors = made(shape.rank, seed, shape.rank, noise)
  let hidden = {
    use column, error <- list.map2(list.transpose(matrix(shape, start)), errors)
    product(column, secret, places)
    |> backward(tree)
    |> lattice.add(error)
    |> squeezed(shape.bits)
  }
  let covered =
    product(unpacked(sums, 12), secret, places)
    |> backward(tree)
    |> lattice.add(noise_at(seed, 2 * shape.rank, noise))
    |> lattice.add(widened(lattice.unpack(message, 1), 1))
    |> squeezed(shape.message_bits)
  <<
    packed(hidden, shape.bits):bits,
    lattice.pack(covered, shape.message_bits):bits,
  >>
}

fn find(shape: Shape, secret: BitArray, hidden: BitArray) -> BitArray {
  let #(hidden, covered) = cut(hidden, 32 * shape.bits * shape.rank)
  let tree = twiddles()
  let hidden =
    list.map(unpacked(hidden, shape.bits), fn(poly) {
      widened(poly, shape.bits) |> forward(tree)
    })
  let cover =
    product(unpacked(secret, 12), hidden, places(tree)) |> backward(tree)
  lattice.unpack(covered, shape.message_bits)
  |> widened(shape.message_bits)
  |> lattice.subtract(cover)
  |> squeezed(1)
  |> lattice.pack(1)
}

// ---- polynomials ----

fn twiddles() -> Twiddles {
  lattice.twiddles(17, q, 7)
}

fn forward(poly: Poly, tree: Twiddles) -> Poly {
  lattice.forward(poly, tree, q) |> lattice.reduce(q)
}

// 3303 * 128 leaves 1
fn backward(poly: Poly, tree: Twiddles) -> Poly {
  lattice.backward(poly, tree, q)
  |> lattice.scale(3303, q)
}

// `forward` stops at pairs. Each stands for what's left of a polynomial by
// x^2 - one of these
fn places(tree: Twiddles) -> List(Int) {
  case tree {
    Twiddle(forward: place, low: End, ..) -> [place, -place]
    Twiddle(low:, high:, ..) -> list.append(places(low), places(high))
    End -> []
  }
}

// a row of the matrix times a column
fn product(row: List(Poly), column: List(Poly), places: List(Int)) -> Poly {
  let products =
    list.map2(row, column, fn(one, other) { multiply(one, other, places) })
  case products {
    [first, ..rest] -> list.fold(rest, first, lattice.add) |> lattice.reduce(q)
    [] -> []
  }
}

fn multiply(one: Poly, other: Poly, places: List(Int)) -> Poly {
  case one, other, places {
    [a, b, ..one], [c, d, ..other], [place, ..places] -> [
      a * c + b * d % q * place,
      a * d + b * c,
      ..multiply(one, other, places)
    ]
    _, _, _ -> []
  }
}

// each number with only so many bits, and back to about what it was
fn squeezed(poly: Poly, bits: Int) -> Poly {
  let size = int.bitwise_shift_left(1, bits)
  use number <- list.map(poly)
  { lattice.modulo(number, q) * size + 1664 } / q % size
}

fn widened(poly: Poly, bits: Int) -> Poly {
  let size = int.bitwise_shift_left(1, bits)
  use number <- list.map(poly)
  { number * q + size / 2 } / size
}

// ---- made up from a seed ----

fn matrix(shape: Shape, start: BitArray) -> List(List(Poly)) {
  use row <- list.map(numbers(shape.rank))
  use column <- list.map(numbers(shape.rank))
  lattice.sample(
    Shake128,
    <<start:bits, column, row>>,
    672,
    uniform(_, 256, []),
  )
}

fn uniform(bytes: BitArray, left: Int, done: Poly) -> Result(Poly, Nil) {
  case bytes {
    _ if left <= 0 -> Ok(list.reverse(done) |> list.take(256))
    <<a, high:4, low:4, c, rest:bytes>> -> {
      let #(left, done) = uniform_one(a + low * 256, left, done)
      let #(left, done) = uniform_one(high + c * 16, left, done)
      uniform(rest, left, done)
    }
    _ -> Error(Nil)
  }
}

fn uniform_one(number: Int, left: Int, done: Poly) -> #(Int, Poly) {
  case number < q {
    True -> #(left - 1, [number, ..done])
    False -> #(left, done)
  }
}

fn made(count: Int, seed: BitArray, from: Int, reach: Int) -> List(Poly) {
  use at <- list.map(numbers(count))
  noise_at(seed, from + at, reach)
}

// how many of some bits are 1, less how many of some others
fn noise_at(seed: BitArray, at: Int, reach: Int) -> Poly {
  let size = int.bitwise_shift_left(1, reach)
  lattice.shake(Shake256, <<seed:bits, at>>, 64 * reach)
  |> lattice.unpack(2 * reach)
  |> list.map(fn(bits) { ones(bits % size) - ones(bits / size) })
}

fn ones(bits: Int) -> Int {
  case bits {
    0 -> 0
    1 | 2 | 4 -> 1
    3 | 5 | 6 -> 2
    _ -> 3
  }
}

fn hash(name: String, data: BitArray) -> BitArray {
  let assert Ok(algorithm) = digest.algorithm(name)
  digest.hash(algorithm, data)
}

// ---- as bytes ----

fn numbers(count: Int) -> List(Int) {
  int.range(from: count - 1, to: -1, with: [], run: list.prepend)
}

fn cut(bytes: BitArray, at: Int) -> #(BitArray, BitArray) {
  case bytes {
    <<start:bytes-size(at), rest:bytes>> -> #(start, rest)
    _ -> #(bytes, <<>>)
  }
}

fn packed(polys: List(Poly), bits: Int) -> BitArray {
  list.map(polys, lattice.pack(_, bits)) |> bit_array.concat
}

fn unpacked(bytes: BitArray, bits: Int) -> List(Poly) {
  lattice.pieces(bytes, 32 * bits) |> list.map(lattice.unpack(_, bits))
}
