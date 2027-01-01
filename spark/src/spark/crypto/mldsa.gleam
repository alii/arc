//// ML-DSA, FIPS 204: signatures that a quantum computer can't make up either.
//// The names in brackets are the standard's

import gleam/bit_array
import gleam/bool
import gleam/dict.{type Dict}
import gleam/int
import gleam/list
import gleam/result
import spark/crypto/lattice.{type Poly, type Twiddles, Shake128, Shake256}

const q = 8_380_417

pub type Kind {
  MlDsa44
  MlDsa65
  MlDsa87
}

type Shape {
  Shape(
    /// of the matrix (k and l)
    rows: Int,
    columns: Int,
    /// how far from 0 a secret number is at most (η)
    reach: Int,
    /// how many numbers of a challenge aren't 0 (τ)
    ones: Int,
    /// 2^this is how far from 0 a mask is at most (γ1)
    mask_bits: Int,
    /// what's too low to show in a commitment (γ2)
    low: Int,
    /// how many hints fit in a signature (ω)
    hints: Int,
    /// bytes of the digest that stands for a challenge
    digest: Int,
  )
}

fn shape(kind: Kind) -> Shape {
  case kind {
    MlDsa44 ->
      Shape(
        rows: 4,
        columns: 4,
        reach: 2,
        ones: 39,
        mask_bits: 17,
        low: 95_232,
        hints: 80,
        digest: 32,
      )
    MlDsa65 ->
      Shape(
        rows: 6,
        columns: 5,
        reach: 4,
        ones: 49,
        mask_bits: 19,
        low: 261_888,
        hints: 55,
        digest: 48,
      )
    MlDsa87 ->
      Shape(
        rows: 8,
        columns: 7,
        reach: 2,
        ones: 60,
        mask_bits: 19,
        low: 261_888,
        hints: 75,
        digest: 64,
      )
  }
}

/// a secret number of this polynomial takes so many bits
fn reach_bits(shape: Shape) -> Int {
  case shape.reach {
    2 -> 3
    _ -> 4
  }
}

/// how much a mask has to spare for the secret that it covers (β)
fn slack(shape: Shape) -> Int {
  shape.ones * shape.reach
}

pub fn public_size(kind: Kind) -> Int {
  32 + 320 * shape(kind).rows
}

pub fn private_size(kind: Kind) -> Int {
  let shape = shape(kind)
  let secrets = shape.rows + shape.columns
  128 + 32 * { reach_bits(shape) * secrets + 13 * shape.rows }
}

pub fn signature_size(kind: Kind) -> Int {
  let shape = shape(kind)
  let masked = 32 * { shape.mask_bits + 1 } * shape.columns
  shape.digest + masked + shape.hints + shape.rows
}

fn twiddles() -> Twiddles {
  lattice.twiddles(1753, q, 8)
}

fn forward(poly: Poly, tree: Twiddles) -> Poly {
  lattice.forward(poly, tree, q)
}

// 8_347_681 * 256 leaves 1
fn backward(poly: Poly, tree: Twiddles) -> Poly {
  lattice.backward(lattice.reduce(poly, q), tree, q)
  |> lattice.scale(8_347_681, q)
  |> lattice.reduce(q)
}

// ---- keys ----

/// the public key and the private one that 32 random bytes make
pub fn keys(kind: Kind, seed: BitArray) -> #(BitArray, BitArray) {
  let shape = shape(kind)
  let made =
    lattice.shake(Shake256, <<seed:bits, shape.rows, shape.columns>>, 128)
  let #(start, rest) = cut(made, 32)
  let #(secret_seed, key) = cut(rest, 64)
  let secrets =
    list.map(numbers(shape.rows + shape.columns), fn(at) {
      secret(shape, <<secret_seed:bits, at:16-little>>)
    })
  let #(one, other) = list.split(secrets, shape.columns)
  let #(high, low) = halves(shape, start, one, other)
  let public = <<start:bits, packed(high, 10):bits>>
  let private = <<
    start:bits,
    key:bits,
    lattice.shake(Shake256, public, 64):bits,
    packed(list.map(secrets, mirrored(_, shape.reach)), reach_bits(shape)):bits,
    packed(list.map(low, mirrored(_, 4096)), 13):bits,
  >>
  #(public, private)
}

/// the public key that goes with a private one. The error is for one that
/// doesn't hold together
pub fn public_of(kind: Kind, private: BitArray) -> Result(BitArray, Nil) {
  let shape = shape(kind)
  use opened <- result.try(open(kind, private))
  let reach = shape.reach
  let is_sound =
    list.all(list.flatten([opened.one, opened.other]), fn(poly) {
      list.all(poly, fn(number) { -reach <= number && number <= reach })
    })
  use <- bool.guard(!is_sound, Error(Nil))
  let #(high, low) = halves(shape, opened.start, opened.one, opened.other)
  let public = <<opened.start:bits, packed(high, 10):bits>>
  let is_whole =
    low == opened.low && lattice.shake(Shake256, public, 64) == opened.digest
  case is_whole {
    True -> Ok(public)
    False -> Error(Nil)
  }
}

type Opened {
  Opened(
    start: BitArray,
    key: BitArray,
    digest: BitArray,
    one: List(Poly),
    other: List(Poly),
    low: List(Poly),
  )
}

fn open(kind: Kind, private: BitArray) -> Result(Opened, Nil) {
  let shape = shape(kind)
  let bits = reach_bits(shape)
  let size = { shape.rows + shape.columns } * 32 * bits
  use <- bool.guard(
    bit_array.byte_size(private) != private_size(kind),
    Error(Nil),
  )
  case private {
    <<
      start:bytes-size(32),
      key:bytes-size(32),
      digest:bytes-size(64),
      secrets:bytes-size(size),
      low:bytes,
    >> -> {
      let secrets =
        unpacked(secrets, bits) |> list.map(mirrored(_, shape.reach))
      let #(one, other) = list.split(secrets, shape.columns)
      let low = unpacked(low, 13) |> list.map(mirrored(_, 4096))
      Ok(Opened(start:, key:, digest:, one:, other:, low:))
    }
    _ -> Error(Nil)
  }
}

// the matrix times one secret, plus the other. The high bits of that are public
// and the low ones aren't
fn halves(
  shape: Shape,
  start: BitArray,
  one: List(Poly),
  other: List(Poly),
) -> #(List(Poly), List(Poly)) {
  let tree = twiddles()
  let one = list.map(one, forward(_, tree))
  let sums = {
    use row, other <- list.map2(matrix(shape, start), other)
    backward(product(row, one), tree) |> lattice.add(other) |> lattice.reduce(q)
  }
  let split = list.map(sums, list.map(_, power_split))
  #(
    list.map(split, list.map(_, fn(both) { both.0 })),
    list.map(split, list.map(_, fn(both) { both.1 })),
  )
}

fn power_split(number: Int) -> #(Int, Int) {
  let low = centered(number, 8192)
  #({ number - low } / 8192, low)
}

// ---- made up from a seed ----

fn matrix(shape: Shape, start: BitArray) -> List(List(Poly)) {
  use row <- list.map(numbers(shape.rows))
  use column <- list.map(numbers(shape.columns))
  // five blocks hold 280 candidates, and nearly all of them will do
  lattice.sample(
    Shake128,
    <<start:bits, column, row>>,
    840,
    uniform(_, 256, []),
  )
}

fn uniform(bytes: BitArray, left: Int, done: Poly) -> Result(Poly, Nil) {
  case bytes {
    _ if left == 0 -> Ok(list.reverse(done))
    <<a, b, _:1, c:7, rest:bytes>> ->
      case a + b * 256 + c * 65_536 {
        number if number < q -> uniform(rest, left - 1, [number, ..done])
        _ -> uniform(rest, left, done)
      }
    _ -> Error(Nil)
  }
}

fn secret(shape: Shape, seed: BitArray) -> Poly {
  lattice.sample(Shake256, seed, 408, small(_, shape.reach, 256, []))
}

fn small(
  bytes: BitArray,
  reach: Int,
  left: Int,
  done: Poly,
) -> Result(Poly, Nil) {
  case bytes {
    _ if left <= 0 -> Ok(list.reverse(done) |> list.take(256))
    <<high:4, low:4, rest:bytes>> -> {
      let #(left, done) = small_one(low, reach, left, done)
      let #(left, done) = small_one(high, reach, left, done)
      small(rest, reach, left, done)
    }
    _ -> Error(Nil)
  }
}

fn small_one(half: Int, reach: Int, left: Int, done: Poly) -> #(Int, Poly) {
  case reach {
    2 if half < 15 -> #(left - 1, [2 - half % 5, ..done])
    4 if half < 9 -> #(left - 1, [4 - half, ..done])
    _ -> #(left, done)
  }
}

fn mask(shape: Shape, seed: BitArray, at: Int) -> Poly {
  let bits = shape.mask_bits + 1
  lattice.shake(Shake256, <<seed:bits, at:16-little>>, 32 * bits)
  |> lattice.unpack(bits)
  |> mirrored(int.bitwise_shift_left(1, shape.mask_bits))
}

// a few ones, each with a sign, in places that the digest picks
fn challenge(shape: Shape, digest: BitArray) -> Poly {
  let bytes = lattice.shake(Shake256, digest, 272)
  let places = case bytes {
    <<signs:64-little, rest:bytes>> ->
      place(rest, signs, 256 - shape.ones, dict.new())
    _ -> dict.new()
  }
  use at <- list.map(numbers(256))
  dict.get(places, at) |> result.unwrap(0)
}

// 264 bytes are enough: each step takes one with a chance of 3 in 4 or more
fn place(
  bytes: BitArray,
  signs: Int,
  at: Int,
  places: Dict(Int, Int),
) -> Dict(Int, Int) {
  case bytes {
    <<_, _:bytes>> if at == 256 -> places
    <<to, rest:bytes>> if to <= at -> {
      let before = dict.get(places, to) |> result.unwrap(0)
      let places =
        places
        |> dict.insert(at, before)
        |> dict.insert(to, 1 - 2 * { signs % 2 })
      place(rest, signs / 2, at + 1, places)
    }
    <<_, rest:bytes>> -> place(rest, signs, at, places)
    _ -> places
  }
}

// ---- signatures ----

/// the context has to be below 256 bytes. `random` is 32 bytes that keep what
/// the key does from being the same each time
pub fn sign(
  kind: Kind,
  private: BitArray,
  context: BitArray,
  message: BitArray,
  random: BitArray,
) -> Result(BitArray, Nil) {
  let shape = shape(kind)
  use opened <- result.map(open(kind, private))
  let digest = digest_of(opened.digest, context, message)
  let seed = <<opened.key:bits, random:bits, digest:bits>>
  let tree = twiddles()
  let signer =
    Signer(
      shape:,
      tree:,
      matrix: matrix(shape, opened.start),
      one: list.map(opened.one, forward(_, tree)),
      other: list.map(opened.other, forward(_, tree)),
      low: list.map(opened.low, forward(_, tree)),
      digest:,
      seed: lattice.shake(Shake256, seed, 64),
    )
  try_sign(signer, 0)
}

type Signer {
  Signer(
    shape: Shape,
    tree: Twiddles,
    matrix: List(List(Poly)),
    one: List(Poly),
    other: List(Poly),
    low: List(Poly),
    digest: BitArray,
    seed: BitArray,
  )
}

fn digest_of(
  key_digest: BitArray,
  context: BitArray,
  message: BitArray,
) -> BitArray {
  let size = bit_array.byte_size(context)
  lattice.shake(
    Shake256,
    <<key_digest:bits, 0, size, context:bits, message:bits>>,
    64,
  )
}

// most tries would say something about the key, and are thrown away
fn try_sign(signer: Signer, count: Int) -> BitArray {
  let Signer(shape:, tree:, ..) = signer
  let masks =
    list.map(numbers(shape.columns), fn(at) {
      mask(shape, signer.seed, count + at)
    })
  let hidden = list.map(masks, forward(_, tree))
  let commitments =
    list.map(signer.matrix, fn(row) { backward(product(row, hidden), tree) })
  let digest =
    challenge_digest(
      shape,
      signer.digest,
      list.map(commitments, high(_, shape)),
    )
  let challenge = forward(challenge(shape, digest), tree)
  let times = fn(polys) {
    use poly <- list.map(polys)
    backward(product([poly], [challenge]), tree) |> centered_all
  }
  let answer = list.map2(masks, times(signer.one), lattice.add)
  let rest =
    list.map2(commitments, times(signer.other), fn(one, other) {
      lattice.subtract(one, other) |> lattice.reduce(q)
    })
  let spare = slack(shape)
  let limit = int.bitwise_shift_left(1, shape.mask_bits) - spare
  let again = fn() { try_sign(signer, count + shape.columns) }
  use <- bool.lazy_guard(!within(answer, limit), again)
  let low = list.map(rest, list.map(_, fn(number) { split(number, shape).1 }))
  use <- bool.lazy_guard(!within(low, shape.low - spare), again)
  let missing = times(signer.low)
  use <- bool.lazy_guard(!within(missing, shape.low), again)
  let hints = {
    use rest, missing <- list.map2(rest, missing)
    use number, missing <- list.map2(rest, missing)
    let changes =
      split(number, shape).0
      != split(lattice.modulo(number + missing, q), shape).0
    bool.lazy_guard(changes, fn() { 1 }, fn() { 0 })
  }
  let count_of_hints = list.fold(hints, 0, fn(sum, row) { sum + int.sum(row) })
  use <- bool.lazy_guard(count_of_hints > shape.hints, again)
  let top = int.bitwise_shift_left(1, shape.mask_bits)
  <<
    digest:bits,
    packed(list.map(answer, mirrored(_, top)), shape.mask_bits + 1):bits,
    pack_hints(shape, hints):bits,
  >>
}

pub fn verify(
  kind: Kind,
  public: BitArray,
  context: BitArray,
  message: BitArray,
  signature: BitArray,
) -> Bool {
  let shape = shape(kind)
  let digest_size = shape.digest
  let bits = shape.mask_bits + 1
  let answer_size = 32 * bits * shape.columns
  let sizes_fit =
    bit_array.byte_size(public) == public_size(kind)
    && bit_array.byte_size(signature) == signature_size(kind)
  use <- bool.guard(!sizes_fit, False)
  case public, signature {
    <<start:bytes-size(32), high:bytes>>,
      <<
        digest:bytes-size(digest_size),
        answer:bytes-size(answer_size),
        hints:bytes,
      >>
    -> {
      let top = int.bitwise_shift_left(1, shape.mask_bits)
      let answer = unpacked(answer, bits) |> list.map(mirrored(_, top))
      let verified = {
        use hints <- result.map(unpack_hints(shape, hints))
        let own = {
          let tree = twiddles()
          let challenge = forward(challenge(shape, digest), tree)
          let hidden = list.map(answer, forward(_, tree))
          let high = unpacked(high, 10)
          use #(row, high), hints <- list.map2(
            list.zip(matrix(shape, start), high),
            hints,
          )
          let high = forward(lattice.scale(high, 8192, q), tree)
          lattice.subtract(
            lattice.reduce(product(row, hidden), q),
            lattice.reduce(product([high], [challenge]), q),
          )
          |> backward(tree)
          |> list.map2(hints, fn(number, hint) { hinted(number, hint, shape) })
        }
        let message_digest =
          lattice.shake(Shake256, public, 64) |> digest_of(context, message)
        challenge_digest(shape, message_digest, own) == digest
      }
      within(answer, top - slack(shape)) && result.unwrap(verified, False)
    }
    _, _ -> False
  }
}

fn challenge_digest(
  shape: Shape,
  message_digest: BitArray,
  commitment: List(Poly),
) -> BitArray {
  let bits = case shape.low {
    95_232 -> 6
    _ -> 4
  }
  let data = <<message_digest:bits, packed(commitment, bits):bits>>
  lattice.shake(Shake256, data, shape.digest)
}

// ---- numbers ----

fn numbers(count: Int) -> List(Int) {
  int.range(from: count - 1, to: -1, with: [], run: list.prepend)
}

// a row of the matrix times a column
fn product(row: List(Poly), column: List(Poly)) -> Poly {
  case row, column {
    [one], [other] -> multiply(one, other)
    [one, ..row], [other, ..column] ->
      add_product(one, other, product(row, column))
    _, _ -> []
  }
}

fn multiply(one: Poly, other: Poly) -> Poly {
  case one, other {
    [a, ..one], [b, ..other] -> [a * b, ..multiply(one, other)]
    _, _ -> []
  }
}

fn add_product(one: Poly, other: Poly, sum: Poly) -> Poly {
  case one, other, sum {
    [a, ..one], [b, ..other], [c, ..sum] -> [
      a * b + c,
      ..add_product(one, other, sum)
    ]
    _, _, _ -> []
  }
}

// from just above -size / 2 to size / 2
fn centered(number: Int, size: Int) -> Int {
  case number % size {
    left if left * 2 > size -> left - size
    left -> left
  }
}

fn centered_all(poly: Poly) -> Poly {
  list.map(poly, centered(_, q))
}

fn mirrored(poly: Poly, top: Int) -> Poly {
  list.map(poly, fn(number) { top - number })
}

fn within(polys: List(Poly), limit: Int) -> Bool {
  use poly <- list.all(polys)
  use number <- list.all(poly)
  number < limit && number > -limit
}

// the high part of a number and the low one (Decompose)
fn split(number: Int, shape: Shape) -> #(Int, Int) {
  let step = shape.low * 2
  let low = centered(number, step)
  case number - low {
    high if high == q - 1 -> #(0, low - 1)
    high -> #(high / step, low)
  }
}

fn high(poly: Poly, shape: Shape) -> Poly {
  list.map(poly, fn(number) { split(number, shape).0 })
}

// what the high part was before something small was left out
fn hinted(number: Int, hint: Int, shape: Shape) -> Int {
  let count = { q - 1 } / { shape.low * 2 }
  let #(high, low) = split(number, shape)
  case hint {
    0 -> high
    _ if low > 0 -> { high + 1 } % count
    _ -> { high + count - 1 } % count
  }
}

// ---- as bytes ----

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

// the places of the ones, and after them how many there were up to the end of
// each row
fn pack_hints(shape: Shape, hints: List(Poly)) -> BitArray {
  let #(places, ends) = {
    use #(places, ends), row <- list.fold(hints, #(<<>>, <<>>))
    let places = {
      use places, hint, at <- list.index_fold(row, places)
      case hint {
        0 -> places
        _ -> <<places:bits, at>>
      }
    }
    #(places, <<ends:bits, { bit_array.byte_size(places) }>>)
  }
  let free = shape.hints - bit_array.byte_size(places)
  <<places:bits, 0:size({ free * 8 }), ends:bits>>
}

// there's only one way to write hints, and the error is for any other
fn unpack_hints(shape: Shape, bytes: BitArray) -> Result(List(Poly), Nil) {
  let #(places, ends) = cut(bytes, shape.hints)
  unpack_rows(places, ends, 0, [])
}

fn unpack_rows(
  places: BitArray,
  ends: BitArray,
  from: Int,
  done: List(Poly),
) -> Result(List(Poly), Nil) {
  case ends {
    <<>> -> {
      let free = bit_array.bit_size(places)
      case places {
        <<0:size(free)>> -> Ok(list.reverse(done))
        _ -> Error(Nil)
      }
    }
    <<end, ends:bytes>> -> {
      let size = end - from
      use <- bool.guard(
        size < 0 || size > bit_array.byte_size(places),
        Error(Nil),
      )
      let #(own, places) = cut(places, size)
      use row <- result.try(unpack_row(own, 0))
      unpack_rows(places, ends, end, [row, ..done])
    }
    _ -> Error(Nil)
  }
}

fn unpack_row(places: BitArray, from: Int) -> Result(Poly, Nil) {
  case places {
    <<>> -> Ok(list.repeat(0, 256 - from))
    <<place, places:bytes>> if place >= from -> {
      use rest <- result.map(unpack_row(places, place + 1))
      list.append(list.repeat(0, place - from), [1, ..rest])
    }
    _ -> Error(Nil)
  }
}
