//// SLH-DSA, FIPS 205: signatures that rest on nothing but a hash. A signature
//// opens part of a tree of secrets, whose root a tree above it signs, and so on
//// up to the public key

import gleam/bit_array
import gleam/bool
import gleam/int
import gleam/list

pub type Kind {
  Kind(family: Family, strength: Int, speed: Speed)
}

pub type Family {
  Sha2
  Shake
}

pub type Speed {
  /// signatures that are small
  Small
  /// or quick to make
  Fast
}

type Shape {
  Shape(
    family: Family,
    /// bytes of a hash (n)
    size: Int,
    /// how many trees are above each other, and how high each is (d and h')
    layers: Int,
    height: Int,
    /// how many trees of secrets there are, and how high each is (k and a)
    forests: Int,
    forest_height: Int,
  )
}

fn shape(kind: Kind) -> Shape {
  let Kind(family:, strength:, speed:) = kind
  let size = strength / 8
  let #(layers, height, forests, forest_height) = case strength, speed {
    128, Small -> #(7, 9, 14, 12)
    128, Fast -> #(22, 3, 33, 6)
    192, Small -> #(7, 9, 17, 14)
    192, Fast -> #(22, 3, 33, 8)
    _, Small -> #(8, 8, 22, 14)
    _, Fast -> #(17, 4, 35, 9)
  }
  Shape(family:, size:, layers:, height:, forests:, forest_height:)
}

pub fn public_size(kind: Kind) -> Int {
  kind.strength / 4
}

pub fn private_size(kind: Kind) -> Int {
  kind.strength / 2
}

pub fn signature_size(kind: Kind) -> Int {
  let shape = shape(kind)
  let forest = shape.forests * { shape.forest_height + 1 }
  let trees = shape.layers * { chains(shape) + shape.height }
  { 1 + forest + trees } * shape.size
}

// how many parts a hash is signed in: a half byte each, and three that add up
// the others
fn chains(shape: Shape) -> Int {
  2 * shape.size + 3
}

// ---- keys ----

/// the public key and the private one, from as many random bytes as three
/// hashes have
pub fn keys(kind: Kind, random: BitArray) -> #(BitArray, BitArray) {
  let shape = shape(kind)
  let #(secret, rest) = cut(random, shape.size)
  let #(mixer, seed) = cut(rest, shape.size)
  let signer = Signer(shape:, seed:, secret:)
  let #(root, _) = signing_tree(signer, shape.layers - 1, 0, -1)
  let public = <<seed:bits, root:bits>>
  #(public, <<secret:bits, mixer:bits, public:bits>>)
}

pub fn public_of(kind: Kind, private: BitArray) -> Result(BitArray, Nil) {
  let size = public_size(kind)
  case private {
    <<_:bytes-size(size), public:bytes-size(size)>> -> Ok(public)
    _ -> Error(Nil)
  }
}

// ---- hashes ----

type Sha {
  Sha256
  Sha512
}

@external(erlang, "crypto", "hash")
fn sha(kind: Sha, data: BitArray) -> BitArray

@external(erlang, "crypto", "mac")
fn mac(kind: MacKind, hash: Sha, key: BitArray, data: BitArray) -> BitArray

type MacKind {
  Hmac
}

type Xof {
  Shake256
}

@external(erlang, "crypto", "hash_xof")
fn hash_xof(kind: Xof, data: BitArray, bits: Int) -> BitArray

fn shake(data: BitArray, size: Int) -> BitArray {
  hash_xof(Shake256, data, size * 8)
}

/// what a hash is for, so that no two are ever over the same bytes
type Use {
  Chain
  ChainEnds
  Branch
  SecretBranch
  SecretRoots
  ChainSecret
  ForestSecret
}

fn use_number(use_: Use) -> Int {
  case use_ {
    Chain -> 0
    ChainEnds -> 1
    Branch -> 2
    SecretBranch -> 3
    SecretRoots -> 4
    ChainSecret -> 5
    ForestSecret -> 6
  }
}

/// what every hash of a tree for one use starts with
type Start {
  Start(
    shape: Shape,
    /// for one value, and for more than one
    short: BitArray,
    long: BitArray,
  )
}

fn start(signer: Signer, layer: Int, tree: Int, use_: Use) -> Start {
  let Signer(shape:, seed:, ..) = signer
  let number = use_number(use_)
  case shape.family {
    Shake -> {
      let start = <<seed:bits, layer:32, tree:96, number:32>>
      Start(shape:, short: start, long: start)
    }
    Sha2 -> {
      let free = { 64 - shape.size } * 8
      let short = <<seed:bits, 0:size(free), layer, tree:64, number>>
      let long = case shape.size {
        16 -> short
        _ -> <<seed:bits, 0:size({ free + 512 }), layer, tree:64, number>>
      }
      Start(shape:, short:, long:)
    }
  }
}

fn hash_one(start: Start, a: Int, b: Int, c: Int, data: BitArray) -> BitArray {
  let data = <<start.short:bits, a:32, b:32, c:32, data:bits>>
  short_hash(start.shape, data)
}

fn short_hash(shape: Shape, data: BitArray) -> BitArray {
  case shape.family {
    Shake -> shake(data, shape.size)
    Sha2 -> part(sha(Sha256, data), 0, shape.size)
  }
}

fn hash_more(start: Start, a: Int, b: Int, c: Int, data: BitArray) -> BitArray {
  let data = <<start.long:bits, a:32, b:32, c:32, data:bits>>
  case start.shape {
    Shape(family: Shake, size:, ..) -> shake(data, size)
    Shape(size: 16, ..) -> part(sha(Sha256, data), 0, 16)
    Shape(size:, ..) -> part(sha(Sha512, data), 0, size)
  }
}

@external(erlang, "binary", "part")
fn part(bytes: BitArray, from: Int, size: Int) -> BitArray

// ---- chains ----

// hashes a value over and over, as the numbers from `from` up to `to` say
fn follow(
  shape: Shape,
  start: BitArray,
  from: Int,
  to: Int,
  value: BitArray,
) -> BitArray {
  case from >= to {
    True -> value
    False -> {
      let next = short_hash(shape, <<start:bits, from:32, value:bits>>)
      follow(shape, start, from + 1, to, next)
    }
  }
}

// the half bytes of a hash, and then what they all lack to 15, added up
fn steps(hash: BitArray) -> List(Int) {
  let halves = groups(hash, 4, [])
  let missing = list.fold(halves, 0, fn(sum, half) { sum + 15 - half })
  list.append(halves, [missing / 256, missing / 16 % 16, missing % 16])
}

// so many bits at a time
fn groups(bytes: BitArray, bits: Int, done: List(Int)) -> List(Int) {
  case bytes {
    <<group:size(bits), rest:bits>> -> groups(rest, bits, [group, ..done])
    _ -> list.reverse(done)
  }
}

// what's at each chain's place. `run` gets the number of the chain, what its
// hashes start with and the one of its steps
fn each_chain(
  starts: Start,
  pair: Int,
  steps: List(Int),
  run: fn(Int, BitArray, Int) -> BitArray,
) -> BitArray {
  use done, step, at <- list.index_fold(steps, <<>>)
  <<done:bits, run(at, <<starts.short:bits, pair:32, at:32>>, step):bits>>
}

// ---- the trees that sign ----

type Signer {
  Signer(shape: Shape, seed: BitArray, secret: BitArray)
}

// signs a hash with one of a tree's pairs of keys, by following each chain as
// far as the hash says
fn sign_hash(
  signer: Signer,
  layer: Int,
  tree: Int,
  pair: Int,
  hash: BitArray,
) -> BitArray {
  let secrets = start(signer, layer, tree, ChainSecret)
  use at, start, step <- each_chain(
    start(signer, layer, tree, Chain),
    pair,
    steps(hash),
  )
  hash_one(secrets, pair, at, 0, signer.secret)
  |> follow(signer.shape, start, 0, step, _)
}

// the public key that the signature was made with, if it's for this hash
fn hash_signer(
  signer: Signer,
  layer: Int,
  tree: Int,
  pair: Int,
  hash: BitArray,
  signature: BitArray,
) -> BitArray {
  let size = signer.shape.size
  let ends = {
    use at, start, step <- each_chain(
      start(signer, layer, tree, Chain),
      pair,
      steps(hash),
    )
    follow(signer.shape, start, step, 15, part(signature, at * size, size))
  }
  hash_more(start(signer, layer, tree, ChainEnds), pair, 0, 0, ends)
}

// the root of a tree of public keys, and what's needed besides `wanted` to get
// to it from there
fn signing_tree(
  signer: Signer,
  layer: Int,
  tree: Int,
  wanted: Int,
) -> #(BitArray, BitArray) {
  let shape = signer.shape
  let secrets = start(signer, layer, tree, ChainSecret)
  let chain = start(signer, layer, tree, Chain)
  let ends = start(signer, layer, tree, ChainEnds)
  let all = list.repeat(15, chains(shape))
  let leaf = fn(pair) {
    let values = {
      use at, start, step <- each_chain(chain, pair, all)
      hash_one(secrets, pair, at, 0, signer.secret)
      |> follow(shape, start, 0, step, _)
    }
    hash_more(ends, pair, 0, 0, values)
  }
  let branches = start(signer, layer, tree, Branch)
  grow(branches, 0, 0, shape.height, wanted, leaf)
}

fn grow(
  branches: Start,
  pair: Int,
  at: Int,
  height: Int,
  wanted: Int,
  leaf: fn(Int) -> BitArray,
) -> #(BitArray, BitArray) {
  use <- bool.lazy_guard(height == 0, fn() { #(leaf(at), <<>>) })
  let #(left, left_path) =
    grow(branches, pair, at * 2, height - 1, wanted, leaf)
  let #(right, right_path) =
    grow(branches, pair, at * 2 + 1, height - 1, wanted, leaf)
  let node = hash_more(branches, pair, height, at, <<left:bits, right:bits>>)
  let size = int.bitwise_shift_left(1, height)
  let path = case wanted - at * size {
    from if from < 0 || from >= size -> <<>>
    from if from * 2 < size -> <<left_path:bits, right:bits>>
    _ -> <<right_path:bits, left:bits>>
  }
  #(node, path)
}

// up from one value with the others that `grow` gave
fn climb(
  branches: Start,
  pair: Int,
  at: Int,
  height: Int,
  value: BitArray,
  path: BitArray,
) -> BitArray {
  let size = branches.shape.size
  case path {
    <<other:bytes-size(size), path:bytes>> -> {
      let both = case at % 2 {
        0 -> <<value:bits, other:bits>>
        _ -> <<other:bits, value:bits>>
      }
      hash_more(branches, pair, height, at / 2, both)
      |> climb(branches, pair, at / 2, height + 1, _, path)
    }
    _ -> value
  }
}

// each tree signs the root of the one below it
fn sign_up(
  signer: Signer,
  layer: Int,
  tree: Int,
  pair: Int,
  hash: BitArray,
) -> BitArray {
  let shape = signer.shape
  use <- bool.guard(layer == shape.layers, <<>>)
  let signature = sign_hash(signer, layer, tree, pair, hash)
  let #(root, path) = signing_tree(signer, layer, tree, pair)
  let pairs = int.bitwise_shift_left(1, shape.height)
  let rest = sign_up(signer, layer + 1, tree / pairs, tree % pairs, root)
  <<signature:bits, path:bits, rest:bits>>
}

fn check_up(
  signer: Signer,
  layer: Int,
  tree: Int,
  pair: Int,
  hash: BitArray,
  signature: BitArray,
) -> BitArray {
  let shape = signer.shape
  let own = chains(shape) * shape.size
  let path = shape.height * shape.size
  case signature {
    <<own:bytes-size(own), path:bytes-size(path), rest:bytes>> -> {
      let pairs = int.bitwise_shift_left(1, shape.height)
      hash_signer(signer, layer, tree, pair, hash, own)
      |> climb(start(signer, layer, tree, Branch), 0, pair, 1, _, path)
      |> check_up(signer, layer + 1, tree / pairs, tree % pairs, _, rest)
    }
    _ -> hash
  }
}

// ---- the secrets that a message opens ----

// opens one secret in each tree, and gives the hash of all the roots
fn open_secrets(signer: Signer, place: Place) -> #(BitArray, BitArray) {
  let shape = signer.shape
  let Place(picks:, tree:, pair:) = place
  let secrets = start(signer, 0, tree, ForestSecret)
  let branches = start(signer, 0, tree, SecretBranch)
  let count = int.bitwise_shift_left(1, shape.forest_height)
  let secret = fn(at) { hash_one(secrets, pair, 0, at, signer.secret) }
  let leaf = fn(at) { hash_one(branches, pair, 0, at, secret(at)) }
  let #(signature, roots) = {
    use #(signature, roots), pick, at <- list.index_fold(picks, #(<<>>, <<>>))
    let wanted = at * count + pick
    let #(root, path) =
      grow(branches, pair, at, shape.forest_height, wanted, leaf)
    #(<<signature:bits, secret(wanted):bits, path:bits>>, <<
      roots:bits,
      root:bits,
    >>)
  }
  #(signature, secret_roots(signer, place, roots))
}

fn check_secrets(
  signer: Signer,
  place: Place,
  signature: BitArray,
) -> BitArray {
  let shape = signer.shape
  let Place(picks:, tree:, pair:) = place
  let branches = start(signer, 0, tree, SecretBranch)
  let count = int.bitwise_shift_left(1, shape.forest_height)
  let path_size = shape.forest_height * shape.size
  let size = shape.size + path_size
  let roots = {
    use roots, pick, at <- list.index_fold(picks, <<>>)
    let wanted = at * count + pick
    let secret = part(signature, at * size, shape.size)
    let path = part(signature, at * size + shape.size, path_size)
    let root =
      hash_one(branches, pair, 0, wanted, secret)
      |> climb(branches, pair, wanted, 1, _, path)
    <<roots:bits, root:bits>>
  }
  secret_roots(signer, place, roots)
}

fn secret_roots(signer: Signer, place: Place, roots: BitArray) -> BitArray {
  let start = start(signer, 0, place.tree, SecretRoots)
  hash_more(start, place.pair, 0, 0, roots)
}

// ---- signatures ----

/// where a message's digest says to sign it
type Place {
  Place(picks: List(Int), tree: Int, pair: Int)
}

fn place(
  shape: Shape,
  salt: BitArray,
  public: BitArray,
  message: BitArray,
) -> Place {
  let picks_size = { shape.forests * shape.forest_height + 7 } / 8
  let tree_bits = shape.height * { shape.layers - 1 }
  let tree_size = { tree_bits + 7 } / 8
  let pair_size = { shape.height + 7 } / 8
  let size = picks_size + tree_size + pair_size
  let digest = case shape.family {
    Shake -> shake(<<salt:bits, public:bits, message:bits>>, size)
    Sha2 -> {
      let kind = wide(shape)
      let #(seed, _) = cut(public, shape.size)
      let inner = sha(kind, <<salt:bits, public:bits, message:bits>>)
      let start = <<salt:bits, seed:bits, inner:bits>>
      part(stretched(kind, start, size, 0, <<>>), 0, size)
    }
  }
  let #(picks, rest) = cut(digest, picks_size)
  let #(tree, pair) = cut(rest, tree_size)
  Place(
    picks: groups(picks, shape.forest_height, []) |> list.take(shape.forests),
    tree: low_bits(tree, tree_bits),
    pair: low_bits(pair, shape.height),
  )
}

fn wide(shape: Shape) -> Sha {
  case shape.size {
    16 -> Sha256
    _ -> Sha512
  }
}

// as many bytes as it takes (MGF1)
fn stretched(
  kind: Sha,
  start: BitArray,
  size: Int,
  count: Int,
  done: BitArray,
) -> BitArray {
  case bit_array.byte_size(done) >= size {
    True -> done
    False -> {
      let more = sha(kind, <<start:bits, count:32>>)
      stretched(kind, start, size, count + 1, <<done:bits, more:bits>>)
    }
  }
}

fn low_bits(bytes: BitArray, bits: Int) -> Int {
  let free = bit_array.bit_size(bytes) - bits
  case bytes {
    <<_:size(free), number:size(bits)>> -> number
    _ -> 0
  }
}

fn in_context(context: BitArray, message: BitArray) -> BitArray {
  <<0, { bit_array.byte_size(context) }, context:bits, message:bits>>
}

/// the context has to be below 256 bytes. `random` is as long as a hash, and
/// keeps a signature from being the same each time
pub fn sign(
  kind: Kind,
  private: BitArray,
  context: BitArray,
  message: BitArray,
  random: BitArray,
) -> Result(BitArray, Nil) {
  let shape = shape(kind)
  let size = shape.size
  let message = in_context(context, message)
  case private {
    <<secret:bytes-size(size), mixer:bytes-size(size), public:bytes>> -> {
      let #(seed, _) = cut(public, size)
      let signer = Signer(shape:, seed:, secret:)
      let mixed = <<random:bits, message:bits>>
      let salt = case shape.family {
        Shake -> shake(<<mixer:bits, mixed:bits>>, size)
        Sha2 -> part(mac(Hmac, wide(shape), mixer, mixed), 0, size)
      }
      let place = place(shape, salt, public, message)
      let #(opened, hash) = open_secrets(signer, place)
      let rest = sign_up(signer, 0, place.tree, place.pair, hash)
      Ok(<<salt:bits, opened:bits, rest:bits>>)
    }
    _ -> Error(Nil)
  }
}

pub fn verify(
  kind: Kind,
  public: BitArray,
  context: BitArray,
  message: BitArray,
  signature: BitArray,
) -> Bool {
  let shape = shape(kind)
  let size = shape.size
  let opened_size = shape.forests * { shape.forest_height + 1 } * size
  let sizes_fit =
    bit_array.byte_size(public) == public_size(kind)
    && bit_array.byte_size(signature) == signature_size(kind)
  use <- bool.guard(!sizes_fit, False)
  case signature {
    <<salt:bytes-size(size), opened:bytes-size(opened_size), rest:bytes>> -> {
      let #(seed, root) = cut(public, size)
      let signer = Signer(shape:, seed:, secret: <<>>)
      let place = place(shape, salt, public, in_context(context, message))
      let hash = check_secrets(signer, place, opened)
      check_up(signer, 0, place.tree, place.pair, hash, rest) == root
    }
    _ -> False
  }
}

fn cut(bytes: BitArray, at: Int) -> #(BitArray, BitArray) {
  case bytes {
    <<start:bytes-size(at), rest:bytes>> -> #(start, rest)
    _ -> #(bytes, <<>>)
  }
}
