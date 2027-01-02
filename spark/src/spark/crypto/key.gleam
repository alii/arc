//// the keys of node:crypto that come in two halves, and DER for each kind

import gleam/bit_array
import gleam/bool
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import spark/crypto/curve.{type Curve}
import spark/crypto/quantum
import spark/tls/der.{type Der, Der}

/// one without its private half is a public key
pub type Key {
  Rsa(modulus: Int, exponent: Int, private: Option(RsaPrivate), use_: RsaUse)
  Dsa(p: Int, q: Int, g: Int, public: Int, private: Option(Int))
  Dh(group: DhGroup, public: Int, private: Option(Int))
  /// `point` is as it was written, with both of its coordinates or only one
  Ec(
    curve: Curve,
    /// its parameters are written out instead of its name
    explicit: Bool,
    point: BitArray,
    private: Option(BitArray),
  )
  Edwards(kind: EdwardsKind, public: BitArray, private: Option(BitArray))
  Quantum(
    kind: quantum.Kind,
    public: BitArray,
    private: Option(quantum.Private),
  )
}

pub type RsaPrivate {
  RsaPrivate(
    exponent: Int,
    p: Int,
    q: Int,
    dp: Int,
    dq: Int,
    qi: Int,
    /// for a key with more than two primes, the rest of them as DER
    others: BitArray,
  )
}

pub type RsaUse {
  AnyUse
  /// only signs, the PSS way
  PssOnly(Option(PssLimits))
}

/// both digests are object identifiers
pub type PssLimits {
  PssLimits(hash: String, mgf_hash: String, salt: Int)
}

pub type DhGroup {
  DhGroup(
    p: Int,
    g: Int,
    q: Option(Int),
    /// how many bits a private key has, if the group says so
    length: Option(Int),
  )
}

pub type EdwardsKind {
  Ed25519
  Ed448
  X25519
  X448
}

const rsa = "1.2.840.113549.1.1.1"

const rsa_pss = "1.2.840.113549.1.1.10"

const mgf1 = "1.2.840.113549.1.1.8"

const sha1 = "1.3.14.3.2.26"

const dsa = "1.2.840.10040.4.1"

const ec = "1.2.840.10045.2.1"

const dh = "1.2.840.113549.1.3.1"

const dh_with_q = "1.2.840.10046.2.1"

/// node's name for the kind
pub fn kind(key: Key) -> String {
  case key {
    Rsa(use_: AnyUse, ..) -> "rsa"
    Rsa(use_: PssOnly(_), ..) -> "rsa-pss"
    Dsa(..) -> "dsa"
    Dh(..) -> "dh"
    Ec(curve:, ..) ->
      case curve.is_hidden(curve) {
        True -> "sm2"
        False -> "ec"
      }
    Edwards(kind:, ..) -> edwards_name(kind)
    Quantum(kind:, ..) -> quantum.name(kind)
  }
}

pub fn edwards_name(kind: EdwardsKind) -> String {
  case kind {
    Ed25519 -> "ed25519"
    Ed448 -> "ed448"
    X25519 -> "x25519"
    X448 -> "x448"
  }
}

pub fn edwards_named(name: String) -> Result(EdwardsKind, Nil) {
  list.find([Ed25519, Ed448, X25519, X448], fn(kind) {
    edwards_name(kind) == name
  })
}

pub fn edwards_size(kind: EdwardsKind) -> Int {
  case kind {
    Ed25519 | X25519 -> 32
    Ed448 -> 57
    X448 -> 56
  }
}

fn edwards_oid(kind: EdwardsKind) -> String {
  case kind {
    X25519 -> "1.3.101.110"
    X448 -> "1.3.101.111"
    Ed25519 -> "1.3.101.112"
    Ed448 -> "1.3.101.113"
  }
}

pub fn public_half(key: Key) -> Key {
  case key {
    Rsa(..) -> Rsa(..key, private: None)
    Dsa(..) -> Dsa(..key, private: None)
    Dh(..) -> Dh(..key, private: None)
    Ec(..) -> Ec(..key, private: None)
    Edwards(..) -> Edwards(..key, private: None)
    Quantum(..) -> Quantum(..key, private: None)
  }
}

pub fn is_private(key: Key) -> Bool {
  case key {
    Rsa(private:, ..) -> option.is_some(private)
    Dsa(private:, ..) -> option.is_some(private)
    Dh(private:, ..) -> option.is_some(private)
    Ec(private:, ..) -> option.is_some(private)
    Edwards(private:, ..) -> option.is_some(private)
    Quantum(private:, ..) -> option.is_some(private)
  }
}

/// whether both are the same key, going by their public halves
pub fn same(one: Key, other: Key) -> Bool {
  case public_half(one), public_half(other) {
    Ec(curve: a, point: at, ..), Ec(curve: b, point: to, ..) ->
      a == b && curve.whole_point(a, at) == curve.whole_point(b, to)
    Dh(group: a, public: one, ..), Dh(group: b, public: other, ..) ->
      a.p == b.p && a.g == b.g && one == other
    one, other -> one == other
  }
}

// ---- making one out of its private half ----

pub fn edwards(kind: EdwardsKind, private: BitArray) -> Result(Key, Nil) {
  use <- bool.guard(
    bit_array.byte_size(private) != edwards_size(kind),
    Error(Nil),
  )
  use public <- result.map(edwards_public(kind, private))
  Edwards(kind:, public:, private: Some(private))
}

/// `halves` are what quantum made or read
pub fn quantum(
  kind: quantum.Kind,
  halves: #(BitArray, quantum.Private),
) -> Key {
  Quantum(kind:, public: halves.0, private: Some(halves.1))
}

pub fn quantum_public(
  kind: quantum.Kind,
  public: BitArray,
) -> Result(Key, Nil) {
  case quantum.is_public(kind, public) {
    True -> Ok(Quantum(kind:, public:, private: None))
    False -> Error(Nil)
  }
}

pub fn ec_from_private(curve: Curve, private: BitArray) -> Result(Key, Nil) {
  use point <- result.map(curve.public_of(curve, private))
  Ec(curve:, explicit: False, point:, private: Some(private))
}

// ---- the way a certificate has a public key ----

pub fn read_public(bytes: BitArray) -> Result(Key, Nil) {
  use #(info, _) <- result.try(der.first(bytes))
  use fields <- result.try(der.open(info, 0x30))
  case fields {
    [algorithm, key] -> {
      use #(oid, params) <- result.try(algorithm_of(algorithm))
      use key <- result.try(der.bit_string(key))
      public_from(oid, params, key)
    }
    _ -> Error(Nil)
  }
}

fn public_from(
  oid: String,
  params: Option(Der),
  key: BitArray,
) -> Result(Key, Nil) {
  let group = fn() {
    use params <- result.try(option.to_result(params, Nil))
    use fields <- result.try(der.open(params, 0x30))
    list.try_map(fields, der.integer)
  }
  let number = fn() { der.first(key) |> result.try(fn(n) { der.integer(n.0) }) }
  case oid {
    _ if oid == rsa -> read_rsa_public(key)
    _ if oid == rsa_pss -> {
      use read <- result.try(read_rsa_public(key))
      use limits <- result.map(pss_limits(params))
      case read {
        Rsa(..) -> Rsa(..read, use_: PssOnly(limits))
        _ -> read
      }
    }
    _ if oid == dsa -> {
      use group <- result.try(group())
      use public <- result.try(number())
      case group {
        [p, q, g] -> Ok(Dsa(p:, q:, g:, public:, private: None))
        _ -> Error(Nil)
      }
    }
    _ if oid == dh || oid == dh_with_q -> {
      use group <- result.try(dh_group(oid, params))
      use public <- result.map(number())
      Dh(group:, public:, private: None)
    }
    _ if oid == ec -> {
      use params <- result.try(option.to_result(params, Nil))
      use #(curve, explicit) <- result.try(curve.read(params))
      use <- bool.guard(!curve.holds(curve, key), Error(Nil))
      Ok(Ec(curve:, explicit:, point: key, private: None))
    }
    _ ->
      case edwards_by_oid(oid), params {
        Ok(kind), _ ->
          case bit_array.byte_size(key) == edwards_size(kind) {
            True -> Ok(Edwards(kind:, public: key, private: None))
            False -> Error(Nil)
          }
        Error(Nil), None ->
          quantum.by_oid(oid) |> result.try(quantum_public(_, key))
        Error(Nil), Some(_) -> Error(Nil)
      }
  }
}

fn edwards_by_oid(oid: String) -> Result(EdwardsKind, Nil) {
  list.find([Ed25519, Ed448, X25519, X448], fn(kind) {
    edwards_oid(kind) == oid
  })
}

fn algorithm_of(der: Der) -> Result(#(String, Option(Der)), Nil) {
  case der.open(der, 0x30) {
    Ok([Der(tag: 0x06, content: oid, ..)]) -> Ok(#(der.oid(oid), None))
    Ok([Der(tag: 0x06, content: oid, ..), params]) ->
      Ok(#(der.oid(oid), Some(params)))
    _ -> Error(Nil)
  }
}

/// what PKCS #1 has for a public key
pub fn read_rsa_public(bytes: BitArray) -> Result(Key, Nil) {
  use fields <- result.try(case bytes {
    // one that ends with two zeros instead of saying its size
    <<0x30, 0x80, rest:bytes>> -> {
      use #(modulus, rest) <- result.try(der.first(rest))
      use #(exponent, rest) <- result.try(der.first(rest))
      case rest {
        <<0, 0, _:bits>> -> Ok([modulus, exponent])
        _ -> Error(Nil)
      }
    }
    _ -> {
      use #(key, _) <- result.try(der.first(bytes))
      der.open(key, 0x30)
    }
  })
  case list.try_map(fields, der.integer) {
    Ok([modulus, exponent]) ->
      Ok(Rsa(modulus:, exponent:, private: None, use_: AnyUse))
    _ -> Error(Nil)
  }
}

pub fn write_rsa_public(modulus: Int, exponent: Int) -> BitArray {
  der.sequence([der.write_integer(modulus), der.write_integer(exponent)])
}

pub fn write_public(key: Key) -> BitArray {
  let content = case key {
    Rsa(modulus:, exponent:, ..) -> write_rsa_public(modulus, exponent)
    Dsa(public:, ..) | Dh(public:, ..) -> der.write_integer(public)
    Ec(point:, ..) -> point
    Edwards(public:, ..) | Quantum(public:, ..) -> public
  }
  der.sequence([write_algorithm(key), der.write_bits(content)])
}

/// how openssl writes an rsa key that it has from a certificate. One for pss
/// says it's for anything, and there are no nulls
pub fn write_certified(key: Key) -> BitArray {
  case key {
    Rsa(modulus:, exponent:, use_: PssOnly(limits), ..) -> {
      let params = option.map(limits, write_pss(_, <<>>)) |> option.unwrap(<<>>)
      der.sequence([
        der.sequence([der.write_oid(rsa), params]),
        der.write_bits(write_rsa_public(modulus, exponent)),
      ])
    }
    _ -> write_public(key)
  }
}

fn write_algorithm(key: Key) -> BitArray {
  let #(oid, params) = case key {
    Rsa(use_: AnyUse, ..) -> #(rsa, der.null)
    Rsa(use_: PssOnly(None), ..) -> #(rsa_pss, <<>>)
    Rsa(use_: PssOnly(Some(limits)), ..) -> #(
      rsa_pss,
      write_pss(limits, der.null),
    )
    Dsa(p:, q:, g:, ..) -> #(
      dsa,
      der.sequence(list.map([p, q, g], der.write_integer)),
    )
    Dh(group: DhGroup(p:, g:, q: Some(q), ..), ..) -> #(
      dh_with_q,
      der.sequence(list.map([p, g, q], der.write_integer)),
    )
    Dh(group: DhGroup(p:, g:, q: None, length:), ..) -> #(
      dh,
      der.sequence(
        [Some(p), Some(g), length]
        |> option.values
        |> list.map(der.write_integer),
      ),
    )
    Ec(curve:, explicit:, ..) -> #(ec, curve.write(curve, explicit))
    Edwards(kind:, ..) -> #(edwards_oid(kind), <<>>)
    Quantum(kind:, ..) -> #(quantum.oid(kind), <<>>)
  }
  der.sequence([der.write_oid(oid), params])
}

fn dh_group(oid: String, params: Option(Der)) -> Result(DhGroup, Nil) {
  use params <- result.try(option.to_result(params, Nil))
  use fields <- result.try(der.open(params, 0x30))
  case oid == dh, list.filter_map(fields, der.integer) {
    True, [p, g] -> Ok(DhGroup(p:, g:, q: None, length: None))
    True, [p, g, length] -> Ok(DhGroup(p:, g:, q: None, length: Some(length)))
    False, [p, g, q, ..] -> Ok(DhGroup(p:, g:, q: Some(q), length: None))
    _, _ -> Error(Nil)
  }
}

fn pss_limits(params: Option(Der)) -> Result(Option(PssLimits), Nil) {
  case params {
    None | Some(Der(tag: 0x05, ..)) -> Ok(None)
    Some(params) -> {
      use fields <- result.try(der.open(params, 0x30))
      let inside = fn(tag) {
        use field <- result.try(list.find(fields, fn(each) { each.tag == tag }))
        use #(inner, _) <- result.map(der.first(field.content))
        inner
      }
      let hash =
        inside(0xa0)
        |> result.try(algorithm_of)
        |> result.map(fn(algorithm) { algorithm.0 })
        |> result.unwrap(sha1)
      let mgf_hash =
        inside(0xa1)
        |> result.try(algorithm_of)
        |> result.try(fn(algorithm) { option.to_result(algorithm.1, Nil) })
        |> result.try(algorithm_of)
        |> result.map(fn(algorithm) { algorithm.0 })
        |> result.unwrap(sha1)
      let salt =
        inside(0xa2) |> result.try(der.signed_integer) |> result.unwrap(20)
      Ok(Some(PssLimits(hash:, mgf_hash:, salt:)))
    }
  }
}

// what is as the standard has it unless it's said stays unsaid
fn write_pss(limits: PssLimits, no_params: BitArray) -> BitArray {
  let PssLimits(hash:, mgf_hash:, salt:) = limits
  let digest = fn(oid) { der.sequence([der.write_oid(oid), no_params]) }
  der.sequence([
    case hash == sha1 {
      True -> <<>>
      False -> der.write(0xa0, [digest(hash)])
    },
    case mgf_hash == sha1 {
      True -> <<>>
      False ->
        der.write(0xa1, [
          der.sequence([der.write_oid(mgf1), digest(mgf_hash)]),
        ])
    },
    case salt {
      20 -> <<>>
      _ -> der.write(0xa2, [der.write_integer(salt)])
    },
  ])
}

// ---- PKCS #8 ----

pub fn read_private(bytes: BitArray) -> Result(Key, Nil) {
  use #(info, _) <- result.try(der.first(bytes))
  use fields <- result.try(der.open(info, 0x30))
  case fields {
    [Der(tag: 0x02, ..), algorithm, Der(tag: 0x04, content: key, ..), ..] -> {
      use #(oid, params) <- result.try(algorithm_of(algorithm))
      private_from(oid, params, key)
    }
    _ -> Error(Nil)
  }
}

fn private_from(
  oid: String,
  params: Option(Der),
  key: BitArray,
) -> Result(Key, Nil) {
  let number = fn() { der.first(key) |> result.try(fn(n) { der.integer(n.0) }) }
  case oid {
    _ if oid == rsa -> read_rsa_private(key)
    _ if oid == rsa_pss -> {
      use read <- result.try(read_rsa_private(key))
      use limits <- result.map(pss_limits(params))
      case read {
        Rsa(..) -> Rsa(..read, use_: PssOnly(limits))
        _ -> read
      }
    }
    _ if oid == dsa -> {
      use params <- result.try(option.to_result(params, Nil))
      use fields <- result.try(der.open(params, 0x30))
      use private <- result.try(number())
      case list.try_map(fields, der.integer) {
        Ok([p, q, g]) if p > 0 -> {
          let public = power(g, private, p)
          Ok(Dsa(p:, q:, g:, public:, private: Some(private)))
        }
        _ -> Error(Nil)
      }
    }
    _ if oid == dh || oid == dh_with_q -> {
      use group <- result.try(dh_group(oid, params))
      use private <- result.try(number())
      use <- bool.guard(group.p <= 0, Error(Nil))
      let public = power(group.g, private, group.p)
      Ok(Dh(group:, public:, private: Some(private)))
    }
    _ if oid == ec -> {
      use params <- result.try(option.to_result(params, Nil))
      use curve <- result.try(curve.read(params))
      read_ec_private(key, Some(curve))
    }
    _ ->
      case edwards_by_oid(oid), params {
        Ok(kind), _ -> {
          use #(key, _) <- result.try(der.first(key))
          edwards(kind, key.content)
        }
        Error(Nil), None -> {
          use kind <- result.try(quantum.by_oid(oid))
          read_quantum_private(kind, key) |> result.map(quantum(kind, _))
        }
        Error(Nil), Some(_) -> Error(Nil)
      }
  }
}

// a seed, all that it stands for, or both, and either can come without a tag
fn read_quantum_private(
  kind: quantum.Kind,
  key: BitArray,
) -> Result(#(BitArray, quantum.Private), Nil) {
  use <- result.lazy_or(quantum.from_raw(kind, key))
  use <- result.lazy_or(quantum.from_expanded(kind, key))
  use #(whole, _) <- result.try(der.first(key))
  case whole.tag {
    0x80 -> quantum.from_seed(kind, whole.content)
    0x04 -> quantum.from_expanded(kind, whole.content)
    _ ->
      case der.open(whole, 0x30) {
        Ok([Der(tag: 0x04, content: seed, ..), Der(tag: 0x04, content:, ..)]) -> {
          use made <- result.try(quantum.from_seed(kind, seed))
          case hash_equals({ made.1 }.expanded, content) {
            True -> Ok(made)
            False -> Error(Nil)
          }
        }
        _ -> Error(Nil)
      }
  }
}

// only the seed if there is one, as node has it
fn write_quantum_private(
  kind: quantum.Kind,
  private: quantum.Private,
) -> BitArray {
  case private.seed, quantum.seed_size(kind) {
    Some(seed), _ -> der.write(0x80, [seed])
    None, Some(_) -> der.write_octets(private.expanded)
    None, None -> private.expanded
  }
}

pub fn write_private(key: Key) -> Result(BitArray, Nil) {
  let content = case key {
    Rsa(..) -> write_rsa_private(key)
    Dsa(private: Some(private), ..) | Dh(private: Some(private), ..) ->
      Ok(der.write_integer(private))
    Ec(..) -> write_ec_private(key, named: False)
    Edwards(private: Some(private), ..) -> Ok(der.write_octets(private))
    Quantum(kind:, private: Some(private), ..) ->
      Ok(write_quantum_private(kind, private))
    Dsa(..) | Dh(..) | Edwards(..) | Quantum(..) -> Error(Nil)
  }
  use content <- result.map(content)
  der.sequence([
    der.write_integer(0),
    write_algorithm(key),
    der.write_octets(content),
  ])
}

// ---- what came before PKCS #8 ----

/// what PKCS #1 has for a private key
pub fn read_rsa_private(bytes: BitArray) -> Result(Key, Nil) {
  use #(key, _) <- result.try(der.first(bytes))
  use fields <- result.try(der.open(key, 0x30))
  let #(numbers, others) = list.split(fields, 9)
  case list.try_map(numbers, der.integer) {
    Ok([_, modulus, exponent, d, p, q, dp, dq, qi]) -> {
      let others = list.map(others, fn(each) { each.whole }) |> bit_array.concat
      let private =
        Some(RsaPrivate(exponent: d, p:, q:, dp:, dq:, qi:, others:))
      Ok(Rsa(modulus:, exponent:, private:, use_: AnyUse))
    }
    _ -> Error(Nil)
  }
}

pub fn write_rsa_private(key: Key) -> Result(BitArray, Nil) {
  case key {
    Rsa(modulus:, exponent:, private: Some(private), ..) -> {
      let RsaPrivate(exponent: d, p:, q:, dp:, dq:, qi:, others:) = private
      let version = case others {
        <<>> -> 0
        _ -> 1
      }
      [version, modulus, exponent, d, p, q, dp, dq, qi]
      |> list.map(der.write_integer)
      |> list.append([others])
      |> der.sequence
      |> Ok
    }
    _ -> Error(Nil)
  }
}

/// what SEC 1 has for a private key. Its curve can be given from outside
pub fn read_ec_private(
  bytes: BitArray,
  curve: Option(#(Curve, Bool)),
) -> Result(Key, Nil) {
  use #(key, _) <- result.try(der.first(bytes))
  use fields <- result.try(der.open(key, 0x30))
  case fields {
    [Der(tag: 0x02, ..), Der(tag: 0x04, content: private, ..), ..rest] -> {
      let inside = fn(tag) {
        use field <- result.try(list.find(rest, fn(each) { each.tag == tag }))
        use #(inner, _) <- result.map(der.first(field.content))
        inner
      }
      use #(curve, explicit) <- result.try(case curve {
        Some(curve) -> Ok(curve)
        None -> inside(0xa0) |> result.try(curve.read)
      })
      let private = der.padded(der.number(private), curve.order_size(curve))
      use point <- result.map(
        inside(0xa1)
        |> result.try(der.bit_string)
        |> result.lazy_or(fn() { curve.public_of(curve, private) }),
      )
      Ec(curve:, explicit:, point:, private: Some(private))
    }
    _ -> Error(Nil)
  }
}

pub fn write_ec_private(key: Key, named named: Bool) -> Result(BitArray, Nil) {
  case key {
    Ec(curve:, explicit:, point:, private: Some(private)) ->
      Ok(
        der.sequence([
          der.write_integer(1),
          der.write_octets(private),
          case named {
            True -> der.write(0xa0, [curve.write(curve, explicit)])
            False -> <<>>
          },
          der.write(0xa1, [der.write_bits(point)]),
        ]),
      )
    _ -> Error(Nil)
  }
}

/// openssl's own way to write a dsa key, with everything in one list
pub fn read_dsa_private(bytes: BitArray) -> Result(Key, Nil) {
  use #(key, _) <- result.try(der.first(bytes))
  use fields <- result.try(der.open(key, 0x30))
  case list.try_map(fields, der.integer) {
    Ok([0, p, q, g, public, private]) ->
      Ok(Dsa(p:, q:, g:, public:, private: Some(private)))
    _ -> Error(Nil)
  }
}

/// how big the number is that says how strong the key is
pub fn bits(key: Key) -> Int {
  let size = fn(number) { bit_size(der.unsigned_bytes(number)) }
  case key {
    Rsa(modulus:, ..) -> size(modulus)
    Dsa(p:, ..) -> size(p)
    Dh(group:, ..) -> size(group.p)
    Ec(curve:, ..) -> size(curve.order)
    Edwards(kind: Ed25519, ..) -> 256
    Edwards(kind: X25519, ..) -> 253
    Edwards(kind: Ed448, ..) -> 456
    Edwards(kind: X448, ..) -> 448
    Quantum(kind:, ..) -> 8 * quantum.public_size(kind)
  }
}

pub fn bit_size(bytes: BitArray) -> Int {
  case bytes {
    <<>> -> 0
    <<top, _:bytes>> ->
      bit_array.byte_size(bytes) * 8 - leading_zeros(top, 0x80, 0)
    _ -> 0
  }
}

fn leading_zeros(byte: Int, mask: Int, count: Int) -> Int {
  case mask == 0 || int.bitwise_and(byte, mask) != 0 {
    True -> count
    False -> leading_zeros(byte, mask / 2, count + 1)
  }
}

pub fn power(base: Int, exponent: Int, modulus: Int) -> Int {
  mod_pow(base, exponent, modulus) |> der.number
}

@external(erlang, "crypto", "mod_pow")
fn mod_pow(base: Int, exponent: Int, modulus: Int) -> BitArray

// both have to be as long
@external(erlang, "crypto", "hash_equals")
fn hash_equals(one: BitArray, other: BitArray) -> Bool

@external(erlang, "spark_keys_ffi", "edwards_public")
fn edwards_public(kind: EdwardsKind, private: BitArray) -> Result(BitArray, Nil)
