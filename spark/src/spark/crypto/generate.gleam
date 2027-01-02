//// new keys. Nothing here is to be called where spark has to be pure

import gleam/bool
import gleam/option.{type Option, Some}
import gleam/result
import spark/crypto/curve
import spark/crypto/dh
import spark/crypto/key.{type Key}
import spark/crypto/prime
import spark/crypto/quantum
import spark/tls/der

/// what kind of key to make
pub type Recipe {
  Rsa(bits: Int, exponent: Int, use_: key.RsaUse)
  /// no divisor is openssl's own choice of one
  Dsa(bits: Int, divisor: Option(Int))
  Dh(p: Int, g: Int)
  DhOfSize(bits: Int, generator: Int)
  /// with its parameters written out if `explicit` is set
  Ec(curve: String, explicit: Bool)
  Edwards(kind: key.EdwardsKind)
  Quantum(kind: quantum.Kind)
}

/// an error is openssl's reason
pub fn run(recipe: Recipe) -> Result(Key, String) {
  case recipe {
    Rsa(bits:, exponent:, use_:) -> rsa(bits, exponent, use_)
    Dsa(bits:, divisor:) -> dsa(bits, option.unwrap(divisor, 224))
    Dh(p:, g:) -> dh.generate(dh.group(p, g))
    DhOfSize(bits:, generator:) ->
      dh.make(bits, generator) |> result.try(dh.generate)
    Ec(curve:, explicit:) -> ec(curve, explicit)
    Edwards(kind:) ->
      key.edwards(kind, prime.random_bytes(key.edwards_size(kind)))
      |> result.replace_error("internal error")
    Quantum(kind:) -> {
      let random = prime.random_bytes(quantum.random_size(kind))
      Ok(key.quantum(kind, quantum.make(kind, random)))
    }
  }
}

fn rsa(bits: Int, exponent: Int, use_: key.RsaUse) -> Result(Key, String) {
  use <- bool.guard(bits < 512, Error("key size too small"))
  use <- bool.guard(
    exponent < 3 || exponent % 2 == 0,
    Error("pub exponent out of range"),
  )
  case make_rsa(bits, exponent) {
    Ok([modulus, exponent, d, p, q, dp, dq, qi]) -> {
      let private =
        key.RsaPrivate(exponent: d, p:, q:, dp:, dq:, qi:, others: <<>>)
      Ok(key.Rsa(modulus:, exponent:, private: Some(private), use_:))
    }
    Ok(_) | Error(Nil) -> Error("internal error")
  }
}

fn dsa(bits: Int, divisor: Int) -> Result(Key, String) {
  use <- bool.guard(
    bits < 512 || { divisor != 160 && divisor != 224 && divisor != 256 },
    Error("provider keymgmt failure"),
  )
  use <- bool.guard(bits < 1024, Error("bad ffc parameters"))
  let q = prime.make(divisor, False, 0, 0)
  let #(p, g) = dsa_group(bits, q)
  let private = 1 + prime.random_below(q - 1)
  let public = key.power(g, private, p)
  Ok(key.Dsa(p:, q:, g:, public:, private: Some(private)))
}

// a prime that is one more than a multiple of q, and a number that has q powers
fn dsa_group(bits: Int, q: Int) -> #(Int, Int) {
  let p = prime.make(bits, False, 2 * q, 1)
  case key.power(2, { p - 1 } / q, p) {
    1 -> dsa_group(bits, q)
    g -> #(p, g)
  }
}

fn ec(name: String, explicit: Bool) -> Result(Key, String) {
  use curve <- result.try(
    curve.by_name(name) |> result.replace_error("internal error"),
  )
  let private =
    der.padded(1 + prime.random_below(curve.order - 1), curve.order_size(curve))
  use key <- result.map(
    key.ec_from_private(curve, private)
    |> result.replace_error("internal error"),
  )
  case key {
    key.Ec(..) -> key.Ec(..key, explicit:)
    _ -> key
  }
}

pub fn prime(
  bits: Int,
  safe: Bool,
  add: Int,
  remainder: Option(Int),
) -> Result(Int, String) {
  use <- bool.guard(
    bits < 2 || { safe && add == 0 && bits < 6 && bits != 3 },
    Error("bits too small"),
  )
  let usual = case safe {
    True -> 3
    False -> 1
  }
  Ok(prime.make(bits, safe, add, option.unwrap(remainder, usual)))
}

@external(erlang, "spark_keys_ffi", "make_rsa")
fn make_rsa(bits: Int, exponent: Int) -> Result(List(Int), Nil)
