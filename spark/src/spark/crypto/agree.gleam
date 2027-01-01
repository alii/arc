//// secrets that two keys have in common

import gleam/bit_array
import gleam/bool
import gleam/option.{None, Some}
import gleam/result
import spark/crypto/curve
import spark/crypto/derivation
import spark/crypto/dh
import spark/crypto/digest
import spark/crypto/key.{type Key}
import spark/crypto/mlkem
import spark/crypto/quantum
import spark/crypto/rsa
import spark/tls/der

/// an error is openssl's reason
pub fn secret(private: Key, public: Key) -> Result(BitArray, String) {
  let mismatch = Error("mismatching domain parameters")
  let other_kind = Error("operation not supported for this keytype")
  let failed = "internal error"
  case private, public {
    key.Ec(curve: one, private: Some(number), ..),
      key.Ec(curve: other, point:, ..)
    ->
      case one == other {
        True ->
          curve.shared_secret(one, point, number)
          |> result.replace_error(failed)
        False -> mismatch
      }
    key.Edwards(kind: one, private: Some(number), ..),
      key.Edwards(kind: other, public:, ..)
    ->
      case one == other && { one == key.X25519 || one == key.X448 } {
        True ->
          edwards_secret(one, public, number)
          |> result.replace_error("failed during derivation")
        False -> other_kind
      }
    key.Dh(group: one, private: Some(number), ..),
      key.Dh(group: other, public:, ..)
    ->
      case one.p == other.p && one.g == other.g {
        True -> dh.secret(one, number, public) |> result.replace_error(failed)
        False -> mismatch
      }
    _, _ -> other_kind
  }
}

// ---- RFC 9180's way to make a secret for whoever has the other half of a key,
// with a second key that lives for this only ----

/// the secret, and what its owner needs to find it too. `ephemeral` is a new key
/// of the same kind
pub fn encapsulate(
  public: Key,
  ephemeral: Key,
) -> Result(#(BitArray, BitArray), Nil) {
  use ciphertext <- result.try(point(ephemeral))
  use own <- result.try(point(public))
  use secret <- result.try(
    secret(ephemeral, public) |> result.replace_error(Nil),
  )
  use secret <- result.map(kem(public, secret, <<ciphertext:bits, own:bits>>))
  #(secret, ciphertext)
}

pub fn decapsulate(
  private: Key,
  ciphertext: BitArray,
) -> Result(BitArray, Nil) {
  case private {
    key.Rsa(modulus:, use_: key.AnyUse, ..) -> {
      let size = bit_array.byte_size(der.unsigned_bytes(modulus))
      use <- bool.guard(bit_array.byte_size(ciphertext) != size, Error(Nil))
      rsa.run(private, rsa.Decrypt, rsa.Unpadded, ciphertext, <<>>)
      |> result.replace_error(Nil)
    }
    key.Quantum(kind: quantum.MlKem(kind), private: Some(private), ..) ->
      mlkem.decapsulate(kind, private.expanded, ciphertext)
    _ -> {
      use sender <- result.try(case private {
        key.Ec(curve:, ..) -> {
          use <- bool.guard(
            bit_array.byte_size(ciphertext) != 1 + 2 * curve.field_size(curve),
            Error(Nil),
          )
          curve.whole_point(curve, ciphertext)
          |> result.map(key.Ec(curve:, explicit: False, point: _, private: None))
        }
        key.Edwards(kind:, ..) ->
          case bit_array.byte_size(ciphertext) == key.edwards_size(kind) {
            True -> Ok(key.Edwards(kind:, public: ciphertext, private: None))
            False -> Error(Nil)
          }
        _ -> Error(Nil)
      })
      use own <- result.try(point(private))
      use secret <- result.try(
        secret(private, sender) |> result.replace_error(Nil),
      )
      kem(private, secret, <<ciphertext:bits, own:bits>>)
    }
  }
}

fn point(key: Key) -> Result(BitArray, Nil) {
  case key {
    key.Ec(curve:, point:, ..) -> curve.whole_point(curve, point)
    key.Edwards(public:, ..) -> Ok(public)
    _ -> Error(Nil)
  }
}

fn kem(key: Key, secret: BitArray, context: BitArray) -> Result(BitArray, Nil) {
  use #(number, digest) <- result.try(case key {
    key.Ec(curve:, ..) ->
      case curve.name {
        "prime256v1" -> Ok(#(0x10, "sha256"))
        "secp384r1" -> Ok(#(0x11, "sha384"))
        "secp521r1" -> Ok(#(0x12, "sha512"))
        _ -> Error(Nil)
      }
    key.Edwards(kind: key.X25519, ..) -> Ok(#(0x20, "sha256"))
    key.Edwards(kind: key.X448, ..) -> Ok(#(0x21, "sha512"))
    _ -> Error(Nil)
  })
  use algorithm <- result.map(digest.algorithm(digest))
  let size = digest.size(algorithm)
  let label = <<"HPKE-v1KEM":utf8, number:16>>
  let extracted =
    derivation.extract(algorithm, <<>>, <<
      label:bits,
      "eae_prk":utf8,
      secret:bits,
    >>)
  derivation.expand(
    algorithm,
    extracted,
    <<size:16, label:bits, "shared_secret":utf8, context:bits>>,
    size,
  )
}

@external(erlang, "spark_keys_ffi", "edwards_secret")
fn edwards_secret(
  kind: key.EdwardsKind,
  public: BitArray,
  private: BitArray,
) -> Result(BitArray, Nil)
