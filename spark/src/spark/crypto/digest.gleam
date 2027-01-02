//// the digests, by openssl's names for them

import gleam/bit_array
import gleam/list
import gleam/result
import spark/tls/der

/// what `spark_crypto_ffi` knows one by
pub type Algorithm

@external(erlang, "spark_crypto_ffi", "algorithm")
pub fn algorithm(name: String) -> Result(Algorithm, Nil)

@external(erlang, "spark_crypto_ffi", "hash_with")
pub fn hash(algorithm: Algorithm, data: BitArray) -> BitArray

@external(erlang, "spark_crypto_ffi", "hmac_with")
pub fn hmac(algorithm: Algorithm, key: BitArray, data: BitArray) -> BitArray

@external(erlang, "spark_crypto_ffi", "digest_size")
pub fn size(algorithm: Algorithm) -> Int

@external(erlang, "spark_crypto_ffi", "is_shake")
pub fn is_shake(algorithm: Algorithm) -> Bool

/// whether erlang has it, so that it can sign with it
@external(erlang, "spark_crypto_ffi", "is_known")
pub fn is_known(algorithm: Algorithm) -> Bool

/// openssl's name for the digest with this object identifier
pub fn name(oid: String) -> String {
  list.key_find(named, oid) |> result.unwrap(oid)
}

pub fn oid(algorithm: Algorithm) -> Result(String, Nil) {
  use #(oid, name) <- list.find_map(named)
  case algorithm_named(name) == Ok(algorithm) {
    True -> Ok(oid)
    False -> Error(Nil)
  }
}

fn algorithm_named(name: String) -> Result(Algorithm, Nil) {
  algorithm(name)
}

/// openssl signs with rsa only what it has an object identifier for
pub fn signs_with_rsa(algorithm: Algorithm) -> Bool {
  oid(algorithm) |> result.is_ok
}

/// how many bytes PKCS #1 puts before a digest to say which one it is
pub fn info_size(name: String) -> Int {
  let oid = algorithm(name) |> result.try(oid) |> result.unwrap("")
  // three headers of two bytes, and a null
  bit_array.byte_size(der.write_oid(oid)) + 8
}

const named = [
  #("1.2.840.113549.2.5", "md5"),
  #("1.3.14.3.2.26", "sha1"),
  #("2.16.840.1.101.3.4.2.1", "sha256"),
  #("2.16.840.1.101.3.4.2.2", "sha384"),
  #("2.16.840.1.101.3.4.2.3", "sha512"),
  #("2.16.840.1.101.3.4.2.4", "sha224"),
  #("2.16.840.1.101.3.4.2.5", "sha512-224"),
  #("2.16.840.1.101.3.4.2.6", "sha512-256"),
  #("2.16.840.1.101.3.4.2.7", "sha3-224"),
  #("2.16.840.1.101.3.4.2.8", "sha3-256"),
  #("2.16.840.1.101.3.4.2.9", "sha3-384"),
  #("2.16.840.1.101.3.4.2.10", "sha3-512"),
  #("1.3.36.3.2.1", "ripemd160"),
  #("1.2.156.10197.1.401", "sm3"),
]
