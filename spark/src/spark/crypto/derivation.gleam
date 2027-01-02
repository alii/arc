//// making keys out of passwords and of other keys

import gleam/bit_array
import gleam/result
import spark/crypto/digest.{type Algorithm}

@external(erlang, "spark_derivation_ffi", "pbkdf2")
pub fn pbkdf2(
  algorithm: Algorithm,
  password: BitArray,
  salt: BitArray,
  iterations: Int,
  size: Int,
) -> BitArray

@external(erlang, "spark_derivation_ffi", "scrypt")
pub fn scrypt(
  password: BitArray,
  salt: BitArray,
  cost: Int,
  block_size: Int,
  parallel: Int,
  size: Int,
) -> BitArray

/// RFC 5869
pub fn hkdf(
  algorithm: Algorithm,
  key: BitArray,
  salt: BitArray,
  info: BitArray,
  size: Int,
) -> BitArray {
  extract(algorithm, salt, key) |> expand(algorithm, _, info, size)
}

pub fn extract(
  algorithm: Algorithm,
  salt: BitArray,
  key: BitArray,
) -> BitArray {
  digest.hmac(algorithm, salt, key)
}

pub fn expand(
  algorithm: Algorithm,
  key: BitArray,
  info: BitArray,
  size: Int,
) -> BitArray {
  expand_from(algorithm, key, info, size, 1, <<>>, <<>>)
}

fn expand_from(
  algorithm: Algorithm,
  key: BitArray,
  info: BitArray,
  size: Int,
  count: Int,
  last: BitArray,
  made: BitArray,
) -> BitArray {
  case bit_array.byte_size(made) >= size {
    True -> bit_array.slice(made, 0, size) |> result.unwrap(made)
    False -> {
      let last = digest.hmac(algorithm, key, <<last:bits, info:bits, count>>)
      let made = <<made:bits, last:bits>>
      expand_from(algorithm, key, info, size, count + 1, last, made)
    }
  }
}

/// with openssl's number for which of the three it is, and the memory in
/// kibibytes
@external(erlang, "spark_blake2_ffi", "argon2")
pub fn argon2(
  kind: Int,
  password: BitArray,
  salt: BitArray,
  secret: BitArray,
  extra: BitArray,
  lanes: Int,
  memory: Int,
  passes: Int,
  size: Int,
) -> BitArray
