//// encrypting with rsa, the ways that openssl does it

import gleam/bit_array
import gleam/bool
import gleam/int
import gleam/list
import gleam/option.{Some}
import gleam/result
import spark/crypto/digest.{type Algorithm}
import spark/crypto/key.{type Key}
import spark/tls/der

pub type Padding {
  Pkcs1
  Unpadded
  Oaep(digest: Algorithm, mgf_digest: Algorithm, label: BitArray)
}

pub type Operation {
  /// with the public half
  Encrypt
  /// with the private half, to show who it comes from
  Seal
  /// undoes Encrypt
  Decrypt
  /// undoes Seal
  Unseal
}

/// an error is openssl's reason. `random` is twice as long as the modulus
pub fn run(
  key: Key,
  operation: Operation,
  padding: Padding,
  data: BitArray,
  random: BitArray,
) -> Result(BitArray, String) {
  case key {
    key.Rsa(modulus:, use_: key.AnyUse, ..) -> {
      let size = bit_array.byte_size(der.unsigned_bytes(modulus))
      case operation {
        Encrypt | Seal -> {
          use block <- result.try(pad(padding, operation, data, size, random))
          use <- bool.guard(
            der.number(block) >= modulus,
            Error("data too large for modulus"),
          )
          raise(key, operation, block)
        }
        Decrypt | Unseal -> {
          let length = bit_array.byte_size(data)
          use <- bool.guard(
            length == 0 && operation == Decrypt,
            Error("data too small"),
          )
          use <- bool.guard(length > size, Error("data greater than mod len"))
          use <- bool.guard(
            der.number(data) >= modulus,
            Error("data too large for modulus"),
          )
          let whole = der.padded(der.number(data), size)
          use block <- result.try(raise(key, operation, whole))
          unpad(key, padding, operation, whole, block, size)
        }
      }
    }
    _ -> Error("operation not supported for this keytype")
  }
}

fn raise(
  key: Key,
  operation: Operation,
  block: BitArray,
) -> Result(BitArray, String) {
  let is_private = operation == Seal || operation == Decrypt
  raw(key, is_private, block) |> result.replace_error("internal error")
}

fn pad(
  padding: Padding,
  operation: Operation,
  data: BitArray,
  size: Int,
  random: BitArray,
) -> Result(BitArray, String) {
  let length = bit_array.byte_size(data)
  case padding {
    Unpadded ->
      case length - size {
        0 -> Ok(data)
        more if more < 0 -> Error("data too small for key size")
        _ -> Error("data too large for key size")
      }
    Pkcs1 -> {
      let needed = size - length - 3
      use <- bool.guard(needed < 8, Error("data too large for key size"))
      let #(kind, filler) = case operation {
        Seal -> #(1, filled(0xff, needed))
        _ -> #(2, without_zeros(random, <<>>))
      }
      let filler = bit_array.slice(filler, 0, needed) |> result.unwrap(<<>>)
      Ok(<<0, kind, filler:bits, 0, data:bits>>)
    }
    Oaep(..) if operation == Seal -> Error("illegal or unsupported padding mode")
    Oaep(digest:, mgf_digest:, label:) -> {
      let hashed = digest.size(digest)
      use <- bool.guard(size < 2 * hashed + 2, Error("key size too small"))
      let needed = size - length - 2 * hashed - 2
      use <- bool.guard(needed < 0, Error("data too large for key size"))
      let seed = bit_array.slice(random, 0, hashed) |> result.unwrap(<<>>)
      let block = <<
        digest.hash(digest, label):bits,
        filled(0, needed):bits,
        1,
        data:bits,
      >>
      let block = mask(block, seed, mgf_digest)
      let seed = mask(seed, block, mgf_digest)
      Ok(<<0, seed:bits, block:bits>>)
    }
  }
}

fn unpad(
  key: Key,
  padding: Padding,
  operation: Operation,
  sealed: BitArray,
  block: BitArray,
  size: Int,
) -> Result(BitArray, String) {
  case padding, operation {
    Unpadded, _ -> Ok(block)
    Pkcs1, Unseal -> unpad_sealed(block)
    Pkcs1, _ -> Ok(unpad_secret(key, sealed, block, size))
    Oaep(..), Unseal -> Error("illegal or unsupported padding mode")
    Oaep(digest:, mgf_digest:, label:), _ -> {
      let hashed = digest.size(digest)
      let wrong = "oaep decoding error"
      use <- bool.guard(size < 2 * hashed + 2, Error(wrong))
      let rest = size - hashed - 1
      let assert <<first, seed:bytes-size(hashed), block:bytes-size(rest)>> =
        block
      let seed = mask(seed, block, mgf_digest)
      let assert <<found:bytes-size(hashed), message:bits>> =
        mask(block, seed, mgf_digest)
      let message = after_zeros(message)
      case message {
        // all in one place, so that nobody can tell what was wrong
        Ok(message) ->
          case first == 0 && found == digest.hash(digest, label) {
            True -> Ok(message)
            False -> Error(wrong)
          }
        Error(Nil) -> Error(wrong)
      }
    }
  }
}

// what comes after zeros and a one
fn after_zeros(bytes: BitArray) -> Result(BitArray, Nil) {
  case bytes {
    <<0, rest:bits>> -> after_zeros(rest)
    <<1, rest:bits>> -> Ok(rest)
    _ -> Error(Nil)
  }
}

fn unpad_sealed(block: BitArray) -> Result(BitArray, String) {
  case block {
    <<0, 1, rest:bits>> -> after_filler(rest, 0)
    <<0, _:bits>> -> Error("block type is not 01")
    _ -> Error("invalid padding")
  }
}

fn after_filler(bytes: BitArray, count: Int) -> Result(BitArray, String) {
  case bytes {
    <<0xff, rest:bits>> -> after_filler(rest, count + 1)
    <<0, rest:bits>> if count >= 8 -> Ok(rest)
    <<0, _:bits>> -> Error("bad pad byte count")
    <<>> -> Error("null before block missing")
    _ -> Error("bad fixed header decrypt")
  }
}

// with the wrong padding, openssl gives a message that it makes up out of the
// key and what it was given, so that nobody can learn anything from an error
fn unpad_secret(
  key: Key,
  sealed: BitArray,
  block: BitArray,
  size: Int,
) -> BitArray {
  let private = case key {
    key.Rsa(private: Some(private), ..) -> private.exponent
    _ -> 0
  }
  let assert Ok(sha256) = digest.algorithm("sha256")
  let derived =
    digest.hmac(sha256, digest.hash(sha256, der.padded(private, size)), sealed)
  let made_up = expand(sha256, derived, "message", size)
  let most = size - 10
  let length =
    made_up_length(expand(sha256, derived, "length", 256), ones(most), most, 0)
  let fallback =
    bit_array.slice(made_up, size - length, length) |> result.unwrap(<<>>)
  let found = case block {
    <<0, 2, rest:bits>> -> after_random(rest, 0)
    _ -> Error(Nil)
  }
  result.unwrap(found, fallback)
}

fn after_random(bytes: BitArray, count: Int) -> Result(BitArray, Nil) {
  case bytes {
    <<0, rest:bits>> if count >= 8 -> Ok(rest)
    <<0, _:bits>> | <<>> -> Error(Nil)
    <<_, rest:bits>> -> after_random(rest, count + 1)
    _ -> Error(Nil)
  }
}

// every bit up to the highest of the number
fn ones(number: Int) -> Int {
  let bits = key.bit_size(der.unsigned_bytes(number))
  int.bitwise_shift_left(1, bits) - 1
}

fn made_up_length(
  candidates: BitArray,
  bits: Int,
  most: Int,
  found: Int,
) -> Int {
  case candidates {
    <<candidate:16, rest:bits>> -> {
      let candidate = int.bitwise_and(candidate, bits)
      let found = case candidate < most {
        True -> candidate
        False -> found
      }
      made_up_length(rest, bits, most, found)
    }
    _ -> found
  }
}

fn expand(
  algorithm: Algorithm,
  derived: BitArray,
  label: String,
  size: Int,
) -> BitArray {
  let blocks = { size + 31 } / 32
  let all =
    int.range(from: 0, to: blocks, with: <<>>, run: fn(all, count) {
      let block =
        digest.hmac(algorithm, derived, <<
          count:16,
          label:utf8,
          { size * 8 }:16,
        >>)
      <<all:bits, block:bits>>
    })
  bit_array.slice(all, 0, size) |> result.unwrap(all)
}

fn mask(bytes: BitArray, seed: BitArray, algorithm: Algorithm) -> BitArray {
  let size = bit_array.byte_size(bytes)
  exor(bytes, masking(algorithm, seed, size, 0, <<>>))
}

fn masking(
  algorithm: Algorithm,
  seed: BitArray,
  size: Int,
  count: Int,
  made: BitArray,
) -> BitArray {
  case bit_array.byte_size(made) >= size {
    True -> bit_array.slice(made, 0, size) |> result.unwrap(made)
    False -> {
      let more = digest.hash(algorithm, <<seed:bits, count:32>>)
      masking(algorithm, seed, size, count + 1, <<made:bits, more:bits>>)
    }
  }
}

fn filled(byte: Int, count: Int) -> BitArray {
  list.repeat(<<byte>>, count) |> bit_array.concat
}

fn without_zeros(bytes: BitArray, kept: BitArray) -> BitArray {
  case bytes {
    <<0, rest:bits>> -> without_zeros(rest, kept)
    <<byte, rest:bits>> -> without_zeros(rest, <<kept:bits, byte>>)
    _ -> kept
  }
}

/// what two halves of one exchange share: a random number below the modulus, and
/// that number encrypted
pub fn encapsulate(
  key: Key,
  random: BitArray,
) -> Result(#(BitArray, BitArray), Nil) {
  case key {
    key.Rsa(modulus:, use_: key.AnyUse, ..) -> {
      let size = bit_array.byte_size(der.unsigned_bytes(modulus))
      let secret = der.padded(1 + der.number(random) % { modulus - 2 }, size)
      raw(key, False, secret) |> result.map(fn(sealed) { #(secret, sealed) })
    }
    _ -> Error(Nil)
  }
}

@external(erlang, "crypto", "exor")
fn exor(one: BitArray, other: BitArray) -> BitArray

@external(erlang, "spark_keys_ffi", "rsa")
fn raw(key: Key, private: Bool, block: BitArray) -> Result(BitArray, Nil)
