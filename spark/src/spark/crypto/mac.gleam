//// message authentication codes, by openssl's names for them

import arc/rt/utf8
import gleam/bit_array
import gleam/bool
import gleam/int
import gleam/list
import gleam/option.{type Option}
import gleam/result
import gleam/string
import spark/crypto/cipher
import spark/crypto/digest
import spark/crypto/sponge
import spark/tls/der

pub type Options {
  Options(
    digest: Option(String),
    cipher: Option(String),
    iv: Option(BitArray),
    customization: Option(BitArray),
    salt: Option(BitArray),
    size: Option(Int),
  )
}

pub type Fault {
  /// there is no code of that name
  Unknown
  /// node's message about an option
  Refused(message: String)
  /// openssl's reason, or nothing if it doesn't give one
  Failed(reason: String)
}

pub const names = [
  "blake2bmac", "blake2smac", "cmac", "gmac", "hmac", "kmac-128", "kmac-256",
  "kmac128", "kmac256", "poly1305", "siphash",
]

pub fn run(
  name: String,
  key: BitArray,
  options: Options,
  data: BitArray,
) -> Result(BitArray, Fault) {
  let Options(digest:, cipher:, iv:, customization:, salt:, size:) = options
  let key_size = bit_array.byte_size(key)
  let filled = option.unwrap(_, <<>>)
  case utf8.lowercase(name) {
    "hmac" -> {
      use digest <- needed(digest, "options.digest' is required for HMAC")
      use <- only(name, options, ["digest"])
      use algorithm <- result.try(
        digest_named(digest) |> result.replace_error(Failed("unsupported")),
      )
      use <- bool.guard(digest.is_shake(algorithm), Error(Failed("")))
      Ok(digest.hmac(algorithm, key, data))
    }
    "cmac" -> {
      use cipher <- needed(cipher, "options.cipher' is required for CMAC")
      use <- only(name, options, ["cipher"])
      use cipher <- result.try(cipher_named(cipher))
      use <- bool.guard(
        cipher.mode != cipher.Cbc,
        Error(Failed("invalid mode")),
      )
      use <- bool.guard(
        key_size != cipher.key_size,
        Error(Failed("invalid key length of cipher")),
      )
      cmac(cipher, key, data) |> result.replace_error(Failed(""))
    }
    "gmac" -> {
      use cipher <- needed(cipher, "options.cipher' is required for GMAC")
      let missing = "options.iv' must be non-empty for GMAC"
      use iv <- needed(iv, missing)
      use <- bool.guard(iv == <<>>, Error(Refused("The property '" <> missing)))
      use <- only(name, options, ["cipher", "iv"])
      use cipher <- result.try(cipher_named(cipher))
      use <- bool.guard(
        cipher.mode != cipher.Gcm,
        Error(Failed("invalid mode")),
      )
      use <- bool.guard(
        bit_array.byte_size(iv) > 128,
        Error(Failed("invalid iv length")),
      )
      use <- bool.guard(
        key_size != cipher.key_size,
        Error(Failed("invalid key length")),
      )
      let ended =
        cipher.start(cipher, key, iv, True, 16)
        |> result.try(cipher.add_aad(_, data))
        |> result.map(cipher.finish)
      case ended {
        Ok(cipher.Ended(tag:, ..)) -> Ok(tag)
        _ -> Error(Failed(""))
      }
    }
    "kmac128" | "kmac-128" -> kmac(name, options, sponge.Bits128, 32, key, data)
    "kmac256" | "kmac-256" -> kmac(name, options, sponge.Bits256, 64, key, data)
    "blake2bmac" -> {
      use size <- blake2(name, options, 64, 16, key_size)
      blake2b(size, key, filled(salt), filled(customization), data)
    }
    "blake2smac" -> {
      use size <- blake2(name, options, 32, 8, key_size)
      blake2s(size, key, filled(salt), filled(customization), data)
    }
    "poly1305" -> {
      use <- only(name, options, [])
      use <- bool.guard(key_size != 32, Error(Failed("invalid key length")))
      Ok(poly1305(key, data))
    }
    "siphash" -> {
      use <- only(name, options, ["outputLength"])
      use <- bool.guard(key_size != 16, Error(Failed("")))
      case option.unwrap(size, 16) {
        0 ->
          Error(Refused(
            "The property 'options.outputLength' was not honored by MAC "
            <> name,
          ))
        8 as size | 16 as size -> Ok(siphash(key, data, size))
        _ -> Error(Failed(""))
      }
    }
    _ -> Error(Unknown)
  }
}

fn needed(
  option: Option(a),
  message: String,
  next: fn(a) -> Result(b, Fault),
) -> Result(b, Fault) {
  option.to_result(option, Refused("The property '" <> message))
  |> result.try(next)
}

// refuses the first option that is set and isn't one of those
fn only(
  name: String,
  options: Options,
  known: List(String),
  next: fn() -> Result(a, Fault),
) -> Result(a, Fault) {
  let set = [
    #("digest", option.is_some(options.digest)),
    #("cipher", option.is_some(options.cipher)),
    #("iv", option.is_some(options.iv)),
    #("customization", option.is_some(options.customization)),
    #("salt", option.is_some(options.salt)),
    #("outputLength", option.is_some(options.size)),
  ]
  case list.find(set, fn(it) { it.1 && !list.contains(known, it.0) }) {
    Ok(#(option, _)) ->
      Error(Refused(
        "The property 'options."
        <> option
        <> "' is not supported by MAC "
        <> name,
      ))
    Error(Nil) -> next()
  }
}

// the names of what a digest signs with aren't names of the digest here
fn digest_named(name: String) -> Result(digest.Algorithm, Nil) {
  let lower = utf8.lowercase(name)
  case string.contains(lower, "rsa") || lower == "dss1" {
    True -> Error(Nil)
    False -> digest.algorithm(name)
  }
}

fn cipher_named(name: String) -> Result(cipher.Cipher, Fault) {
  cipher.by_name(name) |> result.replace_error(Failed("unsupported"))
}

// RFC 4493, where the last block is marked by whether it is a whole one
fn cmac(
  cipher: cipher.Cipher,
  key: BitArray,
  data: BitArray,
) -> Result(BitArray, Nil) {
  let size = cipher.block_size
  let bits = size * 8
  use state <- result.map(cipher.start(cipher, key, <<0:size(bits)>>, True, 0))
  let encrypt = fn(data) {
    cipher.update(cipher.set_padding(state, False), data).1
  }
  let double = fn(block: BitArray) {
    let feedback = case size {
      8 -> 0x1b
      _ -> 0x87
    }
    let doubled = der.number(block) * 2
    case int.bitwise_shift_right(doubled, bits) {
      0 -> <<doubled:size(bits)>>
      _ -> <<int.bitwise_exclusive_or(doubled, feedback):size(bits)>>
    }
  }
  let whole = double(encrypt(<<0:size(bits)>>))
  let length = bit_array.byte_size(data)
  let last = case length % size {
    0 if length > 0 -> size
    last -> last
  }
  let #(before, rest) = split(data, length - last)
  let marked = case last == size {
    True -> xor(rest, whole)
    False -> {
      let zeros = bits - last * 8 - 8
      xor(<<rest:bits, 0x80, 0:size(zeros)>>, double(whole))
    }
  }
  let sealed = encrypt(<<before:bits, marked:bits>>)
  split(sealed, bit_array.byte_size(sealed) - size).1
}

fn split(bytes: BitArray, at: Int) -> #(BitArray, BitArray) {
  case bytes {
    <<before:bytes-size(at), rest:bytes>> -> #(before, rest)
    _ -> #(bytes, <<>>)
  }
}

@external(erlang, "crypto", "exor")
fn xor(one: BitArray, other: BitArray) -> BitArray

fn kmac(
  name: String,
  options: Options,
  strength: sponge.Strength,
  usual: Int,
  key: BitArray,
  data: BitArray,
) -> Result(BitArray, Fault) {
  use <- only(name, options, ["customization", "outputLength"])
  let size = option.unwrap(options.size, usual)
  let customization = option.unwrap(options.customization, <<>>)
  let key_size = bit_array.byte_size(key)
  use <- bool.guard(size > 2_097_151, Error(Failed("invalid output length")))
  use <- bool.guard(
    bit_array.byte_size(customization) > 512,
    Error(Failed("invalid custom length")),
  )
  use <- bool.guard(
    key_size < 4 || key_size > 512,
    Error(Failed("invalid key length")),
  )
  Ok(sponge.kmac(strength, key, customization, data, size, False))
}

fn blake2(
  name: String,
  options: Options,
  most: Int,
  room: Int,
  key_size: Int,
  next: fn(Int) -> BitArray,
) -> Result(BitArray, Fault) {
  use <- only(name, options, ["customization", "salt", "outputLength"])
  let size = option.unwrap(options.size, most)
  let too_long = fn(bytes) {
    bit_array.byte_size(option.unwrap(bytes, <<>>)) > room
  }
  use <- bool.guard(
    size < 1 || size > most,
    Error(Failed("not xof or invalid length")),
  )
  use <- bool.guard(
    too_long(options.customization),
    Error(Failed("invalid custom length")),
  )
  use <- bool.guard(
    too_long(options.salt),
    Error(Failed("invalid salt length")),
  )
  use <- bool.guard(
    key_size < 1 || key_size > most,
    Error(Failed("invalid key length")),
  )
  Ok(next(size))
}

@external(erlang, "spark_blake2_ffi", "blake2b")
fn blake2b(
  size: Int,
  key: BitArray,
  salt: BitArray,
  person: BitArray,
  data: BitArray,
) -> BitArray

@external(erlang, "spark_blake2_ffi", "blake2s")
fn blake2s(
  size: Int,
  key: BitArray,
  salt: BitArray,
  person: BitArray,
  data: BitArray,
) -> BitArray

@external(erlang, "spark_crypto_ffi", "poly1305")
fn poly1305(key: BitArray, data: BitArray) -> BitArray

// ---- siphash 2-4 ----

fn siphash(key: BitArray, data: BitArray, size: Int) -> BitArray {
  let #(k0, k1) = split(key, 8)
  let k0 = little(k0)
  let k1 = little(k1)
  let wide = case size {
    16 -> 0xee
    _ -> 0
  }
  let xor = int.bitwise_exclusive_or
  let start = #(
    xor(k0, 0x736f6d6570736575),
    xor(k1, 0x646f72616e646f6d) |> xor(wide),
    xor(k0, 0x6c7967656e657261),
    xor(k1, 0x7465646279746573),
  )
  let #(v0, v1, v2, v3) =
    siphash_words(start, data, bit_array.byte_size(data) % 256)
  let end = case size {
    16 -> 0xee
    _ -> 0xff
  }
  let state = siphash_rounds(#(v0, v1, xor(v2, end), v3), 4)
  let sum = fn(state: #(Int, Int, Int, Int)) {
    xor(state.0, state.1) |> xor(state.2) |> xor(state.3)
  }
  case size {
    16 -> {
      let more =
        siphash_rounds(#(state.0, xor(state.1, 0xdd), state.2, state.3), 4)
      <<sum(state):64-little, sum(more):64-little>>
    }
    _ -> <<sum(state):64-little>>
  }
}

// the last word is the rest of the data and how much there was in all
fn siphash_words(state, data: BitArray, length: Int) {
  case data {
    <<word:64-little, rest:bytes>> ->
      siphash_words(siphash_word(state, word), rest, length)
    _ -> {
      let zeros = 56 - bit_array.bit_size(data)
      siphash_word(state, little(<<data:bits, 0:size(zeros), length>>))
    }
  }
}

@external(erlang, "binary", "decode_unsigned")
fn decode(bytes: BitArray, endianness: Endianness) -> Int

type Endianness {
  Little
}

fn little(bytes: BitArray) -> Int {
  decode(bytes, Little)
}

fn siphash_word(state: #(Int, Int, Int, Int), word: Int) {
  let #(v0, v1, v2, v3) = state
  let #(v0, v1, v2, v3) =
    siphash_rounds(#(v0, v1, v2, int.bitwise_exclusive_or(v3, word)), 2)
  #(int.bitwise_exclusive_or(v0, word), v1, v2, v3)
}

fn siphash_rounds(state: #(Int, Int, Int, Int), count: Int) {
  use <- bool.guard(count == 0, state)
  let #(v0, v1, v2, v3) = state
  let v0 = word(v0 + v1)
  let v1 = int.bitwise_exclusive_or(left(v1, 13), v0)
  let v0 = left(v0, 32)
  let v2 = word(v2 + v3)
  let v3 = int.bitwise_exclusive_or(left(v3, 16), v2)
  let v0 = word(v0 + v3)
  let v3 = int.bitwise_exclusive_or(left(v3, 21), v0)
  let v2 = word(v2 + v1)
  let v1 = int.bitwise_exclusive_or(left(v1, 17), v2)
  siphash_rounds(#(v0, v1, left(v2, 32), v3), count - 1)
}

fn word(number: Int) -> Int {
  int.bitwise_and(number, 0xffffffffffffffff)
}

fn left(number: Int, by: Int) -> Int {
  word(int.bitwise_shift_left(number, by))
  + int.bitwise_shift_right(number, 64 - by)
}
