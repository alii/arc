//// signatures, with the rules that openssl has for them

import gleam/bit_array
import gleam/bool
import gleam/int
import gleam/option.{None, Some}
import gleam/result
import gleam/string
import spark/crypto/digest
import spark/crypto/eddsa
import spark/crypto/key.{type Key}
import spark/crypto/prime
import spark/crypto/quantum
import spark/crypto/sm2
import spark/tls/der

/// openssl's numbers
pub const pkcs1 = 1

pub const pss = 6

/// not one of openssl's: it asks a key of the sm2 curve for that kind of
/// signature rather than ecdsa
pub const sm2 = 100

/// how a signature is made. A `padding` of 0 is the key's own, and so is no
/// `salt`, which only counts for pss. Only some kinds of key take a `context`,
/// of at most 255 bytes
pub type Scheme {
  Scheme(
    digest: String,
    padding: Int,
    salt: option.Option(Int),
    context: BitArray,
  )
}

/// whether making this signature takes random numbers
pub fn is_random(key: Key, scheme: Scheme) -> Bool {
  case key {
    key.Dsa(..) | key.Ec(..) | key.Quantum(..) -> True
    key.Rsa(..) -> padding(key, scheme) == pss
    key.Edwards(..) | key.Dh(..) -> False
  }
}

/// `data` is what to sign for the kinds that do all of it themselves, and its
/// digest for dsa, ecdsa and rsa.
/// An error is openssl's reason
pub fn sign(
  key: Key,
  scheme: Scheme,
  data: BitArray,
) -> Result(BitArray, String) {
  use how <- result.try(check(key, scheme, signs: True))
  case key {
    key.Ec(curve:, private: Some(private), ..) if curve.name == "SM2" -> {
      let private = der.number(private)
      let #(r, s) = case how {
        Sm2 -> sm2.sign(curve, private, data)
        _ -> sm2.sign_ecdsa(curve, private, data)
      }
      Ok(der.sequence([der.write_integer(r), der.write_integer(s)]))
    }
    key.Quantum(kind:, private: Some(private), ..) -> {
      let random = prime.random_bytes(quantum.salt_size(kind))
      quantum.sign(kind, private, scheme.context, data, random)
      |> result.replace_error("provider signature failure")
    }
    key.Edwards(..) if scheme.context != <<>> ->
      eddsa.sign(key, scheme.context, data) |> result.replace_error(no_context)
    _ -> {
      let #(how, data) = widened(key, how, data)
      make(key, how, data) |> result.replace_error("provider signature failure")
    }
  }
}

pub fn verify(
  key: Key,
  scheme: Scheme,
  data: BitArray,
  signature: BitArray,
) -> Result(Bool, String) {
  use how <- result.try(check(key, scheme, signs: False))
  case key {
    key.Ec(curve:, point:, ..) if curve.name == "SM2" -> {
      let verified = {
        use #(r, s) <- result.map(numbers(signature))
        case how {
          Sm2 -> sm2.verify(curve, point, data, r, s)
          _ -> sm2.verify_ecdsa(curve, point, data, r, s)
        }
      }
      Ok(result.unwrap(verified, False))
    }
    key.Quantum(kind:, public:, ..) ->
      Ok(quantum.verify(kind, public, scheme.context, data, signature))
    key.Edwards(..) if scheme.context != <<>> ->
      eddsa.verify(key, scheme.context, data, signature)
      |> result.replace_error(no_context)
    _ -> {
      let #(how, data) = widened(key, how, data)
      Ok(is_made(key, how, data, signature) && !eddsa.is_weak(key, signature))
    }
  }
}

// dsa and ecdsa take as many bits from the start of a digest as their numbers
// have. Erlang only takes a digest that it knows, so one that it doesn't is
// passed off as a sha512 that starts with the same bits
fn widened(key: Key, how: How, data: BitArray) -> #(How, BitArray) {
  case how, number_bits(key) {
    Digested(algorithm), Ok(bits) ->
      case digest.is_known(algorithm), digest.algorithm("sha512") {
        False, Ok(sha512) -> {
          let spare = int.max(bit_array.bit_size(data) - bits, 0)
          let number = int.bitwise_shift_right(der.number(data), spare)
          let number = int.bitwise_shift_left(number, int.max(512 - bits, 0))
          #(Digested(sha512), <<number:512>>)
        }
        _, _ -> #(how, data)
      }
    _, _ -> #(how, data)
  }
}

/// what's settled about a signature before it's made
pub type How {
  Plain
  Digested(digest.Algorithm)
  Sm2
  Pss(digest: digest.Algorithm, mask: digest.Algorithm, salt: Int)
}

/// the digest that a key is used with when nothing else is said
pub fn default_digest(key: Key) -> String {
  case key {
    key.Rsa(use_: key.PssOnly(Some(limits)), ..) -> digest.name(limits.hash)
    key.Edwards(..) | key.Quantum(..) -> ""
    _ -> "sha256"
  }
}

fn padding(key: Key, scheme: Scheme) -> Int {
  case scheme.padding, key {
    0, key.Rsa(use_: key.PssOnly(_), ..) -> pss
    0, _ -> pkcs1
    padding, _ -> padding
  }
}

const no_context = "context not supported"

fn takes_context(key: Key) -> Bool {
  case key {
    key.Edwards(..) | key.Quantum(..) -> True
    key.Rsa(..) | key.Dsa(..) | key.Ec(..) | key.Dh(..) -> False
  }
}

fn check(key: Key, scheme: Scheme, signs signs: Bool) -> Result(How, String) {
  let algorithm = digest.algorithm(scheme.digest)
  use <- bool.guard(
    scheme.context != <<>> && !takes_context(key),
    Error(no_context),
  )
  case key, algorithm {
    key.Edwards(kind: key.X25519, ..), _
    | key.Edwards(kind: key.X448, ..), _
    | key.Dh(..), _
    -> Error("operation not supported for this keytype")
    key.Quantum(kind: quantum.MlKem(_), ..), _ ->
      Error("operation not supported for this keytype")
    key.Edwards(..), Error(Nil) | key.Quantum(..), Error(Nil) -> Ok(Plain)
    key.Edwards(..), Ok(_) | key.Quantum(..), Ok(_) -> Error("invalid digest")
    _, Error(Nil) -> Error("invalid digest")
    key.Ec(..), Ok(_) if scheme.padding == sm2 ->
      case string.lowercase(scheme.digest) {
        "sm3" -> Ok(Sm2)
        _ -> Error("invalid digest")
      }
    key.Dsa(..), Ok(algorithm) | key.Ec(..), Ok(algorithm) ->
      case digest.is_shake(algorithm) {
        True -> Error("invalid digest")
        False -> Ok(Digested(algorithm))
      }
    key.Rsa(use_:, ..), Ok(algorithm) -> {
      let padding = padding(key, scheme)
      use <- bool.guard(padding == 3, Error("invalid padding mode"))
      use <- bool.guard(
        { padding != pkcs1 && padding != pss }
          || { use_ != key.AnyUse && padding != pss },
        Error("illegal or unsupported padding mode"),
      )
      use <- bool.guard(
        !digest.signs_with_rsa(algorithm),
        Error("digest not allowed"),
      )
      let size = digest.size(algorithm)
      case padding == pss {
        True -> check_pss(key, scheme, algorithm, size, signs)
        False -> {
          let needed = digest.info_size(scheme.digest) + size + 11
          case signs && needed > { key.bits(key) + 7 } / 8 {
            True -> Error("digest too big for rsa key")
            False -> Ok(Digested(algorithm))
          }
        }
      }
    }
  }
}

fn check_pss(
  key: Key,
  scheme: Scheme,
  algorithm: digest.Algorithm,
  size: Int,
  signs: Bool,
) -> Result(How, String) {
  // how much the key has room for
  let most = { key.bits(key) + 6 } / 8 - size - 2
  use #(mask, least) <- result.try(case key {
    key.Rsa(use_: key.PssOnly(Some(limits)), ..) ->
      case
        digest.algorithm(digest.name(limits.hash)) == Ok(algorithm),
        digest.algorithm(digest.name(limits.mgf_hash))
      {
        True, Ok(mask) -> Ok(#(mask, Some(limits.salt)))
        _, _ -> Error("digest not allowed")
      }
    _ -> Ok(#(algorithm, None))
  })
  let wanted = case scheme.salt, least {
    Some(salt), _ -> salt
    None, Some(least) if signs -> least
    None, _ -> -4
  }
  let salt = case wanted {
    -1 -> size
    // openssl finds out by itself how long it is when it verifies
    _ if wanted < 0 && !signs -> -2
    -4 -> int.min(size, most)
    _ if wanted < 0 -> most
    _ -> wanted
  }
  use <- bool.guard(wanted < -4, Error("invalid salt length"))
  use <- bool.guard(
    salt >= 0 && salt < option.unwrap(least, 0),
    Error("pss saltlen too small"),
  )
  use <- bool.guard(
    signs && { most < 0 || salt > most },
    Error("data too large for key size"),
  )
  Ok(Pss(digest: algorithm, mask:, salt:))
}

// ---- the two ways to write down the numbers of a dsa or ecdsa signature ----

/// how many bytes one of them takes, for the kinds of key that have them
pub fn number_size(key: Key) -> Result(Int, Nil) {
  use bits <- result.map(number_bits(key))
  { bits + 7 } / 8
}

fn number_bits(key: Key) -> Result(Int, Nil) {
  case key {
    key.Dsa(q:, ..) -> Ok(key.bit_size(der.unsigned_bytes(q)))
    key.Ec(curve:, ..) -> Ok(key.bit_size(der.unsigned_bytes(curve.order)))
    _ -> Error(Nil)
  }
}

/// one after the other, as ieee p1363 has it
pub fn to_p1363(signature: BitArray, size: Int) -> Result(BitArray, Nil) {
  use #(r, s) <- result.map(numbers(signature))
  <<der.padded(r, size):bits, der.padded(s, size):bits>>
}

fn numbers(signature: BitArray) -> Result(#(Int, Int), Nil) {
  use #(signature, _) <- result.try(der.first(signature))
  case der.open(signature, 0x30) {
    Ok([r, s]) -> {
      use r <- result.try(der.integer(r))
      use s <- result.map(der.integer(s))
      #(r, s)
    }
    _ -> Error(Nil)
  }
}

pub fn from_p1363(signature: BitArray, size: Int) -> Result(BitArray, Nil) {
  case signature {
    <<r:bytes-size(size), s:bytes-size(size)>> ->
      Ok(
        der.sequence([
          der.write_integer(der.number(r)),
          der.write_integer(der.number(s)),
        ]),
      )
    _ -> Error(Nil)
  }
}

@external(erlang, "spark_keys_ffi", "sign")
fn make(key: Key, how: How, data: BitArray) -> Result(BitArray, Nil)

@external(erlang, "spark_keys_ffi", "verify")
fn is_made(key: Key, how: How, data: BitArray, signature: BitArray) -> Bool
