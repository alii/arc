//// what's behind a password in PKCS #5, #8 and #12

import gleam/bit_array
import gleam/bool
import gleam/list
import gleam/result
import spark/crypto/cipher.{type Cipher}
import spark/tls/der.{type Der}

pub type Fault {
  /// it isn't written the way that it should be
  Malformed
  WrongPassword
  /// it's locked in a way that node's openssl doesn't know either
  Unsupported
}

/// an algorithm by its object identifier, with its parameters as DER
pub type Algorithm {
  Algorithm(oid: String, params: BitArray)
}

pub type Digest {
  Sha
  Sha224
  Sha256
  Sha384
  Sha512
}

pub fn try(
  result: Result(a, Nil),
  next: fn(a) -> Result(b, Fault),
) -> Result(b, Fault) {
  result |> result.replace_error(Malformed) |> result.try(next)
}

pub fn algorithm(der: Der) -> Result(Algorithm, Fault) {
  case der.open(der, 0x30) {
    Ok([oid]) -> Ok(Algorithm(der.oid(oid.content), <<>>))
    Ok([oid, params]) -> Ok(Algorithm(der.oid(oid.content), params.whole))
    _ -> Error(Malformed)
  }
}

pub fn unlock(
  how: Der,
  bytes: BitArray,
  password: BitArray,
) -> Result(BitArray, Fault) {
  use how <- result.try(algorithm(how))
  use #(params, _) <- try(der.first(how.params))
  use fields <- try(der.open(params, 0x30))
  case how.oid, fields {
    // three keys' worth of DES, the only one of the old ones still allowed
    "1.2.840.113549.1.12.1.3", [salt, rounds] -> {
      use rounds <- try(der.integer(rounds))
      let part = fn(purpose, size) {
        old_key(Sha, password, salt.content, rounds, purpose, size)
      }
      use des <- try(cipher.by_name("des-ede3-cbc"))
      decrypt(des, part(1, 24), part(2, 8), bytes)
    }
    "1.2.840.113549.1.5.13", [derivation, scheme] -> {
      use scheme <- result.try(algorithm(scheme))
      use cipher <- result.try(
        cipher.by_name(scheme.oid)
        |> result.try(check)
        |> result.replace_error(Unsupported),
      )
      use iv <- try(case cipher.iv_size {
        0 -> Ok(<<>>)
        _ -> der.first(scheme.params) |> result.map(fn(it) { { it.0 }.content })
      })
      use <- bool.guard(
        bit_array.byte_size(iv) != cipher.iv_size,
        Error(Malformed),
      )
      use key <- result.try(new_key(derivation, password, cipher.key_size))
      decrypt(cipher, key, iv, bytes)
    }
    _, _ -> Error(Unsupported)
  }
}

/// the ciphers that can be used here
fn check(cipher: Cipher) -> Result(Cipher, Nil) {
  case cipher.mode {
    cipher.Ecb | cipher.Cbc | cipher.Cfb | cipher.Ofb -> Ok(cipher)
    cipher.Ctr if cipher.family == cipher.Sm4 -> Ok(cipher)
    _ -> Error(Nil)
  }
}

/// puts bytes behind a password as openssl does unless it's told otherwise, and
/// gives how that was done and the locked bytes. `salt` is 16 bytes, and `iv` as
/// many as the cipher needs. An error is openssl's reason
pub fn lock(
  cipher: Cipher,
  bytes: BitArray,
  password: BitArray,
  salt: BitArray,
  iv: BitArray,
) -> Result(#(BitArray, BitArray), String) {
  // the short ones aren't told apart
  let cipher = case cipher.mode {
    cipher.Cfb1 | cipher.Cfb8 -> cipher.Cipher(..cipher, mode: cipher.Cfb)
    _ -> cipher
  }
  use oid <- result.try(
    cipher.identifier(cipher)
    |> result.replace_error("cipher has no object identifier"),
  )
  use cipher <- result.map(
    check(cipher) |> result.replace_error("unsupported cipher"),
  )
  let rounds = 2048
  let key = pbkdf2(Sha256, password, salt, rounds, cipher.key_size)
  let prf = der.sequence([der.write_oid("1.2.840.113549.2.9"), der.null])
  let how =
    der.sequence([
      der.write_oid("1.2.840.113549.1.5.13"),
      der.sequence([
        der.sequence([
          der.write_oid("1.2.840.113549.1.5.12"),
          der.sequence([
            der.write_octets(salt),
            der.write_integer(rounds),
            prf,
          ]),
        ]),
        der.sequence([
          der.write_oid(oid),
          der.write_octets(iv),
        ]),
      ]),
    ])
  #(how, encrypt(cipher, key, iv, bytes))
}

/// the key that a password stands for, by pbkdf2
pub fn new_key(
  derivation: Der,
  password: BitArray,
  size: Int,
) -> Result(BitArray, Fault) {
  use derivation <- result.try(algorithm(derivation))
  use #(params, _) <- try(der.first(derivation.params))
  use fields <- try(der.open(params, 0x30))
  case derivation.oid, fields {
    "1.2.840.113549.1.5.12", [salt, rounds, ..rest] -> {
      use rounds <- try(der.integer(rounds))
      use digest <- result.map(case list.filter(rest, is_sequence) {
        [prf, ..] -> algorithm(prf) |> result.try(digest_of)
        [] -> Ok(Sha)
      })
      pbkdf2(digest, password, salt.content, rounds, size)
    }
    _, _ -> Error(Unsupported)
  }
}

fn is_sequence(der: Der) -> Bool {
  der.tag == 0x30
}

pub fn digest_of(algorithm: Algorithm) -> Result(Digest, Fault) {
  case algorithm.oid {
    "1.2.840.113549.2.7" | "1.3.14.3.2.26" -> Ok(Sha)
    "1.2.840.113549.2.8" | "2.16.840.1.101.3.4.2.4" -> Ok(Sha224)
    "1.2.840.113549.2.9" | "2.16.840.1.101.3.4.2.1" -> Ok(Sha256)
    "1.2.840.113549.2.10" | "2.16.840.1.101.3.4.2.2" -> Ok(Sha384)
    "1.2.840.113549.2.11" | "2.16.840.1.101.3.4.2.3" -> Ok(Sha512)
    _ -> Error(Unsupported)
  }
}

pub fn digest_size(digest: Digest) -> Int {
  case digest {
    Sha -> 20
    Sha224 -> 28
    Sha256 -> 32
    Sha384 -> 48
    Sha512 -> 64
  }
}

/// a key out of a block of PEM from before PKCS #8, whose headers say how it's
/// locked
pub fn unlock_old(
  cipher: Cipher,
  iv: BitArray,
  bytes: BitArray,
  password: BitArray,
) -> Result(BitArray, Fault) {
  decrypt(cipher, oldest_key(cipher, iv, password), iv, bytes)
}

pub fn lock_old(
  cipher: Cipher,
  iv: BitArray,
  bytes: BitArray,
  password: BitArray,
) -> BitArray {
  encrypt(cipher, oldest_key(cipher, iv, password), iv, bytes)
}

// openssl's EVP_BytesToKey, one round of md5
fn oldest_key(cipher: Cipher, iv: BitArray, password: BitArray) -> BitArray {
  let assert Ok(salt) = bit_array.slice(iv, 0, 8)
  md5_until(cipher.key_size, <<password:bits, salt:bits>>, <<>>, <<>>)
}

fn md5_until(
  size: Int,
  seed: BitArray,
  last: BitArray,
  done: BitArray,
) -> BitArray {
  case bit_array.slice(done, 0, size) {
    Ok(key) -> key
    Error(Nil) -> {
      let last = hash(Md5, <<last:bits, seed:bits>>)
      md5_until(size, seed, last, <<done:bits, last:bits>>)
    }
  }
}

type Md5 {
  Md5
}

@external(erlang, "crypto", "hash")
fn hash(digest: Md5, data: BitArray) -> BitArray

@external(erlang, "crypto", "pbkdf2_hmac")
fn pbkdf2(
  digest: Digest,
  password: BitArray,
  salt: BitArray,
  rounds: Int,
  size: Int,
) -> BitArray

/// how PKCS #12 made keys before it took up pbkdf2. `purpose` is 1 for a key,
/// 2 for a starting vector and 3 for a mac
@external(erlang, "spark_tls_ffi", "old_key")
pub fn old_key(
  digest: Digest,
  password: BitArray,
  salt: BitArray,
  rounds: Int,
  purpose: Int,
  size: Int,
) -> BitArray

fn decrypt(
  cipher: Cipher,
  key: BitArray,
  iv: BitArray,
  data: BitArray,
) -> Result(BitArray, Fault) {
  cipher.run(cipher, key, iv, data, False)
  |> result.replace_error(WrongPassword)
}

fn encrypt(
  cipher: Cipher,
  key: BitArray,
  iv: BitArray,
  data: BitArray,
) -> BitArray {
  let assert Ok(locked) = cipher.run(cipher, key, iv, data, True)
  locked
}
