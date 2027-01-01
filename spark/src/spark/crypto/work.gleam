//// what takes random numbers that nobody may see, not even the script, or so
//// long that the script may want to do something else. Spark leaves each of
//// these to its embedder, and one that runs on Erlang can answer with `perform`

import gleam/option.{type Option}
import gleam/result
import spark/crypto/derivation
import spark/crypto/digest
import spark/crypto/generate.{type Recipe}
import spark/crypto/key
import spark/crypto/signing
import spark/tls/der

pub type Work {
  /// sign with a key that's a PrivateKeyInfo. `data` has been through the digest
  /// already if its kind has one, and the numbers are openssl's
  Sign(
    key: BitArray,
    digest: String,
    padding: Int,
    salt: Option(Int),
    context: BitArray,
    data: BitArray,
  )
  /// a new key, as a PrivateKeyInfo
  MakeKey(recipe: Recipe)
  /// a new prime. Dividing it by `add`, if that isn't 0, leaves `remainder`
  MakePrime(bits: Int, safe: Bool, add: Int, remainder: Option(Int))
  Pbkdf2(
    digest: String,
    password: BitArray,
    salt: BitArray,
    iterations: Int,
    size: Int,
  )
  Scrypt(
    password: BitArray,
    salt: BitArray,
    cost: Int,
    block_size: Int,
    parallel: Int,
    size: Int,
  )
  /// `kind` is openssl's number, and `memory` is in kibibytes
  Argon2(
    kind: Int,
    password: BitArray,
    salt: BitArray,
    secret: BitArray,
    extra: BitArray,
    lanes: Int,
    memory: Int,
    passes: Int,
    size: Int,
  )
}

/// an error is openssl's reason
pub fn perform(work: Work) -> Result(BitArray, String) {
  case work {
    Sign(key:, digest:, padding:, salt:, context:, data:) -> {
      use key <- result.try(
        key.read_private(key) |> result.replace_error("unsupported"),
      )
      signing.sign(
        key,
        signing.Scheme(digest:, padding:, salt:, context:),
        data,
      )
    }
    MakeKey(recipe:) -> {
      use key <- result.try(generate.run(recipe))
      key.write_private(key) |> result.replace_error("internal error")
    }
    MakePrime(bits:, safe:, add:, remainder:) ->
      generate.prime(bits, safe, add, remainder)
      |> result.map(der.unsigned_bytes)
    Pbkdf2(digest:, password:, salt:, iterations:, size:) -> {
      use algorithm <- result.map(
        digest.algorithm(digest) |> result.replace_error("invalid digest"),
      )
      derivation.pbkdf2(algorithm, password, salt, iterations, size)
    }
    Scrypt(password:, salt:, cost:, block_size:, parallel:, size:) ->
      Ok(derivation.scrypt(password, salt, cost, block_size, parallel, size))
    Argon2(
      kind:,
      password:,
      salt:,
      secret:,
      extra:,
      lanes:,
      memory:,
      passes:,
      size:,
    ) ->
      Ok(derivation.argon2(
        kind,
        password,
        salt,
        secret,
        extra,
        lanes,
        memory,
        passes,
        size,
      ))
  }
}

/// whether the same work always gives the same answer, so that Spark can do it
/// by itself when the script waits for it
pub fn is_pure(work: Work) -> Bool {
  case work {
    Pbkdf2(..) | Scrypt(..) | Argon2(..) -> True
    Sign(..) | MakeKey(..) | MakePrime(..) -> False
  }
}
