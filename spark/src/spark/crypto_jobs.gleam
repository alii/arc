import arc/host.{type Context, type HostMethod, HostMethod}
import arc/rt/types.{
  type JsVal, KBool, KStr, classify, mk_bool, mk_int, mk_null, mk_string,
}
import arc/rt/utf8
import gleam/bit_array
import gleam/bool
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import spark/builtin.{type Builtin, Builtin}
import spark/crypto/agree
import spark/crypto/curve
import spark/crypto/derivation
import spark/crypto/dh
import spark/crypto/digest
import spark/crypto/generate
import spark/crypto/key.{type Key}
import spark/crypto/mac
import spark/crypto/mlkem
import spark/crypto/prime
import spark/crypto/quantum
import spark/crypto/rsa
import spark/crypto/sponge
import spark/crypto/work.{type Work}
import spark/io.{type Io, Crypto}
import spark/js
import spark/natives.{bytes, text, whole}
import spark/tls/certificate
import spark/tls/der

/// the rest of what node's crypto does in c++: making keys and primes, agreeing
/// on secrets, encrypting with rsa, and keys out of passwords
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:crypto_jobs",
    source: js.crypto_jobs,
    natives: fn(io) {
      list.flatten([made(io), agreement(), rsa(), derived(io), codes()])
    },
    dependencies: ["spark:crypto_binding", "node:buffer"],
    optional: [],
    exports: [],
    globals: [],
  )
}

// each of these gives bytes, or openssl's reason why it can't
fn working(
  io: Io,
  name: String,
  read: fn(
    Context(host),
    List(JsVal),
    fn(Work, Context(host)) -> #(Result(JsVal, JsVal), Context(host)),
  ) -> #(Result(JsVal, JsVal), Context(host)),
) -> List(HostMethod(host)) {
  [
    HostMethod(name, 0, fn(ctx, args, _this) {
      use work, ctx <- read(ctx, args)
      case work.is_pure(work) {
        True -> give_bytes_or_reason(ctx, work.perform(work))
        False -> io.ask(io, ctx, Crypto(work))
      }
    }),
    HostMethod(name <> "Later", 0, fn(ctx, args, _this) {
      use work, ctx <- read(ctx, args)
      io.ask_later(io, ctx, Crypto(work))
    }),
  ]
}

// ---- new keys and primes ----

fn made(io: Io) -> List(HostMethod(host)) {
  list.flatten([
    [
      // whether a digest has an object identifier
      HostMethod("hasNumber", 1, fn(ctx, args, _this) {
        use name, ctx <- text(ctx, args, 0)
        #(Ok(mk_bool(oid(name) != "")), ctx)
      }),
    ],
    // the kind of key, and then what `recipe` takes for that kind. Gives a
    // PrivateKeyInfo
    working(io, "makeKey", fn(ctx, args, next) {
      use kind, ctx <- text(ctx, args, 0)
      case recipe(ctx, kind, list.drop(args, 1)) {
        Ok(recipe) -> next(work.MakeKey(recipe:), ctx)
        Error(Nil) -> host.type_error(ctx, "expected what a key is made from")
      }
    }),
    // how many bits, whether half of it is a prime too, and two numbers as
    // bytes or null: what to divide it by, and what that leaves
    working(io, "makePrime", fn(ctx, args, next) {
      use bits, ctx <- whole(ctx, args, 0)
      let add = number(ctx, args, 2) |> option.unwrap(0)
      let remainder = number(ctx, args, 3)
      next(work.MakePrime(bits:, safe: truth(args, 1), add:, remainder:), ctx)
    }),
    [
      // a number as bytes, and how many rounds of looking
      HostMethod("isPrime", 2, fn(ctx, args, _this) {
        use candidate, ctx <- bytes(ctx, args, 0)
        use rounds, ctx <- whole(ctx, args, 1)
        #(Ok(mk_bool(prime.is_prime(der.number(candidate), rounds))), ctx)
      }),
    ],
  ])
}

fn recipe(
  ctx: Context(host),
  kind: String,
  args: List(JsVal),
) -> Result(generate.Recipe, Nil) {
  let whole = fn(at) {
    natives.number(host.arg_at(args, at)) |> option.to_result(Nil)
  }
  case kind {
    "rsa" -> {
      use bits <- result.try(whole(0))
      use exponent <- result.map(whole(1))
      generate.Rsa(bits:, exponent:, use_: key.AnyUse)
    }
    // and the two digests and the size of the salt, if there are limits
    "rsa-pss" -> {
      use bits <- result.try(whole(0))
      use exponent <- result.map(whole(1))
      let limits = case
        classify(host.arg_at(args, 2)),
        classify(host.arg_at(args, 3)),
        whole(4)
      {
        KStr(hash), KStr(mgf_hash), Ok(salt) ->
          Some(key.PssLimits(hash: oid(hash), mgf_hash: oid(mgf_hash), salt:))
        _, _, _ -> None
      }
      generate.Rsa(bits:, exponent:, use_: key.PssOnly(limits))
    }
    "dsa" -> {
      use bits <- result.map(whole(0))
      generate.Dsa(bits:, divisor: natives.number(host.arg_at(args, 1)))
    }
    // the prime as bytes or its size, and the generator as bytes
    "dh" -> {
      use g <- result.try(number(ctx, args, 1) |> option.to_result(Nil))
      case number(ctx, args, 0) {
        Some(p) -> Ok(generate.Dh(p:, g:))
        None -> {
          use bits <- result.map(whole(0))
          generate.DhOfSize(bits:, generator: g)
        }
      }
    }
    "ec" ->
      case classify(host.arg_at(args, 0)) {
        KStr(curve) -> Ok(generate.Ec(curve:, explicit: truth(args, 1)))
        _ -> Error(Nil)
      }
    _ ->
      case key.edwards_named(kind) {
        Ok(kind) -> Ok(generate.Edwards(kind))
        Error(Nil) -> quantum.named(kind) |> result.map(generate.Quantum)
      }
  }
}

fn oid(name: String) -> String {
  digest.algorithm(name) |> result.try(digest.oid) |> result.unwrap("")
}

// ---- agreeing on a secret ----

fn agreement() -> List(HostMethod(host)) {
  [
    // the private key of one and the public key of the other, both as DER
    HostMethod("agree", 2, fn(ctx, args, _this) {
      use private, ctx <- key(ctx, args, 0, True)
      use public, ctx <- key(ctx, args, 1, False)
      give_bytes_or_reason(ctx, agree.secret(private, public))
    }),
    // a public key, and a private one of the same kind, or random bytes for rsa.
    // Gives the secret and what goes to the other side, or null
    HostMethod("encapsulate", 2, fn(ctx, args, _this) {
      use public, ctx <- key(ctx, args, 0, False)
      let made = case public {
        key.Rsa(..) -> {
          use random <- result.try(
            host.bytes(ctx, host.arg_at(args, 1)) |> option.to_result(Nil),
          )
          rsa.encapsulate(public, random)
        }
        key.Quantum(kind: quantum.MlKem(kind), public:, ..) -> {
          use random <- result.map(
            host.bytes(ctx, host.arg_at(args, 1)) |> option.to_result(Nil),
          )
          let #(ciphertext, secret) = mlkem.encapsulate(kind, public, random)
          #(secret, ciphertext)
        }
        _ -> {
          use der <- result.try(
            host.bytes(ctx, host.arg_at(args, 1)) |> option.to_result(Nil),
          )
          use ephemeral <- result.try(key.read_private(der))
          agree.encapsulate(public, ephemeral)
        }
      }
      case made {
        Ok(#(secret, ciphertext)) -> {
          let #(secret, ctx) = host.array_buffer(ctx, secret)
          let #(ciphertext, ctx) = host.array_buffer(ctx, ciphertext)
          give_list(ctx, [secret, ciphertext])
        }
        Error(Nil) -> #(Ok(mk_null()), ctx)
      }
    }),
    HostMethod("decapsulate", 2, fn(ctx, args, _this) {
      use private, ctx <- key(ctx, args, 0, True)
      use ciphertext, ctx <- bytes(ctx, args, 1)
      give_bytes_or_null(ctx, agree.decapsulate(private, ciphertext))
    }),
    // the prime of one of node's groups, or null
    HostMethod("dhPrime", 1, fn(ctx, args, _this) {
      use name, ctx <- text(ctx, args, 0)
      give_bytes_or_null(
        ctx,
        dh.named(name)
          |> result.map(fn(group) { der.unsigned_bytes(group.p) }),
      )
    }),
    // the rest take a prime and a generator first, and every number as bytes
    HostMethod("dhCheck", 2, fn(ctx, args, _this) {
      use group, ctx <- dh_group(ctx, args)
      #(Ok(mk_int(dh.check(group))), ctx)
    }),
    HostMethod("dhPublic", 3, fn(ctx, args, _this) {
      use group, ctx <- dh_group(ctx, args)
      use private, ctx <- bytes(ctx, args, 2)
      give_bytes_or_null(
        ctx,
        dh.public_of(group, der.number(private))
          |> result.map(der.unsigned_bytes),
      )
    }),
    // a private number and the public one of the other side
    HostMethod("dhSecret", 4, fn(ctx, args, _this) {
      use group, ctx <- dh_group(ctx, args)
      use private, ctx <- bytes(ctx, args, 2)
      use peer, ctx <- bytes(ctx, args, 3)
      let secret =
        dh.secret(group, der.number(private), der.number(peer))
        |> result.map_error(fn(fault) {
          case fault {
            dh.TooSmall -> "too small"
            dh.TooLarge -> "too large"
            dh.Invalid -> "invalid"
            dh.Failed -> "failed"
          }
        })
      give_bytes_or_reason(ctx, secret)
    }),
    // both numbers of a dh key that's a PrivateKeyInfo, the private one first
    HostMethod("dhNumbers", 1, fn(ctx, args, _this) {
      use key, ctx <- key(ctx, args, 0, True)
      case key {
        key.Dh(public:, private: Some(private), ..) -> {
          let #(private, ctx) =
            host.array_buffer(ctx, der.unsigned_bytes(private))
          let #(public, ctx) =
            host.array_buffer(ctx, der.unsigned_bytes(public))
          give_list(ctx, [private, public])
        }
        _ -> host.type_error(ctx, "expected a dh key")
      }
    }),
    // these take the name of a curve first. A private number, and its point
    HostMethod("curvePublic", 2, fn(ctx, args, _this) {
      use curve, ctx <- curve(ctx, args)
      use private, ctx <- bytes(ctx, args, 1)
      let private = der.number(private)
      let made = {
        use <- bool.guard(private >= curve.order, Error(Nil))
        der.padded(private, curve.order_size(curve))
        |> curve.public_of(curve, _)
      }
      give_bytes_or_null(ctx, made)
    }),
    // a private number and the point of the other side
    HostMethod("curveSecret", 3, fn(ctx, args, _this) {
      use curve, ctx <- curve(ctx, args)
      use private, ctx <- bytes(ctx, args, 1)
      use point, ctx <- bytes(ctx, args, 2)
      let secret = {
        use point <- result.try(curve.whole_point(curve, point))
        curve.shared_secret(
          curve,
          point,
          der.padded(der.number(private), curve.order_size(curve)),
        )
      }
      give_bytes_or_null(ctx, secret)
    }),
    // the whole point, or null if the curve doesn't have it
    HostMethod("curvePoint", 2, fn(ctx, args, _this) {
      use curve, ctx <- curve(ctx, args)
      use point, ctx <- bytes(ctx, args, 1)
      give_bytes_or_null(ctx, curve.whole_point(curve, point))
    }),
  ]
}

fn dh_group(ctx: Context(host), args: List(JsVal), next) {
  use p, ctx <- bytes(ctx, args, 0)
  use g, ctx <- bytes(ctx, args, 1)
  next(dh.group(der.number(p), der.number(g)), ctx)
}

fn curve(ctx: Context(host), args: List(JsVal), next) {
  use name, ctx <- text(ctx, args, 0)
  case curve.by_name(name) {
    Ok(curve) -> next(curve, ctx)
    Error(Nil) -> host.type_error(ctx, "expected a curve")
  }
}

// ---- encrypting with rsa ----

fn rsa() -> List(HostMethod(host)) {
  [
    // a key and whether it's private, what to do with it, "pkcs1", "oaep" or "",
    // the message, two digests and a label for oaep, and random bytes, twice as
    // many as the modulus has. Gives bytes, or openssl's reason
    HostMethod("rsa", 9, fn(ctx, args, _this) {
      use key, ctx <- key(ctx, args, 0, truth(args, 1))
      use operation, ctx <- text(ctx, args, 2)
      use padding, ctx <- text(ctx, args, 3)
      use data, ctx <- bytes(ctx, args, 4)
      use hash, ctx <- text(ctx, args, 5)
      use mgf_hash, ctx <- text(ctx, args, 6)
      use label, ctx <- bytes(ctx, args, 7)
      use random, ctx <- bytes(ctx, args, 8)
      let operation = case operation {
        "encrypt" -> rsa.Encrypt
        "seal" -> rsa.Seal
        "unseal" -> rsa.Unseal
        _ -> rsa.Decrypt
      }
      let padding = case
        padding,
        digest.algorithm(hash),
        digest.algorithm(mgf_hash)
      {
        "pkcs1", _, _ -> Ok(rsa.Pkcs1)
        "oaep", Ok(digest), Ok(mgf_digest) ->
          Ok(rsa.Oaep(digest:, mgf_digest:, label:))
        "oaep", _, _ -> Error("invalid digest")
        _, _, _ -> Ok(rsa.Unpadded)
      }
      let made = {
        use padding <- result.try(padding)
        rsa.run(key, operation, padding, data, random)
      }
      give_bytes_or_reason(ctx, made)
    }),
  ]
}

// ---- keys out of passwords and of other keys ----

fn derived(io: Io) -> List(HostMethod(host)) {
  list.flatten([
    // a digest, a password, a salt, how many rounds, and how many bytes
    working(io, "pbkdf2", fn(ctx, args, next) {
      use digest, ctx <- text(ctx, args, 0)
      use password, ctx <- bytes(ctx, args, 1)
      use salt, ctx <- bytes(ctx, args, 2)
      use iterations, ctx <- whole(ctx, args, 3)
      use size, ctx <- whole(ctx, args, 4)
      next(work.Pbkdf2(digest:, password:, salt:, iterations:, size:), ctx)
    }),
    // a password, a salt, N, r, p, and how many bytes
    working(io, "scrypt", fn(ctx, args, next) {
      use password, ctx <- bytes(ctx, args, 0)
      use salt, ctx <- bytes(ctx, args, 1)
      use cost, ctx <- whole(ctx, args, 2)
      use block_size, ctx <- whole(ctx, args, 3)
      use parallel, ctx <- whole(ctx, args, 4)
      use size, ctx <- whole(ctx, args, 5)
      next(
        work.Scrypt(password:, salt:, cost:, block_size:, parallel:, size:),
        ctx,
      )
    }),
    // openssl's number for the kind, a password, a salt, a secret, more data,
    // and how many lanes, kibibytes, passes and bytes
    working(io, "argon2", fn(ctx, args, next) {
      use kind, ctx <- whole(ctx, args, 0)
      use password, ctx <- bytes(ctx, args, 1)
      use salt, ctx <- bytes(ctx, args, 2)
      use secret, ctx <- bytes(ctx, args, 3)
      use extra, ctx <- bytes(ctx, args, 4)
      use lanes, ctx <- whole(ctx, args, 5)
      use memory, ctx <- whole(ctx, args, 6)
      use passes, ctx <- whole(ctx, args, 7)
      use size, ctx <- whole(ctx, args, 8)
      next(
        work.Argon2(
          kind:,
          password:,
          salt:,
          secret:,
          extra:,
          lanes:,
          memory:,
          passes:,
          size:,
        ),
        ctx,
      )
    }),
    [
      // a digest, a key, a salt, what it's for, and how many bytes
      HostMethod("hkdf", 5, fn(ctx, args, _this) {
        use name, ctx <- text(ctx, args, 0)
        use key, ctx <- bytes(ctx, args, 1)
        use salt, ctx <- bytes(ctx, args, 2)
        use info, ctx <- bytes(ctx, args, 3)
        use size, ctx <- whole(ctx, args, 4)
        give_bytes_or_null(
          ctx,
          digest.algorithm(name)
            |> result.map(derivation.hkdf(_, key, salt, info, size)),
        )
      }),
    ],
  ])
}

// ---- message codes, the digests that only web crypto has, and spkac ----

fn codes() -> List(HostMethod(host)) {
  [
    // a name, a key, a message, and the options: a digest, a cipher, an iv, a
    // customization, a salt and a size. Gives bytes, null if there's no such
    // code, or what's wrong: whether that's node's message, and the message
    HostMethod("mac", 9, fn(ctx, args, _this) {
      use name, ctx <- text(ctx, args, 0)
      use key, ctx <- bytes(ctx, args, 1)
      use data, ctx <- bytes(ctx, args, 2)
      let word = fn(at) {
        case classify(host.arg_at(args, at)) {
          KStr(word) -> Some(word)
          _ -> None
        }
      }
      let some_bytes = fn(at) { host.bytes(ctx, host.arg_at(args, at)) }
      let options =
        mac.Options(
          digest: word(3),
          cipher: word(4),
          iv: some_bytes(5),
          customization: some_bytes(6),
          salt: some_bytes(7),
          size: natives.number(host.arg_at(args, 8)),
        )
      case mac.run(name, key, options, data) {
        Ok(code) -> give_bytes(ctx, code)
        Error(mac.Unknown) -> #(Ok(mk_null()), ctx)
        Error(mac.Refused(message:)) ->
          give_list(ctx, [mk_bool(True), mk_string(message)])
        Error(mac.Failed(reason:)) ->
          give_list(ctx, [mk_bool(False), mk_string(reason)])
      }
    }),
    HostMethod("macs", 0, fn(ctx, _args, _this) {
      give_list(ctx, list.map(mac.names, mk_string))
    }),
    // the public key, the challenge, and whether the key signed them, or null
    HostMethod("spkac", 1, fn(ctx, args, _this) {
      use text, ctx <- bytes(ctx, args, 0)
      case spkac(text) {
        Ok(#(key, challenge, is_signed)) -> {
          let #(key, ctx) = host.array_buffer(ctx, key)
          let #(challenge, ctx) = host.array_buffer(ctx, challenge)
          give_list(ctx, [key, challenge, mk_bool(is_signed)])
        }
        Error(Nil) -> #(Ok(mk_null()), ctx)
      }
    }),
    // whether it's the one of 256 bits, a byte that says what it's for, a
    // message, and how many bytes
    HostMethod("turboshake", 4, fn(ctx, args, _this) {
      use domain, ctx <- whole(ctx, args, 1)
      use data, ctx <- bytes(ctx, args, 2)
      use size, ctx <- whole(ctx, args, 3)
      give_bytes(ctx, sponge.turboshake(strength(args), domain, data, size))
    }),
    // the same with a customization in place of the byte
    HostMethod("kangaroo", 4, fn(ctx, args, _this) {
      use customization, ctx <- bytes(ctx, args, 1)
      use data, ctx <- bytes(ctx, args, 2)
      use size, ctx <- whole(ctx, args, 3)
      give_bytes(
        ctx,
        sponge.kangaroo(strength(args), customization, data, size),
      )
    }),
  ]
}

// netscape's SignedPublicKeyAndChallenge, as base64 of the DER
fn spkac(text: BitArray) -> Result(#(BitArray, BitArray, Bool), Nil) {
  use text <- result.try(bit_array.to_string(text))
  use bytes <- result.try(bit_array.base64_decode(utf8.trim_js_ws(text)))
  use #(whole, _) <- result.try(der.first(bytes))
  use parts <- result.try(der.open(whole, 0x30))
  use signed <- result.try(list.first(parts))
  use #(key, challenge) <- result.try(case der.open(signed, 0x30) {
    Ok([key, challenge]) -> Ok(#(key, challenge))
    _ -> Error(Nil)
  })
  use signature <- result.map(certificate.signature(parts))
  #(key.whole, challenge.content, certificate.made_by(signature, key.whole))
}

fn strength(args: List(JsVal)) -> sponge.Strength {
  case truth(args, 0) {
    True -> sponge.Bits256
    False -> sponge.Bits128
  }
}

// ---- reading arguments and giving answers ----

fn truth(args: List(JsVal), at: Int) -> Bool {
  classify(host.arg_at(args, at)) == KBool(True)
}

fn number(ctx: Context(host), args: List(JsVal), at: Int) -> Option(Int) {
  host.bytes(ctx, host.arg_at(args, at)) |> option.map(der.number)
}

fn key(
  ctx: Context(host),
  args: List(JsVal),
  at: Int,
  is_private: Bool,
  next: fn(Key, Context(host)) -> #(Result(JsVal, JsVal), Context(host)),
) {
  use der, ctx <- bytes(ctx, args, at)
  let key = case is_private {
    True -> key.read_private(der)
    False -> key.read_public(der)
  }
  case key {
    Ok(key) -> next(key, ctx)
    Error(Nil) -> host.type_error(ctx, "expected a key")
  }
}

fn give_bytes(ctx: Context(host), bytes: BitArray) {
  let #(buffer, ctx) = host.array_buffer(ctx, bytes)
  #(Ok(buffer), ctx)
}

fn give_bytes_or_null(ctx: Context(host), made: Result(BitArray, Nil)) {
  case made {
    Ok(bytes) -> give_bytes(ctx, bytes)
    Error(Nil) -> #(Ok(mk_null()), ctx)
  }
}

fn give_bytes_or_reason(ctx: Context(host), made: Result(BitArray, String)) {
  case made {
    Ok(bytes) -> give_bytes(ctx, bytes)
    Error(reason) -> #(Ok(mk_string(reason)), ctx)
  }
}

fn give_list(
  ctx: Context(host),
  values: List(JsVal),
) -> #(Result(JsVal, JsVal), Context(host)) {
  let #(array, ctx) = host.array(ctx, values)
  #(Ok(array), ctx)
}
