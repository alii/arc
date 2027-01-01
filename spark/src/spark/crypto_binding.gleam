import arc/host.{type Brand, type Context, type HostMethod, Context, HostMethod}
import arc/rt/types.{
  type JsVal, KStr, classify, mk_bool, mk_int, mk_null, mk_string, mk_undefined,
}
import gleam/bit_array
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import spark/async_hooks
import spark/builtin.{type Builtin, Builtin}
import spark/crypto/cipher
import spark/crypto/curve
import spark/crypto/digest
import spark/crypto/eddsa
import spark/crypto/encoding
import spark/crypto/key.{type Key}
import spark/crypto/signing
import spark/crypto/sm2
import spark/crypto/work
import spark/io.{type Io, Crypto, Random}
import spark/js
import spark/natives.{both, bytes, text, whole}
import spark/tls/der
import spark/tls/pem

/// what node's crypto does in c++. Most of it is in the js, and the vm that
/// spark runs on does the arithmetic. What takes random numbers comes from the
/// embedder through the Random and Crypto wants
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:crypto_binding",
    source: js.crypto_binding,
    natives: fn(io) {
      list.flatten([
        async_hooks.context_natives(),
        digests(),
        random(io),
        keys(),
        signatures(io),
        ciphers(),
      ])
    },
    dependencies: ["spark:internal", "spark:loop", "node:buffer"],
    optional: [],
    exports: [],
    globals: [],
  )
}

// ---- digests and random bytes ----

/// a digest that has taken in some bytes
type DigestState

fn digests() -> List(HostMethod(host)) {
  let states = host.new_brand()
  [
    // name, bytes, and for a shake digest how many bytes to give. Undefined for
    // a digest that there isn't
    HostMethod("hash", 3, fn(ctx, args, _this) {
      use name, ctx <- text(ctx, args, 0)
      use data, ctx <- bytes(ctx, args, 1)
      give_digest(ctx, hash(name, data, natives.number(host.arg_at(args, 2))))
    }),
    HostMethod("hmac", 3, fn(ctx, args, _this) {
      use name, ctx <- text(ctx, args, 0)
      use key, ctx <- bytes(ctx, args, 1)
      use data, ctx <- bytes(ctx, args, 2)
      give_digest(ctx, hmac(name, key, data))
    }),
    // the digest so far if there is one, more bytes, and to start one its name
    // and for an hmac its key
    HostMethod("digestMore", 4, fn(ctx, args, _this) {
      use data, ctx <- bytes(ctx, args, 1)
      use name, ctx <- text(ctx, args, 2)
      let key = host.bytes(ctx, host.arg_at(args, 3))
      let state = digest_more(read_state(ctx, states, args), data, name, key)
      let #(state, as_states) =
        host.alloc_host_object(branded(ctx, states), state, None)
      #(Ok(state), branded(as_states, ctx.brand))
    }),
    HostMethod("digestEnd", 3, fn(ctx, args, _this) {
      use data, ctx <- bytes(ctx, args, 1)
      let length = natives.number(host.arg_at(args, 2))
      case read_state(ctx, states, args) {
        Some(state) -> give_bytes(ctx, digest_end(state, data, length))
        None -> host.type_error(ctx, "expected a digest")
      }
    }),
    // whether a digest is as long as it's asked for
    HostMethod("isXof", 1, fn(ctx, args, _this) {
      use name, ctx <- text(ctx, args, 0)
      let found = digest.algorithm(name) |> result.map(digest.is_shake)
      #(Ok(mk_bool(found == Ok(True))), ctx)
    }),
    HostMethod("hashes", 0, fn(ctx, _args, _this) {
      give_list(ctx, list.map(hash_names(), mk_string))
    }),
  ]
}

fn random(io: Io) -> List(HostMethod(host)) {
  use ctx, args, next <- both(io, "random")
  use size, ctx <- host.validate_integer(
    ctx,
    host.first_arg(args),
    "size",
    0,
    2_147_483_647,
  )
  next(Random(bytes: size), ctx)
}

fn read_state(
  ctx: Context(host),
  states: Brand(DigestState),
  args: List(JsVal),
) -> Option(DigestState) {
  host.read_host(branded(ctx, states), host.first_arg(args))
}

fn branded(ctx: Context(a), brand: Brand(b)) -> Context(b) {
  Context(agent: ctx.agent, new_target: ctx.new_target, brand:)
}

fn give_digest(ctx: Context(host), digest: Result(BitArray, Nil)) {
  case digest {
    Ok(bytes) -> give_bytes(ctx, bytes)
    Error(Nil) -> #(Ok(mk_undefined()), ctx)
  }
}

@external(erlang, "spark_crypto_ffi", "hash")
fn hash(
  name: String,
  data: BitArray,
  length: Option(Int),
) -> Result(BitArray, Nil)

@external(erlang, "spark_crypto_ffi", "hmac")
fn hmac(name: String, key: BitArray, data: BitArray) -> Result(BitArray, Nil)

@external(erlang, "spark_crypto_ffi", "digest_more")
fn digest_more(
  state: Option(DigestState),
  data: BitArray,
  name: String,
  key: Option(BitArray),
) -> DigestState

@external(erlang, "spark_crypto_ffi", "digest_end")
fn digest_end(
  state: DigestState,
  rest: BitArray,
  length: Option(Int),
) -> BitArray

@external(erlang, "spark_crypto_ffi", "names")
fn hash_names() -> List(String)

// ---- signatures ----

fn signatures(io: Io) -> List(HostMethod(host)) {
  [
    // a private key, a digest or "", openssl's padding or 0, how long the salt
    // is or null, and what the digest made of the message. Gives bytes, or
    // openssl's reason
    HostMethod("sign", 5, fn(ctx, args, _this) {
      use key, der, scheme, data, ctx <- to_sign(ctx, args)
      case signing.is_random(key, scheme) {
        True -> io.ask(io, ctx, signing_want(der, scheme, data))
        False ->
          case signing.sign(key, scheme, data) {
            Ok(signature) -> give_bytes(ctx, signature)
            Error(reason) -> #(Ok(mk_string(reason)), ctx)
          }
      }
    }),
    // the same with a promise
    HostMethod("signLater", 5, fn(ctx, args, _this) {
      use _key, der, scheme, data, ctx <- to_sign(ctx, args)
      io.ask_later(io, ctx, signing_want(der, scheme, data))
    }),
    // a public key and the rest as above, then the signature
    HostMethod("verify", 6, fn(ctx, args, _this) {
      use der, ctx <- bytes(ctx, args, 0)
      use scheme, data, ctx <- scheme(ctx, args)
      use signature, ctx <- bytes(ctx, args, 5)
      case key.read_public(der) {
        Ok(key) ->
          case signing.verify(key, scheme, data, signature) {
            Ok(verified) -> #(Ok(mk_bool(verified)), ctx)
            Error(reason) -> #(Ok(mk_string(reason)), ctx)
          }
        Error(Nil) -> host.type_error(ctx, "expected a key")
      }
    }),
    // these take a key, a context and a message, for the keys that can have a
    // context. Gives the signature, or null for other keys
    HostMethod("signInContext", 3, fn(ctx, args, _this) {
      use der, ctx <- bytes(ctx, args, 0)
      use context, ctx <- bytes(ctx, args, 1)
      use message, ctx <- bytes(ctx, args, 2)
      case
        key.read_private(der) |> result.try(eddsa.sign(_, context, message))
      {
        Ok(signature) -> give_bytes(ctx, signature)
        Error(Nil) -> #(Ok(mk_null()), ctx)
      }
    }),
    // and the signature. Gives whether it's right, or null
    HostMethod("verifyInContext", 4, fn(ctx, args, _this) {
      use der, ctx <- bytes(ctx, args, 0)
      use context, ctx <- bytes(ctx, args, 1)
      use message, ctx <- bytes(ctx, args, 2)
      use signature, ctx <- bytes(ctx, args, 3)
      let verified = {
        use key <- result.try(key.read_public(der))
        eddsa.verify(key, context, message, signature)
      }
      case verified {
        Ok(verified) -> #(Ok(mk_bool(verified)), ctx)
        Error(Nil) -> #(Ok(mk_null()), ctx)
      }
    }),
    HostMethod("isSame", 2, fn(ctx, args, _this) {
      use one, ctx <- bytes(ctx, args, 0)
      use other, ctx <- bytes(ctx, args, 1)
      #(Ok(mk_bool(hash_equals(one, other))), ctx)
    }),
    // a signature in the other way to write it, or null. From DER if the third
    // one is true
    HostMethod("convertSignature", 3, fn(ctx, args, _this) {
      use size, ctx <- whole(ctx, args, 0)
      use signature, ctx <- bytes(ctx, args, 1)
      let converted = case truth(args, 2) {
        True -> signing.to_p1363(signature, size)
        False -> signing.from_p1363(signature, size)
      }
      case converted {
        Ok(signature) -> give_bytes(ctx, signature)
        Error(Nil) -> #(Ok(mk_null()), ctx)
      }
    }),
    // the digest that a key is used with when nothing else is said, and how big
    // the numbers of its signatures are, or 0
    HostMethod("signingFacts", 2, fn(ctx, args, _this) {
      use key, ctx <- key(ctx, args, 0)
      give_list(ctx, [
        mk_string(signing.default_digest(key)),
        mk_int(signing.number_size(key) |> result.unwrap(0)),
      ])
    }),
    // what an sm2 key puts before a message
    HostMethod("sm2Identity", 2, fn(ctx, args, _this) {
      use key, ctx <- key(ctx, args, 0)
      case key {
        key.Ec(curve:, point:, ..) ->
          case sm2.identity(curve, point) {
            Ok(identity) -> give_bytes(ctx, identity)
            Error(Nil) -> host.type_error(ctx, "expected an sm2 key")
          }
        _ -> host.type_error(ctx, "expected an sm2 key")
      }
    }),
  ]
}

fn to_sign(ctx: Context(host), args: List(JsVal), next) {
  use der, ctx <- bytes(ctx, args, 0)
  use scheme, data, ctx <- scheme(ctx, args)
  case key.read_private(der) {
    Ok(key) -> next(key, der, scheme, data, ctx)
    Error(Nil) -> host.type_error(ctx, "expected a key")
  }
}

fn scheme(ctx: Context(host), args: List(JsVal), next) {
  use digest, ctx <- text(ctx, args, 1)
  use padding, ctx <- whole(ctx, args, 2)
  let salt = natives.number(host.arg_at(args, 3))
  use data, ctx <- bytes(ctx, args, 4)
  next(signing.Scheme(digest:, padding:, salt:), data, ctx)
}

fn signing_want(der: BitArray, scheme: signing.Scheme, data: BitArray) {
  let signing.Scheme(digest:, padding:, salt:) = scheme
  Crypto(work.Sign(key: der, digest:, padding:, salt:, data:))
}

// ---- ciphers. The js holds what one needs between two calls as bytes ----

fn ciphers() -> List(HostMethod(host)) {
  [
    // what node says about one, by name or by openssl's number: its mode, name,
    // number, and the sizes of its key, block and iv, and whether it takes its
    // message in one piece
    HostMethod("cipherInfo", 1, fn(ctx, args, _this) {
      let found = case classify(host.first_arg(args)) {
        KStr(name) -> cipher.by_name(name)
        _ ->
          natives.number(host.first_arg(args))
          |> option.to_result(Nil)
          |> result.try(cipher.by_number)
      }
      case found {
        Error(Nil) -> #(Ok(mk_null()), ctx)
        Ok(found) ->
          give_list(ctx, [
            mk_string(cipher.mode_label(found)),
            mk_string(found.name),
            mk_int(found.number),
            mk_int(found.key_size),
            mk_int(found.block_size),
            mk_int(found.iv_size),
            mk_bool(cipher.is_whole(found)),
          ])
      }
    }),
    HostMethod("ciphers", 0, fn(ctx, _args, _this) {
      give_list(ctx, list.map(cipher.names(), mk_string))
    }),
    // name, key, iv, whether it encrypts, and how long the tag will be
    HostMethod("cipherStart", 5, fn(ctx, args, _this) {
      use cipher, ctx <- cipher_named(ctx, args)
      use key, ctx <- bytes(ctx, args, 1)
      use iv, ctx <- bytes(ctx, args, 2)
      use tag_size, ctx <- whole(ctx, args, 4)
      give_state(ctx, cipher.start(cipher, key, iv, truth(args, 3), tag_size))
    }),
    HostMethod("cipherPadding", 2, fn(ctx, args, _this) {
      use state, ctx <- cipher_state(ctx, args)
      give_state(ctx, Ok(cipher.set_padding(state, truth(args, 1))))
    }),
    // null if it's too late for that
    HostMethod("cipherAad", 2, fn(ctx, args, _this) {
      use state, ctx <- cipher_state(ctx, args)
      use aad, ctx <- bytes(ctx, args, 1)
      give_state(ctx, cipher.add_aad(state, aad))
    }),
    HostMethod("cipherUpdate", 2, fn(ctx, args, _this) {
      use state, ctx <- cipher_state(ctx, args)
      use data, ctx <- bytes(ctx, args, 1)
      let #(state, out) = cipher.update(state, data)
      give_pair(ctx, cipher.pack(state), out)
    }),
    // the rest of the message and the tag, or openssl's reason
    HostMethod("cipherFinish", 1, fn(ctx, args, _this) {
      use state, ctx <- cipher_state(ctx, args)
      let reason = fn(text) { #(Ok(mk_string(text)), ctx) }
      case cipher.finish(state) {
        cipher.Ended(rest:, tag:) -> give_pair(ctx, rest, tag)
        cipher.WrongLength -> reason("wrong final block length")
        cipher.BadPadding -> reason("bad decrypt")
      }
    }),
    // name, key, iv, whether it encrypts, the message, the tag that came with
    // it, how long the tag is, the variant, random bytes, and any more bytes
    // that go into the tag. Gives the message and the tag, or null
    HostMethod("cipherWhole", 9, fn(ctx, args, _this) {
      use cipher, ctx <- cipher_named(ctx, args)
      use key, ctx <- bytes(ctx, args, 1)
      use iv, ctx <- bytes(ctx, args, 2)
      use data, ctx <- bytes(ctx, args, 4)
      use tag, ctx <- bytes(ctx, args, 5)
      use tag_size, ctx <- whole(ctx, args, 6)
      use variant, ctx <- text(ctx, args, 7)
      use random, ctx <- bytes(ctx, args, 8)
      let aad =
        list.drop(args, 9)
        |> list.filter_map(fn(arg) {
          host.bytes(ctx, arg) |> option.to_result(Nil)
        })
      let extra = cipher.Extra(aad:, tag:, tag_size:, variant:, random:)
      case cipher.whole(cipher, key, iv, data, truth(args, 3), extra) {
        Ok(#(out, tag)) -> give_pair(ctx, out, tag)
        Error(Nil) -> #(Ok(mk_null()), ctx)
      }
    }),
  ]
}

fn truth(args: List(JsVal), at: Int) -> Bool {
  host.arg_at(args, at) == mk_bool(True)
}

fn cipher_named(ctx: Context(host), args: List(JsVal), next) {
  use name, ctx <- text(ctx, args, 0)
  case cipher.by_name(name) {
    Ok(cipher) -> next(cipher, ctx)
    Error(Nil) -> host.type_error(ctx, "expected a cipher")
  }
}

fn cipher_state(ctx: Context(host), args: List(JsVal), next) {
  use state, ctx <- bytes(ctx, args, 0)
  next(cipher.unpack(state), ctx)
}

fn give_state(ctx: Context(host), state: Result(cipher.State, Nil)) {
  case state {
    Ok(state) -> give_bytes(ctx, cipher.pack(state))
    Error(Nil) -> #(Ok(mk_null()), ctx)
  }
}

fn give_pair(
  ctx: Context(host),
  one: BitArray,
  other: BitArray,
) -> #(Result(JsVal, JsVal), Context(host)) {
  let #(one, ctx) = host.array_buffer(ctx, one)
  let #(other, ctx) = host.array_buffer(ctx, other)
  give_list(ctx, [one, other])
}

// ---- keys. The js holds one as DER, a PrivateKeyInfo for a private one and a
// SubjectPublicKeyInfo for a public one ----

fn keys() -> List(HostMethod(host)) {
  [
    // bytes, whether it should be private, "pem" or what the DER holds, and the
    // password or null. Gives a key, or what's wrong with it
    HostMethod("readKey", 4, fn(ctx, args, _this) {
      use data, ctx <- bytes(ctx, args, 0)
      use format, ctx <- text(ctx, args, 2)
      let format = case format {
        "pem" -> encoding.Pem
        _ -> encoding.Der(structure(format))
      }
      let read = case truth(args, 1) {
        True ->
          encoding.read_private(
            data,
            format,
            host.bytes(ctx, host.arg_at(args, 3)),
          )
        False -> encoding.read_public(data, format)
      }
      case read {
        Ok(key) -> give_key(ctx, key)
        Error(fault) -> {
          let fault = case fault {
            encoding.NeedsPassword -> "needs password"
            encoding.BadDecrypt -> "bad decrypt"
            encoding.Unsupported -> "unsupported"
            encoding.BadDer -> "bad der"
          }
          #(Ok(mk_string(fault)), ctx)
        }
      }
    }),
    // the key, what the DER should hold, whether to wrap it in PEM, and the
    // cipher that locks it with the password and random bytes, or null
    HostMethod("writeKey", 7, fn(ctx, args, _this) {
      use key, ctx <- key(ctx, args, 0)
      use wanted, ctx <- text(ctx, args, 2)
      let structure = structure(wanted)
      let written = case key.is_private(key) {
        True -> {
          let lock = case
            classify(host.arg_at(args, 4)),
            host.bytes(ctx, host.arg_at(args, 5)),
            host.bytes(ctx, host.arg_at(args, 6))
          {
            KStr(name), Some(password), Some(random) ->
              cipher.by_name(name)
              |> result.map(encoding.Lock(_, password:, random:))
              |> option.from_result
            _, _, _ -> None
          }
          encoding.write_private(key, structure, lock)
        }
        False -> encoding.write_public(key, structure)
      }
      case written, truth(args, 3) {
        Ok(encoding.Written(label:, headers:, der:)), True -> #(
          Ok(mk_string(pem.write_with(label, headers, der))),
          ctx,
        )
        Ok(written), False -> give_bytes(ctx, written.der)
        Error(encoding.Incompatible), _ -> #(Ok(mk_null()), ctx)
        Error(encoding.Refused(reason)), _ -> {
          let #(refused, ctx) = host.array(ctx, [mk_string(reason)])
          #(Ok(refused), ctx)
        }
      }
    }),
    HostMethod("isKeyCipher", 1, fn(ctx, args, _this) {
      use name, ctx <- text(ctx, args, 0)
      #(Ok(mk_bool(result.is_ok(cipher.by_name(name)))), ctx)
    }),
    HostMethod("publicHalf", 1, fn(ctx, args, _this) {
      use der, ctx <- bytes(ctx, args, 0)
      case key.read_private(der) {
        Ok(key) -> give_bytes(ctx, key.write_public(key))
        Error(Nil) -> host.type_error(ctx, "expected a key")
      }
    }),
    // what node says about a key of its kind, in an order that the js knows
    HostMethod("keyDetail", 2, fn(ctx, args, _this) {
      use key, ctx <- key(ctx, args, 0)
      case key {
        key.Rsa(exponent:, use_:, ..) -> {
          let #(exponent, ctx) =
            host.array_buffer(ctx, der.unsigned_bytes(exponent))
          let limits = case use_ {
            key.PssOnly(Some(limits)) if limits.salt >= 0 -> [
              mk_string(digest.name(limits.hash)),
              mk_string(digest.name(limits.mgf_hash)),
              mk_int(limits.salt),
            ]
            key.PssOnly(_) | key.AnyUse -> []
          }
          give_list(ctx, [mk_int(key.bits(key)), exponent, ..limits])
        }
        key.Dsa(q:, ..) ->
          give_list(ctx, [
            mk_int(key.bits(key)),
            mk_int(key.bit_size(der.unsigned_bytes(q))),
          ])
        key.Ec(curve:, ..) -> give_list(ctx, [mk_string(curve.name)])
        key.Dh(..) | key.Edwards(..) -> give_list(ctx, [])
      }
    }),
    // the parts of a jwk: the name of the curve or null, and then each number
    HostMethod("keyParts", 2, fn(ctx, args, _this) {
      use key, ctx <- key(ctx, args, 0)
      let #(name, parts) = parts(key)
      let #(ctx, parts) = list.map_fold(parts, ctx, swapped_buffer)
      let name = option.map(name, mk_string) |> option.unwrap(mk_null())
      give_list(ctx, [name, ..parts])
    }),
    // n, e and, for a private key, d, p, q, dp, dq, qi and three more for each
    // prime after those two. Null if they don't fit together
    HostMethod("rsaKey", 2, fn(ctx, args, _this) {
      let numbers =
        list.map(args, fn(arg) {
          host.bytes(ctx, arg) |> option.unwrap(<<>>) |> der.number
        })
      give_key_or_null(ctx, rsa_key(numbers))
    }),
    // a curve, x, y, and the private number or null
    HostMethod("ecKey", 4, fn(ctx, args, _this) {
      use name, ctx <- text(ctx, args, 0)
      use x, ctx <- bytes(ctx, args, 1)
      use y, ctx <- bytes(ctx, args, 2)
      let private = host.bytes(ctx, host.arg_at(args, 3))
      let made = {
        use curve <- result.try(curve.by_name(name))
        let size = curve.field_size(curve)
        let point = <<
          4,
          der.padded(der.number(x), size):bits,
          der.padded(der.number(y), size):bits,
        >>
        use point <- result.try(curve.whole_point(curve, point))
        case private {
          None -> Ok(key.Ec(curve:, explicit: False, point:, private: None))
          Some(private) -> {
            let private =
              der.padded(der.number(private), curve.order_size(curve))
            use own <- result.try(curve.public_of(curve, private))
            case own == point {
              True ->
                Ok(key.Ec(
                  curve:,
                  explicit: False,
                  point:,
                  private: Some(private),
                ))
              False -> Error(Nil)
            }
          }
        }
      }
      give_key_or_null(ctx, made)
    }),
    // the kind, the name of a curve, the bytes and whether they're private
    HostMethod("rawKey", 4, fn(ctx, args, _this) {
      use kind, ctx <- text(ctx, args, 0)
      use name, ctx <- text(ctx, args, 1)
      use data, ctx <- bytes(ctx, args, 2)
      let private = truth(args, 3)
      give_key_or_null(ctx, raw_key(kind, name, data, private))
    }),
    // the key and which half of it
    HostMethod("rawHalf", 3, fn(ctx, args, _this) {
      use key, ctx <- key(ctx, args, 0)
      let private = truth(args, 2)
      case key {
        key.Edwards(private: Some(private_half), ..) if private ->
          give_bytes(ctx, private_half)
        key.Ec(private: Some(private_half), ..) if private ->
          give_bytes(ctx, private_half)
        key.Edwards(public:, ..) if !private -> give_bytes(ctx, public)
        _ -> #(Ok(mk_null()), ctx)
      }
    }),
    // a curve key's point. 2, 4 and 6 are openssl's numbers for the forms
    HostMethod("keyPoint", 3, fn(ctx, args, _this) {
      use key, ctx <- key(ctx, args, 0)
      use form, ctx <- whole(ctx, args, 2)
      case key {
        key.Ec(curve:, point:, ..) -> give_point(ctx, curve, point, form)
        _ -> #(Ok(mk_null()), ctx)
      }
    }),
    // the same for a point that isn't a key's. Null if it isn't on the curve
    HostMethod("convertPoint", 3, fn(ctx, args, _this) {
      use name, ctx <- text(ctx, args, 0)
      use point, ctx <- bytes(ctx, args, 1)
      use form, ctx <- whole(ctx, args, 2)
      case curve.by_name(name) {
        Ok(curve) -> give_point(ctx, curve, point, form)
        Error(Nil) -> #(Ok(mk_null()), ctx)
      }
    }),
    HostMethod("sameKey", 4, fn(ctx, args, _this) {
      use one, ctx <- key(ctx, args, 0)
      use other, ctx <- key(ctx, args, 2)
      #(Ok(mk_bool(key.same(one, other))), ctx)
    }),
    // whether both halves of a curve key belong together
    HostMethod("isSoundKey", 2, fn(ctx, args, _this) {
      use key, ctx <- key(ctx, args, 0)
      let sound = case key {
        key.Ec(curve:, point:, private: Some(private), ..) ->
          case curve.public_of(curve, private) {
            Ok(own) -> curve.whole_point(curve, point) == Ok(own)
            Error(Nil) -> False
          }
        key.Ec(curve:, point:, private: None, ..) -> curve.holds(curve, point)
        _ -> True
      }
      #(Ok(mk_bool(sound)), ctx)
    }),
    HostMethod("curves", 0, fn(ctx, _args, _this) {
      give_list(ctx, list.map(curve.names(), mk_string))
    }),
    // openssl's own name for a curve, or null
    HostMethod("curveName", 1, fn(ctx, args, _this) {
      use name, ctx <- text(ctx, args, 0)
      case curve.by_name(name) {
        Ok(curve) -> #(Ok(mk_string(curve.name)), ctx)
        Error(Nil) -> #(Ok(mk_null()), ctx)
      }
    }),
  ]
}

fn structure(name: String) -> encoding.Structure {
  case name {
    "pkcs1" -> encoding.Pkcs1
    "pkcs8" -> encoding.Pkcs8
    "sec1" -> encoding.Sec1
    _ -> encoding.Spki
  }
}

// the key that two arguments have: its DER and whether it's private
fn key(ctx: Context(host), args: List(JsVal), at: Int, next) {
  use der, ctx <- bytes(ctx, args, at)
  let key = case truth(args, at + 1) {
    True -> key.read_private(der)
    False -> key.read_public(der)
  }
  case key {
    Ok(key) -> next(key, ctx)
    Error(Nil) -> host.type_error(ctx, "expected a key")
  }
}

// its kind, its DER and whether it's private
fn give_key(
  ctx: Context(host),
  key: Key,
) -> #(Result(JsVal, JsVal), Context(host)) {
  let der = case key.write_private(key) {
    Ok(der) -> der
    Error(Nil) -> key.write_public(key)
  }
  let #(der, ctx) = host.array_buffer(ctx, der)
  give_list(ctx, [
    mk_string(key.kind(key)),
    der,
    mk_bool(key.is_private(key)),
  ])
}

fn give_key_or_null(ctx: Context(host), key: Result(Key, Nil)) {
  case key {
    Ok(key) -> give_key(ctx, key)
    Error(Nil) -> #(Ok(mk_null()), ctx)
  }
}

fn give_point(
  ctx: Context(host),
  curve: curve.Curve,
  point: BitArray,
  form: Int,
) {
  let form = case form {
    2 -> curve.Compressed
    6 -> curve.Hybrid
    _ -> curve.Uncompressed
  }
  case curve.point_as(curve, point, form) {
    Ok(point) -> give_bytes(ctx, point)
    Error(Nil) -> #(Ok(mk_null()), ctx)
  }
}

fn give_bytes(ctx: Context(host), bytes: BitArray) {
  let #(buffer, ctx) = host.array_buffer(ctx, bytes)
  #(Ok(buffer), ctx)
}

fn give_list(
  ctx: Context(host),
  values: List(JsVal),
) -> #(Result(JsVal, JsVal), Context(host)) {
  let #(array, ctx) = host.array(ctx, values)
  #(Ok(array), ctx)
}

fn swapped_buffer(
  ctx: Context(host),
  bytes: BitArray,
) -> #(Context(host), JsVal) {
  let #(buffer, ctx) = host.array_buffer(ctx, bytes)
  #(ctx, buffer)
}

fn parts(key: Key) -> #(Option(String), List(BitArray)) {
  case key {
    key.Rsa(modulus:, exponent:, private:, ..) -> {
      let private = case private {
        None -> []
        Some(key.RsaPrivate(exponent:, p:, q:, dp:, dq:, qi:, others:)) ->
          list.append([exponent, p, q, dp, dq, qi], more_primes(others))
      }
      #(None, list.map([modulus, exponent, ..private], der.unsigned_bytes))
    }
    key.Ec(curve:, point:, private:, ..) -> {
      let #(x, y) =
        curve.coordinates(curve, point) |> result.unwrap(#(<<>>, <<>>))
      let size = curve.field_size(curve)
      let private = case private {
        None -> []
        Some(private) -> [der.padded(der.number(private), size)]
      }
      #(Some(curve.name), [x, y, ..private])
    }
    key.Edwards(public:, private:, ..) -> #(None, [
      public,
      ..option.map(private, list.wrap)
      |> option.unwrap([])
    ])
    key.Dsa(..) | key.Dh(..) -> #(None, [])
  }
}

// r, d and t of each
fn more_primes(others: BitArray) -> List(Int) {
  let numbers = {
    use #(all, _) <- result.try(der.first(others))
    use each <- result.try(der.open(all, 0x30))
    use numbers <- result.map(
      list.try_map(each, fn(one) {
        der.open(one, 0x30) |> result.try(list.try_map(_, der.integer))
      }),
    )
    list.flatten(numbers)
  }
  result.unwrap(numbers, [])
}

fn rsa_key(numbers: List(Int)) -> Result(Key, Nil) {
  case numbers {
    [modulus, exponent] ->
      Ok(key.Rsa(modulus:, exponent:, private: None, use_: key.AnyUse))
    [modulus, exponent, d, p, q, dp, dq, qi, ..more] -> {
      let more = list.sized_chunk(more, 3)
      let product =
        list.fold(more, p * q, fn(product, prime) {
          case prime {
            [r, ..] -> product * r
            [] -> product
          }
        })
      let others = case more {
        [] -> <<>>
        _ ->
          der.sequence(
            list.map(more, fn(prime) {
              der.sequence(list.map(prime, der.write_integer))
            }),
          )
      }
      let private =
        Some(key.RsaPrivate(exponent: d, p:, q:, dp:, dq:, qi:, others:))
      case product == modulus {
        True -> Ok(key.Rsa(modulus:, exponent:, private:, use_: key.AnyUse))
        False -> Error(Nil)
      }
    }
    _ -> Error(Nil)
  }
}

fn raw_key(
  kind: String,
  name: String,
  data: BitArray,
  private: Bool,
) -> Result(Key, Nil) {
  case kind, private {
    "ec", True -> {
      use curve <- result.try(curve.by_name(name))
      case bit_array.byte_size(data) == curve.order_size(curve) {
        True -> key.ec_from_private(curve, data)
        False -> Error(Nil)
      }
    }
    "ec", False -> {
      use curve <- result.try(curve.by_name(name))
      use point <- result.map(curve.whole_point(curve, data))
      key.Ec(curve:, explicit: False, point:, private: None)
    }
    _, True -> key.edwards_named(kind) |> result.try(key.edwards(_, data))
    _, False -> {
      use kind <- result.try(key.edwards_named(kind))
      case bit_array.byte_size(data) == key.edwards_size(kind) {
        True -> Ok(key.Edwards(kind:, public: data, private: None))
        False -> Error(Nil)
      }
    }
  }
}

// both have to be as long
@external(erlang, "crypto", "hash_equals")
fn hash_equals(one: BitArray, other: BitArray) -> Bool
