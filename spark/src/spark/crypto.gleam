import arc/host.{type Brand, type Context, Context, HostMethod}
import arc/rt/types.{type JsVal, mk_string}
import gleam/list
import gleam/option.{type Option, None, Some}
import spark/builtin.{type Builtin, Builtin}
import spark/io.{type Io, Random}
import spark/js

/// node:crypto, which so far has the digests (createHash, createHmac, hash,
/// getHashes), random bytes (randomBytes, randomFill, randomInt, randomUUID,
/// getRandomValues) and timingSafeEqual. It also defines the web's `crypto`
/// global with getRandomValues, randomUUID and subtle.digest. The vm spark
/// runs on works out the digests. Random bytes come from the embedder through
/// the Random want, so spark has no randomness of its own. There are no
/// ciphers, keys or signatures yet
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:crypto",
    source: js.crypto,
    natives: fn(io: Io) {
      let states = host.new_brand()
      [
        // name, bytes, and for a shake digest how many bytes to give
        HostMethod("hash", 3, fn(ctx, args, _this) {
          use name, ctx <- host.validate_string(
            ctx,
            host.arg_at(args, 0),
            "name",
          )
          use data, ctx <- bytes_of(ctx, host.arg_at(args, 1))
          digest(ctx, hash(name, data, length(args)))
        }),
        HostMethod("hmac", 3, fn(ctx, args, _this) {
          use name, ctx <- host.validate_string(
            ctx,
            host.arg_at(args, 0),
            "name",
          )
          use key, ctx <- bytes_of(ctx, host.arg_at(args, 1))
          use data, ctx <- bytes_of(ctx, host.arg_at(args, 2))
          digest(ctx, hmac(name, key, data))
        }),
        // the digest so far if there is one, more bytes, and to start one its
        // name and for an hmac its key
        HostMethod("digestMore", 4, fn(ctx, args, _this) {
          use data, ctx <- bytes_of(ctx, host.arg_at(args, 1))
          use name, ctx <- host.validate_string(
            ctx,
            host.arg_at(args, 2),
            "name",
          )
          let state = read_state(ctx, states, args)
          let key = host.bytes(ctx, host.arg_at(args, 3))
          let #(state, as_states) =
            host.alloc_host_object(
              branded(ctx, states),
              digest_more(state, data, name, key),
              None,
            )
          #(Ok(state), branded(as_states, ctx.brand))
        }),
        HostMethod("digestEnd", 3, fn(ctx, args, _this) {
          use data, ctx <- bytes_of(ctx, host.arg_at(args, 1))
          case read_state(ctx, states, args) {
            Some(state) -> {
              digest(ctx, Ok(digest_end(state, data, length(args))))
            }
            None -> host.type_error(ctx, "expected a digest")
          }
        }),
        HostMethod("hashes", 0, fn(ctx, _args, _this) {
          let #(array, ctx) = host.array(ctx, list.map(names(), mk_string))
          #(Ok(array), ctx)
        }),
        HostMethod("random", 1, fn(ctx, args, _this) {
          use bytes, ctx <- host.validate_integer(
            ctx,
            host.first_arg(args),
            "size",
            0,
            2_147_483_647,
          )
          io.ask(io, ctx, Random(bytes:))
        }),
      ]
    },
    dependencies: [
      "spark:internal", "spark:loop", "spark:domexception", "node:buffer",
      "node:stream",
    ],
    optional: [],
    exports: [
      "createHash", "createHmac", "getFips", "getHashes", "setFips", "hash",
      "randomBytes", "randomFill", "randomFillSync", "randomInt", "randomUUID",
      "timingSafeEqual", "Hash", "Hmac", "getRandomValues", "webcrypto",
      "subtle",
    ],
    globals: ["crypto", "Crypto", "SubtleCrypto"],
  )
}

/// a digest that has taken in some bytes
type DigestState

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

// how many bytes a shake digest should have
fn length(args: List(JsVal)) -> Option(Int) {
  case types.classify(host.arg_at(args, 2)) {
    types.KNum(types.JInt(n)) -> Some(n)
    _ -> None
  }
}

// returns undefined for a digest this build doesn't have
fn digest(
  ctx: Context(host),
  result: Result(BitArray, Nil),
) -> #(Result(JsVal, JsVal), Context(host)) {
  case result {
    Ok(bytes) -> {
      let #(buffer, ctx) = host.array_buffer(ctx, bytes)
      #(Ok(buffer), ctx)
    }
    Error(Nil) -> #(Ok(types.mk_undefined()), ctx)
  }
}

fn bytes_of(ctx: Context(host), value: JsVal, next) {
  case host.bytes(ctx, value) {
    Some(bytes) -> next(bytes, ctx)
    None -> host.type_error(ctx, "expected bytes")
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
fn names() -> List(String)
