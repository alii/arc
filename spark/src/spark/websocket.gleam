import arc/host.{type Context, HostMethod}
import arc/rt/types.{type JsVal, mk_int, mk_string}
import gleam/bit_array
import gleam/list
import gleam/option
import spark/builtin.{type Builtin, Builtin}
import spark/io.{type Io, Bytes, Failure, Random}
import spark/js
import spark/natives.{bytes, whole}

const names = ["WebSocket", "CloseEvent", "ErrorEvent"]

/// the web's WebSocket, and the two kinds of event that node only has along with
/// it. It is a socket of node:net with the frames worked out here, so there is
/// nothing for the embedder to do. A wss: url needs node:tls to connect, which it
/// can't yet, so those fail like a server that isn't there
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:websocket",
    source: js.websocket,
    natives: fn(io: Io) {
      [
        // gives a new key for a handshake and what the server answers it with
        HostMethod("key", 0, fn(ctx, _args, _this) {
          use key, ctx <- random(ctx, io, 16)
          let key = bit_array.base64_encode(key, True)
          let #(pair, ctx) =
            host.array(ctx, [mk_string(key), mk_string(accept(key))])
          #(Ok(pair), ctx)
        }),
        HostMethod("frame", 2, fn(ctx, args, _this) {
          use opcode, ctx <- whole(ctx, args, 0)
          use data, ctx <- bytes(ctx, args, 1)
          use mask, ctx <- random(ctx, io, 4)
          buffer(ctx, frame(opcode, mask, data))
        }),
        // [rest, needed, head, length], then the head and bytes of each frame
        HostMethod("frames", 1, fn(ctx, args, _this) {
          use data, ctx <- bytes(ctx, args, 0)
          let Unframed(frames:, rest:, needed:, head:, length:) = frames(data)
          let #(rest, ctx) = host.array_buffer(ctx, rest)
          let #(ctx, frames) =
            list.map_fold(frames, ctx, fn(ctx, frame) {
              let #(bytes, ctx) = host.array_buffer(ctx, frame.1)
              #(ctx, [mk_int(frame.0), bytes])
            })
          let left = [rest, io.number(needed), mk_int(head), io.number(length)]
          let #(array, ctx) = host.array(ctx, list.flatten([left, ..frames]))
          #(Ok(array), ctx)
        }),
        HostMethod("join", 1, fn(ctx, args, _this) {
          list.map(args, host.bytes(ctx, _))
          |> option.values
          |> bit_array.concat
          |> buffer(ctx, _)
        }),
        // bytes, window, limit -> [message, next window], or the code to close
        // the connection with
        HostMethod("inflate", 3, fn(ctx, args, _this) {
          use data, ctx <- bytes(ctx, args, 0)
          use window, ctx <- bytes(ctx, args, 1)
          use limit, ctx <- whole(ctx, args, 2)
          case inflate(data, window, limit) {
            Ok(#(message, window)) -> {
              let #(message, ctx) = host.array_buffer(ctx, message)
              let #(window, ctx) = host.array_buffer(ctx, window)
              let #(pair, ctx) = host.array(ctx, [message, window])
              #(Ok(pair), ctx)
            }
            Error(code) -> #(Ok(mk_int(code)), ctx)
          }
        }),
      ]
    },
    dependencies: [
      "spark:internal", "spark:dom_events", "spark:domexception",
      "spark:encoding", "spark:blob", "spark:fetch", "node:buffer", "node:net",
      "node:timers",
    ],
    optional: ["node:tls"],
    exports: names,
    globals: names,
  )
}

fn buffer(
  ctx: Context(host),
  bytes: BitArray,
) -> #(Result(JsVal, JsVal), Context(host)) {
  let #(buffer, ctx) = host.array_buffer(ctx, bytes)
  #(Ok(buffer), ctx)
}

fn random(ctx: Context(host), io: Io, count: Int, next) {
  case io.now(Random(bytes: count)) {
    Ok(Bytes(bytes)) -> next(bytes, ctx)
    Ok(_) -> host.type_error(ctx, "expected random bytes")
    Error(Failure(code:)) -> #(Error(mk_string(code)), ctx)
  }
}

type Unframed {
  Unframed(
    frames: List(#(Int, BitArray)),
    rest: BitArray,
    needed: Int,
    head: Int,
    length: Int,
  )
}

@external(erlang, "spark_websocket_ffi", "accept")
fn accept(key: String) -> String

@external(erlang, "spark_websocket_ffi", "frame")
fn frame(opcode: Int, mask: BitArray, data: BitArray) -> BitArray

@external(erlang, "spark_websocket_ffi", "frames")
fn frames(data: BitArray) -> Unframed

@external(erlang, "spark_websocket_ffi", "inflate")
fn inflate(
  data: BitArray,
  window: BitArray,
  limit: Int,
) -> Result(#(BitArray, BitArray), Int)
