import arc/host.{type Context, HostMethod}
import arc/host_bytes
import arc/rt/types.{type JsVal, KStr, classify, mk_string, mk_undefined}
import gleam/option.{type Option, None, Some}
import spark/builtin.{type Builtin, Builtin}
import spark/io.{type Io}
import spark/js
import spark/plain_buffers.{type Encoding}

/// StringDecoder turns bytes into text across chunks. It holds back any
/// character that a chunk cuts short
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:string_decoder",
    source: js.string_decoder,
    natives: fn(_io: Io) {
      [
        // (typed array, encoding) -> string, undefined when a character may be cut
        HostMethod("wholeText", 2, fn(ctx, args, _this) {
          let text = whole_text(ctx, host.first_arg(args), host.arg_at(args, 1))
          #(Ok(option.unwrap(text, mk_undefined())), ctx)
        }),
      ]
    },
    dependencies: ["spark:errors", "node:buffer"],
    optional: [],
    exports: ["StringDecoder"],
    globals: [],
  )
}

fn whole_text(
  ctx: Context(host),
  view: JsVal,
  encoding: JsVal,
) -> Option(JsVal) {
  use window <- option.then(host_bytes.window(ctx, view))
  use encoding <- option.then(case classify(encoding) {
    KStr(name) -> plain_buffers.encoding_named(name)
    _ -> None
  })
  use bytes <- option.then(host_bytes.read_all(window))
  case ends_whole(bytes, encoding) {
    True -> Some(mk_string(plain_buffers.decode(bytes, encoding)))
    False -> None
  }
}

@external(erlang, "spark_buffer_ffi", "ends_whole")
fn ends_whole(bytes: BitArray, encoding: Encoding) -> Bool
