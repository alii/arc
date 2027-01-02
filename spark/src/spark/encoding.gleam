import arc/host.{HostMethod}
import arc/rt/types.{KBool, classify, mk_int, mk_string, mk_undefined}
import arc/rt/utf8
import gleam/bit_array
import gleam/option.{type Option}
import spark/builtin.{type Builtin, Builtin}
import spark/js

@external(erlang, "spark_encoding_ffi", "encoding")
fn encoding(label: String) -> Option(String)

/// gives the text and what the next call has to pass as `pending`
@external(erlang, "spark_encoding_ffi", "decode")
fn decode(
  encoding: String,
  pending: BitArray,
  bytes: BitArray,
  fatal: Bool,
  stream: Bool,
) -> Result(#(String, BitArray), Nil)

@external(erlang, "spark_buffer_ffi", "utf8_prefix")
fn utf8_prefix(text: String, size: Int) -> String

const max_safe_integer = 9_007_199_254_740_991

/// the TextEncoder and TextDecoder globals. The text work is native
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:encoding",
    source: js.encoding,
    natives: fn(_io) {
      [
        HostMethod("encode", 1, fn(ctx, args, _this) {
          use text, ctx <- host.validate_string(
            ctx,
            host.first_arg(args),
            "input",
          )
          let #(buffer, ctx) =
            host.array_buffer(ctx, bit_array.from_string(text))
          #(Ok(buffer), ctx)
        }),
        // (text, most bytes) -> [the whole characters that fit as an
        // ArrayBuffer, how many positions of the text that is]
        HostMethod("encodeUpTo", 2, fn(ctx, args, _this) {
          use text, ctx <- host.validate_string(
            ctx,
            host.first_arg(args),
            "src",
          )
          use size, ctx <- host.validate_integer(
            ctx,
            host.arg_at(args, 1),
            "size",
            0,
            max_safe_integer,
          )
          let fits = utf8_prefix(text, size)
          let #(buffer, ctx) =
            host.array_buffer(ctx, bit_array.from_string(fits))
          let #(pair, ctx) =
            host.array(ctx, [buffer, mk_int(utf8.length(fits))])
          #(Ok(pair), ctx)
        }),
        // (label) -> the encoding's name, or undefined
        HostMethod("encodingOf", 1, fn(ctx, args, _this) {
          use label, ctx <- host.validate_string(
            ctx,
            host.first_arg(args),
            "label",
          )
          let name =
            encoding(label)
            |> option.map(mk_string)
            |> option.unwrap(mk_undefined())
          #(Ok(name), ctx)
        }),
        // (encoding, what the last call left or undefined, bytes, fatal, stream)
        // -> [text, what to pass next time], or undefined for bad bytes when
        // fatal
        HostMethod("decode", 5, fn(ctx, args, _this) {
          use encoding, ctx <- host.validate_string(
            ctx,
            host.first_arg(args),
            "encoding",
          )
          // a detached buffer has no bytes
          let bytes = fn(i) {
            host.bytes(ctx, host.arg_at(args, i)) |> option.unwrap(<<>>)
          }
          let is_set = fn(i) { classify(host.arg_at(args, i)) == KBool(True) }
          case decode(encoding, bytes(1), bytes(2), is_set(3), is_set(4)) {
            Error(Nil) -> #(Ok(mk_undefined()), ctx)
            Ok(#(text, pending)) -> {
              let #(pending, ctx) = case pending {
                <<>> -> #(mk_undefined(), ctx)
                _ -> host.array_buffer(ctx, pending)
              }
              let #(pair, ctx) = host.array(ctx, [mk_string(text), pending])
              #(Ok(pair), ctx)
            }
          }
        }),
      ]
    },
    dependencies: ["spark:errors"],
    optional: [],
    exports: ["TextEncoder", "TextDecoder", "getEncodingFromLabel"],
    globals: ["TextEncoder", "TextDecoder"],
  )
}
