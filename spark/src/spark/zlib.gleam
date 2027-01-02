import arc/host.{type Context, HostMethod}
import arc/rt/types.{type JsVal, mk_bool, mk_int, mk_string}
import gleam/list
import gleam/option.{None, Some}
import spark/async_hooks
import spark/builtin.{type Builtin, Builtin}
import spark/io.{
  type Io, type ZlibFormat, Deflate, Either, FeedZlib, Gzip, Hangup, Raw,
  StartZlib, Unpack,
}
import spark/js
import spark/natives

type Inflated {
  Read(output: BitArray, left: Int)
  Failed(output: BitArray, message: String, code: String)
}

type Deflater

type Decoder

type Encoder

// a stream, which goes on from where it is
type Stream {
  Deflating(Deflater)
  Decoding(Decoder)
  Encoding(Encoder)
}

// what to do once a stream has the input. The first three are deflate's, the next
// three brotli's
type Operation {
  NoFlush
  Sync
  Full
  Process
  Flush
  Metadata
  Finish
}

/// node's zlib: deflate, inflate, gzip, gunzip, their raw forms, unzip, zstd
/// and brotli, as one-shot calls and as streams. It's node's own javascript
/// over our own brotli, and over the vm's zlib and zstd for the rest. A short
/// stream that inflates keeps everything it was given and reads it all again
/// each time. A long one is left to the embedder, if it takes that on
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:zlib",
    source: js.zlib,
    natives: fn(io: Io) {
      let brand = host.new_brand()
      [
        // format, largest window bits or 0 for any, dictionary, whether gzip
        // is over at its first end, how much of the output to leave out, how much
        // of it to give at most or 0 for all, then every chunk so far ->
        // [output, how many bytes came after the end or -1 if it needs more or -2
        // if the output is too long], or [output, message, code] for what's wrong
        // after that output
        HostMethod("inflate", 6, fn(ctx, args, _this) {
          use format, ctx <- format_of(ctx, host.first_arg(args))
          use bits, ctx <- natives.whole(ctx, args, 1)
          let is_single = host.arg_at(args, 3) == mk_bool(True)
          use skip, ctx <- natives.whole(ctx, args, 4)
          use most, ctx <- natives.whole(ctx, args, 5)
          let chunks =
            list.drop(args, 6) |> list.map(host.bytes(ctx, _)) |> option.values
          let dictionary = dictionary(ctx, args, 2)
          case
            inflate(format, bits, dictionary, is_single, skip, most, chunks)
          {
            Read(output:, left:) -> {
              let #(output, ctx) = host.array_buffer(ctx, output)
              list_of(ctx, [output, mk_int(left)])
            }
            Failed(output:, message:, code:) -> {
              let #(output, ctx) = host.array_buffer(ctx, output)
              list_of(ctx, [output, mk_string(message), mk_string(code)])
            }
          }
        }),
        // the first four that inflate takes -> a number
        HostMethod("startUnpacking", 4, fn(ctx, args, _this) {
          use format, ctx <- format_of(ctx, host.first_arg(args))
          use window_bits, ctx <- natives.whole(ctx, args, 1)
          let is_single = host.arg_at(args, 3) == mk_bool(True)
          Unpack(
            format:,
            window_bits:,
            dictionary: dictionary(ctx, args, 2),
            is_single:,
          )
          |> StartZlib
          |> io.ask(io, ctx, _)
        }),
        // that number, bytes, false -> a piece of output. Without bytes it's the
        // next piece. That number, none, true -> how many bytes came after the end
        HostMethod("feed", 3, fn(ctx, args, _this) {
          use fd, ctx <- natives.whole(ctx, args, 0)
          use data, ctx <- natives.bytes(ctx, args, 1)
          let is_last = host.arg_at(args, 2) == mk_bool(True)
          io.ask(io, ctx, FeedZlib(fd:, data:, is_last:))
        }),
        HostMethod("hangup", 1, fn(ctx, args, _this) {
          use fd, ctx <- natives.whole(ctx, args, 0)
          io.ask(io, ctx, Hangup(fd:))
        }),
        // format, window bits, memLevel, dictionary -> deflater
        HostMethod("deflater", 4, fn(ctx, args, _this) {
          use format, ctx <- format_of(ctx, host.first_arg(args))
          use bits, ctx <- host.validate_integer(
            ctx,
            host.arg_at(args, 1),
            "bits",
            8,
            15,
          )
          use mem, ctx <- host.validate_integer(
            ctx,
            host.arg_at(args, 2),
            "mem",
            1,
            9,
          )
          let #(deflater, ctx) =
            new_deflater(format, bits, mem, dictionary(ctx, args, 3))
            |> Deflating
            |> keep(ctx, brand, _)
          #(Ok(deflater), ctx)
        }),
        // deflater, bytes, node's number for the flush, level, strategy ->
        // [deflater as it is then, output]
        HostMethod("deflate", 5, fn(ctx, args, _this) {
          use stream, ctx <- held(ctx, brand, args)
          use data, ctx <- bytes_of(ctx, host.arg_at(args, 1))
          use flush, ctx <- natives.whole(ctx, args, 2)
          use level, ctx <- host.validate_integer(
            ctx,
            host.arg_at(args, 3),
            "level",
            -1,
            9,
          )
          use strategy, ctx <- natives.whole(ctx, args, 4)
          let flush = case flush {
            1 | 2 -> Sync
            3 -> Full
            4 -> Finish
            _ -> NoFlush
          }
          case stream {
            Deflating(deflater) -> {
              let #(out, deflater) =
                deflate(deflater, data, flush, level, strategy)
              written_so_far(ctx, brand, Deflating(deflater), out)
            }
            _ -> host.type_error(ctx, "expected a deflater")
          }
        }),
        // bytes, dictionary, then each param as its number and its value
        HostMethod("zstdCompress", 2, fn(ctx, args, _this) {
          use data, ctx <- bytes_of(ctx, host.arg_at(args, 0))
          let params = params(list.drop(args, 2))
          case zstd_compress(data, dictionary(ctx, args, 1), params) {
            Ok(out) -> {
              let #(buffer, ctx) = host.array_buffer(ctx, out)
              #(Ok(buffer), ctx)
            }
            Error(message) -> #(Error(mk_string(message)), ctx)
          }
        }),
        // bytes, whether there was a frame before them, dictionary, params as
        // above -> [output of the whole frames they start with, how many bytes
        // are left, whether those can't be a frame]
        HostMethod("zstdDecompress", 3, fn(ctx, args, _this) {
          use data, ctx <- bytes_of(ctx, host.arg_at(args, 0))
          let has_read = host.arg_at(args, 1) == mk_bool(True)
          let params = params(list.drop(args, 3))
          case
            zstd_decompress(data, has_read, dictionary(ctx, args, 2), params)
          {
            Ok(#(out, left, is_junk)) -> {
              let #(buffer, ctx) = host.array_buffer(ctx, out)
              list_of(ctx, [buffer, mk_int(left), mk_bool(is_junk)])
            }
            Error(message) -> #(Error(mk_string(message)), ctx)
          }
        }),
        // dictionary, whether windows can be over 16 MB -> decoder
        HostMethod("brotliDecoder", 2, fn(ctx, args, _this) {
          let is_large = host.arg_at(args, 1) == mk_bool(True)
          let #(decoder, ctx) =
            new_decoder(dictionary(ctx, args, 0), is_large)
            |> Decoding
            |> keep(ctx, brand, _)
          #(Ok(decoder), ctx)
        }),
        // decoder, bytes, room for output -> [decoder as it is then, output,
        // how many of the bytes came after the end, -1 if it needs more or -2
        // if there's more output], or [code, number] for what's wrong
        HostMethod("brotliRead", 3, fn(ctx, args, _this) {
          use stream, ctx <- held(ctx, brand, args)
          use data, ctx <- bytes_of(ctx, host.arg_at(args, 1))
          use room, ctx <- natives.whole(ctx, args, 2)
          case stream {
            Decoding(decoder) ->
              case decode(decoder, data, room) {
                Ok(#(out, what, decoder)) ->
                  read_so_far(ctx, brand, Decoding(decoder), out, what)
                Error(#(code, number)) ->
                  list_of(ctx, [mk_string(code), mk_int(number)])
              }
            _ -> host.type_error(ctx, "expected a decoder")
          }
        }),
        // quality, window bits, whether those can be over 24, dictionary ->
        // encoder
        HostMethod("brotliEncoder", 4, fn(ctx, args, _this) {
          use quality, ctx <- natives.whole(ctx, args, 0)
          use window, ctx <- natives.whole(ctx, args, 1)
          let is_large = host.arg_at(args, 2) == mk_bool(True)
          let #(encoder, ctx) =
            new_encoder(quality, window, is_large, dictionary(ctx, args, 3))
            |> Encoding
            |> keep(ctx, brand, _)
          #(Ok(encoder), ctx)
        }),
        // encoder, bytes, node's number for what to do -> [encoder as it is
        // then, output]
        HostMethod("brotliWrite", 3, fn(ctx, args, _this) {
          use stream, ctx <- held(ctx, brand, args)
          use data, ctx <- bytes_of(ctx, host.arg_at(args, 1))
          use operation, ctx <- natives.whole(ctx, args, 2)
          let operation = case operation {
            1 -> Flush
            2 -> Finish
            3 -> Metadata
            _ -> Process
          }
          case stream {
            Encoding(encoder) -> {
              let #(out, encoder) = encode(encoder, data, operation)
              written_so_far(ctx, brand, Encoding(encoder), out)
            }
            _ -> host.type_error(ctx, "expected an encoder")
          }
        }),
        HostMethod("crc32", 2, fn(ctx, args, _this) {
          use data, ctx <- bytes_of(ctx, host.arg_at(args, 0))
          use initial, ctx <- host.validate_integer(
            ctx,
            host.arg_at(args, 1),
            "value",
            0,
            4_294_967_295,
          )
          #(Ok(mk_int(crc32(data, initial))), ctx)
        }),
        ..async_hooks.context_natives()
      ]
    },
    dependencies: ["spark:internal", "spark:loop", "node:buffer", "node:stream"],
    optional: ["spark:zip"],
    exports: [
      "crc32",
      "Deflate",
      "Inflate",
      "Gzip",
      "Gunzip",
      "DeflateRaw",
      "InflateRaw",
      "Unzip",
      "BrotliCompress",
      "BrotliDecompress",
      "ZstdCompress",
      "ZstdDecompress",
      "deflate",
      "deflateSync",
      "gzip",
      "gzipSync",
      "deflateRaw",
      "deflateRawSync",
      "unzip",
      "unzipSync",
      "inflate",
      "inflateSync",
      "gunzip",
      "gunzipSync",
      "inflateRaw",
      "inflateRawSync",
      "brotliCompress",
      "brotliCompressSync",
      "brotliDecompress",
      "brotliDecompressSync",
      "zstdCompress",
      "zstdCompressSync",
      "zstdDecompress",
      "zstdDecompressSync",
      "createDeflate",
      "createInflate",
      "createDeflateRaw",
      "createInflateRaw",
      "createGzip",
      "createGunzip",
      "createUnzip",
      "createBrotliCompress",
      "createBrotliDecompress",
      "createZstdCompress",
      "createZstdDecompress",
      "constants",
      "codes",
      "ZipEntry",
      "ZipFile",
      "ZipBuffer",
      "createZipArchive",
      "createZipArchiveSync",
      "zipFiles",
      "getMaxZipContentSize",
      "setMaxZipContentSize",
    ],
    globals: [],
  )
}

fn read_so_far(ctx: Context(host), brand, stream: Stream, out, what) {
  let #(stream, ctx) = keep(ctx, brand, stream)
  let #(out, ctx) = host.array_buffer(ctx, out)
  list_of(ctx, [stream, out, mk_int(what)])
}

fn written_so_far(ctx: Context(host), brand, stream: Stream, out) {
  let #(stream, ctx) = keep(ctx, brand, stream)
  let #(out, ctx) = host.array_buffer(ctx, out)
  list_of(ctx, [stream, out])
}

fn list_of(
  ctx: Context(host),
  items: List(JsVal),
) -> #(Result(JsVal, JsVal), Context(host)) {
  let #(array, ctx) = host.array(ctx, items)
  #(Ok(array), ctx)
}

fn params(args: List(JsVal)) -> List(#(Int, Int)) {
  case args {
    [number, value, ..rest] ->
      case types.classify(number), types.classify(value) {
        types.KNum(types.JInt(number)), types.KNum(types.JInt(value)) -> [
          #(number, value),
          ..params(rest)
        ]
        _, _ -> params(rest)
      }
    _ -> []
  }
}

fn dictionary(ctx: Context(host), args: List(JsVal), index: Int) -> BitArray {
  host.bytes(ctx, host.arg_at(args, index)) |> option.unwrap(<<>>)
}

fn bytes_of(ctx: Context(host), value: JsVal, next) {
  case host.bytes(ctx, value) {
    Some(bytes) -> next(bytes, ctx)
    None -> host.type_error(ctx, "expected bytes")
  }
}

fn keep(
  ctx: Context(host),
  brand: host.Brand(Stream),
  stream: Stream,
) -> #(JsVal, Context(host)) {
  let #(object, held) =
    host.from_agent(ctx.agent, brand) |> host.alloc_host_object(stream, None)
  #(object, host.Context(..ctx, agent: held.agent))
}

fn held(ctx: Context(host), brand: host.Brand(Stream), args, next) {
  let stream =
    host.from_agent(ctx.agent, brand) |> host.read_host(host.first_arg(args))
  case stream {
    Some(stream) -> next(stream, ctx)
    None -> host.type_error(ctx, "not a stream")
  }
}

fn format_of(ctx: Context(host), value: JsVal, next) {
  case types.classify(value) {
    types.KStr("deflate") -> next(Deflate, ctx)
    types.KStr("gzip") -> next(Gzip, ctx)
    types.KStr("raw") -> next(Raw, ctx)
    types.KStr("either") -> next(Either, ctx)
    _ -> host.type_error(ctx, "unknown format")
  }
}

@external(erlang, "spark_inflate_ffi", "read")
fn inflate(
  format: ZlibFormat,
  window_bits: Int,
  dictionary: BitArray,
  is_single: Bool,
  skip: Int,
  most: Int,
  chunks: List(BitArray),
) -> Inflated

@external(erlang, "spark_deflate_ffi", "new")
fn new_deflater(
  format: ZlibFormat,
  window_bits: Int,
  mem_level: Int,
  dictionary: BitArray,
) -> Deflater

@external(erlang, "spark_deflate_ffi", "write")
fn deflate(
  deflater: Deflater,
  data: BitArray,
  flush: Operation,
  level: Int,
  strategy: Int,
) -> #(BitArray, Deflater)

@external(erlang, "spark_zlib_ffi", "zstd_compress")
fn zstd_compress(
  data: BitArray,
  dictionary: BitArray,
  params: List(#(Int, Int)),
) -> Result(BitArray, String)

@external(erlang, "spark_zlib_ffi", "zstd_decompress")
fn zstd_decompress(
  data: BitArray,
  has_read: Bool,
  dictionary: BitArray,
  params: List(#(Int, Int)),
) -> Result(#(BitArray, Int, Bool), String)

@external(erlang, "spark_zlib_ffi", "crc32")
fn crc32(data: BitArray, initial: Int) -> Int

@external(erlang, "spark_brotli_decode_ffi", "new")
fn new_decoder(dictionary: BitArray, is_large: Bool) -> Decoder

@external(erlang, "spark_brotli_decode_ffi", "step")
fn decode(
  decoder: Decoder,
  data: BitArray,
  room: Int,
) -> Result(#(BitArray, Int, Decoder), #(String, Int))

@external(erlang, "spark_brotli_encode_ffi", "new")
fn new_encoder(
  quality: Int,
  window_bits: Int,
  is_large: Bool,
  dictionary: BitArray,
) -> Encoder

@external(erlang, "spark_brotli_encode_ffi", "write")
fn encode(
  encoder: Encoder,
  data: BitArray,
  operation: Operation,
) -> #(BitArray, Encoder)
