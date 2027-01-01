import arc/host.{type Context, HostMethod}
import arc/rt/types.{type JsVal, mk_bool, mk_int, mk_string}
import gleam/list
import gleam/option.{type Option, None, Some}
import spark/builtin.{type Builtin, Builtin}
import spark/io.{
  type Io, type ZlibFormat, Configure, Deflate, Either, FeedZlib, Gzip, Hangup,
  Pack, Raw, StartZlib, Unpack, ZlibParams,
}
import spark/js
import spark/natives.{bytes, whole}

/// node's zlib: deflate, inflate, gzip, gunzip, their raw forms, unzip and
/// zstd, as one-shot calls and as streams. It's node's own javascript over
/// the compression built into the vm it runs on. There's no brotli yet. A
/// short stream keeps everything it was given and processes it all again at each
/// flush. A long one is left to the embedder, if it takes that on. Zstd never
/// is, so a long stream of that is slow
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:zlib",
    source: js.zlib,
    natives: fn(io: Io) {
      [
        // format, level, windowBits, memLevel, strategy, dictionary, how much
        // of the output to leave out, then every write so far as bytes, flush,
        // bytes, flush, ...
        HostMethod("deflate", 7, fn(ctx, args, _this) {
          case args {
            [format, level, bits, mem, strategy, dictionary, skip, ..writes] -> {
              use format, ctx <- format_of(ctx, format)
              use level, ctx <- host.validate_integer(
                ctx,
                level,
                "level",
                -1,
                9,
              )
              use bits, ctx <- host.validate_integer(ctx, bits, "bits", 8, 15)
              use mem, ctx <- host.validate_integer(ctx, mem, "mem", 1, 9)
              use strategy, ctx <- host.validate_integer(
                ctx,
                strategy,
                "strategy",
                0,
                4,
              )
              use skip, ctx <- skip_of(ctx, skip)
              case
                deflate(
                  ops(ctx, writes),
                  format,
                  level,
                  bits,
                  mem,
                  strategy,
                  host.bytes(ctx, dictionary),
                  skip,
                )
              {
                Ok(out) -> {
                  let #(buffer, ctx) = host.array_buffer(ctx, out)
                  #(Ok(buffer), ctx)
                }
                Error(code) -> #(Error(mk_string(code)), ctx)
              }
            }
            _ ->
              host.type_error(ctx, "deflate takes seven arguments and writes")
          }
        }),
        // format, windowBits, dictionary, how much of the output to leave out,
        // then every chunk so far -> [output, reached the end]
        HostMethod("inflate", 4, fn(ctx, args, _this) {
          case args {
            [format, bits, dictionary, skip, ..chunks] -> {
              use format, ctx <- format_of(ctx, format)
              use bits, ctx <- host.validate_integer(ctx, bits, "bits", 0, 15)
              use skip, ctx <- skip_of(ctx, skip)
              let data =
                list.map(chunks, host.bytes(ctx, _))
                |> option.values
              partial(
                ctx,
                inflate(data, format, bits, host.bytes(ctx, dictionary), skip),
              )
            }
            _ -> host.type_error(ctx, "inflate takes four arguments and chunks")
          }
        }),
        // what deflate and inflate take before how much to leave out -> a number
        HostMethod("startPacking", 6, fn(ctx, args, _this) {
          use format, ctx <- format_of(ctx, host.arg_at(args, 0))
          use level, ctx <- whole(ctx, args, 1)
          use window_bits, ctx <- whole(ctx, args, 2)
          use mem_level, ctx <- whole(ctx, args, 3)
          use strategy, ctx <- whole(ctx, args, 4)
          let dictionary = host.bytes(ctx, host.arg_at(args, 5))
          Pack(
            format:,
            level:,
            window_bits:,
            mem_level:,
            strategy:,
            dictionary:,
          )
          |> StartZlib
          |> io.ask(io, ctx, _)
        }),
        HostMethod("startUnpacking", 3, fn(ctx, args, _this) {
          use format, ctx <- format_of(ctx, host.arg_at(args, 0))
          use window_bits, ctx <- whole(ctx, args, 1)
          let dictionary = host.bytes(ctx, host.arg_at(args, 2))
          Unpack(format:, window_bits:, dictionary:)
          |> StartZlib
          |> io.ask(io, ctx, _)
        }),
        HostMethod("feed", 3, fn(ctx, args, _this) {
          use fd, ctx <- whole(ctx, args, 0)
          use data, ctx <- bytes(ctx, args, 1)
          use flush, ctx <- whole(ctx, args, 2)
          io.ask(io, ctx, FeedZlib(fd:, data:, flush:))
        }),
        HostMethod("tune", 3, fn(ctx, args, _this) {
          use fd, ctx <- whole(ctx, args, 0)
          use level, ctx <- whole(ctx, args, 1)
          use strategy, ctx <- whole(ctx, args, 2)
          io.ask(io, ctx, Configure(fd, ZlibParams(level:, strategy:)))
        }),
        HostMethod("hangup", 1, fn(ctx, args, _this) {
          use fd, ctx <- whole(ctx, args, 0)
          io.ask(io, ctx, Hangup(fd:))
        }),
        HostMethod("zstdCompress", 2, fn(ctx, args, _this) {
          use data, ctx <- bytes_of(ctx, host.arg_at(args, 0))
          let level = case types.classify(host.arg_at(args, 1)) {
            types.KNum(types.JInt(n)) -> Some(n)
            _ -> None
          }
          case zstd_compress(data, level) {
            Ok(out) -> {
              let #(buffer, ctx) = host.array_buffer(ctx, out)
              #(Ok(buffer), ctx)
            }
            Error(message) -> #(Error(mk_string(message)), ctx)
          }
        }),
        // bytes -> [output, whether the frame was all there]
        HostMethod("zstdDecompress", 1, fn(ctx, args, _this) {
          use data, ctx <- bytes_of(ctx, host.arg_at(args, 0))
          partial(ctx, zstd_decompress(data))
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

fn partial(
  ctx: Context(host),
  result: Result(#(BitArray, Bool), String),
) -> #(Result(JsVal, JsVal), Context(host)) {
  case result {
    Ok(#(out, finished)) -> {
      let #(buffer, ctx) = host.array_buffer(ctx, out)
      let #(pair, ctx) = host.array(ctx, [buffer, mk_bool(finished)])
      #(Ok(pair), ctx)
    }
    Error(code) -> #(Error(mk_string(code)), ctx)
  }
}

fn bytes_of(ctx: Context(host), value: JsVal, next) {
  case host.bytes(ctx, value) {
    Some(bytes) -> next(bytes, ctx)
    None -> host.type_error(ctx, "expected bytes")
  }
}

fn skip_of(ctx: Context(host), value: JsVal, next) {
  host.validate_integer(ctx, value, "skip", 0, 9_007_199_254_740_991, next)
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

// pairs up bytes, flush, bytes, flush, ..., skipping any malformed pair
fn ops(ctx: Context(host), writes: List(JsVal)) -> List(#(BitArray, Int)) {
  case writes {
    [bytes, flush, ..rest] ->
      case host.bytes(ctx, bytes), types.classify(flush) {
        Some(bytes), types.KNum(types.JInt(flush)) -> [
          #(bytes, flush),
          ..ops(ctx, rest)
        ]
        _, _ -> ops(ctx, rest)
      }
    _ -> []
  }
}

@external(erlang, "spark_zlib_ffi", "deflate")
fn deflate(
  ops: List(#(BitArray, Int)),
  format: ZlibFormat,
  level: Int,
  window_bits: Int,
  mem_level: Int,
  strategy: Int,
  dictionary: Option(BitArray),
  skip: Int,
) -> Result(BitArray, String)

@external(erlang, "spark_zlib_ffi", "inflate")
fn inflate(
  data: List(BitArray),
  format: ZlibFormat,
  window_bits: Int,
  dictionary: Option(BitArray),
  skip: Int,
) -> Result(#(BitArray, Bool), String)

@external(erlang, "spark_zlib_ffi", "zstd_compress")
fn zstd_compress(data: BitArray, level: Option(Int)) -> Result(BitArray, String)

@external(erlang, "spark_zlib_ffi", "zstd_decompress")
fn zstd_decompress(data: BitArray) -> Result(#(BitArray, Bool), String)

@external(erlang, "spark_zlib_ffi", "crc32")
fn crc32(data: BitArray, initial: Int) -> Int
