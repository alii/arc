import spark/builtin.{type Builtin, Builtin}
import spark/js

/// node:zlib/iter: compression and decompression for node:stream/iter
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:zlib/iter",
    source: js.zlib_iter,
    natives: fn(_io) { [] },
    dependencies: [
      "spark:internal", "node:buffer", "node:stream/iter", "node:util",
      "node:zlib",
    ],
    optional: [],
    exports: [
      "compressGzip",
      "compressDeflate",
      "compressBrotli",
      "compressZstd",
      "compressGzipSync",
      "compressDeflateSync",
      "compressBrotliSync",
      "compressZstdSync",
      "decompressGzip",
      "decompressDeflate",
      "decompressBrotli",
      "decompressZstd",
      "decompressGzipSync",
      "decompressDeflateSync",
      "decompressBrotliSync",
      "decompressZstdSync",
    ],
    globals: [],
  )
}
