import spark/builtin.{type Builtin, Builtin}
import spark/js

/// the zip archives of node:zlib, which only reads this once a program asks
/// for them
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:zip",
    source: js.zip,
    natives: fn(_io) { [] },
    dependencies: [
      "spark:internal",
      "node:buffer",
      "node:fs",
      "node:stream",
      "node:zlib",
    ],
    optional: [],
    exports: [],
    globals: [],
  )
}
