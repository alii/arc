import spark/builtin.{type Builtin, Builtin}
import spark/js

/// node:punycode, which is deprecated in favour of the punycode package
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:punycode",
    source: js.punycode,
    natives: fn(_io) { [] },
    dependencies: ["spark:internal"],
    optional: [],
    exports: ["decode", "encode", "toASCII", "toUnicode", "ucs2", "version"],
    globals: [],
  )
}
