import spark/builtin.{type Builtin, Builtin}
import spark/js

/// node:sea, which tells a program that it isn't built into an executable
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:sea",
    source: js.sea,
    natives: fn(_io) { [] },
    dependencies: ["spark:internal"],
    optional: [],
    exports: [
      "getAsset", "getAssetAsBlob", "getAssetKeys", "getRawAsset", "isSea",
    ],
    globals: [],
  )
}
