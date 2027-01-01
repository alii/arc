import spark/builtin.{type Builtin, Builtin}
import spark/js

/// node:test/reporters
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:test/reporters",
    source: js.test_reporters,
    natives: fn(_io) { [] },
    dependencies: ["spark:internal", "node:test"],
    optional: [],
    exports: ["dot", "junit", "lcov", "spec", "tap"],
    globals: [],
  )
}
