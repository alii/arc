import spark/builtin.{type Builtin, Builtin}
import spark/js

/// node:assert
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:assert",
    source: js.assertion,
    natives: fn(_io) { [] },
    dependencies: ["spark:internal", "node:util"],
    optional: ["node:process", "node:buffer"],
    exports: [
      "Assert",
      "AssertionError",
      "deepEqual",
      "deepStrictEqual",
      "doesNotMatch",
      "doesNotReject",
      "doesNotThrow",
      "equal",
      "fail",
      "ifError",
      "match",
      "notDeepEqual",
      "notDeepStrictEqual",
      "notEqual",
      "notStrictEqual",
      "ok",
      "partialDeepStrictEqual",
      "rejects",
      "strict",
      "strictEqual",
      "throws",
    ],
    globals: [],
  )
}

/// node:assert/strict. Pass node:assert too
pub fn strict_builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:assert/strict",
    source: js.assertion_strict,
    natives: fn(_io) { [] },
    dependencies: ["node:assert"],
    optional: [],
    exports: [
      "Assert",
      "AssertionError",
      "deepEqual",
      "deepStrictEqual",
      "doesNotMatch",
      "doesNotReject",
      "doesNotThrow",
      "equal",
      "fail",
      "ifError",
      "match",
      "notDeepEqual",
      "notDeepStrictEqual",
      "notEqual",
      "notStrictEqual",
      "ok",
      "partialDeepStrictEqual",
      "rejects",
      "strict",
      "strictEqual",
      "throws",
    ],
    globals: [],
  )
}
