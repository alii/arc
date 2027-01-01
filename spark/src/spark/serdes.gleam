import spark/builtin.{type Builtin, Builtin}
import spark/inspect_natives
import spark/js

/// v8's format for values as bytes, behind node:v8 and the messages between child
/// processes that ask for `serialization: "advanced"`
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:serdes",
    source: js.serdes,
    natives: fn(_io) { inspect_natives.natives() },
    dependencies: [
      "spark:internal", "spark:structured_clone", "spark:domexception",
      "node:buffer",
    ],
    optional: [],
    exports: [],
    globals: [],
  )
}
