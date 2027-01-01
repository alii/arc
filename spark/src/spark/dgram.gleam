import spark/builtin.{type Builtin, Builtin}
import spark/js

/// node:dgram. Its sockets are the ones of spark:handles, so pass that too
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:dgram",
    source: js.dgram,
    natives: fn(_io) { [] },
    dependencies: ["spark:internal", "spark:handles", "node:net"],
    optional: [],
    exports: ["Socket", "createSocket"],
    globals: [],
  )
}
