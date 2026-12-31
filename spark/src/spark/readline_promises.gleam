import spark/builtin.{type Builtin, Builtin}
import spark/js

/// node:readline/promises
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:readline/promises",
    source: js.readline_promises,
    natives: fn(_io) { [] },
    dependencies: ["node:readline"],
    optional: [],
    exports: ["Interface", "Readline", "createInterface"],
    globals: [],
  )
}
