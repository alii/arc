import spark/builtin.{type Builtin, Builtin}
import spark/js

/// the web's navigator as far as node has it: how many processors there are, the
/// language, the platform, and the locks that parts of a program can take under a
/// name
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:navigator",
    source: js.navigator,
    natives: fn(_io) { [] },
    dependencies: ["spark:internal", "node:process", "node:os"],
    optional: ["node:diagnostics_channel"],
    exports: [],
    globals: ["Navigator", "navigator"],
  )
}
