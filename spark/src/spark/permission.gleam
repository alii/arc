import spark/builtin.{type Builtin, Builtin}
import spark/js

/// what a program may do that runs with node's `--permission`. The bindings that
/// reach outside ask it first
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:permission",
    source: js.permission,
    natives: fn(_io) { [] },
    dependencies: [
      "spark:internal",
      "node:buffer",
      "node:diagnostics_channel",
      "node:path",
    ],
    optional: [],
    exports: ["guard", "denied", "check", "freely", "setUp", "forProcess"],
    globals: [],
  )
}
