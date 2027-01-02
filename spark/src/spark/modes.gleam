import spark/builtin.{type Builtin, Builtin}
import spark/js

/// what an option has spark do that isn't running a script: `--help`,
/// `--completion-bash` and `--run`
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:modes",
    source: js.modes,
    natives: fn(_io) { [] },
    dependencies: [
      "spark:internal", "node:child_process", "node:console", "node:fs",
      "node:path", "node:util",
    ],
    optional: [],
    exports: ["printHelp", "completion", "runScript"],
    globals: [],
  )
}
