import spark/builtin.{type Builtin, Builtin}
import spark/js

/// the thread that runs the loader hooks a program registers with
/// module.register() or --experimental-loader
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:loader_hooks",
    source: js.loader_hooks,
    natives: fn(_io) { [] },
    dependencies: [
      "spark:internal", "node:module", "node:process", "node:worker_threads",
    ],
    optional: [],
    exports: ["hooks", "run"],
    globals: [],
  )
}
