import spark/builtin.{type Builtin, Builtin}
import spark/js

/// the web's Worker over node's own worker threads
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:webworker",
    source: js.webworker,
    natives: fn(_io) { [] },
    dependencies: [
      "spark:internal",
      "spark:loop",
      "spark:blob",
      "spark:dom_events",
      "spark:navigator",
      "node:module",
      "node:path",
      "node:timers",
      "node:vm",
      "node:worker_threads",
    ],
    optional: [],
    exports: ["Worker", "installDedicatedWorkerGlobalScope"],
    globals: [],
  )
}
