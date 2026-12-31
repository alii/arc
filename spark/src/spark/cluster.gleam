import spark/builtin.{type Builtin, Builtin}
import spark/js

/// node:cluster. Workers are other processes, which only child_process.fork can start
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:cluster",
    source: js.cluster,
    natives: fn(_io) { [] },
    dependencies: [
      "spark:internal",
      "node:events",
      "node:child_process",
      "node:path",
    ],
    optional: ["node:process"],
    exports: [
      "SCHED_NONE",
      "SCHED_RR",
      "Worker",
      "_events",
      "_eventsCount",
      "_maxListeners",
      "disconnect",
      "fork",
      "isMaster",
      "isPrimary",
      "isWorker",
      "schedulingPolicy",
      "settings",
      "setupMaster",
      "setupPrimary",
      "workers",
    ],
    globals: [],
  )
}
