import spark/builtin.{type Builtin, Builtin}
import spark/js

/// node:worker_threads, for its message ports and channels. A program has just
/// the one thread, and making a Worker throws
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:worker_threads",
    source: js.worker_threads,
    natives: fn(_io) { [] },
    dependencies: [
      "spark:loop", "spark:internal", "spark:structured_clone",
      "spark:domexception", "spark:dom_events", "node:events", "node:stream",
    ],
    optional: ["node:process"],
    exports: [
      "BroadcastChannel",
      "MessageChannel",
      "MessagePort",
      "SHARE_ENV",
      "Worker",
      "getEnvironmentData",
      "isInternalThread",
      "isMainThread",
      "isMarkedAsUntransferable",
      "markAsUncloneable",
      "markAsUntransferable",
      "moveMessagePortToContext",
      "parentPort",
      "postMessageToThread",
      "receiveMessageOnPort",
      "resourceLimits",
      "setEnvironmentData",
      "threadId",
      "threadName",
      "workerData",
    ],
    globals: ["BroadcastChannel", "MessageChannel", "MessagePort"],
  )
}
