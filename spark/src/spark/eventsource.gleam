import spark/builtin.{type Builtin, Builtin}
import spark/js

/// the web's EventSource, a global only with --experimental-eventsource. It reads
/// events from the body of a fetch, so there is nothing for the embedder to do
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:eventsource",
    source: js.eventsource,
    natives: fn(_io) { [] },
    dependencies: [
      "spark:internal", "spark:dom_events", "spark:domexception",
      "spark:encoding", "spark:fetch", "node:buffer", "node:timers", "node:url",
    ],
    optional: [],
    exports: ["EventSource"],
    globals: ["EventSource"],
  )
}
