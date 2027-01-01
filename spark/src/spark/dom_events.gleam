import spark/builtin.{type Builtin, Builtin}
import spark/js

const names = [
  "Event", "CustomEvent", "MessageEvent", "EventTarget", "AbortController",
  "AbortSignal",
]

/// the dom standard's event and abort interfaces as globals: Event,
/// CustomEvent, MessageEvent, EventTarget, AbortController and AbortSignal
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:dom_events",
    source: js.dom_events,
    natives: fn(_io) { [] },
    dependencies: ["spark:internal", "node:events", "node:timers"],
    optional: ["node:worker_threads"],
    exports: names,
    globals: names,
  )
}
