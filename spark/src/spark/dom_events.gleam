import arc/host.{HostMethod}
import arc/rt/types.{mk_int}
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
    natives: fn(_io) {
      [
        HostMethod("now", 0, fn(ctx, _args, _this) {
          #(Ok(mk_int(ctx.agent.store.meta.hooks.monotonic_now())), ctx)
        }),
      ]
    },
    dependencies: ["spark:loop", "spark:internal", "node:events", "node:timers"],
    optional: ["node:worker_threads"],
    exports: names,
    globals: names,
  )
}
