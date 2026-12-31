import spark/builtin.{type Builtin, Builtin}
import spark/js

/// node:diagnostics_channel
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:diagnostics_channel",
    source: js.diagnostics_channel,
    natives: fn(_io) { [] },
    dependencies: ["spark:internal"],
    optional: ["node:process", "node:async_hooks"],
    exports: [
      "BoundedChannel",
      "Channel",
      "boundedChannel",
      "channel",
      "hasSubscribers",
      "subscribe",
      "tracingChannel",
      "unsubscribe",
    ],
    globals: [],
  )
}
