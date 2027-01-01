import arc/host.{HostMethod}
import arc/rt/types.{mk_int}
import spark/builtin.{type Builtin, Builtin}
import spark/js

const names = [
  "setTimeout", "clearTimeout", "setInterval", "clearInterval", "setImmediate",
  "clearImmediate",
]

/// node:timers/promises
pub fn promises_builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:timers/promises",
    source: js.timers_promises,
    natives: fn(_io) { [] },
    dependencies: ["node:timers"],
    optional: [],
    exports: ["scheduler", "setImmediate", "setInterval", "setTimeout"],
    globals: [],
  )
}

/// timers only record deadlines; the embedder's loop does the waiting and
/// calls spark.turn when one is due
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:timers",
    source: js.timers,
    natives: fn(_io) {
      [
        HostMethod("now", 0, fn(ctx, _args, _this) {
          #(Ok(mk_int(ctx.agent.store.meta.hooks.monotonic_now())), ctx)
        }),
      ]
    },
    dependencies: ["spark:loop", "spark:internal"],
    optional: [],
    exports: [
      "clearImmediate",
      "clearInterval",
      "clearTimeout",
      "promises",
      "setImmediate",
      "setInterval",
      "setTimeout",
    ],
    globals: names,
  )
}
