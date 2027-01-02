import arc/host.{HostMethod}
import arc/rt/types.{mk_int}
import spark/builtin.{type Builtin, Builtin}
import spark/js

/// node:perf_hooks and the `performance` global, with now, timeOrigin, marks
/// and measures. Times come from the engine's clocks, which ask `Io`
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:perf_hooks",
    source: js.perf_hooks,
    natives: fn(_io) {
      [
        HostMethod("now", 0, fn(ctx, _args, _this) {
          #(Ok(mk_int(ctx.agent.store.meta.hooks.monotonic_now())), ctx)
        }),
        HostMethod("wallClock", 0, fn(ctx, _args, _this) {
          #(Ok(mk_int(ctx.agent.store.meta.hooks.wall_clock_ms())), ctx)
        }),
      ]
    },
    dependencies: ["spark:loop", "spark:errors", "spark:domexception"],
    optional: [],
    exports: [
      "performance", "PerformanceEntry", "PerformanceMark", "PerformanceMeasure",
    ],
    globals: ["performance"],
  )
}
