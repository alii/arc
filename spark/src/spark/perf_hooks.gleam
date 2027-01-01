import spark/builtin.{type Builtin, Builtin}
import spark/histogram/natives as histogram_natives
import spark/js

/// node:perf_hooks and the `performance` global, with node's own js. The times
/// are the loop's, which asks `Io` for them
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:perf_hooks",
    source: js.perf_hooks,
    natives: fn(io) { [histogram_natives.native(io)] },
    dependencies: [
      "spark:loop", "spark:internal", "spark:dom_events", "node:timers",
    ],
    optional: [],
    exports: [
      "Performance", "PerformanceEntry", "PerformanceMark", "PerformanceMeasure",
      "PerformanceObserver", "PerformanceObserverEntryList",
      "PerformanceResourceTiming", "constants", "createHistogram",
      "createSlidingWindowHistogram", "eventLoopUtilization", "importHistogram",
      "monitorEventLoopDelay", "performance", "timerify",
    ],
    globals: [
      "performance", "Performance", "PerformanceEntry", "PerformanceMark",
      "PerformanceMeasure", "PerformanceObserver",
      "PerformanceObserverEntryList", "PerformanceResourceTiming",
    ],
  )
}
