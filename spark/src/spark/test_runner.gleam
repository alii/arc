import spark/builtin.{type Builtin, Builtin}
import spark/js

/// node:test and its command line runner, `spark --test`
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:test",
    source: js.test_runner,
    natives: fn(_io) { [] },
    dependencies: [
      "spark:internal",
      "spark:loop",
      "node:async_hooks",
      "node:process",
      "node:module",
      "node:worker_threads",
    ],
    optional: [
      "node:assert",
      "node:buffer",
      "node:child_process",
      "node:diagnostics_channel",
      "node:events",
      "node:fs",
      "node:os",
      "node:path",
      "node:readline",
      "node:stream",
      "node:timers",
      "node:timers/promises",
      "node:url",
      "node:util",
      "node:v8",
      "spark:dom_events",
      "node:console",
    ],
    exports: [
      "after",
      "afterEach",
      "assert",
      "before",
      "beforeEach",
      "describe",
      "expectFailure",
      "getTestContext",
      "it",
      "mock",
      "only",
      "run",
      "skip",
      "snapshot",
      "suite",
      "test",
      "todo",
    ],
    globals: [],
  )
}
