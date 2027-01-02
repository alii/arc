import spark/builtin.{type Builtin, Builtin}
import spark/js

/// node:console and the `console` global, which writes through
/// process.stdout and process.stderr
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:console",
    source: js.console,
    natives: fn(_io) { [] },
    dependencies: ["spark:internal", "node:process"],
    optional: [
      "node:util",
      "node:buffer",
      "node:diagnostics_channel",
      "node:perf_hooks",
      "node:tty",
    ],
    exports: [
      "Console",
      "assert",
      "clear",
      "count",
      "countReset",
      "debug",
      "dir",
      "dirxml",
      "error",
      "group",
      "groupCollapsed",
      "groupEnd",
      "info",
      "log",
      "table",
      "time",
      "timeEnd",
      "timeLog",
      "trace",
      "warn",
      "profile",
      "profileEnd",
      "timeStamp",
      "context",
      "createTask",
    ],
    globals: ["console"],
  )
}
