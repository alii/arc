import spark/builtin.{type Builtin, Builtin}
import spark/js

/// node:repl
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:repl",
    source: js.repl,
    natives: fn(_io) { [] },
    dependencies: [
      "spark:internal", "spark:acorn", "node:async_hooks", "node:console",
      "node:fs", "node:module", "node:path", "node:readline", "node:url",
      "node:vm",
    ],
    optional: [],
    exports: [
      "REPLServer", "REPL_MODE_SLOPPY", "REPL_MODE_STRICT", "Recoverable",
      "isValidSyntax", "start", "writer",
    ],
    globals: [],
  )
}
