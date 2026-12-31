import spark/builtin.{type Builtin, Builtin}
import spark/js

/// node:readline
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:readline",
    source: js.readline,
    natives: fn(_io) { [] },
    dependencies: [
      "spark:internal",
      "node:events",
      "node:string_decoder",
      "node:timers",
    ],
    optional: ["node:stream", "node:process", "node:fs", "node:os", "node:path"],
    exports: [
      "Interface",
      "clearLine",
      "clearScreenDown",
      "createInterface",
      "cursorTo",
      "emitKeypressEvents",
      "moveCursor",
      "promises",
    ],
    globals: [],
  )
}
