import spark/builtin.{type Builtin, Builtin}
import spark/js

/// node:https, which can't connect until node:tls can
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:https",
    source: js.https,
    natives: fn(_io) { [] },
    dependencies: [
      "spark:internal",
      "node:http",
      "node:net",
      "node:tls",
      "node:buffer",
      "node:url",
    ],
    optional: ["node:process"],
    exports: [
      "Agent",
      "Server",
      "createServer",
      "get",
      "globalAgent",
      "request",
    ],
    globals: [],
  )
}
