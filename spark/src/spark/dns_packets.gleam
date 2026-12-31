import spark/builtin.{type Builtin, Builtin}
import spark/js

/// how questions to name servers and their answers are written down
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:dns_packets",
    source: js.dns_packets,
    natives: fn(_io) { [] },
    dependencies: ["node:buffer"],
    optional: [],
    exports: [],
    globals: [],
  )
}
