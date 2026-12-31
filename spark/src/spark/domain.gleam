import spark/builtin.{type Builtin, Builtin}
import spark/js

/// node:domain, which is deprecated but still catches errors for old programs
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:domain",
    source: js.domain,
    natives: fn(_io) { [] },
    dependencies: [
      "spark:internal",
      "node:async_hooks",
      "node:events",
      "node:process",
    ],
    optional: [],
    exports: ["Domain", "_stack", "active", "create", "createDomain"],
    globals: [],
  )
}
