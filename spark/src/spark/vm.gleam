import spark/builtin.{type Builtin, Builtin}
import spark/js

/// node's lib/vm.js. A context gets a realm of its own
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:vm",
    source: js.vm,
    natives: fn(_io) { [] },
    dependencies: ["spark:internal", "spark:contextify", "node:buffer"],
    optional: ["node:module"],
    exports: [
      "Script",
      "compileFunction",
      "constants",
      "createContext",
      "createScript",
      "isContext",
      "measureMemory",
      "runInContext",
      "runInNewContext",
      "runInThisContext",
    ],
    globals: [],
  )
}
