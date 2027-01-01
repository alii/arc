import spark/builtin.{type Builtin, Builtin}
import spark/js

/// the javascript parser that node's repl reads what's typed with
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:acorn",
    source: js.acorn,
    natives: fn(_io) { [] },
    dependencies: ["spark:internal"],
    optional: [],
    exports: [],
    globals: [],
  )
}
