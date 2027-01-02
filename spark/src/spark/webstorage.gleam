import spark/builtin.{type Builtin, Builtin}
import spark/js

/// the web's Storage class with sessionStorage, and with localStorage if the
/// program has a `--localstorage-file`. That can be `:memory:`, and any other needs
/// node:fs. The file isn't one that node can read
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:webstorage",
    source: js.webstorage,
    natives: fn(_io) { [] },
    dependencies: ["spark:internal", "spark:domexception", "node:buffer"],
    optional: ["node:fs", "node:path"],
    exports: [],
    globals: ["Storage", "localStorage", "sessionStorage"],
  )
}
