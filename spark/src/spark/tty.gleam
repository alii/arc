import spark/builtin.{type Builtin, Builtin}
import spark/js

/// node:tty. Its streams are the ones of spark:handles, so pass that too
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:tty",
    source: js.tty,
    natives: fn(_io) { [] },
    dependencies: ["spark:internal", "spark:handles", "node:net"],
    optional: ["node:readline"],
    exports: ["isatty", "ReadStream", "WriteStream"],
    globals: [],
  )
}
