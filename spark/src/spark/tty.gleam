import arc/host.{HostMethod}
import spark/builtin.{type Builtin, Builtin}
import spark/io.{Terminals}
import spark/js

/// node:tty, where only isatty works so far, by the host's answer to Terminals
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:tty",
    source: js.tty,
    natives: fn(io) {
      [
        HostMethod("terminals", 0, fn(ctx, _args, _this) {
          io.ask(io, ctx, Terminals)
        }),
      ]
    },
    dependencies: ["spark:errors"],
    optional: [],
    exports: ["isatty", "ReadStream", "WriteStream"],
    globals: [],
  )
}
