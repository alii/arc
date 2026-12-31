import arc/host.{HostMethod}
import spark/builtin.{type Builtin, Builtin}
import spark/io.{AboutOs}
import spark/js

/// node:os, which so far has arch, platform, type, release, version,
/// machine, hostname, homedir, tmpdir, endianness, availableParallelism,
/// userInfo, constants, EOL and devNull. The host says what they are when it
/// answers AboutOs
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:os",
    source: js.os,
    natives: fn(io) {
      [
        HostMethod("facts", 0, fn(ctx, _args, _this) {
          io.ask(io, ctx, AboutOs)
        }),
      ]
    },
    dependencies: [],
    optional: ["node:buffer"],
    exports: [
      "arch", "availableParallelism", "endianness", "homedir", "hostname",
      "platform", "release", "tmpdir", "type", "userInfo", "version", "machine",
      "constants", "EOL", "devNull",
    ],
    globals: [],
  )
}
