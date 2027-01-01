import arc/host.{HostMethod}
import spark/builtin.{type Builtin, Builtin}
import spark/io.{AboutNetwork, AboutOs}
import spark/js

/// node:os, which so far has arch, platform, type, release, version,
/// machine, hostname, homedir, tmpdir, endianness, availableParallelism,
/// userInfo, networkInterfaces, constants, EOL and devNull. The host says what
/// they are when it answers AboutOs and AboutNetwork
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:os",
    source: js.os,
    natives: fn(io) {
      [
        HostMethod("facts", 0, fn(ctx, _args, _this) {
          io.ask(io, ctx, AboutOs)
        }),
        HostMethod("interfaces", 0, fn(ctx, _args, _this) {
          io.ask(io, ctx, AboutNetwork)
        }),
      ]
    },
    dependencies: [],
    optional: ["node:buffer"],
    exports: [
      "arch", "availableParallelism", "endianness", "homedir", "hostname",
      "platform", "release", "tmpdir", "type", "userInfo", "version", "machine",
      "networkInterfaces", "constants", "EOL", "devNull",
    ],
    globals: [],
  )
}
