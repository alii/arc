import arc/host.{HostMethod}
import spark/builtin.{type Builtin, Builtin}
import spark/io.{AboutLoad, AboutMachine, AboutNetwork, AboutOs, Priority, SetPriority}
import spark/js
import spark/natives

/// node:os. The host says what the machine is when it answers AboutMachine,
/// AboutOs, AboutNetwork and AboutLoad
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:os",
    source: js.os,
    natives: fn(io) {
      [
        HostMethod("machine", 0, fn(ctx, _args, _this) {
          io.ask(io, ctx, AboutMachine)
        }),
        HostMethod("facts", 0, fn(ctx, _args, _this) {
          io.ask(io, ctx, AboutOs)
        }),
        HostMethod("interfaces", 0, fn(ctx, _args, _this) {
          io.ask(io, ctx, AboutNetwork)
        }),
        HostMethod("load", 0, fn(ctx, _args, _this) {
          io.ask(io, ctx, AboutLoad)
        }),
        HostMethod("priority", 1, fn(ctx, args, _this) {
          use pid, ctx <- natives.whole(ctx, args, 0)
          io.ask(io, ctx, Priority(pid:))
        }),
        HostMethod("setPriority", 2, fn(ctx, args, _this) {
          use pid, ctx <- natives.whole(ctx, args, 0)
          use priority, ctx <- natives.whole(ctx, args, 1)
          io.ask(io, ctx, SetPriority(pid:, priority:))
        }),
      ]
    },
    dependencies: ["spark:internal"],
    optional: ["node:buffer", "node:process"],
    exports: [
      "arch", "availableParallelism", "cpus", "endianness", "freemem",
      "getPriority", "homedir", "hostname", "loadavg", "networkInterfaces",
      "platform", "release", "setPriority", "tmpdir", "totalmem", "type",
      "userInfo", "uptime", "version", "machine", "constants", "EOL", "devNull",
    ],
    globals: [],
  )
}
