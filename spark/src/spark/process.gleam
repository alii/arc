import arc/host.{HostMethod}
import arc/host_hooks
import arc/rt/store
import arc/rt/types.{mk_int}
import gleam/bit_array
import gleam/list
import gleam/option.{None, Some}
import spark/async_hooks
import spark/builtin.{type Builtin, Builtin}
import spark/io.{
  AboutMachine, AboutProcess, Clock, CpuTime, Exit, Failure, Kill, LocalTimeZone,
  Memory, Stderr, Stdout, TimeZoneOf, Write, Zone,
}
import spark/js
import spark/natives

/// node:process and the `process` global, which shows what the host answers to
/// AboutMachine and AboutProcess. It ends the program through the Exit want, so an embedder that
/// can't end it answers that with a Failure
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:process",
    source: js.process,
    natives: fn(io) {
      [
        HostMethod("machine", 0, fn(ctx, _args, _this) {
          io.ask(io, ctx, AboutMachine)
        }),
        HostMethod("facts", 0, fn(ctx, _args, _this) {
          io.ask(io, ctx, AboutProcess)
        }),
        HostMethod("now", 0, fn(ctx, _args, _this) {
          #(Ok(mk_int(ctx.agent.store.meta.hooks.monotonic_now())), ctx)
        }),
        HostMethod("write", 2, fn(ctx, args, _this) {
          use fd, ctx <- host.validate_integer(
            ctx,
            host.arg_at(args, 0),
            "fd",
            1,
            2,
          )
          let stream = case fd {
            1 -> Stdout
            _ -> Stderr
          }
          let chunk = host.arg_at(args, 1)
          case host.bytes(ctx, chunk) {
            Some(data) -> io.ask(io, ctx, Write(stream:, data:))
            None -> {
              use text, ctx <- host.validate_string(ctx, chunk, "chunk")
              io.ask(io, ctx, Write(stream:, data: bit_array.from_string(text)))
            }
          }
        }),
        HostMethod("exit", 1, fn(ctx, args, _this) {
          use code, ctx <- host.validate_integer(
            ctx,
            host.arg_at(args, 0),
            "code",
            0,
            255,
          )
          io.ask(io, ctx, Exit(code:))
        }),
        HostMethod("kill", 2, fn(ctx, args, _this) {
          let most = 2_147_483_647
          use pid, ctx <- host.validate_integer(
            ctx,
            host.arg_at(args, 0),
            "pid",
            -most,
            most,
          )
          use signal, ctx <- host.validate_integer(
            ctx,
            host.arg_at(args, 1),
            "signal",
            -most,
            most,
          )
          io.ask(io, ctx, Kill(pid:, signal:))
        }),
        HostMethod("clock", 0, fn(ctx, _args, _this) { io.ask(io, ctx, Clock) }),
        HostMethod("setTimeZone", 1, fn(ctx, args, _this) {
          let want = case types.classify(host.first_arg(args)) {
            types.KStr(setting) -> TimeZoneOf(setting:)
            _ -> LocalTimeZone
          }
          let ctx = case io.now(want) {
            Ok(Zone(time_zone)) -> {
              let hooks = ctx.agent.store.meta.hooks
              let hooks = host_hooks.HostHooks(..hooks, time_zone:)
              host.Context(..ctx, agent: store.with_hooks(ctx.agent, hooks))
            }
            Ok(_) | Error(Failure(_)) -> ctx
          }
          #(Ok(types.mk_undefined()), ctx)
        }),
        HostMethod("cpuTime", 0, fn(ctx, _args, _this) {
          io.ask(io, ctx, CpuTime)
        }),
        HostMethod("memory", 0, fn(ctx, _args, _this) {
          io.ask(io, ctx, Memory)
        }),
        ..list.append(async_hooks.context_natives(), natives.kind_of(io))
      ]
    },
    dependencies: ["spark:internal", "spark:loop", "node:events"],
    optional: [
      "node:buffer", "node:diagnostics_channel", "node:fs", "node:os",
      "node:path", "node:stream", "node:util", "node:net", "node:tty",
    ],
    exports: [
      "_debugEnd",
      "_debugProcess",
      "_events",
      "_eventsCount",
      "_exiting",
      "_fatalException",
      "_getActiveHandles",
      "_getActiveRequests",
      "_kill",
      "_linkedBinding",
      "_maxListeners",
      "_rawDebug",
      "_startProfilerIdleNotifier",
      "_stopProfilerIdleNotifier",
      "_tickCallback",
      "abort",
      "addUncaughtExceptionCaptureCallback",
      "allowedNodeEnvironmentFlags",
      "arch",
      "argv",
      "argv0",
      "availableMemory",
      "binding",
      "chdir",
      "config",
      "constrainedMemory",
      "cpuUsage",
      "cwd",
      "debugPort",
      "dlopen",
      "domain",
      "emitWarning",
      "env",
      "execArgv",
      "execPath",
      "execve",
      "exit",
      "exitCode",
      "features",
      "finalization",
      "getActiveResourcesInfo",
      "getBuiltinModule",
      "getegid",
      "geteuid",
      "getgid",
      "getgroups",
      "getuid",
      "hasUncaughtExceptionCaptureCallback",
      "hrtime",
      "initgroups",
      "kill",
      "loadEnvFile",
      "mainModule",
      "memoryUsage",
      "moduleLoadList",
      "nextTick",
      "openStdin",
      "pid",
      "platform",
      "ppid",
      "reallyExit",
      "ref",
      "release",
      "report",
      "resourceUsage",
      "setSourceMapsEnabled",
      "setUncaughtExceptionCaptureCallback",
      "setegid",
      "seteuid",
      "setgid",
      "setgroups",
      "setuid",
      "sourceMapsEnabled",
      "stderr",
      "stdin",
      "stdout",
      "threadCpuUsage",
      "title",
      "umask",
      "unref",
      "uptime",
      "version",
      "versions",
    ],
    globals: ["process"],
  )
}
