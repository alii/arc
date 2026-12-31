import arc/host.{type Context, HostMethod}
import arc/rt/types.{type JsVal, mk_bool, mk_int, mk_string}
import gleam/bit_array
import gleam/list
import gleam/option.{None, Some}
import gleam/result
import spark/async_hooks
import spark/builtin.{type Builtin, Builtin}
import spark/io.{Clock, CpuTime, Exit, Kill, Memory, Stderr, Stdout, Write}
import spark/js
import spark/platform.{type Platform}

/// what scripts see on `process`; spark never reads any of it from the machine
pub type Process {
  Process(
    env: List(#(String, String)),
    argv: List(String),
    cwd: String,
    platform: Platform,
    arch: String,
    pid: Int,
    ppid: Int,
    /// the program that runs scripts, which child_process starts again
    exec_path: String,
    /// the options given before the script, such as "--expose-internals"
    exec_argv: List(String),
    uid: Int,
    gid: Int,
    /// the permissions new files don't get, such as 0o022
    umask: Int,
    /// what `process.version` reports, such as "v26.11.1"
    version: String,
    versions: List(#(String, String)),
    stdout_is_tty: Bool,
    stderr_is_tty: Bool,
  )
}

/// node:process and the `process` global. It ends the program through the
/// Exit want, so an embedder that can't end it answers that with a Failure
pub fn builtin(process: Process) -> Builtin(host) {
  Builtin(
    specifier: "node:process",
    source: js.process,
    natives: fn(io) {
      [
        HostMethod("facts", 0, fn(ctx, _args, _this) {
          let #(facts, ctx) = facts(ctx, process)
          #(Ok(facts), ctx)
        }),
        HostMethod("now", 0, fn(ctx, _args, _this) {
          #(Ok(mk_int(ctx.agent.hooks.monotonic_now())), ctx)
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
        HostMethod("cpuTime", 0, fn(ctx, _args, _this) {
          io.ask(io, ctx, CpuTime)
        }),
        HostMethod("memory", 0, fn(ctx, _args, _this) {
          io.ask(io, ctx, Memory)
        }),
        ..async_hooks.context_natives()
      ]
    },
    dependencies: ["spark:internal", "spark:loop", "node:events"],
    optional: [
      "node:buffer", "node:diagnostics_channel", "node:fs", "node:os",
      "node:path", "node:stream", "node:util",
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

fn facts(ctx: Context(host), process: Process) -> #(JsVal, Context(host)) {
  let #(env, ctx) = host.object(ctx, strings(process.env))
  let #(argv, ctx) = host.array(ctx, list.map(process.argv, mk_string))
  let #(exec_argv, ctx) =
    host.array(ctx, list.map(process.exec_argv, mk_string))
  let argv0 = list.first(process.argv) |> result.unwrap("node") |> mk_string
  let #(versions, ctx) = host.object(ctx, strings(process.versions))
  host.object(ctx, [
    #("env", env),
    #("argv", argv),
    #("cwd", mk_string(process.cwd)),
    #("platform", mk_string(platform.name(process.platform))),
    #("arch", mk_string(process.arch)),
    #("pid", mk_int(process.pid)),
    #("ppid", mk_int(process.ppid)),
    #("execPath", mk_string(process.exec_path)),
    #("execArgv", exec_argv),
    #("argv0", argv0),
    #("uid", mk_int(process.uid)),
    #("gid", mk_int(process.gid)),
    #("umask", mk_int(process.umask)),
    #("version", mk_string(process.version)),
    #("versions", versions),
    #("stdoutIsTTY", mk_bool(process.stdout_is_tty)),
    #("stderrIsTTY", mk_bool(process.stderr_is_tty)),
  ])
}

fn strings(pairs: List(#(String, String))) -> List(#(String, JsVal)) {
  list.map(pairs, fn(pair) { #(pair.0, mk_string(pair.1)) })
}
