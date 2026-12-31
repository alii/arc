//// what a program is told about itself and the machine it runs on. All of it
//// is the host's to say, as the answer to a want

import arc/host.{type Context}
import arc/rt/types.{type JsVal, mk_bool, mk_int, mk_null, mk_string}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import spark/platform.{type Platform}

pub type Facts {
  /// what scripts see on `process`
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
  /// what scripts see through `os`
  Os(
    /// decides `os.platform()`, `os.type()` and the numbers in `os.constants`
    platform: Platform,
    arch: String,
    release: String,
    version: String,
    machine: String,
    hostname: String,
    homedir: String,
    tmpdir: String,
    endianness: Endianness,
    /// what `os.availableParallelism()` reports
    parallelism: Int,
    /// who `os.userInfo()` says is running the script
    user: User,
  )
  /// the certificate authorities scripts see through `tls`, each as PEM text.
  /// `bundled` is what tls.rootCertificates lists (in node, the roots it ships
  /// with), `system` is what the machine's own store holds and `extra` is any
  /// added on top
  Certificates(bundled: List(String), system: List(String), extra: List(String))
}

pub type User {
  /// `shell` is None where there isn't one, such as on windows
  User(uid: Int, gid: Int, username: String, shell: Option(String))
}

pub type Endianness {
  LittleEndian
  BigEndian
}

@internal
pub fn encode(ctx: Context(host), facts: Facts) -> #(JsVal, Context(host)) {
  case facts {
    Process(..) -> {
      let #(env, ctx) = host.object(ctx, strings(facts.env))
      let #(argv, ctx) = texts(ctx, facts.argv)
      let #(exec_argv, ctx) = texts(ctx, facts.exec_argv)
      let argv0 = list.first(facts.argv) |> result.unwrap("node")
      let #(versions, ctx) = host.object(ctx, strings(facts.versions))
      host.object(ctx, [
        #("env", env),
        #("argv", argv),
        #("cwd", mk_string(facts.cwd)),
        #("platform", mk_string(platform.name(facts.platform))),
        #("arch", mk_string(facts.arch)),
        #("pid", mk_int(facts.pid)),
        #("ppid", mk_int(facts.ppid)),
        #("execPath", mk_string(facts.exec_path)),
        #("execArgv", exec_argv),
        #("argv0", mk_string(argv0)),
        #("uid", mk_int(facts.uid)),
        #("gid", mk_int(facts.gid)),
        #("umask", mk_int(facts.umask)),
        #("version", mk_string(facts.version)),
        #("versions", versions),
        #("stdoutIsTTY", mk_bool(facts.stdout_is_tty)),
        #("stderrIsTTY", mk_bool(facts.stderr_is_tty)),
      ])
    }
    Os(..) ->
      host.object(ctx, [
        #("platform", mk_string(platform.name(facts.platform))),
        #("arch", mk_string(facts.arch)),
        #("release", mk_string(facts.release)),
        #("version", mk_string(facts.version)),
        #("machine", mk_string(facts.machine)),
        #("hostname", mk_string(facts.hostname)),
        #("homedir", mk_string(facts.homedir)),
        #("tmpdir", mk_string(facts.tmpdir)),
        #(
          "endianness",
          mk_string(case facts.endianness {
            LittleEndian -> "LE"
            BigEndian -> "BE"
          }),
        ),
        #("parallelism", mk_int(facts.parallelism)),
        #("uid", mk_int(facts.user.uid)),
        #("gid", mk_int(facts.user.gid)),
        #("username", mk_string(facts.user.username)),
        #("shell", case facts.user.shell {
          Some(shell) -> mk_string(shell)
          None -> mk_null()
        }),
      ])
    Certificates(bundled:, system:, extra:) -> {
      let #(bundled, ctx) = texts(ctx, bundled)
      let #(system, ctx) = texts(ctx, system)
      let #(extra, ctx) = texts(ctx, extra)
      host.object(ctx, [
        #("bundled", bundled),
        #("system", system),
        #("extra", extra),
      ])
    }
  }
}

fn texts(ctx: Context(host), texts: List(String)) -> #(JsVal, Context(host)) {
  host.array(ctx, list.map(texts, mk_string))
}

fn strings(pairs: List(#(String, String))) -> List(#(String, JsVal)) {
  list.map(pairs, fn(pair) { #(pair.0, mk_string(pair.1)) })
}
