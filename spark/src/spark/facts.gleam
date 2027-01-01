//// what a program is told about itself and the machine it runs on. All of it
//// is the host's to say, as the answer to a want

import arc/host.{type Context}
import arc/rt/types.{
  type JsVal, JFloat, mk_bool, mk_int, mk_null, mk_number, mk_string,
}
import gleam/list
import gleam/option.{type Option, None, Some}
import spark/platform.{type Platform}

pub type Facts {
  /// what scripts see on `process`
  Process(
    env: List(#(String, String)),
    argv: List(String),
    /// the name the program was called by
    argv0: String,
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
    /// which thread of the program this is. None for the one it started with
    thread: Option(Thread),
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
  /// what scripts see through `os` that changes all the time. Memory is in
  /// bytes, and the averages are of how many processes wanted to run in the
  /// last 1, 5 and 15 minutes
  Load(
    uptime_seconds: Float,
    total_memory: Int,
    free_memory: Int,
    averages: List(Float),
    cpus: List(Cpu),
  )
  /// what scripts see through `os.networkInterfaces()`
  Interfaces(interfaces: List(Interface))
  /// the certificate authorities scripts see through `tls`, each as PEM text.
  /// `bundled` is what tls.rootCertificates lists (in node, the roots it ships
  /// with), `system` is what the machine's own store holds and `extra` is any
  /// added on top
  Certificates(bundled: List(String), system: List(String), extra: List(String))
}

/// `port` is where it gets what the thread that started it posts
pub type Thread {
  Thread(id: Int, name: String, port: Int)
}

/// one address of a network interface. `netmask` is written as an address too
pub type Interface {
  Interface(
    name: String,
    address: String,
    netmask: String,
    /// such as "02:fc:00:00:00:01"
    mac: String,
    /// whether it only reaches this machine
    internal: Bool,
    /// the zone an ipv6 address belongs to, or 0
    scope: Int,
  )
}

/// `mhz` is 0 if it isn't known. The rest is how many milliseconds it has
/// spent on what
pub type Cpu {
  Cpu(
    model: String,
    mhz: Int,
    user: Int,
    nice: Int,
    sys: Int,
    idle: Int,
    irq: Int,
  )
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
      let #(versions, ctx) = host.object(ctx, strings(facts.versions))
      let thread = option.unwrap(facts.thread, Thread(0, "", -1))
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
        #("argv0", mk_string(facts.argv0)),
        #("uid", mk_int(facts.uid)),
        #("gid", mk_int(facts.gid)),
        #("umask", mk_int(facts.umask)),
        #("version", mk_string(facts.version)),
        #("versions", versions),
        #("threadId", mk_int(thread.id)),
        #("threadName", mk_string(thread.name)),
        #("threadPort", mk_int(thread.port)),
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
    Load(uptime_seconds:, total_memory:, free_memory:, averages:, cpus:) -> {
      let #(averages, ctx) = host.array(ctx, list.map(averages, float))
      let #(cpus, ctx) =
        list.fold(cpus, #([], ctx), fn(done, cpu) {
          let #(entries, ctx) = done
          let #(times, ctx) =
            host.object(ctx, [
              #("user", mk_int(cpu.user)),
              #("nice", mk_int(cpu.nice)),
              #("sys", mk_int(cpu.sys)),
              #("idle", mk_int(cpu.idle)),
              #("irq", mk_int(cpu.irq)),
            ])
          let #(entry, ctx) =
            host.object(ctx, [
              #("model", mk_string(cpu.model)),
              #("speed", mk_int(cpu.mhz)),
              #("times", times),
            ])
          #([entry, ..entries], ctx)
        })
      let #(cpus, ctx) = host.array(ctx, list.reverse(cpus))
      host.object(ctx, [
        #("uptime", float(uptime_seconds)),
        #("total", mk_int(total_memory)),
        #("free", mk_int(free_memory)),
        #("averages", averages),
        #("cpus", cpus),
      ])
    }
    Interfaces(interfaces:) -> {
      let #(interfaces, ctx) =
        list.fold(interfaces, #([], ctx), fn(done, interface) {
          let #(entries, ctx) = done
          let #(entry, ctx) =
            host.object(ctx, [
              #("name", mk_string(interface.name)),
              #("address", mk_string(interface.address)),
              #("netmask", mk_string(interface.netmask)),
              #("mac", mk_string(interface.mac)),
              #("internal", mk_bool(interface.internal)),
              #("scope", mk_int(interface.scope)),
            ])
          #([entry, ..entries], ctx)
        })
      host.array(ctx, list.reverse(interfaces))
    }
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

fn float(value: Float) -> JsVal {
  mk_number(JFloat(value))
}

fn texts(ctx: Context(host), texts: List(String)) -> #(JsVal, Context(host)) {
  host.array(ctx, list.map(texts, mk_string))
}

fn strings(pairs: List(#(String, String))) -> List(#(String, JsVal)) {
  list.map(pairs, fn(pair) { #(pair.0, mk_string(pair.1)) })
}
