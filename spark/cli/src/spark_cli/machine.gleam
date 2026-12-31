//// what spark is told about the machine it runs on, and every builtin it ships

import spark/assertion
import spark/async_hooks
import spark/blob
import spark/buffer
import spark/builtin.{type Builtin}
import spark/child_process
import spark/cluster
import spark/console
import spark/constants
import spark/crypto
import spark/diagnostics_channel
import spark/dom_events
import spark/domain
import spark/domexception
import spark/encoding
import spark/events
import spark/fetch
import spark/fs
import spark/global
import spark/io.{type Stream, Stderr, Stdout}
import spark/module
import spark/net
import spark/os.{type Os, type User, BigEndian, LittleEndian, Os}
import spark/path
import spark/perf_hooks
import spark/platform.{type Platform}
import spark/process.{type Process, Process}
import spark/punycode
import spark/querystring
import spark/readline
import spark/readline_promises
import spark/stream
import spark/string_decoder
import spark/structured_clone
import spark/sys
import spark/timers
import spark/tls.{Certificates}
import spark/tty
import spark/url
import spark/util
import spark/web_streams
import spark/worker_threads
import spark/zlib

/// every builtin spark ships. `argv` is the whole of process.argv
pub fn builtins(
  platform platform: Platform,
  options options: List(String),
  argv argv: List(String),
  env env: List(#(String, String)),
  cwd cwd: String,
) -> List(Builtin(Nil)) {
  [
    async_hooks.builtin(),
    timers.builtin(),
    timers.promises_builtin(),
    fs.builtin(),
    fs.promises_builtin(),
    process.builtin(this_process(platform, options, argv, env, cwd)),
    os.builtin(this_os(platform)),
    global.builtin(),
    encoding.builtin(),
    perf_hooks.builtin(),
    domexception.builtin(),
    dom_events.builtin(),
    buffer.builtin(),
    path.builtin(),
    path.posix_builtin(),
    path.win32_builtin(),
    net.builtin(),
    querystring.internal_builtin(),
    querystring.builtin(),
    url.builtin(),
    events.builtin(),
    string_decoder.builtin(),
    util.builtin(),
    stream.builtin(),
    stream.promises_builtin(),
    stream.consumers_builtin(),
    structured_clone.builtin(),
    zlib.builtin(),
    util.types_builtin(),
    web_streams.builtin(),
    blob.builtin(),
    fetch.builtin(),
    crypto.builtin(),
    assertion.builtin(),
    assertion.strict_builtin(),
    console.builtin(),
    diagnostics_channel.builtin(),
    module.builtin(),
    constants.builtin(),
    sys.builtin(),
    readline_promises.builtin(),
    readline.builtin(),
    punycode.builtin(),
    domain.builtin(),
    cluster.builtin(),
    child_process.builtin(),
    worker_threads.builtin(),
    tty.builtin(terminals()),
    // the cli ships no roots of its own, so the machine's stand in for both
    tls.builtin(
      Certificates(
        bundled: read_certificates(),
        system: read_certificates(),
        extra: [],
      ),
    ),
  ]
}

@external(erlang, "spark_cli_ffi", "os_release")
fn os_release() -> String

@external(erlang, "spark_cli_ffi", "os_version")
fn os_version() -> String

@external(erlang, "spark_cli_ffi", "machine")
fn machine() -> String

@external(erlang, "spark_cli_ffi", "hostname")
fn hostname() -> String

@external(erlang, "spark_cli_ffi", "homedir")
fn homedir() -> String

@external(erlang, "spark_cli_ffi", "tmpdir")
fn tmpdir() -> String

@external(erlang, "spark_cli_ffi", "little_endian")
fn little_endian() -> Bool

@external(erlang, "spark_cli_ffi", "user")
fn user() -> User

@external(erlang, "spark_cli_ffi", "certificates")
fn read_certificates() -> List(String)

@external(erlang, "spark_cli_ffi", "terminals")
fn terminals() -> List(Int)

@external(erlang, "spark_cli_ffi", "parallelism")
pub fn parallelism() -> Int

fn this_os(platform: Platform) -> Os {
  Os(
    platform:,
    arch: arch(),
    release: os_release(),
    version: os_version(),
    machine: machine(),
    hostname: hostname(),
    homedir: homedir(),
    tmpdir: tmpdir(),
    endianness: case little_endian() {
      True -> LittleEndian
      False -> BigEndian
    },
    parallelism: parallelism(),
    user: user(),
  )
}

@external(erlang, "spark_cli_ffi", "env")
pub fn env() -> List(#(String, String))

@external(erlang, "spark_cli_ffi", "cwd")
pub fn cwd() -> String

@external(erlang, "spark_cli_ffi", "platform")
pub fn platform() -> Result(Platform, String)

@external(erlang, "spark_cli_ffi", "arch")
fn arch() -> String

@external(erlang, "spark_cli_ffi", "pid")
pub fn pid() -> Int

@external(erlang, "spark_cli_ffi", "is_tty")
fn is_tty(stream: Stream) -> Bool

@external(erlang, "spark_cli_ffi", "ppid")
fn ppid() -> Int

@external(erlang, "spark_cli_ffi", "umask")
fn umask() -> Int

@external(erlang, "spark_cli_ffi", "exec_path")
pub fn exec_path() -> String

@external(erlang, "spark_cli_ffi", "openssl_version")
fn openssl_version() -> String

fn this_process(
  platform: Platform,
  options: List(String),
  argv: List(String),
  env: List(#(String, String)),
  cwd: String,
) -> Process {
  let user = user()
  Process(
    env:,
    argv:,
    cwd:,
    platform:,
    arch: arch(),
    pid: pid(),
    ppid: ppid(),
    exec_path: exec_path(),
    exec_argv: options,
    uid: user.uid,
    gid: user.gid,
    umask: umask(),
    version: "v26.11.1",
    versions: [
      #("node", "26.11.1"),
      #("spark", "0.1.0"),
      #("modules", "147"),
      #("openssl", openssl_version()),
    ],
    stdout_is_tty: is_tty(Stdout),
    stderr_is_tty: is_tty(Stderr),
  )
}
