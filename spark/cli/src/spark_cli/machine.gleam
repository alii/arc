//// every builtin the cli gives a program, and what it answers when one asks
//// about the machine

import gleam/list
import gleam/result
import spark/assertion
import spark/async_hooks
import spark/blob
import spark/buffer
import spark/builtin.{type Builtin}
import spark/child_process
import spark/cjs_lexer
import spark/cluster
import spark/console
import spark/constants
import spark/contextify
import spark/crypto
import spark/dgram
import spark/diagnostics_channel
import spark/dns
import spark/dns_packets
import spark/dns_promises
import spark/dom_events
import spark/domain
import spark/domexception
import spark/encoding
import spark/events
import spark/eventsource
import spark/facts.{
  type Facts, type Interface, type User, BigEndian, Certificates, Interfaces,
  LittleEndian, Machine, Os, Process,
}
import spark/fetch
import spark/fs
import spark/global
import spark/handles
import spark/http
import spark/http_binding
import spark/https
import spark/minimatch
import spark/module
import spark/module_wrap
import spark/navigator
import spark/net
import spark/os
import spark/path
import spark/perf_hooks
import spark/platform.{type Platform}
import spark/process
import spark/punycode
import spark/querystring
import spark/readline
import spark/readline_promises
import spark/serdes
import spark/stream
import spark/stream_iter
import spark/string_decoder
import spark/structured_clone
import spark/sys
import spark/test_reporters
import spark/test_runner
import spark/timers
import spark/tls
import spark/tty
import spark/url
import spark/url_pattern
import spark/util
import spark/v8
import spark/vm
import spark/web_streams
import spark/webassembly
import spark/websocket
import spark/webstorage
import spark/worker_threads
import spark/zlib
import spark/zlib_iter

/// every builtin spark ships
pub fn builtins() -> List(Builtin(Nil)) {
  [
    async_hooks.builtin(),
    timers.builtin(),
    timers.promises_builtin(),
    fs.builtin(),
    fs.promises_builtin(),
    process.builtin(),
    os.builtin(),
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
    url_pattern.builtin(),
    events.builtin(),
    string_decoder.builtin(),
    util.builtin(),
    stream.builtin(),
    stream.promises_builtin(),
    stream.consumers_builtin(),
    stream_iter.builtin(),
    zlib_iter.builtin(),
    structured_clone.builtin(),
    zlib.builtin(),
    util.types_builtin(),
    web_streams.builtin(),
    webassembly.builtin(),
    blob.builtin(),
    fetch.builtin(),
    websocket.builtin(),
    eventsource.builtin(),
    crypto.builtin(),
    assertion.builtin(),
    assertion.strict_builtin(),
    console.builtin(),
    diagnostics_channel.builtin(),
    module.builtin(),
    https.builtin(),
    http.builtin(),
    http_binding.builtin(),
    vm.builtin(),
    contextify.builtin(),
    test_reporters.builtin(),
    test_runner.builtin(),
    v8.builtin(),
    serdes.builtin(),
    webstorage.builtin(),
    navigator.builtin(),
    dns_promises.builtin(),
    dns.builtin(),
    dns_packets.builtin(),
    module_wrap.builtin(),
    cjs_lexer.builtin(),
    minimatch.builtin(),
    dgram.builtin(),
    constants.builtin(),
    sys.builtin(),
    readline_promises.builtin(),
    readline.builtin(),
    punycode.builtin(),
    domain.builtin(),
    cluster.builtin(),
    child_process.builtin(),
    handles.builtin(),
    worker_threads.builtin(),
    tty.builtin(),
    tls.builtin(),
    ..http.parts()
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

// the cli ships no roots of its own, so the machine's stand in for both
pub fn certificates() -> Facts {
  let machine_own = read_certificates()
  Certificates(bundled: machine_own, system: machine_own, extra: [])
}

@external(erlang, "spark_cli_ffi", "parallelism")
pub fn parallelism() -> Int

pub fn this_machine(platform: Platform) -> Facts {
  Machine(
    platform:,
    arch: arch(),
    endianness: case little_endian() {
      True -> LittleEndian
      False -> BigEndian
    },
    version: "v26.11.1",
    versions: [
      #("node", "26.11.1"),
      #("spark", "0.1.0"),
      #("modules", "147"),
      #("openssl", openssl_version()),
      // not in here, but programs read them to tell what works
      #("uv", "1.52.1"),
      #("v8", "14.6.202.34-node.37"),
    ],
  )
}

pub fn this_os() -> Facts {
  Os(
    release: os_release(),
    version: os_version(),
    machine: machine(),
    hostname: hostname(),
    homedir: homedir(),
    tmpdir: tmpdir(),
    parallelism: parallelism(),
    user: user(),
  )
}

pub fn this_network() -> Facts {
  Interfaces(interfaces())
}

@external(erlang, "spark_cli_network_ffi", "interfaces")
fn interfaces() -> List(Interface)

/// the ones in /etc/resolv.conf
@external(erlang, "spark_cli_network_ffi", "name_servers")
pub fn name_servers() -> List(String)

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

@external(erlang, "spark_cli_ffi", "ppid")
fn ppid() -> Int

@external(erlang, "spark_cli_ffi", "umask")
fn umask() -> Int

@external(erlang, "spark_cli_ffi", "exec_path")
pub fn exec_path() -> String

@external(erlang, "spark_cli_ffi", "openssl_version")
fn openssl_version() -> String

// how a program that fork started is told where to find the other end
const channel_variable = "SPARK_CHANNEL"

// how a program that a spark program started is told what it's called, if that
// isn't its path
const name_variable = "SPARK_ARGV0"

/// nothing if this program wasn't forked
pub fn parent_channel(env: List(#(String, String))) -> String {
  list.key_find(env, channel_variable) |> result.unwrap("")
}

/// `argv` is the whole of process.argv
pub fn this_process(
  options options: List(String),
  argv argv: List(String),
  env env: List(#(String, String)),
  cwd cwd: String,
) -> Facts {
  let user = user()
  Process(
    env: list.filter(env, fn(variable) {
      variable.0 != channel_variable && variable.0 != name_variable
    }),
    argv:,
    argv0: list.key_find(env, name_variable) |> result.unwrap(exec_path()),
    cwd:,
    pid: pid(),
    ppid: ppid(),
    exec_path: exec_path(),
    exec_argv: options,
    uid: user.uid,
    gid: user.gid,
    umask: umask(),
  )
}
