//// writes src/spark/js.gleam from js/*.js. Run it with `gleam run -m embed_js`

import gleam/list
import gleam/string
import simplifile

const names = [
  "bootstrap",
  "errors",
  "internal",
  "async_hooks",
  "timers",
  "timers_promises",
  "fs",
  "process",
  "os",
  "encoding",
  "perf_hooks",
  "fs_promises",
  "global",
  "domexception",
  "dom_events",
  "buffer",
  "path",
  "path_posix",
  "path_win32",
  "net",
  "querystring_internal",
  "querystring",
  "url",
  "url_pattern",
  "events",
  "string_decoder",
  "util",
  "stream",
  "stream_promises",
  "stream_consumers",
  "structured_clone",
  "zlib",
  "util_types",
  "tty",
  "tls",
  "web_streams",
  "webassembly",
  "stream_iter",
  "zlib_iter",
  "blob",
  "fetch",
  "websocket",
  "eventsource",
  "crypto",
  "assertion",
  "assertion_strict",
  "console",
  "diagnostics_channel",
  "module",
  "https",
  "http",
  "http_parser",
  "vm",
  "contextify",
  "test_reporters",
  "test_runner",
  "v8",
  "serdes",
  "dns_promises",
  "dns",
  "dns_packets",
  "dgram",
  "constants",
  "sys",
  "readline_promises",
  "readline",
  "punycode",
  "domain",
  "cluster",
  "child_process",
  "handles",
  "module_wrap",
  "cjs_lexer",
  "minimatch",
  "worker_threads",
  "webstorage",
  "navigator",
]

const target = "src/spark/js.gleam"

pub fn main() -> Nil {
  let assert Ok(Nil) = simplifile.write(target, generate())
  Nil
}

fn generate() -> String {
  // not constants, because every module that uses one has its own copy
  let functions =
    list.map(names, fn(name) {
      let assert Ok(source) = simplifile.read("js/" <> name <> ".js")
      let literal =
        source
        |> string.replace("\\", "\\\\")
        |> string.replace("\"", "\\\"")
      "pub fn " <> name <> "() -> String {\n  \"" <> literal <> "\"\n}\n"
    })
  "//// generated from js/*.js by `gleam run -m embed_js`; edit those instead\n\n"
  <> string.join(functions, "\n")
}

pub fn embedded_js_is_current_test() {
  let assert Ok(written) = simplifile.read(target)
  assert written == generate()
}
