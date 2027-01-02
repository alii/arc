//// tells node's options from what comes after them

import gleam/list
import gleam/pair
import gleam/string

// these take the argument that follows them as their value, unless they have
// one after an equals sign
const with_value = [
  "-C", "-e", "-pe", "-r", "--conditions", "--diagnostic-dir", "--disable-proto",
  "--disable-warning", "--dns-result-order", "--env-file",
  "--env-file-if-exists", "--eval", "--experimental-config-file",
  "--experimental-default-type", "--experimental-loader",
  "--experimental-package-map", "--experimental-test-isolation",
  "--experimental-test-tag-filter", "--icu-data-dir", "--import", "--input-type",
  "--loader", "--localstorage-file", "--max-http-header-size",
  "--openssl-config", "--redirect-warnings", "--report-dir",
  "--report-directory", "--report-filename", "--require", "--secure-heap",
  "--secure-heap-min", "--test-concurrency", "--test-coverage-exclude",
  "--test-coverage-include", "--test-global-setup", "--test-isolation",
  "--test-name-pattern", "--test-reporter", "--test-reporter-destination",
  "--test-rerun-failures", "--test-shard", "--test-skip-pattern",
  "--test-timeout", "--title", "--tls-cipher-list", "--tls-keylog",
  "--trace-event-categories", "--trace-require-module", "--unhandled-rejections",
  "--vfs-load", "--watch-path",
]

/// node's options, then the script and its arguments
pub fn split(arguments: List(String)) -> #(List(String), List(String)) {
  case arguments {
    [] | ["-", ..] -> #([], arguments)
    ["--", ..rest] -> #([], rest)
    ["-" <> _ as option, value, ..rest] ->
      case takes(option, value) {
        True ->
          pair.map_first(split(rest), fn(more) { [option, value, ..more] })
        False -> pair.map_first(split([value, ..rest]), list.prepend(_, option))
      }
    ["-" <> _, ..] -> #(arguments, [])
    _ -> #([], arguments)
  }
}

fn takes(option: String, value: String) -> Bool {
  case option {
    // the code to print is only there if it doesn't look like an option
    "-p" | "--print" -> !string.starts_with(value, "-")
    _ -> list.contains(with_value, option)
  }
}
