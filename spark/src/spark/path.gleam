import arc/host.{HostMethod}
import arc/rt/types.{mk_bool, mk_string}
import arc/rt/utf8
import gleam/list
import gleam/string
import spark/builtin.{type Builtin, Builtin}
import spark/io.{type Io}
import spark/js
import spark/split

const exports = [
  "_makeLong", "basename", "delimiter", "dirname", "extname", "format",
  "isAbsolute", "join", "matchesGlob", "normalize", "parse", "posix", "relative",
  "resolve", "sep", "toNamespacedPath", "win32",
]

/// path, posix or windows flavoured to match the platform the process
/// builtin was given. It reads the working directory from there too
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:path",
    source: js.path,
    natives: fn(_io: Io) {
      [
        HostMethod("normalizeString", 3, fn(ctx, args, _this) {
          use path, ctx <- host.validate_string(
            ctx,
            host.first_arg(args),
            "path",
          )
          use separator, ctx <- host.validate_string(
            ctx,
            host.arg_at(args, 2),
            "separator",
          )
          let allow_above_root = host.arg_at(args, 1) == mk_bool(True)
          #(
            Ok(mk_string(normalize_string(path, allow_above_root, separator))),
            ctx,
          )
        }),
      ]
    },
    dependencies: ["spark:errors", "node:process"],
    optional: ["spark:internal", "node:fs"],
    exports:,
    globals: [],
  )
}

pub fn posix_builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:path/posix",
    source: js.path_posix,
    natives: fn(_io: Io) { [] },
    dependencies: ["node:path"],
    optional: [],
    exports:,
    globals: [],
  )
}

pub fn win32_builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:path/win32",
    source: js.path_win32,
    natives: fn(_io: Io) { [] },
    dependencies: ["node:path"],
    optional: [],
    exports:,
    globals: [],
  )
}

/// node's normalizeString. It drops empty and `.` segments, lets each `..`
/// remove the segment before it, and leaves no separator at either end. A
/// backslash separator means windows, where a slash separates too
fn normalize_string(
  path: String,
  allow_above_root: Bool,
  separator: String,
) -> String {
  let path = case separator {
    "\\" -> utf8.replace_literal(path, "/", "\\", all: True)
    _ -> path
  }
  split.at_each(path, separator)
  |> list.fold([], fn(kept, segment) {
    case segment, kept {
      "", _ | ".", _ -> kept
      "..", [] | "..", ["..", ..] ->
        case allow_above_root {
          True -> ["..", ..kept]
          False -> kept
        }
      "..", [_, ..before] -> before
      _, _ -> [segment, ..kept]
    }
  })
  |> list.reverse
  |> string.join(separator)
}
