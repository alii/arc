import arc/host.{type Context, HostMethod}
import arc/rt/types.{type JsVal, JFloat, JInt, KNum, classify}
import gleam/float
import gleam/list
import gleam/option.{type Option, None, Some}
import spark/async_hooks
import spark/builtin.{type Builtin, Builtin}
import spark/io.{
  type Io, type Target, type Want, Access, AtPath, Close, Hangup, Link,
  MakeSymlink, Mkdir, NextChanges, Open, OpenFile, Read, ReadFile, Readdir,
  Readlink, Realpath, Rename, Rmdir, SetMode, SetOwner, SetTimes, Stat, StatFs,
  StatOpen, Sync, Truncate, Unlink, Watch, WriteAt,
}
import spark/js
import spark/natives.{type Next, both, bytes, number, whole}

/// node:fs. Everything it does to a file is a want the embedder answers, so
/// nothing here touches a disk
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:fs",
    source: js.fs,
    natives: fn(io) {
      list.flatten([
        async_hooks.context_natives(),
        both(io, "access", fn(ctx, args, next) {
          use path, ctx <- path(ctx, args, 0)
          use mode, ctx <- whole(ctx, args, 1)
          next(Access(path:, mode:), ctx)
        }),
        both(io, "realpath", on_path(Realpath)),
        both(io, "readlink", on_path(Readlink)),
        both(io, "readdir", on_path(Readdir)),
        both(io, "readFile", on_path(ReadFile)),
        both(io, "stat", on_path(Stat(_, follow: True))),
        both(io, "lstat", on_path(Stat(_, follow: False))),
        both(io, "fstat", on_file(StatOpen)),
        both(io, "statfs", on_path(StatFs)),
        both(io, "open", fn(ctx, args, next) {
          use path, ctx <- path(ctx, args, 0)
          use flags, ctx <- whole(ctx, args, 1)
          use mode, ctx <- whole(ctx, args, 2)
          next(Open(path:, flags:, mode:), ctx)
        }),
        both(io, "close", on_file(Close)),
        both(io, "watch", on_path(Watch)),
        both(io, "nextChanges", on_file(NextChanges)),
        both(io, "unwatch", on_file(Hangup)),
        both(io, "read", fn(ctx, args, next) {
          use fd, ctx <- whole(ctx, args, 0)
          use length, ctx <- whole(ctx, args, 1)
          next(Read(fd:, length:, position: place(args, 2)), ctx)
        }),
        both(io, "write", fn(ctx, args, next) {
          use fd, ctx <- whole(ctx, args, 0)
          use data, ctx <- bytes(ctx, args, 1)
          next(WriteAt(fd:, data:, position: place(args, 2)), ctx)
        }),
        both(io, "truncate", fn(ctx, args, next) {
          use fd, ctx <- whole(ctx, args, 0)
          use length, ctx <- whole(ctx, args, 1)
          next(Truncate(fd:, length:), ctx)
        }),
        both(io, "sync", on_file(Sync)),
        [
          // the bytes a buffer or view holds, which later changes to it don't
          // reach
          HostMethod("bytesNow", 1, fn(ctx, args, _this) {
            use data, ctx <- bytes(ctx, args, 0)
            let #(buffer, ctx) = host.array_buffer(ctx, data)
            #(Ok(buffer), ctx)
          }),
        ],
        both(io, "mkdir", fn(ctx, args, next) {
          use path, ctx <- path(ctx, args, 0)
          use mode, ctx <- whole(ctx, args, 1)
          next(Mkdir(path:, mode:), ctx)
        }),
        both(io, "rmdir", on_path(Rmdir)),
        both(io, "unlink", on_path(Unlink)),
        both(io, "rename", on_paths(Rename)),
        both(io, "link", on_paths(Link)),
        both(io, "symlink", on_paths(MakeSymlink)),
        both(io, "setMode", fn(ctx, args, next) {
          use of, ctx <- target(ctx, args)
          use mode, ctx <- whole(ctx, args, 2)
          next(SetMode(of:, mode:), ctx)
        }),
        both(io, "setOwner", fn(ctx, args, next) {
          use of, ctx <- target(ctx, args)
          use uid, ctx <- whole(ctx, args, 2)
          use gid, ctx <- whole(ctx, args, 3)
          next(SetOwner(of:, uid:, gid:), ctx)
        }),
        both(io, "setTimes", fn(ctx, args, next) {
          use of, ctx <- target(ctx, args)
          use atime, ctx <- nanoseconds(ctx, args, 2)
          use mtime, ctx <- nanoseconds(ctx, args, 3)
          next(SetTimes(of:, atime:, mtime:), ctx)
        }),
      ])
    },
    dependencies: [
      "spark:internal", "spark:loop", "node:buffer", "node:path", "node:events",
    ],
    optional: [
      "node:process", "node:url", "node:stream", "node:util", "spark:blob",
      "node:timers", "node:stream/web", "node:string_decoder",
      "spark:dom_events",
    ],
    exports: [
      "Dir",
      "Dirent",
      "FileReadStream",
      "FileWriteStream",
      "ReadStream",
      "Stats",
      "Utf8Stream",
      "WriteStream",
      "_toUnixTimestamp",
      "access",
      "accessSync",
      "appendFile",
      "appendFileSync",
      "chmod",
      "chmodSync",
      "chown",
      "chownSync",
      "close",
      "closeSync",
      "constants",
      "copyFile",
      "copyFileSync",
      "cp",
      "cpSync",
      "createReadStream",
      "createWriteStream",
      "exists",
      "existsSync",
      "fchmod",
      "fchmodSync",
      "fchown",
      "fchownSync",
      "fdatasync",
      "fdatasyncSync",
      "fstat",
      "fstatSync",
      "fsync",
      "fsyncSync",
      "ftruncate",
      "ftruncateSync",
      "futimes",
      "futimesSync",
      "glob",
      "globSync",
      "lchmod",
      "lchmodSync",
      "lchown",
      "lchownSync",
      "link",
      "linkSync",
      "lstat",
      "lstatSync",
      "lutimes",
      "lutimesSync",
      "mkdir",
      "mkdirSync",
      "mkdtemp",
      "mkdtempDisposableSync",
      "mkdtempSync",
      "open",
      "openAsBlob",
      "openAsBlobSync",
      "openSync",
      "opendir",
      "opendirSync",
      "promises",
      "read",
      "readFile",
      "readFileSync",
      "readSync",
      "readdir",
      "readdirSync",
      "readlink",
      "readlinkSync",
      "readv",
      "readvSync",
      "realpath",
      "realpathSync",
      "rename",
      "renameSync",
      "rm",
      "rmSync",
      "rmdir",
      "rmdirSync",
      "stat",
      "statSync",
      "statfs",
      "statfsSync",
      "symlink",
      "symlinkSync",
      "truncate",
      "truncateSync",
      "unlink",
      "unlinkSync",
      "unwatchFile",
      "utimes",
      "utimesSync",
      "watch",
      "watchFile",
      "write",
      "writeFile",
      "writeFileSync",
      "writeSync",
      "writev",
      "writevSync",
    ],
    globals: [],
  )
}

/// node:fs/promises. It's node:fs's `promises`, so pass that builtin too
pub fn promises_builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:fs/promises",
    source: js.fs_promises,
    natives: fn(_io: Io) { [] },
    dependencies: ["node:fs"],
    optional: [],
    exports: [
      "access", "appendFile", "chmod", "chown", "constants", "copyFile", "cp",
      "glob", "lchmod", "lchown", "link", "lstat", "lutimes", "mkdir", "mkdtemp",
      "mkdtempDisposable", "open", "opendir", "readFile", "readdir", "readlink",
      "realpath", "rename", "rm", "rmdir", "stat", "statfs", "symlink",
      "truncate", "unlink", "utimes", "watch", "writeFile",
    ],
    globals: [],
  )
}

fn on_path(want: fn(String) -> Want) {
  fn(ctx, args, next: Next(host)) {
    use path, ctx <- path(ctx, args, 0)
    next(want(path), ctx)
  }
}

fn on_paths(want: fn(String, String) -> Want) {
  fn(ctx, args, next: Next(host)) {
    use from, ctx <- path(ctx, args, 0)
    use to, ctx <- path(ctx, args, 1)
    next(want(from, to), ctx)
  }
}

fn on_file(want: fn(Int) -> Want) {
  fn(ctx, args, next: Next(host)) {
    use fd, ctx <- whole(ctx, args, 0)
    next(want(fd), ctx)
  }
}

fn path(ctx, args, at: Int, next) {
  host.validate_string(ctx, host.arg_at(args, at), "path", next)
}

// the js asks with a path and whether to follow it, or a descriptor
fn target(
  ctx: Context(host),
  args: List(JsVal),
  next: fn(Target, Context(host)) -> #(Result(JsVal, JsVal), Context(host)),
) {
  case classify(host.first_arg(args)) {
    types.KStr(path) -> {
      use follow, ctx <- host.validate_boolean(
        ctx,
        host.arg_at(args, 1),
        "follow",
      )
      next(AtPath(path:, follow:), ctx)
    }
    _ -> {
      use fd, ctx <- whole(ctx, args, 0)
      next(OpenFile(fd:), ctx)
    }
  }
}

// the js has seconds, as node's callers do
fn nanoseconds(ctx, args, at: Int, next) {
  case classify(host.arg_at(args, at)) {
    KNum(JInt(seconds)) -> next(seconds * 1_000_000_000, ctx)
    KNum(JFloat(seconds)) ->
      next(float.round(seconds *. 1_000_000.0) * 1000, ctx)
    _ -> host.type_error(ctx, "expected a time")
  }
}

fn place(args: List(JsVal), at: Int) -> Option(Int) {
  let value = host.arg_at(args, at)
  let found = case classify(value) {
    types.KBig(n) -> Some(n)
    _ -> number(value)
  }
  case found {
    Some(n) if n >= 0 -> Some(n)
    _ -> None
  }
}
