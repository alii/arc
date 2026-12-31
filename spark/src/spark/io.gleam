import arc/host
import arc/rt/types.{
  type JsVal, JFloat, mk_int, mk_number, mk_string, mk_undefined,
}
import arc/time_zone.{type Rules, type TimeZone, type TzError}
import gleam/int
import gleam/list
import gleam/option.{type Option}
import spark/facts.{type Facts}

/// everything a script can ask the outside world for
///
/// spark performs none of these; each one reaches the embedder through `Io`
pub type Want {
  /// whether `path` can be reached with this access mode (0 exists, 4 read,
  /// 2 write, 1 execute, or-ed together). node:fs access and existsSync use it
  Access(path: String, mode: Int)
  /// the canonical absolute path for `path`, with every symlink followed.
  /// The embedder answers with Text, and resolves a relative path itself
  Realpath(path: String)
  /// what is at `path`. When `follow` is false a symlink describes itself, not
  /// what it points at. The answer is Info, for node:fs stat and lstat
  Stat(path: String, follow: Bool)
  /// the text the symlink at `path` holds, as written. The answer
  /// is Text, for node:fs readlink
  Readlink(path: String)
  /// what the directory at `path` holds, in any order and without "." and
  /// "..". The answer is Entries, for node:fs readdir
  Readdir(path: String)
  /// every byte of the file at `path`. The answer is Bytes, for node:fs
  /// readFile
  ReadFile(path: String)
  /// make this http request and answer once the status and headers are in,
  /// however long the body is. `url` is an absolute http: or https: url,
  /// `headers` are sent as given and `body` is the bytes to send (none when
  /// empty). Don't follow redirects or unpack a compressed body, because fetch
  /// does both itself. The answer is Head
  Fetch(
    method: String,
    url: String,
    headers: List(#(String, String)),
    body: BitArray,
  )
  /// the next piece, of any size, of the body a Head gave this number.
  /// The answer is Bytes, or Done once the body has ended
  ReadBody(body: Int)
  /// the script won't read any more of this body, so the rest can be let go.
  /// The answer is Done
  DropBody(body: Int)
  /// this many bytes that nobody could guess. The answer is Bytes. node:crypto's
  /// randomBytes, randomUUID and the rest use it, and so does the web's
  /// crypto.getRandomValues
  Random(bytes: Int)
  /// write these bytes to the process's standard output or error, for
  /// process.stdout.write and process.stderr.write
  Write(stream: Stream, data: BitArray)
  /// open the file at `path`, for node:fs open. `flags` holds linux's O_
  /// bits. A file this creates gets exactly the permissions in `mode`: any
  /// umask was already taken off. The answer is Number, a descriptor for the
  /// wants below. 0, 1 and 2 are the standard streams and are open already
  Open(path: String, flags: Int, mode: Int)
  /// The answer is Done
  Close(fd: Int)
  /// up to `length` bytes from an open file, at `position` or else where the
  /// last read or write stopped. The answer is Bytes, and none means the end
  Read(fd: Int, length: Int, position: Option(Int))
  /// write to an open file, at `position` or else where the last read or
  /// write stopped. The answer is Number, how many bytes were written
  WriteAt(fd: Int, data: BitArray, position: Option(Int))
  /// what Stat gives, for an open file
  StatOpen(fd: Int)
  /// cut an open file down to `length` bytes, or fill it up to that with
  /// zeros. The answer is Done
  Truncate(fd: Int, length: Int)
  /// hand everything written to an open file over to the disk. The answer is
  /// Done
  Sync(fd: Int)
  /// make one directory with exactly these permissions. The answer is Done
  Mkdir(path: String, mode: Int)
  /// The answer is Done
  Rmdir(path: String)
  /// The answer is Done
  Unlink(path: String)
  /// The answer is Done
  Rename(from: String, to: String)
  /// make `path` a second name for the file at `existing`. The answer is Done
  Link(existing: String, path: String)
  /// make a symlink at `path` that holds `target` as written. The answer is
  /// Done
  MakeSymlink(target: String, path: String)
  /// The answer is Done
  SetMode(of: Target, mode: Int)
  /// The answer is Done
  SetOwner(of: Target, uid: Int, gid: Int)
  /// both times are nanoseconds since the start of 1970. The answer is Done
  SetTimes(of: Target, atime: Int, mtime: Int)
  /// the filesystem that holds `path`. The answer is Numbers: its type, then
  /// the block size, the blocks in all, free, and free to this user, then the
  /// inodes in all and free
  StatFs(path: String)
  /// send a posix signal to a process, or with 0 only ask if it's there. The
  /// answer is Done
  Kill(pid: Int, signal: Int)
  /// how long the program has used the processor for. The answer is Numbers:
  /// microseconds in its own code, then in the system's
  CpuTime
  /// The answer is Numbers, all in bytes: what the whole program takes, then its heap,
  /// then the binary data outside it
  Memory
  /// a clock that never goes back. The answer is Number, its nanoseconds
  Clock
  /// the time of day. The answer is Number, its milliseconds since the start of
  /// 1970
  TimeOfDay
  /// the time zone that the program is in, which a runtime asks for once as it
  /// starts. The answer is Zone
  LocalTimeZone
  /// what the tz database says about the zone with this name, such as
  /// "Europe/Paris". The answer is ZoneRules
  TimeZoneRules(name: String)
  /// every name that TimeZoneRules has rules for. The answer is Names
  TimeZoneNames
  /// any number from 0 up to but not including 1, for Math.random. The answer is
  /// Fraction
  AnyFraction
  /// what `process` shows. The answer is Facts with a Process
  AboutProcess
  /// what `os` shows. The answer is Facts with an Os
  AboutOs
  /// what `tls` trusts. The answer is Facts with Certificates
  TrustedRoots
  /// the file descriptors that are terminals, such as 1 and 2. The answer is
  /// Numbers
  Terminals
  /// the program is over, for process.exit and for an error nobody caught.
  /// `now` must not return from this. An embedder that can't stop answers with
  /// a Failure, and then the script carries on
  Exit(code: Int)
}

/// the file a want changes. When `follow` is false that can be a symlink
/// itself
pub type Target {
  AtPath(path: String, follow: Bool)
  OpenFile(fd: Int)
}

pub type Stream {
  Stdout
  Stderr
}

pub type Answer {
  Done
  Text(String)
  Bytes(BitArray)
  Info(FileInfo)
  Entries(List(Entry))
  Number(Int)
  Numbers(List(Int))
  Names(List(String))
  Fraction(Float)
  Zone(TimeZone)
  ZoneRules(Result(Rules, TzError))
  Facts(Facts)
  /// the answer to a Fetch: the status code and reason, the headers in the
  /// order they came, and a number the embedder picks for the body, which
  /// ReadBody and DropBody then use
  Head(status: Int, reason: String, headers: List(#(String, String)), body: Int)
}

pub type FileKind {
  File
  Directory
  Symlink
  Fifo
  Socket
  CharDevice
  BlockDevice
}

/// what stat reports for one file, field for field. `permissions` is the mode
/// without the bits that say what kind of file it is, such as 0o644. The
/// four times are nanoseconds since the start of 1970
pub type FileInfo {
  FileInfo(
    kind: FileKind,
    permissions: Int,
    size: Int,
    dev: Int,
    ino: Int,
    nlink: Int,
    uid: Int,
    gid: Int,
    rdev: Int,
    blksize: Int,
    blocks: Int,
    atime: Int,
    mtime: Int,
    ctime: Int,
    birthtime: Int,
  )
}

/// one name in a directory
pub type Entry {
  Entry(name: String, kind: FileKind)
}

/// why a want was not met, as a posix error name such as "ENOENT" or "EACCES"
pub type Failure {
  Failure(code: String)
}

/// the two doors all io goes through
pub type Io {
  Io(
    /// answer before returning. The calling process is blocked until then
    now: fn(Want) -> Result(Answer, Failure),
    /// keep the slip and return; answer it later with spark.answer
    later: fn(Want, ReplySlip) -> Nil,
  )
}

/// the right to answer one want that went through the `later` door
pub opaque type ReplySlip {
  ReplySlip(ticket: host.Ticket)
}

/// asks through `now`, for a native behind a sync api. A failure is thrown as
/// its code
pub fn ask(
  io: Io,
  ctx: host.Context(host),
  want: Want,
) -> #(Result(JsVal, JsVal), host.Context(host)) {
  encode(ctx, io.now(want))
}

/// asks through `later`, for a native behind an async api. Returns a promise
/// that settles when the slip is answered, or rejects with the failure's code
pub fn ask_later(
  io: Io,
  ctx: host.Context(host),
  want: Want,
) -> #(Result(JsVal, JsVal), host.Context(host)) {
  let #(promise, ticket, ctx) = host.suspend(ctx)
  io.later(want, ReplySlip(ticket:))
  #(Ok(promise), ctx)
}

pub fn settle(
  slip: ReplySlip,
  ctx: host.Context(host),
  result: Result(Answer, Failure),
) -> #(host.ResumeOutcome, host.Context(host)) {
  let #(encoded, ctx) = encode(ctx, result)
  host.resume(ctx, slip.ticket, encoded)
}

fn encode(
  ctx: host.Context(host),
  result: Result(Answer, Failure),
) -> #(Result(JsVal, JsVal), host.Context(host)) {
  case result {
    Ok(Done) -> #(Ok(mk_undefined()), ctx)
    Ok(Text(text)) -> #(Ok(mk_string(text)), ctx)
    Ok(Number(n)) -> #(Ok(number(n)), ctx)
    Ok(Numbers(ns)) -> {
      let #(array, ctx) = host.array(ctx, list.map(ns, number))
      #(Ok(array), ctx)
    }
    Ok(Names(names)) -> {
      let #(array, ctx) = host.array(ctx, list.map(names, mk_string))
      #(Ok(array), ctx)
    }
    Ok(Fraction(fraction)) -> #(Ok(mk_number(JFloat(fraction))), ctx)
    // only the engine asks for these, and it takes them as they are
    Ok(Zone(_)) | Ok(ZoneRules(_)) -> #(Ok(mk_undefined()), ctx)
    Ok(Facts(facts)) -> {
      let #(object, ctx) = facts.encode(ctx, facts)
      #(Ok(object), ctx)
    }
    Ok(Bytes(bytes)) -> {
      let #(buffer, ctx) = host.array_buffer(ctx, bytes)
      #(Ok(buffer), ctx)
    }
    Ok(Info(info)) -> {
      let #(fields, ctx) = host.array(ctx, stat_fields(info))
      #(Ok(fields), ctx)
    }
    Ok(Entries(entries)) -> {
      let flat =
        list.flat_map(entries, fn(entry) {
          [mk_string(entry.name), mk_int(dirent_type(entry.kind))]
        })
      let #(array, ctx) = host.array(ctx, flat)
      #(Ok(array), ctx)
    }
    Ok(Head(status:, reason:, headers:, body:)) -> {
      let flat =
        list.flat_map(headers, fn(header) {
          [mk_string(header.0), mk_string(header.1)]
        })
      let #(headers, ctx) = host.array(ctx, flat)
      let #(head, ctx) =
        host.array(ctx, [
          mk_int(status),
          mk_string(reason),
          headers,
          mk_int(body),
        ])
      #(Ok(head), ctx)
    }
    Error(Failure(code:)) -> #(Error(mk_string(code)), ctx)
  }
}

// the eighteen numbers node's own stat hands its javascript, in its order:
// dev, mode, nlink, uid, gid, rdev, blksize, ino, size, blocks, then each
// time as whole seconds and the nanoseconds left over
fn stat_fields(info: FileInfo) -> List(JsVal) {
  let mode = int.bitwise_or(kind_bits(info.kind), info.permissions)
  [
    info.dev,
    mode,
    info.nlink,
    info.uid,
    info.gid,
    info.rdev,
    info.blksize,
    info.ino,
    info.size,
    info.blocks,
  ]
  |> list.append(
    list.flat_map(
      [info.atime, info.mtime, info.ctime, info.birthtime],
      fn(time) { [time / 1_000_000_000, time % 1_000_000_000] },
    ),
  )
  |> list.map(number)
}

// a javascript number holds whole numbers exactly only up to 2^53
fn number(n: Int) -> JsVal {
  case n > 9_007_199_254_740_992 || n < -9_007_199_254_740_992 {
    True -> mk_number(JFloat(int.to_float(n)))
    False -> mk_int(n)
  }
}

// the file-type bits of a posix mode
fn kind_bits(kind: FileKind) -> Int {
  case kind {
    File -> 0o100000
    Directory -> 0o040000
    Symlink -> 0o120000
    Fifo -> 0o010000
    Socket -> 0o140000
    CharDevice -> 0o020000
    BlockDevice -> 0o060000
  }
}

// libuv's numbers for the kind of a directory entry
fn dirent_type(kind: FileKind) -> Int {
  case kind {
    File -> 1
    Directory -> 2
    Symlink -> 3
    Fifo -> 4
    Socket -> 5
    CharDevice -> 6
    BlockDevice -> 7
  }
}
