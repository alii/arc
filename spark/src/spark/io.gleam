import arc/host
import arc/rt/types.{
  type JsVal, JFloat, mk_int, mk_number, mk_string, mk_undefined,
}
import arc/time_zone.{type Rules, type TimeZone, type TzError}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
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
  /// however long the body is. `id` is the script's number for it, which the two
  /// wants below use. `url` is an absolute http: or https: url, `headers` are
  /// sent as given, each character a byte, and `body` is the bytes to send (none
  /// when empty). Don't follow redirects or unpack a compressed body, because
  /// fetch does both itself. The answer is Head
  Fetch(
    id: Int,
    method: String,
    url: String,
    headers: List(#(String, String)),
    body: BitArray,
  )
  /// the next piece, of any size, of the body that answers the Fetch with this
  /// id. The answer is Bytes, or Done once the body has ended
  ReadBody(id: Int)
  /// the script wants nothing more of the Fetch with this id, which may not even
  /// have been answered yet, so its connection can be closed. If it wasn't, it
  /// still has to be answered, with any failure. The answer is Done
  DropBody(id: Int)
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
  /// the machine's network interfaces. The answer is Facts with Interfaces
  AboutNetwork
  /// how busy the machine is right now. The answer is Facts with a Load
  AboutLoad
  /// how willing a process is to let others go first, from -20 to 19. 0 is
  /// the program itself. The answer is Number
  Priority(pid: Int)
  SetPriority(pid: Int, priority: Int)
  /// where to ask for a host's name. The answer is Names, each an address or an
  /// address and a port, such as "1.1.1.1" or "[::1]:53"
  NameServers
  /// what `tls` trusts. The answer is Facts with Certificates
  TrustedRoots
  /// what a file descriptor is open on. The answer is Text: "TTY", "FILE",
  /// "PIPE", "TCP", "UDP" or "UNKNOWN"
  KindOf(fd: Int)
  /// how large a terminal is. The answer is Numbers, its columns and rows
  WindowSize(fd: Int)
  /// whether a terminal hands over each key as it's pressed, without showing it
  /// or acting on ones like ctrl-c, or whole lines
  SetRawMode(fd: Int, raw: Bool)
  /// where a program that fork started finds the one that started it. The answer
  /// is Text, the path of a local socket, or nothing if it wasn't forked
  ParentChannel
  /// start another program and answer once it's running. The answer is Numbers:
  /// its process id, then a descriptor for each of its `stdio` that is Piped or
  /// a Channel and -1 for the others
  Spawn(command: Command)
  /// how a child that Spawn started ended, once it has. The answer is Numbers:
  /// its exit code, then the signal that ended it or 0
  WaitFor(pid: Int)
  /// start another program, give it `input` and answer with Ran once it's over.
  /// After `timeout` milliseconds, unless that's 0, or once a stream has more
  /// than `limit` bytes, unless that's negative, it's sent `kill_signal`
  Run(
    command: Command,
    input: BitArray,
    timeout: Int,
    limit: Int,
    kill_signal: Int,
  )
  /// a new stream socket at this address, which can go on to listen or
  /// connect. The answer is Number, its descriptor
  Bind(at: Address, how: List(BindOption))
  /// let others connect to a bound socket. The answer is Done
  Listen(fd: Int, backlog: Int)
  /// the next connection to a socket that listens. The answer is Number, a
  /// descriptor for it
  Accept(fd: Int)
  /// connect to an address, from a bound socket or else a new one, and give up
  /// after `timeout` milliseconds. The answer is Number, a descriptor
  Connect(from: Option(Int), to: Address, timeout: Int)
  /// where a socket is, or with `peer` where its other end is. The answer is
  /// Endpoint
  NameOf(fd: Int, peer: Bool)
  /// the next bytes from a child's stream, a Channel or a socket, however many
  /// there are, or from the program's own standard input if `fd` is 0. The
  /// answer is Bytes, and none means the end
  Receive(fd: Int)
  /// write as many of these bytes to a child's stream, a Channel or a socket as
  /// can go without waiting. The answer is Number, how many that was
  Offer(fd: Int, data: BitArray)
  /// write all of these bytes to a child's stream, a Channel or a socket. The
  /// answer is Done
  Send(fd: Int, data: BitArray)
  /// send the program at the other end of a Channel these bytes and one of our
  /// open sockets, which stays open here too. A `timeout` of 0 gives up if that
  /// has to wait, with "ETIMEDOUT", and a negative one never does. The answer is
  /// Done
  Pass(fd: Int, data: BitArray, socket: Int, timeout: Int)
  /// the next bytes on a Channel, and the socket that came along. The answer is
  /// Passed
  ReceivePassed(fd: Int)
  /// nothing more will be written, though there may be more to read. The answer
  /// is Done
  Shutdown(fd: Int)
  /// change how a socket works. The answer is Done
  Configure(fd: Int, setting: Setting)
  /// how many bytes a socket holds that wait to be read, or to be sent if not
  /// `receiving`. The answer is Number
  BufferSize(fd: Int, receiving: Bool)
  /// let go of a connection, telling the other end that it was cut short. The
  /// answer is Done
  Reset(fd: Int)
  /// let go of anything the wants above opened. One that was waiting on it can
  /// answer with any Failure
  Hangup(fd: Int)
  /// a new datagram socket at this address. The answer is Number
  BindDatagram(at: Address, how: List(BindOption))
  /// The answer is Done
  SendTo(fd: Int, data: BitArray, to: Address)
  /// the same if that can go without waiting, and the failure "EAGAIN" if not
  OfferTo(fd: Int, data: BitArray, to: Address)
  /// the next datagram. The answer is Datagram
  ReceiveFrom(fd: Int)
  /// the numeric addresses of a host's name, only ipv4 ones if `family` is 4,
  /// only ipv6 ones if it's 6, and both if it's 0. The answer is Names
  Lookup(host: String, family: Int)
  /// keep this signal from ending the program. The answer is Number, for
  /// NextSignal and Hangup
  WatchSignal(signal: Int)
  /// the next time that signal comes. The answer is Done
  NextSignal(fd: Int)
  /// go on with a compressed stream that has grown too long for spark to keep.
  /// These only ever come through `now`. An embedder that can't answers with a
  /// Failure, and then spark keeps all of the stream. The answer is Number, for
  /// FeedZlib, Configure and Hangup
  StartZlib(stream: ZlibStream)
  /// write these bytes to the stream, with zlib's number for the flush. The
  /// answer is Bytes, what comes out. What's wrong with the data is a Failure by
  /// zlib's name, such as "Z_DATA_ERROR", or "trailing" if it's all after the
  /// end of something whole
  FeedZlib(fd: Int, data: BitArray, flush: Int)
  /// run another thread of the program, which has its own engine and shares all
  /// else. AboutProcess tells it that it's one, and its `env` and `options`. It
  /// starts once something is posted to its port. `limit` is how many megabytes
  /// its heap may take, if not 0. The files it opened close when it ends, unless
  /// it `leaves_files`. The answer is Numbers: its id, from 1 up, and the port at
  /// our end
  StartThread(
    name: String,
    env: List(#(String, String)),
    options: List(String),
    limit: Int,
    leaves_files: Bool,
  )
  /// how a thread ended, once it has. The answer is Numbers: its exit code, and
  /// whether it ran out of memory as 1 or 0
  WaitForThread(id: Int)
  /// end a thread, in the middle of whatever it does. The answer is Done
  StopThread(id: Int)
  /// how long a thread ran so far and how much memory it has. The answer is
  /// Numbers: microseconds and bytes
  UseOfThread(id: Int)
  /// let go of an open file or socket, for another thread. The answer is Number,
  /// for that thread's TakeOver
  HandOver(fd: Int)
  /// what another thread let go of. The answer is Number, its descriptor here
  TakeOver(handed: Int)
  /// two new ports. Each gets what's posted to the other. The answer is Numbers
  MakePorts
  /// a new port that gets what's posted to any other port with this name, and
  /// the other way around. The answer is Number
  JoinPorts(name: String)
  /// send this to the other end of a port. The answer is Done
  Post(port: Int, parcel: Parcel)
  /// wait for something to take at a port. The answer is Number, how many parcels
  /// there are, or 0 once the other end is closed
  AwaitParcel(port: Int)
  /// take the next parcel, which is a Failure if there is none. The answer is
  /// Posted
  TakeParcel(port: Int)
  /// The answer is Done
  ClosePort(port: Int)
  /// the program is over, for process.exit and for an error nobody caught.
  /// `now` must not return from this. An embedder that can't stop answers with
  /// a Failure, and then the script carries on
  Exit(code: Int)
}

/// how zlib writes or reads a stream, in zlib's own numbers
pub type ZlibStream {
  Pack(
    format: ZlibFormat,
    level: Int,
    window_bits: Int,
    mem_level: Int,
    strategy: Int,
    dictionary: Option(BitArray),
  )
  Unpack(format: ZlibFormat, window_bits: Int, dictionary: Option(BitArray))
}

pub type ZlibFormat {
  Deflate
  Gzip
  Raw
  /// gzip or deflate, whichever it starts as
  Either
}

/// the file a want changes. When `follow` is false that can be a symlink
/// itself
pub type Target {
  AtPath(path: String, follow: Bool)
  OpenFile(fd: Int)
}

/// what goes through a port: bytes, and what can't be written as bytes. The
/// `ports` leave the thread that posts them, and belong to the one that takes
/// them
pub type Parcel {
  Parcel(data: BitArray, ports: List(Int), memory: List(host.SharedMemory))
}

/// a program to start. `env` is the whole of its environment, and a `file`
/// with no slash is looked for in that environment's PATH
pub type Command {
  Command(
    file: String,
    /// its argv[0], most often the same as `file`
    called: String,
    args: List(String),
    env: List(#(String, String)),
    cwd: String,
    stdio: List(ChildStream),
  )
}

pub type Setting {
  /// send what's written at once instead of gathering small pieces
  NoDelay(on: Bool)
  /// check on a quiet connection after so many seconds and then every so many,
  /// and call it lost when so many checks go unanswered. 0 leaves a number as
  /// the system has it
  KeepAlive(on: Bool, after: Int, every: Int, times: Int)
  /// how many networks a datagram may cross
  TimeToLive(hops: Int)
  MulticastTimeToLive(hops: Int)
  /// whether datagrams may go to everyone on a network
  Broadcast(on: Bool)
  /// whether what's sent to a group comes back to this machine too
  MulticastLoopback(on: Bool)
  /// where datagrams for a group leave the machine, as an ipv4 address or an
  /// ipv6 one with its zone, such as "::%eth0"
  MulticastInterface(address: String)
  /// take datagrams for a group, or stop that. `interface` and `source` are
  /// empty for any
  JoinGroup(group: String, interface: String, source: String)
  LeaveGroup(group: String, interface: String, source: String)
  SendBuffer(bytes: Int)
  ReceiveBuffer(bytes: Int)
  /// how a stream from StartZlib is compressed from here on
  ZlibParams(level: Int, strategy: Int)
}

/// how a socket takes its address
pub type BindOption {
  /// an ipv6 address doesn't take ipv4 too
  OnlyV6
  /// others may have the same address already
  ShareAddress
  /// others that ask for this too may have the same port, and what arrives is
  /// split between them
  ReusePort
}

/// what a child gets as one of its standard streams, or as one after those
pub type ChildStream {
  /// it reads as empty, and writes go nowhere
  Nothing
  Piped
  /// a socket both sides write to, for fork's messages. How the child finds its
  /// end is up to the embedder
  Channel
  /// the program's own standard stream with this number
  Same(fd: Int)
}

pub type Address {
  /// `host` is an ip address, not a name
  Internet(host: String, port: Int)
  Local(path: String)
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
  /// an ip address and port, or for a local socket its path and 0
  Endpoint(host: String, port: Int)
  Datagram(data: BitArray, host: String, port: Int)
  Passed(data: BitArray, socket: Option(#(Int, SocketKind)))
  Posted(Parcel)
  /// the answer to a Run: like WaitFor's, then what each Piped stream wrote, by
  /// number. `error` is "ETIMEDOUT" or "ENOBUFS" if the child was stopped, else ""
  Ran(
    pid: Int,
    code: Int,
    signal: Int,
    output: List(#(Int, BitArray)),
    error: String,
  )
  /// the answer to a Fetch: the status code, the reason and the headers in the
  /// order they came, with a character for each of their bytes
  Head(status: Int, reason: String, headers: List(#(String, String)))
}

pub type SocketKind {
  Tcp
  Udp
  LocalSocket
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

/// whether a program that has nothing else left to do still waits for this
/// want's answer. It doesn't for the ones that can take forever, such as the
/// next connection to a server. When it should, `spark.turn` says Waiting
pub fn holds_program(want: Want) -> Bool {
  case want {
    Accept(..)
    | Receive(..)
    | ReceiveFrom(..)
    | ReceivePassed(..)
    | WaitFor(..)
    | WaitForThread(..)
    | AwaitParcel(..)
    | NextSignal(..) -> False
    _ -> True
  }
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
    Ok(Endpoint(host:, port:)) -> {
      let #(array, ctx) = host.array(ctx, [mk_string(host), mk_int(port)])
      #(Ok(array), ctx)
    }
    Ok(Datagram(data:, host:, port:)) -> {
      let #(buffer, ctx) = host.array_buffer(ctx, data)
      let #(array, ctx) =
        host.array(ctx, [buffer, mk_string(host), mk_int(port)])
      #(Ok(array), ctx)
    }
    Ok(Passed(data:, socket:)) -> {
      let #(buffer, ctx) = host.array_buffer(ctx, data)
      let #(fd, kind) = case socket {
        None -> #(-1, "")
        Some(#(fd, Tcp)) -> #(fd, "tcp")
        Some(#(fd, Udp)) -> #(fd, "udp")
        Some(#(fd, LocalSocket)) -> #(fd, "pipe")
      }
      let #(array, ctx) = host.array(ctx, [buffer, mk_int(fd), mk_string(kind)])
      #(Ok(array), ctx)
    }
    Ok(Posted(Parcel(data:, ports:, memory:))) -> {
      let #(buffer, ctx) = host.array_buffer(ctx, data)
      let #(ports, ctx) = host.array(ctx, list.map(ports, mk_int))
      let #(ctx, memory) =
        list.map_fold(memory, ctx, fn(ctx, memory) {
          let #(buffer, ctx) = host.shared_array_buffer(ctx, memory)
          #(ctx, buffer)
        })
      let #(memory, ctx) = host.array(ctx, memory)
      let #(array, ctx) = host.array(ctx, [buffer, ports, memory])
      #(Ok(array), ctx)
    }
    Ok(Ran(pid:, code:, signal:, output:, error:)) -> {
      let #(ctx, streams) =
        list.map_fold(output, ctx, fn(ctx, stream) {
          let #(number, bytes) = stream
          let #(buffer, ctx) = host.array_buffer(ctx, bytes)
          let #(pair, ctx) = host.array(ctx, [mk_int(number), buffer])
          #(ctx, pair)
        })
      let #(streams, ctx) = host.array(ctx, streams)
      let #(array, ctx) =
        host.array(ctx, [
          mk_int(pid),
          mk_int(code),
          mk_int(signal),
          streams,
          mk_string(error),
        ])
      #(Ok(array), ctx)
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
    Ok(Head(status:, reason:, headers:)) -> {
      let flat =
        list.flat_map(headers, fn(header) {
          [mk_string(header.0), mk_string(header.1)]
        })
      let #(headers, ctx) = host.array(ctx, flat)
      let #(head, ctx) =
        host.array(ctx, [mk_int(status), mk_string(reason), headers])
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

/// a javascript number holds whole numbers exactly only up to 2^53
pub fn number(n: Int) -> JsVal {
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
