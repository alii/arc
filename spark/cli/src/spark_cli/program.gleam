//// runs one program to its end

import arc/engine
import arc/host_hooks
import arc/zoneinfo
import gleam/bit_array
import gleam/erlang/process.{type Subject}
import gleam/float
import gleam/option.{None}
import gleam/result
import spark.{
  type Prepared, type Runtime, type StartError, Finished, Waiting, WakeIn,
}
import spark/facts.{type Facts}
import spark/io.{
  type Answer, type Failure, type Io, type ReplySlip, type Stream, type Want,
  AboutLoad, AboutMachine, AboutNetwork, AboutOs, AboutProcess, Accept, Access,
  AnyFraction, Bind, BindDatagram, BufferSize, Bytes, Clock, Close, Configure,
  Connect, CpuTime, DropBody, Exit, Facts, FeedZlib, Fetch, Fraction, Hangup, Io,
  Kill, KindOf, Link, Listen, LocalTimeZone, Lookup, MakeSymlink, Memory, Mkdir,
  NameOf, NameServers, Names, NamesOf, NextChanges, Number, Offer, OfferTo, Open,
  ParentChannel, Pass, Priority, Random, Read, ReadBody, ReadFile, Readdir,
  Readlink, Realpath, Receive, ReceiveFrom, ReceivePassed, Rename, Reset, Rmdir,
  Run, Send, SendTo, SetMode, SetOwner, SetPriority, SetRawMode, SetTimes,
  Shutdown, Spawn, StartZlib, Stat, StatFs, StatOpen, Stderr, Stdout, Sync, Text,
  TimeOfDay, TimeZoneNames, TimeZoneRules, Truncate, TrustedRoots, Unlink,
  UnwatchSignal, WaitFor, Watch, WatchSignal, WindowSize, Write, WriteAt, Zone,
  ZoneRules,
}
import spark/platform.{type Platform}
import spark_cli/files.{type Files}
import spark_cli/handles.{type Handles, type Vm, Vm}
import spark_cli/load
import spark_cli/machine
import spark_cli/terminal
import spark_cli/watch

/// what to run and what it runs with
pub type Program {
  Program(
    platform: Platform,
    /// node's options, for process.execArgv
    options: List(String),
    /// the script and what comes after it
    arguments: List(String),
    env: fn() -> List(#(String, String)),
    /// where relative paths start from
    cwd: fn() -> String,
    write: fn(Stream, BitArray) -> Result(Answer, Failure),
    /// whether it has the erlang vm to itself: `write` goes to the vm's own
    /// streams, so that a child can have those, and its signals are the
    /// program's
    owns_vm: Bool,
    /// sends a process a signal
    kill: fn(Int, Int) -> Result(Answer, Failure),
    /// ends the program and never returns
    exit: fn(Int) -> Nil,
  )
}

type Message {
  Asked
  // these don't keep the program going
  Overheard(slip: ReplySlip, result: Result(Answer, Failure))
  Answered(slip: ReplySlip, result: Result(Answer, Failure))
  Signalled(signal: Int)
}

type Running {
  Running(program: Program, inbox: Subject(Message))
}

pub fn run(
  prepared: Prepared(Nil),
  program: Program,
) -> Result(Nil, StartError) {
  let running = Running(program:, inbox: process.new_subject())
  let files = files.start()
  let handles = case program.owns_vm {
    True -> handles.take_inherited(handles.start(), files)
    False -> handles.start()
  }
  let io = real_io(running, files, handles)
  use rt <- result.map(spark.start_prepared(prepared, io))
  finish(spark.run_main(rt), running)
}

/// all of spark, set up and waiting for a program. Only the first program of
/// each build has to do that, and this reads what it left. Either takes far more
/// memory than what comes of it, so it's left to a process that ends
pub fn prepared(platform: Platform) -> Prepared(Nil) {
  use <- in_a_process_of_its_own
  let about = machine.this_machine(platform)
  kept_for(
    about,
    fn() { prepare(about) },
    fn(prepared, build) {
      let assert Ok(data) = spark.save(prepared, build:)
      data
    },
    fn(data, build) {
      let assert Ok(prepared) = spark.load(data, machine.builtins(), build:)
      prepared
    },
  )
  |> spark.share("spark")
}

/// from an engine that has read nothing of the machine. Spark asks for all it
/// needs
pub fn prepare(about: Facts) -> Prepared(Nil) {
  let engine = engine.new_with_hooks(host_hooks.none())
  let assert Ok(prepared) = spark.prepare(engine, machine.builtins(), about)
  prepared
}

@external(erlang, "spark_cli_ffi", "in_a_process_of_its_own")
fn in_a_process_of_its_own(work: fn() -> a) -> a

@external(erlang, "spark_cli_ffi", "kept_for")
fn kept_for(
  about: Facts,
  prepare: fn() -> Prepared(Nil),
  save: fn(Prepared(Nil), BitArray) -> BitArray,
  load: fn(BitArray, BitArray) -> Prepared(Nil),
) -> Prepared(Nil)

fn finish(rt: Runtime(Nil), running: Running) -> Nil {
  let #(more, rt) = spark.before_exit(run_loop(rt, running, 0))
  case more, process.receive(running.inbox, 0) {
    False, Error(Nil) -> running.program.exit(spark.exit(rt).0)
    True, Error(Nil) -> finish(rt, running)
    _, Ok(message) -> finish(handle(rt, running, 0, message), running)
  }
}

// spark never waits; this loop is where the waiting happens
fn run_loop(rt: Runtime(Nil), running: Running, pending: Int) -> Runtime(Nil) {
  let inbox = running.inbox
  let #(next, rt) = spark.turn(rt)
  case process.receive(inbox, 0), next, pending {
    Ok(message), _, _ -> handle(rt, running, pending, message)
    Error(Nil), Finished, 0 -> rt
    Error(Nil), Finished, _ | Error(Nil), Waiting, _ ->
      case worth_tidying() {
        True -> wait_or_tidy(rt, running, pending)
        False -> handle(rt, running, pending, process.receive_forever(inbox))
      }
    Error(Nil), WakeIn(ms:), _ ->
      case ms > quiet_ms && worth_tidying() {
        True -> wait_or_tidy(rt, running, pending)
        False ->
          case process.receive(inbox, ms) {
            Ok(message) -> handle(rt, running, pending, message)
            Error(Nil) -> run_loop(rt, running, pending)
          }
      }
  }
}

/// how long a program has nothing to do before we tidy up after it
const quiet_ms = 100

// a program that waits may do so for long, so it shouldn't sit on what it left
// behind until then
fn wait_or_tidy(
  rt: Runtime(Nil),
  running: Running,
  pending: Int,
) -> Runtime(Nil) {
  case process.receive(running.inbox, quiet_ms) {
    Ok(message) -> handle(rt, running, pending, message)
    Error(Nil) ->
      {
        use <- tidied
        spark.collect_garbage(rt)
      }
      |> run_loop(running, pending)
  }
}

/// whether the process has done enough since it was last tidied to pay for that
@external(erlang, "spark_cli_ffi", "worth_tidying")
fn worth_tidying() -> Bool

@external(erlang, "spark_cli_ffi", "tidied")
fn tidied(collect: fn() -> a) -> a

fn handle(
  rt: Runtime(Nil),
  running: Running,
  pending: Int,
  message: Message,
) -> Runtime(Nil) {
  case message {
    Asked -> run_loop(rt, running, pending + 1)
    Answered(slip:, result:) -> {
      let #(_outcome, rt) = spark.answer(rt, slip, result)
      run_loop(rt, running, pending - 1)
    }
    Overheard(slip:, result:) -> {
      let #(_outcome, rt) = spark.answer(rt, slip, result)
      run_loop(rt, running, pending)
    }
    Signalled(signal:) -> {
      let #(_heard, rt) = spark.signal(rt, signal)
      run_loop(rt, running, pending)
    }
  }
}

fn real_io(running: Running, files: Files, handles: Handles) -> Io {
  let perform = perform(_, running, files, handles)
  Io(now: perform, later: fn(want, slip) {
    let reply = case io.holds_program(want) {
      True -> {
        process.send(running.inbox, Asked)
        Answered(slip, _)
      }
      False -> Overheard(slip, _)
    }
    process.spawn_unlinked(fn() {
      process.send(running.inbox, reply(perform(want)))
    })
    Nil
  })
}

// this is the only place the cli touches the machine
fn perform(
  want: Want,
  running: Running,
  files: Files,
  handles: Handles,
) -> Result(Answer, Failure) {
  let program = running.program
  case want {
    Access(path:, mode:) -> files.access(path, mode)
    Realpath(path:) -> files.realpath(path)
    Stat(path:, follow:) -> files.stat(path, follow)
    Readlink(path:) -> files.readlink(path)
    Readdir(path:) -> files.readdir(path)
    ReadFile(path:) -> files.read_file(path)
    Open(path:, flags:, mode:) -> files.open(files, path, flags, mode)
    Close(fd:) -> {
      use <- unless_file(files.close(files, fd))
      handles.close(handles, fd)
    }
    Read(fd:, length:, position:) -> {
      use <- unless_file(files.read(files, fd, length, position))
      handles.read(handles, fd, length)
    }
    WriteAt(fd: 1, data:, ..) -> written(program, Stdout, data)
    WriteAt(fd: 2, data:, ..) -> written(program, Stderr, data)
    WriteAt(fd:, data:, position:) -> {
      use <- unless_file(files.write(files, fd, data, position))
      handles.write(handles, fd, data)
    }
    StatOpen(fd:) -> {
      use <- unless_file(files.stat_open(files, fd))
      handles.info(handles, fd)
    }
    Truncate(fd:, length:) -> files.truncate(files, fd, length)
    Sync(fd:) -> files.sync(files, fd)
    Mkdir(path:, mode:) -> files.mkdir(path, mode)
    Rmdir(path:) -> files.rmdir(path)
    Unlink(path:) -> files.unlink(path)
    Rename(from:, to:) -> files.rename(from, to)
    Link(existing:, path:) -> files.link(existing, path)
    MakeSymlink(target:, path:) -> files.symlink(target, path)
    SetMode(of:, mode:) -> files.set_mode(files, of, mode)
    SetOwner(of:, uid:, gid:) -> files.set_owner(files, of, uid, gid)
    SetTimes(of:, atime:, mtime:) -> files.set_times(files, of, atime, mtime)
    StatFs(path:) -> files.stat_fs(path)
    Fetch(method:, url:, headers:, body:) -> fetch(method, url, headers, body)
    ReadBody(body:) -> read_body(body)
    DropBody(body:) -> drop_body(body)
    Random(bytes:) -> Ok(Bytes(strong_random(bytes)))
    Write(stream:, data:) -> program.write(stream, data)
    Kill(pid:, signal:) -> {
      let taken = case pid == machine.pid() {
        True -> handles.take_signal(handles, signal)
        False -> handles.hold_signal(handles, pid, signal)
      }
      case taken {
        True -> Ok(io.Done)
        False -> program.kill(pid, signal)
      }
    }
    WatchSignal(signal:) -> {
      use <- handles.watch_signal(handles, signal, program.owns_vm)
      process.send(running.inbox, Signalled(signal))
    }
    UnwatchSignal(signal:) -> handles.unwatch_signal(handles, signal)
    Watch(path:) -> watch.start(handles, path)
    NextChanges(fd:) -> watch.next(handles, fd)
    CpuTime -> cpu_time()
    Memory -> memory()
    Clock -> clock()
    TimeOfDay -> Ok(Number(now_ms()))
    LocalTimeZone -> Ok(Zone(zoneinfo.system_time_zone()))
    TimeZoneRules(name:) -> Ok(ZoneRules(zoneinfo.load(name)))
    TimeZoneNames -> Ok(Names(zoneinfo.available_ids()))
    AnyFraction -> Ok(Fraction(float.random()))
    AboutProcess ->
      machine.this_process(
        options: program.options,
        argv: [machine.exec_path(), ..program.arguments],
        env: program.env(),
        cwd: program.cwd(),
      )
      |> Facts
      |> Ok
    AboutMachine -> Ok(Facts(machine.this_machine(program.platform)))
    AboutOs -> Ok(Facts(machine.this_os()))
    AboutNetwork -> Ok(Facts(machine.this_network()))
    AboutLoad -> Ok(Facts(load.now()))
    Priority(pid:) -> load.priority(pid)
    SetPriority(pid:, priority:) -> load.set_priority(pid, priority)
    NameServers -> Ok(Names(machine.name_servers()))
    NamesOf(address:) -> Ok(Names(machine.names_of(address)))
    TrustedRoots -> Ok(Facts(machine.certificates()))
    KindOf(fd:) -> Ok(Text(kind_of(program, files, handles, fd)))
    WindowSize(fd:) -> terminal.size(fd)
    SetRawMode(fd:, raw:) -> terminal.set_raw(fd, raw)
    ParentChannel -> Ok(Text(machine.parent_channel(program.env())))
    Spawn(command:) -> handles.spawn(handles, command, vm(program, files))
    WaitFor(pid:) -> handles.wait_for(handles, pid)
    Run(command:, input:, timeout:, limit:, kill_signal:) ->
      vm(program, files)
      |> handles.run(handles, command, input, timeout, limit, kill_signal, _)
    Bind(at:, how:) -> handles.bind(handles, at, how)
    Listen(fd:, backlog:) -> handles.listen(handles, fd, backlog)
    Accept(fd:) -> handles.accept(handles, fd)
    Connect(from:, to:, timeout:) -> handles.connect(handles, from, to, timeout)
    NameOf(fd:, peer:) -> handles.name_of(handles, fd, peer)
    Receive(fd: 0) -> files.read(files, 0, 65_536, None)
    Receive(fd:) -> handles.receive_some(handles, fd)
    Offer(fd:, data:) -> handles.offer(handles, fd, data)
    Send(fd:, data:) -> handles.send(handles, fd, data)
    Pass(fd:, data:, socket:, timeout:) ->
      handles.pass(handles, fd, data, socket, timeout)
    ReceivePassed(fd:) -> handles.receive_passed(handles, fd)
    Configure(fd:, setting:) -> handles.configure(handles, fd, setting)
    BufferSize(fd:, receiving:) -> handles.buffer_size(handles, fd, receiving)
    Reset(fd:) -> handles.reset(handles, fd)
    Shutdown(fd:) -> handles.shutdown(handles, fd)
    Hangup(fd:) -> handles.close(handles, fd)
    BindDatagram(at:, how:) -> handles.bind_datagram(handles, at, how)
    SendTo(fd:, data:, to:) -> handles.send_to(handles, fd, data, to)
    OfferTo(fd:, data:, to:) -> handles.offer_to(handles, fd, data, to)
    ReceiveFrom(fd:) -> handles.receive_from(handles, fd)
    Lookup(host:, family:) -> handles.lookup(host, family)
    StartZlib(stream:) -> handles.start_zlib(handles, stream)
    FeedZlib(fd:, data:, is_last:) ->
      handles.feed_zlib(handles, fd, data, is_last)
    Exit(code:) -> {
      case program.owns_vm {
        True -> {
          terminal.restore()
          handles.clean(handles)
        }
        False -> Nil
      }
      program.exit(code)
      Ok(io.Done)
    }
  }
}

fn written(
  program: Program,
  stream: Stream,
  data: BitArray,
) -> Result(Answer, Failure) {
  use _done <- result.map(program.write(stream, data))
  Number(bit_array.byte_size(data))
}

/// node's file system functions also take the numbers of sockets and pipes
fn unless_file(
  answered: Result(Answer, Failure),
  otherwise: fn() -> Result(Answer, Failure),
) -> Result(Answer, Failure) {
  case answered {
    Error(io.Failure("EBADF")) -> otherwise()
    _ -> answered
  }
}

fn kind_of(
  program: Program,
  files: Files,
  handles: Handles,
  fd: Int,
) -> String {
  case fd, program.owns_vm {
    0, True | 1, True | 2, True -> terminal.kind(fd)
    0, False -> "FILE"
    1, False | 2, False -> "PIPE"
    _, _ ->
      files.path(files, fd)
      |> option.map(fn(_path) { "FILE" })
      |> option.lazy_unwrap(fn() { handles.kind(handles, fd) })
  }
}

fn vm(program: Program, files: Files) -> Vm {
  Vm(owns_stdio: program.owns_vm, write: program.write, file_path: files.path(
    files,
    _,
  ))
}

@external(erlang, "spark_cli_ffi", "cpu_time")
fn cpu_time() -> Result(Answer, Failure)

@external(erlang, "spark_cli_ffi", "memory")
fn memory() -> Result(Answer, Failure)

@external(erlang, "spark_cli_ffi", "now_ms")
fn now_ms() -> Int

@external(erlang, "spark_cli_ffi", "clock")
fn clock() -> Result(Answer, Failure)

@external(erlang, "spark_cli_http_ffi", "fetch")
fn fetch(
  method: String,
  url: String,
  headers: List(#(String, String)),
  body: BitArray,
) -> Result(Answer, Failure)

@external(erlang, "crypto", "strong_rand_bytes")
fn strong_random(bytes: Int) -> BitArray

@external(erlang, "spark_cli_http_ffi", "read_body")
fn read_body(body: Int) -> Result(Answer, Failure)

@external(erlang, "spark_cli_http_ffi", "drop_body")
fn drop_body(body: Int) -> Result(Answer, Failure)
