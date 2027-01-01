//// runs one program to its end

import arc/engine.{type Engine}
import arc/host_hooks
import arc/rt/types.{type WaiterRef}
import arc/zoneinfo
import gleam/bit_array
import gleam/dynamic.{type Dynamic}
import gleam/erlang/process.{type Pid, type Selector, type Subject}
import gleam/float
import gleam/option.{type Option, None, Some}
import gleam/result
import spark.{
  type Compiled, type Runtime, type StartError, Finished, Waiting, WakeIn,
}
import spark/facts.{type Thread}
import spark/io.{
  type Answer, type Failure, type Io, type ReplySlip, type Stream, type Want,
  AboutLoad, AboutNetwork, AboutOs, AboutProcess, Accept, Access, AnyFraction,
  AwaitParcel, Bind, BindDatagram, BufferSize, Bytes, Clock, Close, ClosePort,
  Configure, Connect, CpuTime, DropBody, Exit, Facts, Failure, FeedZlib, Fetch,
  Fraction, HandOver, Hangup, Io, JoinPorts, Kill, KindOf, Link, Listen,
  LocalTimeZone, Lookup, MakePorts, MakeSymlink, Memory, Mkdir, NameOf,
  NameServers, Names, NextSignal, Number, Offer, OfferTo, Open, ParentChannel,
  Pass, Post, Priority, Random, Read, ReadBody, ReadFile, Readdir, Readlink,
  Realpath, Receive, ReceiveFrom, ReceivePassed, Rename, Reset, Rmdir, Run, Send,
  SendTo, SetMode, SetOwner, SetPriority, SetRawMode, SetTimes, Shutdown, Spawn,
  StartThread, StartZlib, Stat, StatFs, StatOpen, Stderr, Stdout, StopThread,
  Sync, TakeOver, TakeParcel, Text, TimeOfDay, TimeZoneNames, TimeZoneRules,
  Truncate, TrustedRoots, Unlink, UseOfThread, WaitFor, WaitForThread,
  WatchSignal, WindowSize, Write, WriteAt, Zone, ZoneRules,
}
import spark/platform.{type Platform}
import spark_cli/files.{type Files}
import spark_cli/handles.{type Handles, type Vm, Vm}
import spark_cli/load
import spark_cli/machine
import spark_cli/requests.{type Requests}
import spark_cli/terminal
import spark_cli/threads.{type Threads}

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
  // an Atomics.waitAsync got what it waits for
  Notified(waiter: WaiterRef)
  Asked
  // these don't keep the program going
  Overheard(slip: ReplySlip, result: Result(Answer, Failure))
  Answered(slip: ReplySlip, result: Result(Answer, Failure))
}

type Running {
  Running(
    program: Program,
    inbox: Subject(Message),
    messages: Selector(Message),
    files: Files,
    handles: Handles,
    requests: Requests,
    threads: Threads,
    /// None for the thread that the program started with
    thread: Option(Thread),
    compiled: fn() -> Option(Compiled(Nil)),
  )
}

/// `compiled` gives spark's own js, if there is any that was compiled before.
/// Each of the program's threads asks for it
pub fn run(
  compiled: fn() -> Option(Compiled(Nil)),
  program: Program,
) -> Result(Nil, StartError) {
  run_thread(compiled, program, files.start(), threads.start(), None)
}

// threads share what's in the program's hands but not each other's sockets and
// children, which end with them
fn run_thread(
  compiled: fn() -> Option(Compiled(Nil)),
  program: Program,
  files: Files,
  threads: Threads,
  thread: Option(Thread),
) -> Result(Nil, StartError) {
  let inbox = process.new_subject()
  let running =
    Running(
      program:,
      inbox:,
      messages: process.new_selector()
        |> process.select(inbox)
        |> process.select_record(ArcSabWake, 2, waiter_of),
      files:,
      handles: handles.start(),
      requests: requests.start(),
      threads:,
      thread:,
      compiled:,
    )
  let builtins = machine.builtins()
  let io = real_io(running)
  use rt <- result.map(case compiled() {
    Some(compiled) -> spark.start_compiled(compiled, builtins, io)
    None -> spark.start(blank_engine(), builtins, io)
  })
  finish(spark.run_main(rt), running)
}

type WakeTag {
  ArcSabWake
}

fn waiter_of(message: Dynamic) -> Message {
  Notified(waiter: element(2, message))
}

@external(erlang, "erlang", "element")
fn element(index: Int, of: Dynamic) -> WaiterRef

fn start_thread(
  running: Running,
  name: String,
  env: List(#(String, String)),
  options: List(String),
  limit: Int,
  leaves_files: Bool,
) -> Result(Answer, Failure) {
  let Running(program:, files:, threads:, compiled:, ..) = running
  let like_ours = limits()
  use thread <- threads.run(threads, thread_id(running), name)
  limit_like(like_ours, limit)
  let files = case leaves_files {
    True -> files
    False -> files.for_thread(files)
  }
  let exit = fn(code) {
    let _told = threads.ending(threads, thread.id, code)
    end_process()
  }
  let program =
    Program(..program, options:, arguments: [], env: fn() { env }, exit:)
  case run_thread(compiled, program, files, threads, Some(thread)) {
    Ok(Nil) -> Nil
    Error(error) -> {
      let message = spark.start_error_message(error) <> "\n"
      let _written = program.write(Stderr, bit_array.from_string(message))
      exit(1)
    }
  }
}

fn thread_id(running: Running) -> Int {
  option.map(running.thread, fn(thread) { thread.id }) |> option.unwrap(0)
}

/// what erlang holds a process to, such as how large its heap may get
type Limits

@external(erlang, "spark_cli_ffi", "limits")
fn limits() -> Limits

@external(erlang, "spark_cli_ffi", "limit_like")
fn limit_like(limits: Limits, megabytes: Int) -> Nil

@external(erlang, "spark_cli_ffi", "end_process")
fn end_process() -> Nil

/// an engine that has read nothing of the machine. Spark asks for all it needs
pub fn blank_engine() -> Engine(host) {
  engine.new_with_hooks(host_hooks.none())
}

/// spark's own js, which only the first program of each build has to compile.
/// Getting it ready takes far more memory than it does, so that is left to a
/// process that ends
pub fn compiled() -> Compiled(Nil) {
  use <- in_a_process_of_its_own
  compiled_js(
    fn() {
      let assert Ok(compiled) = spark.compile(blank_engine())
      compiled
    },
    fn(compiled) {
      let assert Ok(data) = spark.save(compiled)
      data
    },
    fn(data) {
      let assert Ok(compiled) = spark.load(data)
      compiled
    },
  )
  |> spark.share("spark")
}

@external(erlang, "spark_cli_ffi", "in_a_process_of_its_own")
fn in_a_process_of_its_own(work: fn() -> a) -> a

@external(erlang, "spark_cli_ffi", "compiled_js")
fn compiled_js(
  compile: fn() -> Compiled(Nil),
  save: fn(Compiled(Nil)) -> BitArray,
  load: fn(BitArray) -> Compiled(Nil),
) -> Compiled(Nil)

fn finish(rt: Runtime(Nil), running: Running) -> Nil {
  let #(more, rt) = spark.before_exit(run_loop(rt, running, 0))
  case more, process.selector_receive(running.messages, 0) {
    False, Error(Nil) -> running.program.exit(spark.exit(rt).0)
    True, Error(Nil) -> finish(rt, running)
    _, Ok(message) -> finish(handle(rt, running, 0, message), running)
  }
}

// spark never waits; this loop is where the waiting happens
fn run_loop(rt: Runtime(Nil), running: Running, pending: Int) -> Runtime(Nil) {
  let messages = running.messages
  let #(next, rt) = spark.turn(rt)
  case process.selector_receive(messages, 0), next, pending {
    Ok(message), _, _ -> handle(rt, running, pending, message)
    Error(Nil), Finished, 0 -> rt
    Error(Nil), Finished, _ | Error(Nil), Waiting, _ ->
      case worth_tidying() {
        True -> wait_or_tidy(rt, running, pending)
        False ->
          handle(
            rt,
            running,
            pending,
            process.selector_receive_forever(messages),
          )
      }
    Error(Nil), WakeIn(ms:), _ ->
      case ms > quiet_ms && worth_tidying() {
        True -> wait_or_tidy(rt, running, pending)
        False ->
          case process.selector_receive(messages, ms) {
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
  case process.selector_receive(running.messages, quiet_ms) {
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
    Notified(waiter:) -> run_loop(spark.notified(rt, waiter), running, pending)
    Asked -> run_loop(rt, running, pending + 1)
    Answered(slip:, result:) -> {
      let #(_outcome, rt) = spark.answer(rt, slip, result)
      run_loop(rt, running, pending - 1)
    }
    Overheard(slip:, result:) -> {
      let #(_outcome, rt) = spark.answer(rt, slip, result)
      run_loop(rt, running, pending)
    }
  }
}

fn real_io(running: Running) -> Io {
  let perform = perform(_, running)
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
fn perform(want: Want, running: Running) -> Result(Answer, Failure) {
  let Running(program:, files:, handles:, requests:, threads:, ..) = running
  case want {
    Access(path:, mode:) -> files.access(path, mode)
    Realpath(path:) -> files.realpath(path)
    Stat(path:, follow:) -> files.stat(path, follow)
    Readlink(path:) -> files.readlink(path)
    Readdir(path:) -> files.readdir(path)
    ReadFile(path:) -> files.read_file(path)
    Open(path:, flags:, mode:) -> files.open(files, path, flags, mode)
    Close(fd:) -> files.close(files, fd)
    Read(fd:, length:, position:) -> files.read(files, fd, length, position)
    WriteAt(fd: 1, data:, ..) -> written(program, Stdout, data)
    WriteAt(fd: 2, data:, ..) -> written(program, Stderr, data)
    WriteAt(fd:, data:, position:) -> files.write(files, fd, data, position)
    StatOpen(fd:) -> files.stat_open(files, fd)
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
    Fetch(id:, method:, url:, headers:, body:) ->
      requests.fetch(requests, id, method, url, headers, body)
    ReadBody(id:) -> requests.read_body(requests, id)
    DropBody(id:) -> requests.drop_body(requests, id)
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
    WatchSignal(signal:) ->
      handles.watch_signal(handles, signal, program.owns_vm)
    NextSignal(fd:) -> handles.next_signal(handles, fd)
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
        platform: program.platform,
        options: program.options,
        argv: [machine.exec_path(), ..program.arguments],
        env: program.env(),
        cwd: program.cwd(),
        thread: running.thread,
      )
      |> Facts
      |> Ok
    AboutOs -> Ok(Facts(machine.this_os(program.platform)))
    AboutNetwork -> Ok(Facts(machine.this_network()))
    AboutLoad -> Ok(Facts(load.now()))
    Priority(pid:) -> load.priority(pid)
    SetPriority(pid:, priority:) -> load.set_priority(pid, priority)
    NameServers -> Ok(Names(machine.name_servers()))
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
    FeedZlib(fd:, data:, flush:) -> handles.feed_zlib(handles, fd, data, flush)
    StartThread(name:, env:, options:, limit:, leaves_files:) ->
      start_thread(running, name, env, options, limit, leaves_files)
    WaitForThread(id:) -> threads.wait_for(threads, id)
    StopThread(id:) -> threads.stop(threads, id)
    UseOfThread(id:) ->
      threads.process_of(threads, id)
      |> option.map(thread_use)
      |> option.unwrap(Error(Failure("ESRCH")))
    // a socket's numbers here don't say anything to another thread
    HandOver(fd:) ->
      case files.give(files, fd) {
        True -> Ok(Number(fd))
        False -> threads.hand_over(threads, handles, fd)
      }
    TakeOver(handed:) ->
      case files.take(files, handed) {
        True -> Ok(Number(handed))
        False -> threads.take_over(threads, handles, handed)
      }
    MakePorts -> threads.make_ports(threads, thread_id(running))
    JoinPorts(name:) -> threads.join_ports(threads, thread_id(running), name)
    Post(port:, parcel:) -> threads.post(threads, port, parcel)
    AwaitParcel(port:) -> threads.await_parcel(threads, port)
    TakeParcel(port:) -> threads.take_parcel(threads, port, thread_id(running))
    ClosePort(port:) -> threads.close_port(threads, port)
    Exit(code:) -> {
      case running.thread, program.owns_vm {
        None, True -> {
          terminal.restore()
          handles.clean(handles)
        }
        _, _ -> Nil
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

@external(erlang, "spark_cli_ffi", "thread_use")
fn thread_use(thread: Pid) -> Result(Answer, Failure)

@external(erlang, "spark_cli_ffi", "memory")
fn memory() -> Result(Answer, Failure)

@external(erlang, "spark_cli_ffi", "now_ms")
fn now_ms() -> Int

@external(erlang, "spark_cli_ffi", "clock")
fn clock() -> Result(Answer, Failure)

@external(erlang, "crypto", "strong_rand_bytes")
fn strong_random(bytes: Int) -> BitArray
