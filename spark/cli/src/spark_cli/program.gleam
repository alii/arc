//// runs one program to its end

import arc/engine.{Returned, Threw}
import arc/module/specifier
import gleam/bit_array
import gleam/erlang/process.{type Subject}
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string
import spark.{type Compiled, type Runtime, EsModule, Finished, Script, WakeIn}
import spark/io.{
  type Answer, type Failure, type Io, type ReplySlip, type Stream, type Want,
  Access, Bytes, Clock, Close, CpuTime, DropBody, Exit, Fetch, Io, Kill, Link,
  MakeSymlink, Memory, Mkdir, Number, Open, Random, Read, ReadBody, ReadFile,
  Readdir, Readlink, Realpath, Rename, Rmdir, SetMode, SetOwner, SetTimes, Stat,
  StatFs, StatOpen, Stderr, Stdout, Sync, Truncate, Unlink, Write, WriteAt,
}
import spark/platform.{type Platform}
import spark_cli/files.{type Files}
import spark_cli/machine

/// a script to run and what it runs with
pub type Program {
  Program(
    platform: Platform,
    /// the options before the script, for process.execArgv
    options: List(String),
    script: String,
    args: List(String),
    env: List(#(String, String)),
    /// where relative paths start from
    cwd: String,
    write: fn(Stream, BitArray) -> Result(Answer, Failure),
    /// sends a process a signal
    kill: fn(Int, Int) -> Result(Answer, Failure),
    /// ends the program and never returns
    exit: fn(Int) -> Nil,
  )
}

pub type ProgramError {
  StartFailed(error: spark.StartError)
  ReadFailed(path: String, reason: String)
  EvalFailed(message: String)
}

pub fn error_message(error: ProgramError) -> String {
  case error {
    StartFailed(error:) -> spark.start_error_message(error)
    ReadFailed(path:, reason:) -> "Cannot read " <> path <> ": " <> reason
    EvalFailed(message:) -> message
  }
}

type Message {
  Asked
  Answered(slip: ReplySlip, result: Result(Answer, Failure))
}

type Running {
  Running(program: Program, inbox: Subject(Message))
}

pub fn run(
  compiled: Option(Compiled(Nil)),
  program: Program,
) -> Result(Nil, ProgramError) {
  let running = Running(program:, inbox: process.new_subject())
  let path = absolute(program, program.script)
  let builtins =
    machine.builtins(
      platform: program.platform,
      options: program.options,
      argv: [machine.exec_path(), path, ..program.args],
      env: program.env,
      cwd: program.cwd,
    )
  let io = real_io(running, files.start())
  use source <- result.try(read_source(io, path))
  use rt <- result.try(
    case compiled {
      Some(compiled) -> spark.start_compiled(compiled, builtins, io)
      None -> spark.start(engine.new(), builtins, io)
    }
    |> result.map_error(StartFailed),
  )
  use rt <- result.map(run_file(rt, running, path, source))
  finish(rt, running)
}

fn absolute(program: Program, path: String) -> String {
  case path {
    "/" <> _ -> path
    _ -> program.cwd <> "/" <> path
  }
}

fn read_source(io: Io, path: String) -> Result(String, ProgramError) {
  case io.now(ReadFile(path:)) {
    Ok(Bytes(bytes)) ->
      bit_array.to_string(bytes)
      |> result.replace_error(ReadFailed(path:, reason: "it isn't UTF-8 text"))
    Ok(_) -> Error(ReadFailed(path:, reason: "it isn't a file"))
    Error(failure) -> Error(ReadFailed(path:, reason: failure.code))
  }
}

fn run_file(
  rt: Runtime(Nil),
  running: Running,
  path: String,
  source: String,
) -> Result(Runtime(Nil), ProgramError) {
  let #(main, rt) = case string.ends_with(path, ".mjs") {
    True -> #(EsModule, rt)
    False -> spark.eval_main(rt, path, source)
  }
  case main {
    Script(Returned(_)) -> Ok(rt)
    Script(Threw(thrown)) -> Ok(spark.uncaught(rt, thrown))
    EsModule -> {
      let evaluated =
        spark.eval_module(rt, specifier.normalize(path), source, run_loop(
          _,
          running,
          0,
        ))
      case evaluated {
        Ok(#(engine.ModuleReturned(..), rt)) -> Ok(rt)
        Ok(#(engine.ModuleThrew(error:), rt)) -> Ok(spark.uncaught(rt, error))
        Error(err) -> Error(EvalFailed(engine.eval_error_message(err)))
      }
    }
  }
}

fn finish(rt: Runtime(Nil), running: Running) -> Nil {
  let rt = spark.before_exit(run_loop(rt, running, 0))
  case spark.turn(rt), process.receive(running.inbox, 0) {
    #(Finished, rt), Error(Nil) -> running.program.exit(spark.exit(rt).0)
    #(_, rt), Ok(message) -> finish(handle(rt, running, 0, message), running)
    #(_, rt), Error(Nil) -> finish(rt, running)
  }
}

// spark never waits; this loop is where the waiting happens
fn run_loop(rt: Runtime(Nil), running: Running, pending: Int) -> Runtime(Nil) {
  let inbox = running.inbox
  let #(next, rt) = spark.turn(rt)
  case process.receive(inbox, 0), next, pending {
    Ok(message), _, _ -> handle(rt, running, pending, message)
    Error(Nil), Finished, 0 -> rt
    Error(Nil), Finished, _ ->
      handle(rt, running, pending, process.receive_forever(inbox))
    Error(Nil), WakeIn(ms:), _ ->
      case process.receive(inbox, ms) {
        Ok(message) -> handle(rt, running, pending, message)
        Error(Nil) -> run_loop(rt, running, pending)
      }
  }
}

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
  }
}

fn real_io(running: Running, files: Files) -> Io {
  let perform = perform(_, running.program, files)
  Io(now: perform, later: fn(want, slip) {
    process.send(running.inbox, Asked)
    process.spawn_unlinked(fn() {
      process.send(running.inbox, Answered(slip, perform(want)))
    })
    Nil
  })
}

// this is the only place the cli touches the machine
fn perform(
  want: Want,
  program: Program,
  files: Files,
) -> Result(Answer, Failure) {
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
    Fetch(method:, url:, headers:, body:) -> fetch(method, url, headers, body)
    ReadBody(body:) -> read_body(body)
    DropBody(body:) -> drop_body(body)
    Random(bytes:) -> Ok(Bytes(strong_random(bytes)))
    Write(stream:, data:) -> program.write(stream, data)
    Kill(pid:, signal:) -> program.kill(pid, signal)
    CpuTime -> cpu_time()
    Memory -> memory()
    Clock -> clock()
    Exit(code:) -> {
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

@external(erlang, "spark_cli_ffi", "cpu_time")
fn cpu_time() -> Result(Answer, Failure)

@external(erlang, "spark_cli_ffi", "memory")
fn memory() -> Result(Answer, Failure)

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
