//// the sockets and child processes a program has open

import gleam/option.{type Option}
import spark/io.{
  type Address, type Answer, type BindOption, type Command, type Failure,
  type Setting, type Stream, type ZlibStream,
}
import spark_cli/files.{type Files}

pub type Handles

@external(erlang, "spark_cli_handles_ffi", "start")
pub fn start() -> Handles

/// with what whoever started this program left open for it past the first three
/// streams. Those keep the numbers they have
@external(erlang, "spark_cli_handles_ffi", "take_inherited")
pub fn take_inherited(handles: Handles, files: Files) -> Handles

/// what is there now, and no more than `length`
@external(erlang, "spark_cli_handles_ffi", "read")
pub fn read(handles: Handles, fd: Int, length: Int) -> Result(Answer, Failure)

@external(erlang, "spark_cli_handles_ffi", "write")
pub fn write(
  handles: Handles,
  fd: Int,
  data: BitArray,
) -> Result(Answer, Failure)

/// what fstat says of it
@external(erlang, "spark_cli_handles_ffi", "info")
pub fn info(handles: Handles, fd: Int) -> Result(Answer, Failure)

/// calls `tell` each time this signal comes. `real` is whether the signals that
/// others send the erlang vm are the program's
@external(erlang, "spark_cli_handles_ffi", "watch_signal")
pub fn watch_signal(
  handles: Handles,
  signal: Int,
  real: Bool,
  tell: fn() -> Nil,
) -> Result(Answer, Failure)

@external(erlang, "spark_cli_handles_ffi", "unwatch_signal")
pub fn unwatch_signal(handles: Handles, signal: Int) -> Result(Answer, Failure)

/// hands the program a signal, and says whether it was watching for it
@external(erlang, "spark_cli_handles_ffi", "take_signal")
pub fn take_signal(handles: Handles, signal: Int) -> Bool

/// keeps a signal for a child that isn't ready for it yet, and says whether it
/// did
@external(erlang, "spark_cli_handles_ffi", "hold_signal")
pub fn hold_signal(handles: Handles, pid: Int, signal: Int) -> Bool

/// lets signals end the program, which erlang would do in its own way. A
/// program that is another one's child is ready for them after this
@external(erlang, "spark_cli_handles_ffi", "plain_signals")
pub fn plain_signals() -> Nil

/// takes away what children leave behind, once the program is over and has the
/// erlang vm to itself
@external(erlang, "spark_cli_handles_ffi", "clean")
pub fn clean(handles: Handles) -> Nil

/// what a descriptor is open on, by the names spark's KindOf answers with
@external(erlang, "spark_cli_handles_ffi", "kind")
pub fn kind(handles: Handles, fd: Int) -> String

@external(erlang, "spark_cli_handles_ffi", "close")
pub fn close(handles: Handles, fd: Int) -> Result(Answer, Failure)

@external(erlang, "spark_cli_handles_ffi", "bind")
pub fn bind(
  handles: Handles,
  at: Address,
  how: List(BindOption),
) -> Result(Answer, Failure)

@external(erlang, "spark_cli_handles_ffi", "listen")
pub fn listen(
  handles: Handles,
  fd: Int,
  backlog: Int,
) -> Result(Answer, Failure)

@external(erlang, "spark_cli_handles_ffi", "accept")
pub fn accept(handles: Handles, fd: Int) -> Result(Answer, Failure)

@external(erlang, "spark_cli_handles_ffi", "connect")
pub fn connect(
  handles: Handles,
  from: Option(Int),
  to: Address,
  timeout: Int,
) -> Result(Answer, Failure)

@external(erlang, "spark_cli_handles_ffi", "name_of")
pub fn name_of(handles: Handles, fd: Int, peer: Bool) -> Result(Answer, Failure)

@external(erlang, "spark_cli_handles_ffi", "receive_some")
pub fn receive_some(handles: Handles, fd: Int) -> Result(Answer, Failure)

@external(erlang, "spark_cli_handles_ffi", "offer")
pub fn offer(
  handles: Handles,
  fd: Int,
  data: BitArray,
) -> Result(Answer, Failure)

@external(erlang, "spark_cli_handles_ffi", "send")
pub fn send(
  handles: Handles,
  fd: Int,
  data: BitArray,
) -> Result(Answer, Failure)

@external(erlang, "spark_cli_handles_ffi", "pass")
pub fn pass(
  handles: Handles,
  fd: Int,
  data: BitArray,
  socket: Int,
  timeout: Int,
) -> Result(Answer, Failure)

@external(erlang, "spark_cli_handles_ffi", "receive_passed")
pub fn receive_passed(handles: Handles, fd: Int) -> Result(Answer, Failure)

@external(erlang, "spark_cli_handles_ffi", "shutdown")
pub fn shutdown(handles: Handles, fd: Int) -> Result(Answer, Failure)

@external(erlang, "spark_cli_handles_ffi", "configure")
pub fn configure(
  handles: Handles,
  fd: Int,
  setting: Setting,
) -> Result(Answer, Failure)

@external(erlang, "spark_cli_handles_ffi", "buffer_size")
pub fn buffer_size(
  handles: Handles,
  fd: Int,
  receiving: Bool,
) -> Result(Answer, Failure)

@external(erlang, "spark_cli_handles_ffi", "reset")
pub fn reset(handles: Handles, fd: Int) -> Result(Answer, Failure)

@external(erlang, "spark_cli_handles_ffi", "bind_datagram")
pub fn bind_datagram(
  handles: Handles,
  at: Address,
  how: List(BindOption),
) -> Result(Answer, Failure)

@external(erlang, "spark_cli_handles_ffi", "send_to")
pub fn send_to(
  handles: Handles,
  fd: Int,
  data: BitArray,
  to: Address,
) -> Result(Answer, Failure)

@external(erlang, "spark_cli_handles_ffi", "offer_to")
pub fn offer_to(
  handles: Handles,
  fd: Int,
  data: BitArray,
  to: Address,
) -> Result(Answer, Failure)

@external(erlang, "spark_cli_handles_ffi", "receive_from")
pub fn receive_from(handles: Handles, fd: Int) -> Result(Answer, Failure)

/// what a child can be given of the program that starts it
pub type Vm {
  Vm(
    /// whether the erlang vm's standard streams are the program's. If not, what
    /// a child writes to the program's own goes through `write`
    owns_stdio: Bool,
    write: fn(Stream, BitArray) -> Result(Answer, Failure),
    /// where the file is that a descriptor is open on
    file_path: fn(Int) -> Option(String),
  )
}

@external(erlang, "spark_cli_handles_ffi", "spawn_child")
pub fn spawn(
  handles: Handles,
  command: Command,
  vm: Vm,
) -> Result(Answer, Failure)

@external(erlang, "spark_cli_handles_ffi", "wait_for")
pub fn wait_for(handles: Handles, pid: Int) -> Result(Answer, Failure)

@external(erlang, "spark_cli_handles_ffi", "run")
pub fn run(
  handles: Handles,
  command: Command,
  input: BitArray,
  timeout: Int,
  limit: Int,
  kill_signal: Int,
  vm: Vm,
) -> Result(Answer, Failure)

@external(erlang, "spark_cli_handles_ffi", "start_zlib")
pub fn start_zlib(
  handles: Handles,
  stream: ZlibStream,
) -> Result(Answer, Failure)

@external(erlang, "spark_cli_handles_ffi", "feed_zlib")
pub fn feed_zlib(
  handles: Handles,
  fd: Int,
  data: BitArray,
  is_last: Bool,
) -> Result(Answer, Failure)

@external(erlang, "spark_cli_handles_ffi", "lookup")
pub fn lookup(host: String, family: Int) -> Result(Answer, Failure)
