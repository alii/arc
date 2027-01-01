//// the machine's files, as answers to spark's wants

import gleam/option.{type Option}
import spark/io.{type Answer, type Failure, type Target}

/// the files one program has open. They close when the process that called
/// `start` ends
pub type Files

type Answered =
  Result(Answer, Failure)

@external(erlang, "spark_cli_files_ffi", "start")
pub fn start() -> Files

/// the same files, for a thread of the program that closes what it opened when
/// it ends. The process that calls this is that thread
@external(erlang, "spark_cli_files_ffi", "for_thread")
pub fn for_thread(files: Files) -> Files

/// no thread closes this file anymore, and False if it isn't open
@external(erlang, "spark_cli_files_ffi", "give")
pub fn give(files: Files, fd: Int) -> Bool

/// it's this thread's now
@external(erlang, "spark_cli_files_ffi", "take")
pub fn take(files: Files, fd: Int) -> Bool

@external(erlang, "spark_cli_files_ffi", "open")
pub fn open(files: Files, path: String, flags: Int, mode: Int) -> Answered

/// where the file is that a descriptor is open on
@external(erlang, "spark_cli_files_ffi", "path")
pub fn path(files: Files, fd: Int) -> Option(String)

@external(erlang, "spark_cli_files_ffi", "close")
pub fn close(files: Files, fd: Int) -> Answered

@external(erlang, "spark_cli_files_ffi", "read")
pub fn read(
  files: Files,
  fd: Int,
  length: Int,
  position: Option(Int),
) -> Answered

@external(erlang, "spark_cli_files_ffi", "write")
pub fn write(
  files: Files,
  fd: Int,
  data: BitArray,
  position: Option(Int),
) -> Answered

@external(erlang, "spark_cli_files_ffi", "stat_open")
pub fn stat_open(files: Files, fd: Int) -> Answered

@external(erlang, "spark_cli_files_ffi", "truncate")
pub fn truncate(files: Files, fd: Int, length: Int) -> Answered

@external(erlang, "spark_cli_files_ffi", "sync")
pub fn sync(files: Files, fd: Int) -> Answered

@external(erlang, "spark_cli_files_ffi", "access")
pub fn access(path: String, mode: Int) -> Answered

@external(erlang, "spark_cli_files_ffi", "stat")
pub fn stat(path: String, follow: Bool) -> Answered

@external(erlang, "spark_cli_files_ffi", "readlink")
pub fn readlink(path: String) -> Answered

@external(erlang, "spark_cli_files_ffi", "readdir")
pub fn readdir(path: String) -> Answered

@external(erlang, "spark_cli_files_ffi", "read_file")
pub fn read_file(path: String) -> Answered

@external(erlang, "spark_cli_files_ffi", "realpath")
pub fn realpath(path: String) -> Answered

@external(erlang, "spark_cli_files_ffi", "mkdir")
pub fn mkdir(path: String, mode: Int) -> Answered

@external(erlang, "spark_cli_files_ffi", "rmdir")
pub fn rmdir(path: String) -> Answered

@external(erlang, "spark_cli_files_ffi", "unlink")
pub fn unlink(path: String) -> Answered

@external(erlang, "spark_cli_files_ffi", "rename")
pub fn rename(from: String, to: String) -> Answered

@external(erlang, "spark_cli_files_ffi", "link")
pub fn link(existing: String, path: String) -> Answered

@external(erlang, "spark_cli_files_ffi", "symlink")
pub fn symlink(target: String, path: String) -> Answered

@external(erlang, "spark_cli_files_ffi", "set_mode")
pub fn set_mode(files: Files, of: Target, mode: Int) -> Answered

@external(erlang, "spark_cli_files_ffi", "set_owner")
pub fn set_owner(files: Files, of: Target, uid: Int, gid: Int) -> Answered

@external(erlang, "spark_cli_files_ffi", "set_times")
pub fn set_times(files: Files, of: Target, atime: Int, mtime: Int) -> Answered

@external(erlang, "spark_cli_files_ffi", "stat_fs")
pub fn stat_fs(path: String) -> Answered
