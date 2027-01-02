import argv
import gleam/bit_array
import gleam/result
import spark
import spark/io.{type Answer, type Failure, type Stream, Stderr}
import spark_cli/handles
import spark_cli/machine
import spark_cli/options
import spark_cli/program.{Program}
import spark_cli/terminal

type CliError {
  Usage
  UnsupportedPlatform(name: String)
  ProgramFailed(error: spark.StartError)
}

fn error_message(err: CliError) -> String {
  case err {
    Usage -> "Usage: spark [options] <file> [arguments]"
    UnsupportedPlatform(name:) ->
      "spark runs on linux and macos only, not " <> name
    ProgramFailed(error:) -> spark.start_error_message(error)
  }
}

@external(erlang, "spark_cli_ffi", "start_output")
fn start_output() -> Nil

@external(erlang, "spark_cli_ffi", "write")
fn write(stream: Stream, data: BitArray) -> Result(Answer, Failure)

@external(erlang, "spark_cli_ffi", "kill")
fn kill(pid: Int, signal: Int) -> Result(Answer, Failure)

@external(erlang, "spark_cli_ffi", "stop")
fn stop(code: Int) -> Nil

@external(erlang, "spark_cli_modules_ffi", "preload_first")
fn preload_first() -> Nil

@external(erlang, "spark_cli_modules_ffi", "preload")
fn preload() -> Nil

@external(erlang, "spark_cli_ffi", "roomy_binaries")
fn roomy_binaries() -> Nil

fn run(arguments: List(String)) -> Result(Nil, CliError) {
  use platform <- result.try(
    machine.platform() |> result.map_error(UnsupportedPlatform),
  )
  let #(options, arguments) = options.split(arguments)
  case options, arguments, terminal.kind(0) {
    [], [], "TTY" -> Error(Usage)
    _, _, _ -> {
      // what reading it leaves behind goes before the modules come
      let prepared = program.prepared(platform)
      preload()
      Program(
        platform:,
        options:,
        arguments:,
        env: machine.env,
        cwd: machine.cwd,
        write:,
        owns_vm: True,
        kill:,
        exit: stop,
      )
      |> program.run(prepared, _)
      |> result.map_error(ProgramFailed)
    }
  }
}

pub fn main() -> Nil {
  handles.plain_signals()
  roomy_binaries()
  preload_first()
  start_output()
  case run(argv.load().arguments) {
    Ok(Nil) -> stop(0)
    Error(err) -> {
      let _written =
        write(Stderr, bit_array.from_string(error_message(err) <> "\n"))
      stop(1)
    }
  }
}
