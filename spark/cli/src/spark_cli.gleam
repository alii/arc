import argv
import gleam/bit_array
import gleam/list
import gleam/option.{Some}
import gleam/result
import spark/io.{type Answer, type Failure, type Stream, Stderr}
import spark_cli/machine
import spark_cli/program.{Program}

type CliError {
  Usage
  UnsupportedPlatform(name: String)
  ProgramFailed(error: program.ProgramError)
}

fn error_message(err: CliError) -> String {
  case err {
    Usage -> "Usage: spark [options] <file> [arguments]"
    UnsupportedPlatform(name:) ->
      "spark runs on linux and macos only, not " <> name
    ProgramFailed(error:) -> program.error_message(error)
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

@external(erlang, "spark_cli_ffi", "preload")
fn preload() -> Nil

@external(erlang, "spark_cli_ffi", "roomy_binaries")
fn roomy_binaries() -> Nil

// node options come before the script and look like options
fn is_option(argument: String) -> Bool {
  case argument {
    "-" <> _ -> True
    _ -> False
  }
}

fn run(arguments: List(String)) -> Result(Nil, CliError) {
  use platform <- result.try(
    machine.platform() |> result.map_error(UnsupportedPlatform),
  )
  let #(options, rest) = list.split_while(arguments, is_option)
  case rest {
    [] -> Error(Usage)
    [script, ..args] ->
      Program(
        platform:,
        options:,
        script:,
        args:,
        env: machine.env,
        cwd: machine.cwd,
        write:,
        kill:,
        exit: stop,
      )
      |> program.run(Some(program.compiled()), _)
      |> result.map_error(ProgramFailed)
  }
}

pub fn main() -> Nil {
  roomy_binaries()
  preload()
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
