//// runs node's own tests against spark and counts what passes
////
////     gleam run -m node_tests -- [--update] [name...]
////
//// Each name picks the tests whose file name contains it. NODE_TESTS is the
//// path of node's `test` folder, and FAIL_LOG a file for what the failed tests
//// printed. `--update` writes the list of passing tests, which a run without it
//// compares against

import argv
import gleam/bit_array
import gleam/bool
import gleam/dict
import gleam/erlang/process.{type Subject}
import gleam/int
import gleam/io as console
import gleam/list
import gleam/option.{Some}
import gleam/result
import gleam/set
import gleam/string
import simplifile
import spark
import spark/io.{type Answer, type Failure, Done}
import spark_cli/machine
import spark_cli/program.{type Program, Program}

const default_tests = "../../vendor/node/test"

/// a test in the first of these goes by its file's name, and one in any other
/// by that folder's name too
const folders = ["parallel", "es-module", "sequential"]

// what runs alone, beside all of `sequential`. One changes the priority of the VM
// that the others also run in, and the other only gives a program two seconds to
// start and end
const loners = [
  "test-child-process-spawn-timeout-clear-on-error.js",
  "test-os-process-priority.js",
]

const pass_list = "../../.github/node/pass.txt"

const timeout_ms = 20_000

type Outcome {
  Passed
  /// the test itself decided that it can't run here
  Skipped
  Failed(reason: String)
}

type Ran {
  Ran(name: String, outcome: Outcome, output: String)
}

type Event {
  Wrote(data: BitArray)
  Exited(code: Int)
  Died(process.Down)
}

type Suite {
  Suite(
    folder: String,
    compiled: fn() -> spark.Compiled(Nil),
    program: fn(String) -> Program,
  )
}

@external(erlang, "node_tests_ffi", "get_env")
fn get_env(name: String, default: String) -> String

@external(erlang, "node_tests_ffi", "share")
fn share(value: a) -> fn() -> a

@external(erlang, "spark_cli_ffi", "kill")
fn kill(pid: Int, signal: Int) -> Result(Answer, Failure)

@external(erlang, "node_tests_ffi", "end_process")
fn end_process() -> Nil

@external(erlang, "node_tests_ffi", "limit_heap")
fn limit_heap(megabytes: Int) -> Nil

@external(erlang, "node_tests_ffi", "end_children")
fn end_children(mark: String) -> Nil

pub fn main() -> Nil {
  let #(flags, names) =
    list.partition(argv.load().arguments, string.starts_with(_, "--"))
  let folder = get_env("NODE_TESTS", default_tests)
  let tests =
    list.flat_map(folders, fn(name) {
      let assert Ok(files) = simplifile.read_directory(folder <> "/" <> name)
        as "node's tests aren't there. .github/scripts/fetch-node-tests.sh gets them"
      let files = list.filter(files, is_test)
      case name {
        "parallel" -> files
        _ -> list.map(files, fn(file) { name <> "/" <> file })
      }
    })
    |> list.filter(fn(file) {
      names == [] || list.any(names, string.contains(file, _))
    })
    |> list.sort(string.compare)
  let suite = suite(folder)
  let #(alone, together) =
    list.partition(tests, fn(name) {
      string.starts_with(name, "sequential/") || list.contains(loners, name)
    })
  // twice as many at once as there are cores, since some tests mostly wait
  let ran =
    run_all(suite, together, 2 * machine.parallelism())
    |> list.append(run_all(suite, alone, 1))
    |> list.sort(fn(a, b) { string.compare(a.name, b.name) })
  report(ran)
  log_failures(ran)
  let passed =
    list.filter_map(ran, fn(test_) {
      case test_.outcome {
        Passed -> Ok(test_.name)
        Skipped | Failed(..) -> Error(Nil)
      }
    })
  case list.contains(flags, "--update") {
    True -> update(tests, passed)
    False -> compare(tests, passed)
  }
}

fn is_test(file: String) -> Bool {
  string.starts_with(file, "test-")
  && {
    string.ends_with(file, ".js")
    || string.ends_with(file, ".mjs")
    || string.ends_with(file, ".cjs")
  }
}

fn suite(folder: String) -> Suite {
  let assert Ok(platform) = machine.platform()
  let assert Ok(folder) = absolute(folder)
  let assert Ok(compiled) = spark.compile(program.blank_engine())
  let root = string.drop_end(folder, string.length("/test"))
  Suite(folder:, compiled: share(compiled), program: fn(script) {
    Program(
      platform:,
      options: [],
      arguments: [script],
      env: machine.env,
      // where node runs them from
      cwd: fn() { root },
      write: fn(_stream, _data) { Ok(Done) },
      owns_vm: False,
      kill:,
      exit: fn(_code) { Nil },
    )
  })
}

fn absolute(path: String) -> Result(String, simplifile.FileError) {
  case path {
    "/" <> _ -> Ok(path)
    _ ->
      simplifile.current_directory()
      |> result.map(fn(here) { here <> "/" <> path })
  }
}

type Message {
  Ready(worker: Subject(Result(String, Nil)))
  Finished(ran: Ran)
}

// each test runs in a process of its own
fn run_all(suite: Suite, tests: List(String), at_once: Int) -> List(Ran) {
  let inbox = process.new_subject()
  list.repeat(Nil, at_once)
  |> list.index_map(fn(_nil, worker) {
    process.spawn(fn() { work(suite, worker, inbox) })
  })
  hand_out(inbox, tests, list.length(tests), [])
}

fn hand_out(
  inbox: Subject(Message),
  tests: List(String),
  unfinished: Int,
  ran: List(Ran),
) -> List(Ran) {
  use <- bool.guard(unfinished == 0, ran)
  case process.receive_forever(inbox), tests {
    Ready(worker:), [test_, ..tests] -> {
      process.send(worker, Ok(test_))
      hand_out(inbox, tests, unfinished, ran)
    }
    Ready(worker:), [] -> {
      process.send(worker, Error(Nil))
      hand_out(inbox, tests, unfinished, ran)
    }
    Finished(ran: one), _ -> {
      let ran = [one, ..ran]
      case list.length(ran) % 250 {
        0 -> console.println("  " <> int.to_string(list.length(ran)) <> " run")
        _ -> Nil
      }
      hand_out(inbox, tests, unfinished - 1, ran)
    }
  }
}

fn work(suite: Suite, worker: Int, inbox: Subject(Message)) -> Nil {
  let mine = process.new_subject()
  process.send(inbox, Ready(worker: mine))
  case process.receive_forever(mine) {
    Error(Nil) -> Nil
    Ok(name) -> {
      process.send(inbox, Finished(ran: run_test(suite, worker, name)))
      work(suite, worker, inbox)
    }
  }
}

fn run_test(suite: Suite, worker: Int, name: String) -> Ran {
  let path = case string.contains(name, "/") {
    True -> suite.folder <> "/" <> name
    False -> suite.folder <> "/parallel/" <> name
  }
  let source = simplifile.read(path) |> result.unwrap("")
  let events = process.new_subject()
  let program =
    Program(
      ..suite.program(path),
      options: words_after("// Flags:", source),
      // each worker's tests have a temporary folder to themselves
      env: fn() {
        words_after("// Env:", source)
        |> list.filter_map(string.split_once(_, "="))
        |> list.append([
          #("TEST_THREAD_ID", int.to_string(worker)),
          #("SPARK_TEST", name),
          ..machine.env()
        ])
      },
      write: fn(_stream, data) {
        process.send(events, Wrote(data:))
        Ok(Done)
      },
      // every test runs in this one process, so a signal to itself only ends
      // the test
      kill: fn(pid, signal) {
        let to_itself = pid == machine.pid() || pid == 0 || pid == -1
        // what no system has for a signal is for the real kill to refuse
        case to_itself && signal > 0 && signal <= 64 {
          False -> kill(pid, signal)
          True -> {
            process.send(events, Exited(code: 128 + signal))
            end_process()
            Ok(Done)
          }
        }
      },
      exit: fn(code) {
        process.send(events, Exited(code:))
        end_process()
      },
    )
  let pid =
    process.spawn_unlinked(fn() {
      limit_heap(2000)
      case program.run(Some(suite.compiled()), program) {
        Ok(Nil) -> Nil
        Error(error) -> {
          let message = spark.start_error_message(error)
          process.send(events, Wrote(bit_array.from_string(message)))
          process.send(events, Exited(1))
        }
      }
    })
  let monitor = process.monitor(pid)
  let selector =
    process.new_selector()
    |> process.select(events)
    |> process.select_specific_monitor(monitor, Died)
  let #(ending, output) = watch(selector, deadline(), [])
  process.kill(pid)
  end_children("SPARK_TEST=" <> name)
  process.demonitor_process(monitor)
  let output =
    list.reverse(output)
    |> bit_array.concat
    |> printable
  let outcome = case ending {
    Ok(0) ->
      case string.contains(output, "1..0 # Skipped") {
        True -> Skipped
        False -> Passed
      }
    Ok(code) -> Failed("exit code " <> int.to_string(code))
    Error(reason) -> Failed(reason)
  }
  Ran(name:, outcome:, output:)
}

@external(erlang, "erlang", "monotonic_time")
fn monotonic_time(unit: Int) -> Int

fn deadline() -> Int {
  monotonic_time(1000) + timeout_ms
}

fn watch(
  selector: process.Selector(Event),
  deadline: Int,
  output: List(BitArray),
) -> #(Result(Int, String), List(BitArray)) {
  let left = int.max(deadline - monotonic_time(1000), 0)
  case process.selector_receive(selector, left) {
    Ok(Wrote(data:)) -> watch(selector, deadline, [data, ..output])
    Ok(Exited(code:)) -> #(Ok(code), output)
    Ok(Died(down)) -> #(
      Error("crashed: " <> string.slice(string.inspect(down.reason), 0, 500)),
      output,
    )
    Error(Nil) -> #(Error("took too long"), output)
  }
}

fn printable(output: BitArray) -> String {
  bit_array.to_string(output) |> result.unwrap(string.inspect(output))
}

// node's tests say in a comment near their top what they have to run with
fn words_after(marker: String, source: String) -> List(String) {
  case string.split_once(source, marker) {
    Error(Nil) -> []
    Ok(#(_before, rest)) -> {
      let line =
        string.split_once(rest, "\n")
        |> result.map(fn(halves) { halves.0 })
        |> result.unwrap(rest)
      string.split(string.trim(line), " ")
      |> list.filter(fn(word) { word != "" })
    }
  }
}

type Count {
  Count(passed: Int, skipped: Int, failed: Int)
}

fn count(so_far: Count, test_: Ran) -> Count {
  case test_.outcome {
    Passed -> Count(..so_far, passed: so_far.passed + 1)
    Skipped -> Count(..so_far, skipped: so_far.skipped + 1)
    Failed(..) -> Count(..so_far, failed: so_far.failed + 1)
  }
}

// the word after "test-", which is mostly the module it's about, or the folder
// for a test that isn't in test/parallel
fn area(name: String) -> String {
  use <- result.lazy_unwrap(
    string.split_once(name, "/") |> result.map(fn(parts) { parts.0 }),
  )
  string.drop_start(name, 5)
  |> string.split("-")
  |> list.first
  |> result.unwrap("")
  |> string.split(".")
  |> list.first
  |> result.unwrap("")
}

fn report(ran: List(Ran)) -> Nil {
  let none = Count(passed: 0, skipped: 0, failed: 0)
  let areas =
    list.fold(ran, dict.new(), fn(areas, test_) {
      let name = area(test_.name)
      let so_far = dict.get(areas, name) |> result.unwrap(none)
      dict.insert(areas, name, count(so_far, test_))
    })
  dict.to_list(areas)
  |> list.sort(fn(a, b) { string.compare(a.0, b.0) })
  |> list.each(fn(entry) { console.println(line(entry.0, entry.1)) })
  console.println(line("all", list.fold(ran, none, count)))
}

fn line(name: String, count: Count) -> String {
  let Count(passed:, skipped:, failed:) = count
  string.pad_end(name, 24, " ")
  <> string.pad_start(int.to_string(passed), 5, " ")
  <> " of "
  <> string.pad_end(int.to_string(passed + skipped + failed), 5, " ")
  <> case skipped {
    0 -> ""
    _ -> int.to_string(skipped) <> " skipped"
  }
}

fn log_failures(ran: List(Ran)) -> Nil {
  let text =
    list.filter_map(ran, fn(test_) {
      case test_.outcome {
        Passed -> Error(Nil)
        Skipped -> Ok("--- " <> test_.name <> ": skipped\n" <> test_.output)
        Failed(reason:) ->
          Ok("--- " <> test_.name <> ": " <> reason <> "\n" <> test_.output)
      }
    })
    |> string.join("\n")
  case get_env("FAIL_LOG", "") {
    "" -> Nil
    path -> {
      let assert Ok(Nil) = simplifile.write(path, text)
      Nil
    }
  }
}

fn listed() -> List(String) {
  simplifile.read(pass_list)
  |> result.unwrap("")
  |> string.split("\n")
  |> list.filter(fn(name) { name != "" })
}

// a run of some tests leaves the rest of the list as it is
fn update(tests: List(String), passed: List(String)) -> Nil {
  let kept = list.filter(listed(), fn(name) { !list.contains(tests, name) })
  let text =
    list.append(kept, passed)
    |> list.sort(string.compare)
    |> string.join("\n")
  let assert Ok(Nil) = simplifile.write(pass_list, text <> "\n")
  Nil
}

fn compare(tests: List(String), passed: List(String)) -> Nil {
  let ran = set.from_list(tests)
  let passed = set.from_list(passed)
  let expected = listed() |> list.filter(set.contains(ran, _)) |> set.from_list
  let broken = set.difference(expected, passed) |> set.to_list
  let fixed = set.difference(passed, expected) |> set.size
  console.println(int.to_string(fixed) <> " pass that aren't on the list")
  case broken {
    [] -> Nil
    _ -> {
      console.println("these are on the list and don't pass:")
      list.sort(broken, string.compare) |> list.each(console.println)
      halt(1)
    }
  }
}

@external(erlang, "erlang", "halt")
fn halt(code: Int) -> Nil
