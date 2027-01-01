//// runs the web platform tests, which browsers share, against spark and counts
//// what passes
////
////     gleam run -m wpt -- [--update] [name...]
////
//// Each name picks the pages whose path contains it. The tests and the python
//// server that some of them talk to come from .github/scripts/fetch-wpt.sh. Only
//// tests that are a script by themselves run, so none that need a document.
//// FAIL_LOG is a file for what failed and why, and NODE the path of a node to run
//// them in instead, which shows what a test should give. `--update` writes the
//// score of every page, which a run without it compares against

import argv
import gleam/bit_array
import gleam/bool
import gleam/dict.{type Dict}
import gleam/erlang/process.{type Subject}
import gleam/int
import gleam/io as console
import gleam/list
import gleam/option.{Some}
import gleam/result
import gleam/string
import simplifile
import spark
import spark/io.{type Answer, type Failure, Done}
import spark_cli/machine
import spark_cli/program.{Program}

const tests_folder = "../../vendor/wpt"

const scores_file = "../../.github/wpt/scores.txt"

const page_script = "dev/wpt_page.cjs"

/// the folders with tests of something that node has too
const areas = [
  "FileAPI", "WebCryptoAPI", "compression", "console", "dom/abort", "dom/events",
  "encoding", "eventsource", "fetch/api", "fetch/content-encoding",
  "fetch/content-length", "fetch/content-type", "fetch/data-urls",
  "fetch/h1-parsing", "fetch/range", "hr-time", "html/webappapis/atob",
  "html/webappapis/microtask-queuing", "html/webappapis/structured-clone",
  "html/webappapis/timers", "mimesniff", "performance-timeline",
  "resource-timing", "streams", "url", "urlpattern", "user-timing", "wasm/jsapi",
  "wasm/webapi", "web-locks", "webidl", "webmessaging", "websockets",
  "webstorage",
]

/// one test file with one of its variants, as the server would show it
type Page {
  Page(
    path: String,
    url: String,
    title: String,
    scripts: List(String),
    timeout_ms: Int,
  )
}

type Score {
  Score(passed: Int, total: Int)
}

type Ran {
  Ran(page: Page, score: Score, log: List(String))
}

type Event {
  Wrote(data: BitArray)
  Exited
  Died(process.Down)
}

@external(erlang, "node_tests_ffi", "get_env")
fn get_env(name: String, default: String) -> String

@external(erlang, "node_tests_ffi", "share")
fn share(value: a) -> fn() -> a

@external(erlang, "node_tests_ffi", "end_process")
fn end_process() -> Nil

@external(erlang, "node_tests_ffi", "limit_heap")
fn limit_heap(megabytes: Int) -> Nil

@external(erlang, "spark_cli_ffi", "kill")
fn kill(pid: Int, signal: Int) -> Result(Answer, Failure)

@external(erlang, "wpt_ffi", "serve")
fn serve(folder: String) -> Result(Nil, String)

@external(erlang, "wpt_ffi", "run_node")
fn run_node(
  node: String,
  arguments: List(String),
  tests_folder: String,
  timeout_ms: Int,
) -> #(Result(Nil, String), BitArray)

@external(erlang, "erlang", "monotonic_time")
fn monotonic_time(unit: Int) -> Int

@external(erlang, "erlang", "halt")
fn halt(code: Int) -> Nil

pub fn main() -> Nil {
  let #(flags, names) =
    list.partition(argv.load().arguments, string.starts_with(_, "--"))
  let pages =
    list.flat_map(areas, pages_in)
    |> list.filter(fn(page) {
      names == [] || list.any(names, string.contains(page.path, _))
    })
  let assert Ok(Nil) = serve(tests_folder)
  let runner = case get_env("NODE", "") {
    "" -> in_spark()
    node -> in_node(node, _)
  }
  let ran =
    // twice as many at once as there are cores, since some tests mostly wait
    run_all(pages, runner, 2 * machine.parallelism())
    |> list.sort(fn(a, b) { string.compare(a.page.path, b.page.path) })
  report(ran)
  log_failures(ran)
  let scores = list.map(ran, fn(one) { #(one.page.path, one.score) })
  case list.contains(flags, "--update") {
    True -> update(scores)
    False -> compare(scores)
  }
}

// ---- which pages there are

fn pages_in(area: String) -> List(Page) {
  let assert Ok(files) = simplifile.get_files(tests_folder <> "/" <> area)
    as "the tests aren't there. .github/scripts/fetch-wpt.sh gets them"
  list.map(files, string.drop_start(_, string.length(tests_folder) + 1))
  |> list.flat_map(pages_of)
}

fn pages_of(file: String) -> List(Page) {
  let any = string.ends_with(file, ".any.js")
  use <- bool.guard(!any && !string.ends_with(file, ".window.js"), [])
  let source = read(file)
  let meta = meta(source)
  let values = fn(key) {
    use #(name, value) <- list.filter_map(meta)
    case name == key {
      True -> Ok(value)
      False -> Error(Nil)
    }
  }
  let scripts =
    list.map(values("script"), resolve(file, _))
    |> list.append([file])
  let has_window = case any, values("global") {
    True, [globals, ..] ->
      string.split(globals, ",")
      |> list.any(fn(name) { string.trim(name) == "window" })
    _, _ -> True
  }
  // a test for a page alone nearly always wants what's in it
  let has_document = !any && list.any(scripts, needs_document)
  use <- bool.guard(!has_window || has_document, [])
  let timeout_ms = case values("timeout") {
    ["long", ..] -> 60_000
    _ -> 10_000
  }
  let title = values("title") |> list.first |> result.unwrap("")
  let variants = case values("variant") {
    [] -> [""]
    // the server only speaks http/1.1 as we start it
    variants ->
      list.filter(variants, fn(variant) {
        !string.contains(variant, "wpt_flags=")
      })
  }
  let origin = case string.contains(file, ".https.") {
    True -> "https://web-platform.test:8443/"
    False -> "http://web-platform.test:8000/"
  }
  use variant <- list.map(variants)
  let path = string.drop_end(file, 3) <> ".html" <> variant
  Page(path:, url: origin <> path, title:, scripts:, timeout_ms:)
}

fn needs_document(script: String) -> Bool {
  let source = read(script)
  list.any(["document", "iframe", "window.open"], string.contains(source, _))
}

fn read(path: String) -> String {
  simplifile.read(tests_folder <> "/" <> path) |> result.unwrap("")
}

// the lines at the top such as `// META: script=resources/utils.js`
fn meta(source: String) -> List(#(String, String)) {
  use line <- list.filter_map(string.split(source, "\n"))
  use #(before, rest) <- result.try(string.split_once(line, "META:"))
  use <- bool.guard(string.trim(before) != "//", Error(Nil))
  use #(key, value) <- result.map(string.split_once(rest, "="))
  #(string.trim(key), string.trim(value))
}

// a script's path from the tests' folder, as `file` names it
fn resolve(file: String, script: String) -> String {
  case script {
    // where the server has it
    "/resources/WebIDLParser.js" -> "resources/webidl2/lib/webidl2.js"
    "/" <> path -> path
    _ -> {
      let folder = string.split(file, "/") |> list.reverse |> list.drop(1)
      string.split(script, "/")
      |> list.fold(folder, fn(folder, part) {
        case part {
          "." -> folder
          ".." -> list.drop(folder, 1)
          _ -> [part, ..folder]
        }
      })
      |> list.reverse
      |> string.join("/")
    }
  }
}

// ---- running them

type Message {
  Ready(worker: Subject(Result(Page, Nil)))
  Finished(ran: Ran)
}

/// runs a page to its end and gives how that went and what it printed
type Runner =
  fn(Page) -> #(Result(Nil, String), BitArray)

fn run_all(pages: List(Page), runner: Runner, at_once: Int) -> List(Ran) {
  let inbox = process.new_subject()
  list.repeat(Nil, at_once)
  |> list.each(fn(_nil) { process.spawn(fn() { work(runner, inbox) }) })
  hand_out(inbox, pages, list.length(pages), [])
}

fn hand_out(
  inbox: Subject(Message),
  pages: List(Page),
  unfinished: Int,
  ran: List(Ran),
) -> List(Ran) {
  use <- bool.guard(unfinished == 0, ran)
  case process.receive_forever(inbox), pages {
    Ready(worker:), [page, ..pages] -> {
      process.send(worker, Ok(page))
      hand_out(inbox, pages, unfinished, ran)
    }
    Ready(worker:), [] -> {
      process.send(worker, Error(Nil))
      hand_out(inbox, pages, unfinished, ran)
    }
    Finished(ran: one), _ -> {
      let ran = [one, ..ran]
      case list.length(ran) % 250 {
        0 -> console.println("  " <> int.to_string(list.length(ran)) <> " run")
        _ -> Nil
      }
      hand_out(inbox, pages, unfinished - 1, ran)
    }
  }
}

fn work(runner: Runner, inbox: Subject(Message)) -> Nil {
  let mine = process.new_subject()
  process.send(inbox, Ready(worker: mine))
  case process.receive_forever(mine) {
    Error(Nil) -> Nil
    Ok(page) -> {
      let #(ending, output) = runner(page)
      let output = bit_array.to_string(output) |> result.unwrap("")
      process.send(inbox, Finished(ran: score(page, ending, output)))
      work(runner, inbox)
    }
  }
}

fn arguments(page: Page) -> List(String) {
  [
    page_script,
    tests_folder,
    page.url,
    page.title,
    int.to_string(page.timeout_ms),
  ]
  |> list.append(page.scripts)
}

/// the page ends a test that takes too long itself, if it still can
fn limit_ms(page: Page) -> Int {
  page.timeout_ms + 5000
}

const node_options = [
  "--no-warnings", "--expose-gc", "--experimental-eventsource",
  "--localstorage-file=:memory:",
]

fn in_node(node: String, page: Page) -> #(Result(Nil, String), BitArray) {
  let arguments = list.append(node_options, arguments(page))
  run_node(node, arguments, tests_folder, limit_ms(page))
}

fn in_spark() -> Runner {
  let assert Ok(compiled) = spark.compile(program.blank_engine())
  run_page(share(compiled), _)
}

fn run_page(
  compiled: fn() -> spark.Compiled(Nil),
  page: Page,
) -> #(Result(Nil, String), BitArray) {
  let events = process.new_subject()
  let assert Ok(platform) = machine.platform()
  let assert Ok(cwd) = simplifile.current_directory()
  let program =
    Program(
      platform:,
      options: ["--expose-gc"],
      arguments: arguments(page),
      env: machine.env,
      cwd: fn() { cwd },
      write: fn(_stream, data) {
        process.send(events, Wrote(data:))
        Ok(Done)
      },
      owns_vm: False,
      kill:,
      exit: fn(_code) {
        process.send(events, Exited)
        end_process()
      },
    )
  let pid =
    process.spawn_unlinked(fn() {
      limit_heap(2000)
      case program.run(Some(compiled()), program) {
        Ok(Nil) -> Nil
        Error(error) -> {
          let message = spark.start_error_message(error)
          process.send(events, Wrote(bit_array.from_string(message)))
          process.send(events, Exited)
        }
      }
    })
  let monitor = process.monitor(pid)
  let selector =
    process.new_selector()
    |> process.select(events)
    |> process.select_specific_monitor(monitor, Died)
  let #(ending, output) =
    watch(selector, monotonic_time(1000) + limit_ms(page), [])
  process.kill(pid)
  process.demonitor_process(monitor)
  #(ending, list.reverse(output) |> bit_array.concat)
}

fn watch(
  selector: process.Selector(Event),
  deadline: Int,
  output: List(BitArray),
) -> #(Result(Nil, String), List(BitArray)) {
  let left = int.max(deadline - monotonic_time(1000), 0)
  case process.selector_receive(selector, left) {
    Ok(Wrote(data:)) -> watch(selector, deadline, [data, ..output])
    Ok(Exited) -> #(Ok(Nil), output)
    Ok(Died(down)) -> #(
      Error("crashed: " <> string.slice(string.inspect(down.reason), 0, 500)),
      output,
    )
    Error(Nil) -> #(Error("took too long"), output)
  }
}

// each line that wpt_page.cjs prints is one result. A page that doesn't get to
// its end, or ends with an error outside its tests, counts as one more that failed
fn score(page: Page, ending: Result(Nil, String), output: String) -> Ran {
  let none = Ran(page:, score: Score(passed: 0, total: 0), log: [])
  let #(ran, ended) =
    string.split(output, "\n")
    |> list.fold(#(none, False), fn(so_far, line) {
      let #(ran, ended) = so_far
      case string.split(line, "\t") {
        ["wpt", "test", "0", _name, _message] -> #(pass(ran), ended)
        ["wpt", "test", _status, name, message] -> #(
          fail(ran, name <> " " <> message),
          ended,
        )
        ["wpt", "done", "0", _name, _message] -> #(ran, True)
        ["wpt", "done", _status, message, _] -> #(fail(ran, message), True)
        [""] -> so_far
        _ -> #(Ran(..ran, log: ["  " <> line, ..ran.log]), ended)
      }
    })
  case ended, ending {
    True, _ -> ran
    False, Ok(Nil) -> fail(ran, "ended early")
    False, Error(reason) -> fail(ran, reason)
  }
}

fn pass(ran: Ran) -> Ran {
  let Score(passed:, total:) = ran.score
  Ran(..ran, score: Score(passed: passed + 1, total: total + 1))
}

fn fail(ran: Ran, why: String) -> Ran {
  let Score(passed:, total:) = ran.score
  Ran(..ran, score: Score(passed:, total: total + 1), log: [why, ..ran.log])
}

// ---- what came of it

fn area_of(path: String) -> String {
  list.find(areas, fn(area) { string.starts_with(path, area <> "/") })
  |> result.unwrap(path)
}

fn add(a: Score, b: Score) -> Score {
  Score(passed: a.passed + b.passed, total: a.total + b.total)
}

fn report(ran: List(Ran)) -> Nil {
  let none = Score(passed: 0, total: 0)
  let in_areas =
    list.fold(ran, dict.new(), fn(so_far, one) {
      let area = area_of(one.page.path)
      let score = dict.get(so_far, area) |> result.unwrap(none)
      dict.insert(so_far, area, add(score, one.score))
    })
  list.each(areas, fn(area) {
    case dict.get(in_areas, area) {
      Ok(score) -> console.println(line(area, score))
      Error(Nil) -> Nil
    }
  })
  list.map(ran, fn(one) { one.score })
  |> list.fold(none, add)
  |> line("all", _)
  |> console.println
}

fn line(name: String, score: Score) -> String {
  string.pad_end(name, 36, " ")
  <> string.pad_start(int.to_string(score.passed), 6, " ")
  <> " of "
  <> int.to_string(score.total)
}

fn log_failures(ran: List(Ran)) -> Nil {
  let text =
    list.filter(ran, fn(one) { one.log != [] })
    |> list.map(fn(one) {
      ["--- " <> one.page.path, ..list.reverse(one.log)] |> string.join("\n")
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

fn listed() -> Dict(String, Score) {
  simplifile.read(scores_file)
  |> result.unwrap("")
  |> string.split("\n")
  |> list.filter_map(fn(line) {
    case string.split(line, " ") {
      [passed, total, ..path] -> {
        use passed <- result.try(int.parse(passed))
        use total <- result.map(int.parse(total))
        #(string.join(path, " "), Score(passed:, total:))
      }
      _ -> Error(Nil)
    }
  })
  |> dict.from_list
}

// a run of some pages leaves the others' scores as they are
fn update(scores: List(#(String, Score))) -> Nil {
  let text =
    dict.merge(listed(), dict.from_list(scores))
    |> dict.to_list
    |> list.sort(fn(a, b) { string.compare(a.0, b.0) })
    |> list.map(fn(entry) {
      let #(path, Score(passed:, total:)) = entry
      int.to_string(passed)
      <> " "
      <> int.to_string(total)
      <> " "
      <> path
      <> "\n"
    })
    |> string.concat
  let assert Ok(Nil) = simplifile.write(scores_file, text)
  Nil
}

fn compare(scores: List(#(String, Score))) -> Nil {
  let before = listed()
  let #(worse, better) =
    list.filter_map(scores, fn(entry) {
      let #(path, Score(passed:, ..)) = entry
      let was =
        dict.get(before, path)
        |> result.map(fn(score) { score.passed })
        |> result.unwrap(0)
      case passed == was {
        True -> Error(Nil)
        False -> Ok(#(path, was, passed))
      }
    })
    |> list.partition(fn(change) { change.2 < change.1 })
  console.println(
    int.to_string(list.length(better)) <> " pages pass more than they did",
  )
  use <- bool.guard(worse == [], Nil)
  console.println("these pass less:")
  list.each(worse, fn(change) {
    let #(path, was, is) = change
    console.println(
      path <> ": " <> int.to_string(was) <> " before, " <> int.to_string(is),
    )
  })
  halt(1)
}
