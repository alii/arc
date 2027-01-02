//// reads command line options by the rules of node's own parser

import gleam/dict.{type Dict}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string
import spark/options_table.{
  type Info, type Reach, type Value, Address, EachThread, ForEngine, Ignored,
  Info, Natural, Number, Several, Switch, WholeProgram, Words,
}

pub type Source {
  CommandLine
  /// NODE_OPTIONS, which not every option may be in
  Variable
}

pub type Given =
  Dict(String, Value)

pub type Reading {
  Reading(
    given: Given,
    /// left for V8, which may not know them either
    for_engine: List(String),
    /// node's own part of the arguments
    taken: List(String),
    rest: List(String),
    errors: List(String),
  )
}

type Reader {
  Reader(
    source: Source,
    reach: Reach,
    /// what an alias stands for, which comes before the rest
    expanded: List(String),
    reading: Reading,
  )
}

/// reads options up to the first argument that isn't one. Only a whole
/// program can have the ones that its threads share
pub fn read(
  arguments: List(String),
  from source: Source,
  for reach: Reach,
  after given: Given,
) -> Reading {
  let reading =
    Reading(given:, for_engine: [], taken: [], rest: arguments, errors: [])
  let reading =
    read_all(Reader(source:, reach:, expanded: [], reading:)).reading
  Reading(
    ..reading,
    for_engine: list.reverse(reading.for_engine),
    taken: list.reverse(reading.taken),
    errors: list.append(reading.errors, check(reading.given)),
  )
}

/// node's options, then the script and its arguments. A wrong option leaves it
/// all with the options, for node's own start to say what's wrong
pub fn split(arguments: List(String)) -> #(List(String), List(String)) {
  let reading = read(arguments, CommandLine, WholeProgram, dict.new())
  case reading.errors, is_on(reading.given, has_run) {
    [], False -> #(reading.taken, reading.rest)
    // --run only passes on what comes after two dashes
    [], True -> #(reading.taken, after_dashes(arguments))
    _, _ -> #(arguments, [])
  }
}

fn after_dashes(arguments: List(String)) -> List(String) {
  case arguments {
    [] -> []
    ["--", ..rest] -> rest
    [_, ..rest] -> after_dashes(rest)
  }
}

fn read_all(reader: Reader) -> Reader {
  case reader.reading.errors, next(reader) {
    [], Some("-" <> after) if after != "" -> {
      let #(argument, reader) = pop(reader)
      case argument, reader.source {
        "--", CommandLine -> reader
        "--", Variable -> wrong(reader, not_in_variable("--"))
        _, _ -> read_all(read_one(reader, argument))
      }
    }
    _, _ -> reader
  }
}

fn next(reader: Reader) -> Option(String) {
  list.append(list.take(reader.expanded, 1), list.take(reader.reading.rest, 1))
  |> list.first
  |> option.from_result
}

fn pop(reader: Reader) -> #(String, Reader) {
  let Reader(reading:, ..) = reader
  case reader.expanded, reading.rest {
    [first, ..expanded], _ -> #(first, Reader(..reader, expanded:))
    [], [first, ..rest] -> {
      let first = with_config_file(reader.source, first)
      let taken = case first {
        "--" -> reading.taken
        _ -> [first, ..reading.taken]
      }
      #(first, Reader(..reader, reading: Reading(..reading, rest:, taken:)))
    }
    [], [] -> #("", reader)
  }
}

const config_option = "--experimental-config-file"

fn with_config_file(source: Source, argument: String) -> String {
  case source, argument {
    CommandLine, "--experimental-config-file"
    | CommandLine, "--experimental-default-config-file"
    -> config_option <> "=node.config.json"
    _, _ -> argument
  }
}

fn read_one(reader: Reader, argument: String) -> Reader {
  let #(name, value) = case argument {
    "--" <> _ ->
      case string.split_once(argument, "=") {
        Ok(#(name, value)) -> #(name, Some(value))
        Error(Nil) -> #(argument, None)
      }
    _ -> #(argument, None)
  }
  let written = case value {
    Some(_) -> name <> "="
    None -> name
  }
  let #(name, negated) = case string.replace(name, "_", "-") {
    "--no-" <> name -> #("--" <> name, True)
    name -> #(name, False)
  }
  let #(name, reader) = expand(reader, name, value != None)
  let info = find(name, reader.reach)
  case info, reader.source {
    None, Variable | Some(Info(in_variable: False, ..)), Variable ->
      wrong(reader, not_in_variable(written))
    _, _ -> {
      let reader = imply(reader, name, negated)
      case info {
        None | Some(Info(default: ForEngine, ..)) -> pass_on(reader, argument)
        Some(info) -> {
          let reader = case name {
            // V8 has it too
            "--stack-trace-limit" -> pass_on(reader, argument)
            _ -> reader
          }
          take(
            reader,
            name,
            info,
            Written(argument:, written:, value:, negated:),
          )
        }
      }
    }
  }
}

type Written {
  Written(
    argument: String,
    /// its name, with the equals sign if it has one
    written: String,
    value: Option(String),
    negated: Bool,
  )
}

fn find(name: String, reach: Reach) -> Option(Info) {
  use info <- option.then(options_table.find(name))
  case reach, info.reach {
    EachThread, WholeProgram -> None
    _, _ -> Some(info)
  }
}

fn expand(reader: Reader, name: String, has_value: Bool) -> #(String, Reader) {
  let alias = list.key_find(options_table.aliases, _)
  let expansion = {
    use Nil <- result.try_recover(alias(name))
    use Nil <- result.try_recover(case has_value {
      True -> alias(name <> "=")
      False -> Error(Nil)
    })
    case next(reader) {
      None | Some("") | Some("-" <> _) -> Error(Nil)
      Some(_) -> alias(name <> " <arg>")
    }
  }
  case expansion {
    Error(Nil) | Ok([]) -> #(name, reader)
    Ok([first, ..others]) -> {
      let reader =
        Reader(..reader, expanded: list.append(others, reader.expanded))
      case first == name {
        True -> #(name, reader)
        False -> expand(reader, first, has_value)
      }
    }
  }
}

/// not one of node's. It says that --run was there, since it may have no value
const has_run = "[has_run]"

fn imply(reader: Reader, name: String, negated: Bool) -> Reader {
  let name = case negated {
    True -> "--no-" <> string.drop_start(name, 2)
    False -> name
  }
  use reader, #(implied, on) <- list.fold(options_table.implied(name), reader)
  case options_table.find(implied) {
    Some(Info(default: ForEngine, ..)) -> pass_on(reader, implied)
    _ -> set(reader, implied, Switch(on))
  }
}

fn take(reader: Reader, name: String, info: Info, option: Written) -> Reader {
  case info.default, option.negated {
    Switch(_), negated -> set(reader, name, Switch(!negated))
    _, True ->
      wrong(
        reader,
        option.argument
          <> " is an invalid negation because it is not a boolean option",
      )
    Ignored, False -> reader
    _, False ->
      case value_of(reader, name, option.value) {
        #(Some(value), reader) -> set_to(reader, name, info.default, value)
        #(None, reader) ->
          wrong(reader, option.written <> " requires an argument")
      }
  }
}

fn value_of(
  reader: Reader,
  name: String,
  value: Option(String),
) -> #(Option(String), Reader) {
  case name, value, next(reader) {
    "--run", Some(value), _ -> #(Some(value), reader)
    "--run", None, None | "--run", None, Some("-" <> _) -> #(Some(""), reader)
    _, Some(""), _ | _, None, None -> #(None, reader)
    _, Some(value), _ -> #(Some(value), reader)
    _, None, Some(_) ->
      case pop(reader) {
        #("-" <> _, reader) -> #(None, reader)
        #("\\-" <> value, reader) -> #(Some("-" <> value), reader)
        #(value, reader) -> #(Some(value), reader)
      }
  }
}

fn set_to(
  reader: Reader,
  name: String,
  default: Value,
  text: String,
) -> Reader {
  let invalid = "invalid value for " <> name
  case default, name {
    Natural(_), "--bench-samples" | Natural(_), "--bench-warmup" ->
      case int.parse(text) {
        Ok(n) if n >= 0 -> set(reader, name, Natural(n))
        Ok(_) | Error(Nil) -> wrong(reader, invalid)
      }
    Natural(_), _ -> set(reader, name, Natural(leading_number(text)))
    Number(_), _ -> set(reader, name, Number(leading_number(text)))
    Several(_), _ -> {
      let before = case dict.get(reader.reading.given, name) {
        Ok(Several(before)) -> before
        Ok(_) | Error(Nil) -> []
      }
      set(reader, name, Several(list.append(before, [text])))
    }
    Address(host:, port:), _ -> {
      let #(host, port) = case dict.get(reader.reading.given, name) {
        Ok(Address(host:, port:)) -> #(host, port)
        Ok(_) | Error(Nil) -> #(host, port)
      }
      case address(text, host, port) {
        Ok(address) -> set(reader, name, address)
        Error(problem) -> wrong(reader, problem)
      }
    }
    _, "--run" -> set(reader, name, Words(text)) |> set(has_run, Switch(True))
    Words(_), _ | Switch(_), _ | Ignored, _ | ForEngine, _ ->
      set(reader, name, Words(text))
  }
}

/// what c's strtoll makes of it
fn leading_number(text: String) -> Int {
  case string.trim_start(text) {
    "-" <> digits -> -leading_digits(digits, 0)
    "+" <> digits -> leading_digits(digits, 0)
    digits -> leading_digits(digits, 0)
  }
}

fn leading_digits(text: String, so_far: Int) -> Int {
  let digit = string.slice(text, 0, 1)
  case int.parse(digit), string.contains("0123456789", digit) {
    Ok(n), True -> leading_digits(string.drop_start(text, 1), so_far * 10 + n)
    _, _ -> so_far
  }
}

/// a host, a port, or both with a colon between
fn address(text: String, host: String, port: Int) -> Result(Value, String) {
  let bare = without_brackets(text)
  let colon = string.split(text, ":") |> list.reverse
  case bare == text, colon {
    False, _ -> Ok(Address(host: bare, port: 9229))
    True, [only] ->
      case int.parse(only), only {
        Error(Nil), _ | _, "-" <> _ | _, "+" <> _ ->
          Ok(Address(host: only, port: 9229))
        Ok(_), _ -> result.map(valid_port(only), Address(host:, port: _))
      }
    True, [last, ..before] -> {
      use port <- result.map(valid_port(last))
      let host = case list.reverse(before) |> string.join(":") {
        "" -> host
        named -> without_brackets(named)
      }
      Address(host:, port:)
    }
    True, [] -> Ok(Address(host:, port:))
  }
}

fn without_brackets(host: String) -> String {
  case host, string.ends_with(host, "]") {
    "[" <> inside, True -> string.drop_end(inside, 1)
    _, _ -> host
  }
}

fn valid_port(text: String) -> Result(Int, String) {
  case int.parse(text) {
    Ok(port) if port == 0 || port >= 1024 && port <= 65_535 -> Ok(port)
    Ok(_) | Error(Nil) -> Error(" must be 0 or in range 1024 to 65535.")
  }
}

fn set(reader: Reader, name: String, value: Value) -> Reader {
  let Reader(reading:, ..) = reader
  let given = dict.insert(reading.given, name, value)
  Reader(..reader, reading: Reading(..reading, given:))
}

fn pass_on(reader: Reader, argument: String) -> Reader {
  let Reader(reading:, ..) = reader
  let for_engine = [argument, ..reading.for_engine]
  Reader(..reader, reading: Reading(..reading, for_engine:))
}

fn wrong(reader: Reader, problem: String) -> Reader {
  let Reader(reading:, ..) = reader
  Reader(..reader, reading: Reading(..reading, errors: [problem]))
}

fn not_in_variable(name: String) -> String {
  name <> " is not allowed in NODE_OPTIONS"
}

/// whether V8 has such an option
pub fn is_engines(argument: String) -> Bool {
  let name = case argument {
    "--" <> name | "-" <> name -> name
    _ -> argument
  }
  let name = case string.split_once(name, "=") {
    Ok(#(name, _value)) -> name
    Error(Nil) -> name
  }
  let known = fn(name) {
    string.contains(options_table.engine_names, " " <> name <> " ")
  }
  case string.replace(name, "_", "-") {
    "" -> False
    "no-" <> rest as name | "no" <> rest as name -> known(name) || known(rest)
    name -> known(name)
  }
}

pub fn value(given: Given, name: String) -> Option(Value) {
  case dict.get(given, name) {
    Ok(value) -> Some(value)
    Error(Nil) -> {
      use info <- option.map(options_table.find(name))
      info.default
    }
  }
}

fn is_on(given: Given, name: String) -> Bool {
  value(given, name) == Some(Switch(True))
}

fn words(given: Given, name: String) -> String {
  case value(given, name) {
    Some(Words(text)) -> text
    _ -> ""
  }
}

fn number(given: Given, name: String) -> Int {
  case value(given, name) {
    Some(Number(n)) | Some(Natural(n)) -> n
    _ -> 0
  }
}

/// what's wrong with options that can't be together, or with their values
fn check(given: Given) -> List(String) {
  let on = is_on(given, _)
  let text = words(given, _)
  let one_of = fn(name, allowed) {
    when(!list.contains(allowed, text(name)), "invalid value for " <> name)
  }
  let not_both = fn(first, second) {
    when(
      on(first) && on(second),
      "either " <> first <> " or " <> second <> " can be used, not both",
    )
  }
  let only_with = fn(name, needed, is_given) {
    when(is_given && !on(needed), name <> " must be used with " <> needed)
  }
  let is_given = fn(name) { text(name) != "" }
  let evaluates = on("[has_eval_string]")
  let watched = value(given, "--watch-path") != Some(Several([]))
  let clashes = fn(first, second, is_second) {
    when(
      on(first) && is_second,
      "either " <> first <> " or " <> second <> " can be used, not both",
    )
  }
  let limit = text("--process-timeout")
  list.flatten([
    when(
      limit != "" && !is_duration(limit),
      "invalid value for --process-timeout: '"
        <> limit
        <> "'. Expected a positive integer followed by a unit (ms, s, m or h), e.g. 30s",
    ),
    not_both("--use-openssl-ca", "--use-bundled-ca"),
    when(
      !list.contains(["provider", "strict"], text("[force_fips_crypto_policy]")),
      "invalid value for --force-fips; expected 'provider' or 'strict'",
    ),
    check_secure_heap(given),
    one_of("--use-largepages", ["off", "on", "silent"]),
    when(
      !list.contains(
        ["", "commonjs", "module", "commonjs-typescript", "module-typescript"],
        text("--input-type"),
      ),
      "--input-type must be \"module\",\"commonjs\", \"module-typescript\" or \"commonjs-typescript\"",
    ),
    clashes("--check", "--eval", evaluates),
    one_of("--unhandled-rejections", [
      "", "warn-with-error-code", "throw", "strict", "warn", "none",
    ]),
    not_both("--tls-min-v1.3", "--tls-max-v1.2"),
    not_both("--use-openssl-ca", "--use-system-ca"),
    when(
      number(given, "--heapsnapshot-near-heap-limit") < 0,
      "--heapsnapshot-near-heap-limit must not be negative",
    ),
    one_of("--trace-require-module", ["", "all", "no-node-modules"]),
    not_both("--bench", "--test"),
    case on("--bench") {
      False -> []
      True ->
        list.flatten([
          one_of("--bench-isolation", ["none", "process"]),
          when(
            on("[has_bench_samples]") && number(given, "--bench-samples") == 0,
            "--bench-samples must be greater than 0",
          ),
          not_both("--bench", "--check"),
          clashes("--bench", "--eval", evaluates),
          not_both("--bench", "--interactive"),
          clashes("--bench", "--watch", on("--watch") || watched),
        ])
    },
    case on("--test") {
      False -> []
      True ->
        list.flatten([
          one_of("--test-isolation", ["none", "process"]),
          not_both("--test", "--check"),
          clashes("--test", "--eval", evaluates),
          not_both("--test", "--interactive"),
          when(
            watched,
            "--watch-path cannot be used in combination with --test",
          ),
        ])
    },
    list.flatten([
      not_both("--watch", "--check"),
      clashes("--watch", "--eval", evaluates),
      not_both("--watch", "--interactive"),
      not_both("--watch", "--test-force-exit"),
    ])
      |> list.take(1),
    only_with("--cpu-prof-name", "--cpu-prof", is_given("--cpu-prof-name")),
    only_with("--cpu-prof-dir", "--cpu-prof", is_given("--cpu-prof-dir")),
    only_with(
      "--cpu-prof-interval",
      "--cpu-prof",
      number(given, "--cpu-prof-interval") != 1000,
    ),
    only_with("--heap-prof-name", "--heap-prof", is_given("--heap-prof-name")),
    only_with("--heap-prof-dir", "--heap-prof", is_given("--heap-prof-dir")),
    only_with(
      "--heap-prof-interval",
      "--heap-prof",
      number(given, "--heap-prof-interval") != 524_288,
    ),
  ])
}

fn when(is_wrong: Bool, problem: String) -> List(String) {
  case is_wrong {
    True -> [problem]
    False -> []
  }
}

fn check_secure_heap(given: Given) -> List(String) {
  let size = number(given, "--secure-heap")
  let smallest = int.min(size, number(given, "--secure-heap-min")) |> int.max(2)
  let is_power = fn(n) { int.bitwise_and(n, n - 1) == 0 }
  case size >= 2 {
    False -> []
    True ->
      list.append(
        when(!is_power(size), "--secure-heap must be a power of 2"),
        when(!is_power(smallest), "--secure-heap-min must be a power of 2"),
      )
  }
}

/// what can only be told once every place that holds options has been read
pub fn check_all(
  given: Given,
  taken: List(String),
  script: String,
) -> List(String) {
  let mounts =
    list.count(taken, fn(argument) {
      argument == "--vfs-load" || string.starts_with(argument, "--vfs-load=")
    })
  list.flatten([
    when(
      is_on(given, "[has_bench_options]")
        && !is_on(given, "--experimental-bench"),
      "--experimental-bench is required to use --bench or related options",
    ),
    when(
      is_on(given, "[vfs_load_set]") && !is_on(given, "--experimental-vfs"),
      "--vfs-load requires --experimental-vfs",
    ),
    when(mounts > 1, "--vfs-load may only be given once"),
    case words(given, "--process-timeout") {
      "" ->
        when(
          is_on(given, "--report-on-process-timeout"),
          "--report-on-process-timeout must be used with --process-timeout",
        )
      _ ->
        list.flatten([
          when(
            script == "inspect",
            "--process-timeout cannot be used with `node inspect`",
          ),
          when(
            is_on(given, has_run),
            "either --process-timeout or --run can be used, not both",
          ),
          when(
            is_on(given, "--build-snapshot"),
            "either --process-timeout or --build-snapshot can be used, not both",
          ),
        ])
    },
  ])
}

/// whether it's a whole number of milliseconds, seconds, minutes or hours
fn is_duration(text: String) -> Bool {
  let unit = case string.ends_with(text, "ms") {
    True -> Ok(#(2, 1))
    False ->
      case string.slice(text, -1, 1) {
        "s" -> Ok(#(1, 1000))
        "m" -> Ok(#(1, 60_000))
        "h" -> Ok(#(1, 3_600_000))
        _ -> Error(Nil)
      }
  }
  let amount = {
    use #(length, size) <- result.try(unit)
    let digits = string.drop_end(text, length)
    use n <- result.map(int.parse(digits))
    #(n, !string.starts_with(digits, "+"), 9_223_372_036_854 / size)
  }
  case amount {
    Ok(#(n, True, most)) -> n > 0 && n <= most
    Ok(_) | Error(Nil) -> False
  }
}

/// the words of NODE_OPTIONS, where quotes keep spaces and a backslash within
/// them keeps what comes after it
pub fn words_of(text: String) -> Result(List(String), String) {
  next_word(string.to_graphemes(text), None, False, [])
}

fn next_word(
  text: List(String),
  word: Option(String),
  quoted: Bool,
  words: List(String),
) -> Result(List(String), String) {
  let and = fn(character) { Some(option.unwrap(word, "") <> character) }
  case text, quoted {
    [], True -> Error("invalid value for NODE_OPTIONS (unterminated string)\n")
    [], False -> Ok(list.reverse(finished(word, words)))
    ["\\"], True -> Error("invalid value for NODE_OPTIONS (invalid escape)\n")
    ["\\", character, ..text], True ->
      next_word(text, and(character), True, words)
    [" ", ..text], False -> next_word(text, None, False, finished(word, words))
    ["\"", ..text], _ -> next_word(text, word, !quoted, words)
    [character, ..text], _ -> next_word(text, and(character), quoted, words)
  }
}

fn finished(word: Option(String), words: List(String)) -> List(String) {
  case word {
    Some(word) -> [word, ..words]
    None -> words
  }
}

/// the files that --env-file names, and whether each may be missing
pub fn env_files(arguments: List(String)) -> List(#(String, Bool)) {
  case arguments {
    [] | ["--", ..] | ["--env-file"] | ["--env-file-if-exists"] -> []
    ["--env-file", path, ..rest] -> [
      #(path, False),
      ..env_files([path, ..rest])
    ]
    ["--env-file-if-exists", path, ..rest] -> [
      #(path, True),
      ..env_files([path, ..rest])
    ]
    ["--env-file=" <> path, ..rest] -> [#(path, False), ..env_files(rest)]
    ["--env-file-if-exists=" <> path, ..rest] -> [
      #(path, True),
      ..env_files(rest)
    ]
    [_, ..rest] -> env_files(rest)
  }
}
