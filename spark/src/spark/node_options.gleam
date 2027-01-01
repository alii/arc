import arc/host.{type Context, type HostMethod, HostMethod}
import arc/rt/types.{
  type JsVal, KBool, classify, mk_bool, mk_int, mk_string, mk_undefined,
}
import gleam/dict
import gleam/list
import gleam/option.{None, Some}
import spark/builtin.{type Builtin, Builtin}
import spark/dotenv
import spark/io.{type Io, ReadFile}
import spark/js
import spark/natives
import spark/options.{type Reading, type Source, CommandLine, Variable}
import spark/options_table.{
  type Value, Address, EachThread, ForEngine, Ignored, Info, Natural, Number,
  Several, Switch, WholeProgram, Words,
}

/// node's command line options, from every place that they can come from
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:options",
    source: js.node_options,
    natives:,
    dependencies: ["spark:loop"],
    optional: [],
    exports: [],
    globals: [],
  )
}

fn natives(io: Io) -> List(HostMethod(host)) {
  [
    HostMethod("readOptions", 2, read_options),
    HostMethod("describe", 1, describe),
    HostMethod("everyOption", 0, every_option),
    HostMethod("wordsOf", 1, fn(ctx, args, _this) {
      use text, ctx <- natives.text(ctx, args, 0)
      case options.words_of(text) {
        Ok(words) -> done(texts(ctx, words))
        Error(problem) -> #(Ok(mk_string(problem)), ctx)
      }
    }),
    HostMethod("envFiles", 1, fn(ctx, args, _this) {
      use arguments, ctx <- natives.texts(ctx, args, 0)
      let files = options.env_files(arguments)
      use ctx, #(path, is_optional) <- arrays(ctx, files)
      host.array(ctx, [mk_string(path), mk_bool(is_optional)])
    }),
    HostMethod("parseEnv", 1, fn(ctx, args, _this) {
      use text, ctx <- natives.text(ctx, args, 0)
      use ctx, #(name, value) <- arrays(ctx, dotenv.parse(text))
      texts(ctx, [name, value])
    }),
    HostMethod("readFile", 1, fn(ctx, args, _this) {
      use path, ctx <- natives.text(ctx, args, 0)
      io.ask(io, ctx, ReadFile(path:))
    }),
  ]
}

/// readOptions(isThread, kinds, script, ...arguments) reads one place after the
/// other.
/// `kinds` has an "e" for NODE_OPTIONS and an "l" for a command line. Returns
/// what was given by name, then what's wrong, what's left for V8 and what not
/// even V8 knows for each place, then what's wrong with all of it together
fn read_options(ctx: Context(host), args: List(JsVal), _this: JsVal) {
  let reach = case classify(host.first_arg(args)) {
    KBool(True) -> EachThread
    _ -> WholeProgram
  }
  use kinds, ctx <- natives.texts(ctx, args, 1)
  use script, ctx <- natives.text(ctx, args, 2)
  use places, ctx <- each_text(ctx, list.drop(args, 3), [])
  let #(given, readings) =
    list.zip(kinds, places)
    |> list.map_fold(from: dict.new(), with: fn(given, place) {
      let #(kind, arguments) = place
      let reading =
        options.read(arguments, from: source(kind), for: reach, after: given)
      #(reading.given, reading)
    })
  let taken = case list.last(readings) {
    Ok(last) -> last.taken
    Error(Nil) -> []
  }
  let #(entries, ctx) =
    array_of(ctx, dict.to_list(given), fn(ctx, entry) {
      let #(name, value) = entry
      let #(value, ctx) = to_js(ctx, value)
      host.array(ctx, [mk_string(name), value])
    })
  let #(places, ctx) = array_of(ctx, readings, describe_reading)
  let #(problems, ctx) = texts(ctx, options.check_all(given, taken, script))
  done(host.array(ctx, [entries, places, problems]))
}

fn source(kind: String) -> Source {
  case kind {
    "e" -> Variable
    _ -> CommandLine
  }
}

fn each_text(ctx, args: List(JsVal), so_far: List(List(String)), next) {
  case args {
    [] -> next(list.reverse(so_far), ctx)
    [_, ..rest] -> {
      use text, ctx <- natives.texts(ctx, args, 0)
      each_text(ctx, rest, [text, ..so_far], next)
    }
  }
}

fn describe_reading(ctx: Context(host), reading: Reading) {
  let #(errors, ctx) = texts(ctx, reading.errors)
  let #(for_engine, ctx) = texts(ctx, reading.for_engine)
  let #(unknown, ctx) =
    list.filter(reading.for_engine, fn(argument) {
      !options.is_engines(argument)
    })
    |> texts(ctx, _)
  host.array(ctx, [errors, for_engine, unknown])
}

/// the number of an option's type as node has it, and what it is at first.
/// Undefined for what isn't an option
fn describe(ctx: Context(host), args: List(JsVal), _this: JsVal) {
  use name, ctx <- natives.text(ctx, args, 0)
  case options_table.find(name) {
    None -> #(Ok(mk_undefined()), ctx)
    Some(info) -> {
      let #(value, ctx) = to_js(ctx, info.default)
      done(
        host.array(ctx, [
          mk_int(type_of(info.default)),
          value,
          mk_bool(info.reach == WholeProgram),
        ]),
      )
    }
  }
}

fn every_option(ctx: Context(host), _args: List(JsVal), _this: JsVal) {
  let #(every, ctx) =
    array_of(ctx, options_table.names, fn(ctx, name) {
      case options_table.find(name) {
        None -> host.array(ctx, [])
        Some(Info(default:, in_variable:, section:, help:, ..)) ->
          host.array(ctx, [
            mk_string(name),
            mk_int(type_of(default)),
            mk_bool(default == Switch(True)),
            mk_bool(in_variable),
            mk_string(section),
            mk_string(help),
          ])
      }
    })
  let #(aliases, ctx) =
    array_of(ctx, options_table.aliases, fn(ctx, alias) {
      let #(expansion, ctx) = texts(ctx, alias.1)
      host.array(ctx, [mk_string(alias.0), expansion])
    })
  done(host.array(ctx, [every, aliases]))
}

fn type_of(value: Value) -> Int {
  case value {
    Ignored -> 0
    ForEngine -> 1
    Switch(_) -> 2
    Number(_) -> 3
    Natural(_) -> 4
    Words(_) -> 5
    Address(..) -> 6
    Several(_) -> 7
  }
}

fn to_js(ctx: Context(host), value: Value) -> #(JsVal, Context(host)) {
  case value {
    Ignored | ForEngine -> #(mk_undefined(), ctx)
    Switch(on) -> #(mk_bool(on), ctx)
    Number(n) | Natural(n) -> #(mk_int(n), ctx)
    Words(text) -> #(mk_string(text), ctx)
    Several(all) -> texts(ctx, all)
    Address(host:, port:) ->
      host.object(ctx, [#("host", mk_string(host)), #("port", mk_int(port))])
  }
}

fn done(made: #(JsVal, Context(host))) {
  #(Ok(made.0), made.1)
}

fn texts(ctx: Context(host), texts: List(String)) -> #(JsVal, Context(host)) {
  host.array(ctx, list.map(texts, mk_string))
}

fn arrays(ctx, items, make) {
  done(array_of(ctx, items, make))
}

fn array_of(
  ctx: Context(host),
  items: List(a),
  make: fn(Context(host), a) -> #(JsVal, Context(host)),
) -> #(JsVal, Context(host)) {
  let #(ctx, made) =
    list.map_fold(items, ctx, fn(ctx, item) {
      let #(value, ctx) = make(ctx, item)
      #(ctx, value)
    })
  host.array(ctx, made)
}
