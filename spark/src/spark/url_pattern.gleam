import arc/host.{type Context, HostMethod}
import arc/rt/types.{
  type JsVal, KBool, KStr, classify, mk_bool, mk_string, mk_undefined,
}
import gleam/dict.{type Dict}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import spark/builtin.{type Builtin, Builtin}
import spark/js

// the names double as the atoms the erlang side matches on
type Part {
  BaseUrl
  Hash
  Hostname
  Password
  Pathname
  Port
  Protocol
  Search
  Username
}

// the javascript has an array with one text for each, in this order
const parts = [
  #("hash", Hash),
  #("hostname", Hostname),
  #("password", Password),
  #("pathname", Pathname),
  #("port", Port),
  #("protocol", Protocol),
  #("search", Search),
  #("username", Username),
]

type Matcher {
  Anything
  Text(String)
  Regexp(String)
}

@external(erlang, "spark_url_pattern_ffi", "protocol")
fn protocol(pattern: String) -> Result(String, Nil)

@external(erlang, "spark_url_pattern_ffi", "split")
fn split(pattern: String, special: Bool) -> Dict(Part, String)

@external(erlang, "spark_url_pattern_ffi", "fill")
fn fill(given: Dict(Part, String)) -> Result(Dict(Part, String), Nil)

@external(erlang, "spark_url_pattern_ffi", "read_parts")
fn read_parts(given: Dict(Part, String)) -> Result(Dict(Part, String), Nil)

@external(erlang, "spark_url_pattern_ffi", "read_url")
fn read_url(
  url: String,
  base: Option(String),
) -> Result(Dict(Part, String), Nil)

@external(erlang, "spark_url_pattern_ffi", "compile")
fn compile(
  part: Part,
  pattern: String,
  special: Bool,
  ignore_case: Bool,
) -> Result(#(String, Matcher, List(String), Bool), Nil)

type Reply(host) =
  #(Result(JsVal, JsVal), Context(host))

fn is_true(args: List(JsVal), index: Int) -> Bool {
  classify(host.arg_at(args, index)) == KBool(True)
}

// takes the base url, then a text or undefined for each part
fn given(values: List(JsVal)) -> Dict(Part, String) {
  let names = [BaseUrl, ..list.map(parts, fn(named) { named.1 })]
  use given, #(part, value) <- list.fold(list.zip(names, values), dict.new())
  case classify(value) {
    KStr(text) -> dict.insert(given, part, text)
    _ -> given
  }
}

fn parts_reply(ctx: Context(host), texts: Dict(Part, String)) -> Reply(host) {
  let #(values, ctx) =
    host.array(
      ctx,
      list.map(parts, fn(named) {
        dict.get(texts, named.1)
        |> result.map(mk_string)
        |> result.unwrap(mk_undefined())
      }),
    )
  #(Ok(values), ctx)
}

// undefined for what isn't valid
fn reply(
  ctx: Context(host),
  read: Result(a, Nil),
  with: fn(Context(host), a) -> Reply(host),
) -> Reply(host) {
  case read {
    Ok(value) -> with(ctx, value)
    Error(Nil) -> #(Ok(mk_undefined()), ctx)
  }
}

/// URLPattern as a global. What a pattern means and how its urls are read is
/// native, and the javascript matches with the regular expressions this gives it
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:url_pattern",
    source: js.url_pattern,
    natives: fn(_io) {
      [
        HostMethod("protocol", 1, fn(ctx, args, _this) {
          use pattern, ctx <- host.validate_string(
            ctx,
            host.first_arg(args),
            "pattern",
          )
          use ctx, protocol <- reply(ctx, protocol(pattern))
          #(Ok(mk_string(protocol)), ctx)
        }),
        HostMethod("split", 2, fn(ctx, args, _this) {
          use pattern, ctx <- host.validate_string(
            ctx,
            host.first_arg(args),
            "pattern",
          )
          parts_reply(ctx, split(pattern, is_true(args, 1)))
        }),
        HostMethod("fill", 9, fn(ctx, args, _this) {
          reply(ctx, fill(given(args)), parts_reply)
        }),
        HostMethod("readParts", 9, fn(ctx, args, _this) {
          reply(ctx, read_parts(given(args)), parts_reply)
        }),
        HostMethod("readUrl", 2, fn(ctx, args, _this) {
          use url, ctx <- host.validate_string(ctx, host.first_arg(args), "url")
          let base = case classify(host.arg_at(args, 1)) {
            KStr(base) -> Some(base)
            _ -> None
          }
          reply(ctx, read_url(url, base), parts_reply)
        }),
        HostMethod("compile", 4, fn(ctx, args, _this) {
          use name, ctx <- host.validate_string(
            ctx,
            host.first_arg(args),
            "name",
          )
          use pattern, ctx <- host.validate_string(
            ctx,
            host.arg_at(args, 1),
            "pattern",
          )
          let compiled = {
            use part <- result.try(list.key_find(parts, name))
            compile(part, pattern, is_true(args, 2), is_true(args, 3))
          }
          use ctx, #(pattern, matcher, names, has_regexp_groups) <- reply(
            ctx,
            compiled,
          )
          let #(names, ctx) = host.array(ctx, list.map(names, mk_string))
          let #(component, ctx) =
            host.object(ctx, [
              #("pattern", mk_string(pattern)),
              #("names", names),
              #("hasRegExpGroups", mk_bool(has_regexp_groups)),
              ..case matcher {
                Anything -> []
                Text(text) -> [#("text", mk_string(text))]
                Regexp(source) -> [#("regexp", mk_string(source))]
              }
            ])
          #(Ok(component), ctx)
        }),
      ]
    },
    dependencies: ["spark:internal"],
    optional: [],
    exports: ["URLPattern"],
    globals: ["URLPattern"],
  )
}
