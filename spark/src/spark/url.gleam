import arc/host.{type Context, HostMethod}
import arc/rt/types.{
  type JsVal, JInt, KNum, KStr, KUndef, classify, mk_bool, mk_int, mk_string,
  mk_undefined,
}
import gleam/list
import gleam/option.{type Option, None, Some}
import spark/builtin.{type Builtin, Builtin}
import spark/js

// the names double as the atoms the erlang side matches on
type Part {
  Protocol
  Host
  Hostname
  Port
  Username
  Password
  Pathname
  Search
  Hash
  Href
}

@external(erlang, "spark_url_ffi", "parse")
fn parse(
  input: String,
  base: Option(String),
) -> Result(#(String, List(Int)), Nil)

@external(erlang, "spark_url_ffi", "can_parse")
fn can_parse(input: String, base: Option(String)) -> Bool

@external(erlang, "spark_url_ffi", "update")
fn update(
  href: String,
  part: Part,
  value: String,
) -> Result(#(String, List(Int)), Nil)

@external(erlang, "spark_url_ffi", "domain_to_ascii")
fn domain_to_ascii(domain: String) -> String

@external(erlang, "spark_url_ffi", "domain_to_unicode")
fn domain_to_unicode(domain: String) -> String

@external(erlang, "spark_url_ffi", "idna_to_ascii")
fn idna_to_ascii(domain: String) -> String

/// stable, and compares the keys by their bytes
@external(erlang, "lists", "keysort")
fn sort_by_element(
  position: Int,
  pairs: List(#(BitArray, List(JsVal))),
) -> List(#(BitArray, List(JsVal)))

@external(erlang, "spark_url_ffi", "percent_decode_text")
fn percent_decode(text: String) -> BitArray

@external(erlang, "spark_url_ffi", "decode_base64")
fn decode_base64(text: BitArray) -> Result(BitArray, Nil)

type Reply(host) =
  #(Result(JsVal, JsVal), Context(host))

// maps node's setter numbers to the parts they set
fn part_arg(
  ctx: Context(host),
  val: JsVal,
  cont: fn(Part, Context(host)) -> Reply(host),
) -> Reply(host) {
  case classify(val) {
    KNum(JInt(0)) -> cont(Protocol, ctx)
    KNum(JInt(1)) -> cont(Host, ctx)
    KNum(JInt(2)) -> cont(Hostname, ctx)
    KNum(JInt(3)) -> cont(Port, ctx)
    KNum(JInt(4)) -> cont(Username, ctx)
    KNum(JInt(5)) -> cont(Password, ctx)
    KNum(JInt(6)) -> cont(Pathname, ctx)
    KNum(JInt(7)) -> cont(Search, ctx)
    KNum(JInt(8)) -> cont(Hash, ctx)
    KNum(JInt(9)) -> cont(Href, ctx)
    _ -> host.type_error(ctx, "url: not a part of a url")
  }
}

fn base_arg(
  ctx: Context(host),
  val: JsVal,
  cont: fn(Option(String), Context(host)) -> Reply(host),
) -> Reply(host) {
  case classify(val) {
    KStr(base) -> cont(Some(base), ctx)
    KUndef -> cont(None, ctx)
    _ -> host.type_error(ctx, "url: the base is neither a string nor undefined")
  }
}

// replies [href, [positions of its parts]], or undefined if it didn't parse
fn url_reply(
  ctx: Context(host),
  parsed: Result(#(String, List(Int)), Nil),
) -> Reply(host) {
  case parsed {
    Error(Nil) -> #(Ok(mk_undefined()), ctx)
    Ok(#(href, positions)) -> {
      let #(positions, ctx) = host.array(ctx, list.map(positions, mk_int))
      let #(pair, ctx) = host.array(ctx, [mk_string(href), positions])
      #(Ok(pair), ctx)
    }
  }
}

fn bytes_reply(ctx: Context(host), bytes: BitArray) -> Reply(host) {
  let #(buffer, ctx) = host.array_buffer(ctx, bytes)
  #(Ok(buffer), ctx)
}

fn text_native(
  name: String,
  run: fn(String) -> String,
) -> host.HostMethod(host) {
  HostMethod(name, 1, fn(ctx, args, _this) {
    use text, ctx <- host.validate_string(ctx, host.first_arg(args), "domain")
    #(Ok(mk_string(run(text))), ctx)
  })
}

// puts names and values, one after the other, in the order of the names. That
// is by their utf-16 code units, and arc compares strings by whole characters
fn sort_pairs(names_and_values: List(JsVal)) -> List(JsVal) {
  list.sized_chunk(names_and_values, 2)
  |> list.map(fn(pair) {
    case list.map(pair, classify) {
      [KStr(name), ..] -> #(<<name:utf16>>, pair)
      _ -> #(<<>>, pair)
    }
  })
  |> sort_by_element(1, _)
  |> list.flat_map(fn(keyed) { keyed.1 })
}

/// URL and URLSearchParams as globals, and the url module. Parsing is native
/// and follows the whatwg url standard. The classes are node's javascript
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:url",
    source: js.url,
    natives: fn(_io) {
      [
        HostMethod("parse", 2, fn(ctx, args, _this) {
          use input, ctx <- host.validate_string(
            ctx,
            host.first_arg(args),
            "input",
          )
          use base, ctx <- base_arg(ctx, host.arg_at(args, 1))
          url_reply(ctx, parse(input, base))
        }),
        HostMethod("canParse", 2, fn(ctx, args, _this) {
          use input, ctx <- host.validate_string(
            ctx,
            host.first_arg(args),
            "input",
          )
          use base, ctx <- base_arg(ctx, host.arg_at(args, 1))
          #(Ok(mk_bool(can_parse(input, base))), ctx)
        }),
        HostMethod("update", 3, fn(ctx, args, _this) {
          use href, ctx <- host.validate_string(
            ctx,
            host.first_arg(args),
            "href",
          )
          use part, ctx <- part_arg(ctx, host.arg_at(args, 1))
          use value, ctx <- host.validate_string(
            ctx,
            host.arg_at(args, 2),
            "value",
          )
          url_reply(ctx, update(href, part, value))
        }),
        HostMethod("sortPairs", 0, fn(ctx, args, _this) {
          let #(sorted, ctx) = host.array(ctx, sort_pairs(args))
          #(Ok(sorted), ctx)
        }),
        text_native("domainToASCII", domain_to_ascii),
        text_native("domainToUnicode", domain_to_unicode),
        text_native("toASCII", idna_to_ascii),
        HostMethod("percentDecode", 1, fn(ctx, args, _this) {
          use text, ctx <- host.validate_string(
            ctx,
            host.first_arg(args),
            "text",
          )
          bytes_reply(ctx, percent_decode(text))
        }),
        // undefined if it isn't base64
        HostMethod("percentDecodeBase64", 1, fn(ctx, args, _this) {
          use text, ctx <- host.validate_string(
            ctx,
            host.first_arg(args),
            "text",
          )
          case percent_decode(text) |> decode_base64 {
            Ok(bytes) -> bytes_reply(ctx, bytes)
            Error(Nil) -> #(Ok(mk_undefined()), ctx)
          }
        }),
      ]
    },
    dependencies: [
      "spark:errors", "spark:internal", "node:path", "node:buffer",
      "node:querystring", "spark:querystring", "node:process",
      "spark:url_pattern",
    ],
    optional: [],
    exports: [
      "URL", "URLPattern", "URLSearchParams", "Url", "domainToASCII",
      "domainToUnicode", "fileURLToPath", "fileURLToPathBuffer", "format",
      "parse", "pathToFileURL", "resolve", "resolveObject", "urlToHttpOptions",
    ],
    globals: ["URL", "URLSearchParams"],
  )
}
