import arc/host.{type Context, type HostMethod, HostMethod}
import arc/rt/types.{type JsVal, mk_bool, mk_int, mk_string, mk_undefined}
import gleam/bit_array
import gleam/int
import gleam/list
import gleam/option.{None, Some}
import spark/builtin.{type Builtin, Builtin}
import spark/http_parser.{type Event, type Parser} as parser
import spark/js
import spark/natives.{bytes, whole}

type Encoding {
  Latin1
}

@external(erlang, "spark_buffer_ffi", "decode")
fn decode(bytes: BitArray, encoding: Encoding) -> String

/// node's http_parser binding, which reads the messages of node:http
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:http_parser",
    source: js.http_parser,
    natives: fn(_io) { natives(host.new_brand()) },
    dependencies: [
      "spark:loop", "spark:internal", "spark:handles", "node:buffer",
      "node:process",
    ],
    optional: [],
    exports: [],
    globals: [],
  )
}

fn natives(brand: host.Brand(Parser)) -> List(HostMethod(host)) {
  [
    // whether it reads requests, what it lets pass and the most bytes of
    // headers
    HostMethod("create", 3, fn(ctx, args, _this) {
      let kind = case host.arg_at(args, 0) == mk_bool(True) {
        True -> parser.Request
        False -> parser.Response
      }
      use lenient, ctx <- whole(ctx, args, 1)
      use max_size, ctx <- whole(ctx, args, 2)
      let #(object, ctx) = keep(ctx, brand, parser.new(kind, lenient, max_size))
      #(Ok(object), ctx)
    }),
    // a parser, the bytes, how many of them it has read and how many headers
    // there can be, times two, 0 for any number or -1 to be asked. Gives the parser as it is then, how many bytes
    // it has read then, and what it found
    HostMethod("next", 4, fn(ctx, args, _this) {
      use parser, ctx <- held(ctx, brand, args)
      use data, ctx <- bytes(ctx, args, 1)
      use at, ctx <- whole(ctx, args, 2)
      use max_pairs, ctx <- whole(ctx, args, 3)
      let size = bit_array.byte_size(data)
      let unread = case data {
        <<_:bytes-size(at), rest:bytes>> -> rest
        _ -> <<>>
      }
      let #(event, parser, rest) = parser.next(parser, unread, max_pairs)
      let at = int.max(at, size - bit_array.byte_size(rest))
      reply(ctx, brand, parser, at, event)
    }),
    // the stream is over
    HostMethod("finish", 1, fn(ctx, args, _this) {
      use parser, ctx <- held(ctx, brand, args)
      let #(event, parser) = parser.finish(parser)
      reply(ctx, brand, parser, 0, event)
    }),
    // what the headers' receiver said: 0, 1 if there's no body, 2 if what
    // follows isn't http
    HostMethod("answer", 2, fn(ctx, args, _this) {
      use parser, ctx <- held(ctx, brand, args)
      use answer, ctx <- whole(ctx, args, 1)
      let answer = case answer {
        1 -> parser.NoBody
        2 -> parser.Upgrade
        _ -> parser.ReadBody
      }
      let #(object, ctx) = keep(ctx, brand, parser.answer(parser, answer))
      #(Ok(object), ctx)
    }),
    HostMethod("methods", 0, fn(ctx, _args, _this) {
      let #(names, ctx) =
        list.sort(parser.methods, fn(a, b) { int.compare(a.1, b.1) })
        |> list.map(fn(method) { mk_string(method.0) })
        |> host.array(ctx, _)
      #(Ok(names), ctx)
    }),
  ]
}

fn keep(
  ctx: Context(host),
  brand: host.Brand(Parser),
  parser: Parser,
) -> #(JsVal, Context(host)) {
  let #(object, held) =
    host.from_agent(ctx.agent, brand) |> host.alloc_host_object(parser, None)
  #(object, host.Context(..ctx, agent: held.agent))
}

fn held(ctx: Context(host), brand: host.Brand(Parser), args, next) {
  let parser =
    host.from_agent(ctx.agent, brand) |> host.read_host(host.first_arg(args))
  case parser {
    Some(parser) -> next(parser, ctx)
    None -> host.type_error(ctx, "not a parser")
  }
}

fn reply(
  ctx: Context(host),
  brand: host.Brand(Parser),
  parser: Parser,
  at: Int,
  event: Event,
) -> #(Result(JsVal, JsVal), Context(host)) {
  let #(object, ctx) = keep(ctx, brand, parser)
  let #(parts, ctx) = parts(ctx, event)
  let #(array, ctx) = host.array(ctx, [object, mk_int(at), ..parts])
  #(Ok(array), ctx)
}

// the event's number, as http_parser.js knows it, and what comes with it
fn parts(ctx: Context(host), event: Event) -> #(List(JsVal), Context(host)) {
  case event {
    parser.Hungry -> #([mk_int(0)], ctx)
    parser.MessageBegan -> #([mk_int(1)], ctx)
    parser.MoreHeaders(headers:, url:) -> {
      let #(headers, ctx) = host.array(ctx, list.map(headers, text))
      #([mk_int(2), headers, text(url)], ctx)
    }
    parser.HeadersEnded(head:) -> {
      let #(headers, ctx) = case head.headers {
        None -> #(mk_undefined(), ctx)
        Some(headers) -> host.array(ctx, list.map(headers, text))
      }
      #(
        [
          mk_int(3),
          mk_int(head.major),
          mk_int(head.minor),
          headers,
          mk_int(head.method),
          option.map(head.url, text) |> option.unwrap(mk_undefined()),
          mk_int(head.status),
          text(head.message),
          mk_bool(head.upgrade),
          mk_bool(head.keep_alive),
        ],
        ctx,
      )
    }
    // the last of the bytes just read
    parser.Body(data:) -> #([mk_int(4), mk_int(bit_array.byte_size(data))], ctx)
    parser.MessageEnded -> #([mk_int(5)], ctx)
    parser.Upgraded -> #([mk_int(6)], ctx)
    parser.LimitWanted -> #([mk_int(7)], ctx)
    parser.Failed(code:, reason:) -> #(
      [mk_int(8), mk_string(code), mk_string(reason)],
      ctx,
    )
  }
}

// node reads every byte of a header as a character
fn text(bytes: BitArray) -> JsVal {
  mk_string(decode(bytes, Latin1))
}
