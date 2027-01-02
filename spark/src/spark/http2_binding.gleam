import arc/host.{type Context, type HostMethod, HostMethod}
import arc/rt/types.{type JsVal, mk_int, mk_string, mk_undefined}
import gleam/bit_array
import gleam/bool
import gleam/list
import gleam/option.{None, Some}
import gleam/result
import spark/builtin.{type Builtin, Builtin}
import spark/http2/hpack.{type Header, Header}
import spark/http2/session.{type Session, Settings}
import spark/js
import spark/natives.{bytes, text, whole}

type Encoding {
  Latin1
}

@external(erlang, "spark_buffer_ffi", "decode")
fn decode(bytes: BitArray, encoding: Encoding) -> String

@external(erlang, "spark_buffer_ffi", "encode")
fn encode(text: String, encoding: Encoding, max: Int) -> BitArray

/// node's http2 binding: sessions, and the streams in them
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:http2",
    source: js.http2_binding,
    natives: fn(_io) { natives(host.new_brand()) },
    dependencies: [
      "spark:loop", "spark:internal", "spark:handles", "node:buffer",
      "node:process", "node:timers",
    ],
    optional: [],
    exports: [],
    globals: [],
  )
}

// each takes a session first and gives what became of it, with an answer if
// it has one
fn natives(brand: host.Brand(Session)) -> List(HostMethod(host)) {
  let on = fn(name, run) { on(brand, name, run) }
  [
    HostMethod("create", 11, fn(ctx, args, _this) {
      use numbers, ctx <- numbers(ctx, args)
      let assert [
        server,
        table_size,
        max_reserved,
        max_header_block,
        peer_max_streams,
        lax_spaces,
        padding,
        max_settings,
        burst,
        rate,
        window,
      ] = numbers
      let options =
        session.Options(
          server: server == 1,
          table_size:,
          max_reserved:,
          max_header_block:,
          peer_max_streams:,
          lax_spaces: lax_spaces == 1,
          padding: case padding {
            0 -> session.NoPadding
            1 -> session.Aligned
            _ -> session.MaxPadding
          },
          max_settings:,
          resets: #(burst, rate),
        )
      let session = session.new(options)
      let session =
        session.set_window(session, window) |> result.unwrap(session)
      let #(object, ctx) = keep(ctx, brand, session)
      #(Ok(object), ctx)
    }),
    // what came in, and the time in seconds
    on("receive", fn(ctx, args, session) {
      use data, ctx <- bytes(ctx, args, 1)
      use now, ctx <- whole(ctx, args, 2)
      done(ctx, brand, session.receive(session, data, now))
    }),
    on("next", fn(ctx, _args, session) {
      let #(event, session) = session.next(session)
      let #(parts, ctx) = came(ctx, event)
      reply(ctx, brand, session, parts)
    }),
    // how many headers it takes and of how many bytes, or -1 for none
    on("answer", fn(ctx, args, session) {
      use headers, ctx <- whole(ctx, args, 1)
      use bytes, ctx <- whole(ctx, args, 2)
      let answer = case headers < 0 {
        True -> session.Refuse
        False -> session.Accept(headers:, bytes:)
      }
      done(ctx, brand, session.answer(session, answer))
    }),
    on("send", fn(ctx, _args, session) {
      let #(event, session) = session.send(session)
      let #(parts, ctx) = went(ctx, event)
      reply(ctx, brand, session, parts)
    }),
    on("wants", fn(ctx, _args, session) {
      let wants = [session.wants_read(session), session.wants_write(session)]
      let #(array, ctx) = host.array(ctx, list.map(wants, types.mk_bool))
      #(Ok(array), ctx)
    }),
    on("request", fn(ctx, args, session) {
      use headers, ctx <- headers(ctx, args, 1)
      use body, ctx <- flag(ctx, args, 2)
      use trailers, ctx <- flag(ctx, args, 3)
      session.request(session, headers, body, trailers)
      |> opened(ctx, brand, session, _)
    }),
    on("promise", fn(ctx, args, session) {
      use id, ctx <- whole(ctx, args, 1)
      use headers, ctx <- headers(ctx, args, 2)
      use body, ctx <- flag(ctx, args, 3)
      session.promise(session, id, headers, body)
      |> opened(ctx, brand, session, _)
    }),
    on("respond", fn(ctx, args, session) {
      use id, ctx <- whole(ctx, args, 1)
      use headers, ctx <- headers(ctx, args, 2)
      use body, ctx <- flag(ctx, args, 3)
      use trailers, ctx <- flag(ctx, args, 4)
      session.respond(session, id, headers, body, trailers)
      |> tried(ctx, brand, session, _)
    }),
    on("inform", fn(ctx, args, session) {
      use id, ctx <- whole(ctx, args, 1)
      use headers, ctx <- headers(ctx, args, 2)
      session.inform(session, id, headers) |> tried(ctx, brand, session, _)
    }),
    on("trail", fn(ctx, args, session) {
      use id, ctx <- whole(ctx, args, 1)
      use headers, ctx <- headers(ctx, args, 2)
      session.trail(session, id, headers) |> tried(ctx, brand, session, _)
    }),
    // a stream's bytes, and the number that says when they are gone
    on("write", fn(ctx, args, session) {
      use id, ctx <- whole(ctx, args, 1)
      use data, ctx <- bytes(ctx, args, 2)
      use number, ctx <- whole(ctx, args, 3)
      done(ctx, brand, session.write(session, id, data, number))
    }),
    on("end", fn(ctx, args, session) {
      use id, ctx <- whole(ctx, args, 1)
      done(ctx, brand, session.end_body(session, id))
    }),
    on("hold", fn(ctx, args, session) {
      use id, ctx <- whole(ctx, args, 1)
      done(ctx, brand, session.hold_stream(session, id))
    }),
    on("forget", fn(ctx, args, session) {
      use id, ctx <- whole(ctx, args, 1)
      done(ctx, brand, session.forget_stream(session, id))
    }),
    on("consume", fn(ctx, args, session) {
      use id, ctx <- whole(ctx, args, 1)
      use size, ctx <- whole(ctx, args, 2)
      done(ctx, brand, session.consume(session, id, size))
    }),
    on("reset", fn(ctx, args, session) {
      use id, ctx <- whole(ctx, args, 1)
      use code, ctx <- whole(ctx, args, 2)
      done(ctx, brand, session.reset_stream(session, id, code))
    }),
    on("goaway", fn(ctx, args, session) {
      use code, ctx <- whole(ctx, args, 1)
      use last_stream, ctx <- whole(ctx, args, 2)
      use data, ctx <- bytes(ctx, args, 3)
      session.say_goodbye(session, code, last_stream, data)
      |> tried(ctx, brand, session, _)
    }),
    on("finish", fn(ctx, args, session) {
      use code, ctx <- whole(ctx, args, 1)
      done(ctx, brand, session.finish(session, code))
    }),
    on("settings", fn(ctx, args, session) {
      use numbers, ctx <- numbers(ctx, list.drop(args, 1))
      session.change_settings(session, pairs(numbers))
      |> tried(ctx, brand, session, _)
    }),
    on("ping", fn(ctx, args, session) {
      use data, ctx <- bytes(ctx, args, 1)
      done(ctx, brand, session.ping(session, data))
    }),
    on("altsvc", fn(ctx, args, session) {
      use id, ctx <- whole(ctx, args, 1)
      use origin, ctx <- text(ctx, args, 2)
      use value, ctx <- text(ctx, args, 3)
      session.altsvc(session, id, latin1(origin), latin1(value))
      |> tried(ctx, brand, session, _)
    }),
    on("origin", fn(ctx, args, session) {
      use origins, ctx <- natives.texts(ctx, args, 1)
      session.origins(session, list.map(origins, latin1))
      |> tried(ctx, brand, session, _)
    }),
    on("setNextId", fn(ctx, args, session) {
      use id, ctx <- whole(ctx, args, 1)
      session.set_next_id(session, id)
      |> result.replace_error(-1)
      |> tried(ctx, brand, session, _)
    }),
    on("setWindow", fn(ctx, args, session) {
      use size, ctx <- whole(ctx, args, 1)
      session.set_window(session, size) |> tried(ctx, brand, session, _)
    }),
    // how many of a stream's bytes still wait
    on("unsent", fn(ctx, args, session) {
      use id, ctx <- whole(ctx, args, 1)
      #(Ok(mk_int(session.unsent(session, id))), ctx)
    }),
    // in the order of node's buffer of settings
    on("read", fn(ctx, args, session) {
      use remote, ctx <- flag(ctx, args, 1)
      let settings = case remote {
        True -> session.remote(session)
        False -> session.local(session)
      }
      let Settings(
        table_size:,
        push:,
        max_streams:,
        window:,
        frame_size:,
        max_headers:,
        protocols:,
        ..,
      ) = settings
      whole_numbers(ctx, [
        table_size,
        push,
        window,
        frame_size,
        max_streams,
        max_headers,
        protocols,
      ])
    }),
    on("state", fn(ctx, _args, session) {
      whole_numbers(ctx, session.state(session))
    }),
    on("streamState", fn(ctx, args, session) {
      use id, ctx <- whole(ctx, args, 1)
      whole_numbers(ctx, session.stream_state(session, id))
    }),
    HostMethod("packSettings", 0, fn(ctx, args, _this) {
      use numbers, ctx <- numbers(ctx, args)
      let settings = pairs(numbers)
      use <- bool.guard(!session.settings_fit(settings), #(
        Ok(mk_undefined()),
        ctx,
      ))
      let #(buffer, ctx) =
        host.array_buffer(ctx, session.pack_settings(settings))
      #(Ok(buffer), ctx)
    }),
  ]
}

fn on(
  brand: host.Brand(Session),
  name: String,
  run: fn(Context(host), List(JsVal), Session) ->
    #(Result(JsVal, JsVal), Context(host)),
) -> HostMethod(host) {
  use ctx, args, _this <- HostMethod(name, 1)
  let session =
    host.from_agent(ctx.agent, brand) |> host.read_host(host.first_arg(args))
  case session {
    Some(session) -> run(ctx, args, session)
    None -> host.type_error(ctx, "not a session")
  }
}

fn keep(
  ctx: Context(host),
  brand: host.Brand(Session),
  session: Session,
) -> #(JsVal, Context(host)) {
  let #(object, held) =
    host.from_agent(ctx.agent, brand) |> host.alloc_host_object(session, None)
  #(object, host.Context(..ctx, agent: held.agent))
}

fn done(ctx, brand, session) {
  let #(object, ctx) = keep(ctx, brand, session)
  #(Ok(object), ctx)
}

fn reply(ctx, brand, session, parts) {
  let #(object, ctx) = keep(ctx, brand, session)
  let #(array, ctx) = host.array(ctx, [object, ..parts])
  #(Ok(array), ctx)
}

/// the session, and 0 or what went wrong
fn tried(ctx, brand, before, outcome) {
  case outcome {
    Ok(session) -> reply(ctx, brand, session, [mk_int(0)])
    Error(error) -> reply(ctx, brand, before, [mk_int(error)])
  }
}

/// the session, and the new stream's id or what went wrong
fn opened(ctx, brand, before, outcome) {
  case outcome {
    Ok(#(id, session)) -> reply(ctx, brand, session, [mk_int(id)])
    Error(error) -> reply(ctx, brand, before, [mk_int(error)])
  }
}

fn whole_numbers(ctx, numbers) {
  let #(array, ctx) = host.array(ctx, list.map(numbers, mk_int))
  #(Ok(array), ctx)
}

fn numbers(ctx, args, next) {
  case
    list.try_map(args, fn(arg) { option.to_result(natives.number(arg), Nil) })
  {
    Ok(numbers) -> next(numbers, ctx)
    Error(Nil) -> host.type_error(ctx, "expected whole numbers")
  }
}

fn pairs(numbers: List(Int)) -> List(#(Int, Int)) {
  case numbers {
    [id, value, ..rest] -> [#(id, value), ..pairs(rest)]
    _ -> []
  }
}

fn flag(ctx, args, at, next) {
  next(host.arg_at(args, at) == types.mk_bool(True), ctx)
}

/// headers as node joins them: each has a name and a value, which a zero
/// byte ends, and one byte of flags
fn headers(ctx, args, at, next) {
  use joined, ctx <- text(ctx, args, at)
  next(split_headers(latin1(joined)), ctx)
}

fn split_headers(joined: BitArray) -> List(Header) {
  let next = fn(joined) {
    use #(name, rest) <- result.try(until_zero(joined))
    use #(value, rest) <- result.try(until_zero(rest))
    case rest {
      <<flags, rest:bytes>> ->
        Ok(#(Header(name:, value:, secret: flags % 2 == 1), rest))
      _ -> Error(Nil)
    }
  }
  case next(joined) {
    Ok(#(header, rest)) -> [header, ..split_headers(rest)]
    Error(Nil) -> []
  }
}

fn until_zero(bytes: BitArray) -> Result(#(BitArray, BitArray), Nil) {
  case binary_split(bytes, <<0>>) {
    [start, rest] -> Ok(#(start, rest))
    _ -> Error(Nil)
  }
}

@external(erlang, "binary", "split")
fn binary_split(bytes: BitArray, at: BitArray) -> List(BitArray)

fn latin1(text: String) -> BitArray {
  encode(text, Latin1, 1_000_000_000)
}

/// node reads every byte of a header as a character
fn read(bytes: BitArray) -> JsVal {
  mk_string(decode(bytes, Latin1))
}

/// the event's number, as http2_binding.js knows it, and what comes with it
fn came(
  ctx: Context(host),
  event: session.Event,
) -> #(List(JsVal), Context(host)) {
  let plain = fn(numbers) { #(list.map(numbers, mk_int), ctx) }
  case event {
    session.Starved -> plain([0])
    session.Began(stream:, category:) -> plain([1, stream, category])
    session.Headers(stream:, category:, flags:, headers:) -> {
      let all =
        list.flat_map(headers, fn(header) {
          [read(header.name), read(header.value)]
        })
      let secret =
        list.filter(headers, fn(header) { header.secret })
        |> list.map(fn(header) { read(header.name) })
      let #(all, ctx) = host.array(ctx, all)
      let #(secret, ctx) = host.array(ctx, secret)
      let numbers = list.map([2, stream, category, flags], mk_int)
      #(list.append(numbers, [all, secret]), ctx)
    }
    session.Chunk(stream:, data:) -> {
      let #(data, ctx) = host.array_buffer(ctx, data)
      #([mk_int(3), mk_int(stream), data], ctx)
    }
    session.DataFrame(stream:, flags:, size:) -> plain([4, stream, flags, size])
    session.Reset(stream:) -> plain([5, stream])
    session.SettingsCame(ack:, settings:) -> {
      let numbers = list.flat_map(settings, fn(entry) { [entry.0, entry.1] })
      let #(array, ctx) = host.array(ctx, list.map(numbers, mk_int))
      #([mk_int(6), types.mk_bool(ack), array], ctx)
    }
    session.Ping(ack:, data:) -> {
      let #(data, ctx) = host.array_buffer(ctx, data)
      #([mk_int(7), types.mk_bool(ack), data], ctx)
    }
    session.GoawayCame(code:, last_stream:, data:) -> {
      let #(data, ctx) = host.array_buffer(ctx, data)
      #([mk_int(8), mk_int(code), mk_int(last_stream), data], ctx)
    }
    session.Altsvc(stream:, origin:, value:) -> #(
      [mk_int(9), mk_int(stream), read(origin), read(value)],
      ctx,
    )
    session.Origins(origins) -> {
      let #(array, ctx) = host.array(ctx, list.map(origins, read))
      #([mk_int(10), array], ctx)
    }
    session.Closed(stream:, code:) -> plain([11, stream, code])
    session.Invalid(error:) -> plain([12, error])
    session.NoSettings -> plain([13])
    session.Failed(error:) -> plain([14, error])
  }
}

fn went(
  ctx: Context(host),
  event: session.Sending,
) -> #(List(JsVal), Context(host)) {
  let plain = fn(numbers) { #(list.map(numbers, mk_int), ctx) }
  case event {
    session.Bytes(pieces:, written:) -> {
      let sizes = list.map(pieces, bit_array.byte_size)
      let #(data, ctx) = host.array_buffer(ctx, bit_array.concat(pieces))
      let #(written, ctx) = host.array(ctx, list.map(written, mk_int))
      let #(sizes, ctx) = host.array(ctx, list.map(sizes, mk_int))
      #([mk_int(0), data, written, sizes], ctx)
    }
    session.NotSent(stream:, kind:, error:) -> plain([1, stream, kind, error])
    session.Trailers(stream:) -> plain([2, stream])
    session.Wants(stream:) -> plain([3, stream])
    session.Ended(stream:, code:) -> plain([4, stream, code])
    session.GoawaySent -> plain([5])
  }
}
