import arc/host.{type Context, HostMethod}
import arc/rt/types.{type JsVal}
import gleam/option.{None, Some}
import spark/builtin.{type Builtin, Builtin}
import spark/io.{type Io, DropBody, Fetch, ReadBody}
import spark/js

/// the web's fetch, with Headers, Request and Response, each a global. The
/// embedder owns the network. A request is a Fetch want, answered with the
/// status and headers, and the body then comes one ReadBody want at a time,
/// so a body that never ends costs nothing extra. The javascript handles
/// redirects, aborting and unpacking bodies. FormData is here too, sent and
/// read as multipart/form-data
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:fetch",
    source: js.fetch,
    natives: fn(io: Io) {
      [
        // id, method, url, body or undefined, then name, value, name, value, ...
        HostMethod("fetchLater", 4, fn(ctx, args, _this) {
          use id, ctx <- request_id(ctx, args)
          case args {
            [_id, method, url, body, ..headers] -> {
              use method, ctx <- host.validate_string(ctx, method, "method")
              use url, ctx <- host.validate_string(ctx, url, "url")
              let body = case host.bytes(ctx, body) {
                Some(bytes) -> bytes
                None -> <<>>
              }
              io.ask_later(
                io,
                ctx,
                Fetch(id:, method:, url:, headers: pairs(headers), body:),
              )
            }
            _ ->
              host.type_error(
                ctx,
                "fetchLater takes an id, a method, a url and a body",
              )
          }
        }),
        HostMethod("readBodyLater", 1, fn(ctx, args, _this) {
          use id, ctx <- request_id(ctx, args)
          io.ask_later(io, ctx, ReadBody(id:))
        }),
        HostMethod("dropBody", 1, fn(ctx, args, _this) {
          use id, ctx <- request_id(ctx, args)
          io.ask_later(io, ctx, DropBody(id:))
        }),
      ]
    },
    dependencies: [
      "spark:internal", "spark:errors", "spark:dom_events", "spark:encoding",
      "spark:blob", "node:buffer", "node:url", "node:stream", "node:stream/web",
    ],
    // for a request's integrity and a response's content-encoding
    optional: ["node:crypto", "node:zlib"],
    exports: ["fetch", "Headers", "Request", "Response", "FormData"],
    globals: ["fetch", "Headers", "Request", "Response", "FormData"],
  )
}

fn request_id(ctx: Context(host), args: List(JsVal), next) {
  case types.classify(host.first_arg(args)) {
    types.KNum(types.JInt(id)) -> next(id, ctx)
    _ -> host.type_error(ctx, "expected the number of a request")
  }
}

// pairs up name, value, name, value, ..., skipping pairs that aren't strings
fn pairs(flat: List(JsVal)) -> List(#(String, String)) {
  case flat {
    [name, value, ..rest] ->
      case types.classify(name), types.classify(value) {
        types.KStr(name), types.KStr(value) -> [#(name, value), ..pairs(rest)]
        _, _ -> pairs(rest)
      }
    _ -> []
  }
}
