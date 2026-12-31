//// what builtins share for making natives that ask the embedder for something

import arc/host.{type Context, type HostMethod, HostMethod}
import arc/rt/types.{type JsVal, JFloat, JInt, KNum, classify}
import gleam/float
import gleam/option.{type Option, None, Some}
import spark/io.{type Io, type Want}

pub type Next(host) =
  fn(Want, Context(host)) -> #(Result(JsVal, JsVal), Context(host))

/// one native that asks and waits, and one named with Later that asks and
/// returns a promise
pub fn both(
  io: Io,
  name: String,
  read: fn(Context(host), List(JsVal), Next(host)) ->
    #(Result(JsVal, JsVal), Context(host)),
) -> List(HostMethod(host)) {
  [
    HostMethod(name, 0, fn(ctx, args, _this) {
      use want, ctx <- read(ctx, args)
      io.ask(io, ctx, want)
    }),
    HostMethod(name <> "Later", 0, fn(ctx, args, _this) {
      use want, ctx <- read(ctx, args)
      io.ask_later(io, ctx, want)
    }),
  ]
}

pub fn whole(ctx, args, at: Int, next) {
  case number(host.arg_at(args, at)) {
    Some(n) -> next(n, ctx)
    None -> host.type_error(ctx, "expected a whole number")
  }
}

pub fn number(value: JsVal) -> Option(Int) {
  case classify(value) {
    KNum(JInt(n)) -> Some(n)
    KNum(JFloat(n)) -> Some(float.truncate(n))
    _ -> None
  }
}

pub fn text(ctx, args, at: Int, next) {
  host.validate_string(ctx, host.arg_at(args, at), "text", next)
}

pub fn bytes(ctx, args, at: Int, next) {
  case host.bytes(ctx, host.arg_at(args, at)) {
    Some(data) -> next(data, ctx)
    None -> host.type_error(ctx, "expected bytes")
  }
}
