//// what builtins share for making natives that ask the embedder for something

import arc/host.{type Context, type HostMethod, HostMethod}
import arc/rt/realm as rt_realm
import arc/rt/types.{
  type Agent, type Handle, type JsVal, JFloat, JInt, KNum, classify,
}
import arc/rt/val as rt_val
import gleam/float
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/string
import spark/io.{type Io, type Want, KindOf}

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

/// asks what a file descriptor is open on
pub fn kind_of(io: Io) -> List(HostMethod(host)) {
  [
    HostMethod("kindOf", 1, fn(ctx, args, _this) {
      use fd, ctx <- whole(ctx, args, 0)
      io.ask(io, ctx, KindOf(fd:))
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

/// a realm, which js knows by an object that keeps it
pub fn realm(ctx, args, at: Int, next) {
  case rt_val.handle_of(host.arg_at(args, at)) {
    Some(realm) -> next(realm, ctx)
    None -> host.type_error(ctx, "expected a realm")
  }
}

pub fn in_realm(
  ctx: Context(host),
  realm: Handle,
  body: fn(Agent) -> #(a, Agent),
) -> #(a, Context(host)) {
  let #(result, agent) = rt_realm.with_realm(ctx.agent, realm, body)
  #(result, host.Context(..ctx, agent:))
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

/// a list of strings, which the js joins with a zero byte after each. None of
/// what an operating system takes can hold one
pub fn texts(ctx, args, at: Int, next) {
  use joined, ctx <- text(ctx, args, at)
  next(ended(joined), ctx)
}

/// the strings that each end in a zero byte here
pub fn ended(joined: String) -> List(String) {
  let pieces = string.split(joined, "\u{0}")
  list.take(pieces, list.length(pieces) - 1)
}
