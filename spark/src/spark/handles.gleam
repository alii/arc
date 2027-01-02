import arc/host.{type HostMethod, HostMethod}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string
import spark/async_hooks
import spark/builtin.{type Builtin, Builtin}
import spark/io.{
  type Address, type BindOption, type ChildStream, type Io, type Setting, Accept,
  Bind, BindDatagram, BufferSize, Command, Configure, Connect, Hangup, Internet,
  Kill, Listen, Local, Lookup, NameOf, NameServers, NamesOf, Offer, OfferTo,
  OnlyV6, ParentChannel, Pass, Random, Receive, ReceiveFrom, ReceivePassed,
  Reset, ReusePort, Run, Same, Send, SendTo, SetRawMode, ShareAddress, Shutdown,
  Spawn, Stderr, Stdout, UnwatchSignal, WaitFor, WatchSignal, WindowSize, Write,
}
import spark/js
import spark/natives.{both, bytes, text, texts, whole}

/// what node:net, node:child_process, node:dgram and node:dns stand on: the
/// sockets, pipes and processes of node's native side, each one made of wants
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:handles",
    source: js.handles,
    natives:,
    dependencies: [
      "spark:loop",
      "spark:internal",
      "spark:errors",
      "spark:dns_packets",
      "node:buffer",
      "node:path",
      "node:timers",
    ],
    optional: ["node:fs", "node:net", "node:process"],
    exports: [],
    globals: [],
  )
}

fn natives(io: Io) -> List(HostMethod(host)) {
  list.flatten([
    async_hooks.context_natives(),
    natives.kind_of(io),
    [
      HostMethod("kill", 2, fn(ctx, args, _this) {
        use pid, ctx <- whole(ctx, args, 0)
        use signal, ctx <- whole(ctx, args, 1)
        io.ask(io, ctx, Kill(pid:, signal:))
      }),
      HostMethod("channel", 0, fn(ctx, _args, _this) {
        io.ask(io, ctx, ParentChannel)
      }),
      HostMethod("nameServers", 0, fn(ctx, _args, _this) {
        io.ask(io, ctx, NameServers)
      }),
      HostMethod("namesOf", 1, fn(ctx, args, _this) {
        use address, ctx <- text(ctx, args, 0)
        io.ask(io, ctx, NamesOf(address:))
      }),
      HostMethod("random", 1, fn(ctx, args, _this) {
        use bytes, ctx <- whole(ctx, args, 0)
        io.ask(io, ctx, Random(bytes:))
      }),
    ],
    both(io, "watchSignal", on_number(WatchSignal)),
    both(io, "unwatchSignal", on_number(UnwatchSignal)),
    both(io, "spawn", fn(ctx, args, next) {
      use command, ctx <- command(ctx, args)
      next(Spawn(command:), ctx)
    }),
    both(io, "run", fn(ctx, args, next) {
      use command, ctx <- command(ctx, args)
      use input, ctx <- bytes(ctx, args, 6)
      use timeout, ctx <- whole(ctx, args, 7)
      use limit, ctx <- whole(ctx, args, 8)
      use kill_signal, ctx <- whole(ctx, args, 9)
      next(Run(command:, input:, timeout:, limit:, kill_signal:), ctx)
    }),
    both(io, "waitFor", on_number(WaitFor)),
    both(io, "bind", fn(ctx, args, next) {
      use at, ctx <- address(ctx, args, 0)
      use flags, ctx <- whole(ctx, args, 2)
      next(Bind(at:, how: bind_options(flags)), ctx)
    }),
    both(io, "listen", fn(ctx, args, next) {
      use fd, ctx <- whole(ctx, args, 0)
      use backlog, ctx <- whole(ctx, args, 1)
      next(Listen(fd:, backlog:), ctx)
    }),
    both(io, "accept", on_number(Accept)),
    both(io, "connect", fn(ctx, args, next) {
      use to, ctx <- address(ctx, args, 0)
      use from, ctx <- whole(ctx, args, 2)
      use timeout, ctx <- whole(ctx, args, 3)
      let from = case from < 0 {
        True -> None
        False -> Some(from)
      }
      next(Connect(from:, to:, timeout:), ctx)
    }),
    both(io, "nameOf", fn(ctx, args, next) {
      use fd, ctx <- whole(ctx, args, 0)
      use peer, ctx <- whole(ctx, args, 1)
      next(NameOf(fd:, peer: peer != 0), ctx)
    }),
    both(io, "print", fn(ctx, args, next) {
      use fd, ctx <- whole(ctx, args, 0)
      use data, ctx <- bytes(ctx, args, 1)
      let stream = case fd {
        2 -> Stderr
        _ -> Stdout
      }
      next(Write(stream:, data:), ctx)
    }),
    both(io, "receive", on_number(Receive)),
    both(io, "offer", fn(ctx, args, next) {
      use fd, ctx <- whole(ctx, args, 0)
      use data, ctx <- bytes(ctx, args, 1)
      next(Offer(fd:, data:), ctx)
    }),
    both(io, "send", fn(ctx, args, next) {
      use fd, ctx <- whole(ctx, args, 0)
      use data, ctx <- bytes(ctx, args, 1)
      next(Send(fd:, data:), ctx)
    }),
    both(io, "pass", fn(ctx, args, next) {
      use fd, ctx <- whole(ctx, args, 0)
      use data, ctx <- bytes(ctx, args, 1)
      use socket, ctx <- whole(ctx, args, 2)
      use timeout, ctx <- whole(ctx, args, 3)
      next(Pass(fd:, data:, socket:, timeout:), ctx)
    }),
    both(io, "receivePassed", on_number(ReceivePassed)),
    both(io, "shutdown", on_number(Shutdown)),
    both(io, "reset", on_number(Reset)),
    both(io, "configure", fn(ctx, args, next) {
      use fd, ctx <- whole(ctx, args, 0)
      use name, ctx <- text(ctx, args, 1)
      use words, ctx <- texts(ctx, args, 2)
      let numbers = list.filter_map(words, int.parse)
      case setting(name, words, numbers) {
        Some(setting) -> next(Configure(fd:, setting:), ctx)
        None -> host.type_error(ctx, "no such setting")
      }
    }),
    both(io, "bufferSize", fn(ctx, args, next) {
      use fd, ctx <- whole(ctx, args, 0)
      use receiving, ctx <- whole(ctx, args, 1)
      next(BufferSize(fd:, receiving: receiving != 0), ctx)
    }),
    both(io, "windowSize", on_number(WindowSize)),
    both(io, "setRawMode", fn(ctx, args, next) {
      use fd, ctx <- whole(ctx, args, 0)
      use raw, ctx <- whole(ctx, args, 1)
      next(SetRawMode(fd:, raw: raw != 0), ctx)
    }),
    both(io, "hangup", on_number(Hangup)),
    both(io, "bindDatagram", fn(ctx, args, next) {
      use at, ctx <- address(ctx, args, 0)
      use flags, ctx <- whole(ctx, args, 2)
      next(BindDatagram(at:, how: bind_options(flags)), ctx)
    }),
    both(io, "sendTo", fn(ctx, args, next) {
      use to, ctx <- address(ctx, args, 0)
      use fd, ctx <- whole(ctx, args, 2)
      use data, ctx <- bytes(ctx, args, 3)
      next(SendTo(fd:, data:, to:), ctx)
    }),
    both(io, "offerTo", fn(ctx, args, next) {
      use to, ctx <- address(ctx, args, 0)
      use fd, ctx <- whole(ctx, args, 2)
      use data, ctx <- bytes(ctx, args, 3)
      next(OfferTo(fd:, data:, to:), ctx)
    }),
    both(io, "receiveFrom", on_number(ReceiveFrom)),
    both(io, "lookup", fn(ctx, args, next) {
      use host, ctx <- text(ctx, args, 0)
      use family, ctx <- whole(ctx, args, 1)
      next(Lookup(host:, family:), ctx)
    }),
  ])
}

fn on_number(want: fn(Int) -> io.Want) {
  fn(ctx, args, next: natives.Next(host)) {
    use number, ctx <- whole(ctx, args, 0)
    next(want(number), ctx)
  }
}

fn setting(
  name: String,
  words: List(String),
  numbers: List(Int),
) -> Option(Setting) {
  case name, words, numbers {
    "noDelay", _, [on] -> Some(io.NoDelay(on: on != 0))
    "keepAlive", _, [on, after, every, times] ->
      Some(io.KeepAlive(on: on != 0, after:, every:, times:))
    "ttl", _, [hops] -> Some(io.TimeToLive(hops:))
    "multicastTTL", _, [hops] -> Some(io.MulticastTimeToLive(hops:))
    "broadcast", _, [on] -> Some(io.Broadcast(on: on != 0))
    "multicastLoopback", _, [on] -> Some(io.MulticastLoopback(on: on != 0))
    "sendBuffer", _, [bytes] -> Some(io.SendBuffer(bytes:))
    "receiveBuffer", _, [bytes] -> Some(io.ReceiveBuffer(bytes:))
    "multicastInterface", [address], _ -> Some(io.MulticastInterface(address:))
    "join", [group, interface, source], _ ->
      Some(io.JoinGroup(group:, interface:, source:))
    "leave", [group, interface, source], _ ->
      Some(io.LeaveGroup(group:, interface:, source:))
    _, _, _ -> None
  }
}

// from libuv's numbers for datagram sockets
fn bind_options(flags: Int) -> List(BindOption) {
  [#(1, OnlyV6), #(4, ShareAddress), #(8, ReusePort)]
  |> list.filter(fn(option) { int.bitwise_and(flags, option.0) != 0 })
  |> list.map(fn(option) { option.1 })
}

// a host and its port, or a path and -1
fn address(ctx, args, at: Int, next: fn(Address, _) -> _) {
  use host, ctx <- text(ctx, args, at)
  use port, ctx <- whole(ctx, args, at + 1)
  let address = case port < 0 {
    True -> Local(path: host)
    False -> Internet(host:, port:)
  }
  next(address, ctx)
}

// a file, its arguments, its environment as NAME=value, a folder, a word for
// each of its streams, and the name it is called by
fn command(ctx, args, next) {
  use file, ctx <- text(ctx, args, 0)
  use called, ctx <- text(ctx, args, 5)
  use arguments, ctx <- texts(ctx, args, 1)
  use pairs, ctx <- texts(ctx, args, 2)
  use cwd, ctx <- text(ctx, args, 3)
  use stdio, ctx <- texts(ctx, args, 4)
  let env =
    list.map(pairs, fn(pair) {
      string.split_once(pair, "=") |> result.unwrap(#(pair, ""))
    })
  let stdio = list.map(stdio, child_stream)
  next(Command(file:, called:, args: arguments, env:, cwd:, stdio:), ctx)
}

fn child_stream(word: String) -> ChildStream {
  case word, int.parse(word) {
    _, Ok(fd) -> Same(fd:)
    "pipe", _ -> io.Piped
    "channel", _ -> io.Channel
    _, _ -> io.Nothing
  }
}
