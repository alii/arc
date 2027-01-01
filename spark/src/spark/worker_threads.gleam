import arc/host.{type Context, HostMethod}
import arc/rt/types.{type JsVal}
import gleam/list
import gleam/option.{None, Some}
import spark/builtin.{type Builtin, Builtin}
import spark/io.{
  AwaitParcel, ClosePort, HandOver, JoinPorts, MakePorts, Parcel, Post,
  StartThread, StopThread, TakeOver, TakeParcel, UseOfThread, WaitForThread,
}
import spark/js
import spark/natives

/// node:worker_threads. Ports that stay within a thread are all js. One that
/// leaves it becomes a port of the host's, which carries the bytes that
/// messages are written as
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:worker_threads",
    source: js.worker_threads,
    natives: fn(io) {
      [
        HostMethod("startThread", 5, fn(ctx, args, _this) {
          use name, ctx <- natives.text(ctx, args, 0)
          use env, ctx <- natives.texts(ctx, args, 1)
          use options, ctx <- natives.texts(ctx, args, 2)
          use limit, ctx <- natives.whole(ctx, args, 3)
          use leaves, ctx <- natives.whole(ctx, args, 4)
          let env = natives.variables(env)
          let leaves_files = leaves == 1
          StartThread(name:, env:, options:, limit:, leaves_files:)
          |> io.ask(io, ctx, _)
        }),
        HostMethod("waitForThread", 1, fn(ctx, args, _this) {
          use id, ctx <- natives.whole(ctx, args, 0)
          io.ask_later(io, ctx, WaitForThread(id:))
        }),
        HostMethod("stopThread", 1, fn(ctx, args, _this) {
          use id, ctx <- natives.whole(ctx, args, 0)
          io.ask(io, ctx, StopThread(id:))
        }),
        HostMethod("useOfThread", 1, fn(ctx, args, _this) {
          use id, ctx <- natives.whole(ctx, args, 0)
          io.ask(io, ctx, UseOfThread(id:))
        }),
        HostMethod("handOver", 1, fn(ctx, args, _this) {
          use fd, ctx <- natives.whole(ctx, args, 0)
          io.ask(io, ctx, HandOver(fd:))
        }),
        HostMethod("takeOver", 1, fn(ctx, args, _this) {
          use handed, ctx <- natives.whole(ctx, args, 0)
          io.ask(io, ctx, TakeOver(handed:))
        }),
        HostMethod("makePorts", 0, fn(ctx, _args, _this) {
          io.ask(io, ctx, MakePorts)
        }),
        HostMethod("joinPorts", 1, fn(ctx, args, _this) {
          use name, ctx <- natives.text(ctx, args, 0)
          io.ask(io, ctx, JoinPorts(name:))
        }),
        // after the bytes come the ports, and then the buffers they share
        HostMethod("post", 2, fn(ctx, args, _this) {
          use port, ctx <- natives.whole(ctx, args, 0)
          use data, ctx <- natives.bytes(ctx, args, 1)
          let #(ctx, ports, memory) = attached(ctx, list.drop(args, 2))
          io.ask(io, ctx, Post(port:, parcel: Parcel(data:, ports:, memory:)))
        }),
        HostMethod("awaitParcel", 1, fn(ctx, args, _this) {
          use port, ctx <- natives.whole(ctx, args, 0)
          io.ask_later(io, ctx, AwaitParcel(port:))
        }),
        HostMethod("takeParcel", 1, fn(ctx, args, _this) {
          use port, ctx <- natives.whole(ctx, args, 0)
          io.ask(io, ctx, TakeParcel(port:))
        }),
        HostMethod("closePort", 1, fn(ctx, args, _this) {
          use port, ctx <- natives.whole(ctx, args, 0)
          io.ask(io, ctx, ClosePort(port:))
        }),
      ]
    },
    dependencies: [
      "spark:loop", "spark:internal", "spark:structured_clone", "spark:serdes",
      "spark:domexception", "spark:dom_events", "node:buffer",
      "node:diagnostics_channel", "node:events", "node:path", "node:stream",
      "node:url", "node:util",
    ],
    optional: ["node:process"],
    exports: [
      "BroadcastChannel",
      "MessageChannel",
      "MessagePort",
      "SHARE_ENV",
      "Worker",
      "getEnvironmentData",
      "isInternalThread",
      "isMainThread",
      "isMarkedAsUntransferable",
      "locks",
      "markAsUncloneable",
      "markAsUntransferable",
      "moveMessagePortToContext",
      "parentPort",
      "postMessageToThread",
      "receiveMessageOnPort",
      "resourceLimits",
      "setEnvironmentData",
      "threadId",
      "threadName",
      "workerData",
    ],
    globals: ["BroadcastChannel", "MessageChannel", "MessagePort"],
  )
}

fn attached(
  ctx: Context(host),
  values: List(JsVal),
) -> #(Context(host), List(Int), List(host.SharedMemory)) {
  use #(ctx, ports, memory), value <- list.fold_right(values, #(ctx, [], []))
  case natives.number(value) {
    Some(port) -> #(ctx, [port, ..ports], memory)
    None ->
      case host.shared_memory(ctx, value) {
        #(Some(block), ctx) -> #(ctx, ports, [block, ..memory])
        #(None, ctx) -> #(ctx, ports, memory)
      }
  }
}
