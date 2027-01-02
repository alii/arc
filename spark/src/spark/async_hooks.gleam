import arc/host.{type HostMethod, HostMethod}
import arc/rt/types.{
  type PromiseEvent, PromiseAfter, PromiseBefore, PromiseMade, PromiseSettled,
  mk_int, mk_undefined,
}
import gleam/option.{None, Some}
import spark/builtin.{type Builtin, Builtin}
import spark/js

pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:async_hooks",
    source: js.async_hooks,
    natives: fn(_io) { [] },
    dependencies: ["spark:internal"],
    optional: [],
    exports: [
      "AsyncLocalStorage", "AsyncResource", "createHook", "executionAsyncId",
      "triggerAsyncId", "executionAsyncResource", "asyncWrapProviders",
    ],
    globals: [],
  )
}

/// getContext and setContext read and swap the engine's async context
pub fn context_natives() -> List(HostMethod(host)) {
  [
    HostMethod("getContext", 0, fn(ctx, _args, _this) {
      #(Ok(host.async_context(ctx)), ctx)
    }),
    HostMethod("setContext", 1, fn(ctx, args, _this) {
      let #(previous, ctx) = host.swap_async_context(ctx, host.first_arg(args))
      #(Ok(previous), ctx)
    }),
  ]
}

pub fn hook_natives() -> List(HostMethod(host)) {
  [
    // a function that hears of what happens to promises, or undefined
    HostMethod("watchPromises", 1, fn(ctx, args, _this) {
      let listener = host.first_arg(args)
      let hook = case listener == mk_undefined() {
        True -> None
        False ->
          Some(fn(ctx, event, promise, parent) {
            let args = [mk_int(event_number(event)), promise, parent]
            host.call(ctx, listener, mk_undefined(), args)
          })
      }
      #(Ok(mk_undefined()), host.watch_promises(ctx, hook))
    }),
    // a promise, what to call once it's fulfilled and once it's rejected, and
    // what gets an error that those throw
    HostMethod("whenSettled", 4, fn(ctx, args, _this) {
      let arg = host.arg_at(args, _)
      let ctx = host.when_settled(ctx, arg(0), arg(1), arg(2), arg(3))
      #(Ok(mk_undefined()), ctx)
    }),
    HostMethod("enqueueMicrotask", 1, fn(ctx, args, _this) {
      let ctx = host.queue_microtask(ctx, host.first_arg(args))
      #(Ok(mk_undefined()), ctx)
    }),
  ]
}

// as node's internal/promise_hooks orders them
fn event_number(event: PromiseEvent) -> Int {
  case event {
    PromiseMade -> 0
    PromiseBefore -> 1
    PromiseAfter -> 2
    PromiseSettled -> 3
  }
}
