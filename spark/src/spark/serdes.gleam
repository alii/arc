import arc/host.{
  type Context, type HostMethod, type HostViews, FromV8, HostMethod, NoViews,
  NumberedViews, V8Bytes,
}
import arc/rt/types.{type JsVal, mk_int, mk_undefined}
import arc/rt/val as rt_val
import gleam/list
import gleam/option.{type Option, None, Some}
import spark/builtin.{type Builtin, Builtin}
import spark/inspect_natives
import spark/js

/// v8's format for values as bytes, behind node:v8 and the messages between child
/// processes that ask for `serialization: "advanced"`
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:serdes",
    source: js.serdes,
    natives: fn(_io) { list.append(natives(), inspect_natives.natives()) },
    dependencies: ["spark:internal", "node:buffer", "spark:structured_clone"],
    optional: [],
    exports: [],
    globals: [],
  )
}

fn natives() -> List(HostMethod(host)) {
  [
    // plainBytes(value, offset, views, bufferPrototype, ...apart) is [arrayBuffer, objects]
    // for plain data, and else undefined. Views are written as node does where views is 0,
    // as in a message between child processes where it is 1, and not at all where it is -1.
    // What inherits from one of apart isn't plain data
    HostMethod("plainBytes", 4, fn(ctx, args, _this) {
      let written = {
        use #(value, offset, views, apart) <- option.then(arguments(args))
        host.to_v8_bytes(ctx, value, offset:, views:, apart:)
      }
      case written {
        Some(V8Bytes(bytes:, objects:)) -> {
          let #(buffer, ctx) = host.array_buffer(ctx, bytes)
          let #(objects, ctx) = host.array(ctx, objects)
          answer(ctx, [buffer, objects])
        }
        None -> #(Ok(mk_undefined()), ctx)
      }
    }),
    // plainValue(bytes, offset, views, bufferPrototype) is [value, left, objects], with
    // how many bytes are left and the objects that they can name
    HostMethod("plainValue", 4, fn(ctx, args, _this) {
      let read = {
        use #(source, offset, views, _apart) <- option.then(arguments(args))
        host.from_v8_bytes(ctx, source, offset:, views:)
      }
      case read {
        Some(#(FromV8(value:, left:, objects:), ctx)) -> {
          let #(objects, ctx) = host.array(ctx, objects)
          answer(ctx, [value, mk_int(left), objects])
        }
        None -> #(Ok(mk_undefined()), ctx)
      }
    }),
  ]
}

fn answer(
  ctx: Context(host),
  parts: List(JsVal),
) -> #(Result(JsVal, JsVal), Context(host)) {
  let #(parts, ctx) = host.array(ctx, parts)
  #(Ok(parts), ctx)
}

fn arguments(
  args: List(JsVal),
) -> Option(#(JsVal, Int, HostViews, List(JsVal))) {
  case args {
    [of, offset, views, buffer, ..apart] -> {
      use offset <- option.then(rt_val.as_integer(offset))
      use views <- option.map(rt_val.as_integer(views))
      let views = case views {
        0 -> NumberedViews(before: <<>>, buffer:)
        1 -> NumberedViews(before: <<0>>, buffer:)
        _ -> NoViews
      }
      #(of, offset, views, apart)
    }
    _ -> None
  }
}
