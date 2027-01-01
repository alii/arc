import arc/host.{HostMethod}
import arc/rt/types.{KStr, classify, mk_int, mk_string}
import gleam/option
import spark/builtin.{type Builtin, Builtin}
import spark/compiled
import spark/js
import spark/natives.{bytes}

/// keeps what modules were compiled to in files, for the next run. Nothing loads
/// it before a program turns that on, with NODE_COMPILE_CACHE or
/// module.enableCompileCache
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:compile_cache",
    source: js.compile_cache,
    natives: fn(_io) {
      [
        HostMethod("tag", 0, fn(ctx, _args, _this) {
          #(Ok(mk_string(compiled.tag())), ctx)
        }),
        // the crc of a string or some bytes, which may go on from another's
        HostMethod("hash", 2, fn(ctx, args, _this) {
          let before = natives.number(host.arg_at(args, 1)) |> option.unwrap(0)
          case classify(host.arg_at(args, 0)) {
            KStr(text) -> #(Ok(mk_int(crc_of_text(before, text))), ctx)
            _ -> {
              use data, ctx <- bytes(ctx, args, 0)
              #(Ok(mk_int(crc(before, data))), ctx)
            }
          }
        }),
      ]
    },
    dependencies: [
      "spark:internal", "node:process", "node:fs", "node:path", "node:buffer",
    ],
    optional: [],
    exports: [],
    globals: [],
  )
}

@external(erlang, "erlang", "crc32")
fn crc(before: Int, data: BitArray) -> Int

@external(erlang, "erlang", "crc32")
fn crc_of_text(before: Int, data: String) -> Int
