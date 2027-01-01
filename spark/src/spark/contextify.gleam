import arc/host.{type HostMethod, HostMethod}
import arc/rt/realm as rt_realm
import arc/rt/types.{
  type Handle, Handle, UnitOrigin, mk_bool, mk_int, mk_object, mk_undefined,
}
import arc/rt/val as rt_val
import arc/script.{type Script}
import gleam/option.{None, Some}
import spark/builtin.{type Builtin, Builtin}
import spark/js
import spark/natives.{in_realm, text, whole}

/// scripts that are compiled once, and contexts to run them in, for node:vm. A
/// context is a realm, which js knows by its number. It goes once nothing has an
/// object of its own or the key that came with the number
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:contextify",
    source: js.contextify,
    natives: fn(_io) { natives(host.new_brand(), host.new_brand()) },
    dependencies: [
      "spark:internal",
      "spark:module_wrap",
      "node:buffer",
      "node:process",
    ],
    optional: [],
    exports: [],
    globals: [],
  )
}

fn natives(
  brand: host.Brand(Script),
  keys: host.Brand(Handle),
) -> List(HostMethod(host)) {
  [
    // the realm to compile it for, the source, its name and first line in stack
    // traces, and what import() in it asks for modules as
    HostMethod("compile", 5, fn(ctx, args, _this) {
      use realm, ctx <- whole(ctx, args, 0)
      use source, ctx <- text(ctx, args, 1)
      use name, ctx <- text(ctx, args, 2)
      use first_line, ctx <- whole(ctx, args, 3)
      use referrer, ctx <- text(ctx, args, 4)
      let origin = UnitOrigin(name:, first_line:, referrer:)
      let #(result, ctx) =
        in_realm(ctx, realm, script.compile(_, source, origin))
      case result {
        Error(thrown) -> #(Error(thrown), ctx)
        Ok(script) -> {
          let #(object, held) =
            host.from_agent(ctx.agent, brand)
            |> host.alloc_host_object(script, None)
          #(Ok(object), host.Context(..ctx, agent: held.agent))
        }
      }
    }),
    // runs a script in a realm, and with true the promise jobs that it leaves
    HostMethod("run", 3, fn(ctx, args, _this) {
      use realm, ctx <- whole(ctx, args, 0)
      let script =
        host.from_agent(ctx.agent, brand)
        |> host.read_host(host.arg_at(args, 1))
      case script {
        None -> host.type_error(ctx, "not a script")
        Some(script) -> {
          use agent <- in_realm(ctx, realm)
          case host.arg_at(args, 2) == mk_bool(True) {
            True -> {
              use agent <- script.with_own_jobs(agent)
              script.run(agent, script)
            }
            False -> script.run(agent, script)
          }
        }
      }
    }),
    // a new realm's number, its global object and its key
    HostMethod("newRealm", 0, fn(ctx, _args, _this) {
      let #(realm, global, agent) = script.new_realm(ctx.agent)
      let #(key, held) =
        host.from_agent(agent, keys)
        |> host.alloc_host_object(Handle(realm), None)
      let #(made, ctx) =
        host.Context(..ctx, agent: held.agent)
        |> host.array([mk_int(realm), mk_object(global), key])
      #(Ok(made), ctx)
    }),
    // makes another object a realm's global one
    HostMethod("setGlobal", 2, fn(ctx, args, _this) {
      use realm, ctx <- whole(ctx, args, 0)
      case rt_val.handle_of(host.arg_at(args, 1)) {
        None -> host.type_error(ctx, "not an object")
        Some(global) -> {
          let agent = rt_realm.set_global(ctx.agent, realm, global)
          #(Ok(mk_undefined()), host.Context(..ctx, agent:))
        }
      }
    }),
  ]
}
