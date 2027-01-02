import arc/host.{HostMethod}
import arc/rt/types.{mk_bool, mk_int, mk_string}
import gleam/option.{None}
import spark/builtin.{type Builtin, Builtin}
import spark/js
import spark/natives.{text, texts}
import spark/syntax.{type Goal, AsFunctionBody, AsModule, AsScript}
import spark/type_stripper.{Problem}

/// node:module, which is node's `require` for files. With it, eval_commonjs
/// and run_main run a program as node would: it can require other files,
/// json and packages from node_modules
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:module",
    source: js.module,
    natives: fn(_io) {
      [
        parses("isScript", fn(_) { AsScript }),
        parses("isModule", fn(_) { AsModule }),
        parses("isFunctionBody", AsFunctionBody),
        HostMethod("stripTypes", 1, strip_types),
      ]
    },
    dependencies: [
      "spark:internal",
      "spark:loop",
      "spark:module_wrap",
      "spark:cjs_lexer",
      "node:fs",
      "node:path",
      "node:process",
      "node:url",
    ],
    optional: [
      "node:util",
      "node:diagnostics_channel",
      "node:buffer",
      "node:os",
      "spark:dom_events",
      "node:stream",
      "node:stream/web",
      "spark:blob",
      "node:events",
    ],
    exports: [
      "Module",
      "SourceMap",
      "_cache",
      "_extensions",
      "_findPath",
      "_initPaths",
      "_load",
      "_nodeModulePaths",
      "_pathCache",
      "_preloadModules",
      "_resolveFilename",
      "_resolveLookupPaths",
      "builtinModules",
      "constants",
      "createRequire",
      "enableCompileCache",
      "findPackageJSON",
      "findSourceMap",
      "flushCompileCache",
      "getCompileCacheDir",
      "getSourceMapsSupport",
      "globalPaths",
      "isBuiltin",
      "register",
      "registerHooks",
      "runMain",
      "setSourceMapsSupport",
      "stripTypeScriptTypes",
      "syncBuiltinESMExports",
    ],
    globals: [],
  )
}

// whether some source text is valid as the goal, which takes the names of a
// function's parameters
fn parses(
  name: String,
  goal: fn(List(String)) -> Goal,
) -> host.HostMethod(host) {
  use ctx, args, _this <- HostMethod(name, 1)
  use source, ctx <- text(ctx, args, 0)
  let parameters = case args {
    [_, _, ..] -> texts(ctx, args, 1, _)
    _ -> fn(next) { next([], ctx) }
  }
  use parameters, ctx <- parameters
  #(Ok(mk_bool(syntax.first_error(source, goal(parameters)) == None)), ctx)
}

// some typescript without its types, or else what is wrong with it: whether it
// is only unsupported, the message, the line and how that looks
fn strip_types(ctx, args, _this) {
  use source, ctx <- text(ctx, args, 0)
  case type_stripper.strip(source) {
    Ok(stripped) -> #(Ok(mk_string(stripped)), ctx)
    Error(Problem(unsupported:, message:, line:, snippet:)) -> {
      let parts = [
        mk_bool(unsupported),
        mk_string(message),
        mk_int(line),
        mk_string(snippet),
      ]
      let #(parts, ctx) = host.array(ctx, parts)
      #(Ok(parts), ctx)
    }
  }
}
