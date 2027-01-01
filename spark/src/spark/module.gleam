import arc/host.{HostMethod}
import arc/parser
import arc/rt/types.{mk_bool}
import gleam/result
import spark/builtin.{type Builtin, Builtin}
import spark/js

/// node:module, which is node's `require` for files. With it, eval_commonjs
/// and run_main run a program as node would: it can require other files,
/// json and packages from node_modules
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:module",
    source: js.module,
    natives: fn(_io) {
      [parses("isScript", parser.Script), parses("isModule", parser.Module)]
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

// whether some source text is valid as a script or as an es module
fn parses(name: String, mode: parser.ParseMode) -> host.HostMethod(host) {
  use ctx, args, _this <- HostMethod(name, 1)
  use source, ctx <- host.validate_string(ctx, host.arg_at(args, 0), "source")
  #(Ok(mk_bool(result.is_ok(parser.parse(source, mode)))), ctx)
}
