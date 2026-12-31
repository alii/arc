import spark/builtin.{type Builtin, Builtin}
import spark/js

/// finds what a commonjs module exports, for es modules that import it
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:cjs_lexer",
    source: js.cjs_lexer,
    natives: fn(_io) { [] },
    dependencies: [],
    optional: [],
    exports: [],
    globals: [],
  )
}
