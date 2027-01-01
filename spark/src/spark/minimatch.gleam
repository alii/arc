import spark/builtin.{type Builtin, Builtin}
import spark/js

/// glob patterns, for fs.glob and path.matchesGlob
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:minimatch",
    source: js.minimatch,
    natives: fn(_io) { [] },
    dependencies: [],
    optional: [],
    exports: [],
    globals: [],
  )
}
