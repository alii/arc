import spark/builtin.{type Builtin, Builtin}
import spark/js

pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:child_process",
    source: js.child_process,
    natives: fn(_io) { [] },
    dependencies: ["spark:internal", "spark:handles", "node:net", "node:dgram"],
    optional: [],
    exports: [
      "ChildProcess",
      "_forkChild",
      "exec",
      "execFile",
      "execFileSync",
      "execSync",
      "fork",
      "spawn",
      "spawnSync",
    ],
    globals: [],
  )
}
