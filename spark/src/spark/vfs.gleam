import spark/builtin.{type Builtin, Builtin}
import spark/js

/// node:vfs: file systems in memory, in a zip archive or over a folder, which
/// node:fs and the module loader see once they're mounted. It reaches the real
/// one through node:fs
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:vfs",
    source: js.vfs,
    natives: fn(_io) { [] },
    dependencies: [
      "spark:internal", "spark:loop", "node:buffer", "node:events", "node:fs",
      "node:os", "node:path", "node:process", "node:stream", "node:timers",
      "node:url", "node:util", "node:util/types", "spark:zip",
    ],
    optional: ["node:module"],
    exports: [
      "MemoryProvider", "RealFSProvider", "VirtualFileSystem", "VirtualProvider",
      "ZipProvider", "create", "registerProvider", "vfsBase",
    ],
    globals: [],
  )
}
