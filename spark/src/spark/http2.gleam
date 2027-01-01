import spark/builtin.{type Builtin, Builtin}
import spark/js

/// node:http2, with node's own files over the sessions of spark:http2
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:http2",
    source: js.http2,
    natives: fn(_io) { [] },
    dependencies: [
      "spark:internal",
      "spark:http2",
      "node:http",
      "node:net",
      "node:tls",
      "node:assert",
      "node:events",
      "node:fs",
      "node:fs/promises",
      "node:stream",
      "node:timers",
      "node:buffer",
      "node:url",
      "node:async_hooks",
      "node:diagnostics_channel",
    ],
    optional: ["node:process", "node:util"],
    exports: [
      "Http2ServerRequest",
      "Http2ServerResponse",
      "connect",
      "constants",
      "createSecureServer",
      "createServer",
      "getDefaultSettings",
      "getPackedSettings",
      "getUnpackedSettings",
      "performServerHandshake",
      "sensitiveHeaders",
    ],
    globals: [],
  )
}
