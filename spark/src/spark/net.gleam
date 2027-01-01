import spark/builtin.{type Builtin, Builtin}
import spark/io.{type Io}
import spark/js

/// node:net. Its sockets are the ones of spark:handles, so pass that too
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:net",
    source: js.net,
    natives: fn(_io: Io) { [] },
    dependencies: [
      "spark:errors", "spark:internal", "spark:handles", "node:buffer",
      "node:stream",
    ],
    optional: [],
    exports: [
      "BlockList",
      "BoundSocket",
      "Server",
      "Socket",
      "SocketAddress",
      "Stream",
      "_TransferredBoundSocket",
      "_createServerHandle",
      "_normalizeArgs",
      "connect",
      "createConnection",
      "createServer",
      "getDefaultAutoSelectFamily",
      "getDefaultAutoSelectFamilyAttemptTimeout",
      "isIP",
      "isIPv4",
      "isIPv6",
      "setDefaultAutoSelectFamily",
      "setDefaultAutoSelectFamilyAttemptTimeout",
    ],
    globals: [],
  )
}
