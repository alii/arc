import gleam/list
import spark/builtin.{type Builtin, Builtin}
import spark/js

/// node:http, with node's own files over the parser of spark:http_parser
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:http",
    source: js.http,
    natives: fn(_io) { [] },
    dependencies: [
      "spark:internal",
      "spark:handles",
      "spark:http_parser",
      "node:async_hooks",
      "node:buffer",
      "node:events",
      "node:net",
      "node:stream",
      "node:timers",
      "node:url",
    ],
    optional: [
      "node:diagnostics_channel",
      "node:https",
      "node:process",
      "node:tls",
      "node:util",
      "spark:fetch",
    ],
    exports: [
      "Agent",
      "ClientRequest",
      "CloseEvent",
      "IncomingMessage",
      "METHODS",
      "MessageEvent",
      "OutgoingMessage",
      "STATUS_CODES",
      "Server",
      "ServerResponse",
      "WebSocket",
      "_connectionListener",
      "createServer",
      "get",
      "globalAgent",
      "isValidHeaderName",
      "isValidHeaderValue",
      "maxHeaderSize",
      "request",
      "setGlobalProxyFromEnv",
      "setMaxIdleHTTPParsers",
      "validateHeaderName",
      "validateHeaderValue",
    ],
    globals: [],
  )
}

/// the files of node:http that programs can require too
pub fn parts() -> List(Builtin(host)) {
  use #(name, exports) <- list.map([
    #("_http_agent", ["Agent", "globalAgent"]),
    #("_http_client", ["ClientRequest"]),
    #("_http_common", [
      "CRLF", "HTTPParser", "_checkInvalidHeaderChar", "_checkIsHttpToken",
      "calculateLenientFlags", "chunkExpression", "continueExpression",
      "freeParser", "isLenient", "kIncomingMessage", "kSkipPendingData",
      "methods", "parsers", "prepareError",
    ]),
    #("_http_incoming", [
      "IncomingMessage", "asciiEqualIgnoreCase", "getRawHeader",
      "kDetachAbortSignal", "kHeadersCount", "readStart", "readStop",
    ]),
    #("_http_outgoing", [
      "OutgoingMessage", "isValidHeaderName", "isValidHeaderValue",
      "kHighWaterMark", "kUniqueHeaders", "parseUniqueHeadersOption",
      "validateHeaderName", "validateHeaderValue",
    ]),
    #("_http_server", [
      "STATUS_CODES", "Server", "ServerResponse", "_connectionListener",
      "httpServerPreClose", "kConnectionsCheckingInterval", "kServerResponse",
      "setupConnectionsTracking", "storeHTTPOptions",
    ]),
  ])
  Builtin(
    specifier: "node:" <> name,
    source: fn() {
      "require('node:http'); module.exports = require('spark:internal').find('"
      <> name
      <> "');"
    },
    natives: fn(_io) { [] },
    dependencies: ["spark:internal", "node:http"],
    optional: [],
    exports:,
    globals: [],
  )
}
