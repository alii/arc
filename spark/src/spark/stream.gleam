import spark/builtin.{type Builtin, Builtin}
import spark/io.{type Io}
import spark/js

/// node's streams: Readable, Writable, Duplex, Transform, PassThrough,
/// pipeline, finished and the rest. Pass the dom events module too for abort
/// signals, and encoding so a readable can decode text
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:stream",
    source: js.stream,
    natives: fn(_io: Io) { [] },
    dependencies: [
      "spark:internal", "node:events", "node:buffer", "node:string_decoder",
    ],
    optional: [
      "spark:dom_events", "spark:encoding", "spark:blob", "node:async_hooks",
      "node:stream/web",
    ],
    exports: [
      "Duplex", "PassThrough", "Readable", "Stream", "Transform", "Writable",
      "_isArrayBufferView", "_isUint8Array", "_uint8ArrayToBuffer",
      "addAbortSignal", "compose", "destroy", "duplexPair", "finished",
      "getDefaultHighWaterMark", "isDestroyed", "isDisturbed", "isErrored",
      "isReadable", "isWritable", "pipeline", "promises",
      "setDefaultHighWaterMark",
    ],
    globals: [],
  )
}

/// pipeline and finished, returning promises
pub fn promises_builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:stream/promises",
    source: js.stream_promises,
    natives: fn(_io: Io) { [] },
    dependencies: ["node:stream"],
    optional: [],
    exports: ["finished", "pipeline"],
    globals: [],
  )
}

/// read a whole stream as text, json, a buffer, an array buffer or bytes
pub fn consumers_builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:stream/consumers",
    source: js.stream_consumers,
    natives: fn(_io: Io) { [] },
    dependencies: ["node:stream", "spark:internal", "spark:blob"],
    optional: [],
    exports: ["arrayBuffer", "blob", "buffer", "bytes", "json", "text"],
    globals: [],
  )
}
