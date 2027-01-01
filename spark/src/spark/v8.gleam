import arc/host.{HostMethod}
import arc/rt/gc
import arc/rt/types.{mk_undefined}
import spark/builtin.{type Builtin, Builtin}
import spark/js

/// node:v8. Spark's engine isn't v8, so it has the serializer, and what only v8
/// could answer is zero or an error
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:v8",
    source: js.v8,
    natives: fn(_io) {
      [
        // erlang's own collection lets go of what the last one of these found
        HostMethod("collect", 0, fn(ctx, _args, _this) {
          garbage_collect()
          let agent = gc.collect_soon(ctx.agent)
          #(Ok(mk_undefined()), host.Context(..ctx, agent:))
        }),
      ]
    },
    dependencies: ["spark:internal", "spark:serdes", "node:process"],
    optional: ["node:buffer", "node:stream", "node:fs", "node:util"],
    exports: [
      "DefaultDeserializer",
      "DefaultSerializer",
      "Deserializer",
      "GCProfiler",
      "Serializer",
      "cachedDataVersionTag",
      "deserialize",
      "getCppHeapStatistics",
      "getHeapCodeStatistics",
      "getHeapSnapshot",
      "getHeapSpaceStatistics",
      "getHeapStatistics",
      "isStringOneByteRepresentation",
      "promiseHooks",
      "queryObjects",
      "serialize",
      "setFlagsFromString",
      "setHeapProfileNearHeapLimit",
      "setHeapSnapshotNearHeapLimit",
      "startCpuProfile",
      "startHeapProfile",
      "startupSnapshot",
      "stopCoverage",
      "takeCoverage",
      "writeHeapSnapshot",
    ],
    globals: [],
  )
}

@external(erlang, "erlang", "garbage_collect")
fn garbage_collect() -> Bool
