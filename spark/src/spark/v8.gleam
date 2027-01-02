import arc/host.{HostMethod}
import arc/rt/gc
import arc/rt/types.{KBool, classify, mk_string, mk_undefined}
import spark/builtin.{type Builtin, Builtin}
import spark/heap_snapshot
import spark/js

/// node:v8. Spark's engine isn't v8, so it has the serializer, and what only v8
/// could answer is zero or an error
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "node:v8",
    source: js.v8,
    natives: fn(_io) {
      [
        HostMethod("collect", 0, fn(ctx, _args, _this) {
          let agent = gc.collect_soon(ctx.agent)
          #(Ok(mk_undefined()), host.Context(..ctx, agent:))
        }),
        HostMethod("heapSnapshot", 1, fn(ctx, args, _this) {
          let numbers = classify(host.arg_at(args, 0)) == KBool(True)
          let snapshot = heap_snapshot.take(ctx.agent, numbers:)
          #(Ok(mk_string(snapshot)), ctx)
        }),
      ]
    },
    dependencies: [
      "spark:internal",
      "spark:loop",
      "spark:serdes",
      "node:process",
    ],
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
