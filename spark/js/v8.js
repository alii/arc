"use strict";

// node's lib/v8.js. This engine isn't v8, so what only v8 could answer is
// either zero, for a count, or an error that says the feature isn't there

const internal = require("spark:internal");
const loop = require("spark:loop");
const process = require("node:process");
require("spark:serdes");

const { codes } = internal.find("internal/errors");

const unavailable = (feature) => () => {
  throw new codes.ERR_FEATURE_UNAVAILABLE_ON_PLATFORM(feature);
};

let flags = "";
const heapSpaces = [
  "read_only_space", "new_space", "old_space", "code_space", "shared_space", "trusted_space",
  "shared_trusted_space", "new_large_object_space", "large_object_space",
  "code_large_object_space", "shared_large_object_space", "shared_trusted_large_object_space",
  "trusted_large_object_space",
];
const heap = new Float64Array(15);

internal.addBinding("v8", () => ({
  collect: native.collect,
  // changes with the flags, and is otherwise always the same
  cachedDataVersionTag() {
    let tag = 0;
    for (const letter of `${process.versions.v8} ${flags}`) {
      tag = (Math.imul(tag, 31) + letter.charCodeAt(0)) >>> 0;
    }
    return tag;
  },
  setFlagsFromString(more) {
    flags += ` ${more}`;
  },
  isStringOneByteRepresentation: (text) => /^[\0-\xff]*$/.test(text),
  startCpuProfile: unavailable("v8.startCpuProfile()"),
  stopCpuProfile() {},
  startHeapProfile: unavailable("v8.startHeapProfile()"),
  stopHeapProfile() {},
  setHeapSnapshotNearHeapLimit() {},
  setHeapProfileNearHeapLimit() {},
  getCppHeapStatistics: unavailable("v8.getCppHeapStatistics()"),
  detailLevel: { DETAILED: 0, BRIEF: 1 },
  heapStatisticsBuffer: heap,
  heapCodeStatisticsBuffer: new Float64Array(4),
  heapSpaceStatisticsBuffer: new Float64Array(4),
  updateHeapStatisticsBuffer() {
    const { heapTotal, heapUsed, external } = process.memoryUsage();
    heap[0] = heapTotal;
    heap[2] = heapTotal;
    heap[4] = heapUsed;
    heap[13] = external;
  },
  updateHeapSpaceStatisticsBuffer() {},
  updateHeapCodeStatisticsBuffer() {},
  kTotalHeapSizeIndex: 0,
  kTotalHeapSizeExecutableIndex: 1,
  kTotalPhysicalSizeIndex: 2,
  kTotalAvailableSize: 3,
  kUsedHeapSizeIndex: 4,
  kHeapSizeLimitIndex: 5,
  kMallocedMemoryIndex: 6,
  kPeakMallocedMemoryIndex: 7,
  kDoesZapGarbageIndex: 8,
  kNumberOfNativeContextsIndex: 9,
  kNumberOfDetachedContextsIndex: 10,
  kTotalGlobalHandlesSizeIndex: 11,
  kUsedGlobalHandlesSizeIndex: 12,
  kExternalMemoryIndex: 13,
  kTotalAllocatedBytes: 14,
  kHeapSpaces: heapSpaces,
  kSpaceSizeIndex: 0,
  kSpaceUsedSizeIndex: 1,
  kSpaceAvailableSizeIndex: 2,
  kPhysicalSpaceSizeIndex: 3,
  kCodeAndMetadataSizeIndex: 0,
  kBytecodeAndMetadataSizeIndex: 1,
  kExternalScriptSourceSizeIndex: 2,
  kCPUProfilerMetaDataSizeIndex: 3,
  kSamplingNoFlags: 0,
  kSamplingForceGC: 1,
  kSamplingIncludeObjectsCollectedByMajorGC: 2,
  kSamplingIncludeObjectsCollectedByMinorGC: 4,
  GCProfiler: function GCProfiler() {
    unavailable("v8.GCProfiler")();
  },
}));
internal.addBinding("async_wrap", () => ({
  setPromiseHooks: unavailable("v8.promiseHooks"),
}));

// gives its whole text to the stream at once when that first reads, as node does
class SnapshotHandle {
  #text;
  constructor(text) {
    this.#text = text;
  }
  readStart() {
    const text = this.#text;
    if (text === undefined) return;
    this.#text = undefined;
    const { streamBaseState, kArrayBufferOffset, kReadBytesOrError } = internal.internalBinding("stream_wrap");
    const bytes = new TextEncoder().encode(text);
    for (let at = 0; at < bytes.length; at += 65_536) {
      const { buffer } = bytes.slice(at, at + 65_536);
      streamBaseState[kReadBytesOrError] = buffer.byteLength;
      streamBaseState[kArrayBufferOffset] = 0;
      this.onread(buffer);
    }
    streamBaseState[kReadBytesOrError] = internal.internalBinding("uv").UV_EOF;
    this.onread(undefined);
  }
  readStop() {}
}

let snapshots = 0;
// such as Heap.20270102.021500.1234.0.001.heapsnapshot, where 0 is the thread
function snapshotName() {
  const now = new Date();
  const padded = (number, length = 2) => String(number).padStart(length, "0");
  const day = `${now.getFullYear()}${padded(now.getMonth() + 1)}${padded(now.getDate())}`;
  const time = `${padded(now.getHours())}${padded(now.getMinutes())}${padded(now.getSeconds())}`;
  return `Heap.${day}.${time}.${process.pid}.0.${padded(++snapshots, 3)}.heapsnapshot`;
}

internal.addBinding("heap_utils", () => ({
  // the first option is about v8's own parts, which aren't here
  createHeapSnapshotStream: ([, numbers]) => new SnapshotHandle(native.heapSnapshot(numbers === 1)),
  triggerHeapSnapshot(path = snapshotName(), [, numbers]) {
    loop.modules.load("node:fs").writeFileSync(path, native.heapSnapshot(numbers === 1));
    return path;
  },
}));
internal.addBinding("internal_only_v8", () => ({
  queryObjects: unavailable("v8.queryObjects()"),
}));
internal.addBinding("mksnapshot", () => ({
  setSerializeCallback() {},
  setDeserializeCallback() {},
  setDeserializeMainFunction() {},
  isBuildingSnapshotBuffer: [0],
}));

const load = internal.port(require, {
  "v8": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      Array,
      BigInt64Array,
      BigUint64Array,
      DataView,
      Error,
      Float16Array,
      Float32Array,
      Float64Array,
      Int16Array,
      Int32Array,
      Int8Array,
      JSONParse,
      ObjectPrototypeToString,
      SymbolDispose,
      Uint16Array,
      Uint32Array,
      Uint8Array,
      Uint8ClampedArray,
    } = primordials;

    const { Buffer } = require('buffer');
    const {
      validateString,
      validateOneOf,
      validateUint32,
    } = require('internal/validators');
    const {
      Serializer,
      Deserializer,
    } = internalBinding('serdes');
    const {
      namespace: startupSnapshot,
    } = require('internal/v8/startup_snapshot');
    const {
      normalizeHeapProfileOptions,
    } = require('internal/v8/heap_profile');
    const {
      normalizeCpuProfileOptions,
    } = require('internal/v8/cpu_profiler');

    let profiler = {};
    if (internalBinding('config').hasInspector) {
      profiler = internalBinding('profiler');
    }

    const assert = require('internal/assert');
    const { inspect } = require('internal/util/inspect');
    const { FastBuffer } = require('internal/buffer');
    const { getValidatedPath } = require('internal/fs/utils');
    const {
      createHeapSnapshotStream,
      triggerHeapSnapshot,
    } = internalBinding('heap_utils');
    const {
      HeapSnapshotStream,
      getHeapSnapshotOptions,
      queryObjects,
    } = require('internal/heap_utils');
    const promiseHooks = require('internal/promise_hooks');
    const { getOptionValue } = require('internal/options');

    function writeHeapSnapshot(filename, options) {
      if (filename !== undefined) {
        filename = getValidatedPath(filename);
      }
      const optionArray = getHeapSnapshotOptions(options);
      return triggerHeapSnapshot(filename, optionArray);
    }

    function getHeapSnapshot(options) {
      const optionArray = getHeapSnapshotOptions(options);
      const handle = createHeapSnapshotStream(optionArray);
      assert(handle);
      return new HeapSnapshotStream(handle);
    }

    const binding = internalBinding('v8');

    const {
      cachedDataVersionTag,
      setFlagsFromString: _setFlagsFromString,
      startCpuProfile: _startCpuProfile,
      stopCpuProfile: _stopCpuProfile,
      startHeapProfile: _startHeapProfile,
      stopHeapProfile: _stopHeapProfile,
      isStringOneByteRepresentation: _isStringOneByteRepresentation,
      updateHeapStatisticsBuffer,
      updateHeapSpaceStatisticsBuffer,
      updateHeapCodeStatisticsBuffer,
      setHeapSnapshotNearHeapLimit: _setHeapSnapshotNearHeapLimit,
      setHeapProfileNearHeapLimit: _setHeapProfileNearHeapLimit,

      kTotalHeapSizeIndex,
      kTotalHeapSizeExecutableIndex,
      kTotalPhysicalSizeIndex,
      kTotalAvailableSize,
      kUsedHeapSizeIndex,
      kHeapSizeLimitIndex,
      kDoesZapGarbageIndex,
      kMallocedMemoryIndex,
      kPeakMallocedMemoryIndex,
      kNumberOfNativeContextsIndex,
      kNumberOfDetachedContextsIndex,
      kTotalGlobalHandlesSizeIndex,
      kUsedGlobalHandlesSizeIndex,
      kExternalMemoryIndex,
      kTotalAllocatedBytes,

      kHeapSpaces,
      kSpaceSizeIndex,
      kSpaceUsedSizeIndex,
      kSpaceAvailableSizeIndex,
      kPhysicalSpaceSizeIndex,

      kCodeAndMetadataSizeIndex,
      kBytecodeAndMetadataSizeIndex,
      kExternalScriptSourceSizeIndex,
      kCPUProfilerMetaDataSizeIndex,

      heapStatisticsBuffer,
      heapCodeStatisticsBuffer,
      heapSpaceStatisticsBuffer,
      getCppHeapStatistics: _getCppHeapStatistics,
      detailLevel,
    } = binding;

    const kNumberOfHeapSpaces = kHeapSpaces.length;

    function setFlagsFromString(flags) {
      validateString(flags, 'flags');
      _setFlagsFromString(flags);
    }

    class SyncCPUProfileHandle {
      #id = null;
      #stopped = false;

      constructor(id) {
        this.#id = id;
      }

      stop() {
        if (this.#stopped) {
          return;
        }
        this.#stopped = true;
        return _stopCpuProfile(this.#id);
      };

      [SymbolDispose]() {
        this.stop();
      }
    }

    class SyncHeapProfileHandle {
      #stopped = false;

      stop() {
        if (this.#stopped) {
          return;
        }
        this.#stopped = true;
        return _stopHeapProfile();
      };

      [SymbolDispose]() {
        this.stop();
      }
    }

    function startCpuProfile(options) {
      const {
        samplingIntervalMicros,
        maxSamples,
      } = normalizeCpuProfileOptions(options);
      const id = _startCpuProfile(samplingIntervalMicros, maxSamples);
      return new SyncCPUProfileHandle(id);
    }

    function startHeapProfile(options) {
      const { sampleInterval, stackDepth, flags } =
        normalizeHeapProfileOptions(options);
      _startHeapProfile(sampleInterval, stackDepth, flags);
      return new SyncHeapProfileHandle();
    }

    function isStringOneByteRepresentation(content) {
      validateString(content, 'content');
      return _isStringOneByteRepresentation(content);
    }

    function getHeapStatistics() {
      const buffer = heapStatisticsBuffer;

      updateHeapStatisticsBuffer();

      return {
        total_heap_size: buffer[kTotalHeapSizeIndex],
        total_heap_size_executable: buffer[kTotalHeapSizeExecutableIndex],
        total_physical_size: buffer[kTotalPhysicalSizeIndex],
        total_available_size: buffer[kTotalAvailableSize],
        used_heap_size: buffer[kUsedHeapSizeIndex],
        heap_size_limit: buffer[kHeapSizeLimitIndex],
        malloced_memory: buffer[kMallocedMemoryIndex],
        peak_malloced_memory: buffer[kPeakMallocedMemoryIndex],
        does_zap_garbage: buffer[kDoesZapGarbageIndex],
        number_of_native_contexts: buffer[kNumberOfNativeContextsIndex],
        number_of_detached_contexts: buffer[kNumberOfDetachedContextsIndex],
        total_global_handles_size: buffer[kTotalGlobalHandlesSizeIndex],
        used_global_handles_size: buffer[kUsedGlobalHandlesSizeIndex],
        external_memory: buffer[kExternalMemoryIndex],
        total_allocated_bytes: buffer[kTotalAllocatedBytes],
      };
    }

    function getHeapSpaceStatistics() {
      const heapSpaceStatistics = new Array(kNumberOfHeapSpaces);
      const buffer = heapSpaceStatisticsBuffer;

      for (let i = 0; i < kNumberOfHeapSpaces; i++) {
        updateHeapSpaceStatisticsBuffer(i);
        heapSpaceStatistics[i] = {
          space_name: kHeapSpaces[i],
          space_size: buffer[kSpaceSizeIndex],
          space_used_size: buffer[kSpaceUsedSizeIndex],
          space_available_size: buffer[kSpaceAvailableSizeIndex],
          physical_space_size: buffer[kPhysicalSpaceSizeIndex],
        };
      }

      return heapSpaceStatistics;
    }

    function getHeapCodeStatistics() {
      const buffer = heapCodeStatisticsBuffer;

      updateHeapCodeStatisticsBuffer();
      return {
        code_and_metadata_size: buffer[kCodeAndMetadataSizeIndex],
        bytecode_and_metadata_size: buffer[kBytecodeAndMetadataSizeIndex],
        external_script_source_size: buffer[kExternalScriptSourceSizeIndex],
        cpu_profiler_metadata_size: buffer[kCPUProfilerMetaDataSizeIndex],
      };
    }

    let heapSnapshotNearHeapLimitCallbackAdded = false;
    function setHeapSnapshotNearHeapLimit(limit) {
      validateUint32(limit, 'limit', true);
      if (heapSnapshotNearHeapLimitCallbackAdded ||
          getOptionValue('--heapsnapshot-near-heap-limit') > 0
      ) {
        return;
      }
      heapSnapshotNearHeapLimitCallbackAdded = true;
      _setHeapSnapshotNearHeapLimit(limit);
    }

    let heapProfileNearHeapLimitAdded = false;
    function setHeapProfileNearHeapLimit(limit) {
      validateUint32(limit, 'limit', true);
      if (heapProfileNearHeapLimitAdded) {
        return;
      }
      _setHeapProfileNearHeapLimit(limit);
      heapProfileNearHeapLimitAdded = true;
    }

    const detailLevelDict = {
      __proto__: null,
      detailed: detailLevel.DETAILED,
      brief: detailLevel.BRIEF,
    };

    function getCppHeapStatistics(type = 'detailed') {
      validateOneOf(type, 'type', ['brief', 'detailed']);
      const result = _getCppHeapStatistics(detailLevelDict[type]);
      result.detail_level = type;
      return result;
    }

    Serializer.prototype._getDataCloneError = Error;

    Deserializer.prototype.readRawBytes = function readRawBytes(length) {
      const offset = this._readRawBytes(length);

      return new FastBuffer(this.buffer.buffer,
                            this.buffer.byteOffset + offset,
                            length);
    };

    function arrayBufferViewTypeToIndex(abView) {
      const type = ObjectPrototypeToString(abView);
      if (type === '[object Int8Array]') return 0;
      if (type === '[object Uint8Array]') return 1;
      if (type === '[object Uint8ClampedArray]') return 2;
      if (type === '[object Int16Array]') return 3;
      if (type === '[object Uint16Array]') return 4;
      if (type === '[object Int32Array]') return 5;
      if (type === '[object Uint32Array]') return 6;
      if (type === '[object Float32Array]') return 7;
      if (type === '[object Float64Array]') return 8;
      if (type === '[object DataView]') return 9;

      if (type === '[object BigInt64Array]') return 11;
      if (type === '[object BigUint64Array]') return 12;
      if (type === '[object Float16Array]') return 13;
      return -1;
    }

    function arrayBufferViewIndexToType(index) {
      if (index === 0) return Int8Array;
      if (index === 1) return Uint8Array;
      if (index === 2) return Uint8ClampedArray;
      if (index === 3) return Int16Array;
      if (index === 4) return Uint16Array;
      if (index === 5) return Int32Array;
      if (index === 6) return Uint32Array;
      if (index === 7) return Float32Array;
      if (index === 8) return Float64Array;
      if (index === 9) return DataView;
      if (index === 10) return FastBuffer;
      if (index === 11) return BigInt64Array;
      if (index === 12) return BigUint64Array;
      if (index === 13) return Float16Array;
      return undefined;
    }

    class DefaultSerializer extends Serializer {
      constructor() {
        super();

        this._setTreatArrayBufferViewsAsHostObjects(true);
      }

      _writeHostObject(abView) {

        let i = 10;
        if (abView.constructor !== Buffer) {
          i = arrayBufferViewTypeToIndex(abView);
          if (i === -1) {
            throw new this._getDataCloneError(
              `Unserializable host object: ${inspect(abView)}`);
          }
        }
        this.writeUint32(i);
        this.writeUint32(abView.byteLength);
        this.writeRawBytes(new Uint8Array(abView.buffer,
                                          abView.byteOffset,
                                          abView.byteLength));
      }
    }

    class DefaultDeserializer extends Deserializer {

      _readHostObject() {
        const typeIndex = this.readUint32();
        const ctor = arrayBufferViewIndexToType(typeIndex);
        const byteLength = this.readUint32();
        const byteOffset = this._readRawBytes(byteLength);
        const BYTES_PER_ELEMENT = ctor.BYTES_PER_ELEMENT || 1;

        const offset = this.buffer.byteOffset + byteOffset;
        if (offset % BYTES_PER_ELEMENT === 0) {
          return new ctor(this.buffer.buffer,
                          offset,
                          byteLength / BYTES_PER_ELEMENT);
        }

        const buffer_copy = Buffer.allocUnsafe(byteLength);
        buffer_copy.set(new Uint8Array(this.buffer.buffer, this.buffer.byteOffset + byteOffset, byteLength));
        return new ctor(buffer_copy.buffer,
                        buffer_copy.byteOffset,
                        byteLength / BYTES_PER_ELEMENT);
      }
    }

    function serialize(value) {
      const ser = new DefaultSerializer();
      ser.writeHeader();
      ser.writeValue(value);
      return ser.releaseBuffer();
    }

    function deserialize(buffer) {
      const der = new DefaultDeserializer(buffer);
      der.readHeader();
      return der.readValue();
    }

    class GCProfiler {
      #profiler = null;

      start() {
        if (!this.#profiler) {
          this.#profiler = new binding.GCProfiler();
          this.#profiler.start();
        }
      }

      stop() {
        if (this.#profiler) {
          const data = this.#profiler.stop();
          this.#profiler = null;
          return JSONParse(data);
        }
      }

      [SymbolDispose]() {
        this.stop();
      }
    }

    module.exports = {
      cachedDataVersionTag,
      getHeapSnapshot,
      getHeapStatistics,
      getHeapSpaceStatistics,
      getHeapCodeStatistics,
      getCppHeapStatistics,
      setFlagsFromString,
      Serializer,
      Deserializer,
      DefaultSerializer,
      DefaultDeserializer,
      deserialize,
      takeCoverage: profiler.takeCoverage,
      stopCoverage: profiler.stopCoverage,
      serialize,
      writeHeapSnapshot,
      promiseHooks,
      queryObjects,
      startupSnapshot,
      setHeapSnapshotNearHeapLimit,
      setHeapProfileNearHeapLimit,
      GCProfiler,
      isStringOneByteRepresentation,
      startCpuProfile,
      startHeapProfile,
    };
  },

  "internal/v8/heap_profile": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const { kEmptyObject } = require('internal/util');
    const {
      validateBoolean,
      validateInteger,
      validateInt32,
      validateObject,
    } = require('internal/validators');

    const {
      kSamplingNoFlags,
      kSamplingForceGC,
      kSamplingIncludeObjectsCollectedByMajorGC,
      kSamplingIncludeObjectsCollectedByMinorGC,
    } = internalBinding('v8');

    function normalizeHeapProfileOptions(options = kEmptyObject) {
      validateObject(options, 'options');
      const {
        sampleInterval = 512 * 1024,
        stackDepth = 16,
        forceGC = false,
        includeObjectsCollectedByMajorGC = false,
        includeObjectsCollectedByMinorGC = false,
      } = options;

      validateInteger(sampleInterval, 'options.sampleInterval', 1);
      validateInt32(stackDepth, 'options.stackDepth', 0);
      validateBoolean(forceGC, 'options.forceGC');
      validateBoolean(includeObjectsCollectedByMajorGC,
                      'options.includeObjectsCollectedByMajorGC');
      validateBoolean(includeObjectsCollectedByMinorGC,
                      'options.includeObjectsCollectedByMinorGC');

      let flags = kSamplingNoFlags;
      if (forceGC) flags |= kSamplingForceGC;
      if (includeObjectsCollectedByMajorGC) {
        flags |= kSamplingIncludeObjectsCollectedByMajorGC;
      }
      if (includeObjectsCollectedByMinorGC) {
        flags |= kSamplingIncludeObjectsCollectedByMinorGC;
      }

      return { sampleInterval, stackDepth, flags };
    }

    module.exports = {
      normalizeHeapProfileOptions,
    };
  },

  "internal/v8/cpu_profiler": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      MathFloor,
    } = primordials;

    const { kEmptyObject } = require('internal/util');
    const {
      validateNumber,
      validateObject,
    } = require('internal/validators');

    const kMicrosPerMilli = 1_000;
    const kMaxSamplingIntervalUs = 0x7FFFFFFF;
    const kMaxSamplingIntervalMs = kMaxSamplingIntervalUs / kMicrosPerMilli;
    const kMaxSamplesUnlimited = 0xFFFF_FFFF;

    function normalizeCpuProfileOptions(options = kEmptyObject) {
      validateObject(options, 'options');

      const {
        sampleInterval,
        maxBufferSize,
      } = options;

      let samplingIntervalMicros = 0;
      if (sampleInterval !== undefined) {
        validateNumber(sampleInterval,
                       'options.sampleInterval',
                       0,
                       kMaxSamplingIntervalMs);
        samplingIntervalMicros = MathFloor(sampleInterval * kMicrosPerMilli);
        if (sampleInterval > 0 && samplingIntervalMicros === 0) {
          samplingIntervalMicros = 1;
        }
      }

      const size = maxBufferSize;
      let normalizedMaxSamples = kMaxSamplesUnlimited;
      if (size !== undefined) {
        validateNumber(size,
                       'options.maxBufferSize',
                       1,
                       kMaxSamplesUnlimited);
        normalizedMaxSamples = MathFloor(size);
      }

      return {
        samplingIntervalMicros,
        maxSamples: normalizedMaxSamples,
      };
    }

    module.exports = {
      normalizeCpuProfileOptions,
    };
  },

  "internal/v8/startup_snapshot": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      validateFunction,
    } = require('internal/validators');
    const {
      codes: {
        ERR_DUPLICATE_STARTUP_SNAPSHOT_MAIN_FUNCTION,
        ERR_NOT_BUILDING_SNAPSHOT,
        ERR_NOT_SUPPORTED_IN_SNAPSHOT,
      },
    } = require('internal/errors');

    const {
      setSerializeCallback,
      setDeserializeCallback,
      setDeserializeMainFunction: _setDeserializeMainFunction,
      isBuildingSnapshotBuffer,
    } = internalBinding('mksnapshot');

    function isBuildingSnapshot() {
      return isBuildingSnapshotBuffer[0];
    }

    function throwIfNotBuildingSnapshot() {
      if (!isBuildingSnapshot()) {
        throw new ERR_NOT_BUILDING_SNAPSHOT();
      }
    }

    function throwIfBuildingSnapshot(reason) {
      if (isBuildingSnapshot()) {
        throw new ERR_NOT_SUPPORTED_IN_SNAPSHOT(reason);
      }
    }

    const deserializeCallbacks = [];
    let deserializeCallbackIsSet = false;
    function runDeserializeCallbacks() {
      for (let i = 0; i < deserializeCallbacks.length; i++) {
        const { 0: callback, 1: data } = deserializeCallbacks[i];
        callback(data);
      }
      deserializeCallbacks.length = 0;
    }

    function addDeserializeCallback(callback, data) {
      throwIfNotBuildingSnapshot();
      validateFunction(callback, 'callback');
      if (!deserializeCallbackIsSet) {

        setDeserializeCallback(runDeserializeCallbacks);
        deserializeCallbackIsSet = true;
      }
      deserializeCallbacks.push([callback, data]);
    }

    const serializeCallbacks = [];
    const afterUserSerializeCallbacks = [];
    function runSerializeCallbacks() {
      for (let i = 0; i < serializeCallbacks.length; i++) {
        const { 0: callback, 1: data } = serializeCallbacks[i];
        callback(data);
      }
      serializeCallbacks.length = 0;
      for (let i = 0; i < afterUserSerializeCallbacks.length; i++) {
        const { 0: callback, 1: data } = afterUserSerializeCallbacks[i];
        callback(data);
      }
      afterUserSerializeCallbacks.length = 0;
    }

    function addSerializeCallback(callback, data) {
      throwIfNotBuildingSnapshot();
      validateFunction(callback, 'callback');
      serializeCallbacks.push([callback, data]);
    }

    function addAfterUserSerializeCallback(callback, data) {
      afterUserSerializeCallbacks.push([callback, data]);
    }

    function initializeCallbacks() {

      if (isBuildingSnapshot()) {
        setSerializeCallback(runSerializeCallbacks);
      }
    }

    let deserializeMainIsSet = false;
    function setDeserializeMainFunction(callback, data) {
      throwIfNotBuildingSnapshot();

      validateFunction(callback, 'callback');
      if (deserializeMainIsSet) {
        throw new ERR_DUPLICATE_STARTUP_SNAPSHOT_MAIN_FUNCTION();
      }
      deserializeMainIsSet = true;

      _setDeserializeMainFunction(function deserializeMain() {
        const {
          prepareMainThreadExecution,
          markBootstrapComplete,
        } = require('internal/process/pre_execution');

        prepareMainThreadExecution(false);
        markBootstrapComplete();
        callback(data);
      });
    }

    initializeCallbacks();
    module.exports = {
      runDeserializeCallbacks,
      throwIfBuildingSnapshot,

      namespace: {
        addDeserializeCallback,
        addSerializeCallback,
        setDeserializeMainFunction,
        isBuildingSnapshot,
      },
      addAfterUserSerializeCallback,
    };
  },

  "internal/heap_utils": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';
    const {
      ArrayPrototypeMap,
      Symbol,
      Uint8Array,
    } = primordials;
    const {
      kUpdateTimer,
      onStreamRead,
    } = require('internal/stream_base_commons');
    const { owner_symbol } = require('internal/async_hooks').symbols;
    const { Readable } = require('stream');
    const {
      validateObject,
      validateBoolean,
      validateFunction,
    } = require('internal/validators');
    const {
      codes: {
        ERR_INVALID_ARG_VALUE,
      },
    } = require('internal/errors');
    const { kEmptyObject, emitExperimentalWarning } = require('internal/util');
    const {
      queryObjects: _queryObjects,
    } = internalBinding('internal_only_v8');
    const {
      inspect,
    } = require('internal/util/inspect');
    const kHandle = Symbol('kHandle');

    function getHeapSnapshotOptions(options = kEmptyObject) {
      validateObject(options, 'options');
      const {
        exposeInternals = false,
        exposeNumericValues = false,
      } = options;
      validateBoolean(exposeInternals, 'options.exposeInternals');
      validateBoolean(exposeNumericValues, 'options.exposeNumericValues');
      return new Uint8Array([+exposeInternals, +exposeNumericValues]);
    }

    class HeapSnapshotStream extends Readable {
      constructor(handle) {
        super({ autoDestroy: true });
        this[kHandle] = handle;
        handle[owner_symbol] = this;
        handle.onread = onStreamRead;
      }

      _read() {
        if (this[kHandle])
          this[kHandle].readStart();
      }

      _destroy(err, callback) {

        this[kHandle][owner_symbol] = undefined;
        this[kHandle] = undefined;
        callback(err);
      }

      [kUpdateTimer]() {

      }
    }

    const inspectOptions = {
      __proto__: null,
      depth: 0,
    };
    function queryObjects(ctor, options = kEmptyObject) {
      validateFunction(ctor, 'constructor');
      if (options !== kEmptyObject) {
        validateObject(options, 'options');
      }
      const format = options.format || 'count';
      if (format !== 'count' && format !== 'summary') {
        throw new ERR_INVALID_ARG_VALUE('options.format', format);
      }
      emitExperimentalWarning('v8.queryObjects()');

      const objects = _queryObjects(ctor.prototype);
      if (format === 'count') {
        return objects.length;
      }

      return ArrayPrototypeMap(objects, (object) => inspect(object, inspectOptions));
    }

    module.exports = {
      getHeapSnapshotOptions,
      HeapSnapshotStream,
      queryObjects,
    };
  },

  "internal/promise_hooks": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeIndexOf,
      ArrayPrototypePush,
      ArrayPrototypeSlice,
      ArrayPrototypeSplice,
      FunctionPrototypeBind,
    } = primordials;

    const { setPromiseHooks } = internalBinding('async_wrap');
    const { triggerUncaughtException } = internalBinding('errors');

    const { kEmptyObject } = require('internal/util');
    const { validatePlainFunction } = require('internal/validators');

    const hooks = {
      init: [],
      before: [],
      after: [],
      settled: [],
    };

    function initAll(promise, parent) {
      const hookSet = ArrayPrototypeSlice(hooks.init);
      const exceptions = [];

      for (let i = 0; i < hookSet.length; i++) {
        const init = hookSet[i];
        try {
          init(promise, parent);
        } catch (err) {
          ArrayPrototypePush(exceptions, err);
        }
      }

      for (let i = 0; i < exceptions.length; i++) {
        const err = exceptions[i];
        triggerUncaughtException(err, false);
      }
    }

    function makeRunHook(list) {
      return (promise) => {
        const hookSet = ArrayPrototypeSlice(list);
        const exceptions = [];

        for (let i = 0; i < hookSet.length; i++) {
          const hook = hookSet[i];
          try {
            hook(promise);
          } catch (err) {
            ArrayPrototypePush(exceptions, err);
          }
        }

        for (let i = 0; i < exceptions.length; i++) {
          const err = exceptions[i];
          triggerUncaughtException(err, false);
        }
      };
    }

    const beforeAll = makeRunHook(hooks.before);
    const afterAll = makeRunHook(hooks.after);
    const settledAll = makeRunHook(hooks.settled);

    function maybeFastPath(list, runAll) {
      return list.length > 1 ? runAll : list[0];
    }

    function update() {
      const init = maybeFastPath(hooks.init, initAll);
      const before = maybeFastPath(hooks.before, beforeAll);
      const after = maybeFastPath(hooks.after, afterAll);
      const settled = maybeFastPath(hooks.settled, settledAll);
      setPromiseHooks(init, before, after, settled);
    }

    function stop(list, hook) {
      const index = ArrayPrototypeIndexOf(list, hook);
      if (index >= 0) {
        ArrayPrototypeSplice(list, index, 1);
        update();
      }
    }

    function makeUseHook(name) {
      const list = hooks[name];
      return (hook) => {
        validatePlainFunction(hook, `${name}Hook`);
        ArrayPrototypePush(list, hook);
        update();
        return FunctionPrototypeBind(stop, null, list, hook);
      };
    }

    const onInit = makeUseHook('init');
    const onBefore = makeUseHook('before');
    const onAfter = makeUseHook('after');
    const onSettled = makeUseHook('settled');

    function createHook({ init, before, after, settled } = kEmptyObject) {
      const hooks = [];

      if (init) ArrayPrototypePush(hooks, onInit(init));
      if (before) ArrayPrototypePush(hooks, onBefore(before));
      if (after) ArrayPrototypePush(hooks, onAfter(after));
      if (settled) ArrayPrototypePush(hooks, onSettled(settled));

      return () => {
        for (const stop of hooks) {
          stop();
        }
      };
    }

    module.exports = {
      createHook,
      onInit,
      onBefore,
      onAfter,
      onSettled,
    };
  },
}, {});

module.exports = load("v8");
