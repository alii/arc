"use strict";

// node's own internals, which the rest of its library is written against:
// errors, validators, util, inspect and a few small ones. Other ports reach
// them through `load`. The `bindings` and `shims` below answer what these ask
// of node's native side

const loop = require("spark:loop");
const { kind, promiseDetails, proxyDetails, previewEntries, onlyIndices } = native;

// loads a module the embedder may not have passed, or gives undefined
function optional(specifier) {
  try {
    return require(specifier);
  } catch {
    return undefined;
  }
}

// node's primordials keep every builtin under a name that can't be patched
// later. Methods take `this` as their first argument
function makePrimordials() {
  const primordials = { __proto__: null };
  const uncurryThis = (fn) =>
    function (thisArg, ...args) {
      return Reflect.apply(fn, thisArg, args);
    };
  const capital = (key) =>
    typeof key === "symbol"
      ? `Symbol${key.description[7].toUpperCase()}${key.description.slice(8)}`
      : `${key[0].toUpperCase()}${key.slice(1)}`;

  function copyStatics(source, prefix, bind) {
    for (const key of Reflect.ownKeys(source)) {
      if (key === "prototype" || key === "name" || key === "length") continue;
      const desc = Reflect.getOwnPropertyDescriptor(source, key);
      if (!("value" in desc)) continue;
      const { value } = desc;
      primordials[`${prefix}${capital(key)}`] =
        bind && typeof value === "function" ? value.bind(source) : value;
    }
  }

  function copyPrototype(prototype, prefix) {
    primordials[`${prefix}Prototype`] = prototype;
    for (const key of Reflect.ownKeys(prototype)) {
      if (key === "constructor") continue;
      const desc = Reflect.getOwnPropertyDescriptor(prototype, key);
      const name = `${prefix}Prototype`;
      if ("value" in desc) {
        primordials[`${name}${capital(key)}`] =
          typeof desc.value === "function"
            ? uncurryThis(desc.value)
            : desc.value;
      } else {
        if (desc.get) primordials[`${name}Get${capital(key)}`] = uncurryThis(desc.get);
        if (desc.set) primordials[`${name}Set${capital(key)}`] = uncurryThis(desc.set);
      }
    }
  }

  for (const name of ["JSON", "Math", "Reflect", "Atomics"]) {
    if (globalThis[name] !== undefined) copyStatics(globalThis[name], name, false);
  }
  for (const name of [
    "AggregateError", "Array", "ArrayBuffer", "BigInt", "BigInt64Array",
    "BigUint64Array", "Boolean", "DataView", "Date", "Error", "EvalError",
    "FinalizationRegistry", "Float16Array", "Float32Array", "Float64Array",
    "Function", "Int16Array", "Int32Array", "Int8Array", "Map", "Number",
    "Object", "Promise", "RangeError", "ReferenceError", "RegExp", "Set",
    "SharedArrayBuffer", "String", "Symbol", "SyntaxError", "TypeError",
    "URIError", "Uint16Array", "Uint32Array", "Uint8Array",
    "Uint8ClampedArray", "WeakMap", "WeakRef", "WeakSet",
  ]) {
    const original = globalThis[name];
    if (original === undefined) continue;
    primordials[name] = original;
    copyStatics(original, name, true);
    copyPrototype(original.prototype, name);
  }
  primordials.Proxy = Proxy;
  primordials.globalThis = globalThis;
  for (const name of ["decodeURI", "decodeURIComponent", "encodeURI", "encodeURIComponent"]) {
    primordials[name] = globalThis[name];
  }

  const TypedArray = Object.getPrototypeOf(Uint8Array);
  primordials.TypedArray = TypedArray;
  copyStatics(TypedArray, "TypedArray", true);
  copyPrototype(TypedArray.prototype, "TypedArray");

  const ArrayIteratorPrototype = Object.getPrototypeOf([][Symbol.iterator]());
  primordials.ArrayIteratorPrototype = ArrayIteratorPrototype;
  primordials.ArrayIteratorPrototypeNext = uncurryThis(ArrayIteratorPrototype.next);
  primordials.IteratorPrototype = Object.getPrototypeOf(ArrayIteratorPrototype);
  const StringIteratorPrototype = Object.getPrototypeOf(""[Symbol.iterator]());
  primordials.StringIteratorPrototype = StringIteratorPrototype;
  primordials.StringIteratorPrototypeNext = uncurryThis(StringIteratorPrototype.next);
  primordials.AsyncIteratorPrototype = Object.getPrototypeOf(
    Object.getPrototypeOf(async function* () {}).prototype,
  );

  // these helpers take their arguments as one list
  for (const name of ["Push", "Unshift", "Concat"]) {
    const method = Array.prototype[name.toLowerCase()];
    primordials[`ArrayPrototype${name}Apply`] = (array, items) =>
      Reflect.apply(method, array, items);
  }
  primordials.StringPrototypeConcatApply = (string, items) =>
    Reflect.apply(String.prototype.concat, string, items);
  primordials.MathMaxApply = (numbers) => Reflect.apply(Math.max, undefined, numbers);
  primordials.MathMinApply = (numbers) => Reflect.apply(Math.min, undefined, numbers);
  primordials.StringFromCharCodeApply = (codes) =>
    Reflect.apply(String.fromCharCode, undefined, codes);
  primordials.ArrayOfApply = (items) => Reflect.apply(Array.of, Array, items);
  primordials.TypedArrayOfApply = (constructor, items) =>
    Reflect.apply(TypedArray.of, constructor, items);

  primordials.uncurryThis = uncurryThis;
  primordials.applyBind = (fn) => (thisArg, args) => Reflect.apply(fn, thisArg, args);
  // nothing here can patch the builtins, so the plain ones are safe
  primordials.SafeMap = Map;
  primordials.SafeSet = Set;
  primordials.SafeWeakMap = WeakMap;
  primordials.SafeWeakSet = WeakSet;
  primordials.SafeWeakRef = WeakRef;
  primordials.SafeFinalizationRegistry = FinalizationRegistry;
  primordials.SafePromise = Promise;
  primordials.SafeArrayIterator = function SafeArrayIterator(array) {
    return array[Symbol.iterator]();
  };
  primordials.SafeStringIterator = function SafeStringIterator(string) {
    return string[Symbol.iterator]();
  };
  primordials.SafePromiseAll = (promises, mapFn) =>
    Promise.all(mapFn ? Array.from(promises, mapFn) : promises);
  // these three never resolve a promise with an array, whose `then` a program
  // can define by way of Object.prototype
  const allReturn = (promises, mapFn, returned, settle) =>
    new Promise((resolve, reject) => {
      const { length } = promises;
      let pending = length;
      if (pending === 0) resolve(returned);
      const done = () => {
        if (--pending === 0) resolve(returned);
      };
      for (let i = 0; i < length; i++) {
        const promise = mapFn ? mapFn(promises[i], i) : promises[i];
        const keep = (value) => {
          if (returned !== undefined) returned[i] = value;
          done();
        };
        Promise.resolve(promise).then(keep, settle ? done : reject);
      }
    });
  primordials.SafePromiseAllReturnVoid = (promises, mapFn) =>
    allReturn(promises, mapFn, undefined, false);
  primordials.SafePromiseAllReturnArrayLike = (promises, mapFn) =>
    allReturn(promises, mapFn, Object.setPrototypeOf(Array(promises.length), null), false);
  primordials.SafePromiseAllSettled = (promises, mapFn) =>
    Promise.allSettled(mapFn ? Array.from(promises, mapFn) : promises);
  primordials.SafePromiseAllSettledReturnVoid = (promises, mapFn) =>
    allReturn(promises, mapFn, undefined, true);
  primordials.SafePromiseAny = (promises, mapFn) =>
    Promise.any(mapFn ? Array.from(promises, mapFn) : promises);
  primordials.SafePromiseRace = (promises, mapFn) =>
    Promise.race(mapFn ? Array.from(promises, mapFn) : promises);
  primordials.SafePromisePrototypeFinally = (promise, onFinally) =>
    promise.finally(onFinally);
  primordials.PromisePrototypeThen = (promise, onFulfilled, onRejected) =>
    promise.then(onFulfilled, onRejected);
  primordials.makeSafe = (unsafe, safe) => safe;
  primordials.hardenRegExp = (pattern) => pattern;
  primordials.SideEffectFreeRegExpPrototypeSymbolReplace = (pattern, string, replacement) =>
    string.replace(pattern, replacement);
  primordials.SideEffectFreeRegExpPrototypeSymbolSplit = (pattern, string, limit) =>
    string.split(pattern, limit);
  primordials.SideEffectFreeRegExpPrototypeExec = (pattern, string) =>
    pattern.exec(string);
  return primordials;
}

const primordials = makePrimordials();

// node's native bindings, as far as the files below need them
const kinds = (...names) => (value) => names.includes(kind(value));

function isArrayIndex(key) {
  if (typeof key !== "string") return false;
  const number = Number(key);
  return (
    Number.isInteger(number) &&
    number >= 0 &&
    number < 4294967295 &&
    String(number) === key
  );
}

// node's zlib constants, by name
const zlibConstants = {
  Z_NO_FLUSH: 0,
  Z_PARTIAL_FLUSH: 1,
  Z_SYNC_FLUSH: 2,
  Z_FULL_FLUSH: 3,
  Z_FINISH: 4,
  Z_BLOCK: 5,
  Z_OK: 0,
  Z_STREAM_END: 1,
  Z_NEED_DICT: 2,
  Z_ERRNO: -1,
  Z_STREAM_ERROR: -2,
  Z_DATA_ERROR: -3,
  Z_MEM_ERROR: -4,
  Z_BUF_ERROR: -5,
  Z_VERSION_ERROR: -6,
  Z_NO_COMPRESSION: 0,
  Z_BEST_SPEED: 1,
  Z_BEST_COMPRESSION: 9,
  Z_DEFAULT_COMPRESSION: -1,
  Z_FILTERED: 1,
  Z_HUFFMAN_ONLY: 2,
  Z_RLE: 3,
  Z_FIXED: 4,
  Z_DEFAULT_STRATEGY: 0,
  ZLIB_VERNUM: 4897,
  DEFLATE: 1,
  INFLATE: 2,
  GZIP: 3,
  GUNZIP: 4,
  DEFLATERAW: 5,
  INFLATERAW: 6,
  UNZIP: 7,
  BROTLI_DECODE: 8,
  BROTLI_ENCODE: 9,
  ZSTD_DECOMPRESS: 11,
  ZSTD_COMPRESS: 10,
  Z_MIN_WINDOWBITS: 8,
  Z_MAX_WINDOWBITS: 15,
  Z_DEFAULT_WINDOWBITS: 15,
  Z_MIN_CHUNK: 64,
  Z_MAX_CHUNK: Infinity,
  Z_DEFAULT_CHUNK: 16384,
  Z_MIN_MEMLEVEL: 1,
  Z_MAX_MEMLEVEL: 9,
  Z_DEFAULT_MEMLEVEL: 8,
  Z_MIN_LEVEL: -1,
  Z_MAX_LEVEL: 9,
  Z_DEFAULT_LEVEL: -1,
  BROTLI_OPERATION_PROCESS: 0,
  BROTLI_OPERATION_FLUSH: 1,
  BROTLI_OPERATION_FINISH: 2,
  BROTLI_OPERATION_EMIT_METADATA: 3,
  BROTLI_PARAM_MODE: 0,
  BROTLI_MODE_GENERIC: 0,
  BROTLI_MODE_TEXT: 1,
  BROTLI_MODE_FONT: 2,
  BROTLI_DEFAULT_MODE: 0,
  BROTLI_PARAM_QUALITY: 1,
  BROTLI_MIN_QUALITY: 0,
  BROTLI_MAX_QUALITY: 11,
  BROTLI_DEFAULT_QUALITY: 11,
  BROTLI_PARAM_LGWIN: 2,
  BROTLI_MIN_WINDOW_BITS: 10,
  BROTLI_MAX_WINDOW_BITS: 24,
  BROTLI_LARGE_MAX_WINDOW_BITS: 30,
  BROTLI_DEFAULT_WINDOW: 22,
  BROTLI_PARAM_LGBLOCK: 3,
  BROTLI_MIN_INPUT_BLOCK_BITS: 16,
  BROTLI_MAX_INPUT_BLOCK_BITS: 24,
  BROTLI_PARAM_DISABLE_LITERAL_CONTEXT_MODELING: 4,
  BROTLI_PARAM_SIZE_HINT: 5,
  BROTLI_PARAM_LARGE_WINDOW: 6,
  BROTLI_PARAM_NPOSTFIX: 7,
  BROTLI_PARAM_NDIRECT: 8,
  BROTLI_DECODER_RESULT_ERROR: 0,
  BROTLI_DECODER_RESULT_SUCCESS: 1,
  BROTLI_DECODER_RESULT_NEEDS_MORE_INPUT: 2,
  BROTLI_DECODER_RESULT_NEEDS_MORE_OUTPUT: 3,
  BROTLI_DECODER_PARAM_DISABLE_RING_BUFFER_REALLOCATION: 0,
  BROTLI_DECODER_PARAM_LARGE_WINDOW: 1,
  BROTLI_DECODER_NO_ERROR: 0,
  BROTLI_DECODER_SUCCESS: 1,
  BROTLI_DECODER_NEEDS_MORE_INPUT: 2,
  BROTLI_DECODER_NEEDS_MORE_OUTPUT: 3,
  BROTLI_DECODER_ERROR_FORMAT_EXUBERANT_NIBBLE: -1,
  BROTLI_DECODER_ERROR_FORMAT_RESERVED: -2,
  BROTLI_DECODER_ERROR_FORMAT_EXUBERANT_META_NIBBLE: -3,
  BROTLI_DECODER_ERROR_FORMAT_SIMPLE_HUFFMAN_ALPHABET: -4,
  BROTLI_DECODER_ERROR_FORMAT_SIMPLE_HUFFMAN_SAME: -5,
  BROTLI_DECODER_ERROR_FORMAT_CL_SPACE: -6,
  BROTLI_DECODER_ERROR_FORMAT_HUFFMAN_SPACE: -7,
  BROTLI_DECODER_ERROR_FORMAT_CONTEXT_MAP_REPEAT: -8,
  BROTLI_DECODER_ERROR_FORMAT_BLOCK_LENGTH_1: -9,
  BROTLI_DECODER_ERROR_FORMAT_BLOCK_LENGTH_2: -10,
  BROTLI_DECODER_ERROR_FORMAT_TRANSFORM: -11,
  BROTLI_DECODER_ERROR_FORMAT_DICTIONARY: -12,
  BROTLI_DECODER_ERROR_FORMAT_WINDOW_BITS: -13,
  BROTLI_DECODER_ERROR_FORMAT_PADDING_1: -14,
  BROTLI_DECODER_ERROR_FORMAT_PADDING_2: -15,
  BROTLI_DECODER_ERROR_FORMAT_DISTANCE: -16,
  BROTLI_DECODER_ERROR_DICTIONARY_NOT_SET: -19,
  BROTLI_DECODER_ERROR_INVALID_ARGUMENTS: -20,
  BROTLI_DECODER_ERROR_ALLOC_CONTEXT_MODES: -21,
  BROTLI_DECODER_ERROR_ALLOC_TREE_GROUPS: -22,
  BROTLI_DECODER_ERROR_ALLOC_CONTEXT_MAP: -25,
  BROTLI_DECODER_ERROR_ALLOC_RING_BUFFER_1: -26,
  BROTLI_DECODER_ERROR_ALLOC_RING_BUFFER_2: -27,
  BROTLI_DECODER_ERROR_ALLOC_BLOCK_TYPE_TREES: -30,
  BROTLI_DECODER_ERROR_UNREACHABLE: -31,
  ZSTD_e_continue: 0,
  ZSTD_e_flush: 1,
  ZSTD_e_end: 2,
  ZSTD_fast: 1,
  ZSTD_dfast: 2,
  ZSTD_greedy: 3,
  ZSTD_lazy: 4,
  ZSTD_lazy2: 5,
  ZSTD_btlazy2: 6,
  ZSTD_btopt: 7,
  ZSTD_btultra: 8,
  ZSTD_btultra2: 9,
  ZSTD_c_compressionLevel: 100,
  ZSTD_c_windowLog: 101,
  ZSTD_c_hashLog: 102,
  ZSTD_c_chainLog: 103,
  ZSTD_c_searchLog: 104,
  ZSTD_c_minMatch: 105,
  ZSTD_c_targetLength: 106,
  ZSTD_c_strategy: 107,
  ZSTD_c_enableLongDistanceMatching: 160,
  ZSTD_c_ldmHashLog: 161,
  ZSTD_c_ldmMinMatch: 162,
  ZSTD_c_ldmBucketSizeLog: 163,
  ZSTD_c_ldmHashRateLog: 164,
  ZSTD_c_contentSizeFlag: 200,
  ZSTD_c_checksumFlag: 201,
  ZSTD_c_dictIDFlag: 202,
  ZSTD_c_nbWorkers: 400,
  ZSTD_c_jobSize: 401,
  ZSTD_c_overlapLog: 402,
  ZSTD_d_windowLogMax: 100,
  ZSTD_CLEVEL_DEFAULT: 3,
  ZSTD_error_no_error: 0,
  ZSTD_error_GENERIC: 1,
  ZSTD_error_prefix_unknown: 10,
  ZSTD_error_version_unsupported: 12,
  ZSTD_error_frameParameter_unsupported: 14,
  ZSTD_error_frameParameter_windowTooLarge: 16,
  ZSTD_error_corruption_detected: 20,
  ZSTD_error_checksum_wrong: 22,
  ZSTD_error_literals_headerWrong: 24,
  ZSTD_error_dictionary_corrupted: 30,
  ZSTD_error_dictionary_wrong: 32,
  ZSTD_error_dictionaryCreation_failed: 34,
  ZSTD_error_parameter_unsupported: 40,
  ZSTD_error_parameter_combination_unsupported: 41,
  ZSTD_error_parameter_outOfBound: 42,
  ZSTD_error_tableLog_tooLarge: 44,
  ZSTD_error_maxSymbolValue_tooLarge: 46,
  ZSTD_error_maxSymbolValue_tooSmall: 48,
  ZSTD_error_stabilityCondition_notRespected: 50,
  ZSTD_error_stage_wrong: 60,
  ZSTD_error_init_missing: 62,
  ZSTD_error_memory_allocation: 64,
  ZSTD_error_workSpace_tooSmall: 66,
  ZSTD_error_dstSize_tooSmall: 70,
  ZSTD_error_srcSize_wrong: 72,
  ZSTD_error_dstBuffer_null: 74,
  ZSTD_error_noForwardProgress_destFull: 80,
  ZSTD_error_noForwardProgress_inputEmpty: 82,
};

// node's fs constants, with linux's numbers, which are also what an Open want
// carries
const fsConstants = {
  __proto__: null,
  UV_FS_SYMLINK_DIR: 1,
  UV_FS_SYMLINK_JUNCTION: 2,
  O_RDONLY: 0,
  O_WRONLY: 1,
  O_RDWR: 2,
  UV_DIRENT_UNKNOWN: 0,
  UV_DIRENT_FILE: 1,
  UV_DIRENT_DIR: 2,
  UV_DIRENT_LINK: 3,
  UV_DIRENT_FIFO: 4,
  UV_DIRENT_SOCKET: 5,
  UV_DIRENT_CHAR: 6,
  UV_DIRENT_BLOCK: 7,
  S_IFMT: 0o170000,
  S_IFREG: 0o100000,
  S_IFDIR: 0o040000,
  S_IFCHR: 0o020000,
  S_IFBLK: 0o060000,
  S_IFIFO: 0o010000,
  S_IFLNK: 0o120000,
  S_IFSOCK: 0o140000,
  O_CREAT: 0o100,
  O_EXCL: 0o200,
  UV_FS_O_FILEMAP: 0,
  UV_FS_O_TEMPORARY: 0,
  UV_FS_O_SHORT_LIVED: 0,
  UV_FS_O_SEQUENTIAL: 0,
  UV_FS_O_RANDOM: 0,
  O_NOCTTY: 0o400,
  O_TRUNC: 0o1000,
  O_APPEND: 0o2000,
  O_DIRECTORY: 0o200000,
  O_NOATIME: 0o1000000,
  O_NOFOLLOW: 0o400000,
  O_SYNC: 0o4010000,
  O_DSYNC: 0o10000,
  O_DIRECT: 0o40000,
  O_NONBLOCK: 0o4000,
  S_IRWXU: 0o700,
  S_IRUSR: 0o400,
  S_IWUSR: 0o200,
  S_IXUSR: 0o100,
  S_IRWXG: 0o070,
  S_IRGRP: 0o040,
  S_IWGRP: 0o020,
  S_IXGRP: 0o010,
  S_IRWXO: 0o007,
  S_IROTH: 0o004,
  S_IWOTH: 0o002,
  S_IXOTH: 0o001,
  F_OK: 0,
  R_OK: 4,
  W_OK: 2,
  X_OK: 1,
  UV_FS_COPYFILE_EXCL: 1,
  COPYFILE_EXCL: 1,
  UV_FS_COPYFILE_FICLONE: 2,
  COPYFILE_FICLONE: 2,
  UV_FS_COPYFILE_FICLONE_FORCE: 4,
  COPYFILE_FICLONE_FORCE: 4,
};

const ALL_PROPERTIES = 0;
const ONLY_ENUMERABLE = 2;

const bindings = {
  __proto__: null,
  types: () => ({
    isExternal: () => false,
    isDate: kinds("date"),
    isArgumentsObject: kinds("arguments"),
    isBigIntObject: kinds("bigint_object"),
    isBooleanObject: kinds("boolean_object"),
    isNumberObject: kinds("number_object"),
    isStringObject: kinds("string_object"),
    isSymbolObject: kinds("symbol_object"),
    isBoxedPrimitive: kinds(
      "bigint_object",
      "boolean_object",
      "number_object",
      "string_object",
      "symbol_object",
    ),
    isNativeError: kinds("error"),
    isRegExp: kinds("regexp"),
    isAsyncFunction: kinds("async_function", "async_generator_function"),
    isGeneratorFunction: kinds(
      "generator_function",
      "async_generator_function",
    ),
    isGeneratorObject: kinds("generator_object"),
    isPromise: kinds("promise"),
    isMap: kinds("map"),
    isSet: kinds("set"),
    isMapIterator: kinds("map_iterator"),
    isSetIterator: kinds("set_iterator"),
    isWeakMap: kinds("weak_map"),
    isWeakSet: kinds("weak_set"),
    isArrayBuffer: kinds("array_buffer"),
    isSharedArrayBuffer: kinds("shared_array_buffer"),
    isAnyArrayBuffer: kinds("array_buffer", "shared_array_buffer"),
    isProxy: kinds("proxy"),
    isModuleNamespaceObject: kinds("module_namespace"),
  }),
  util: () => ({
    constants: {
      kPending: 0,
      kFulfilled: 1,
      kRejected: 2,
      ALL_PROPERTIES,
      ONLY_ENUMERABLE,
      kExiting: 0,
      kExitCode: 1,
      kHasExitCode: 2,
      kDisallowCloneAndTransfer: 0,
      kTransferable: 1,
      kCloneable: 2,
    },
    getOwnNonIndexProperties(object, filter) {
      if (onlyIndices(object)) {
        return filter === ONLY_ENUMERABLE || !Array.isArray(object) ? [] : ["length"];
      }
      const keys = Reflect.ownKeys(object).filter((key) => !isArrayIndex(key));
      if (filter !== ONLY_ENUMERABLE) return keys;
      return keys.filter((key) =>
        Object.prototype.propertyIsEnumerable.call(object, key),
      );
    },
    getPromiseDetails: (promise) => promiseDetails(promise),
    getProxyDetails(proxy, both = true) {
      const details = proxyDetails(proxy);
      if (details === undefined) return undefined;
      return both ? details : details[0];
    },
    previewEntries(object, isIterator) {
      const preview = previewEntries(object);
      if (preview === undefined) return undefined;
      return isIterator ? preview : preview[0];
    },
    // v8 remembers which class made an object, but we only know "Object"
    getConstructorName: () => "Object",
    getExternalValue: () => 0n,
    getSharedArrayBufferGrowable: (buffer) => buffer.growable,
    // [line, column, file] of the code that called our caller
    getCallerLocation() {
      const caller = internalBinding("util").getCallSites(3)[2];
      return caller && [caller.lineNumber, caller.column, caller.scriptName];
    },
    // this engine doesn't say how far into its line a call is
    getCallSites(count) {
      const lines = new Error().stack.split("\n").slice(2);
      const sites = [];
      for (const line of lines) {
        const [, functionName = "", scriptName, lineNumber = "0"] =
          /^    at (?:(.*) \()?(.*?)(?::(\d+))?\)?$/.exec(line) ?? [];
        if (scriptName === undefined || sites.length === count) break;
        sites.push({
          functionName,
          scriptId: "0",
          scriptName,
          lineNumber: Number(lineNumber),
          columnNumber: 1,
          column: 1,
        });
      }
      return sites;
    },
    isInsideNodeModules: () => false,
    isConstructor(value) {
      try {
        Reflect.construct(Object, [], value);
        return true;
      } catch {
        return false;
      }
    },
    guessHandleType: (fd) => handleKinds.indexOf(native.kindOf(fd)),
    // defines getters that load a module the first time one of its names is read
    defineLazyProperties(target, id, keys, enumerable = true) {
      const descriptors = { __proto__: null };
      let mod;
      for (const key of keys) {
        let lazyLoadedValue;
        const set = (value) => {
          Object.defineProperty(target, key, {
            __proto__: null,
            writable: true,
            value,
          });
        };
        Object.defineProperty(set, "name", { __proto__: null, value: `set ${key}` });
        const get = () => {
          mod ??= loadAnywhere(id);
          if (lazyLoadedValue === undefined) {
            lazyLoadedValue = mod[key];
            set(lazyLoadedValue);
          }
          return lazyLoadedValue;
        };
        Object.defineProperty(get, "name", { __proto__: null, value: `get ${key}` });
        descriptors[key] = {
          __proto__: null,
          enumerable,
          configurable: true,
          get,
          set,
        };
      }
      Object.defineProperties(target, descriptors);
    },
    toUSVString: (string) => string.toWellFormed(),
    getSystemErrorMessage: (code) => uvErrors.get(code)?.[1] ?? `Unknown system error ${code}`,
    sleep() {},
    shouldAbortOnUncaughtToggle: [0],
    privateSymbols: {
      host_defined_option_symbol: Symbol("node:host_defined_option_symbol"),
      ...Object.fromEntries(
        [
          "arrow_message",
          "contextify_context",
          "decorated",
          "entry_point_module",
          "entry_point_promise",
          "exit_info",
          "module_circular_visited",
          "module_export",
          "module_export_names",
          "module_first_parent",
          "module_last_parent",
          "module_source",
          "source_map_data",
          "transfer_mode",
          "untransferable_object",
        ].map((name) => [`${name}_private_symbol`, Symbol(`node:${name}`)]),
      ),
    },
  }),
  uv: () => ({
    errname: (code) => uvErrors.get(code)?.[0] ?? `Unknown system error ${code}`,
    getErrorMap: () => uvErrors,
    getErrorMessage: (code) => uvErrors.get(code)?.[1] ?? `Unknown system error ${code}`,
    ...Object.fromEntries(Array.from(uvErrors, ([code, [name]]) => [`UV_${name}`, code])),
  }),
  buffer: () => ({
    copyArrayBuffer(destination, destinationOffset, source, sourceOffset, count) {
      new Uint8Array(destination, destinationOffset, count).set(
        new Uint8Array(source, sourceOffset, count),
      );
    },
    // compares the bytes of two views and returns -1, 0 or 1
    compare(left, right) {
      const a = new Uint8Array(left.buffer, left.byteOffset, left.byteLength);
      const b = new Uint8Array(right.buffer, right.byteOffset, right.byteLength);
      const { Buffer } = optional("node:buffer") ?? {};
      if (Buffer !== undefined) return Buffer.compare(a, b);
      const length = Math.min(a.length, b.length);
      for (let i = 0; i < length; i++) {
        if (a[i] !== b[i]) return a[i] < b[i] ? -1 : 1;
      }
      return a.length === b.length ? 0 : a.length < b.length ? -1 : 1;
    },
  }),
  os: () => ({}),
  constants: () => ({
    os: optional("node:os")?.constants ?? { signals: {}, errno: {}, priority: {} },
    fs: fsConstants,
    crypto: {},
    zlib: zlibConstants,
    trace: {},
  }),
  config: () => ({ hasIntl: false, hasInspector: false, noBrowserGlobals: false }),
  icu: () => ({}),
  messaging: () => ({
    get DOMException() {
      return optional("spark:domexception")?.DOMException;
    },
  }),
  profiler: () => ({}),
  string_decoder: () => ({
    encodings: ["ascii", "utf8", "base64", "utf16le", "latin1", "hex", "buffer", "base64url"],
  }),
  async_wrap: asyncWrapBinding,
  task_queue: () => ({
    enqueueMicrotask: native.enqueueMicrotask,
  }),
  symbols: () => ({
    messaging_clone_symbol: transferable.kClone,
    messaging_deserialize_symbol: transferable.kDeserialize,
    messaging_transfer_symbol: transferable.kTransfer,
    messaging_transfer_list_symbol: transferable.kTransferList,
    ...Object.fromEntries(
      [
        "async_id_symbol", "async_local_storage_context_symbol", "embedder_module_hdo",
        "handle_onclose", "imported_cjs_symbol", "no_message_symbol", "oninit",
        "onpskexchange", "owner_symbol", "resource_symbol", "source_text_module_default_hdo",
        "trigger_async_id_symbol", "vm_context_no_contextify",
        "vm_dynamic_import_default_internal", "vm_dynamic_import_main_context_default",
        "vm_dynamic_import_missing_flag", "vm_dynamic_import_no_callback",
      ].map((name) => [name, Symbol(name)]),
    ),
  }),
  errors: () => ({
    exitCodes: { kNoFailure: 0, kGenericUserError: 1 },
    triggerUncaughtException(error, fromPromise) {
      const result = loop.uncaught(error, fromPromise);
      if (!result.taken) loop.die(result.code);
    },
  }),
};

// maps errno to [name, message], using libuv's numbering on linux
const uvErrors = new Map([
  [-7, ["E2BIG", "argument list too long"]],
  [-13, ["EACCES", "permission denied"]],
  [-98, ["EADDRINUSE", "address already in use"]],
  [-99, ["EADDRNOTAVAIL", "address not available"]],
  [-11, ["EAGAIN", "resource temporarily unavailable"]],
  [-9, ["EBADF", "bad file descriptor"]],
  [-16, ["EBUSY", "resource busy or locked"]],
  [-125, ["ECANCELED", "operation canceled"]],
  [-103, ["ECONNABORTED", "software caused connection abort"]],
  [-111, ["ECONNREFUSED", "connection refused"]],
  [-104, ["ECONNRESET", "connection reset by peer"]],
  [-17, ["EEXIST", "file already exists"]],
  [-14, ["EFAULT", "bad address in system call argument"]],
  [-113, ["EHOSTUNREACH", "host is unreachable"]],
  [-4, ["EINTR", "interrupted system call"]],
  [-22, ["EINVAL", "invalid argument"]],
  [-5, ["EIO", "i/o error"]],
  [-106, ["EISCONN", "socket is already connected"]],
  [-21, ["EISDIR", "illegal operation on a directory"]],
  [-40, ["ELOOP", "too many symbolic links encountered"]],
  [-24, ["EMFILE", "too many open files"]],
  [-36, ["ENAMETOOLONG", "name too long"]],
  [-100, ["ENETDOWN", "network is down"]],
  [-101, ["ENETUNREACH", "network is unreachable"]],
  [-23, ["ENFILE", "file table overflow"]],
  [-2, ["ENOENT", "no such file or directory"]],
  [-12, ["ENOMEM", "not enough memory"]],
  [-28, ["ENOSPC", "no space left on device"]],
  [-38, ["ENOSYS", "function not implemented"]],
  [-107, ["ENOTCONN", "socket is not connected"]],
  [-20, ["ENOTDIR", "not a directory"]],
  [-39, ["ENOTEMPTY", "directory not empty"]],
  [-88, ["ENOTSOCK", "socket operation on non-socket"]],
  [-95, ["ENOTSUP", "operation not supported on socket"]],
  [-1, ["EPERM", "operation not permitted"]],
  [-32, ["EPIPE", "broken pipe"]],
  [-34, ["ERANGE", "result too large"]],
  [-30, ["EROFS", "read-only file system"]],
  [-29, ["ESPIPE", "invalid seek"]],
  [-3, ["ESRCH", "no such process"]],
  [-110, ["ETIMEDOUT", "connection timed out"]],
  [-6, ["ENXIO", "no such device or address"]],
  [-19, ["ENODEV", "no such device"]],
  [-25, ["ENOTTY", "inappropriate ioctl for device"]],
  [-27, ["EFBIG", "file too large"]],
  [-31, ["EMLINK", "too many links"]],
  [-61, ["ENODATA", "no data available"]],
  [-71, ["EPROTO", "protocol error"]],
  [-75, ["EOVERFLOW", "value too large for defined data type"]],
  [-84, ["EILSEQ", "illegal byte sequence"]],
  [-89, ["EDESTADDRREQ", "destination address required"]],
  [-90, ["EMSGSIZE", "message too long"]],
  [-91, ["EPROTOTYPE", "protocol wrong type for socket"]],
  [-92, ["ENOPROTOOPT", "protocol not available"]],
  [-93, ["EPROTONOSUPPORT", "protocol not supported"]],
  [-94, ["ESOCKTNOSUPPORT", "socket type not supported"]],
  [-97, ["EAFNOSUPPORT", "address family not supported"]],
  [-105, ["ENOBUFS", "no buffer space available"]],
  [-108, ["ESHUTDOWN", "cannot send after transport endpoint shutdown"]],
  [-112, ["EHOSTDOWN", "host is down"]],
  [-114, ["EALREADY", "connection already in progress"]],
  [-49, ["EUNATCH", "protocol driver not attached"]],
  [-121, ["EREMOTEIO", "remote I/O error"]],
  [-3000, ["EAI_ADDRFAMILY", "address family not supported"]],
  [-3001, ["EAI_AGAIN", "temporary failure"]],
  [-3002, ["EAI_BADFLAGS", "bad ai_flags value"]],
  [-3003, ["EAI_CANCELED", "request canceled"]],
  [-3004, ["EAI_FAIL", "permanent failure"]],
  [-3005, ["EAI_FAMILY", "ai_family not supported"]],
  [-3006, ["EAI_MEMORY", "out of memory"]],
  [-3007, ["EAI_NODATA", "no address"]],
  [-3008, ["EAI_NONAME", "unknown node or service"]],
  [-3009, ["EAI_OVERFLOW", "argument buffer overflow"]],
  [-3010, ["EAI_SERVICE", "service not available for socket type"]],
  [-3011, ["EAI_SOCKTYPE", "socket type not supported"]],
  [-3013, ["EAI_BADHINTS", "invalid value for hints"]],
  [-3014, ["EAI_PROTOCOL", "resolved protocol is unknown"]],
  [-4080, ["ECHARSET", "invalid Unicode character"]],
  [-4094, ["UNKNOWN", "unknown error"]],
  [-26, ["ETXTBSY", "text file is busy"]],
  [-18, ["EXDEV", "cross-device link not permitted"]],
  [-4095, ["EOF", "end of file"]],
]);

const uvNumbers = new Map([...uvErrors].map(([errno, [name]]) => [name, errno]));

// libuv's number for an error's code, which is what node's errors carry
const errnoOf = (code) => uvNumbers.get(code) ?? -4094;

// every other port's files, and its stand-ins for modules it has no file for,
// so we can find a name in whichever port holds it. We try other ports' files,
// then this port, then other ports' stand-ins
const fileLoaders = (loop.fileLoaders ??= []);
const standInLoaders = [];

function addLoader(files, standIns) {
  fileLoaders.push(files);
  standInLoaders.push(standIns);
}

function missing(error) {
  return String(error?.message).startsWith("no module ");
}

// a port may answer a name by asking here again, so we don't ask it twice for
// the same name
const asking = new Set();

function fromFiles(id) {
  for (let i = fileLoaders.length - 1; i >= 0; i--) {
    try {
      return fileLoaders[i](id);
    } catch (error) {
      if (!missing(error)) throw error;
    }
  }
  return undefined;
}

function fromHolder(id) {
  const holder = holders.get(id);
  if (holder === undefined || asking.has(id) || !loop.modules.has(holder)) {
    return undefined;
  }
  asking.add(id);
  try {
    loop.modules.load(holder);
  } finally {
    asking.delete(id);
  }
  return fromFiles(id);
}

function loadAnywhere(id) {
  const found = fromFiles(id) ?? fromHolder(id);
  if (found !== undefined) return found;
  try {
    return own(id);
  } catch (error) {
    if (!missing(error)) throw error;
  }
  for (let i = standInLoaders.length - 1; i >= 0; i--) {
    const key = `${i}:${id}`;
    if (asking.has(key)) continue;
    asking.add(key);
    try {
      return standInLoaders[i](id);
    } catch (error) {
      if (!missing(error)) throw error;
    } finally {
      asking.delete(key);
    }
  }
  if (!id.startsWith("internal/")) {
    const name = loop.modules.find("node:" + id);
    if (name !== undefined) return loop.modules.load(name);
  }
  throw new Error("no module " + id + " in any port");
}

// which builtin holds each of node's files, for the ones that haven't loaded
const holders = new Map(
  Object.entries({
    "node:assert": ["assert", "internal/assert/assertion_error", "internal/assert/utils"],
    "node:child_process": [
      "internal/child_process", "internal/child_process/serialization",
      "internal/socket_list",
    ],
    "node:cluster": [
      "internal/cluster/child", "internal/cluster/primary",
      "internal/cluster/round_robin_handle", "internal/cluster/shared_handle",
      "internal/cluster/utils", "internal/cluster/worker",
    ],
    "node:dgram": ["internal/dgram"],
    "node:dns": [
      "internal/dns/callback_resolver", "internal/dns/promises",
      "internal/dns/utils",
    ],
    "node:net": ["internal/net", "internal/stream_base_commons"],
    "node:readline": [
      "internal/readline/callbacks", "internal/readline/emitKeypressEvents",
      "internal/readline/interface", "internal/readline/promises",
      "internal/readline/utils", "internal/repl/history",
    ],
    "node:console": [
      "console", "internal/cli_table", "internal/console/constructor",
      "internal/console/global",
    ],
    "node:events": [
      "events", "internal/events/abort_listener", "internal/events/symbols",
      "internal/fixed_queue",
    ],
    "node:async_hooks": [
      "internal/promise_hooks",
      ...["async_context_frame", "async_hooks", "run_scope"].map(
        (name) => `internal/async_local_storage/${name}`,
      ),
    ],
    "node:fs": [
      "fs", "internal/fs/cp/cp", "internal/fs/dir", "internal/fs/glob",
      "internal/fs/promises", "internal/fs/read/context",
      "internal/fs/recursive_watch", "internal/fs/rimraf",
      "internal/fs/streams", "internal/fs/sync_write_stream",
      "internal/fs/utils", "internal/fs/watchers",
    ],
    "node:module": [
      "internal/modules/cjs/loader", "internal/modules/customization_hooks",
      "internal/modules/esm/get_format", "internal/modules/esm/resolve",
      "internal/modules/helpers", "internal/modules/package_json_reader",
      "internal/modules/package_map",
    ],
    "node:process": ["internal/process/per_thread", "internal/process/warning"],
    "node:stream": [
      "stream", "stream/consumers", "stream/promises",
      ...[
        "compose", "destroy", "duplex", "duplexify", "duplexpair", "from",
        "lazy_transform", "legacy", "operators", "passthrough", "pipeline",
        "readable", "state", "transform", "utils", "writable",
      ].map((name) => `internal/streams/${name}`),
    ],
    "node:stream/web": [
      "stream/web",
      ...[
        "adapters", "compression", "encoding", "queuingstrategies",
        "readablestream", "transfer", "transformstream", "util",
        "writablestream",
      ].map((name) => `internal/webstreams/${name}`),
    ],
    "node:timers": [
      "timers", "timers/promises", "internal/timers", "internal/linkedlist",
      "internal/priority_queue",
    ],
    "node:url": ["internal/url"],
    "node:util": [
      "util", "internal/assert/myers_diff", "internal/mime",
      "internal/util/comparisons", "internal/util/debounce",
      "internal/util/diff", "internal/util/parse_args/parse_args",
      "internal/util/parse_args/utils", "internal/util/throttle",
    ],
    "node:worker_threads": ["internal/worker/io"],
    "node:crypto": [
      "crypto", "internal/crypto/hash", "internal/crypto/hashnames",
      "internal/crypto/random", "internal/crypto/util",
    ],
    "node:zlib": ["zlib"],
    "spark:blob": ["blob", "internal/blob", "internal/file"],
    "spark:dom_events": ["internal/abort_controller", "internal/event_target"],
  }).flatMap(([holder, ids]) => ids.map((id) => [id, holder])),
);

const handleKinds = ["TCP", "TTY", "UDP", "FILE", "PIPE", "UNKNOWN"];
const madeBindings = new Map();

// the builtins that add the bindings a test can ask for first
const bindingHomes = {
  __proto__: null,
  cares_wrap: "spark:handles",
  fs: "node:fs",
  js_stream: "spark:handles",
  messaging: "node:worker_threads",
  pipe_wrap: "spark:handles",
  process_wrap: "spark:handles",
  serdes: "spark:serdes",
  signal_wrap: "spark:handles",
  spawn_sync: "spark:handles",
  stream_wrap: "spark:handles",
  tcp_wrap: "spark:handles",
  tty_wrap: "spark:handles",
  udp_wrap: "spark:handles",
  v8: "node:v8",
  worker: "node:worker_threads",
};

function internalBinding(name) {
  if (madeBindings.has(name)) return madeBindings.get(name);
  const home = bindingHomes[name];
  if (!(name in bindings) && loop.modules.has(home)) loop.modules.load(home);
  if (!(name in bindings)) {
    const error = new Error("No such binding: " + name);
    error.code = "ERR_INVALID_MODULE";
    throw error;
  }
  const made = bindings[name]();
  madeBindings.set(name, made);
  return made;
}

// the `process` the files see, built on the real one if it was passed
let seenProcess;
function processForFiles() {
  if (seenProcess !== undefined) return seenProcess;
  const real = optional("node:process");
  if (real?.emitWarning !== undefined) return (seenProcess = real);
  seenProcess = {
    __proto__: real ?? null,
    env: real?.env ?? {},
    platform: real?.platform ?? "linux",
    versions: real?.versions ?? {},
    execArgv: [],
    nextTick(callback, ...args) {
      loop.nextTick(() => callback(...args));
    },
    emitWarning(...args) {
      real?.emitWarning?.(...args);
    },
    cwd: () => real?.cwd?.() ?? "/",
  };
  return seenProcess;
}

// how node's own objects are cloned and transferred. Node marks them with a
// property that scripts can't see, and we keep the marks here
const transferable = {
  modes: new WeakMap(),
  pinned: new WeakSet(),
  kTransferable: 1,
  kCloneable: 2,
  kClone: Symbol("messaging_clone_symbol"),
  kDeserialize: Symbol("messaging_deserialize_symbol"),
  kTransfer: Symbol("messaging_transfer_symbol"),
  kTransferList: Symbol("messaging_transfer_list_symbol"),
  setup() {},
  markTransferMode(object, cloneable = false, moves = false) {
    if (object === null) return;
    if (typeof object !== "object" && typeof object !== "function") return;
    transferable.modes.set(object, (cloneable ? 2 : 0) | (moves ? 1 : 0));
  },
  isPinned: (object) => transferable.pinned.has(object),
  structuredClone: (...args) =>
    loop.modules.load("spark:structured_clone").structuredClone(...args),
};

// ---- async_hooks ----

const {
  async_id_symbol: kAsyncId,
  resource_symbol: kResource,
  trigger_async_id_symbol: kTriggerId,
} = internalBinding("symbols");

// Every resource gets an id, but node's own file, which follows those from one
// callback to the next and runs hooks, is only used once something asks for an id
// or sets a hook. Up to then there is no more than the resource whose callback
// runs now, and those outside it
let tracked;
let lastId = 1;
let running = loop.inMain ? { [kAsyncId]: 1, [kTriggerId]: 0 } : undefined;
const outer = [];
let depth = 0;
loop.mainEnded = () => {
  if (tracked === undefined) asyncHooks.clearAsyncIdStack();
  else tracked.popAsyncContext(1);
};

function track() {
  if (tracked !== undefined) return tracked;
  loop.modules.load("node:async_hooks");
  const node = fromFiles("internal/async_hooks/tracked");
  asyncWrapBinding().async_id_fields[kAsyncIdCounter] = lastId;
  const contexts = running === undefined ? [] : [...outer.slice(0, depth), running];
  asyncHooks.clearAsyncIdStack();
  tracked = node;
  asyncHooks.on = true;
  for (const resource of contexts) {
    const asyncId = idOf(resource);
    const triggerId = resource[kTriggerId] ?? resource[timers.trigger_async_id_symbol];
    tracked.pushAsyncContext(asyncId, triggerId, asyncId === 1 ? {} : resource);
  }
  return tracked;
}

// node:timers puts its internals here, as timers have their ids under symbols of
// their own
let timers;
const idOf = (resource) => resource[kAsyncId] ?? resource[timers.async_id_symbol];

const hookConstants = {
  kInit: 0,
  kBefore: 1,
  kAfter: 2,
  kDestroy: 3,
  kPromiseResolve: 4,
  kTotals: 5,
  kCheck: 6,
  kStackLength: 7,
  kUsesExecutionAsyncResource: 8,
  kExecutionAsyncId: 0,
  kTriggerAsyncId: 1,
  kAsyncIdCounter: 2,
  kDefaultTriggerAsyncId: 3,
};
const { kAsyncIdCounter, kDestroy, kStackLength } = hookConstants;

const asyncProviders = () => [
  "NONE", "DIRHANDLE", "DNSCHANNEL", "ELDHISTOGRAM", "FILEHANDLE", "FILEHANDLECLOSEREQ",
  "BLOBREADER", "FSEVENTWRAP", "FSREQCALLBACK", "FSREQPROMISE", "GETADDRINFOREQWRAP",
  "GETNAMEINFOREQWRAP", "HEAPSNAPSHOT", "HTTP2SESSION", "HTTP2STREAM", "HTTP2PING",
  "HTTP2SETTINGS", "HTTPINCOMINGMESSAGE", "HTTPCLIENTREQUEST", "LOCKS", "DTLS_ENDPOINT",
  "DTLS_SESSION", "JSSTREAM", "MESSAGEPORT", "PIPECONNECTWRAP", "PIPESERVERWRAP", "PIPEWRAP",
  "PROCESSWRAP", "PROMISE", "QUERYWRAP", "QUIC_ENDPOINT", "QUIC_LOGSTREAM", "QUIC_SESSION",
  "QUIC_STREAM", "QUIC_UDP", "SHUTDOWNWRAP", "SIGNALWRAP", "STATWATCHER", "STREAMPIPE",
  "TCPCONNECTWRAP", "TCPSERVERWRAP", "TCPWRAP", "TTYWRAP", "UDPSENDWRAP", "UDPWRAP",
  "SIGINTWATCHDOG", "WORKER", "WORKERCPUPROFILE", "WORKERCPUUSAGE", "WORKERHEAPPROFILE",
  "WORKERHEAPSNAPSHOT", "WORKERHEAPSTATISTICS", "WRITEWRAP", "ZLIB", "CHECKPRIMEREQUEST",
  "PBKDF2REQUEST", "KEYPAIRGENREQUEST", "KEYGENREQUEST", "KEYEXPORTREQUEST", "ARGON2REQUEST",
  "CIPHERREQUEST", "DERIVEBITSREQUEST", "HASHREQUEST", "RANDOMBYTESREQUEST",
  "RANDOMPRIMEREQUEST", "SCRYPTREQUEST", "SIGNREQUEST", "TLSWRAP", "VERIFYREQUEST",
];

const hookSymbols = {
  init_symbol: Symbol("init"),
  before_symbol: Symbol("before"),
  after_symbol: Symbol("after"),
  destroy_symbol: Symbol("destroy"),
  promise_resolve_symbol: Symbol("promiseResolve"),
  async_local_storage_context_symbol: Symbol("kAsyncLocalStorageContext"),
};
const kNoPromiseHook = Symbol("kNoPromiseHook");

// node's internal/async_hooks as its other files see it
const asyncHooks = {
  __proto__: null,
  on: false,
  setTimers(internals) {
    timers = internals;
  },
  symbols: { ...internalBinding("symbols"), ...hookSymbols },
  constants: hookConstants,
  kNoPromiseHook,
  asyncWrap: {
    get Providers() {
      return Object.fromEntries(asyncProviders().map((name, number) => [name, number]));
    },
  },
  get nativeHooks() {
    return track().nativeHooks;
  },
  newAsyncId() {
    return tracked === undefined ? ++lastId : tracked.newAsyncId();
  },
  getOrSetAsyncId(object) {
    if (Object.hasOwn(object, kAsyncId)) return object[kAsyncId];
    return (object[kAsyncId] = asyncHooks.newAsyncId());
  },
  getDefaultTriggerAsyncId() {
    if (tracked !== undefined) return tracked.getDefaultTriggerAsyncId();
    return running === undefined ? 0 : idOf(running);
  },
  defaultTriggerAsyncIdScope(asyncId, block, ...args) {
    if (tracked === undefined) return block(...args);
    return tracked.defaultTriggerAsyncIdScope(asyncId, block, ...args);
  },
  clearDefaultTriggerAsyncId() {
    tracked?.clearDefaultTriggerAsyncId();
  },
  emitInit(...args) {
    tracked?.emitInit(...args);
  },
  emitBefore(asyncId, triggerAsyncId, resource) {
    if (tracked !== undefined) tracked.emitBefore(asyncId, triggerAsyncId, resource);
    else {
      if (running !== undefined) outer[depth++] = running;
      running = resource;
    }
  },
  emitAfter(asyncId) {
    if (tracked !== undefined) tracked.emitAfter(asyncId);
    else leaveResource();
  },
  emitDestroy(asyncId) {
    tracked?.emitDestroy(asyncId);
  },
  tellDestroyed,
  // after a callback that threw, where the error goes on to the caller
  leave(asyncId) {
    if (tracked !== undefined) tracked.popAsyncContext(asyncId);
    else leaveResource();
  },
  hasAsyncIdStack: () =>
    tracked === undefined ? running !== undefined : tracked.hasAsyncIdStack(),
  clearAsyncIdStack() {
    if (tracked !== undefined) tracked.clearAsyncIdStack();
    running = undefined;
    outer.length = depth = 0;
  },
  enabledHooksExist: () => tracked !== undefined && tracked.enabledHooksExist(),
  initHooksExist: () => tracked !== undefined && tracked.initHooksExist(),
  afterHooksExist: () => tracked !== undefined && tracked.afterHooksExist(),
  destroyHooksExist: () => tracked !== undefined && tracked.destroyHooksExist(),
};
// these only make sense with node's own
for (const name of [
  "disableHooks", "enableHooks", "executionAsyncId", "executionAsyncResource",
  "getHookArrays", "popAsyncContext", "pushAsyncContext", "registerDestroyHook",
  "triggerAsyncId", "updatePromiseHookMode", "useDomainTrampoline",
]) {
  asyncHooks[name] = { [name]: (...args) => track()[name](...args) }[name];
}

function leaveResource() {
  if (depth === 0) running = undefined;
  else {
    running = outer[--depth];
    outer[depth] = undefined;
  }
}

// ids whose `destroy` is still to be told, which waits for the loop
let destroyed = [];
function tellDestroyed() {
  while (destroyed.length > 0) {
    const ids = destroyed;
    destroyed = [];
    for (const id of ids) tracked.nativeHooks.destroy(id);
  }
}
function queueDestroyAsyncId(id) {
  if (asyncWrapBinding().async_hook_fields[kDestroy] === 0) return;
  if (destroyed.length === 0) {
    loop.modules.load("node:timers");
    module.exports.soon(tellDestroyed, false);
  }
  destroyed.push(id);
  // like node, for programs that make many without going back to the loop
  if (destroyed.length === 16384) native.enqueueMicrotask(tellDestroyed);
}

let promiseHooks = [];
function tellOfPromise(event, promise, parent) {
  const hook = promiseHooks[event];
  if (hook === undefined) return;
  try {
    if (event === 0) hook(promise, parent);
    else hook(promise);
  } catch (error) {
    // the program runs into the same a few calls further on, where it can catch it
    if (isStackOverflow(error)) return;
    internalBinding("errors").triggerUncaughtException(error, false);
  }
}
const isStackOverflow = (error) =>
  error instanceof RangeError && error.message === "Maximum call stack size exceeded";

let asyncWrap;
function asyncWrapBinding() {
  if (asyncWrap !== undefined) return asyncWrap;
  // node has these in memory that its native side can read
  const fields = new Array(9).fill(0);
  const ids = [0, 0, 1, -1];
  const stack = new Array(32).fill(0);
  let registry;
  return (asyncWrap = {
    async_hook_fields: fields,
    async_id_fields: ids,
    async_ids_stack: stack,
    execution_async_resources: [],
    constants: hookConstants,
    Providers: asyncHooks.asyncWrap.Providers,
    names: { ...hookSymbols, kNoPromiseHook },
    setupHooks() {},
    // callbacks go through `makeCallback` whether there are hooks or not
    setCallbackTrampoline() {},
    // what node's own does once its stack is full
    pushAsyncContext(asyncId, triggerAsyncId) {
      const offset = fields[kStackLength]++;
      stack[offset * 2] = ids[0];
      stack[offset * 2 + 1] = ids[1];
      ids[0] = asyncId;
      ids[1] = triggerAsyncId;
    },
    popAsyncContext(asyncId) {
      if (fields[kStackLength] === 0) return false;
      if (fields[hookConstants.kCheck] > 0 && ids[0] !== asyncId) {
        const process = processForFiles();
        process._rawDebug(
          `Error: async hook stack has become corrupted (actual: ${ids[0]}, expected: ${asyncId})`,
        );
        process.reallyExit(1);
      }
      const offset = --fields[kStackLength];
      ids[0] = stack[offset * 2];
      ids[1] = stack[offset * 2 + 1];
      asyncWrap.execution_async_resources.length = offset;
      return offset > 0;
    },
    executionAsyncResource: (index) => asyncWrap.execution_async_resources[index],
    clearAsyncIdStack() {
      fields[kStackLength] = 0;
      ids[0] = 0;
      ids[1] = 0;
      asyncWrap.execution_async_resources.length = 0;
    },
    queueDestroyAsyncId,
    registerDestroyHook(object, asyncId, state) {
      registry ??= new FinalizationRegistry(({ asyncId, state }) => {
        if (!state?.destroyed) queueDestroyAsyncId(asyncId);
      });
      registry.register(object, { asyncId, state });
    },
    setPromiseHooks(...hooks) {
      promiseHooks = hooks;
      const isSet = hooks.some((hook) => hook !== undefined);
      native.watchPromises(isSet ? tellOfPromise : undefined);
    },
    getPromiseHooks: () => [0, 1, 2, 3].map((event) => promiseHooks[event]),
  });
}

// calls a function of an object with a native side, as node's loop would. Both
// the async context and what runs now are left as they are if it throws, for the
// listeners of uncaughtException
let makeCallback;
// tells a request what came of it, after which it's over
let completeRequest;

// what every object of node's that has a native side is
class AsyncWrap {
  #asyncId = -1;
  #triggerId = -1;
  #provider;
  // the async context that its callbacks run in
  #frame;
  // whether its end was told of, for when it's collected
  #end;

  static {
    makeCallback = (wrap, callback, args) => {
      const prior = native.setContext(wrap.#frame);
      const asyncId = wrap.#asyncId;
      if (tracked !== undefined) tracked.emitBefore(asyncId, wrap.#triggerId, wrap);
      else {
        if (running !== undefined) outer[depth++] = running;
        running = wrap;
      }
      const result = Reflect.apply(callback, wrap, args);
      if (tracked !== undefined) tracked.emitAfter(asyncId);
      else leaveResource();
      native.setContext(prior);
      return result;
    };
    completeRequest = (request, args) => {
      if (tracked === undefined) {
        makeCallback(request, request.oncomplete, args);
        if (tracked !== undefined) request.endAsync();
        return;
      }
      try {
        makeCallback(request, request.oncomplete, args);
      } finally {
        request.endAsync();
      }
    };
  }

  constructor(provider) {
    if (provider !== undefined) this.beginAsync(provider, this);
  }
  get [kAsyncId]() {
    return this.#asyncId;
  }
  get [kTriggerId]() {
    return this.#triggerId;
  }
  get frame() {
    return this.#frame;
  }
  getAsyncId() {
    return this.#asyncId;
  }
  getProviderType() {
    return Math.max(asyncProviders().indexOf(this.#provider), 0);
  }
  asyncReset(resource) {
    this.endAsync();
    this.beginAsync(this.#provider, resource);
  }
  beginAsync(provider, resource) {
    this.#provider = provider;
    this.#frame = native.getContext();
    if (resource !== this) this[kResource] = resource;
    if (tracked === undefined) {
      this.#asyncId = ++lastId;
      this.#triggerId = running === undefined ? 0 : idOf(running);
      return;
    }
    const asyncId = tracked.newAsyncId();
    const triggerId = tracked.getDefaultTriggerAsyncId();
    this.#asyncId = asyncId;
    this.#triggerId = triggerId;
    tracked.emitInit(asyncId, provider, triggerId, resource);
    if (!tracked.destroyHooksExist()) return;
    this.#end = { destroyed: false };
    asyncWrapBinding().registerDestroyHook(this, asyncId, this.#end);
  }
  endAsync() {
    if (tracked !== undefined) {
      if (this.#end !== undefined) this.#end.destroyed = true;
      tracked.emitDestroy(this.#asyncId);
    }
    this.#asyncId = -1;
    // this may be kept to be used again, and then it mustn't keep those
    this.#frame = undefined;
    if (kResource in this) this[kResource] = this;
  }
}

// the same for a callback that javascript waits for, and gets the error of
function callInside(wrap, callback, args) {
  const prior = native.getContext();
  try {
    return makeCallback(wrap, callback, args);
  } catch (error) {
    native.setContext(prior);
    asyncHooks.leave(wrap.getAsyncId());
    throw error;
  }
}

function queueMicrotask(callback) {
  if (typeof callback !== "function") {
    load("internal/validators").validateFunction(callback, "callback");
  }
  if (tracked === undefined || !tracked.enabledHooksExist()) {
    native.enqueueMicrotask(callback);
    return;
  }
  const { AsyncResource } = loop.modules.load("node:async_hooks");
  const resource = new AsyncResource("Microtask", { requireManualDestroy: true });
  resource.callback = callback;
  native.enqueueMicrotask(() => {
    resource.runInAsyncScope(() => {
      try {
        const { callback } = resource;
        callback();
      } finally {
        resource.emitDestroy();
      }
    });
  });
}

const shims = {
  // node runs this once at startup
  afterLoad: {
    "internal/util/debuglog": (debuglog) =>
      debuglog.initializeDebugEnv(processForFiles().env.NODE_DEBUG),
  },
  process: processForFiles,
  primordials,
  internalBinding,
  buffer: () => optional("node:buffer") ?? {},
  path: () => optional("node:path") ?? {},
  vm: () => optional("node:vm"),
  util: () => ({
    ...load("internal/util/inspect"),
    getSystemErrorName: (error) => load("internal/util").getSystemErrorName(error),
  }),
  "internal/perf/observe": () => ({
    hasObserver: () => false,
    startPerf() {},
    stopPerf() {},
  }),
  "internal/encoding": () => {
    const has = loop.modules.has("spark:encoding");
    const { TextEncoder, TextDecoder } = has ? loop.modules.load("spark:encoding") : {};
    return {
      TextEncoder,
      TextDecoder,
      getUtf8Decoder: () => new TextDecoder(),
    };
  },
  "internal/url": () => {
    optional("node:url");
    return fromFiles("internal/url") ?? {};
  },
  "internal/options": () => ({
    getOptionValue,
    getEmbedderOptions: () => ({}),
    getOptionsAsFlagsFromBinding,
    refreshOptions() {},
    getAllowUnauthorized: () =>
      processForFiles().env.NODE_TLS_REJECT_UNAUTHORIZED === "0",
  }),
  "internal/process/task_queues": () => ({ queueMicrotask }),
  "internal/process/warning": () => ({
    emitWarning: (...args) => processForFiles().emitWarning(...args),
    emitWarningSync: (...args) => processForFiles().emitWarning(...args),
  }),
  "internal/process/execution": () => ({}),
  "internal/util/trace_sigint": () => ({
    setTraceSigInt() {
      throw new (load("internal/errors").codes.ERR_FEATURE_UNAVAILABLE_ON_PLATFORM)("util.setTraceSigInt()");
    },
  }),
  "internal/deps/minimatch/index": () => require("spark:minimatch"),
  "internal/source_map/source_map_cache": () => ({ findSourceMap: () => undefined }),
  "internal/trace_events": () => ({
    usePerfetto: false,
    isTraceCategoryEnabled: () => false,
    categoryEnabledChecker: () => () => false,
    nodeTraceEventCategory: (category) => `node,${category}`,
    kAsyncBegin: 98,
    kAsyncEnd: 101,
    kSyncBegin: 66,
    kSyncEnd: 69,
    kTraceCount: 67,
    kTraceInstant: 110,
    trace() {},
  }),
  "internal/async_hooks": () => asyncHooks,
  "internal/async_context_frame": () => {
    const enabled = getOptionValue("--async-context-frame");
    const none = () => undefined;
    class AsyncContextFrame extends Map {
      static enabled = enabled;
      static current = enabled ? native.getContext : none;
      static set = enabled ? native.setContext : none;
      static exchange = enabled ? native.setContext : none;
      static disable(storage) {
        AsyncContextFrame.current()?.disable(storage);
      }
      constructor(storage, data) {
        super(AsyncContextFrame.current());
        this.set(storage, data);
      }
      disable(storage) {
        this.delete(storage);
      }
    }
    return AsyncContextFrame;
  },
  "internal/worker/js_transferable": () => transferable,
  "internal/bootstrap/realm": () => ({
    BuiltinModule: { exists: () => false, canBeRequiredByUsers: () => false },
  }),
  "internal/modules/helpers": () => ({
    getRequireStack: (parent) => loadAnywhere("internal/modules/helpers").getRequireStack(parent),
    urlToFilename: (url) => loadAnywhere("internal/modules/helpers").urlToFilename(url),
  }),
  "internal/crypto/keys": () => ({
    isCryptoKey: () => false,
    isKeyObject: () => false,
  }),
  "internal/v8/startup_snapshot": () => ({
    namespace: {
      addSerializeCallback() {},
      addDeserializeCallback() {},
      isBuildingSnapshot: () => false,
    },
  }),
};

// node's command line options that aren't plain switches that start off
const optionDefaults = {
  __proto__: null,
  "--eval": null,
  "--stack-trace-limit": 10,
  "--max-http-header-size": 16384,
  "--network-family-autoselection-attempt-timeout": 500,
  "--secure-heap": 0,
  "--secure-heap-min": 2,
  "--heapsnapshot-near-heap-limit": 0,
  "--test-concurrency": 0,
  "--test-timeout": 0,
  "--test-random-seed": 0,
  "--test-coverage-lines": 0,
  "--test-coverage-branches": 0,
  "--test-coverage-functions": 0,
  "--test-isolation": "process",
  "--watch-kill-signal": "SIGTERM",
  "--tls-cipher-list": [
    "TLS_AES_256_GCM_SHA384", "TLS_CHACHA20_POLY1305_SHA256",
    "TLS_AES_128_GCM_SHA256", "ECDHE-RSA-AES128-GCM-SHA256",
    "ECDHE-ECDSA-AES128-GCM-SHA256", "ECDHE-RSA-AES256-GCM-SHA384",
    "ECDHE-ECDSA-AES256-GCM-SHA384", "DHE-RSA-AES128-GCM-SHA256",
    "ECDHE-RSA-AES128-SHA256", "DHE-RSA-AES128-SHA256",
    "ECDHE-RSA-AES256-SHA384", "DHE-RSA-AES256-SHA384",
    "ECDHE-RSA-AES256-SHA256", "DHE-RSA-AES256-SHA256", "HIGH", "!aNULL",
    "!eNULL", "!EXPORT", "!DES", "!RC4", "!MD5", "!PSK", "!SRP", "!CAMELLIA",
  ].join(":"),
};
for (const name of [
  "addons", "async-context-frame", "deprecation", "experimental-detect-module",
  "experimental-global-navigator", "experimental-repl-await",
  "experimental-websocket",
  "global-search-paths", "network-family-autoselection", "require-module",
  "warnings",
]) {
  optionDefaults[`--${name}`] = true;
}
for (const name of [
  "diagnostic-dir", "disable-proto", "dns-result-order",
  "experimental-config-file", "experimental-package-map",
  "heapsnapshot-signal", "icu-data-dir", "input-type", "localstorage-file",
  "openssl-config", "redirect-warnings", "report-dir", "report-filename",
  "test-global-setup", "test-rerun-failures", "test-shard", "title",
  "tls-keylog", "trace-event-categories", "trace-require-module",
  "unhandled-rejections", "vfs-load",
]) {
  optionDefaults[`--${name}`] = "";
}
for (const name of [
  "conditions", "disable-warning", "env-file", "env-file-if-exists",
  "experimental-loader", "experimental-test-tag-filter", "import", "require", "security-revert",
  "test-coverage-exclude", "test-coverage-include", "test-name-pattern",
  "test-reporter", "test-reporter-destination", "test-skip-pattern",
  "watch-path",
]) {
  optionDefaults[`--${name}`] = [];
}

const optionAliases = {
  __proto__: null,
  "-C": "--conditions",
  "-c": "--check",
  "-e": "--eval",
  "-p": "--print",
  "-r": "--require",
  "-v": "--version",
  "--es-module-specifier-resolution": "--experimental-specifier-resolution",
  "--experimental-require-module": "--require-module",
  "--experimental-test-isolation": "--test-isolation",
  "--loader": "--experimental-loader",
};

// reads options as node's own parser does
function parseOptions(args) {
  const values = { __proto__: null };
  for (let i = 0; i < args.length; i++) {
    let name = args[i];
    let value;
    const equals = name.startsWith("--") ? name.indexOf("=") : -1;
    if (equals !== -1) {
      value = name.slice(equals + 1);
      name = name.slice(0, equals);
    }
    if (name.startsWith("--")) name = "--" + name.slice(2).replaceAll("_", "-");
    name = optionAliases[name] ?? name;
    if (name === "-pe" || (name === "--print" && /^[^-]/.test(args[i + 1] ?? ""))) {
      values["--print"] = true;
      name = "--eval";
    }
    if (name.startsWith("--no-")) {
      const turnedOff = "--" + name.slice(5);
      values[optionAliases[turnedOff] ?? turnedOff] = false;
      continue;
    }
    const initial = optionDefaults[name];
    if (initial === undefined || typeof initial === "boolean") {
      values[name] = true;
      continue;
    }
    value ??= args[++i] ?? "";
    if (Array.isArray(initial)) {
      (values[name] ??= []).push(value);
    } else {
      values[name] = typeof initial === "number" ? Number(value) : value;
    }
  }
  return values;
}

let givenOptions;

// the options that were given, as they'd be written on a command line
function getOptionsAsFlagsFromBinding() {
  getOptionValue("--test");
  return Object.entries(givenOptions).flatMap(([name, value]) => {
    if (value === true) return [name];
    if (value === false) return ["--no-" + name.slice(2)];
    return [value].flat().map((item) => `${name}=${item}`);
  });
}

function getOptionValue(name) {
  if (givenOptions === undefined) {
    const real = optional("node:process");
    const fromEnv = real?.env?.NODE_OPTIONS?.match(/\S+/g) ?? [];
    givenOptions = parseOptions([...fromEnv, ...(real?.execArgv ?? [])]);
  }
  if (name.startsWith("--no-")) return !getOptionValue("--" + name.slice(5));
  if (name === "[has_test_random_seed]") return "--test-random-seed" in givenOptions;
  return givenOptions[name] ?? optionDefaults[name] ?? false;
}

const files = {
  "internal/errors": function (module, exports, require, process, primordials, internalBinding) {
    /* eslint node-core/documented-errors: "error" */
    /* eslint node-core/alphabetize-errors: ["error", {checkErrorDeclarations: true}] */
    /* eslint node-core/prefer-util-format-errors: "error" */

    'use strict';

    const {
      AggregateError,
      ArrayIsArray,
      ArrayPrototypeFilter,
      ArrayPrototypeIncludes,
      ArrayPrototypeIndexOf,
      ArrayPrototypeJoin,
      ArrayPrototypeMap,
      ArrayPrototypePush,
      ArrayPrototypeSlice,
      ArrayPrototypeSplice,
      ArrayPrototypeUnshift,
      Error,
      ErrorCaptureStackTrace,
      ErrorPrototypeToString,
      JSONStringify,
      MapPrototypeGet,
      MathAbs,
      MathMax,
      Number,
      NumberIsInteger,
      ObjectAssign,
      ObjectDefineProperties,
      ObjectDefineProperty,
      ObjectGetOwnPropertyDescriptor,
      ObjectIsExtensible,
      ObjectKeys,
      ObjectPrototypeHasOwnProperty,
      RangeError,
      ReflectApply,
      RegExpPrototypeExec,
      SafeArrayIterator,
      SafeMap,
      SafeWeakMap,
      String,
      StringPrototypeEndsWith,
      StringPrototypeIncludes,
      StringPrototypeIndexOf,
      StringPrototypeRepeat,
      StringPrototypeSlice,
      StringPrototypeSplit,
      StringPrototypeStartsWith,
      StringPrototypeToLowerCase,
      Symbol,
      SymbolFor,
      SyntaxError,
      TypeError,
      URIError,
    } = primordials;

    const kIsNodeError = Symbol('kIsNodeError');

    const isWindows = process.platform === 'win32';

    const messages = new SafeMap();
    const codes = {};

    const classRegExp = /^[A-Z][a-zA-Z0-9]*$/;

    const kTypes = [
      'string',
      'function',
      'number',
      'object',
      'Function',
      'Object',
      'boolean',
      'bigint',
      'symbol',
    ];

    const MainContextError = Error;
    const overrideStackTrace = new SafeWeakMap();
    let internalPrepareStackTrace = defaultPrepareStackTrace;

    function defaultPrepareStackTrace(error, trace) {
      let errorString;
      if (kIsNodeError in error) {
        errorString = `${error.name} [${error.code}]: ${error.message}`;
      } else {
        errorString = ErrorPrototypeToString(error);
      }
      if (trace.length === 0) {
        return errorString;
      }
      return `${errorString}\n    at ${trace.join('\n    at ')}`;
    }

    function setInternalPrepareStackTrace(callback) {
      internalPrepareStackTrace = callback;
    }

    function isPermissionModelError(err) {
      return typeof err !== 'number' && err.code && err.code === 'ERR_ACCESS_DENIED';
    }

    function prepareStackTraceCallback(globalThis, error, trace) {
      if (overrideStackTrace.has(error)) {
        const f = overrideStackTrace.get(error);
        overrideStackTrace.delete(error);
        return f(error, trace);
      }

      if (typeof globalThis.Error?.prepareStackTrace === 'function') {
        return globalThis.Error.prepareStackTrace(error, trace);
      }
      if (typeof MainContextError.prepareStackTrace === 'function') {
        return MainContextError.prepareStackTrace(error, trace);
      }

      return internalPrepareStackTrace(error, trace);
    }

    function ErrorPrepareStackTrace(error, trace) {
      return internalPrepareStackTrace(error, trace);
    }

    const aggregateTwoErrors = (innerError, outerError) => {
      if (innerError && outerError && innerError !== outerError) {
        if (Array.isArray(outerError.errors)) {
          outerError.errors.push(innerError);
          return outerError;
        }
        let err;
        if (isErrorStackTraceLimitWritable()) {
          const limit = Error.stackTraceLimit;
          Error.stackTraceLimit = 0;
          err = new AggregateError(new SafeArrayIterator([
            outerError,
            innerError,
          ]), outerError.message);
          Error.stackTraceLimit = limit;
          Error.captureStackTrace(err, aggregateTwoErrors);
        } else {
          err = new AggregateError(new SafeArrayIterator([
            outerError,
            innerError,
          ]), outerError.message);
        }
        err.code = outerError.code;
        return err;
      }
      return innerError || outerError;
    };

    class NodeAggregateError extends AggregateError {
      constructor(errors, message) {
        super(new SafeArrayIterator(errors), message);
        this.code = errors[0]?.code;
      }

      get [kIsNodeError]() {
        return true;
      }

      get ['constructor']() {
        return AggregateError;
      }
    }

    const assert = require('internal/assert');

    let util;

    let internalUtil = null;
    function lazyInternalUtil() {
      internalUtil ??= require('internal/util');
      return internalUtil;
    }

    let internalUtilInspect = null;
    function lazyInternalUtilInspect() {
      internalUtilInspect ??= require('internal/util/inspect');
      return internalUtilInspect;
    }

    let utilColors;
    function lazyUtilColors() {
      utilColors ??= require('internal/util/colors');
      return utilColors;
    }

    let buffer;
    function lazyBuffer() {
      buffer ??= require('buffer').Buffer;
      return buffer;
    }

    function isErrorStackTraceLimitWritable() {
      if (require('internal/v8/startup_snapshot').namespace.isBuildingSnapshot()) {
        return false;
      }

      const desc = Object.getOwnPropertyDescriptor(Error, 'stackTraceLimit');
      if (desc === undefined) {
        return ObjectIsExtensible(Error);
      }

      return ObjectPrototypeHasOwnProperty(desc, 'writable') ?
        desc.writable :
        desc.set !== undefined;
    }

    function inspectWithNoCustomRetry(obj, options) {
      const utilInspect = lazyInternalUtilInspect();

      try {
        return utilInspect.inspect(obj, options);
      } catch {
        return utilInspect.inspect(obj, { ...options, customInspect: false });
      }
    }

    class SystemError extends Error {
      constructor(key, context) {
        super();
        const prefix = getMessage(key, [], this);
        let message = `${prefix}: ${context.syscall} returned ` +
                      `${context.code} (${context.message})`;

        if (context.path !== undefined)
          message += ` ${context.path}`;
        if (context.dest !== undefined)
          message += ` => ${context.dest}`;

        this.code = key;

        Object.defineProperties(this, {
          [kIsNodeError]: {
            __proto__: null,
            value: true,
            enumerable: false,
            writable: false,
            configurable: true,
          },
          name: {
            __proto__: null,
            value: 'SystemError',
            enumerable: false,
            writable: true,
            configurable: true,
          },
          message: {
            __proto__: null,
            value: message,
            enumerable: false,
            writable: true,
            configurable: true,
          },
          info: {
            __proto__: null,
            value: context,
            enumerable: true,
            configurable: true,
            writable: false,
          },
          errno: {
            __proto__: null,
            get() {
              return context.errno;
            },
            set: (value) => {
              context.errno = value;
            },
            enumerable: true,
            configurable: true,
          },
          syscall: {
            __proto__: null,
            get() {
              return context.syscall;
            },
            set: (value) => {
              context.syscall = value;
            },
            enumerable: true,
            configurable: true,
          },
        });

        if (context.path !== undefined) {
          Object.defineProperty(this, 'path', {
            __proto__: null,
            get() {
              return context.path != null ?
                context.path.toString() : context.path;
            },
            set: (value) => {
              context.path = value ?
                lazyBuffer().from(value.toString()) : undefined;
            },
            enumerable: true,
            configurable: true,
          });
        }

        if (context.dest !== undefined) {
          Object.defineProperty(this, 'dest', {
            __proto__: null,
            get() {
              return context.dest != null ?
                context.dest.toString() : context.dest;
            },
            set: (value) => {
              context.dest = value ?
                lazyBuffer().from(value.toString()) : undefined;
            },
            enumerable: true,
            configurable: true,
          });
        }
      }

      toString() {
        return `${this.name} [${this.code}]: ${this.message}`;
      }

      [Symbol.for('nodejs.util.inspect.custom')](recurseTimes, ctx) {
        return lazyInternalUtilInspect().inspect(this, {
          ...ctx,
          getters: true,
          customInspect: false,
        });
      }
    }

    function makeSystemErrorWithCode(key) {
      return class NodeError extends SystemError {
        constructor(ctx) {
          super(key, ctx);
        }
      };
    }

    class HideStackFramesError extends Error {
    }

    function makeNodeErrorForHideStackFrame(Base, clazz) {
      class HideStackFramesError extends Base {
        constructor(...args) {
          if (isErrorStackTraceLimitWritable()) {
            const limit = Error.stackTraceLimit;
            Error.stackTraceLimit = 0;
            super(...args);
            Error.stackTraceLimit = limit;
          } else {
            super(...args);
          }
        }

        get ['constructor']() {
          return clazz;
        }
      }

      return HideStackFramesError;
    }

    // arc writes a stack's first line when the error is made, which is before it
    // has its code and its message
    function headStack(error) {
      const { stack } = error;
      if (typeof stack !== 'string') return;
      const frames = stack.indexOf('\n    at ');
      Object.defineProperty(error, 'stack', {
        __proto__: null,
        value: `${error.name} [${error.code}]: ${error.message}${frames === -1 ? '' : stack.slice(frames)}`,
        enumerable: false,
        writable: true,
        configurable: true,
      });
    }

    function makeNodeErrorWithCode(Base, key) {
      const msg = messages.get(key);
      const expectedLength = typeof msg !== 'string' ? -1 : getExpectedArgumentLength(msg);

      switch (expectedLength) {
        case 0: {
          class NodeError extends Base {
            code = key;

            constructor(...args) {
              assert(
                args.length === 0,
                `Code: ${key}; The provided arguments length (${args.length}) does not ` +
                  `match the required ones (${expectedLength}).`,
              );
              super(msg);
              headStack(this);
            }

            get ['constructor']() {
              return Base;
            }

            get [kIsNodeError]() {
              return true;
            }

            toString() {
              return `${this.name} [${key}]: ${this.message}`;
            }
          }
          return NodeError;
        }
        case -1: {
          class NodeError extends Base {
            code = key;

            constructor(...args) {
              super();
              Object.defineProperty(this, 'message', {
                __proto__: null,
                value: getMessage(key, args, this),
                enumerable: false,
                writable: true,
                configurable: true,
              });
              headStack(this);
            }

            get ['constructor']() {
              return Base;
            }

            get [kIsNodeError]() {
              return true;
            }

            toString() {
              return `${this.name} [${key}]: ${this.message}`;
            }
          }
          return NodeError;
        }
        default: {

          class NodeError extends Base {
            code = key;

            constructor(...args) {
              assert(
                args.length === expectedLength,
                `Code: ${key}; The provided arguments length (${args.length}) does not ` +
                  `match the required ones (${expectedLength}).`,
              );

              args.unshift(msg);
              super(Reflect.apply(lazyInternalUtilInspect().format, null, args));
              headStack(this);
            }

            get ['constructor']() {
              return Base;
            }

            get [kIsNodeError]() {
              return true;
            }

            toString() {
              return `${this.name} [${key}]: ${this.message}`;
            }
          }
          return NodeError;
        }
      }
    }

    function hideStackFrames(fn) {
      function wrappedFn(...args) {
        try {
          return Reflect.apply(fn, this, args);
        } catch (error) {
          if (Error.stackTraceLimit) {
            const ofNode = error !== null && typeof error === 'object' && kIsNodeError in error;
            if (ofNode) delete error.stack;
            Error.captureStackTrace(error, wrappedFn);
            if (ofNode) headStack(error);
          }
          throw error;
        }
      }
      wrappedFn.withoutStackTrace = fn;
      return wrappedFn;
    }

    function E(sym, val, def, ...otherClasses) {
      messages.set(sym, val);

      const ErrClass = def === SystemError ?
        makeSystemErrorWithCode(sym) :
        makeNodeErrorWithCode(def, sym);

      if (otherClasses.length !== 0) {
        if (otherClasses.includes(HideStackFramesError)) {
          if (otherClasses.length !== 1) {
            otherClasses.forEach((clazz) => {
              if (clazz !== HideStackFramesError) {
                ErrClass[clazz.name] = makeNodeErrorWithCode(clazz, sym);
                ErrClass[clazz.name].HideStackFramesError = makeNodeErrorForHideStackFrame(ErrClass[clazz.name], clazz);
              }
            });
          }
        } else {
          otherClasses.forEach((clazz) => {
            ErrClass[clazz.name] = makeNodeErrorWithCode(clazz, sym);
          });
        }
      }

      if (otherClasses.includes(HideStackFramesError)) {
        ErrClass.HideStackFramesError = makeNodeErrorForHideStackFrame(ErrClass, def);
      }

      codes[sym] = ErrClass;
    }

    function getExpectedArgumentLength(msg) {
      let expectedLength = 0;
      const regex = /%[dfijoOs]/g;
      while (regex.exec(msg) !== null) expectedLength++;
      return expectedLength;
    }

    function getMessage(key, args, self) {
      const msg = messages.get(key);

      if (typeof msg === 'function') {
        assert(
          msg.length <= args.length, // Default options do not count.
          `Code: ${key}; The provided arguments length (${args.length}) does not ` +
            `match the required ones (${msg.length}).`,
        );
        return Reflect.apply(msg, self, args);
      }

      const expectedLength = getExpectedArgumentLength(msg);
      assert(
        expectedLength === args.length,
        `Code: ${key}; The provided arguments length (${args.length}) does not ` +
          `match the required ones (${expectedLength}).`,
      );
      if (args.length === 0)
        return msg;

      args.unshift(msg);
      return Reflect.apply(lazyInternalUtilInspect().format, null, args);
    }

    let uvBinding;

    function lazyUv() {
      uvBinding ??= internalBinding('uv');
      return uvBinding;
    }

    const uvUnmappedError = ['UNKNOWN', 'unknown error'];

    function uvErrmapGet(name) {
      uvBinding = lazyUv();
      uvBinding.errmap ??= uvBinding.getErrorMap();
      return MapPrototypeGet(uvBinding.errmap, name);
    }

    class UVException extends Error {
        constructor(ctx) {
        const { 0: code, 1: uvmsg } = uvErrmapGet(ctx.errno) || uvUnmappedError;
        let message = `${code}: ${ctx.message || uvmsg}, ${ctx.syscall}`;

        let path;
        let dest;
        if (ctx.path) {
          path = ctx.path.toString();
          message += ` '${path}'`;
        }
        if (ctx.dest) {
          dest = ctx.dest.toString();
          message += ` -> '${dest}'`;
        }

        super(message);

        for (const prop of Object.keys(ctx)) {
          if (prop === 'message' || prop === 'path' || prop === 'dest') {
            continue;
          }
          this[prop] = ctx[prop];
        }

        this.code = code;
        if (path) {
          this.path = path;
        }
        if (dest) {
          this.dest = dest;
        }
      }

      get ['constructor']() {
        return Error;
      }
    }

    class UVExceptionWithHostPort extends Error {
        constructor(err, syscall, address, port) {
        const { 0: code, 1: uvmsg } = uvErrmapGet(err) || uvUnmappedError;
        const message = `${syscall} ${code}: ${uvmsg}`;
        let details = '';

        if (port && port > 0) {
          details = ` ${address}:${port}`;
        } else if (address) {
          details = ` ${address}`;
        }

        super(`${message}${details}`);

        this.code = code;
        this.errno = err;
        this.syscall = syscall;
        this.address = address;
        if (port) {
          this.port = port;
        }
      }

      get ['constructor']() {
        return Error;
      }
    }

    class ErrnoException extends Error {
        constructor(err, syscall, original) {
        util ??= require('util');
        const code = util.getSystemErrorName(err);
        const message = original ?
          `${syscall} ${code} ${original}` : `${syscall} ${code}`;

        super(message);

        this.errno = err;
        this.code = code;
        this.syscall = syscall;
      }

      get ['constructor']() {
        return Error;
      }
    }

    class ExceptionWithHostPort extends Error {
      constructor(err, syscall, address, port, additional) {
        util ??= require('util');
        let code;
        let details = '';
        if (isPermissionModelError(err)) {
          code = err.code;
          details = ` ${err.message}`;
        } else {
          code = util.getSystemErrorName(err);
          if (port && port > 0) {
            details = ` ${address}:${port}`;
          } else if (address) {
            details = ` ${address}`;
          }
          if (additional) {
            details += ` - Local (${additional})`;
          }
        }
        super(`${syscall} ${code}${details}`);

        this.errno = err;
        this.code = code;
        this.syscall = syscall;
        this.address = address;
        if (port) {
          this.port = port;
        }
      }

      get ['constructor']() {
        return Error;
      }
    }

    class DNSException extends Error {
        constructor(code, syscall, hostname) {
        let errno;
        if (typeof code === 'number') {
          errno = code;
          if (code === lazyUv().UV_EAI_NODATA || code === lazyUv().UV_EAI_NONAME) {
            code = 'ENOTFOUND'; // Fabricated error name.
          } else {
            code = lazyInternalUtil().getSystemErrorName(code);
          }
        } else if (isPermissionModelError(code)) {
          code = code.code;
        }
        super(`${syscall} ${code}${hostname ? ` ${hostname}` : ''}`);
        this.errno = errno;
        this.code = code;
        this.syscall = syscall;
        if (hostname) {
          this.hostname = hostname;
        }
      }

      get ['constructor']() {
        return Error;
      }
    }

    class ConnResetException extends Error {
      constructor(msg, options) {
        super(msg, options);
        this.code = 'ECONNRESET';
      }

      get ['constructor']() {
        return Error;
      }
    }

    let maxStack_ErrorName;
    let maxStack_ErrorMessage;

    function isStackOverflowError(err) {
      if (maxStack_ErrorMessage === undefined) {
        try {
          function overflowStack() { overflowStack(); }
          overflowStack();
        } catch (err) {
          maxStack_ErrorMessage = err.message;
          maxStack_ErrorName = err.name;
        }
      }

      return err && err.name === maxStack_ErrorName &&
             err.message === maxStack_ErrorMessage;
    }

    function addNumericalSeparator(val) {
      let res = '';
      let i = val.length;
      const start = val[0] === '-' ? 1 : 0;
      for (; i >= start + 4; i -= 3) {
        res = `_${val.slice(i - 3, i)}${res}`;
      }
      return `${val.slice(0, i)}${res}`;
    }

    const kEnhanceStackBeforeInspector = Symbol('kEnhanceStackBeforeInspector');

    const fatalExceptionStackEnhancers = {
      beforeInspector(error) {
        if (typeof error[kEnhanceStackBeforeInspector] !== 'function') {
          return error.stack;
        }

        try {
          error.stack = error[kEnhanceStackBeforeInspector]();
        } catch {
        }
        return error.stack;
      },
      afterInspector(error) {
        const originalStack = error.stack;
        let useColors = true;
        if (isWindows) {
          const info = internalBinding('os').getOSInformation();
          const ver = (info[2].split('.', 3)).map(Number);
          if (ver[0] !== 10 || ver[2] < 14393) {
            useColors = false;
          }
        }
        const {
          inspect,
          inspectDefaultOptions: {
            colors: defaultColors,
          },
        } = lazyInternalUtilInspect();
        const colors = useColors && (lazyUtilColors().shouldColorize(process.stderr) || defaultColors);
        try {
          return inspect(error, {
            colors,
            customInspect: false,
            depth: Math.max(inspect.defaultOptions.depth, 5),
          });
        } catch {
          return originalStack;
        }
      },
    };

    const {
      privateSymbols: {
        arrow_message_private_symbol,
      },
    } = internalBinding('util');
    function setArrowMessage(err, arrowMessage) {
      err[arrow_message_private_symbol] = arrowMessage;
    }

    function hideInternalStackFrames(error) {
      overrideStackTrace.set(error, (error, stackFrames) => {
        let frames = stackFrames;
        if (typeof stackFrames === 'object') {
          frames = stackFrames.filter((frm) => !(frm.getFileName() || '').startsWith('node:internal'));
        }
        frames.unshift(error);
        return frames.join('\n    at ');
      });
    }

    class AbortError extends Error {
      constructor(message = 'The operation was aborted', options = undefined) {
        if (options !== undefined && typeof options !== 'object') {
          throw new codes.ERR_INVALID_ARG_TYPE('options', 'Object', options);
        }
        super(message, options);
        this.code = 'ABORT_ERR';
        this.name = 'AbortError';
      }
    }

    const genericNodeError = hideStackFrames(function genericNodeError(message, errorProperties) {
      const err = new Error(message);
      Object.assign(err, errorProperties);
      return err;
    });

    function determineSpecificType(value) {
      if (value === null) {
        return 'null';
      } else if (value === undefined) {
        return 'undefined';
      }

      const type = typeof value;

      switch (type) {
        case 'bigint':
          return `type bigint (${value}n)`;
        case 'number':
          if (value === 0) {
            return 1 / value === -Infinity ? 'type number (-0)' : 'type number (0)';
          } else if (value !== value) { // eslint-disable-line no-self-compare
            return 'type number (NaN)';
          } else if (value === Infinity) {
            return 'type number (Infinity)';
          } else if (value === -Infinity) {
            return 'type number (-Infinity)';
          }
          return `type number (${value})`;
        case 'boolean':
          return value ? 'type boolean (true)' : 'type boolean (false)';
        case 'symbol':
          return `type symbol (${String(value)})`;
        case 'function':
          return `function ${value.name}`;
        case 'object': {
          const name = value.constructor?.name;
          if (typeof name === 'string' && name !== '') {
            return `an instance of ${name}`;
          }
          return `${lazyInternalUtilInspect().inspect(value, { depth: -1 })}`;
        }
        case 'string':
          value.length > 28 && (value = `${value.slice(0, 25)}...`);
          if (value.indexOf("'") === -1) {
            return `type string ('${value}')`;
          }
          return `type string (${JSON.stringify(value)})`;
        default:
          value = lazyInternalUtilInspect().inspect(value, { colors: false });
          if (value.length > 28) {
            value = `${value.slice(0, 25)}...`;
          }

          return `type ${type} (${value})`;
      }
    }

    function formatList(array, type = 'and') {
      switch (array.length) {
        case 0: return '';
        case 1: return `${array[0]}`;
        case 2: return `${array[0]} ${type} ${array[1]}`;
        case 3: return `${array[0]}, ${array[1]}, ${type} ${array[2]}`;
        default:
          return `${array.slice(0, -1).join(', ')}, ${type} ${array[array.length - 1]}`;
      }
    }

    module.exports = {
      AbortError,
      aggregateTwoErrors,
      NodeAggregateError,
      codes,
      ConnResetException,
      DNSException,
      determineSpecificType,
      E,
      ErrnoException,
      ExceptionWithHostPort,
      fatalExceptionStackEnhancers,
      formatList,
      genericNodeError,
      getMessage,
      hideInternalStackFrames,
      hideStackFrames,
      inspectWithNoCustomRetry,
      isErrorStackTraceLimitWritable,
      isStackOverflowError,
      kEnhanceStackBeforeInspector,
      kIsNodeError,
      defaultPrepareStackTrace,
      setInternalPrepareStackTrace,
      overrideStackTrace,
      prepareStackTraceCallback,
      ErrorPrepareStackTrace,
      setArrowMessage,
      SystemError,
      uvErrmapGet,
      UVException,
      UVExceptionWithHostPort,
    };

    E('ERR_ACCESS_DENIED',
      function(msg, permission = '', resource = '') {
        this.permission = permission;
        this.resource = resource;
        return msg;
      },
      Error);
    E('ERR_AMBIGUOUS_ARGUMENT', 'The "%s" argument is ambiguous. %s', TypeError);
    E('ERR_ARG_NOT_ITERABLE', '%s must be iterable', TypeError);
    E('ERR_ASSERTION', '%s', Error);
    E('ERR_ASYNC_CALLBACK', '%s must be a function', TypeError);
    E('ERR_ASYNC_LOADER_REQUEST_NEVER_SETTLED',
      'Async loader request never settled', Error);
    E('ERR_ASYNC_TYPE', 'Invalid name for async "type": %s', TypeError);
    E('ERR_BROTLI_INVALID_PARAM', '%s is not a valid Brotli parameter', RangeError);
    E('ERR_BUFFER_OUT_OF_BOUNDS',
      (name = undefined) => {
        if (name) {
          return `"${name}" is outside of buffer bounds`;
        }
        return 'Attempt to access memory outside buffer bounds';
      }, RangeError);
    E('ERR_BUFFER_TOO_LARGE',
      'Cannot create a Buffer larger than %s bytes',
      RangeError);
    E('ERR_CANNOT_WATCH_SIGINT', 'Cannot watch for SIGINT signals', Error);
    E('ERR_CHILD_CLOSED_BEFORE_REPLY',
      'Child closed before reply received', Error);
    E('ERR_CHILD_PROCESS_IPC_REQUIRED',
      "Forked processes must have an IPC channel, missing value 'ipc' in %s",
      Error);
    E('ERR_CHILD_PROCESS_STDIO_MAXBUFFER', '%s maxBuffer length exceeded',
      RangeError);
    E('ERR_CONSOLE_WRITABLE_STREAM',
      'Console expects a writable stream instance for %s', TypeError);
    E('ERR_CONSTRUCT_CALL_REQUIRED', 'Class constructor %s cannot be invoked without `new`', TypeError);
    E('ERR_CONTEXT_NOT_INITIALIZED', 'context used is not initialized', Error);
    E('ERR_CRYPTO_ARGON2_NOT_SUPPORTED', 'Argon2 algorithm not supported', Error);
    E('ERR_CRYPTO_CUSTOM_ENGINE_NOT_SUPPORTED',
      'Custom engines not supported by this OpenSSL', Error);
    E('ERR_CRYPTO_ECDH_INVALID_FORMAT', 'Invalid ECDH format: %s', TypeError);
    E('ERR_CRYPTO_ECDH_INVALID_PUBLIC_KEY',
      'Public key is not valid for specified curve', Error);
    E('ERR_CRYPTO_ENGINE_UNKNOWN', 'Engine "%s" was not found', Error);
    E('ERR_CRYPTO_FIPS_FORCED',
      'Cannot set FIPS mode, it was forced with --force-fips at startup.', Error);
    E('ERR_CRYPTO_FIPS_UNAVAILABLE', 'Cannot set FIPS mode in a non-FIPS build.',
      Error);
    E('ERR_CRYPTO_HASH_FINALIZED', 'Digest already called', Error);
    E('ERR_CRYPTO_HASH_UPDATE_FAILED', 'Hash update failed', Error);
    E('ERR_CRYPTO_INCOMPATIBLE_KEY', 'Incompatible %s: %s', Error);
    E('ERR_CRYPTO_INCOMPATIBLE_KEY_OPTIONS', 'The selected key encoding %s %s.',
      Error);
    E('ERR_CRYPTO_INVALID_DIGEST', 'Invalid digest: %s', TypeError);
    E('ERR_CRYPTO_INVALID_JWK', 'Invalid JWK data', TypeError);
    E('ERR_CRYPTO_INVALID_KEY_OBJECT_TYPE',
      'Invalid key object type %s, expected %s.', TypeError);
    E('ERR_CRYPTO_INVALID_MAC', 'Invalid MAC: %s', TypeError);
    E('ERR_CRYPTO_INVALID_STATE', 'Invalid state for operation %s', Error);
    E('ERR_CRYPTO_KEM_NOT_SUPPORTED', 'KEM is not supported', Error);
    E('ERR_CRYPTO_MAC_FINALIZED', 'MAC already finalized', Error);
    E('ERR_CRYPTO_MAC_NOT_SUPPORTED', 'MAC is not supported', Error);
    E('ERR_CRYPTO_MAC_UPDATE_FAILED', 'MAC update failed', Error);
    E('ERR_CRYPTO_PBKDF2_ERROR', 'PBKDF2 error', Error);
    E('ERR_CRYPTO_SCRYPT_NOT_SUPPORTED', 'Scrypt algorithm not supported', Error);
    E('ERR_CRYPTO_SIGN_KEY_REQUIRED', 'No key provided to sign', Error);
    E('ERR_DEBUGGER_ERROR', '%s', Error);
    E('ERR_DEBUGGER_STARTUP_ERROR', function(message, details = undefined) {
      if (details !== undefined) {
        Object.assign(this, details);
      }
      return message;
    }, Error);
    E('ERR_DIR_CLOSED', 'Directory handle was closed', Error);
    E('ERR_DIR_CONCURRENT_OPERATION',
      'Cannot do synchronous work on directory handle with concurrent ' +
      'asynchronous operations', Error);
    E('ERR_DNS_SET_SERVERS_FAILED', 'c-ares failed to set servers: "%s" [%s]',
      Error);
    E('ERR_DOMAIN_CALLBACK_NOT_AVAILABLE',
      'A callback was registered through ' +
         'process.setUncaughtExceptionCaptureCallback(), which is mutually ' +
         'exclusive with using the `domain` module',
      Error);
    E('ERR_DOMAIN_CANNOT_SET_UNCAUGHT_EXCEPTION_CAPTURE',
      'The `domain` module is in use, which is mutually exclusive with calling ' +
         'process.setUncaughtExceptionCaptureCallback()',
      Error);
    E('ERR_DUPLICATE_STARTUP_SNAPSHOT_MAIN_FUNCTION',
      'Deserialize main function is already configured.', Error);
    E('ERR_ENCODING_INVALID_ENCODED_DATA', function(encoding, ret) {
      this.errno = ret;
      return `The encoded data was not valid for encoding ${encoding}`;
    }, TypeError);
    E('ERR_ENCODING_NOT_SUPPORTED', 'The "%s" encoding is not supported',
      RangeError);
    E('ERR_EVAL_ESM_CANNOT_PRINT', '--print cannot be used with ESM input', Error);
    E('ERR_EVENT_RECURSION', 'The event "%s" is already being dispatched', Error);
    E('ERR_FALSY_VALUE_REJECTION', function(reason) {
      this.reason = reason;
      return 'Promise was rejected with falsy value';
    }, Error, HideStackFramesError);
    E('ERR_FEATURE_UNAVAILABLE_ON_PLATFORM',
      'The feature %s is unavailable on the current platform' +
      ', which is being used to run Node.js',
      TypeError);
    E('ERR_FFI_LIBRARY_CLOSED', 'Library is closed', Error);
    E('ERR_FS_CP_DIR_TO_NON_DIR',
      'Cannot overwrite non-directory with directory', SystemError);
    E('ERR_FS_CP_EEXIST', 'Target already exists', SystemError);
    E('ERR_FS_CP_EINVAL', 'Invalid src or dest', SystemError);
    E('ERR_FS_CP_FIFO_PIPE', 'Cannot copy a FIFO pipe', SystemError);
    E('ERR_FS_CP_NON_DIR_TO_DIR',
      'Cannot overwrite directory with non-directory', SystemError);
    E('ERR_FS_CP_SOCKET', 'Cannot copy a socket file', SystemError);
    E('ERR_FS_CP_SYMLINK_TO_SUBDIRECTORY',
      'Cannot overwrite symlink in subdirectory of self', SystemError);
    E('ERR_FS_CP_UNKNOWN', 'Cannot copy an unknown file type', SystemError);
    E('ERR_FS_EISDIR', 'Path is a directory', SystemError, HideStackFramesError);
    E('ERR_FS_FILE_TOO_LARGE', 'File size (%s) is greater than 2 GiB', RangeError);
    E('ERR_FS_WATCH_QUEUE_OVERFLOW', 'fs.watch() queued more than %d events', Error);
    E('ERR_HTTP2_ALTSVC_INVALID_ORIGIN',
      'HTTP/2 ALTSVC frames require a valid origin', TypeError);
    E('ERR_HTTP2_ALTSVC_LENGTH',
      'HTTP/2 ALTSVC frames are limited to 16382 bytes', TypeError);
    E('ERR_HTTP2_CONNECT_AUTHORITY',
      ':authority header is required for CONNECT requests', Error);
    E('ERR_HTTP2_CONNECT_PATH',
      'The :path header is forbidden for CONNECT requests', Error);
    E('ERR_HTTP2_CONNECT_SCHEME',
      'The :scheme header is forbidden for CONNECT requests', Error);
    E('ERR_HTTP2_GOAWAY_SESSION',
      'New streams cannot be created after receiving a GOAWAY', Error);
    E('ERR_HTTP2_HEADERS_AFTER_RESPOND',
      'Cannot specify additional headers after response initiated', Error);
    E('ERR_HTTP2_HEADERS_SENT', 'Response has already been initiated.', Error);
    E('ERR_HTTP2_HEADER_SINGLE_VALUE',
      'Header field "%s" must only have a single value', TypeError);
    E('ERR_HTTP2_INFO_STATUS_NOT_ALLOWED',
      'Informational status codes cannot be used', RangeError);
    E('ERR_HTTP2_INVALID_CONNECTION_HEADERS',
      'HTTP/1 Connection specific headers are forbidden: "%s"', TypeError);
    E('ERR_HTTP2_INVALID_HEADER_VALUE',
      'Invalid value "%s" for header "%s"', TypeError, HideStackFramesError);
    E('ERR_HTTP2_INVALID_INFO_STATUS',
      'Invalid informational status code: %s', RangeError);
    E('ERR_HTTP2_INVALID_ORIGIN',
      'HTTP/2 ORIGIN frames require a valid origin', TypeError);
    E('ERR_HTTP2_INVALID_PACKED_SETTINGS_LENGTH',
      'Packed settings length must be a multiple of six', RangeError);
    E('ERR_HTTP2_INVALID_PSEUDOHEADER',
      '"%s" is an invalid pseudoheader or is used incorrectly', TypeError, HideStackFramesError);
    E('ERR_HTTP2_INVALID_SESSION', 'The session has been destroyed', Error);
    E('ERR_HTTP2_INVALID_SETTING_VALUE',
      function(name, actual, min = undefined, max = undefined) {
        this.actual = actual;
        if (min !== undefined) {
          this.min = min;
          this.max = max;
        }
        return `Invalid value for setting "${name}": ${actual}`;
      }, TypeError, RangeError, HideStackFramesError);
    E('ERR_HTTP2_INVALID_STREAM', 'The stream has been destroyed', Error);
    E('ERR_HTTP2_MAX_PENDING_SETTINGS_ACK',
      'Maximum number of pending settings acknowledgements', Error);
    E('ERR_HTTP2_NESTED_PUSH',
      'A push stream cannot initiate another push stream.', Error);
    E('ERR_HTTP2_NO_MEM', 'Out of memory', Error);
    E('ERR_HTTP2_NO_SOCKET_MANIPULATION',
      'HTTP/2 sockets should not be directly manipulated (e.g. read and written)',
      Error);
    E('ERR_HTTP2_ORIGIN_LENGTH',
      'HTTP/2 ORIGIN frames are limited to 16382 bytes', TypeError);
    E('ERR_HTTP2_OUT_OF_STREAMS',
      'No stream ID is available because maximum stream ID has been reached',
      Error);
    E('ERR_HTTP2_PAYLOAD_FORBIDDEN',
      'Responses with %s status must not have a payload', Error);
    E('ERR_HTTP2_PING_CANCEL', 'HTTP2 ping cancelled', Error);
    E('ERR_HTTP2_PING_LENGTH', 'HTTP2 ping payload must be 8 bytes', RangeError);
    E('ERR_HTTP2_PSEUDOHEADER_NOT_ALLOWED',
      'Cannot set HTTP/2 pseudo-headers', TypeError, HideStackFramesError);
    E('ERR_HTTP2_PUSH_DISABLED', 'HTTP/2 client has disabled push streams', Error);
    E('ERR_HTTP2_SEND_FILE', 'Directories cannot be sent', Error);
    E('ERR_HTTP2_SEND_FILE_NOSEEK',
      'Offset or length can only be specified for regular files', Error);
    E('ERR_HTTP2_SESSION_ERROR', 'Session closed with error code %s', Error);
    E('ERR_HTTP2_SETTINGS_CANCEL', 'HTTP2 session settings canceled', Error);
    E('ERR_HTTP2_SOCKET_BOUND',
      'The socket is already bound to an Http2Session', Error);
    E('ERR_HTTP2_SOCKET_UNBOUND',
      'The socket has been disconnected from the Http2Session', Error);
    E('ERR_HTTP2_STATUS_101',
      'HTTP status code 101 (Switching Protocols) is forbidden in HTTP/2', Error);
    E('ERR_HTTP2_STATUS_INVALID', 'Invalid status code: %s', RangeError);
    E('ERR_HTTP2_STREAM_CANCEL', function(error) {
      let msg = 'The pending stream has been canceled';
      if (error) {
        this.cause = error;
        if (typeof error.message === 'string')
          msg += ` (caused by: ${error.message})`;
      }
      return msg;
    }, Error);
    E('ERR_HTTP2_STREAM_ERROR', 'Stream closed with error code %s', Error);
    E('ERR_HTTP2_STREAM_SELF_DEPENDENCY',
      'A stream cannot depend on itself', Error);
    E('ERR_HTTP2_TOO_MANY_CUSTOM_SETTINGS',
      'Number of custom settings exceeds MAX_ADDITIONAL_SETTINGS', Error);
    E('ERR_HTTP2_TOO_MANY_INVALID_FRAMES', 'Too many invalid HTTP/2 frames', Error);
    E('ERR_HTTP2_TOO_MANY_ORIGINS',
      'The server sent more ORIGIN frames than the allowed number of %s', Error);
    E('ERR_HTTP2_TRAILERS_ALREADY_SENT',
      'Trailing headers have already been sent', Error);
    E('ERR_HTTP2_TRAILERS_NOT_READY',
      'Trailing headers cannot be sent until after the wantTrailers event is ' +
      'emitted', Error);
    E('ERR_HTTP2_UNSUPPORTED_PROTOCOL', 'protocol "%s" is unsupported.', Error);
    E('ERR_HTTP_BODY_NOT_ALLOWED',
      'Adding content for this request method or response status is not allowed.', Error);
    E('ERR_HTTP_CONTENT_LENGTH_MISMATCH',
      'Response body\'s content-length of %s byte(s) does not match the content-length of %s byte(s) set in header', Error);
    E('ERR_HTTP_HEADERS_SENT',
      'Cannot %s headers after they are sent to the client', Error);
    E('ERR_HTTP_INVALID_HEADER_VALUE',
      'Invalid value "%s" for header "%s"', TypeError, HideStackFramesError);
    E('ERR_HTTP_INVALID_STATUS_CODE', 'Invalid status code: %s', RangeError);
    E('ERR_HTTP_REQUEST_TIMEOUT', 'Request timeout', Error);
    E('ERR_HTTP_SOCKET_ASSIGNED',
      'ServerResponse has an already assigned socket', Error);
    E('ERR_HTTP_SOCKET_ENCODING',
      'Changing the socket encoding is not allowed per RFC7230 Section 3.', Error);
    E('ERR_HTTP_TRAILER_INVALID',
      'Trailers are invalid with this transfer encoding', Error);
    E('ERR_ILLEGAL_CONSTRUCTOR', 'Illegal constructor', TypeError);
    E('ERR_IMPORT_ATTRIBUTE_MISSING',
      'Module "%s" needs an import attribute of "%s: %s"', TypeError);
    E('ERR_IMPORT_ATTRIBUTE_TYPE_INCOMPATIBLE',
      'Module "%s" is not of type "%s"', TypeError);
    E('ERR_IMPORT_ATTRIBUTE_UNSUPPORTED',
      function error(attribute, value, url = undefined) {
        if (url === undefined) {
          return `Import attribute "${attribute}" with value "${value}" is not supported`;
        }
        return `Import attribute "${attribute}" with value "${value}" is not supported in ${url}`;
      }, TypeError);
    E('ERR_INCOMPATIBLE_OPTION_PAIR',
      'Option "%s" cannot be used in combination with option "%s"', TypeError, HideStackFramesError);
    E('ERR_INPUT_TYPE_NOT_ALLOWED', '--input-type can only be used with string ' +
      'input via --eval, --print, or STDIN', Error);
    E('ERR_INSPECTOR_ALREADY_ACTIVATED',
      'Inspector is already activated. Close it with inspector.close() ' +
      'before activating it again.',
      Error);
    E('ERR_INSPECTOR_ALREADY_CONNECTED', '%s is already connected', Error);
    E('ERR_INSPECTOR_CLOSED', 'Session was closed', Error);
    E('ERR_INSPECTOR_COMMAND', 'Inspector error %d: %s', Error);
    E('ERR_INSPECTOR_NOT_ACTIVE', 'Inspector is not active', Error);
    E('ERR_INSPECTOR_NOT_AVAILABLE', 'Inspector is not available', Error);
    E('ERR_INSPECTOR_NOT_CONNECTED', 'Session is not connected', Error);
    E('ERR_INSPECTOR_NOT_WORKER', 'Current thread is not a worker', Error);
    E('ERR_INTERNAL_ASSERTION', (message) => {
      const suffix = 'This is caused by either a bug in Node.js ' +
        'or incorrect usage of Node.js internals.\n' +
        'Please open an issue with this stack trace at ' +
        'https://github.com/nodejs/node/issues\n';
      return message === undefined ? suffix : `${message}\n${suffix}`;
    }, Error);
    E('ERR_INVALID_ADDRESS_FAMILY', function(addressType, host, port) {
      this.host = host;
      this.port = port;
      return `Invalid address family: ${addressType} ${host}:${port}`;
    }, RangeError);
    E('ERR_INVALID_ARG_TYPE',
      (name, expected, actual) => {
        assert(typeof name === 'string', "'name' must be a string");
        if (!Array.isArray(expected)) {
          expected = [expected];
        }

        let msg = 'The ';
        if (name.endsWith(' argument')) {
          msg += `${name} `;
        } else {
          const type = name.includes('.') ? 'property' : 'argument';
          msg += `"${name}" ${type} `;
        }
        msg += 'must be ';

        const types = [];
        const instances = [];
        const other = [];

        for (const value of expected) {
          assert(typeof value === 'string',
                 'All expected entries have to be of type string');
          if (kTypes.includes(value)) {
            types.push(value.toLowerCase());
          } else if (classRegExp.exec(value) !== null) {
            instances.push(value);
          } else {
            assert(value !== 'object',
                   'The value "object" should be written as "Object"');
            other.push(value);
          }
        }

        if (instances.length > 0) {
          const pos = types.indexOf('object');
          if (pos !== -1) {
            types.splice(pos, 1);
            instances.push('Object');
          }
        }

        if (types.length > 0) {
          msg += `${types.length > 1 ? 'one of type' : 'of type'} ${formatList(types, 'or')}`;
          if (instances.length > 0 || other.length > 0)
            msg += ' or ';
        }

        if (instances.length > 0) {
          msg += `an instance of ${formatList(instances, 'or')}`;
          if (other.length > 0)
            msg += ' or ';
        }

        if (other.length > 0) {
          if (other.length > 1) {
            msg += `one of ${formatList(other, 'or')}`;
          } else {
            if (other[0].toLowerCase() !== other[0])
              msg += 'an ';
            msg += `${other[0]}`;
          }
        }

        msg += `. Received ${determineSpecificType(actual)}`;

        return msg;
      }, TypeError, HideStackFramesError);
    E('ERR_INVALID_ARG_VALUE', (name, value, reason = 'is invalid') => {
      let inspected = lazyInternalUtilInspect().inspect(value);
      if (inspected.length > 128) {
        inspected = `${inspected.slice(0, 128)}...`;
      }
      const type = name.includes('.') ? 'property' : 'argument';
      return `The ${type} '${name}' ${reason}. Received ${inspected}`;
    }, TypeError, RangeError, HideStackFramesError);
    E('ERR_INVALID_ASYNC_ID', 'Invalid %s value: %s', RangeError);
    E('ERR_INVALID_BUFFER_SIZE',
      'Buffer size must be a multiple of %s', RangeError);
    E('ERR_INVALID_CHAR',
      (name, field = undefined) => {
        let msg = `Invalid character in ${name}`;
        if (field !== undefined) {
          msg += ` ["${field}"]`;
        }
        return msg;
      }, TypeError, HideStackFramesError);
    E('ERR_INVALID_CURSOR_POS',
      'Cannot set cursor row without setting its column', TypeError);
    E('ERR_INVALID_FD',
      '"fd" must be a positive integer: %s', RangeError);
    E('ERR_INVALID_FD_TYPE', 'Unsupported fd type: %s', TypeError);
    E('ERR_INVALID_FILE_URL_HOST',
      'File URL host must be "localhost" or empty on %s', TypeError);
    E('ERR_INVALID_FILE_URL_PATH', function(reason, input) {
      this.input = input;
      return `File URL path ${reason}`;
    }, TypeError);
    E('ERR_INVALID_HANDLE_TYPE', 'This handle type cannot be sent', TypeError);
    E('ERR_INVALID_HTTP_TOKEN', '%s must be a valid HTTP token ["%s"]', TypeError, HideStackFramesError);
    E('ERR_INVALID_IP_ADDRESS', 'Invalid IP address: %s', TypeError);
    E('ERR_INVALID_MIME_SYNTAX', (production, str, invalidIndex) => {
      const msg = invalidIndex !== -1 ? ` at ${invalidIndex}` : '';
      return `The MIME syntax for a ${production} in "${str}" is invalid` + msg;
    }, TypeError);
    E('ERR_INVALID_MODULE_SPECIFIER', (request, reason, base = undefined) => {
      return `Invalid module "${request}" ${reason}${base ?
        ` imported from ${base}` : ''}`;
    }, TypeError);
    E('ERR_INVALID_PACKAGE_CONFIG', (path, base, message) => {
      return `Invalid package config ${path}${base ? ` while importing ${base}` :
        ''}${message ? `. ${message}` : ''}`;
    }, Error);
    E('ERR_INVALID_PACKAGE_TARGET',
      (pkgPath, key, target, isImport = false, base = undefined) => {
        const relError = typeof target === 'string' && !isImport &&
          target.length && !target.startsWith('./');
        if (key === '.') {
          assert(isImport === false);
          return `Invalid "exports" main target ${JSON.stringify(target)} defined ` +
            `in the package config ${pkgPath}package.json${base ?
              ` imported from ${base}` : ''}${relError ?
              '; targets must start with "./"' : ''}`;
        }
        return `Invalid "${isImport ? 'imports' : 'exports'}" target ${
          JSON.stringify(target)} defined for '${key}' in the package config ${
          pkgPath}package.json${base ? ` imported from ${base}` : ''}${relError ?
          '; targets must start with "./"' : ''}`;
      }, Error);
    E('ERR_INVALID_PROTOCOL',
      'Protocol "%s" not supported. Expected "%s"',
      TypeError);
    E('ERR_INVALID_REPL_EVAL_CONFIG',
      'Cannot specify both "breakEvalOnSigint" and "eval" for REPL', TypeError);
    E('ERR_INVALID_REPL_INPUT', '%s', TypeError);
    E('ERR_INVALID_RETURN_PROPERTY', (input, name, prop, value) => {
      return `Expected a valid ${input} to be returned for the "${prop}" from the` +
             ` "${name}" hook but got ${determineSpecificType(value)}.`;
    }, TypeError);
    E('ERR_INVALID_RETURN_PROPERTY_VALUE', (input, name, prop, value) => {
      return `Expected ${input} to be returned for the "${prop}" from the` +
             ` "${name}" hook but got ${determineSpecificType(value)}.`;
    }, TypeError);
    E('ERR_INVALID_RETURN_VALUE', (input, name, value) => {
      const type = determineSpecificType(value);

      return `Expected ${input} to be returned from the "${name}"` +
             ` function but got ${type}.`;
    }, TypeError, RangeError);
    E('ERR_INVALID_STATE', 'Invalid state: %s', Error, TypeError, RangeError);
    E('ERR_INVALID_SYNC_FORK_INPUT',
      'Asynchronous forks do not support ' +
        'Buffer, TypedArray, DataView or string input: %s',
      TypeError);
    E('ERR_INVALID_THIS', 'Value of "this" must be of type %s', TypeError, HideStackFramesError);
    E('ERR_INVALID_TUPLE', '%s must be an iterable %s tuple', TypeError);
    E('ERR_INVALID_TYPESCRIPT_SYNTAX', '%s', SyntaxError);
    E('ERR_INVALID_URI', 'URI malformed', URIError);
    E('ERR_INVALID_URL', function(input, base = null) {
      this.input = input;

      if (base != null) {
        this.base = base;
      }

      return 'Invalid URL';
    }, TypeError);
    E('ERR_INVALID_URL_SCHEME',
      (expected) => {
        if (typeof expected === 'string')
          expected = [expected];
        assert(expected.length <= 2);
        const res = expected.length === 2 ?
          `one of scheme ${expected[0]} or ${expected[1]}` :
          `of scheme ${expected[0]}`;
        return `The URL must be ${res}`;
      }, TypeError);
    E('ERR_IPC_CHANNEL_CLOSED', 'Channel closed', Error);
    E('ERR_IPC_DISCONNECTED', 'IPC channel is already disconnected', Error);
    E('ERR_IPC_ONE_PIPE', 'Child process can have only one IPC pipe', Error);
    E('ERR_IPC_SYNC_FORK', 'IPC cannot be used with synchronous forks', Error);
    E('ERR_IP_BLOCKED', function(ip) {
      return `IP(${ip}) is blocked by net.BlockList`;
    }, Error);
    E(
      'ERR_LOADER_CHAIN_INCOMPLETE',
      '"%s" did not call the next hook in its chain and did not' +
      ' explicitly signal a short circuit. If this is intentional, include' +
      ' `shortCircuit: true` in the hook\'s return.',
      Error,
    );
    E('ERR_METHOD_NOT_IMPLEMENTED', 'The %s method is not implemented', Error);
    E('ERR_MISSING_ARGS',
      (...args) => {
        assert(args.length > 0, 'At least one arg needs to be specified');
        let msg = 'The ';
        const len = args.length;
        const wrap = (a) => `"${a}"`;
        args = args.map((a) => (Array.isArray(a) ?
            a.map(wrap).join(' or ') :
            wrap(a)));
        msg += `${formatList(args)} argument${len > 1 ? 's' : ''}`;
        return `${msg} must be specified`;
      }, TypeError);
    E('ERR_MISSING_OPTION', '%s is required', TypeError);
    E('ERR_MODULE_LINK_MISMATCH', '%s', TypeError);
    E('ERR_MODULE_NOT_FOUND', function(path, base, exactUrl) {
      if (exactUrl) {
        lazyInternalUtil().setOwnProperty(this, 'url', `${exactUrl}`);
      }
      return `Cannot find ${
        exactUrl ? 'module' : 'package'} '${path}' imported from ${base}`;
    }, Error);
    E('ERR_MULTIPLE_CALLBACK', 'Callback called multiple times', Error);
    E('ERR_NAPI_CONS_FUNCTION', 'Constructor must be a function', TypeError);
    E('ERR_NAPI_INVALID_DATAVIEW_ARGS',
      'byte_offset + byte_length should be less than or equal to the size in ' +
        'bytes of the array passed in',
      RangeError);
    E('ERR_NAPI_INVALID_TYPEDARRAY_ALIGNMENT',
      'start offset of %s should be a multiple of %s', RangeError);
    E('ERR_NAPI_INVALID_TYPEDARRAY_LENGTH',
      'Invalid typed array length', RangeError);
    E('ERR_NOT_BUILDING_SNAPSHOT',
      'Operation cannot be invoked when not building startup snapshot', Error);
    E('ERR_NOT_IN_SINGLE_EXECUTABLE_APPLICATION',
      'Operation cannot be invoked when not in a single-executable application', Error);
    E('ERR_NOT_SUPPORTED_IN_SNAPSHOT', '%s is not supported in startup snapshot', Error);
    E('ERR_NO_CRYPTO',
      'Node.js is not compiled with OpenSSL crypto support', Error);
    E('ERR_NO_ICU',
      '%s is not supported on Node.js compiled without ICU', TypeError);
    E('ERR_NO_TEMPORAL',
      'Temporal is not supported in this environment', Error);
    E('ERR_NO_TYPESCRIPT',
      'Node.js is not compiled with TypeScript support', Error);
    E('ERR_OPERATION_FAILED', 'Operation failed: %s', Error, TypeError);
    E('ERR_OUT_OF_RANGE',
      (str, range, input, replaceDefaultBoolean = false) => {
        assert(range, 'Missing "range" argument');
        let msg = replaceDefaultBoolean ? str :
          `The value of "${str}" is out of range.`;
        let received;
        if (Number.isInteger(input) && Math.abs(input) > 2 ** 32) {
          received = addNumericalSeparator(String(input));
        } else if (typeof input === 'bigint') {
          received = String(input);
          if (input > 2n ** 32n || input < -(2n ** 32n)) {
            received = addNumericalSeparator(received);
          }
          received += 'n';
        } else {
          received = lazyInternalUtilInspect().inspect(input);
        }
        msg += ` It must be ${range}. Received ${received}`;
        return msg;
      }, RangeError, HideStackFramesError);
    E('ERR_PACKAGE_IMPORT_NOT_DEFINED', (specifier, packagePath, base) => {
      return `Package import specifier "${specifier}" is not defined${packagePath ?
        ` in package ${packagePath}package.json` : ''} imported from ${base}`;
    }, TypeError);
    E('ERR_PACKAGE_MAP_EXTERNAL_FILE', (specifier, parentPath, configPath) => {
      return `Cannot resolve "${specifier}" from "${parentPath}": file is not within any package defined in ${configPath}`;
    }, Error);
    E('ERR_PACKAGE_MAP_INVALID', (configPath, reason) => {
      return `Invalid package-map.json at "${configPath}": ${reason}`;
    }, SyntaxError);
    E('ERR_PACKAGE_MAP_KEY_NOT_FOUND', (key, configPath) => {
      return `Package key "${key}" referenced in dependencies but not defined in ${configPath}`;
    }, Error);
    E('ERR_PACKAGE_PATH_NOT_EXPORTED', (pkgPath, subpath, base = undefined) => {
      if (subpath === '.')
        return `No "exports" main defined in ${pkgPath}package.json${base ?
          ` imported from ${base}` : ''}`;
      return `Package subpath '${subpath}' is not defined by "exports" in ${
        pkgPath}package.json${base ? ` imported from ${base}` : ''}`;
    }, Error);
    E('ERR_PARSE_ARGS_INVALID_OPTION_VALUE', '%s', TypeError);
    E('ERR_PARSE_ARGS_UNEXPECTED_POSITIONAL', "Unexpected argument '%s'. This " +
      'command does not take positional arguments', TypeError);
    E('ERR_PARSE_ARGS_UNKNOWN_OPTION', (option, allowPositionals) => {
      const suggestDashDash = allowPositionals ? '. To specify a positional ' +
        "argument starting with a '-', place it at the end of the command after " +
        `'--', as in '-- ${JSON.stringify(option)}` : '';
      return `Unknown option '${option}'${suggestDashDash}`;
    }, TypeError);
    E('ERR_PERFORMANCE_INVALID_TIMESTAMP',
      '%d is not a valid timestamp', TypeError);
    E('ERR_PERFORMANCE_MEASURE_INVALID_OPTIONS', '%s', TypeError);
    E('ERR_PROXY_INVALID_CONFIG', '%s', Error);
    E('ERR_PROXY_TUNNEL', '%s', Error);
    E('ERR_QUIC_CONNECTION_FAILED', 'QUIC connection failed', Error);
    E('ERR_QUIC_ENDPOINT_CLOSED', 'QUIC endpoint closed: %s (%d)', Error);
    E('ERR_QUIC_OPEN_STREAM_FAILED', 'Failed to open QUIC stream', Error);
    E('ERR_QUIC_STREAM_ABORTED', '%s', Error);
    E('ERR_QUIC_VERSION_NEGOTIATION_ERROR', 'The QUIC session requires version negotiation', Error);
    E('ERR_REQUIRE_ASYNC_MODULE', function(filename, parent, locations) {
      let message = 'require() cannot be used on an ESM graph with top-level await. Use import() instead.';
      const { getOptionValue } = require('internal/options');
      if (!getOptionValue('--experimental-print-required-tla')) {
        message += ' To see where the top-level await comes from, use --experimental-print-required-tla.';
      }
      if (filename) {
        message += `\nRequired module: ${filename}`;
      }
      if (parent) {
        const { getRequireStack } = require('internal/modules/helpers');
        const requireStack = getRequireStack(parent);
        if (requireStack.length > 0) {
          message += '\nRequire stack:\n- ' +
                    requireStack.join('\n- ');
        }
        Object.defineProperty(this, 'requireStack', {
          __proto__: null,
          enumerable: false,
          configurable: true,
          writable: true,
          value: requireStack,
        });
      }
      if (locations && locations.length > 0) {
        const { urlToFilename } = require('internal/modules/helpers');
        const frames = locations.map(({ url, line, column, sourceLine }) =>
          `${urlToFilename(url)}:${line}\n\n${sourceLine}\n${' '.repeat(column - 1)}^\n`);
        setArrowMessage(this, frames.join('\n'));
        Object.defineProperty(this, 'topLevelAwaitLocations', {
          __proto__: null,
          enumerable: false,
          configurable: true,
          writable: true,
          value: locations,
        });
      }
      return message;
    }, Error);
    E('ERR_REQUIRE_CYCLE_MODULE', '%s', Error);
    E('ERR_REQUIRE_ESM',
      function(filename, hasEsmSyntax, parentPath = null, packageJsonPath = null) {
        hideInternalStackFrames(this);
        let msg = `require() of ES Module ${filename}${parentPath ? ` from ${
          parentPath}` : ''} not supported.`;
        if (!packageJsonPath) {
          if (filename.endsWith('.mjs'))
            msg += `\nInstead change the require of ${filename} to a dynamic ` +
                'import() which is available in all CommonJS modules.';
          return msg;
        }
        const path = require('path');
        const basename = parentPath && path.basename(filename) ===
          path.basename(parentPath) ? filename : path.basename(filename);
        if (hasEsmSyntax) {
          msg += `\nInstead change the require of ${basename} in ${parentPath} to` +
            ' a dynamic import() which is available in all CommonJS modules.';
          return msg;
        }
        msg += `\n${basename} is treated as an ES module file as it is a .js ` +
          'file whose nearest parent package.json contains "type": "module" ' +
          'which declares all .js files in that package scope as ES modules.' +
          `\nInstead either rename ${basename} to end in .cjs, change the requiring ` +
          'code to use dynamic import() which is available in all CommonJS ' +
          'modules, or change "type": "module" to "type": "commonjs" in ' +
          `${packageJsonPath} to treat all .js files as CommonJS (using .mjs for ` +
          'all ES modules instead).\n';
        return msg;
      }, Error);
    E('ERR_REQUIRE_ESM_RACE_CONDITION', (filename, parentFilename, isForAsyncLoaderHookWorker) => {
      let raceMessage = `Cannot require() ES Module ${filename} because it is not yet fully loaded.\n`;
      raceMessage += 'This may be caused by a race condition if the module is simultaneously dynamically ';
      raceMessage += 'import()-ed via Promise.all().\n';
      raceMessage += 'Try await-ing the import() sequentially in a loop instead.\n';
      raceMessage += ` (From ${parentFilename ? `${parentFilename} in ` : ' '}`;
      raceMessage += `${isForAsyncLoaderHookWorker ? 'loader hook worker thread' : 'non-loader-hook thread'})`;
      return raceMessage;
    }, Error);
    E('ERR_SCRIPT_EXECUTION_INTERRUPTED',
      'Script execution was interrupted by `SIGINT`', Error);
    E('ERR_SERVER_ALREADY_LISTEN',
      'Listen method has been called more than once without closing.', Error);
    E('ERR_SERVER_NOT_RUNNING', 'Server is not running.', Error);
    E('ERR_SINGLE_EXECUTABLE_APPLICATION_ASSET_NOT_FOUND',
      'Cannot find asset %s for the single executable application', Error);
    E('ERR_SOCKET_ALREADY_BOUND', 'Socket is already bound', Error);
    E('ERR_SOCKET_BAD_BUFFER_SIZE',
      'Buffer size must be a positive integer', TypeError);
    E('ERR_SOCKET_BAD_PORT', (name, port, allowZero = true) => {
      assert(typeof allowZero === 'boolean',
             "The 'allowZero' argument must be of type boolean.");
      const operator = allowZero ? '>=' : '>';
      return `${name} should be ${operator} 0 and < 65536. Received ${determineSpecificType(port)}.`;
    }, RangeError, HideStackFramesError);
    E('ERR_SOCKET_BAD_TYPE',
      'Bad socket type specified. Valid types are: udp4, udp6', TypeError);
    E('ERR_SOCKET_BUFFER_SIZE',
      'Could not get or set buffer size',
      SystemError);
    E('ERR_SOCKET_CLOSED', 'Socket is closed', Error);
    E('ERR_SOCKET_CLOSED_BEFORE_CONNECTION',
      'Socket closed before the connection was established',
      Error);
    E('ERR_SOCKET_CONNECTION_TIMEOUT',
      'Socket connection timeout', Error);
    E('ERR_SOCKET_DGRAM_IS_CONNECTED', 'Already connected', Error);
    E('ERR_SOCKET_DGRAM_NOT_CONNECTED', 'Not connected', Error);
    E('ERR_SOCKET_DGRAM_NOT_RUNNING', 'Not running', Error);
    E('ERR_SOCKET_HANDLE_ADOPTED',
      'The bound socket has already been adopted by a server or socket', Error);
    E('ERR_SOURCE_MAP_CORRUPT', `The source map for '%s' does not exist or is corrupt.`, Error);
    E('ERR_SOURCE_MAP_MISSING_SOURCE', `Cannot find '%s' imported from the source map for '%s'`, Error);
    E('ERR_SRI_PARSE',
      'Subresource Integrity string %j had an unexpected %j at position %d',
      SyntaxError);
    E('ERR_STREAM_ALREADY_FINISHED',
      'Cannot call %s after a stream was finished',
      Error);
    E('ERR_STREAM_CANNOT_PIPE', 'Cannot pipe, not readable', Error);
    E('ERR_STREAM_DESTROYED', 'Cannot call %s after a stream was destroyed', Error);
    E('ERR_STREAM_ITER_MISSING_FLAG',
      'The stream/iter API requires the --experimental-stream-iter flag', TypeError);
    E('ERR_STREAM_NULL_VALUES', 'May not write null values to stream', TypeError);
    E('ERR_STREAM_PREMATURE_CLOSE', 'Premature close', Error);
    E('ERR_STREAM_PUSH_AFTER_EOF', 'stream.push() after EOF', Error);
    E('ERR_STREAM_UNABLE_TO_PIPE', 'Cannot pipe to a closed or destroyed stream', Error);
    E('ERR_STREAM_UNSHIFT_AFTER_END_EVENT',
      'stream.unshift() after end event', Error);
    E('ERR_STREAM_WRAP', 'Stream has StringDecoder set or is in objectMode', Error);
    E('ERR_STREAM_WRITE_AFTER_END', 'write after end', Error);
    E('ERR_SYNTHETIC', 'JavaScript Callstack', Error);
    E('ERR_SYSTEM_ERROR', 'A system error occurred', SystemError, HideStackFramesError);
    E('ERR_TEST_FAILURE', function(error, failureType) {
      hideInternalStackFrames(this);
      assert(typeof failureType === 'string' || typeof failureType === 'symbol',
             "The 'failureType' argument must be of type string or symbol.");

      let msg = error?.message ?? error;

      if (typeof msg !== 'string') {
        msg = inspectWithNoCustomRetry(msg);
      }

      this.failureType = failureType;
      this.cause = error;
      return msg;
    }, Error);
    E('ERR_THROTTLED', 'The call was dropped by the throttled function', Error);
    E('ERR_TLS_ALPN_CALLBACK_INVALID_RESULT', (value, protocols) => {
      return `ALPN callback returned a value (${
        value
      }) that did not match any of the client's offered protocols (${
        protocols.join(', ')
      })`;
    }, TypeError);
    E('ERR_TLS_ALPN_CALLBACK_WITH_PROTOCOLS',
      'The ALPNCallback and ALPNProtocols TLS options are mutually exclusive',
      TypeError);
    E('ERR_TLS_CERT_ALTNAME_FORMAT', 'Invalid subject alternative name string',
      SyntaxError);
    E('ERR_TLS_CERT_ALTNAME_INVALID', function(reason, host, cert) {
      this.reason = reason;
      this.host = host;
      this.cert = cert;
      return `Hostname/IP does not match certificate's altnames: ${reason}`;
    }, Error);
    E('ERR_TLS_DH_PARAM_SIZE', 'DH parameter size %s is less than 2048', Error);
    E('ERR_TLS_HANDSHAKE_TIMEOUT', 'TLS handshake timeout', Error);
    E('ERR_TLS_INVALID_CONTEXT', '%s must be a SecureContext', TypeError);
    E('ERR_TLS_INVALID_PROTOCOL_VERSION',
      '%j is not a valid %s TLS protocol version', TypeError);
    E('ERR_TLS_INVALID_STATE', 'TLS socket connection must be securely established',
      Error);
    E('ERR_TLS_PROTOCOL_VERSION_CONFLICT',
      'TLS protocol version %j conflicts with secureProtocol %j', TypeError);
    E('ERR_TLS_RENEGOTIATION_DISABLED',
      'TLS session renegotiation disabled for this socket', Error);
    E('ERR_TLS_RENEGOTIATION_UNSUPPORTED',
      'TLS session renegotiation is unsupported by this TLS implementation', Error);

    E('ERR_TLS_REQUIRED_SERVER_NAME',
      '"servername" is required parameter for Server.addContext', Error);
    E('ERR_TLS_SESSION_ATTACK', 'TLS session renegotiation attack detected', Error);
    E('ERR_TLS_SNI_FROM_SERVER',
      'Cannot issue SNI from a TLS server-side socket', Error);
    E('ERR_TRACE_EVENTS_CATEGORY_REQUIRED',
      'At least one category is required', TypeError);
    E('ERR_TRACE_EVENTS_UNAVAILABLE', 'Trace events are unavailable', Error);

    E('ERR_TRAILING_JUNK_AFTER_STREAM_END', 'Trailing junk found after the end of the compressed stream', TypeError);

    E('ERR_TTY_INIT_FAILED', 'TTY initialization failed', SystemError);
    E('ERR_UNAVAILABLE_DURING_EXIT', 'Cannot call function in process exit ' +
      'handler', Error);
    E('ERR_UNCAUGHT_EXCEPTION_CAPTURE_ALREADY_SET',
      '`process.setupUncaughtExceptionCapture()` was called while a capture ' +
        'callback was already active',
      Error);
    E('ERR_UNESCAPED_CHARACTERS', '%s contains unescaped characters', TypeError);
    E('ERR_UNHANDLED_ERROR',
      (err = undefined) => {
        const msg = 'Unhandled error.';
        if (err === undefined) return msg;
        return `${msg} (${err})`;
      }, Error);
    E('ERR_UNKNOWN_BUILTIN_MODULE', 'No such built-in module: %s', Error);
    E('ERR_UNKNOWN_CREDENTIAL', '%s identifier does not exist: %s', Error);
    E('ERR_UNKNOWN_ENCODING', 'Unknown encoding: %s', TypeError);
    E('ERR_UNKNOWN_FILE_EXTENSION', 'Unknown file extension "%s" for %s', TypeError);
    E('ERR_UNKNOWN_MODULE_FORMAT', 'Unknown module format: %s for URL %s',
      RangeError);
    E('ERR_UNKNOWN_SIGNAL', 'Unknown signal: %s', TypeError, HideStackFramesError);
    E('ERR_UNSUPPORTED_DIR_IMPORT', function(path, base, exactUrl) {
      lazyInternalUtil().setOwnProperty(this, 'url', exactUrl);
      return `Directory import '${path}' is not supported ` +
        `resolving ES modules imported from ${base}`;
    }, Error);
    E('ERR_UNSUPPORTED_ESM_URL_SCHEME', (url, supported) => {
      let msg = `Only URLs with a scheme in: ${formatList(supported)} are supported by the default ESM loader`;
      if (isWindows && url.protocol.length === 2) {
        msg +=
          '. On Windows, absolute paths must be valid file:// URLs';
      }
      msg += `. Received protocol '${url.protocol}'`;
      return msg;
    }, Error);
    E('ERR_UNSUPPORTED_NODE_MODULES_TYPE_STRIPPING',
      'Stripping types is currently unsupported for files under node_modules, for "%s"',
      Error);
    E('ERR_UNSUPPORTED_RESOLVE_REQUEST',
      'Failed to resolve module specifier "%s" from "%s": Invalid relative URL or base scheme is not hierarchical.',
      TypeError);
    E('ERR_UNSUPPORTED_TYPESCRIPT_SYNTAX', '%s', SyntaxError);
    E('ERR_USE_AFTER_CLOSE', '%s was closed', Error);

    E('ERR_VALID_PERFORMANCE_ENTRY_TYPE',
      'At least one valid performance entry type is required', Error);
    E('ERR_VFS_INVALID_TARGET',
      '%s is not a valid --vfs-load source: must be an existing file or directory', Error);
    E('ERR_VM_DYNAMIC_IMPORT_CALLBACK_MISSING',
      'A dynamic import callback was not specified.', TypeError);
    E('ERR_VM_DYNAMIC_IMPORT_CALLBACK_MISSING_FLAG',
      'A dynamic import callback was invoked without --experimental-vm-modules',
      TypeError);
    E('ERR_VM_MODULE_ALREADY_LINKED', 'Module has already been linked', Error);
    E('ERR_VM_MODULE_CANNOT_CREATE_CACHED_DATA',
      'Cached data cannot be created for a module which has been evaluated', Error);
    E('ERR_VM_MODULE_DIFFERENT_CONTEXT',
      'Linked modules must use the same context', Error);
    E('ERR_VM_MODULE_LINK_FAILURE', function(message, cause) {
      this.cause = cause;
      return message;
    }, Error);
    E('ERR_VM_MODULE_NOT_MODULE',
      'Provided module is not an instance of Module', Error);
    E('ERR_VM_MODULE_STATUS', 'Module status %s', Error);
    E('ERR_WASI_ALREADY_STARTED', 'WASI instance has already started', Error);
    E('ERR_WEBASSEMBLY_NOT_SUPPORTED',
      'WebAssembly is not supported in this environment, but is required for %s',
      Error);
    E('ERR_WEBASSEMBLY_RESPONSE', 'WebAssembly response %s', TypeError);
    E('ERR_WORKER_HANDLE_NOT_TRANSFERABLE',
      '%s cannot be transferred in its current state; it must be a freshly ' +
      'created or accepted handle that has not started reading and has no ' +
      'pending writes', Error);
    E('ERR_WORKER_INIT_FAILED', 'Worker initialization failure: %s', Error);
    E('ERR_WORKER_INVALID_EXEC_ARGV', (errors, msg = 'invalid execArgv flags') =>
      `Initiated Worker with ${msg}: ${errors.join(', ')}`,
      Error);
    E('ERR_WORKER_MESSAGING_ERRORED', 'The destination thread threw an error while processing the message', Error);
    E('ERR_WORKER_MESSAGING_FAILED', 'Cannot find the destination thread or listener', Error);
    E('ERR_WORKER_MESSAGING_SAME_THREAD', 'Cannot sent a message to the same thread', Error);
    E('ERR_WORKER_MESSAGING_TIMEOUT', 'Sending a message to another thread timed out', Error);
    E('ERR_WORKER_NOT_RUNNING', 'Worker instance not running', Error);
    E('ERR_WORKER_OUT_OF_MEMORY',
      'Worker terminated due to reaching memory limit: %s', Error);
    E('ERR_WORKER_PATH', (filename) =>
      'The worker script or module filename must be an absolute path or a ' +
      'relative path starting with \'./\' or \'../\'.' +
      (filename.startsWith('file://') ?
        ' Wrap file:// URLs with `new URL`.' : ''
      ) +
      (filename.startsWith('data:text/javascript') ?
        ' Wrap data: URLs with `new URL`.' : ''
      ) +
      ` Received "${filename}"`,
      TypeError);
    E('ERR_WORKER_UNSERIALIZABLE_ERROR',
      'Serializing an uncaught exception failed', Error);
    E('ERR_WORKER_UNSUPPORTED_OPERATION',
      '%s is not supported in workers', TypeError);
    E('ERR_ZIP_ARCHIVE_TOO_LARGE', 'ZIP archive structure exceeds the allowed size: %s', RangeError);
    E('ERR_ZIP_ENTRY_CORRUPT', 'ZIP entry is corrupt: %s', Error);
    E('ERR_ZIP_ENTRY_NOT_FOUND', 'no such entry %j in the archive', Error);
    E('ERR_ZIP_ENTRY_TOO_LARGE', 'ZIP entry exceeds the allowed size: %s', RangeError);
    E('ERR_ZIP_INVALID_ARCHIVE', 'invalid ZIP archive: %s', Error);
    E('ERR_ZIP_NOT_WRITABLE', 'this archive was not opened for writing', TypeError);
    E('ERR_ZIP_UNSUPPORTED_FEATURE', 'unsupported ZIP feature: %s', Error);
    E('ERR_ZSTD_INVALID_PARAM', '%s is not a valid zstd parameter', RangeError);
  },
  "internal/validators": function (module, exports, require, process, primordials, internalBinding) {
    /* eslint jsdoc/require-jsdoc: "error" */

    'use strict';

    const {
      ArrayIsArray,
      ArrayPrototypeIncludes,
      ArrayPrototypeJoin,
      ArrayPrototypeMap,
      NumberIsFinite,
      NumberIsInteger,
      NumberIsNaN,
      NumberMAX_SAFE_INTEGER,
      NumberMIN_SAFE_INTEGER,
      NumberParseInt,
      ObjectPrototypeHasOwnProperty,
      RegExpPrototypeExec,
      String,
      StringPrototypeIncludes,
      StringPrototypeToUpperCase,
      StringPrototypeTrim,
    } = primordials;

    const {
      codes: {
        ERR_INVALID_ARG_TYPE: { HideStackFramesError: ERR_INVALID_ARG_TYPE },
        ERR_INVALID_ARG_VALUE: { HideStackFramesError: ERR_INVALID_ARG_VALUE },
        ERR_INVALID_THIS: { HideStackFramesError: ERR_INVALID_THIS },
        ERR_OUT_OF_RANGE: { HideStackFramesError: ERR_OUT_OF_RANGE },
        ERR_SOCKET_BAD_PORT: { HideStackFramesError: ERR_SOCKET_BAD_PORT },
        ERR_UNKNOWN_SIGNAL: { HideStackFramesError: ERR_UNKNOWN_SIGNAL },
      },
      hideStackFrames,
    } = require('internal/errors');
    const { normalizeEncoding } = require('internal/util');
    const {
      isAsyncFunction,
      isArrayBufferView,
      isRegExp,
    } = require('internal/util/types');
    const { signals } = internalBinding('constants').os;

    function isInt32(value) {
      return value === (value | 0);
    }

    function isUint32(value) {
      return value === (value >>> 0);
    }

    const octalReg = /^[0-7]+$/;
    const modeDesc = 'must be a 32-bit unsigned integer or an octal string';

    function parseFileMode(value, name, def) {
      value ??= def;
      if (typeof value === 'string') {
        if (octalReg.exec(value) === null) {
          throw new ERR_INVALID_ARG_VALUE(name, value, modeDesc);
        }
        value = Number.parseInt(value, 8);
      }

      validateUint32(value, name);
      return value + 0;
    }

    const validateInteger = hideStackFrames(
      (value, name, min = NumberMIN_SAFE_INTEGER, max = NumberMAX_SAFE_INTEGER) => {
        if (typeof value !== 'number')
          throw new ERR_INVALID_ARG_TYPE(name, 'number', value);
        if (!Number.isInteger(value))
          throw new ERR_OUT_OF_RANGE(name, 'an integer', value);
        if (value < min || value > max)
          throw new ERR_OUT_OF_RANGE(name, `>= ${min} && <= ${max}`, value);
      },
    );

    const validateInt32 = hideStackFrames(
      (value, name, min = -2147483648, max = 2147483647) => {
        if (typeof value !== 'number') {
          throw new ERR_INVALID_ARG_TYPE(name, 'number', value);
        }
        if (!Number.isInteger(value)) {
          throw new ERR_OUT_OF_RANGE(name, 'an integer', value);
        }
        if (value < min || value > max) {
          throw new ERR_OUT_OF_RANGE(name, `>= ${min} && <= ${max}`, value);
        }
      },
    );

    const validateUint32 = hideStackFrames((value, name, positive = false) => {
      if (typeof value !== 'number') {
        throw new ERR_INVALID_ARG_TYPE(name, 'number', value);
      }
      if (!Number.isInteger(value)) {
        throw new ERR_OUT_OF_RANGE(name, 'an integer', value);
      }
      const min = positive ? 1 : 0;
      const max = 4_294_967_295;
      if (value < min || value > max) {
        throw new ERR_OUT_OF_RANGE(name, `>= ${min} && <= ${max}`, value);
      }
    });

    const validateString = hideStackFrames((value, name) => {
      if (typeof value !== 'string')
        throw new ERR_INVALID_ARG_TYPE(name, 'string', value);
    });

    const validateStringWithoutNullBytes = hideStackFrames((value, name) => {
      validateString(value, name);
      if (value.includes('\u0000')) {
        throw new ERR_INVALID_ARG_VALUE(name, value, 'must be a string without null bytes');
      }
    });

    const validateNumber = hideStackFrames((value, name, min = undefined, max) => {
      if (typeof value !== 'number')
        throw new ERR_INVALID_ARG_TYPE(name, 'number', value);

      if ((min != null && value < min) || (max != null && value > max) ||
        ((min != null || max != null) && Number.isNaN(value))) {
        throw new ERR_OUT_OF_RANGE(
          name,
          `${min != null ? `>= ${min}` : ''}${min != null && max != null ? ' && ' : ''}${max != null ? `<= ${max}` : ''}`,
          value);
      }
    });

    const validateOneOf = hideStackFrames((value, name, oneOf) => {
      if (!oneOf.includes(value)) {
        const allowed = (oneOf.map((v) =>
            (typeof v === 'string' ? `'${v}'` : String(v)))).join(', ');
        const reason = 'must be one of: ' + allowed;
        throw new ERR_INVALID_ARG_VALUE(name, value, reason);
      }
    });

    const validateBoolean = hideStackFrames((value, name) => {
      if (typeof value !== 'boolean')
        throw new ERR_INVALID_ARG_TYPE(name, 'boolean', value);
    });

    const kValidateObjectNone = 0;
    const kValidateObjectAllowNullable = 1 << 0;
    const kValidateObjectAllowArray = 1 << 1;
    const kValidateObjectAllowFunction = 1 << 2;
    const kValidateObjectAllowObjects = kValidateObjectAllowArray |
      kValidateObjectAllowFunction;
    const kValidateObjectAllowObjectsAndNull = kValidateObjectAllowNullable |
      kValidateObjectAllowArray |
      kValidateObjectAllowFunction;

    const validateObject = hideStackFrames(
      (value, name, options = kValidateObjectNone) => {
        if (options === kValidateObjectNone) {
          if (value === null || Array.isArray(value)) {
            throw new ERR_INVALID_ARG_TYPE(name, 'Object', value);
          }

          if (typeof value !== 'object') {
            throw new ERR_INVALID_ARG_TYPE(name, 'Object', value);
          }
        } else {
          const throwOnNullable = (kValidateObjectAllowNullable & options) === 0;

          if (throwOnNullable && value === null) {
            throw new ERR_INVALID_ARG_TYPE(name, 'Object', value);
          }

          const throwOnArray = (kValidateObjectAllowArray & options) === 0;

          if (throwOnArray && Array.isArray(value)) {
            throw new ERR_INVALID_ARG_TYPE(name, 'Object', value);
          }

          const throwOnFunction = (kValidateObjectAllowFunction & options) === 0;
          const typeofValue = typeof value;

          if (typeofValue !== 'object' && (throwOnFunction || typeofValue !== 'function')) {
            throw new ERR_INVALID_ARG_TYPE(name, 'Object', value);
          }
        }
      });

    const validateDictionary = hideStackFrames(
      (value, name) => {
        if (value != null && typeof value !== 'object' && typeof value !== 'function') {
          throw new ERR_INVALID_ARG_TYPE(name, 'a dictionary', value);
        }
      });

    const validateArray = hideStackFrames((value, name, minLength = 0) => {
      if (!Array.isArray(value)) {
        throw new ERR_INVALID_ARG_TYPE(name, 'Array', value);
      }
      if (value.length < minLength) {
        const reason = `must have a length of at least ${minLength}`;
        throw new ERR_INVALID_ARG_VALUE(name, value, reason);
      }
    });

    const validateStringArray = hideStackFrames((value, name) => {
      validateArray(value, name);
      for (let i = 0; i < value.length; ++i) {
        if (typeof value[i] !== 'string') {
          throw new ERR_INVALID_ARG_TYPE(`${name}[${i}]`, 'string', value[i]);
        }
      }
    });

    const validateBooleanArray = hideStackFrames((value, name) => {
      validateArray(value, name);
      for (let i = 0; i < value.length; ++i) {
        if (value[i] !== true && value[i] !== false) {
          throw new ERR_INVALID_ARG_TYPE(`${name}[${i}]`, 'boolean', value[i]);
        }
      }
    });

    function validateAbortSignalArray(value, name) {
      validateArray(value, name);
      for (let i = 0; i < value.length; i++) {
        const signal = value[i];
        const indexedName = `${name}[${i}]`;
        if (signal == null) {
          throw new ERR_INVALID_ARG_TYPE(indexedName, 'AbortSignal', signal);
        }
        validateAbortSignal(signal, indexedName);
      }
    }

    const validateSignalName = hideStackFrames((signal, name = 'signal') => {
      validateString(signal, name);

      if (signals[signal] === undefined) {
        if (signals[signal.toUpperCase()] !== undefined) {
          throw new ERR_UNKNOWN_SIGNAL(signal +
                                       ' (signals must use all capital letters)');
        }

        throw new ERR_UNKNOWN_SIGNAL(signal);
      }
    });

    const validateBuffer = hideStackFrames((buffer, name = 'buffer') => {
      if (!isArrayBufferView(buffer)) {
        throw new ERR_INVALID_ARG_TYPE(name,
                                       ['Buffer', 'TypedArray', 'DataView'],
                                       buffer);
      }
    });

    const validateEncoding = hideStackFrames((data, encoding) => {
      const normalizedEncoding = normalizeEncoding(encoding);
      const length = data.length;

      if (normalizedEncoding === 'hex' && length % 2 !== 0) {
        throw new ERR_INVALID_ARG_VALUE('encoding', encoding,
                                        `is invalid for data of length ${length}`);
      }
    });

    const validatePort = hideStackFrames((port, name = 'Port', allowZero = true) => {
      if ((typeof port !== 'number' && typeof port !== 'string') ||
          (typeof port === 'string' && port.trim().length === 0) ||
          +port !== (+port >>> 0) ||
          port > 0xFFFF ||
          (+port === 0 && !allowZero)) {
        throw new ERR_SOCKET_BAD_PORT(name, port, allowZero);
      }
      return port | 0;
    });

    const validateAbortSignal = hideStackFrames((signal, name) => {
      if (signal !== undefined &&
          (signal === null ||
           typeof signal !== 'object' ||
           !('aborted' in signal))) {
        throw new ERR_INVALID_ARG_TYPE(name, 'AbortSignal', signal);
      }
    });

    const validateFunction = hideStackFrames((value, name) => {
      if (typeof value !== 'function')
        throw new ERR_INVALID_ARG_TYPE(name, 'Function', value);
    });

    const validatePlainFunction = hideStackFrames((value, name) => {
      if (typeof value !== 'function' || isAsyncFunction(value))
        throw new ERR_INVALID_ARG_TYPE(name, 'Function', value);
    });

    const validateUndefined = hideStackFrames((value, name) => {
      if (value !== undefined)
        throw new ERR_INVALID_ARG_TYPE(name, 'undefined', value);
    });

    function validateUnion(value, name, union) {
      if (!union.includes(value)) {
        throw new ERR_INVALID_ARG_TYPE(name, `('${union.join('|')}')`, value);
      }
    }

    /*
      The rules for the Link header field are described here:
      https://www.rfc-editor.org/rfc/rfc8288.html#section-3

      This regex validates any string surrounded by angle brackets
      (not necessarily a valid URI reference) followed by zero or more
      link-params separated by semicolons.
    */
    const linkValueRegExp = /^(?:<[^>\r\n]*>)(?:\s*;\s*[^;"\s]+(?:=(")?[^;"\s]*\1)?)*$/;

    const validateLinkHeaderFormat = hideStackFrames((value, name) => {
      if (
        typeof value === 'undefined' ||
        !linkValueRegExp.exec(value)
      ) {
        throw new ERR_INVALID_ARG_VALUE(
          name,
          value,
          'must be an array or string of format "</styles.css>; rel=preload; as=style"',
        );
      }
    });

    const validateThisInternalField = hideStackFrames((object, fieldKey, className) => {
      if (typeof object !== 'object' || object === null || !ObjectPrototypeHasOwnProperty(object, fieldKey)) {
        throw new ERR_INVALID_THIS(className);
      }
    });

    const validateLinkHeaderValue = hideStackFrames((hints) => {
      if (typeof hints === 'string') {
        validateLinkHeaderFormat.withoutStackTrace(hints, 'hints');
        return hints;
      } else if (Array.isArray(hints)) {
        const hintsLength = hints.length;
        let result = '';

        if (hintsLength === 0) {
          return result;
        }

        for (let i = 0; i < hintsLength; i++) {
          const link = hints[i];
          validateLinkHeaderFormat.withoutStackTrace(link, 'hints');
          result += link;

          if (i !== hintsLength - 1) {
            result += ', ';
          }
        }

        return result;
      }

      throw new ERR_INVALID_ARG_VALUE(
        'hints',
        hints,
        'must be an array or string of format "</styles.css>; rel=preload; as=style"',
      );
    });

    const validateIgnoreOptionElement = hideStackFrames((value, name) => {
      if (typeof value === 'string') {
        if (value.length === 0)
          throw new ERR_INVALID_ARG_VALUE(name, value, 'must be a non-empty string');
        return;
      }
      if (isRegExp(value)) return;
      if (typeof value === 'function') return;
      throw new ERR_INVALID_ARG_TYPE(name, ['string', 'RegExp', 'Function'], value);
    });

    const validateIgnoreOption = hideStackFrames((value, name) => {
      if (value == null) return;
      if (Array.isArray(value)) {
        for (let i = 0; i < value.length; i++) {
          validateIgnoreOptionElement(value[i], `${name}[${i}]`);
        }
        return;
      }
      validateIgnoreOptionElement(value, name);
    });

    const validateFiniteNumber = hideStackFrames((number, name) => {
      if (number === undefined) {
        return false;
      }

      if (Number.isFinite(number)) {
        return true; // Is a valid number
      }

      if (Number.isNaN(number)) {
        return false;
      }

      validateNumber(number, name);

      throw new ERR_OUT_OF_RANGE(name, 'a finite number', number);
    });

    const checkRangesOrGetDefault = hideStackFrames(
      (number, name, lower, upper, def) => {
        if (!validateFiniteNumber(number, name)) {
          return def;
        }
        if (number < lower || number > upper) {
          throw new ERR_OUT_OF_RANGE(name, `>= ${lower} and <= ${upper}`, number);
        }
        return number;
      },
    );

    module.exports = {
      isInt32,
      isUint32,
      parseFileMode,
      validateArray,
      validateStringArray,
      validateBooleanArray,
      validateAbortSignalArray,
      validateBoolean,
      validateBuffer,
      validateDictionary,
      validateEncoding,
      validateFunction,
      validateIgnoreOption,
      validateInt32,
      validateInteger,
      validateNumber,
      validateObject,
      kValidateObjectNone,
      kValidateObjectAllowNullable,
      kValidateObjectAllowArray,
      kValidateObjectAllowFunction,
      kValidateObjectAllowObjects,
      kValidateObjectAllowObjectsAndNull,
      validateOneOf,
      validatePlainFunction,
      validatePort,
      validateSignalName,
      validateString,
      validateStringWithoutNullBytes,
      validateUint32,
      validateUndefined,
      validateUnion,
      validateAbortSignal,
      validateLinkHeaderValue,
      validateThisInternalField,
      validateFiniteNumber,
      checkRangesOrGetDefault,
    };
  },
  "internal/util": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayFrom,
      ArrayPrototypePush,
      ArrayPrototypeSlice,
      ArrayPrototypeSort,
      Error,
      ErrorCaptureStackTrace,
      FunctionPrototypeCall,
      FunctionPrototypeSymbolHasInstance,
      NumberParseInt,
      ObjectDefineProperties,
      ObjectDefineProperty,
      ObjectFreeze,
      ObjectGetOwnPropertyDescriptor,
      ObjectGetOwnPropertyDescriptors,
      ObjectGetPrototypeOf,
      ObjectKeys,
      ObjectSetPrototypeOf,
      ObjectValues,
      Promise,
      ReflectApply,
      ReflectConstruct,
      RegExpPrototypeExec,
      RegExpPrototypeGetDotAll,
      RegExpPrototypeGetGlobal,
      RegExpPrototypeGetHasIndices,
      RegExpPrototypeGetIgnoreCase,
      RegExpPrototypeGetMultiline,
      RegExpPrototypeGetSource,
      RegExpPrototypeGetSticky,
      RegExpPrototypeGetUnicode,
      SafeMap,
      SafeSet,
      SafeWeakMap,
      SafeWeakRef,
      StringPrototypeIncludes,
      StringPrototypeReplace,
      StringPrototypeSlice,
      StringPrototypeToLowerCase,
      StringPrototypeToUpperCase,
      Symbol,
      SymbolFor,
      SymbolPrototypeGetDescription,
      SymbolReplace,
      SymbolSplit,
      globalThis,
    } = primordials;

    const {
      codes: {
        ERR_NO_CRYPTO,
        ERR_NO_TYPESCRIPT,
        ERR_UNKNOWN_SIGNAL,
        ERR_WEBASSEMBLY_NOT_SUPPORTED,
      },
      isErrorStackTraceLimitWritable,
      overrideStackTrace,
      uvErrmapGet,
    } = require('internal/errors');
    const { signals } = internalBinding('constants').os;
    const {
      constructSharedArrayBuffer,
      guessHandleType: _guessHandleType,
      defineLazyProperties,
      privateSymbols: {
        arrow_message_private_symbol,
        decorated_private_symbol,
      },
      sleep: _sleep,
    } = internalBinding('util');
    const { isNativeError, isPromise } = internalBinding('types');
    const { getOptionValue } = require('internal/options');
    const assert = require('internal/assert');
    const { encodings } = internalBinding('string_decoder');

    const noCrypto = !process.versions.openssl;
    const noTypeScript = !process.versions.amaro;

    const isWindows = process.platform === 'win32';
    const isMacOS = process.platform === 'darwin';

    const experimentalWarnings = new SafeSet();

    const colorRegExp = /\u001b\[\d\d?m/g; // eslint-disable-line no-control-regex

    let uvBinding;

    function lazyUv() {
      uvBinding ??= internalBinding('uv');
      return uvBinding;
    }

    function removeColors(str) {
      return str.replace(colorRegExp, '');
    }

    function isError(e) {
      return isNativeError(e) || FunctionPrototypeSymbolHasInstance(Error, e);
    }

    const codesWarned = new SafeSet();

    let validateString;
    let validateOneOf;

    function getDeprecationWarningEmitter(
      code, msg, deprecated, useEmitSync,
      shouldEmitWarning = () => true,
    ) {
      let warned = false;
      return function(arg) {
        if (!warned && shouldEmitWarning(arg)) {
          warned = true;
          if (code === 'ExperimentalWarning') {
            process.emitWarning(msg, code, deprecated);
          } else if (code !== undefined) {
            if (!codesWarned.has(code)) {
              const emitWarning = useEmitSync ?
                require('internal/process/warning').emitWarningSync :
                process.emitWarning;
              emitWarning(msg, 'DeprecationWarning', code, deprecated);
              codesWarned.add(code);
            }
          } else {
            process.emitWarning(msg, 'DeprecationWarning', deprecated);
          }
        }
      };
    }

    function isPendingDeprecation() {
      return getOptionValue('--pending-deprecation') &&
        !getOptionValue('--no-deprecation');
    }

    function deprecateProperty(key, msg, code, isPendingDeprecation) {
      const emitDeprecationWarning = getDeprecationWarningEmitter(
        code, msg, undefined, false, isPendingDeprecation,
      );
      return (options) => {
        if (key in options) {
          emitDeprecationWarning();
        }
      };
    }

    function pendingDeprecate(fn, msg, code) {
      const emitDeprecationWarning = getDeprecationWarningEmitter(
        code, msg, deprecated, false, isPendingDeprecation,
      );
      function deprecated(...args) {
        emitDeprecationWarning();
        return Reflect.apply(fn, this, args);
      }

      Object.defineProperty(deprecated, 'length', {
        __proto__: null,
        ...Object.getOwnPropertyDescriptor(fn, 'length'),
      });

      return deprecated;
    }

    function deprecate(fn, msg, code, useEmitSync, modifyPrototype = true) {
      if (validateString === undefined)
        ({ validateString } = require('internal/validators'));

      if (code !== undefined)
        validateString(code, 'code');

      const emitDeprecationWarning = getDeprecationWarningEmitter(
        code, msg, deprecated, useEmitSync,
      );

      function deprecated(...args) {
        if (!process.noDeprecation) {
          emitDeprecationWarning();
        }
        if (new.target) {
          return Reflect.construct(fn, args, new.target);
        }
        return Reflect.apply(fn, this, args);
      }

      if (modifyPrototype) {
        Object.setPrototypeOf(deprecated, fn);
        if (fn.prototype) {
          deprecated.prototype = fn.prototype;
        }

        Object.defineProperty(deprecated, 'length', {
          __proto__: null,
          ...Object.getOwnPropertyDescriptor(fn, 'length'),
        });
      }

      return deprecated;
    }

    function deprecateInstantiation(target, code, ...args) {
      assert(typeof code === 'string');

      getDeprecationWarningEmitter(code, `Instantiating ${target.name} without the 'new' keyword has been deprecated.`, target)();

      return Reflect.construct(target, args);
    }

    function decorateErrorStack(err) {
      if (!(isError(err) && err.stack) || err[decorated_private_symbol])
        return;

      const arrow = err[arrow_message_private_symbol];

      if (arrow) {
        err.stack = arrow + err.stack;
        err[decorated_private_symbol] = true;
      }
    }

    function assertCrypto() {
      if (noCrypto)
        throw new ERR_NO_CRYPTO();
    }

    function assertTypeScript() {
      if (noTypeScript)
        throw new ERR_NO_TYPESCRIPT();
      if (globalThis.WebAssembly === undefined)
        throw new ERR_WEBASSEMBLY_NOT_SUPPORTED('TypeScript');
    }

    function normalizeEncoding(enc) {
      if (enc == null || enc === 'utf8' || enc === 'utf-8') return 'utf8';
      return slowCases(enc);
    }

    function slowCases(enc) {
      switch (enc.length) {
        case 4:
          if (enc === 'UTF8') return 'utf8';
          if (enc === 'ucs2' || enc === 'UCS2') return 'utf16le';
          enc = enc.toLowerCase();
          if (enc === 'utf8') return 'utf8';
          if (enc === 'ucs2') return 'utf16le';
          break;
        case 3:
          if (enc === 'hex' || enc === 'HEX' ||
          enc.toLowerCase() === 'hex')
            return 'hex';
          break;
        case 5:
          if (enc === 'ascii') return 'ascii';
          if (enc === 'ucs-2') return 'utf16le';
          if (enc === 'UTF-8') return 'utf8';
          if (enc === 'ASCII') return 'ascii';
          if (enc === 'UCS-2') return 'utf16le';
          enc = enc.toLowerCase();
          if (enc === 'utf-8') return 'utf8';
          if (enc === 'ascii') return 'ascii';
          if (enc === 'ucs-2') return 'utf16le';
          break;
        case 6:
          if (enc === 'base64') return 'base64';
          if (enc === 'latin1' || enc === 'binary') return 'latin1';
          if (enc === 'BASE64') return 'base64';
          if (enc === 'LATIN1' || enc === 'BINARY') return 'latin1';
          enc = enc.toLowerCase();
          if (enc === 'base64') return 'base64';
          if (enc === 'latin1' || enc === 'binary') return 'latin1';
          break;
        case 7:
          if (enc === 'utf16le' || enc === 'UTF16LE' ||
          enc.toLowerCase() === 'utf16le')
            return 'utf16le';
          break;
        case 8:
          if (enc === 'utf-16le' || enc === 'UTF-16LE' ||
          enc.toLowerCase() === 'utf-16le')
            return 'utf16le';
          break;
        case 9:
          if (enc === 'base64url' || enc === 'BASE64URL' ||
          enc.toLowerCase() === 'base64url')
            return 'base64url';
          break;
        default:
          if (enc === '') return 'utf8';
      }
    }

    function emitExperimentalWarning(feature, messagePrefix, code, ctor) {
      if (experimentalWarnings.has(feature)) return;
      experimentalWarnings.add(feature);
      let msg = `${feature} is an experimental feature and might change at any time`;
      if (messagePrefix) {
        msg = messagePrefix + msg;
      }
      process.emitWarning(msg, 'ExperimentalWarning', code, ctor);
    }

    function filterDuplicateStrings(items, low) {
      const map = new SafeMap();
      for (let i = 0; i < items.length; i++) {
        const item = items[i];
        const key = item.toLowerCase();
        if (low) {
          map.set(key, key);
        } else {
          map.set(key, item);
        }
      }
      return (Array.from(map.values())).sort();
    }

    function cachedResult(fn) {
      let result;
      return () => {
        if (result === undefined)
          result = fn();
        return result.slice();
      };
    }

    let signalsToNamesMapping;
    function getSignalsToNamesMapping() {
      if (signalsToNamesMapping !== undefined)
        return signalsToNamesMapping;

      signalsToNamesMapping = { __proto__: null };
      for (const key in signals) {
        signalsToNamesMapping[signals[key]] = key;
      }

      return signalsToNamesMapping;
    }

    function convertToValidSignal(signal) {
      if (typeof signal === 'number' && getSignalsToNamesMapping()[signal])
        return signal;

      if (typeof signal === 'string') {
        const signalName = signals[signal.toUpperCase()];
        if (signalName) return signalName;
      }

      throw new ERR_UNKNOWN_SIGNAL(signal);
    }

    function convertProcessSignalToExitCode(signalCode) {
      if (validateOneOf === undefined)
        ({ validateOneOf } = require('internal/validators'));

      validateOneOf(signalCode, 'signalCode', Object.keys(signals));

      return 128 + signals[signalCode];
    }

    function getConstructorOf(obj) {
      while (obj) {
        const descriptor = Object.getOwnPropertyDescriptor(obj, 'constructor');
        if (descriptor !== undefined &&
            typeof descriptor.value === 'function' &&
            descriptor.value.name !== '') {
          return descriptor.value;
        }

        obj = Object.getPrototypeOf(obj);
      }

      return null;
    }

    let cachedURL;
    let cachedCWD;

    function getCWDURL() {
      const { sep } = require('path');
      const { pathToFileURL } = require('internal/url');

      let cwd;

      try {
        cwd = process.cwd();
      } catch {
        cachedURL ??= pathToFileURL(sep);
      }

      if (cwd != null && cwd !== cachedCWD) {
        cachedURL = pathToFileURL(cwd + sep);
        cachedCWD = cwd;
      }

      return cachedURL;
    }

    function getSystemErrorMessage(err) {
      return lazyUv().getErrorMessage(err);
    }

    function getSystemErrorName(err) {
      const entry = uvErrmapGet(err);
      return entry ? entry[0] : `Unknown system error ${err}`;
    }

    function getSystemErrorMap() {
      return lazyUv().getErrorMap();
    }

    const kCustomPromisifiedSymbol = Symbol.for('nodejs.util.promisify.custom');
    const kCustomPromisifyArgsSymbol = Symbol('customPromisifyArgs');

    let validateFunction;

    function promisify(original) {
      if (validateFunction === undefined)
        ({ validateFunction } = require('internal/validators'));

      validateFunction(original, 'original');

      if (original[kCustomPromisifiedSymbol]) {
        const fn = original[kCustomPromisifiedSymbol];

        validateFunction(fn, 'util.promisify.custom');

        return Object.defineProperty(fn, kCustomPromisifiedSymbol, {
          __proto__: null,
          value: fn, enumerable: false, writable: false, configurable: true,
        });
      }

      const argumentNames = original[kCustomPromisifyArgsSymbol];

      function fn(...args) {
        return new Promise((resolve, reject) => {
          args.push((err, ...values) => {
            if (err) {
              return reject(err);
            }
            if (argumentNames !== undefined && values.length > 1) {
              const obj = {};
              for (let i = 0; i < argumentNames.length; i++)
                obj[argumentNames[i]] = values[i];
              resolve(obj);
            } else {
              resolve(values[0]);
            }
          });
          if (isPromise(Reflect.apply(original, this, args))) {
            process.emitWarning('Calling promisify on a function that returns a Promise is likely a mistake.',
                                'DeprecationWarning', 'DEP0174');
          }
        });
      }

      Object.setPrototypeOf(fn, Object.getPrototypeOf(original));

      Object.defineProperty(fn, kCustomPromisifiedSymbol, {
        __proto__: null,
        value: fn, enumerable: false, writable: false, configurable: true,
      });

      const descriptors = ObjectGetOwnPropertyDescriptors(original);
      const propertiesValues = Object.values(descriptors);
      for (let i = 0; i < propertiesValues.length; i++) {
        Object.setPrototypeOf(propertiesValues[i], null);
      }
      return Object.defineProperties(fn, descriptors);
    }

    promisify.custom = kCustomPromisifiedSymbol;

    function join(output, separator) {
      let str = '';
      if (output.length !== 0) {
        const lastIndex = output.length - 1;
        for (let i = 0; i < lastIndex; i++) {
          str += output[i];
          str += separator;
        }
        str += output[lastIndex];
      }
      return str;
    }

    function spliceOne(list, index) {
      for (; index + 1 < list.length; index++)
        list[index] = list[index + 1];
      list.pop();
    }

    const kNodeModulesRE = /^(?:.*)[\\/]node_modules[\\/]/;

    function isUnderNodeModules(filename) {
      return filename && (kNodeModulesRE.exec(filename) !== null);
    }

    // the same frames as node's, which come from a function in a context
    function structuredStack() {
      return internalBinding('util').getCallSites(Infinity).map((site) => ({
        getFileName: () => site.scriptName,
        getFunctionName: () => site.functionName,
        getLineNumber: () => site.lineNumber,
        getColumnNumber: () => site.columnNumber,
      }));
    }

    function getStructuredStack() {
      // returned as it is, the call would take this function's frame away
      const frames = structuredStack();
      return frames;
    }

    function once(callback, { preserveReturnValue = false } = kEmptyObject) {
      let called = false;
      let returnValue;
      return function(...args) {
        if (called) return returnValue;
        called = true;
        const result = Reflect.apply(callback, this, args);
        returnValue = preserveReturnValue ? result : undefined;
        return result;
      };
    }

    let validateUint32;

    function sleep(msec) {
      if (validateUint32 === undefined)
        ({ validateUint32 } = require('internal/validators'));

      validateUint32(msec, 'msec');
      _sleep(msec);
    }

    function defineOperation(target, name, method) {
      Object.defineProperty(target, name, {
        __proto__: null,
        writable: true,
        enumerable: true,
        configurable: true,
        value: method,
      });
    }

    function exposeInterface(target, name, interfaceObject) {
      Object.defineProperty(target, name, {
        __proto__: null,
        writable: true,
        enumerable: false,
        configurable: true,
        value: interfaceObject,
      });
    }

    function exposeNamespace(target, name, namespaceObject) {
      Object.defineProperty(target, name, {
        __proto__: null,
        writable: true,
        enumerable: false,
        configurable: true,
        value: namespaceObject,
      });
    }

    function defineReplaceableLazyAttribute(target, id, keys, writable = true, check) {
      let mod;
      for (let i = 0; i < keys.length; i++) {
        const key = keys[i];
        let value;
        let setterCalled = false;

        function get() {
          if (check !== undefined) {
            FunctionPrototypeCall(check, this);
          }
          if (setterCalled) {
            return value;
          }
          mod ??= require(id);
          value ??= mod[key];
          return value;
        }

        Object.defineProperty(get, 'name', {
          __proto__: null,
          value: `get ${key}`,
        });

        function set(val) {
          setterCalled = true;
          value = val;
        }
        Object.defineProperty(set, 'name', {
          __proto__: null,
          value: `set ${key}`,
        });

        Object.defineProperty(target, key, {
          __proto__: null,
          enumerable: true,
          configurable: true,
          get,
          set: writable ? set : undefined,
        });
      }
    }

    function exposeLazyInterfaces(target, id, keys) {
      defineLazyProperties(target, id, keys, false);
    }

    let _DOMException;
    const lazyDOMExceptionClass = () => {
      _DOMException ??= internalBinding('messaging').DOMException;
      return _DOMException;
    };

    const lazyDOMException = (message, name) => {
      _DOMException ??= internalBinding('messaging').DOMException;
      if (isErrorStackTraceLimitWritable()) {
        const limit = Error.stackTraceLimit;
        Error.stackTraceLimit = 0;
        const ex = new _DOMException(message, name);
        Error.stackTraceLimit = limit;
        Error.captureStackTrace(ex, lazyDOMException);
        return ex;
      }
      return new _DOMException(message, name);

    };

    const kEnumerableProperty = Object.freeze({
      __proto__: null,
      enumerable: true,
    });

    const kEmptyObject = Object.freeze({ __proto__: null });

    function setOwnProperty(obj, key, value) {
      Object.defineProperty(obj, key, {
        __proto__: null,
        configurable: true,
        enumerable: true,
        value,
        writable: true,
      });
      return value;
    }

    let internalGlobal;
    function getInternalGlobal() {
      if (internalGlobal == null) {
        const { runInNewContext } = require('vm');
        internalGlobal = runInNewContext('this', undefined, { contextName: 'internal' });
      }
      return internalGlobal;
    }

    function SideEffectFreeRegExpPrototypeExec(regex, string) {
      const { RegExp: RegExpFromAnotherRealm } = getInternalGlobal();
      return FunctionPrototypeCall(RegExpFromAnotherRealm.prototype.exec, regex, string);
    }

    const crossRealmRegexes = new SafeWeakMap();
    function getCrossRealmRegex(regex) {
      const cached = crossRealmRegexes.get(regex);
      if (cached) return cached;

      let flagString = '';
      if (RegExpPrototypeGetHasIndices(regex)) flagString += 'd';
      if (RegExpPrototypeGetGlobal(regex)) flagString += 'g';
      if (RegExpPrototypeGetIgnoreCase(regex)) flagString += 'i';
      if (RegExpPrototypeGetMultiline(regex)) flagString += 'm';
      if (RegExpPrototypeGetDotAll(regex)) flagString += 's';
      if (RegExpPrototypeGetUnicode(regex)) flagString += 'u';
      if (RegExpPrototypeGetSticky(regex)) flagString += 'y';

      const { RegExp: RegExpFromAnotherRealm } = getInternalGlobal();
      const crossRealmRegex = new RegExpFromAnotherRealm(RegExpPrototypeGetSource(regex), flagString);
      crossRealmRegexes.set(regex, crossRealmRegex);
      return crossRealmRegex;
    }

    function SideEffectFreeRegExpPrototypeSymbolReplace(regex, string, replacement) {
      return getCrossRealmRegex(regex)[SymbolReplace](string, replacement);
    }

    function SideEffectFreeRegExpPrototypeSymbolSplit(regex, string, limit = undefined) {
      return getCrossRealmRegex(regex)[SymbolSplit](string, limit);
    }

    function getLazy(initializer) {
      let value;
      let initialized = false;
      return function() {
        if (initialized === false) {
          value = initializer();
          initialized = true;
        }
        return value;
      };
    }

    function setupCoverageHooks(dir) {
      const cwd = require('internal/process/execution').tryGetCwd();
      const { resolve } = require('path');
      const coverageDirectory = resolve(cwd, dir);
      const { sourceMapCacheToObject } =
        require('internal/source_map/source_map_cache');

      if (process.features.inspector) {
        internalBinding('profiler').setCoverageDirectory(coverageDirectory);
        internalBinding('profiler').setSourceMapCacheGetter(sourceMapCacheToObject);
      } else {
        process.emitWarning('The inspector is disabled, ' +
                            'coverage could not be collected',
                            'Warning');
        return '';
      }
      return coverageDirectory;
    }

    function countBinaryOnes(n) {
      n = n - ((n >>> 1) & 0x55555555);
      n = (n & 0x33333333) + ((n >>> 2) & 0x33333333);
      return ((n + (n >>> 4) & 0xF0F0F0F) * 0x1010101) >>> 24;
    }

    function getCIDR(address, netmask, family) {
      let ones = 0;
      let split = '.';
      let range = 10;
      let groupLength = 8;
      let hasZeros = false;
      let lastPos = 0;

      if (family === 'IPv6') {
        split = ':';
        range = 16;
        groupLength = 16;
      }

      for (let i = 0; i < netmask.length; i++) {
        if (netmask[i] !== split) {
          if (i + 1 < netmask.length) {
            continue;
          }
          i++;
        }
        const part = netmask.slice(lastPos, i);
        lastPos = i + 1;
        if (part !== '') {
          if (hasZeros) {
            if (part !== '0') {
              return null;
            }
          } else {
            const binary = Number.parseInt(part, range);
            const binaryOnes = countBinaryOnes(binary);
            ones += binaryOnes;
            if (binaryOnes !== groupLength) {
              if (binary.toString(2).includes('01')) {
                return null;
              }
              hasZeros = true;
            }
          }
        }
      }

      return `${address}/${ones}`;
    }

    const handleTypes = ['TCP', 'TTY', 'UDP', 'FILE', 'PIPE', 'UNKNOWN'];
    function guessHandleType(fd) {
      const type = _guessHandleType(fd);
      return handleTypes[type];
    }

    class WeakReference {
      #weak = null;
      #strong = null;
      #refCount = 0;
      constructor(object) {
        this.#weak = new SafeWeakRef(object);
      }

      incRef() {
        this.#refCount++;
        if (this.#refCount === 1) {
          const derefed = this.#weak.deref();
          if (derefed !== undefined) {
            this.#strong = derefed;
          }
        }
        return this.#refCount;
      }

      decRef() {
        this.#refCount--;
        if (this.#refCount === 0) {
          this.#strong = null;
        }
        return this.#refCount;
      }

      get() {
        return this.#weak.deref();
      }
    }

    const encodingsMap = { __proto__: null };
    for (let i = 0; i < encodings.length; ++i)
      encodingsMap[encodings[i]] = i;

    function assignFunctionName(name, fn, descriptor = kEmptyObject) {
      if (typeof name !== 'string') {
        const symbolDescription = SymbolPrototypeGetDescription(name);
        assert(symbolDescription !== undefined, 'Attempted to name function after descriptionless Symbol');
        name = `[${symbolDescription}]`;
      }
      return Object.defineProperty(fn, 'name', {
        __proto__: null,
        writable: false,
        enumerable: false,
        configurable: true,
        ...Object.getOwnPropertyDescriptor(fn, 'name'),
        ...descriptor,
        value: name,
      });
    }

    module.exports = {
      getLazy,
      assertCrypto,
      assertTypeScript,
      assignFunctionName,
      cachedResult,
      constructSharedArrayBuffer,
      convertProcessSignalToExitCode,
      convertToValidSignal,
      decorateErrorStack,
      defineOperation,
      defineLazyProperties,
      defineReplaceableLazyAttribute,
      deprecate,
      deprecateInstantiation,
      deprecateProperty,
      emitExperimentalWarning,
      encodingsMap,
      exposeInterface,
      exposeLazyInterfaces,
      exposeNamespace,
      filterDuplicateStrings,
      getConstructorOf,
      getCIDR,
      getCWDURL,
      getStructuredStack,
      getSystemErrorMap,
      getSystemErrorName,
      getSystemErrorMessage,
      guessHandleType,
      isError,
      isUnderNodeModules,
      isMacOS,
      isWindows,
      join,
      lazyDOMException,
      lazyDOMExceptionClass,
      normalizeEncoding,
      once,
      promisify,
      SideEffectFreeRegExpPrototypeExec,
      SideEffectFreeRegExpPrototypeSymbolReplace,
      SideEffectFreeRegExpPrototypeSymbolSplit,
      sleep,
      spliceOne,
      setupCoverageHooks,
      removeColors,

      customPromisifyArgs: kCustomPromisifyArgsSymbol,

      customInspectSymbol: Symbol.for('nodejs.util.inspect.custom'),

      kIsEncodingSymbol: Symbol('kIsEncodingSymbol'),
      kVmBreakFirstLineSymbol: Symbol('kVmBreakFirstLineSymbol'),

      kEmptyObject,
      kEnumerableProperty,
      setOwnProperty,
      pendingDeprecate,
      WeakReference,
      isPendingDeprecation,
      getDeprecationWarningEmitter,
    };
  },
  "internal/util/types": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayBufferIsView,
      ObjectDefineProperties,
      TypedArrayPrototypeGetSymbolToStringTag,
    } = primordials;

    function isDataView(value) {
      return ArrayBuffer.isView(value) && TypedArrayPrototypeGetSymbolToStringTag(value) === undefined;
    }

    function isTypedArray(value) {
      return TypedArrayPrototypeGetSymbolToStringTag(value) !== undefined;
    }

    function isUint8Array(value) {
      return TypedArrayPrototypeGetSymbolToStringTag(value) === 'Uint8Array';
    }

    function isUint8ClampedArray(value) {
      return TypedArrayPrototypeGetSymbolToStringTag(value) === 'Uint8ClampedArray';
    }

    function isUint16Array(value) {
      return TypedArrayPrototypeGetSymbolToStringTag(value) === 'Uint16Array';
    }

    function isUint32Array(value) {
      return TypedArrayPrototypeGetSymbolToStringTag(value) === 'Uint32Array';
    }

    function isInt8Array(value) {
      return TypedArrayPrototypeGetSymbolToStringTag(value) === 'Int8Array';
    }

    function isInt16Array(value) {
      return TypedArrayPrototypeGetSymbolToStringTag(value) === 'Int16Array';
    }

    function isInt32Array(value) {
      return TypedArrayPrototypeGetSymbolToStringTag(value) === 'Int32Array';
    }

    function isFloat16Array(value) {
      return TypedArrayPrototypeGetSymbolToStringTag(value) === 'Float16Array';
    }

    function isFloat32Array(value) {
      return TypedArrayPrototypeGetSymbolToStringTag(value) === 'Float32Array';
    }

    function isFloat64Array(value) {
      return TypedArrayPrototypeGetSymbolToStringTag(value) === 'Float64Array';
    }

    function isBigInt64Array(value) {
      return TypedArrayPrototypeGetSymbolToStringTag(value) === 'BigInt64Array';
    }

    function isBigUint64Array(value) {
      return TypedArrayPrototypeGetSymbolToStringTag(value) === 'BigUint64Array';
    }

    module.exports = {
      ...internalBinding('types'),
      isArrayBufferView: ArrayBufferIsView,
      isDataView,
      isTypedArray,
      isUint8Array,
      isUint8ClampedArray,
      isUint16Array,
      isUint32Array,
      isInt8Array,
      isInt16Array,
      isInt32Array,
      isFloat16Array,
      isFloat32Array,
      isFloat64Array,
      isBigInt64Array,
      isBigUint64Array,
    };

    let isCryptoKeyFn;
    let isKeyObjectFn;

    Object.defineProperties(module.exports, {
      isKeyObject: {
        __proto__: null,
        configurable: false,
        enumerable: true,
        value: function isKeyObject(obj) {
          if (!process.versions.openssl) {
            return false;
          }

          if (!isKeyObjectFn) {
            ({ isKeyObject: isKeyObjectFn } = require('internal/crypto/keys'));
          }

          return isKeyObjectFn(obj);
        },
      },
      isCryptoKey: {
        __proto__: null,
        configurable: false,
        enumerable: true,
        value: function isCryptoKey(obj) {
          if (!process.versions.openssl) {
            return false;
          }

          if (!isCryptoKeyFn) {
            ({ isCryptoKey: isCryptoKeyFn } = require('internal/crypto/keys'));
          }

          return isCryptoKeyFn(obj);
        },
      },
    });
  },
  "internal/util/inspect": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      AggregateError,
      AggregateErrorPrototype,
      Array,
      ArrayBuffer,
      ArrayBufferPrototype,
      ArrayIsArray,
      ArrayPrototype,
      ArrayPrototypeFilter,
      ArrayPrototypeForEach,
      ArrayPrototypeIncludes,
      ArrayPrototypeIndexOf,
      ArrayPrototypeJoin,
      ArrayPrototypeMap,
      ArrayPrototypePop,
      ArrayPrototypePush,
      ArrayPrototypePushApply,
      ArrayPrototypeSlice,
      ArrayPrototypeSort,
      ArrayPrototypeSplice,
      ArrayPrototypeUnshift,
      BigIntPrototypeValueOf,
      Boolean,
      BooleanPrototype,
      BooleanPrototypeValueOf,
      DataView,
      DataViewPrototype,
      Date,
      DatePrototype,
      DatePrototypeGetTime,
      DatePrototypeToISOString,
      DatePrototypeToString,
      Error,
      ErrorPrototype,
      ErrorPrototypeToString,
      Function,
      FunctionPrototype,
      FunctionPrototypeBind,
      FunctionPrototypeCall,
      FunctionPrototypeSymbolHasInstance,
      FunctionPrototypeToString,
      JSONStringify,
      Map,
      MapPrototype,
      MapPrototypeEntries,
      MapPrototypeGetSize,
      MathFloor,
      MathMax,
      MathMin,
      MathRound,
      MathSqrt,
      MathTrunc,
      Number,
      NumberIsFinite,
      NumberIsNaN,
      NumberParseFloat,
      NumberParseInt,
      NumberPrototype,
      NumberPrototypeToString,
      NumberPrototypeValueOf,
      Object,
      ObjectAssign,
      ObjectDefineProperty,
      ObjectGetOwnPropertyDescriptor,
      ObjectGetOwnPropertyNames,
      ObjectGetOwnPropertySymbols,
      ObjectGetPrototypeOf,
      ObjectIs,
      ObjectKeys,
      ObjectPrototype,
      ObjectPrototypeHasOwnProperty,
      ObjectPrototypePropertyIsEnumerable,
      ObjectPrototypeToString,
      ObjectSeal,
      ObjectSetPrototypeOf,
      Promise,
      PromisePrototype,
      RangeError,
      RangeErrorPrototype,
      ReflectApply,
      ReflectOwnKeys,
      RegExp,
      RegExpPrototype,
      RegExpPrototypeExec,
      RegExpPrototypeSymbolReplace,
      RegExpPrototypeSymbolSplit,
      RegExpPrototypeToString,
      SafeMap,
      SafeSet,
      SafeStringIterator,
      Set,
      SetPrototype,
      SetPrototypeGetSize,
      SetPrototypeValues,
      String,
      StringPrototype,
      StringPrototypeCharCodeAt,
      StringPrototypeCodePointAt,
      StringPrototypeEndsWith,
      StringPrototypeIncludes,
      StringPrototypeIndexOf,
      StringPrototypeLastIndexOf,
      StringPrototypeNormalize,
      StringPrototypePadEnd,
      StringPrototypePadStart,
      StringPrototypeRepeat,
      StringPrototypeReplace,
      StringPrototypeReplaceAll,
      StringPrototypeSlice,
      StringPrototypeSplit,
      StringPrototypeStartsWith,
      StringPrototypeToLowerCase,
      StringPrototypeValueOf,
      SymbolIterator,
      SymbolPrototypeToString,
      SymbolPrototypeValueOf,
      SymbolToPrimitive,
      SymbolToStringTag,
      TypeError,
      TypeErrorPrototype,
      TypedArray,
      TypedArrayPrototype,
      TypedArrayPrototypeGetLength,
      TypedArrayPrototypeGetSymbolToStringTag,
      Uint8Array,
      WeakMap,
      WeakMapPrototype,
      WeakSet,
      WeakSetPrototype,
      globalThis,
      uncurryThis,
    } = primordials;

    const {
      constants: {
        ALL_PROPERTIES,
        ONLY_ENUMERABLE,
        kPending,
        kRejected,
      },
      getOwnNonIndexProperties,
      getPromiseDetails,
      getProxyDetails,
      previewEntries,
      getConstructorName: internalGetConstructorName,
      getExternalValue,
    } = internalBinding('util');

    const {
      customInspectSymbol,
      isError,
      join,
      removeColors,
    } = require('internal/util');

    const {
      isStackOverflowError,
    } = require('internal/errors');

    const {
      isAsyncFunction,
      isGeneratorFunction,
      isAnyArrayBuffer,
      isArrayBuffer,
      isArgumentsObject,
      isBoxedPrimitive,
      isDataView,
      isExternal,
      isMap,
      isMapIterator,
      isModuleNamespaceObject,
      isNativeError,
      isPromise,
      isSet,
      isSetIterator,
      isWeakMap,
      isWeakSet,
      isRegExp,
      isDate,
      isTypedArray,
      isStringObject,
      isNumberObject,
      isBooleanObject,
      isBigIntObject,
    } = require('internal/util/types');

    const assert = require('internal/assert');

    const { BuiltinModule } = require('internal/bootstrap/realm');
    const {
      validateObject,
      validateString,
      kValidateObjectAllowArray,
    } = require('internal/validators');

    let hexSlice;
    let internalUrl;

    function pathToFileUrlHref(filepath) {
      internalUrl ??= require('internal/url');
      return internalUrl.pathToFileURL(filepath).href;
    }

    function isURL(value) {
      internalUrl ??= require('internal/url');
      return typeof value.href === 'string' && value instanceof internalUrl.URL;
    }

    const builtInObjects = new SafeSet(
      Object.getOwnPropertyNames(globalThis).filter((e) => (/^[A-Z][a-zA-Z0-9]+$/).exec(e) !== null),
    );

    const isUndetectableObject = (v) => typeof v === 'undefined' && v !== undefined;

    const inspectDefaultOptions = ObjectSeal({
      showHidden: false,
      depth: 2,
      colors: false,
      customInspect: true,
      showProxy: false,
      maxArrayLength: 100,
      maxStringLength: 10000,
      breakLength: 80,
      compact: 3,
      sorted: false,
      getters: false,
      numericSeparator: false,
    });

    const kObjectType = 0;
    const kArrayType = 1;
    const kArrayExtrasType = 2;

    /* eslint-disable no-control-regex */
    const strEscapeSequencesRegExp = /[\x00-\x1f\x27\x5c\x7f-\x9f]|[\ud800-\udbff](?![\udc00-\udfff])|(?<![\ud800-\udbff])[\udc00-\udfff]/;
    const strEscapeSequencesReplacer = /[\x00-\x1f\x27\x5c\x7f-\x9f]|[\ud800-\udbff](?![\udc00-\udfff])|(?<![\ud800-\udbff])[\udc00-\udfff]/g;
    const strEscapeSequencesRegExpSingle = /[\x00-\x1f\x5c\x7f-\x9f]|[\ud800-\udbff](?![\udc00-\udfff])|(?<![\ud800-\udbff])[\udc00-\udfff]/;
    const strEscapeSequencesReplacerSingle = /[\x00-\x1f\x5c\x7f-\x9f]|[\ud800-\udbff](?![\udc00-\udfff])|(?<![\ud800-\udbff])[\udc00-\udfff]/g;
    /* eslint-enable no-control-regex */

    const keyStrRegExp = /^[a-zA-Z_][a-zA-Z_0-9]*$/;
    const numberRegExp = /^(0|[1-9][0-9]*)$/;

    const coreModuleRegExp = /^ {4}at (?:[^/\\(]+ \(|)node:(.+):\d+:\d+\)?$/;

    const classRegExp = /^(\s+[^(]*?)\s*{/;
    const stripCommentsRegExp = /(\/\/.*?\n)|(\/\*(.|\n)*?\*\/)/g;

    const kMinLineLength = 16;

    const kWeak = 0;
    const kIterator = 1;
    const kMapEntries = 2;

    const meta = [
      '\\x00', '\\x01', '\\x02', '\\x03', '\\x04', '\\x05', '\\x06', '\\x07', // x07
      '\\b', '\\t', '\\n', '\\x0B', '\\f', '\\r', '\\x0E', '\\x0F',           // x0F
      '\\x10', '\\x11', '\\x12', '\\x13', '\\x14', '\\x15', '\\x16', '\\x17', // x17
      '\\x18', '\\x19', '\\x1A', '\\x1B', '\\x1C', '\\x1D', '\\x1E', '\\x1F', // x1F
      '', '', '', '', '', '', '', "\\'", '', '', '', '', '', '', '', '',      // x2F
      '', '', '', '', '', '', '', '', '', '', '', '', '', '', '', '',         // x3F
      '', '', '', '', '', '', '', '', '', '', '', '', '', '', '', '',         // x4F
      '', '', '', '', '', '', '', '', '', '', '', '', '\\\\', '', '', '',     // x5F
      '', '', '', '', '', '', '', '', '', '', '', '', '', '', '', '',         // x6F
      '', '', '', '', '', '', '', '', '', '', '', '', '', '', '', '\\x7F',    // x7F
      '\\x80', '\\x81', '\\x82', '\\x83', '\\x84', '\\x85', '\\x86', '\\x87', // x87
      '\\x88', '\\x89', '\\x8A', '\\x8B', '\\x8C', '\\x8D', '\\x8E', '\\x8F', // x8F
      '\\x90', '\\x91', '\\x92', '\\x93', '\\x94', '\\x95', '\\x96', '\\x97', // x97
      '\\x98', '\\x99', '\\x9A', '\\x9B', '\\x9C', '\\x9D', '\\x9E', '\\x9F', // x9F
    ];

    const ansi = new RegExp(
      '(?:\\u001B\\][\\s\\S]*?(?:\\u0007|\\u001B\\u005C|\\u009C))' +
      '|[\\u001B\\u009B][[\\]()#;?]*' +
      '(?:\\d{1,4}(?:[;:]\\d{0,4})*)?' +
      '[\\dA-PR-TZcf-nq-uy=><~]', 'g',
    );

    let getStringWidth;

    function getUserOptions(ctx, isCrossContext) {
      const ret = {
        stylize: ctx.stylize,
        showHidden: ctx.showHidden,
        depth: ctx.depth,
        colors: ctx.colors,
        customInspect: ctx.customInspect,
        showProxy: ctx.showProxy,
        maxArrayLength: ctx.maxArrayLength,
        maxStringLength: ctx.maxStringLength,
        breakLength: ctx.breakLength,
        compact: ctx.compact,
        sorted: ctx.sorted,
        getters: ctx.getters,
        numericSeparator: ctx.numericSeparator,
        ...ctx.userOptions,
      };

      if (isCrossContext) {
        Object.setPrototypeOf(ret, null);
        for (const key of Object.keys(ret)) {
          if ((typeof ret[key] === 'object' || typeof ret[key] === 'function') &&
              ret[key] !== null) {
            delete ret[key];
          }
        }
        ret.stylize = Object.setPrototypeOf((value, flavour) => {
          let stylized;
          try {
            stylized = `${ctx.stylize(value, flavour)}`;
          } catch {
          }

          if (typeof stylized !== 'string') return value;
          return stylized;
        }, null);
      }

      return ret;
    }

    /* Legacy: value, showHidden, depth, colors */
    function inspect(value, opts) {
      const ctx = {
        budget: {},
        indentationLvl: 0,
        seen: [],
        currentDepth: 0,
        stylize: stylizeNoColor,
        showHidden: inspectDefaultOptions.showHidden,
        depth: inspectDefaultOptions.depth,
        colors: inspectDefaultOptions.colors,
        customInspect: inspectDefaultOptions.customInspect,
        showProxy: inspectDefaultOptions.showProxy,
        maxArrayLength: inspectDefaultOptions.maxArrayLength,
        maxStringLength: inspectDefaultOptions.maxStringLength,
        breakLength: inspectDefaultOptions.breakLength,
        compact: inspectDefaultOptions.compact,
        sorted: inspectDefaultOptions.sorted,
        getters: inspectDefaultOptions.getters,
        numericSeparator: inspectDefaultOptions.numericSeparator,
      };
      if (arguments.length > 1) {
        if (arguments.length > 2) {
          if (arguments[2] !== undefined) {
            ctx.depth = arguments[2];
          }
          if (arguments.length > 3 && arguments[3] !== undefined) {
            ctx.colors = arguments[3];
          }
        }
        if (typeof opts === 'boolean') {
          ctx.showHidden = opts;
        } else if (opts) {
          const optKeys = Object.keys(opts);
          for (let i = 0; i < optKeys.length; ++i) {
            const key = optKeys[i];
            if (
              ObjectPrototypeHasOwnProperty(inspectDefaultOptions, key) ||
              key === 'stylize') {
              ctx[key] = opts[key];
            } else if (ctx.userOptions === undefined) {
              ctx.userOptions = opts;
            }
          }
        }
      }
      if (ctx.colors) ctx.stylize = stylizeWithColor;
      if (ctx.maxArrayLength === null) ctx.maxArrayLength = Infinity;
      if (ctx.maxStringLength === null) ctx.maxStringLength = Infinity;
      return formatValue(ctx, value, 0);
    }
    inspect.custom = customInspectSymbol;

    Object.defineProperty(inspect, 'defaultOptions', {
      __proto__: null,
      get() {
        return inspectDefaultOptions;
      },
      set(options) {
        validateObject(options, 'options');
        return Object.assign(inspectDefaultOptions, options);
      },
    });

    const defaultFG = 39;
    const defaultBG = 49;
    inspect.colors = {
      __proto__: null,
      reset: [0, 0],
      bold: [1, 22],
      dim: [2, 22], // Alias: faint
      italic: [3, 23],
      underline: [4, 24],
      blink: [5, 25],
      inverse: [7, 27], // Alias: swapcolors, swapColors
      hidden: [8, 28], // Alias: conceal
      strikethrough: [9, 29], // Alias: strikeThrough, crossedout, crossedOut
      doubleunderline: [21, 24], // Alias: doubleUnderline
      black: [30, defaultFG],
      red: [31, defaultFG],
      green: [32, defaultFG],
      yellow: [33, defaultFG],
      blue: [34, defaultFG],
      magenta: [35, defaultFG],
      cyan: [36, defaultFG],
      white: [37, defaultFG],
      bgBlack: [40, defaultBG],
      bgRed: [41, defaultBG],
      bgGreen: [42, defaultBG],
      bgYellow: [43, defaultBG],
      bgBlue: [44, defaultBG],
      bgMagenta: [45, defaultBG],
      bgCyan: [46, defaultBG],
      bgWhite: [47, defaultBG],
      framed: [51, 54],
      overlined: [53, 55],
      gray: [90, defaultFG], // Alias: grey, blackBright
      redBright: [91, defaultFG],
      greenBright: [92, defaultFG],
      yellowBright: [93, defaultFG],
      blueBright: [94, defaultFG],
      magentaBright: [95, defaultFG],
      cyanBright: [96, defaultFG],
      whiteBright: [97, defaultFG],
      bgGray: [100, defaultBG], // Alias: bgGrey, bgBlackBright
      bgRedBright: [101, defaultBG],
      bgGreenBright: [102, defaultBG],
      bgYellowBright: [103, defaultBG],
      bgBlueBright: [104, defaultBG],
      bgMagentaBright: [105, defaultBG],
      bgCyanBright: [106, defaultBG],
      bgWhiteBright: [107, defaultBG],
    };

    function defineColorAlias(target, alias) {
      Object.defineProperty(inspect.colors, alias, {
        __proto__: null,
        get() {
          return this[target];
        },
        set(value) {
          this[target] = value;
        },
        configurable: true,
        enumerable: false,
      });
    }

    defineColorAlias('gray', 'grey');
    defineColorAlias('gray', 'blackBright');
    defineColorAlias('bgGray', 'bgGrey');
    defineColorAlias('bgGray', 'bgBlackBright');
    defineColorAlias('dim', 'faint');
    defineColorAlias('strikethrough', 'crossedout');
    defineColorAlias('strikethrough', 'strikeThrough');
    defineColorAlias('strikethrough', 'crossedOut');
    defineColorAlias('hidden', 'conceal');
    defineColorAlias('inverse', 'swapColors');
    defineColorAlias('inverse', 'swapcolors');
    defineColorAlias('doubleunderline', 'doubleUnderline');

    inspect.styles = Object.assign({ __proto__: null }, {
      special: 'cyan',
      number: 'yellow',
      bigint: 'yellow',
      boolean: 'yellow',
      undefined: 'grey',
      null: 'bold',
      string: 'green',
      symbol: 'green',
      date: 'magenta',
      regexp: highlightRegExp,
      module: 'underline',
    });

    inspect.styles.regexp.colors = ['green', 'red', 'yellow', 'cyan', 'magenta'];

    const highlightRegExpColors = inspect.styles.regexp.colors.slice();

    function highlightRegExp(regexpString) {
      let out = '';
      let i = 0;
      let depth = 0;
      let inClass = false;

      const paletteNames = highlightRegExp.colors?.length > 0 ?
        highlightRegExp.colors :
        highlightRegExpColors;

      const palette = paletteNames.reduce((acc, name) => {
        const color = inspect.colors[name];
        if (color) acc.push([`\u001b[${color[0]}m`, `\u001b[${color[1]}m`]);
        return acc;
      }, []);

      function writeGroup(start, end, decreaseDepth = 1) {
        let seq = '';
        i++;
        while (i < regexpString.length && regexpString[i] !== end) {
          seq += regexpString[i++];
        }
        if (i < regexpString.length) {
          depth -= decreaseDepth;
          write(start);
          writeDepth(seq, 1, 1);
          write(end);
          depth += decreaseDepth;
        } else {
          writeDepth(start, 1, -seq.length);
        }
      }

      const write = (str) => {
        const idx = depth % palette.length;
        const color = palette[idx] ?? palette[0];
        out += color[0] + str + color[1];
        return idx;
      };

      function writeDepth(str, incDepth, incI) {
        depth += incDepth;
        write(str);
        depth -= incDepth;
        i += incI;
      }

      write('/');
      depth++;
      i = 1;

      while (i < regexpString.length) {
        const ch = regexpString[i];

        if (inClass) {
          if (ch === '\\') {
            let seq = '\\';
            i++;
            if (i < regexpString.length) {
              seq += regexpString[i++];
              const next = seq[1];
              if (next === 'u' && regexpString[i] === '{') {
                writeGroup(`${seq}{`, '}', 0);
                continue;
              } else if ((next === 'p' || next === 'P') && regexpString[i] === '{') {
                writeGroup(`${seq}{`, '}', 0);
                continue;
              } else if (seq[1] === 'x') {
                seq += regexpString.slice(i, i + 2);
                i += 2;
              }
            }
            write(seq);
          } else if (ch === ']') {
            depth--;
            write(']');
            i++;
            inClass = false;
          } else if (ch === '-' && regexpString[i - 1] !== '[' &&
                     i + 1 < regexpString.length && regexpString[i + 1] !== ']') {
            writeDepth('-', 1, 1);
          } else {
            write(ch);
            i++;
          }
        } else if (ch === '[') {
          write('[');
          depth++;
          i++;
          inClass = true;
        } else if (ch === '(') {
          write('(');
          depth++;
          i++;
          if (i < regexpString.length && regexpString[i] === '?') {
            i++;
            const a = i < regexpString.length ? regexpString[i] : '';
            if (a === ':' || a === '=' || a === '!') {
              writeDepth(`?${a}`, -1, 1);
            } else {
              const b = i + 1 < regexpString.length ? regexpString[i + 1] : '';
              if (a === '<' && (b === '=' || b === '!')) {
                writeDepth(`?<${b}`, -1, 2);
              } else if (a === '<') {
                i++; // consume '<'
                const start = i;
                while (i < regexpString.length && regexpString[i] !== '>') {
                  i++;
                }
                const name = regexpString.slice(start, i);
                if (i < regexpString.length && regexpString[i] === '>') {
                  depth--;
                  write('?<');
                  writeDepth(name, 1, 0);
                  write('>');
                  depth++;
                  i++;
                } else {
                  writeDepth('?<', -1, 0);
                  write(name);
                }
              } else {
                write('?');
              }
            }
          }
        } else if (ch === ')') {
          depth--;
          write(')');
          i++;
        } else if (ch === '\\') {
          let seq = '\\';
          i++;
          if (i < regexpString.length) {
            seq += regexpString[i++];
            const next = seq[1];
            if (i < regexpString.length) {
              if (next === 'u' && regexpString[i] === '{') {
                writeGroup(`${seq}{`, '}', 0);
                continue;
              } else if (next === 'x') {
                seq += regexpString.slice(i, i + 2);
                i += 2;
              } else if (next >= '0' && next <= '9') {
                while (i < regexpString.length && regexpString[i] >= '0' && regexpString[i] <= '9') {
                  seq += regexpString[i++];
                }
              } else if (next === 'k' && regexpString[i] === '<') {
                writeGroup(`${seq}<`, '>');
                continue;
              } else if ((next === 'p' || next === 'P') && regexpString[i] === '{') {
                writeGroup(`${seq}{`, '}', 0);
                continue;
              }
            }
          }
          writeDepth(seq, 1, 0);
        } else if (ch === '|' || ch === '+' || ch === '*' || ch === '?' || ch === ',' || ch === '^' || ch === '$') {
          writeDepth(ch, 3, 1);
        } else if (ch === '{') {
          i++;
          let digits = '';
          while (i < regexpString.length && regexpString[i] >= '0' && regexpString[i] <= '9') {
            digits += regexpString[i++];
          }
          if (digits) {
            write('{');
            depth++;
            writeDepth(digits, 1, 0);
          }
          if (i < regexpString.length) {
            if (regexpString[i] === ',') {
              if (!digits) {
                write('{');
                depth++;
              }
              write(',');
              i++;
            } else if (!digits) {
              depth += 1;
              write('{');
              depth -= 1;
              continue;
            }
          }
          let digits2 = '';
          while (i < regexpString.length && regexpString[i] >= '0' && regexpString[i] <= '9') {
            digits2 += regexpString[i++];
          }
          if (digits2) {
            writeDepth(digits2, 1, 0);
          }
          if (i < regexpString.length && regexpString[i] === '}') {
            depth--;
            write('}');
            i++;
          }
          if (i < regexpString.length && regexpString[i] === '?') {
            writeDepth('?', 3, 1);
          }
        } else if (ch === '.') {
          writeDepth(ch, 2, 1);
        } else if (ch === '/') {
          break;
        } else {
          writeDepth(ch, 1, 1);
        }
      }

      writeDepth('/', -1, 1);
      if (i < regexpString.length) {
        write(regexpString.slice(i));
      }
      return out;
    }

    function addQuotes(str, quotes) {
      if (quotes === -1) {
        return `"${str}"`;
      }
      if (quotes === -2) {
        return `\`${str}\``;
      }
      return `'${str}'`;
    }

    function escapeFn(str) {
      const charCode = str.charCodeAt();
      return meta.length > charCode ? meta[charCode] : `\\u${charCode.toString(16)}`;
    }

    function strEscape(str) {
      let escapeTest = strEscapeSequencesRegExp;
      let escapeReplace = strEscapeSequencesReplacer;
      let singleQuote = 39;

      if (str.includes("'")) {
        if (!str.includes('"')) {
          singleQuote = -1;
        } else if (!str.includes('`') &&
                   !str.includes('${')) {
          singleQuote = -2;
        }
        if (singleQuote !== 39) {
          escapeTest = strEscapeSequencesRegExpSingle;
          escapeReplace = strEscapeSequencesReplacerSingle;
        }
      }

      if (str.length < 5000 && escapeTest.exec(str) === null)
        return addQuotes(str, singleQuote);
      if (str.length > 100) {
        str = RegExpPrototypeSymbolReplace(escapeReplace, str, escapeFn);
        return addQuotes(str, singleQuote);
      }

      let result = '';
      let last = 0;
      for (let i = 0; i < str.length; i++) {
        const point = str.charCodeAt(i);
        if (point === singleQuote ||
            point === 92 ||
            point < 32 ||
            (point > 126 && point < 160)) {
          if (last === i) {
            result += meta[point];
          } else {
            result += `${str.slice(last, i)}${meta[point]}`;
          }
          last = i + 1;
        } else if (point >= 0xd800 && point <= 0xdfff) {
          if (point <= 0xdbff && i + 1 < str.length) {
            const point = str.charCodeAt(i + 1);
            if (point >= 0xdc00 && point <= 0xdfff) {
              i++;
              continue;
            }
          }
          result += `${str.slice(last, i)}\\u${point.toString(16)}`;
          last = i + 1;
        }
      }

      if (last !== str.length) {
        result += str.slice(last);
      }
      return addQuotes(result, singleQuote);
    }

    function stylizeWithColor(str, styleType) {
      const style = inspect.styles[styleType];
      if (style !== undefined) {
        const color = inspect.colors[style];
        if (color !== undefined) {
          return `\u001b[${color[0]}m${str}\u001b[${color[1]}m`;
        }
        if (typeof style === 'function') {
          return style(str);
        }
      }
      return str;
    }

    function stylizeNoColor(str) {
      return str;
    }

    function getEmptyFormatArray() {
      return [];
    }

    function isInstanceof(object, proto) {
      try {
        return object instanceof proto;
      } catch {
        return false;
      }
    }

    const wellKnownPrototypes = new SafeMap()
      .set(ArrayPrototype, { name: 'Array', constructor: Array })
      .set(ArrayBufferPrototype, { name: 'ArrayBuffer', constructor: ArrayBuffer })
      .set(FunctionPrototype, { name: 'Function', constructor: Function })
      .set(MapPrototype, { name: 'Map', constructor: Map })
      .set(SetPrototype, { name: 'Set', constructor: Set })
      .set(ObjectPrototype, { name: 'Object', constructor: Object })
      .set(TypedArrayPrototype, { name: 'TypedArray', constructor: TypedArray })
      .set(RegExpPrototype, { name: 'RegExp', constructor: RegExp })
      .set(DatePrototype, { name: 'Date', constructor: Date })
      .set(DataViewPrototype, { name: 'DataView', constructor: DataView })

      .set(ErrorPrototype, { name: 'Error', constructor: Error })
      .set(AggregateErrorPrototype, { name: 'AggregateError', constructor: AggregateError })
      .set(RangeErrorPrototype, { name: 'RangeError', constructor: RangeError })
      .set(TypeErrorPrototype, { name: 'TypeError', constructor: TypeError })

      .set(BooleanPrototype, { name: 'Boolean', constructor: Boolean })
      .set(NumberPrototype, { name: 'Number', constructor: Number })
      .set(StringPrototype, { name: 'String', constructor: String })
      .set(PromisePrototype, { name: 'Promise', constructor: Promise })
      .set(WeakMapPrototype, { name: 'WeakMap', constructor: WeakMap })
      .set(WeakSetPrototype, { name: 'WeakSet', constructor: WeakSet });

    function getConstructorName(obj, ctx, recurseTimes, protoProps) {
      let firstProto;
      const tmp = obj;
      while (obj || isUndetectableObject(obj)) {
        const wellKnownPrototypeNameAndConstructor = wellKnownPrototypes.get(obj);
        if (wellKnownPrototypeNameAndConstructor !== undefined) {
          const { name, constructor } = wellKnownPrototypeNameAndConstructor;
          if (FunctionPrototypeSymbolHasInstance(constructor, tmp)) {
            if (protoProps !== undefined && firstProto !== obj) {
              addPrototypeProperties(
                ctx, tmp, firstProto || tmp, recurseTimes, protoProps);
            }
            return name;
          }
        }
        const descriptor = Object.getOwnPropertyDescriptor(obj, 'constructor');
        if (descriptor !== undefined &&
            typeof descriptor.value === 'function' &&
            descriptor.value.name !== '' &&
            isInstanceof(tmp, descriptor.value)) {
          if (protoProps !== undefined &&
             (firstProto !== obj ||
             !builtInObjects.has(descriptor.value.name))) {
            addPrototypeProperties(
              ctx, tmp, firstProto || tmp, recurseTimes, protoProps);
          }
          return String(descriptor.value.name);
        }

        obj = Object.getPrototypeOf(obj);
        if (firstProto === undefined) {
          firstProto = obj;
        }
      }

      if (firstProto === null) {
        return null;
      }

      const res = internalGetConstructorName(tmp);

      if (recurseTimes > ctx.depth && ctx.depth !== null) {
        return `${res} <Complex prototype>`;
      }

      const protoConstr = getConstructorName(
        firstProto, ctx, recurseTimes + 1, protoProps);

      if (protoConstr === null) {
        return `${res} <${inspect(firstProto, {
          ...ctx,
          customInspect: false,
          depth: -1,
        })}>`;
      }

      return `${res} <${protoConstr}>`;
    }

    function addPrototypeProperties(ctx, main, obj, recurseTimes, output) {
      let depth = 0;
      let keys;
      let keySet;
      do {
        if (depth !== 0 || main === obj) {
          obj = Object.getPrototypeOf(obj);
          if (obj === null) {
            return;
          }
          const descriptor = Object.getOwnPropertyDescriptor(obj, 'constructor');
          if (descriptor !== undefined &&
              typeof descriptor.value === 'function' &&
              builtInObjects.has(descriptor.value.name)) {
            return;
          }
        }

        if (depth === 0) {
          keySet = new SafeSet();
        } else {
          keys.forEach((key) => keySet.add(key));
        }
        keys = Reflect.ownKeys(obj);
        ctx.seen.push(main);
        for (const key of keys) {
          if (key === 'constructor' ||
              ObjectPrototypeHasOwnProperty(main, key) ||
              (depth !== 0 && keySet.has(key))) {
            continue;
          }
          const desc = Object.getOwnPropertyDescriptor(obj, key);
          if (typeof desc.value === 'function') {
            continue;
          }
          const value = formatProperty(
            ctx, obj, recurseTimes, key, kObjectType, desc, main);
          if (ctx.colors) {
            output.push(`\u001b[2m${value}\u001b[22m`);
          } else {
            output.push(value);
          }
        }
        ctx.seen.pop();
      } while (++depth !== 3);
    }

    function getPrefix(constructor, tag, fallback, size = '') {
      if (constructor === null) {
        if (tag !== '' && fallback !== tag) {
          return `[${fallback}${size}: null prototype] [${tag}] `;
        }
        return `[${fallback}${size}: null prototype] `;
      }

      if (tag !== '') {
        const dot = tag.lastIndexOf('.');
        if (constructor === (dot >= 1 ? tag.slice(dot + 1) : tag)) {
          return `${tag}${size} `;
        }
        return `${constructor}${size} [${tag}] `;
      }

      return `${constructor}${size} `;
    }

    function getKeys(value, showHidden) {
      let keys;
      const symbols = ObjectGetOwnPropertySymbols(value);
      if (showHidden) {
        keys = Object.getOwnPropertyNames(value);
        if (symbols.length !== 0)
          ArrayPrototypePushApply(keys, symbols);
      } else {
        try {
          keys = Object.keys(value);
        } catch (err) {
          assert(isNativeError(err) && err.name === 'ReferenceError' &&
                 isModuleNamespaceObject(value));
          keys = Object.getOwnPropertyNames(value);
        }
        if (symbols.length !== 0) {
          const filter = (key) => ObjectPrototypePropertyIsEnumerable(value, key);
          ArrayPrototypePushApply(keys, symbols.filter(filter));
        }
      }
      return keys;
    }

    function getCtxStyle(value, constructor, tag) {
      let fallback = '';
      if (constructor === null) {
        fallback = internalGetConstructorName(value);
        if (fallback === tag) {
          fallback = 'Object';
        }
      }
      return getPrefix(constructor, tag, fallback);
    }

    function formatProxy(ctx, proxy, recurseTimes) {
      if (recurseTimes > ctx.depth && ctx.depth !== null) {
        return ctx.stylize('Proxy [Array]', 'special');
      }
      recurseTimes += 1;
      ctx.indentationLvl += 2;
      const res = [
        formatValue(ctx, proxy[0], recurseTimes),
        formatValue(ctx, proxy[1], recurseTimes),
      ];
      ctx.indentationLvl -= 2;
      return reduceToSingleString(
        ctx, res, '', ['Proxy [', ']'], kArrayExtrasType, recurseTimes);
    }

    function formatValue(ctx, value, recurseTimes, typedArray) {
      if (typeof value !== 'object' &&
          typeof value !== 'function' &&
          !isUndetectableObject(value)) {
        return formatPrimitive(ctx.stylize, value, ctx);
      }
      if (value === null) {
        return ctx.stylize('null', 'null');
      }

      const context = value;
      let proxies = 0;
      let proxy = getProxyDetails(value, !!ctx.showProxy);
      if (proxy !== undefined) {
        if (ctx.showProxy) {
          if (proxy[0] === null) {
            return ctx.stylize('<Revoked Proxy>', 'special');
          }
          return formatProxy(ctx, proxy, recurseTimes);
        }
        do {
          if (proxy === null) {
            let formatted = ctx.stylize('<Revoked Proxy>', 'special');
            for (let i = 0; i < proxies; i++) {
              formatted = `${ctx.stylize('Proxy(', 'special')}${formatted}${ctx.stylize(')', 'special')}`;
            }
            return formatted;
          }
          value = proxy;
          proxy = getProxyDetails(value, false);
          proxies += 1;
        } while (proxy !== undefined);
      }

      if (ctx.customInspect) {
        const maybeCustom = value[customInspectSymbol];
        if (typeof maybeCustom === 'function' &&
            maybeCustom !== inspect &&
            Object.getOwnPropertyDescriptor(value, 'constructor')?.value?.prototype !== value) {
          const depth = ctx.depth === null ? null : ctx.depth - recurseTimes;
          const isCrossContext =
            proxies !== 0 || !FunctionPrototypeSymbolHasInstance(Object, context);
          const ret = FunctionPrototypeCall(
            maybeCustom,
            context,
            depth,
            getUserOptions(ctx, isCrossContext),
            inspect,
          );
          if (ret !== context) {
            if (typeof ret !== 'string') {
              return formatValue(ctx, ret, recurseTimes);
            }
            return ret.replaceAll('\n', `\n${' '.repeat(ctx.indentationLvl)}`);
          }
        }
      }

      if (ctx.seen.includes(value)) {
        let index = 1;
        if (ctx.circular === undefined) {
          ctx.circular = new SafeMap();
          ctx.circular.set(value, index);
        } else {
          index = ctx.circular.get(value);
          if (index === undefined) {
            index = ctx.circular.size + 1;
            ctx.circular.set(value, index);
          }
        }
        return ctx.stylize(`[Circular *${index}]`, 'special');
      }

      let formatted = formatRaw(ctx, value, recurseTimes, typedArray);

      if (proxies !== 0) {
        for (let i = 0; i < proxies; i++) {
          formatted = `${ctx.stylize('Proxy(', 'special')}${formatted}${ctx.stylize(')', 'special')}`;
        }
      }

      return formatted;
    }

    function formatRaw(ctx, value, recurseTimes, typedArray) {
      let keys;
      let protoProps;
      if (ctx.showHidden && (recurseTimes <= ctx.depth || ctx.depth === null)) {
        protoProps = [];
      }

      const constructor = getConstructorName(value, ctx, recurseTimes, protoProps);
      if (protoProps !== undefined && protoProps.length === 0) {
        protoProps = undefined;
      }

      let tag = '';

      try {
        tag = value[SymbolToStringTag];
      } catch {
      }

      if (typeof tag !== 'string' ||
          (tag !== '' &&
          (ctx.showHidden ?
            ObjectPrototypeHasOwnProperty :
            ObjectPrototypePropertyIsEnumerable)(
            value, SymbolToStringTag,
          ))) {
        tag = '';
      }
      let base = '';
      let formatter = getEmptyFormatArray;
      let braces;
      let noIterator = true;
      let i = 0;
      const filter = ctx.showHidden ? ALL_PROPERTIES : ONLY_ENUMERABLE;

      let extrasType = kObjectType;
      let extraKeys;

      if (SymbolIterator in value || constructor === null) {
        noIterator = false;
        if (Array.isArray(value)) {
          const prefix = (constructor !== 'Array' || tag !== '') ?
            getPrefix(constructor, tag, 'Array', `(${value.length})`) :
            '';
          keys = getOwnNonIndexProperties(value, filter);
          braces = [`${prefix}[`, ']'];
          if (value.length === 0 && keys.length === 0 && protoProps === undefined)
            return `${braces[0]}]`;
          extrasType = kArrayExtrasType;
          formatter = formatArray;
        } else if (isSet(value)) {
          const size = SetPrototypeGetSize(value);
          const prefix = getPrefix(constructor, tag, 'Set', `(${size})`);
          keys = getKeys(value, ctx.showHidden);
          formatter = constructor !== null ?
            FunctionPrototypeBind(formatSet, null, value) :
            FunctionPrototypeBind(formatSet, null, SetPrototypeValues(value));
          if (size === 0 && keys.length === 0 && protoProps === undefined)
            return `${prefix}{}`;
          braces = [`${prefix}{`, '}'];
        } else if (isMap(value)) {
          const size = MapPrototypeGetSize(value);
          const prefix = getPrefix(constructor, tag, 'Map', `(${size})`);
          keys = getKeys(value, ctx.showHidden);
          formatter = constructor !== null ?
            FunctionPrototypeBind(formatMap, null, value) :
            FunctionPrototypeBind(formatMap, null, MapPrototypeEntries(value));
          if (size === 0 && keys.length === 0 && protoProps === undefined)
            return `${prefix}{}`;
          braces = [`${prefix}{`, '}'];
        } else if (isTypedArray(value)) {
          keys = getOwnNonIndexProperties(value, filter);
          let bound = value;
          let fallback = '';
          if (constructor === null) {
            fallback = TypedArrayPrototypeGetSymbolToStringTag(value);
            bound = new primordials[fallback](value);
          }
          const size = value.length;
          const prefix = getPrefix(constructor, tag, fallback, `(${size})`);
          braces = [`${prefix}[`, ']'];
          if (value.length === 0 && keys.length === 0 && !ctx.showHidden)
            return `${braces[0]}]`;
          formatter = FunctionPrototypeBind(formatTypedArray, null, bound, size);
          extrasType = kArrayExtrasType;

          if (ctx.showHidden) {
            extraKeys = ['BYTES_PER_ELEMENT', 'length', 'byteLength', 'byteOffset', 'buffer'];
            typedArray = true;
          }
        } else if (isMapIterator(value)) {
          keys = getKeys(value, ctx.showHidden);
          braces = getIteratorBraces('Map', tag);
          formatter = FunctionPrototypeBind(formatIterator, null, braces);
        } else if (isSetIterator(value)) {
          keys = getKeys(value, ctx.showHidden);
          braces = getIteratorBraces('Set', tag);
          formatter = FunctionPrototypeBind(formatIterator, null, braces);
        } else {
          noIterator = true;
        }
      }
      if (noIterator) {
        keys = getKeys(value, ctx.showHidden);
        braces = ['{', '}'];
        if (typeof value === 'function') {
          base = getFunctionBase(ctx, value, constructor, tag);
          if (keys.length === 0 && protoProps === undefined)
            return ctx.stylize(base, 'special');
        } else if (constructor === 'Object') {
          if (isArgumentsObject(value)) {
            braces[0] = '[Arguments] {';
          } else if (tag !== '') {
            braces[0] = `${getPrefix(constructor, tag, 'Object')}{`;
          }
          if (keys.length === 0 && protoProps === undefined) {
            return `${braces[0]}}`;
          }
        } else if (isRegExp(value)) {
          base = (constructor !== null ? value : new RegExp(value)).toString();
          const prefix = getPrefix(constructor, tag, 'RegExp');
          if (prefix !== 'RegExp ')
            base = `${prefix}${base}`;
          base = ctx.stylize(base, 'regexp');
          if ((keys.length === 0 && protoProps === undefined) ||
              (recurseTimes > ctx.depth && ctx.depth !== null)) {
            return base;
          }
        } else if (isDate(value)) {
          base = Number.isNaN(DatePrototypeGetTime(value)) ?
            DatePrototypeToString(value) :
            DatePrototypeToISOString(value);
          const prefix = getPrefix(constructor, tag, 'Date');
          if (prefix !== 'Date ')
            base = `${prefix}${base}`;
          if (keys.length === 0 && protoProps === undefined) {
            return ctx.stylize(base, 'date');
          }
        } else if (isError(value)) {
          base = formatError(value, constructor, tag, ctx, keys);
          if (keys.length === 0 && protoProps === undefined)
            return base;
        } else if (isAnyArrayBuffer(value)) {
          const arrayType = isArrayBuffer(value) ? 'ArrayBuffer' :
            'SharedArrayBuffer';
          const prefix = getPrefix(constructor, tag, arrayType);
          if (typedArray === undefined) {
            formatter = formatArrayBuffer;
          } else if (keys.length === 0 && protoProps === undefined) {
            return prefix +
                  `{ [byteLength]: ${formatNumber(ctx.stylize, value.byteLength, false)} }`;
          }
          braces[0] = `${prefix}{`;
          extraKeys = ['byteLength'];
        } else if (isDataView(value)) {
          braces[0] = `${getPrefix(constructor, tag, 'DataView')}{`;
          extraKeys = ['byteLength', 'byteOffset', 'buffer'];
        } else if (isPromise(value)) {
          braces[0] = `${getPrefix(constructor, tag, 'Promise')}{`;
          formatter = formatPromise;
        } else if (isWeakSet(value)) {
          braces[0] = `${getPrefix(constructor, tag, 'WeakSet')}{`;
          formatter = ctx.showHidden ? formatWeakSet : formatWeakCollection;
        } else if (isWeakMap(value)) {
          braces[0] = `${getPrefix(constructor, tag, 'WeakMap')}{`;
          formatter = ctx.showHidden ? formatWeakMap : formatWeakCollection;
        } else if (isModuleNamespaceObject(value)) {
          braces[0] = `${getPrefix(constructor, tag, 'Module')}{`;
          formatter = formatNamespaceObject.bind(null, keys);
        } else if (isBoxedPrimitive(value)) {
          base = getBoxedBase(value, ctx, keys, constructor, tag);
          if (keys.length === 0 && protoProps === undefined) {
            return base;
          }
        } else if (isURL(value) && !(recurseTimes > ctx.depth && ctx.depth !== null)) {
          base = value.href;
          if (keys.length === 0 && protoProps === undefined) {
            return base;
          }
        } else {
          if (keys.length === 0 && protoProps === undefined) {
            if (isExternal(value)) {
              const address = getExternalValue(value).toString(16);
              return ctx.stylize(`[External: ${address}]`, 'special');
            }
            return `${getCtxStyle(value, constructor, tag)}{}`;
          }
          braces[0] = `${getCtxStyle(value, constructor, tag)}{`;
        }
      }

      if (recurseTimes > ctx.depth && ctx.depth !== null) {
        let constructorName = getCtxStyle(value, constructor, tag).slice(0, -1);
        if (constructor !== null)
          constructorName = `[${constructorName}]`;
        return ctx.stylize(constructorName, 'special');
      }
      recurseTimes += 1;

      ctx.seen.push(value);
      ctx.currentDepth = recurseTimes;
      let output;
      const indentationLvl = ctx.indentationLvl;
      try {
        output = formatter(ctx, value, recurseTimes);
        if (extraKeys !== undefined) {
          for (i = 0; i < extraKeys.length; i++) {
            let formatted;
            try {
              formatted = formatExtraProperties(ctx, value, recurseTimes, extraKeys[i], typedArray);
            } catch {
              const tempValue = { [extraKeys[i]]: value.buffer[extraKeys[i]] };
              formatted = formatExtraProperties(ctx, tempValue, recurseTimes, extraKeys[i], typedArray);
            }
            output.push(formatted);
          }
        }
        for (i = 0; i < keys.length; i++) {
          output.push(formatProperty(ctx, value, recurseTimes, keys[i], extrasType));
        }
        if (protoProps !== undefined) {
          ArrayPrototypePushApply(output, protoProps);
        }
      } catch (err) {
        if (!isStackOverflowError(err)) throw err;
        const constructorName = getCtxStyle(value, constructor, tag).slice(0, -1);
        return handleMaxCallStackSize(ctx, err, constructorName, indentationLvl);
      }
      if (ctx.circular !== undefined) {
        const index = ctx.circular.get(value);
        if (index !== undefined) {
          const reference = ctx.stylize(`<ref *${index}>`, 'special');
          if (ctx.compact !== true) {
            base = base === '' ? reference : `${reference} ${base}`;
          } else {
            braces[0] = `${reference} ${braces[0]}`;
          }
        }
      }
      ctx.seen.pop();

      if (ctx.sorted) {
        const comparator = ctx.sorted === true ? undefined : ctx.sorted;
        if (extrasType === kObjectType) {
          output.sort(comparator);
        } else if (keys.length > 1) {
          const sorted = output.slice(output.length - keys.length).sort(comparator);
          sorted.unshift(output, output.length - keys.length, keys.length);
          Reflect.apply(ArrayPrototypeSplice, null, sorted);
        }
      }

      const res = reduceToSingleString(
        ctx, output, base, braces, extrasType, recurseTimes, value);
      const budget = ctx.budget[ctx.indentationLvl] || 0;
      const newLength = budget + res.length;
      ctx.budget[ctx.indentationLvl] = newLength;
      if (newLength > 2 ** 27) {
        ctx.depth = -1;
      }
      return res;
    }

    function getIteratorBraces(type, tag) {
      if (tag !== `${type} Iterator`) {
        if (tag !== '')
          tag += '] [';
        tag += `${type} Iterator`;
      }
      return [`[${tag}] {`, '}'];
    }

    function getBoxedBase(value, ctx, keys, constructor, tag) {
      let fn;
      let type;
      if (isNumberObject(value)) {
        fn = NumberPrototypeValueOf;
        type = 'Number';
      } else if (isStringObject(value)) {
        fn = StringPrototypeValueOf;
        type = 'String';
        keys.splice(0, value.length);
      } else if (isBooleanObject(value)) {
        fn = BooleanPrototypeValueOf;
        type = 'Boolean';
      } else if (isBigIntObject(value)) {
        fn = BigIntPrototypeValueOf;
        type = 'BigInt';
      } else {
        fn = SymbolPrototypeValueOf;
        type = 'Symbol';
      }
      let base = `[${type}`;
      if (type !== constructor) {
        if (constructor === null) {
          base += ' (null prototype)';
        } else {
          base += ` (${constructor})`;
        }
      }
      base += `: ${formatPrimitive(stylizeNoColor, fn(value), ctx)}]`;
      if (tag !== '' && tag !== constructor) {
        base += ` [${tag}]`;
      }
      if (keys.length !== 0 || ctx.stylize === stylizeNoColor)
        return base;
      return ctx.stylize(base, type.toLowerCase());
    }

    function getClassBase(value, constructor, tag) {
      const hasName = ObjectPrototypeHasOwnProperty(value, 'name');
      const name = (hasName && value.name) || '(anonymous)';
      let base = `class ${name}`;
      if (constructor !== 'Function' && constructor !== null) {
        base += ` [${constructor}]`;
      }
      if (tag !== '' && constructor !== tag) {
        base += ` [${tag}]`;
      }
      if (constructor !== null) {
        const superName = Object.getPrototypeOf(value).name;
        if (superName) {
          base += ` extends ${superName}`;
        }
      } else {
        base += ' extends [null prototype]';
      }
      return `[${base}]`;
    }

    function getFunctionBase(ctx, value, constructor, tag) {
      const stringified = FunctionPrototypeToString(value);
      if (stringified.startsWith('class') && stringified[stringified.length - 1] === '}') {
        const slice = stringified.slice(5, -1);
        const bracketIndex = slice.indexOf('{');
        if (bracketIndex !== -1 &&
            (!slice.slice(0, bracketIndex).includes('(') ||
            classRegExp.exec(RegExpPrototypeSymbolReplace(stripCommentsRegExp, slice)) !== null)
        ) {
          return getClassBase(value, constructor, tag);
        }
      }
      let type = 'Function';
      if (isGeneratorFunction(value)) {
        type = `Generator${type}`;
      }
      if (isAsyncFunction(value)) {
        type = `Async${type}`;
      }
      let base = `[${type}`;
      if (constructor === null) {
        base += ' (null prototype)';
      }
      if (value.name === '') {
        base += ' (anonymous)';
      } else {
        base += `: ${typeof value.name === 'string' ? value.name : formatValue(ctx, value.name)}`;
      }
      base += ']';
      if (constructor !== type && constructor !== null) {
        base += ` ${constructor}`;
      }
      if (tag !== '' && constructor !== tag) {
        base += ` [${tag}]`;
      }
      return base;
    }

    function identicalSequenceRange(a, b) {
      for (let i = 0; i < a.length - 3; i++) {
        const pos = b.indexOf(a[i]);
        if (pos !== -1) {
          const rest = b.length - pos;
          if (rest > 3) {
            let len = 1;
            const maxLen = Math.min(a.length - i, rest);
            while (maxLen > len && a[i + len] === b[pos + len]) {
              len++;
            }
            if (len > 3) {
              return [len, i];
            }
          }
        }
      }

      return [0, 0];
    }

    function getDuplicateErrorFrameRanges(frames) {
      const result = [];
      const lineToPositions = new SafeMap();

      for (let i = 0; i < frames.length; i++) {
        const positions = lineToPositions.get(frames[i]);
        if (positions === undefined) {
          lineToPositions.set(frames[i], [i]);
        } else {
          positions[positions.length] = i;
        }
      }

      const minimumDuplicateRange = 3;
      if (frames.length - lineToPositions.size <= minimumDuplicateRange) {
        return result;
      }

      for (let i = 0; i < frames.length - minimumDuplicateRange; i++) {
        const positions = lineToPositions.get(frames[i]);
        if (positions.length === 1 || positions[positions.length - 1] === i) {
          continue;
        }

        const current = positions.indexOf(i) + 1;
        if (current === positions.length) {
          continue;
        }

        let range = positions[positions.length - 1] - i;
        if (range < minimumDuplicateRange) {
          continue;
        }
        let extraSteps;
        if (current + 1 < positions.length) {
          let gcdRange = 0;
          for (let j = current; j < positions.length; j++) {
            let distance = positions[j] - i;
            while (distance !== 0) {
              const remainder = gcdRange % distance;
              if (gcdRange !== 0) {
                extraSteps ??= new SafeSet();
                extraSteps.add(gcdRange);
              }
              gcdRange = distance;
              distance = remainder;
            }
            if (gcdRange === 1) break;
          }
          range = gcdRange;
          if (extraSteps) {
            extraSteps.delete(range);
            extraSteps = [...extraSteps];
          }
        }
        let maxRange = range;
        let maxDuplicates = 0;

        let duplicateRanges = 0;

        for (let nextStart = i + range; /* ignored */ ; nextStart += range) {
          let equalFrames = 0;
          for (let j = 0; j < range; j++) {
            if (frames[i + j] !== frames[nextStart + j]) {
              break;
            }
            equalFrames++;
          }
          if (equalFrames !== range) {
            if (!extraSteps?.length) {
              break;
            }
            if (duplicateRanges !== 0 && maxRange * maxDuplicates < range * duplicateRanges) {
              maxRange = range;
              maxDuplicates = duplicateRanges;
            }
            range = extraSteps.pop();
            nextStart = i;
            duplicateRanges = 0;
            continue;
          }
          duplicateRanges++;
        }

        if (maxDuplicates !== 0 && maxRange * maxDuplicates >= range * duplicateRanges) {
          range = maxRange;
          duplicateRanges = maxDuplicates;
        }

        if (duplicateRanges * range >= 3) {
          result.push(i + range, range, duplicateRanges);
          i += range * (duplicateRanges + 1) - 1;
        }
      }

      return result;
    }

    function getStackString(ctx, error) {
      let stack;
      try {
        stack = error.stack;
      } catch {
      }
      if (stack) {
        if (typeof stack === 'string') {
          return stack;
        }
        ctx.seen.push(error);
        ctx.indentationLvl += 4;
        const result = formatValue(ctx, stack);
        ctx.indentationLvl -= 4;
        ctx.seen.pop();
        return `${ErrorPrototypeToString(error)}\n    ${result}`;
      }
      return ErrorPrototypeToString(error);
    }

    function getStackFrames(ctx, err, stack) {
      const frames = stack.split('\n');

      let cause;
      try {
        ({ cause } = err);
      } catch {
      }

      if (cause != null && isError(cause)) {
        const causeStack = getStackString(ctx, cause);
        const causeStackStart = causeStack.indexOf('\n    at');
        if (causeStackStart !== -1) {
          const causeFrames = causeStack.slice(causeStackStart + 1).split('\n');
          const { 0: len, 1: offset } = identicalSequenceRange(frames, causeFrames);
          if (len > 0) {
            const skipped = len - 2;
            const msg = `    ... ${skipped} lines matching cause stack trace ...`;
            frames.splice(offset + 1, skipped, ctx.stylize(msg, 'undefined'));
          }
        }
      }

      if (frames.length > 10) {
        const ranges = getDuplicateErrorFrameRanges(frames);

        for (let i = ranges.length - 3; i >= 0; i -= 3) {
          const offset = ranges[i];
          const length = ranges[i + 1];
          const duplicateRanges = ranges[i + 2];

          const msg = `    ... collapsed ${length * duplicateRanges} duplicate lines ` +
            'matching above ' +
            (duplicateRanges > 1 ?
              `${length} lines ${duplicateRanges} times...` :
              'lines ...');
          frames.splice(offset, length * duplicateRanges, ctx.stylize(msg, 'undefined'));
        }
      }

      return frames;
    }

    function improveStack(stack, constructor, name, tag) {
      let len = name.length;

      if (typeof name !== 'string') {
        stack = stack.replace(`${name}`, `${name} [${getPrefix(constructor, tag, 'Error').slice(0, -1)}]`);
      }

      if (constructor === null ||
          (name.endsWith('Error') &&
          stack.startsWith(name) &&
          (stack.length === len || stack[len] === ':' || stack[len] === '\n'))) {
        let fallback = 'Error';
        if (constructor === null) {
          const start = (/^([A-Z][a-z_ A-Z0-9[\]()-]+)(?::|\n {4}at)/).exec(stack) ||
          (/^([a-z_A-Z0-9-]*Error)$/).exec(stack);
          fallback = (start?.[1]) || '';
          len = fallback.length;
          fallback ||= 'Error';
        }
        const prefix = getPrefix(constructor, tag, fallback).slice(0, -1);
        if (name !== prefix) {
          if (prefix.includes(name)) {
            if (len === 0) {
              stack = `${prefix}: ${stack}`;
            } else {
              stack = `${prefix}${stack.slice(len)}`;
            }
          } else {
            stack = `${prefix} [${name}]${stack.slice(len)}`;
          }
        }
      }
      return stack;
    }

    function markNodeModules(ctx, line) {
      let tempLine = '';
      let lastPos = 0;
      let searchFrom = 0;

      while (true) {
        const nodeModulePosition = line.indexOf('node_modules', searchFrom);
        if (nodeModulePosition === -1) {
          break;
        }

        const separator = line[nodeModulePosition - 1];
        const after = line[nodeModulePosition + 12]; // 'node_modules'.length === 12

        if ((after !== '/' && after !== '\\') || (separator !== '/' && separator !== '\\')) {
          searchFrom = nodeModulePosition + 1;
          continue;
        }

        const moduleStart = nodeModulePosition + 13; // Include trailing separator

        tempLine += line.slice(lastPos, moduleStart);

        let moduleEnd = line.indexOf(separator, moduleStart);
        if (moduleEnd === -1) {
          moduleEnd = line.length;
        } else if (line[moduleStart] === '@') {
          moduleEnd = line.indexOf(separator, moduleEnd + 1);
          if (moduleEnd === -1) {
            moduleEnd = line.length;
          }
        }

        const nodeModule = line.slice(moduleStart, moduleEnd);
        tempLine += ctx.stylize(nodeModule, 'module');

        lastPos = moduleEnd;
        searchFrom = moduleEnd;
      }

      if (lastPos !== 0) {
        line = tempLine + line.slice(lastPos);
      }
      return line;
    }

    function markCwd(ctx, line, workingDirectory) {
      let cwdStartPos = line.indexOf(workingDirectory);
      let tempLine = '';
      let cwdLength = workingDirectory.length;
      if (cwdStartPos !== -1) {
        if (line.slice(cwdStartPos - 7, cwdStartPos) === 'file://') {
          cwdLength += 7;
          cwdStartPos -= 7;
        }
        const start = line[cwdStartPos - 1] === '(' ? cwdStartPos - 1 : cwdStartPos;
        const end = start !== cwdStartPos && line.endsWith(')') ? -1 : line.length;
        const workingDirectoryEndPos = cwdStartPos + cwdLength + 1;
        const cwdSlice = line.slice(start, workingDirectoryEndPos);

        tempLine += line.slice(0, start);
        tempLine += ctx.stylize(cwdSlice, 'undefined');
        tempLine += line.slice(workingDirectoryEndPos, end);
        if (end === -1) {
          tempLine += ctx.stylize(')', 'undefined');
        }
      } else {
        tempLine += line;
      }
      return tempLine;
    }

    function safeGetCWD() {
      let workingDirectory;
      try {
        workingDirectory = process.cwd();
      } catch {
        return;
      }
      return workingDirectory;
    }

    function formatError(err, constructor, tag, ctx, keys) {
      let message, name, stack;
      try {
        stack = getStackString(ctx, err);
      } catch {
        return ObjectPrototypeToString(err);
      }

      let messageIsGetterThatThrows = false;
      try {
        message = err.message;
      } catch {
        messageIsGetterThatThrows = true;
      }
      let nameIsGetterThatThrows = false;
      try {
        name = err.name;
      } catch {
        nameIsGetterThatThrows = true;
      }

      if (!ctx.showHidden && keys.length !== 0) {
        const index = keys.indexOf('stack');
        if (index !== -1) {
          keys.splice(index, 1);
        }

        if (!messageIsGetterThatThrows) {
          const index = keys.indexOf('message');
          if (index !== -1 && (typeof message !== 'string' || stack.includes(message))) {
            keys.splice(index, 1);
          }
        }

        if (!nameIsGetterThatThrows) {
          const index = keys.indexOf('name');
          if (index !== -1 && (typeof name !== 'string' || stack.includes(name))) {
            keys.splice(index, 1);
          }
        }
      }
      name ??= 'Error';

      if (ObjectPrototypeHasOwnProperty(err, 'cause') &&
          (keys.length === 0 || !keys.includes('cause'))) {
        keys.push('cause');
      }

      try {
        const errors = err.errors;
        if (Array.isArray(errors) && ObjectPrototypeHasOwnProperty(err, 'errors') &&
          (keys.length === 0 || !keys.includes('errors'))) {
          keys.push('errors');
        }
      } catch {
      }

      if (ObjectPrototypeHasOwnProperty(err, 'error') &&
          (keys.length === 0 || !keys.includes('error'))) {
        keys.push('error');
      }
      if (ObjectPrototypeHasOwnProperty(err, 'suppressed') &&
          (keys.length === 0 || !keys.includes('suppressed'))) {
        keys.push('suppressed');
      }

      stack = improveStack(stack, constructor, name, tag);

      let pos = (message && stack.indexOf(message)) || -1;
      if (pos !== -1)
        pos += message.length;
      const stackStart = stack.indexOf('\n    at', pos);
      if (stackStart === -1) {
        stack = `[${stack}]`;
      } else {
        let newStack = stack.slice(0, stackStart);
        const stackFramePart = stack.slice(stackStart + 1);
        const lines = getStackFrames(ctx, err, stackFramePart);
        if (ctx.colors) {
          const workingDirectory = safeGetCWD();
          let esmWorkingDirectory;
          for (let line of lines) {
            const core = coreModuleRegExp.exec(line);
            if (core !== null && BuiltinModule.exists(core[1])) {
              newStack += `\n${ctx.stylize(line, 'undefined')}`;
            } else {
              newStack += '\n';

              line = markNodeModules(ctx, line);
              if (workingDirectory !== undefined) {
                let newLine = markCwd(ctx, line, workingDirectory);
                if (newLine === line) {
                  esmWorkingDirectory ??= pathToFileUrlHref(workingDirectory);
                  newLine = markCwd(ctx, line, esmWorkingDirectory);
                }
                line = newLine;
              }

              newStack += line;
            }
          }
        } else {
          newStack += `\n${lines.join('\n')}`;
        }
        stack = newStack;
      }
      if (ctx.indentationLvl !== 0) {
        const indentation = ' '.repeat(ctx.indentationLvl);
        stack = stack.replaceAll('\n', `\n${indentation}`);
      }
      return stack;
    }

    function groupArrayElements(ctx, output, value) {
      let totalLength = 0;
      let maxLength = 0;
      let i = 0;
      let outputLength = output.length;
      if (ctx.maxArrayLength < output.length) {
        outputLength--;
      }
      const separatorSpace = 2; // Add 1 for the space and 1 for the separator.
      const dataLen = new Array(outputLength);
      for (; i < outputLength; i++) {
        const len = getStringWidth(output[i], ctx.colors);
        dataLen[i] = len;
        totalLength += len + separatorSpace;
        if (maxLength < len)
          maxLength = len;
      }
      const actualMax = maxLength + separatorSpace;
      if (actualMax * 3 + ctx.indentationLvl < ctx.breakLength &&
          (totalLength / actualMax > 5 || maxLength <= 6)) {

        const approxCharHeights = 2.5;
        const averageBias = MathSqrt(actualMax - totalLength / output.length);
        const biasedMax = Math.max(actualMax - 3 - averageBias, 1);
        const columns = Math.min(
          Math.round(
            MathSqrt(
              approxCharHeights * biasedMax * outputLength,
            ) / biasedMax,
          ),
          Math.floor((ctx.breakLength - ctx.indentationLvl) / actualMax),
          ctx.compact * 4,
          15,
        );
        if (columns <= 1) {
          return output;
        }
        const tmp = [];
        const maxLineLength = [];
        for (let i = 0; i < columns; i++) {
          let lineMaxLength = 0;
          for (let j = i; j < output.length; j += columns) {
            if (dataLen[j] > lineMaxLength)
              lineMaxLength = dataLen[j];
          }
          lineMaxLength += separatorSpace;
          maxLineLength[i] = lineMaxLength;
        }
        let order = StringPrototypePadStart;
        if (value !== undefined) {
          for (let i = 0; i < output.length; i++) {
            if (typeof value[i] !== 'number' && typeof value[i] !== 'bigint') {
              order = StringPrototypePadEnd;
              break;
            }
          }
        }
        for (let i = 0; i < outputLength; i += columns) {
          const max = Math.min(i + columns, outputLength);
          let str = '';
          let j = i;
          for (; j < max - 1; j++) {
            const padding = maxLineLength[j - i] + output[j].length - dataLen[j];
            str += order(`${output[j]}, `, padding, ' ');
          }
          if (order === StringPrototypePadStart) {
            const padding = maxLineLength[j - i] +
                            output[j].length -
                            dataLen[j] -
                            separatorSpace;
            str += output[j].padStart(padding, ' ');
          } else {
            str += output[j];
          }
          tmp.push(str);
        }
        if (ctx.maxArrayLength < output.length) {
          tmp.push(output[outputLength]);
        }
        output = tmp;
      }
      return output;
    }

    function handleMaxCallStackSize(ctx, err, constructorName, indentationLvl) {
      ctx.seen.pop();
      ctx.indentationLvl = indentationLvl;
      return ctx.stylize(
        `[${constructorName}: Inspection interrupted ` +
          'prematurely. Maximum call stack size exceeded.]',
        'special',
      );
    }

    function addNumericSeparator(integerString) {
      let result = '';
      let i = integerString.length;
      assert(i !== 0);
      const start = integerString[0] === '-' ? 1 : 0;
      for (; i >= start + 4; i -= 3) {
        result = `_${integerString.slice(i - 3, i)}${result}`;
      }
      return i === integerString.length ?
        integerString :
        `${integerString.slice(0, i)}${result}`;
    }

    function addNumericSeparatorEnd(integerString) {
      let result = '';
      let i = 0;
      for (; i < integerString.length - 3; i += 3) {
        result += `${integerString.slice(i, i + 3)}_`;
      }
      return i === 0 ?
        integerString :
        `${result}${integerString.slice(i)}`;
    }

    const remainingText = (remaining) => `... ${remaining} more item${remaining > 1 ? 's' : ''}`;

    function formatNumber(fn, number, numericSeparator) {
      if (Object.is(number, -0)) {
        return fn('-0', 'number');
      }
      if (!numericSeparator) {
        return fn(`${number}`, 'number');
      }

      const numberString = String(number);
      const integer = Math.trunc(number);

      if (integer === number) {
        if (!Number.isFinite(number) || numberString.includes('e')) {
          return fn(numberString, 'number');
        }
        return fn(addNumericSeparator(numberString), 'number');
      }
      if (Number.isNaN(number) || numberString.includes('e')) {
        return fn(numberString, 'number');
      }

      const decimalIndex = numberString.indexOf('.');
      const integerPart = numberString.slice(0, decimalIndex);
      const fractionalPart = numberString.slice(decimalIndex + 1);

      return fn(`${
        addNumericSeparator(integerPart)
      }.${
        addNumericSeparatorEnd(fractionalPart)
      }`, 'number');
    }

    function formatBigInt(fn, bigint, numericSeparator) {
      const string = String(bigint);
      if (!numericSeparator) {
        return fn(`${string}n`, 'bigint');
      }
      return fn(`${addNumericSeparator(string)}n`, 'bigint');
    }

    function formatPrimitive(fn, value, ctx) {
      if (typeof value === 'string') {
        let trailer = '';
        if (value.length > ctx.maxStringLength) {
          const remaining = value.length - ctx.maxStringLength;
          value = value.slice(0, ctx.maxStringLength);
          trailer = `... ${remaining} more character${remaining > 1 ? 's' : ''}`;
        }
        if (ctx.compact !== true &&
            value.length > kMinLineLength &&
            value.length > ctx.breakLength - ctx.indentationLvl - 4) {
          return ((RegExpPrototypeSymbolSplit(/(?<=\n)/, value)).map((line) => fn(strEscape(line), 'string'))).join(` +\n${' '.repeat(ctx.indentationLvl + 2)}`) + trailer;
        }
        return fn(strEscape(value), 'string') + trailer;
      }
      if (typeof value === 'number')
        return formatNumber(fn, value, ctx.numericSeparator);
      if (typeof value === 'bigint')
        return formatBigInt(fn, value, ctx.numericSeparator);
      if (typeof value === 'boolean')
        return fn(`${value}`, 'boolean');
      if (typeof value === 'undefined')
        return fn('undefined', 'undefined');
      return fn(SymbolPrototypeToString(value), 'symbol');
    }

    function formatNamespaceObject(keys, ctx, value, recurseTimes) {
      const output = new Array(keys.length);
      for (let i = 0; i < keys.length; i++) {
        try {
          output[i] = formatProperty(ctx, value, recurseTimes, keys[i],
                                     kObjectType);
        } catch (err) {
          assert(isNativeError(err) && err.name === 'ReferenceError');
          const tmp = { [keys[i]]: '' };
          output[i] = formatProperty(ctx, tmp, recurseTimes, keys[i], kObjectType);
          const pos = output[i].lastIndexOf(' ');
          output[i] = output[i].slice(0, pos + 1) +
                      ctx.stylize('<uninitialized>', 'special');
        }
      }
      keys.length = 0;
      return output;
    }

    function formatSpecialArray(ctx, value, recurseTimes, maxLength, output, i) {
      const keys = Object.keys(value);
      let index = i;
      for (; i < keys.length && output.length < maxLength; i++) {
        const key = keys[i];
        const tmp = +key;
        if (tmp > 2 ** 32 - 2) {
          break;
        }
        if (`${index}` !== key) {
          if (numberRegExp.exec(key) === null) {
            break;
          }
          const emptyItems = tmp - index;
          const ending = emptyItems > 1 ? 's' : '';
          const message = `<${emptyItems} empty item${ending}>`;
          output.push(ctx.stylize(message, 'undefined'));
          index = tmp;
          if (output.length === maxLength) {
            break;
          }
        }
        output.push(formatProperty(ctx, value, recurseTimes, key, kArrayType));
        index++;
      }
      const remaining = value.length - index;
      if (output.length !== maxLength) {
        if (remaining > 0) {
          const ending = remaining > 1 ? 's' : '';
          const message = `<${remaining} empty item${ending}>`;
          output.push(ctx.stylize(message, 'undefined'));
        }
      } else if (remaining > 0) {
        output.push(remainingText(remaining));
      }
      return output;
    }

    function formatArrayBuffer(ctx, value) {
      let buffer;
      try {
        buffer = new Uint8Array(value);
      } catch {
        return [ctx.stylize('(detached)', 'special')];
      }
      if (hexSlice === undefined)
        hexSlice = uncurryThis(require('buffer').Buffer.prototype.hexSlice);
      const rawString = hexSlice(buffer, 0, Math.min(ctx.maxArrayLength, buffer.length));
      let str = '';
      let i = 0;
      for (; i < rawString.length - 2; i += 2) {
        str += `${rawString[i]}${rawString[i + 1]} `;
      }
      if (rawString.length > 0) {
        str += `${rawString[i]}${rawString[i + 1]}`;
      }
      const remaining = buffer.length - ctx.maxArrayLength;
      if (remaining > 0)
        str += ` ... ${remaining} more byte${remaining > 1 ? 's' : ''}`;
      return [`${ctx.stylize('[Uint8Contents]', 'special')}: <${str}>`];
    }

    function formatArray(ctx, value, recurseTimes) {
      const valLen = value.length;
      const len = Math.min(Math.max(0, ctx.maxArrayLength), valLen);

      const remaining = valLen - len;
      const output = [];
      for (let i = 0; i < len; i++) {
        const desc = Object.getOwnPropertyDescriptor(value, i);
        if (desc === undefined) {
          return formatSpecialArray(ctx, value, recurseTimes, len, output, i);
        }
        output.push(formatProperty(ctx, value, recurseTimes, i, kArrayType, desc));
      }
      if (remaining > 0) {
        output.push(remainingText(remaining));
      }
      return output;
    }

    function formatTypedArray(value, length, ctx) {
      const maxLength = Math.min(Math.max(0, ctx.maxArrayLength), length);
      const remaining = value.length - maxLength;
      const output = new Array(maxLength);
      const elementFormatter = value.length > 0 && typeof value[0] === 'number' ?
        formatNumber :
        formatBigInt;
      for (let i = 0; i < maxLength; ++i) {
        output[i] = elementFormatter(ctx.stylize, value[i], ctx.numericSeparator);
      }
      if (remaining > 0) {
        output[maxLength] = remainingText(remaining);
      }
      return output;
    }

    function formatSet(value, ctx, ignored, recurseTimes) {
      const length = value.size;
      const maxLength = Math.min(Math.max(0, ctx.maxArrayLength), length);
      const remaining = length - maxLength;
      const output = [];
      ctx.indentationLvl += 2;
      let i = 0;
      for (const v of value) {
        if (i >= maxLength) break;
        output.push(formatValue(ctx, v, recurseTimes));
        i++;
      }
      if (remaining > 0) {
        output.push(remainingText(remaining));
      }
      ctx.indentationLvl -= 2;
      return output;
    }

    function formatMap(value, ctx, ignored, recurseTimes) {
      const length = value.size;
      const maxLength = Math.min(Math.max(0, ctx.maxArrayLength), length);
      const remaining = length - maxLength;
      const output = [];
      ctx.indentationLvl += 2;
      let i = 0;
      for (const { 0: k, 1: v } of value) {
        if (i >= maxLength) break;
        output.push(`${formatValue(ctx, k, recurseTimes)} => ${formatValue(ctx, v, recurseTimes)}`);
        i++;
      }
      if (remaining > 0) {
        output.push(remainingText(remaining));
      }
      ctx.indentationLvl -= 2;
      return output;
    }

    function formatSetIterInner(ctx, recurseTimes, entries, state) {
      const maxArrayLength = Math.max(ctx.maxArrayLength, 0);
      const maxLength = Math.min(maxArrayLength, entries.length);
      const output = new Array(maxLength);
      ctx.indentationLvl += 2;
      for (let i = 0; i < maxLength; i++) {
        output[i] = formatValue(ctx, entries[i], recurseTimes);
      }
      ctx.indentationLvl -= 2;
      if (state === kWeak && !ctx.sorted) {
        output.sort();
      }
      const remaining = entries.length - maxLength;
      if (remaining > 0) {
        output.push(remainingText(remaining));
      }
      return output;
    }

    function formatMapIterInner(ctx, recurseTimes, entries, state) {
      const maxArrayLength = Math.max(ctx.maxArrayLength, 0);
      const len = entries.length / 2;
      const remaining = len - maxArrayLength;
      const maxLength = Math.min(maxArrayLength, len);
      const output = new Array(maxLength);
      let i = 0;
      ctx.indentationLvl += 2;
      if (state === kWeak) {
        for (; i < maxLength; i++) {
          const pos = i * 2;
          output[i] =
            `${formatValue(ctx, entries[pos], recurseTimes)} => ${formatValue(ctx, entries[pos + 1], recurseTimes)}`;
        }
        if (!ctx.sorted)
          output.sort();
      } else {
        for (; i < maxLength; i++) {
          const pos = i * 2;
          const res = [
            formatValue(ctx, entries[pos], recurseTimes),
            formatValue(ctx, entries[pos + 1], recurseTimes),
          ];
          output[i] = reduceToSingleString(
            ctx, res, '', ['[', ']'], kArrayExtrasType, recurseTimes);
        }
      }
      ctx.indentationLvl -= 2;
      if (remaining > 0) {
        output.push(remainingText(remaining));
      }
      return output;
    }

    function formatWeakCollection(ctx) {
      return [ctx.stylize('<items unknown>', 'special')];
    }

    function formatWeakSet(ctx, value, recurseTimes) {
      const entries = previewEntries(value);
      return formatSetIterInner(ctx, recurseTimes, entries, kWeak);
    }

    function formatWeakMap(ctx, value, recurseTimes) {
      const entries = previewEntries(value);
      return formatMapIterInner(ctx, recurseTimes, entries, kWeak);
    }

    function formatIterator(braces, ctx, value, recurseTimes) {
      const { 0: entries, 1: isKeyValue } = previewEntries(value, true);
      if (isKeyValue) {
        braces[0] = RegExpPrototypeSymbolReplace(/ Iterator] {$/, braces[0], ' Entries] {');
        return formatMapIterInner(ctx, recurseTimes, entries, kMapEntries);
      }

      return formatSetIterInner(ctx, recurseTimes, entries, kIterator);
    }

    function formatPromise(ctx, value, recurseTimes) {
      let output;
      const { 0: state, 1: result } = getPromiseDetails(value);
      if (state === kPending) {
        output = [ctx.stylize('<pending>', 'special')];
      } else {
        ctx.indentationLvl += 2;
        const str = formatValue(ctx, result, recurseTimes);
        ctx.indentationLvl -= 2;
        output = [
          state === kRejected ?
            `${ctx.stylize('<rejected>', 'special')} ${str}` :
            str,
        ];
      }
      return output;
    }

    function formatExtraProperties(ctx, value, recurseTimes, key, typedArray) {
      const extraValue = value[key];
      ctx.indentationLvl += 2;
      const str = formatValue(ctx, extraValue, recurseTimes, typedArray);
      ctx.indentationLvl -= 2;

      const name = ctx.stylize(`[${key}]`, 'string');
      return `${name}: ${str}`;
    }

    function formatProperty(ctx, value, recurseTimes, key, type, desc,
                            original = value) {
      let name, str;
      let extra = ' ';
      desc ??= Object.getOwnPropertyDescriptor(value, key);
      if (desc.value !== undefined) {
        const diff = (ctx.compact !== true || type !== kObjectType) ? 2 : 3;
        ctx.indentationLvl += diff;
        str = formatValue(ctx, desc.value, recurseTimes);
        if (diff === 3 && ctx.breakLength < getStringWidth(str, ctx.colors)) {
          extra = `\n${' '.repeat(ctx.indentationLvl)}`;
        }
        ctx.indentationLvl -= diff;
      } else if (desc.get !== undefined) {
        const label = desc.set !== undefined ? 'Getter/Setter' : 'Getter';
        const s = ctx.stylize;
        const sp = 'special';
        if (ctx.getters && (ctx.getters === true ||
              (ctx.getters === 'get' && desc.set === undefined) ||
              (ctx.getters === 'set' && desc.set !== undefined))) {
          ctx.indentationLvl += 2;
          try {
            const tmp = FunctionPrototypeCall(desc.get, original);
            if (tmp === null) {
              str = `${s(`[${label}:`, sp)} ${s('null', 'null')}${s(']', sp)}`;
            } else if (typeof tmp === 'object' || typeof tmp === 'function') {
              str = `${s(`[${label}]`, sp)} ${formatValue(ctx, tmp, recurseTimes)}`;
            } else {
              const primitive = formatPrimitive(s, tmp, ctx);
              str = `${s(`[${label}:`, sp)} ${primitive}${s(']', sp)}`;
            }
          } catch (err) {
            const message = `<Inspection threw (${formatValue(ctx, err, recurseTimes)})>`;
            str = `${s(`[${label}:`, sp)} ${message}${s(']', sp)}`;
          }
          ctx.indentationLvl -= 2;
        } else {
          str = ctx.stylize(`[${label}]`, sp);
        }
      } else if (desc.set !== undefined) {
        str = ctx.stylize('[Setter]', 'special');
      } else {
        str = ctx.stylize('undefined', 'undefined');
      }
      if (type === kArrayType) {
        return str;
      }
      if (typeof key === 'symbol') {
        const tmp = RegExpPrototypeSymbolReplace(
          strEscapeSequencesReplacer,
          SymbolPrototypeToString(key),
          escapeFn,
        );
        name = ctx.stylize(tmp, 'symbol');
      } else if (keyStrRegExp.exec(key) !== null) {
        name = key === '__proto__' ? "['__proto__']" : ctx.stylize(key, 'name');
      } else {
        name = ctx.stylize(strEscape(key), 'string');
      }

      if (desc.enumerable === false) {
        name = `[${name}]`;
      }
      return `${name}:${extra}${str}`;
    }

    function isBelowBreakLength(ctx, output, start, base) {
      if (ctx.breakLength === Infinity) {
        if (base !== '' && base.includes('\n')) return false;
        for (let i = 0; i < output.length; i++) {
          if (typeof output[i] === 'string' && output[i].includes('\n')) return false;
        }
        return true;
      }
      let totalLength = output.length + start;
      if (totalLength + output.length > ctx.breakLength)
        return false;
      for (let i = 0; i < output.length; i++) {
        if (ctx.colors) {
          totalLength += removeColors(output[i]).length;
        } else {
          totalLength += output[i].length;
        }
        if (totalLength > ctx.breakLength) {
          return false;
        }
      }
      return base === '' || !base.includes('\n');
    }

    function reduceToSingleString(
      ctx, output, base, braces, extrasType, recurseTimes, value) {
      if (ctx.compact !== true) {
        if (typeof ctx.compact === 'number' && ctx.compact >= 1) {
          const entries = output.length;
          if (extrasType === kArrayExtrasType && entries > 6) {
            output = groupArrayElements(ctx, output, value);
          }
          if (ctx.currentDepth - recurseTimes < ctx.compact &&
              entries === output.length) {
            const start = output.length + ctx.indentationLvl +
                          braces[0].length + base.length + 10;
            if (isBelowBreakLength(ctx, output, start, base)) {
              const joinedOutput = join(output, ', ');
              if (!joinedOutput.includes('\n')) {
                return `${base ? `${base} ` : ''}${braces[0]} ${joinedOutput}` +
                  ` ${braces[1]}`;
              }
            }
          }
        }
        const indentation = `\n${' '.repeat(ctx.indentationLvl)}`;
        return `${base ? `${base} ` : ''}${braces[0]}${indentation}  ` +
          `${join(output, `,${indentation}  `)}${indentation}${braces[1]}`;
      }
      if (isBelowBreakLength(ctx, output, 0, base)) {
        return `${braces[0]}${base ? ` ${base}` : ''} ${join(output, ', ')} ` +
          braces[1];
      }
      const indentation = ' '.repeat(ctx.indentationLvl);
      const ln = base === '' && braces[0].length === 1 ?
        ' ' : `${base ? ` ${base}` : ''}\n${indentation}  `;
      return `${braces[0]}${ln}${join(output, `,\n${indentation}  `)} ${braces[1]}`;
    }

    function hasBuiltInToString(value) {
      const getFullProxy = false;
      const proxyTarget = getProxyDetails(value, getFullProxy);
      if (proxyTarget !== undefined) {
        if (proxyTarget === null) {
          return true;
        }
        return hasBuiltInToString(proxyTarget);
      }

      let hasOwnToString = ObjectPrototypeHasOwnProperty;
      let hasOwnToPrimitive = ObjectPrototypeHasOwnProperty;

      if (typeof value.toString !== 'function') {
        if (typeof value[SymbolToPrimitive] !== 'function') {
          return true;
        } else if (ObjectPrototypeHasOwnProperty(value, SymbolToPrimitive)) {
          return false;
        }
        hasOwnToString = returnFalse;
      } else if (ObjectPrototypeHasOwnProperty(value, 'toString')) {
        return false;
      } else if (typeof value[SymbolToPrimitive] !== 'function') {
        hasOwnToPrimitive = returnFalse;
      } else if (ObjectPrototypeHasOwnProperty(value, SymbolToPrimitive)) {
        return false;
      }

      let pointer = value;
      do {
        pointer = Object.getPrototypeOf(pointer);
      } while (!hasOwnToString(pointer, 'toString') &&
        !hasOwnToPrimitive(pointer, SymbolToPrimitive));

      const descriptor = Object.getOwnPropertyDescriptor(pointer, 'constructor');
      return descriptor !== undefined &&
        typeof descriptor.value === 'function' &&
        builtInObjects.has(descriptor.value.name);
    }

    function returnFalse() {
      return false;
    }

    const firstErrorLine = (error) => error.message.split('\n', 1)[0];
    let CIRCULAR_ERROR_MESSAGE;
    function tryStringify(arg) {
      try {
        return JSON.stringify(arg);
      } catch (err) {
        if (!CIRCULAR_ERROR_MESSAGE) {
          try {
            const a = {};
            a.a = a;
            JSON.stringify(a);
          } catch (circularError) {
            CIRCULAR_ERROR_MESSAGE = firstErrorLine(circularError);
          }
        }
        if (err.name === 'TypeError' &&
            firstErrorLine(err) === CIRCULAR_ERROR_MESSAGE) {
          return '[Circular]';
        }
        throw err;
      }
    }

    function format(...args) {
      return formatWithOptionsInternal(undefined, args);
    }

    function formatWithOptions(inspectOptions, ...args) {
      validateObject(inspectOptions, 'inspectOptions', kValidateObjectAllowArray);
      return formatWithOptionsInternal(inspectOptions, args);
    }

    function formatNumberNoColor(number, options) {
      return formatNumber(
        stylizeNoColor,
        number,
        options?.numericSeparator ?? inspectDefaultOptions.numericSeparator,
      );
    }

    function formatBigIntNoColor(bigint, options) {
      return formatBigInt(
        stylizeNoColor,
        bigint,
        options?.numericSeparator ?? inspectDefaultOptions.numericSeparator,
      );
    }

    function formatWithOptionsInternal(inspectOptions, args) {
      const first = args[0];
      let a = 0;
      let str = '';
      let join = '';

      if (typeof first === 'string') {
        if (args.length === 1) {
          return first;
        }
        let tempStr;
        let lastPos = 0;

        for (let i = 0; i < first.length - 1; i++) {
          if (first.charCodeAt(i) === 37) { // '%'
            const nextChar = first.charCodeAt(++i);
            if (a + 1 !== args.length) {
              switch (nextChar) {
                case 115: { // 's'
                  const tempArg = args[++a];
                  if (typeof tempArg === 'number') {
                    tempStr = formatNumberNoColor(tempArg, inspectOptions);
                  } else if (typeof tempArg === 'bigint') {
                    tempStr = formatBigIntNoColor(tempArg, inspectOptions);
                  } else if (typeof tempArg !== 'object' ||
                             tempArg === null ||
                             !hasBuiltInToString(tempArg)) {
                    tempStr = String(tempArg);
                  } else {
                    tempStr = inspect(tempArg, {
                      ...inspectOptions,
                      compact: 3,
                      colors: false,
                      depth: 0,
                    });
                  }
                  break;
                }
                case 106: // 'j'
                  tempStr = tryStringify(args[++a]);
                  break;
                case 100: { // 'd'
                  const tempNum = args[++a];
                  if (typeof tempNum === 'bigint') {
                    tempStr = formatBigIntNoColor(tempNum, inspectOptions);
                  } else if (typeof tempNum === 'symbol') {
                    tempStr = 'NaN';
                  } else {
                    tempStr = formatNumberNoColor(Number(tempNum), inspectOptions);
                  }
                  break;
                }
                case 79: // 'O'
                  tempStr = inspect(args[++a], inspectOptions);
                  break;
                case 111: // 'o'
                  tempStr = inspect(args[++a], {
                    ...inspectOptions,
                    showHidden: true,
                    showProxy: true,
                    depth: 4,
                  });
                  break;
                case 105: { // 'i'
                  const tempInteger = args[++a];
                  if (typeof tempInteger === 'bigint') {
                    tempStr = formatBigIntNoColor(tempInteger, inspectOptions);
                  } else if (typeof tempInteger === 'symbol') {
                    tempStr = 'NaN';
                  } else {
                    tempStr = formatNumberNoColor(
                      Number.parseInt(tempInteger), inspectOptions);
                  }
                  break;
                }
                case 102: { // 'f'
                  const tempFloat = args[++a];
                  if (typeof tempFloat === 'symbol') {
                    tempStr = 'NaN';
                  } else {
                    tempStr = formatNumberNoColor(
                      Number.parseFloat(tempFloat), inspectOptions);
                  }
                  break;
                }
                case 99: // 'c'
                  a += 1;
                  tempStr = '';
                  break;
                case 37: // '%'
                  str += first.slice(lastPos, i);
                  lastPos = i + 1;
                  continue;
                default: // Any other character is not a correct placeholder
                  continue;
              }
              if (lastPos !== i - 1) {
                str += first.slice(lastPos, i - 1);
              }
              str += tempStr;
              lastPos = i + 1;
            } else if (nextChar === 37) {
              str += first.slice(lastPos, i);
              lastPos = i + 1;
            }
          }
        }
        if (lastPos !== 0) {
          a++;
          join = ' ';
          if (lastPos < first.length) {
            str += first.slice(lastPos);
          }
        }
      }

      while (a < args.length) {
        const value = args[a];
        str += join;
        str += typeof value !== 'string' ? inspect(value, inspectOptions) : value;
        join = ' ';
        a++;
      }
      return str;
    }

    function isZeroWidthCodePoint(code) {
      return code <= 0x1F || // C0 control codes
        (code >= 0x7F && code <= 0x9F) || // C1 control codes
        (code >= 0x300 && code <= 0x36F) || // Combining Diacritical Marks
        (code >= 0x200B && code <= 0x200F) || // Modifying Invisible Characters
        (code >= 0x20D0 && code <= 0x20FF) ||
        (code >= 0xFE00 && code <= 0xFE0F) || // Variation Selectors
        (code >= 0xFE20 && code <= 0xFE2F) || // Combining Half Marks
        (code >= 0xE0100 && code <= 0xE01EF); // Variation Selectors
    }

    if (internalBinding('config').hasIntl) {
      const icu = internalBinding('icu');
      getStringWidth = function getStringWidth(str, removeControlChars = true) {
        let width = 0;

        if (removeControlChars) {
          str = stripVTControlCharacters(str);
        }
        for (let i = 0; i < str.length; i++) {
          const code = str.charCodeAt(i);
          if (code >= 127) {
            width += icu.getStringWidth(str.slice(i).normalize('NFC'));
            break;
          }
          width += code >= 32 ? 1 : 0;
        }
        return width;
      };
    } else {
        getStringWidth = function getStringWidth(str, removeControlChars = true) {
        let width = 0;

        if (removeControlChars)
          str = stripVTControlCharacters(str);
        str = str.normalize('NFC');
        for (const char of new SafeStringIterator(str)) {
          const code = char.codePointAt(0);
          if (isFullWidthCodePoint(code)) {
            width += 2;
          } else if (!isZeroWidthCodePoint(code)) {
            width++;
          }
        }

        return width;
      };

        const isFullWidthCodePoint = (code) => {
        return code >= 0x1100 && (
          code <= 0x115f ||  // Hangul Jamo
          code === 0x2329 || // LEFT-POINTING ANGLE BRACKET
          code === 0x232a || // RIGHT-POINTING ANGLE BRACKET
          (code >= 0x2e80 && code <= 0x3247 && code !== 0x303f) ||
          (code >= 0x3250 && code <= 0x4dbf) ||
          (code >= 0x4e00 && code <= 0xa4c6) ||
          (code >= 0xa960 && code <= 0xa97c) ||
          (code >= 0xac00 && code <= 0xd7a3) ||
          (code >= 0xf900 && code <= 0xfaff) ||
          (code >= 0xfe10 && code <= 0xfe19) ||
          (code >= 0xfe30 && code <= 0xfe6b) ||
          (code >= 0xff01 && code <= 0xff60) ||
          (code >= 0xffe0 && code <= 0xffe6) ||
          (code >= 0x1b000 && code <= 0x1b001) ||
          (code >= 0x1f200 && code <= 0x1f251) ||
          (code >= 0x1f300 && code <= 0x1f64f) ||
          (code >= 0x20000 && code <= 0x3fffd)
        );
      };

    }

    function stripVTControlCharacters(str) {
      validateString(str, 'str');

      if (str.indexOf('\u001B') === -1 &&
          str.indexOf('\u009B') === -1)
        return str;

      return RegExpPrototypeSymbolReplace(ansi, str, '');
    }

    module.exports = {
      identicalSequenceRange,
      inspect,
      inspectDefaultOptions,
      stylizeWithColor,
      format,
      formatWithOptions,
      getStringWidth,
      stripVTControlCharacters,
      isZeroWidthCodePoint,
    };
  },
  "internal/webidl": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayBufferIsView,
      ArrayBufferPrototypeGetResizable,
      ArrayIsArray,
      ArrayPrototypePush,
      ArrayPrototypeToSorted,
      BigInt,
      DataViewPrototypeGetBuffer,
      FunctionPrototypeCall,
      MathAbs,
      MathMax,
      MathMin,
      MathPow,
      MathSign,
      MathTrunc,
      Number,
      NumberIsFinite,
      NumberIsNaN,
      NumberMAX_SAFE_INTEGER,
      NumberMIN_SAFE_INTEGER,
      ObjectPrototypeHasOwnProperty,
      SafeArrayIterator,
      SafeSet,
      String,
      StringPrototypeToWellFormed,
      SymbolIterator,
      TypeError,
      TypedArrayPrototypeGetBuffer,
      TypedArrayPrototypeGetSymbolToStringTag,
    } = primordials;

    const { kEmptyObject, setOwnProperty } = require('internal/util');
    const {
      isSharedArrayBuffer,
      isTypedArray,
    } = require('internal/util/types');

    const { getSharedArrayBufferGrowable } = internalBinding('util');

    const BIGINT_2_63 = 1n << 63n;
    const BIGINT_2_64 = 1n << 64n;

    const converters = { __proto__: null };

    function codedTypeError(message, code) {
      const err = new TypeError(message);
      setOwnProperty(err, 'code', code);
      return err;
    }

    function makeException(message, options = kEmptyObject) {
      const prefix = options.prefix ? options.prefix + ': ' : '';
      const context = options.context?.length === 0 ?
        '' : (options.context ?? 'Value') + ' ';
      return codedTypeError(
        `${prefix}${context}${message}`,
        options.code || 'ERR_INVALID_ARG_TYPE',
      );
    }

    function makeOptions(options, context = options.context, code = options.code) {
      return {
        prefix: options.prefix,
        context,
        code,
        enforceRange: options.enforceRange,
        clamp: options.clamp,
        allowShared: options.allowShared,
        allowResizable: options.allowResizable,
      };
    }

    function type(V) {
      switch (typeof V) {
        case 'undefined':
          return 'Undefined';
        case 'boolean':
          return 'Boolean';
        case 'string':
          return 'String';
        case 'symbol':
          return 'Symbol';
        case 'number':
          return 'Number';
        case 'bigint':
          return 'BigInt';
        case 'object':
        case 'function':
        default:
          if (V === null) {
            return 'Null';
          }
          return 'Object';
      }
    }

    function integerPart(n) {
      const integer = Math.trunc(n);
      return integer === 0 ? 0 : integer;
    }

    function evenRound(x) {
      const i = integerPart(x);
      const remainder = Math.abs(x % 1);
      const sign = MathSign(x);
      if (remainder === 0.5) {
        return i % 2 === 0 ? i : i + sign;
      }
      const r = remainder < 0.5 ? i : i + sign;
      if (r === 0) {
        return 0;
      }
      return r;
    }

    function pow2(exponent) {
      if (exponent < 31) {
        return 1 << exponent;
      }
      if (exponent === 31) {
        return 0x8000_0000;
      }
      if (exponent === 32) {
        return 0x1_0000_0000;
      }
      return Math.pow(2, exponent);
    }

    function modulo(x, y) {
      const r = x % y;
      if (r === 0) {
        return 0;
      }
      return r > 0 ? r : r + y;
    }

    function bigIntModulo(x, y) {
      const r = x % y;
      return r >= 0n ? r : r + y;
    }

    function toNumber(V, options = kEmptyObject) {
      if (typeof V === 'bigint') {
        throw makeException(
          'is a BigInt and cannot be converted to a number.',
          options);
      }
      if (typeof V === 'symbol') {
        throw makeException(
          'is a Symbol and cannot be converted to a number.',
          options);
      }

      return +V;
    }

    function toString(V, options = kEmptyObject) {
      if (typeof V === 'symbol') {
        throw makeException(
          'is a Symbol and cannot be converted to a string.',
          options);
      }

      return String(V);
    }

    function convertToInt(
      V,
      bitLength,
      signedness = 'unsigned',
      options = kEmptyObject,
    ) {
      const signed = signedness === 'signed';
      let upperBound;
      let lowerBound;

      if (bitLength === 64) {
        upperBound = NumberMAX_SAFE_INTEGER;
        lowerBound = signed ? NumberMIN_SAFE_INTEGER : 0;
      } else if (!signed) {
        lowerBound = 0;
        if (bitLength === 8) {
          upperBound = 0xff;
        } else if (bitLength === 16) {
          upperBound = 0xffff;
        } else if (bitLength === 32) {
          upperBound = 0xffff_ffff;
        } else {
          upperBound = pow2(bitLength) - 1;
        }
      } else if (bitLength === 8) {
        lowerBound = -0x80;
        upperBound = 0x7f;
      } else if (bitLength === 16) {
        lowerBound = -0x8000;
        upperBound = 0x7fff;
      } else if (bitLength === 32) {
        lowerBound = -0x8000_0000;
        upperBound = 0x7fff_ffff;
      } else {
        lowerBound = -pow2(bitLength - 1);
        upperBound = pow2(bitLength - 1) - 1;
      }

      let x;
      if (typeof V === 'number') {
        if (V >= lowerBound && V <= upperBound) {
          const integer = Math.trunc(V);
          if (integer === V) {
            return V === 0 ? 0 : V;
          }
          if (options !== kEmptyObject && options.clamp) {
            return evenRound(V);
          }
          return integer === 0 ? 0 : integer;
        }
        if (options !== kEmptyObject && options.enforceRange) {
          if (!Number.isFinite(V)) {
            throw makeException(
              'is not a finite number.',
              options);
          }

          const integer = integerPart(V);
          if (integer < lowerBound || integer > upperBound) {
            throw makeException(
              `is outside the expected range of ${lowerBound} to ${upperBound}.`,
              makeOptions(options, options.context, 'ERR_OUT_OF_RANGE'));
          }

          return integer;
        }
        if (options !== kEmptyObject && options.clamp && !Number.isNaN(V)) {
          if (V <= lowerBound) {
            return lowerBound === 0 ? 0 : lowerBound;
          }
          if (V >= upperBound) {
            return upperBound === 0 ? 0 : upperBound;
          }
        }
        x = V;
      } else {
        x = toNumber(V, options);
      }
      if (x === 0) {
        x = 0;
      }

      if (options.enforceRange) {
        if (!Number.isFinite(x)) {
          throw makeException(
            'is not a finite number.',
            options);
        }

        x = integerPart(x);

        if (x < lowerBound || x > upperBound) {
          throw makeException(
            `is outside the expected range of ${lowerBound} to ${upperBound}.`,
            makeOptions(options, options.context, 'ERR_OUT_OF_RANGE'));
        }

        return x;
      }

      if (options.clamp && !Number.isNaN(x)) {
        x = Math.min(Math.max(x, lowerBound), upperBound);
        return evenRound(x);
      }

      if (!Number.isFinite(x) || x === 0) {
        return 0;
      }

      x = integerPart(x);

      if (x >= lowerBound && x <= upperBound) {
        return x;
      }

      if (bitLength === 64) {
        let xBigInt = BigInt(x);
        xBigInt = bigIntModulo(xBigInt, BIGINT_2_64);

        if (signed && xBigInt >= BIGINT_2_63) {
          return Number(xBigInt - BIGINT_2_64);
        }

        return Number(xBigInt);
      }

      if (bitLength === 8) {
        return signed ? (x << 24) >> 24 : x & 0xff;
      }
      if (bitLength === 16) {
        return signed ? (x << 16) >> 16 : x & 0xffff;
      }
      if (bitLength === 32) {
        return signed ? x | 0 : x >>> 0;
      }

      const twoToTheBitLength = pow2(bitLength);
      x = modulo(x, twoToTheBitLength);

      if (signed && x >= pow2(bitLength - 1)) {
        return x - twoToTheBitLength;
      }

      return x;
    }

    function createIntegerConverter(bitLength, signedness = 'unsigned') {
      return (V, options = kEmptyObject) => {
        return convertToInt(V, bitLength, signedness, options);
      };
    }

    converters.boolean = (V) => {
      return !!V;
    };

    converters.object = (V, options = kEmptyObject) => {
      if (type(V) !== 'Object') {
        throw makeException(
          'is not an object.',
          options,
        );
      }
      return V;
    };

    converters.octet = createIntegerConverter(8);

    converters['unsigned short'] = createIntegerConverter(16);

    converters['unsigned long'] = createIntegerConverter(32);

    converters['long long'] = createIntegerConverter(64, 'signed');

    converters.DOMString = function DOMString(V, options = kEmptyObject) {
      return toString(V, options);
    };

    converters.USVString = function USVString(V, options = kEmptyObject) {
      return converters.DOMString(V, options).toWellFormed();
    };

    function requiredArguments(length, required, options = kEmptyObject) {
      if (length < required) {
        throw makeException(
          `${required} argument${
            required === 1 ? '' : 's'
          } required, but only ${length} present.`,
          makeOptions(options, '', 'ERR_MISSING_ARGS'));
      }
    }

    function createEnumConverter(name, values) {
      const E = new SafeSet(new SafeArrayIterator(values));

      return function(V, options = kEmptyObject) {
        const S = toString(V, options);

        if (!E.has(S)) {
          throw makeException(
            `'${S}' is not a valid enum value of type ${name}.`,
            makeOptions(options, options.context, 'ERR_INVALID_ARG_VALUE'));
        }

        return S;
      };
    }

    function dictionaryMemberContext(key, options) {
      return options.context ? `${key} in ${options.context}` : key;
    }

    function sequenceElementContext(index, options) {
      return `${options.context ?? 'Value'}[${index}]`;
    }

    function missingDictionaryMemberMessage(dictionaryName, key) {
      return `cannot be converted to '${dictionaryName}' because ` +
        `'${key}' is required in '${dictionaryName}'.`;
    }

    function createDictionaryConverter(
      dictionaryName,
      members,
    ) {
      const compareMembers = (a, b) => {
        if (a.key === b.key) {
          return 0;
        }
        return a.key < b.key ? -1 : 1;
      };

      const dictionaries = Array.isArray(members[0]) ? members : [members];
      const sortedMembers = [];

      function ownMember(member, key) {
        return ObjectPrototypeHasOwnProperty(member, key) ? member[key] : undefined;
      }

      let anyMissingMemberHandling = false;

      for (let i = 0; i < dictionaries.length; i++) {
        const sortedDictionary = dictionaries[i].toSorted(compareMembers);
        for (let j = 0; j < sortedDictionary.length; j++) {
          const member = sortedDictionary[j];
          const defaultValue = ownMember(member, 'defaultValue');
          const required = ownMember(member, 'required');
          if (typeof defaultValue === 'function' || required) {
            anyMissingMemberHandling = true;
          }
          setOwnProperty(sortedMembers, sortedMembers.length, {
            key: ownMember(member, 'key'),
            converter: ownMember(member, 'converter'),
            defaultValue,
            required,
            validator: ownMember(member, 'validator'),
          });
        }
      }

      const hasMissingMemberHandling = anyMissingMemberHandling;

      return function(jsDict, options = kEmptyObject) {
        if (jsDict != null && type(jsDict) !== 'Object') {
          throw makeException(
            'cannot be converted to a dictionary',
            options,
          );
        }

        const idlDict = { __proto__: null };
        if (jsDict == null && !hasMissingMemberHandling) return idlDict;

        for (let i = 0; i < sortedMembers.length; i++) {
          const member = sortedMembers[i];
          const key = member.key;
          const jsMemberValue = jsDict == null ? undefined : jsDict[key];

          if (jsMemberValue !== undefined) {
            const converter = member.converter;
            const idlMemberValue = converter(
              jsMemberValue,
              makeOptions(options, dictionaryMemberContext(key, options)),
            );
            member.validator?.(idlMemberValue, jsDict);
            idlDict[key] = idlMemberValue;
          } else if (hasMissingMemberHandling) {
            if (typeof member.defaultValue === 'function') {
              idlDict[key] = member.defaultValue();
            } else if (member.required) {
              throw makeException(
                missingDictionaryMemberMessage(dictionaryName, key),
                makeOptions(options, options.context, 'ERR_MISSING_OPTION'));
            }
          }
        }

        return idlDict;
      };
    }

    function createSequenceConverter(converter) {
      return function(V, options = kEmptyObject, method = undefined) {
        if (type(V) !== 'Object') {
          throw makeException(
            'cannot be converted to sequence.',
            options);
        }

        if (method === undefined) {
          method = V[SymbolIterator];
        }
        if (typeof method !== 'function') {
          throw makeException(
            'cannot be converted to sequence.',
            options);
        }

        const iterator = FunctionPrototypeCall(method, V);
        if (type(iterator) !== 'Object') {
          throw makeException(
            'cannot be converted to sequence.',
            options);
        }
        const nextMethod = iterator.next;
        if (typeof nextMethod !== 'function') {
          throw makeException(
            'cannot be converted to sequence.',
            options);
        }

        const idlSequence = [];
        while (true) {
          const next = FunctionPrototypeCall(nextMethod, iterator);
          if (type(next) !== 'Object') {
            throw makeException(
              'cannot be converted to sequence.',
              options);
          }
          if (next.done) {
            break;
          }
          const idlValue = converter(
            next.value,
            makeOptions(options, sequenceElementContext(idlSequence.length, options)),
          );
          idlSequence.push(idlValue);
        }
        return idlSequence;
      };
    }

    function createInterfaceConverter(name, brandCheck) {
      return (V, options = kEmptyObject) => {
        if (brandCheck(V)) {
          return V;
        }
        throw makeException(
          `is not of type ${name}.`,
          options);
      };
    }

    function getViewedArrayBuffer(V) {
      return isTypedArray(V) ?
        V.buffer : DataViewPrototypeGetBuffer(V);
    }

    converters.ArrayBufferView = (V, options = kEmptyObject) => {
      if (!ArrayBuffer.isView(V)) {
        throw makeException('is not an ArrayBufferView.', options);
      }
      validateBufferSourceBacking(getViewedArrayBuffer(V), options);
      return V;
    };

    function validateBufferSourceBacking(buffer, options) {
      let resizable;
      try {
        resizable = ArrayBufferPrototypeGetResizable(buffer);
      } catch {
        if (!options.allowShared) {
          throw makeException(
            'is a view on a SharedArrayBuffer, which is not allowed.',
            options);
        }
        validateAllowGrowableSharedArrayBuffer(buffer, options);
        return;
      }

      validateAllowResizableArrayBuffer(resizable, options);
    }

    function validateAllowGrowableSharedArrayBuffer(buffer, options) {
      if (!options.allowResizable &&
          FunctionPrototypeCall(getSharedArrayBufferGrowable, buffer)) {
        throw makeException(
          'is backed by a growable SharedArrayBuffer, which is not allowed.',
          options);
      }
    }

    function validateAllowResizableArrayBuffer(resizable, options) {
      if (resizable && !options.allowResizable) {
        throw makeException(
          'is backed by a resizable ArrayBuffer, which is not allowed.',
          options);
      }
    }

    converters.Uint8Array = (V, options = kEmptyObject) => {
      if (!ArrayBuffer.isView(V) ||
        TypedArrayPrototypeGetSymbolToStringTag(V) !== 'Uint8Array') {
        throw makeException(
          'is not an Uint8Array object.',
          options);
      }
      validateBufferSourceBacking(V.buffer, options);

      return V;
    };

    converters.BufferSource = (V, options = kEmptyObject) => {
      if (ArrayBuffer.isView(V)) {
        const buffer = getViewedArrayBuffer(V);
        let resizable;
        try {
          resizable = ArrayBufferPrototypeGetResizable(buffer);
        } catch {
          throw makeException(
            'is a view on a SharedArrayBuffer, which is not allowed.',
            options);
        }
        if (resizable && !options.allowResizable) {
          throw makeException(
            'is backed by a resizable ArrayBuffer, which is not allowed.',
            options);
        }
        return V;
      }

      let resizable;
      try {
        resizable = ArrayBufferPrototypeGetResizable(V);
      } catch {
        throw makeException(
          'is not instance of ArrayBuffer, Buffer, TypedArray, or DataView.',
          options);
      }

      if (resizable && !options.allowResizable) {
        throw makeException(
          'is backed by a resizable ArrayBuffer, which is not allowed.',
          options);
      }

      return V;
    };

    converters.AllowSharedBufferSource = (V, options = kEmptyObject) => {
      if (ArrayBuffer.isView(V)) {
        const buffer = getViewedArrayBuffer(V);
        let resizable;
        try {
          resizable = ArrayBufferPrototypeGetResizable(buffer);
        } catch {
          validateAllowGrowableSharedArrayBuffer(buffer, options);
          return V;
        }
        validateAllowResizableArrayBuffer(resizable, options);
        return V;
      }

      let resizable;
      try {
        resizable = ArrayBufferPrototypeGetResizable(V);
      } catch {
        if (isSharedArrayBuffer(V)) {
          validateAllowGrowableSharedArrayBuffer(V, options);
          return V;
        }
        throw makeException(
          'is not instance of ArrayBuffer, SharedArrayBuffer, Buffer, ' +
          'TypedArray, or DataView.',
          options);
      }

      validateAllowResizableArrayBuffer(resizable, options);
      return V;
    };

    converters['sequence<DOMString>'] =
      createSequenceConverter(converters.DOMString);

    converters['sequence<object>'] =
      createSequenceConverter(converters.object);

    converters.StructuredSerializeOptions = createDictionaryConverter(
      'StructuredSerializeOptions',
      [
        {
          key: 'transfer',
          converter: converters['sequence<object>'],
          defaultValue: () => [],
        },
      ],
    );

    module.exports = {
      converters,
      convertToInt,
      createDictionaryConverter,
      createEnumConverter,
      createInterfaceConverter,
      createSequenceConverter,
      requiredArguments,
      type,
    };
  },
  "internal/assert": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    let error;
    function lazyError() {
      return error ??= require('internal/errors').codes.ERR_INTERNAL_ASSERTION;
    }

    function assert(value, message) {
      if (!value) {
        const ERR_INTERNAL_ASSERTION = lazyError();
        throw new ERR_INTERNAL_ASSERTION(message);
      }
    }

    function fail(message) {
      const ERR_INTERNAL_ASSERTION = lazyError();
      throw new ERR_INTERNAL_ASSERTION(message);
    }

    assert.fail = fail;

    module.exports = assert;
  },
  "internal/constants": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const isWindows = process.platform === 'win32';

    module.exports = {
      CHAR_UPPERCASE_A: 65, /* A */
      CHAR_LOWERCASE_A: 97, /* a */
      CHAR_UPPERCASE_Z: 90, /* Z */
      CHAR_LOWERCASE_Z: 122, /* z */
      CHAR_UPPERCASE_C: 67, /* C */
      CHAR_UPPERCASE_B: 66, /* B */
      CHAR_LOWERCASE_B: 98, /* b */
      CHAR_UPPERCASE_E: 69, /* E */
      CHAR_LOWERCASE_E: 101, /* e */
      CHAR_LOWERCASE_N: 110, /* n */

      CHAR_DOT: 46, /* . */
      CHAR_FORWARD_SLASH: 47, /* / */
      CHAR_BACKWARD_SLASH: 92, /* \ */
      CHAR_VERTICAL_LINE: 124, /* | */
      CHAR_COLON: 58, /* : */
      CHAR_QUESTION_MARK: 63, /* ? */
      CHAR_UNDERSCORE: 95, /* _ */
      CHAR_LINE_FEED: 10, /* \n */
      CHAR_CARRIAGE_RETURN: 13, /* \r */
      CHAR_TAB: 9, /* \t */
      CHAR_FORM_FEED: 12, /* \f */
      CHAR_EXCLAMATION_MARK: 33, /* ! */
      CHAR_HASH: 35, /* # */
      CHAR_SPACE: 32, /*   */
      CHAR_NO_BREAK_SPACE: 160, /* \u00A0 */
      CHAR_ZERO_WIDTH_NOBREAK_SPACE: 65279, /* \uFEFF */
      CHAR_LEFT_SQUARE_BRACKET: 91, /* [ */
      CHAR_RIGHT_SQUARE_BRACKET: 93, /* ] */
      CHAR_LEFT_ANGLE_BRACKET: 60, /* < */
      CHAR_RIGHT_ANGLE_BRACKET: 62, /* > */
      CHAR_LEFT_CURLY_BRACKET: 123, /* { */
      CHAR_RIGHT_CURLY_BRACKET: 125, /* } */
      CHAR_HYPHEN_MINUS: 45, /* - */
      CHAR_PLUS: 43, /* + */
      CHAR_DOUBLE_QUOTE: 34, /* " */
      CHAR_SINGLE_QUOTE: 39, /* ' */
      CHAR_PERCENT: 37, /* % */
      CHAR_SEMICOLON: 59, /* ; */
      CHAR_CIRCUMFLEX_ACCENT: 94, /* ^ */
      CHAR_GRAVE_ACCENT: 96, /* ` */
      CHAR_AT: 64, /* @ */
      CHAR_AMPERSAND: 38, /* & */
      CHAR_EQUAL: 61, /* = */

      CHAR_0: 48, /* 0 */
      CHAR_9: 57, /* 9 */

      EOL: isWindows ? '\r\n' : '\n',
    };
  },
  "internal/tty": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeSome,
      ObjectEntries,
      ObjectPrototypeHasOwnProperty: hasOwn,
      RegExpPrototypeExec,
      SafeMap,
      StringPrototypeSplit,
      StringPrototypeToLowerCase,
    } = primordials;

    const { validateInteger } = require('internal/validators');

    let OSRelease;

    const COLORS_2 = 1;
    const COLORS_16 = 4;
    const COLORS_256 = 8;
    const COLORS_16m = 24;

    const TERM_ENVS = {
      'eterm': COLORS_16,
      'cons25': COLORS_16,
      'console': COLORS_16,
      'cygwin': COLORS_16,
      'dtterm': COLORS_16,
      'gnome': COLORS_16,
      'hurd': COLORS_16,
      'jfbterm': COLORS_16,
      'konsole': COLORS_16,
      'kterm': COLORS_16,
      'mlterm': COLORS_16,
      'mosh': COLORS_16m,
      'putty': COLORS_16,
      'st': COLORS_16,

      'rxvt-unicode-24bit': COLORS_16m,

      'terminator': COLORS_16m,
      'xterm-kitty': COLORS_16m,
    };

    const CI_ENVS_MAP = new SafeMap(ObjectEntries({
      APPVEYOR: COLORS_256,
      BUILDKITE: COLORS_256,
      CIRCLECI: COLORS_16m,
      DRONE: COLORS_256,
      GITEA_ACTIONS: COLORS_16m,
      GITHUB_ACTIONS: COLORS_16m,
      GITLAB_CI: COLORS_256,
      TRAVIS: COLORS_256,
    }));

    const TERM_ENVS_REG_EXP = [
      /ansi/,
      /color/,
      /linux/,
      /direct/,
      /^con[0-9]*x[0-9]/,
      /^rxvt/,
      /^screen/,
      /^xterm/,
      /^vt100/,
      /^vt220/,
    ];

    let warned = false;
    function warnOnDeactivatedColors(env) {
      if (warned)
        return;
      let name = '';
      if (env.NODE_DISABLE_COLORS !== undefined && env.NODE_DISABLE_COLORS !== '')
        name = 'NODE_DISABLE_COLORS';
      if (env.NO_COLOR !== undefined && env.NO_COLOR !== '') {
        if (name !== '') {
          name += "' and '";
        }
        name += 'NO_COLOR';
      }

      if (name !== '') {
        process.emitWarning(
          `The '${name}' env is ignored due to the 'FORCE_COLOR' env being set.`,
          'Warning',
        );
        warned = true;
      }
    }

    function getColorDepth(env = process.env) {

      if (env.FORCE_COLOR !== undefined) {
        switch (env.FORCE_COLOR) {
          case '':
          case '1':
          case 'true':
            warnOnDeactivatedColors(env);
            return COLORS_16;
          case '2':
            warnOnDeactivatedColors(env);
            return COLORS_256;
          case '3':
            warnOnDeactivatedColors(env);
            return COLORS_16m;
          default:
            return COLORS_2;
        }
      }

      if ((env.NODE_DISABLE_COLORS !== undefined && env.NODE_DISABLE_COLORS !== '') ||

          (env.NO_COLOR !== undefined && env.NO_COLOR !== '') ||

          env.TERM === 'dumb') {
        return COLORS_2;
      }

      if (process.platform === 'win32') {

        if (OSRelease === undefined) {
          const { release } = require('os');
          OSRelease = StringPrototypeSplit(release(), '.', 3);
        }

        if (+OSRelease[0] >= 10) {
          const build = +OSRelease[2];
          if (build >= 14931)
            return COLORS_16m;
          if (build >= 10586)
            return COLORS_256;
        }

        return COLORS_16;
      }

      if (env.TMUX) {
        return COLORS_16m;
      }

      if (hasOwn(env, 'TF_BUILD') && hasOwn(env, 'AGENT_NAME')) {
        return COLORS_16;
      }

      if (hasOwn(env, 'CI')) {
        for (const { 0: envName, 1: colors } of CI_ENVS_MAP) {
          if (hasOwn(env, envName)) {
            return colors;
          }
        }
        if (env.CI_NAME === 'codeship') {
          return COLORS_256;
        }
        return COLORS_2;
      }

      if ('TEAMCITY_VERSION' in env) {
        return RegExpPrototypeExec(/^(9\.(0*[1-9]\d*)\.|\d{2,}\.)/, env.TEAMCITY_VERSION) !== null ?
          COLORS_16 : COLORS_2;
      }

      switch (env.TERM_PROGRAM) {
        case 'iTerm.app':
          if (!env.TERM_PROGRAM_VERSION ||
            RegExpPrototypeExec(/^[0-2]\./, env.TERM_PROGRAM_VERSION) !== null
          ) {
            return COLORS_256;
          }
          return COLORS_16m;
        case 'HyperTerm':
        case 'MacTerm':
          return COLORS_16m;
        case 'Apple_Terminal':
          return COLORS_256;
      }

      if (env.COLORTERM === 'truecolor' || env.COLORTERM === '24bit') {
        return COLORS_16m;
      }

      if (env.TERM) {
        if (RegExpPrototypeExec(/truecolor/, env.TERM) !== null) {
          return COLORS_16m;
        }

        if (RegExpPrototypeExec(/^xterm-256/, env.TERM) !== null) {
          return COLORS_256;
        }

        const termEnv = StringPrototypeToLowerCase(env.TERM);

        if (TERM_ENVS[termEnv]) {
          return TERM_ENVS[termEnv];
        }
        if (ArrayPrototypeSome(TERM_ENVS_REG_EXP,
                               (term) => RegExpPrototypeExec(term, termEnv) !== null)) {
          return COLORS_16;
        }
      }

      if (env.COLORTERM) {
        return COLORS_16;
      }
      return COLORS_2;
    }

    function hasColors(count, env) {
      if (env === undefined &&
          (count === undefined || (typeof count === 'object' && count !== null))) {
        env = count;
        count = 16;
      } else {
        validateInteger(count, 'count', 2);
      }

      return count <= 2 ** getColorDepth(env);
    }

    module.exports = {
      getColorDepth,
      hasColors,
    };
  },
  "internal/util/colors": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    let internalTTy;
    function lazyInternalTTY() {
      internalTTy ??= require('internal/tty');
      return internalTTy;
    }

    module.exports = {
      blue: '',
      green: '',
      white: '',
      red: '',
      gray: '',
      clear: '',
      reset: '',
      hasColors: false,
      shouldColorize(stream) {
        if (process.env.FORCE_COLOR !== undefined) {
          return lazyInternalTTY().getColorDepth() > 2;
        }
        return stream?.isTTY && (
          typeof stream.getColorDepth === 'function' ?
            stream.getColorDepth() > 2 : true);
      },
      refresh() {
        if (module.exports.shouldColorize(process.stderr)) {
          module.exports.blue = '\u001b[34m';
          module.exports.green = '\u001b[32m';
          module.exports.white = '\u001b[39m';
          module.exports.yellow = '\u001b[33m';
          module.exports.red = '\u001b[31m';
          module.exports.gray = '\u001b[90m';
          module.exports.clear = '\u001bc';
          module.exports.reset = '\u001b[0m';
          module.exports.hasColors = true;
        } else {
          module.exports.blue = '';
          module.exports.green = '';
          module.exports.white = '';
          module.exports.yellow = '';
          module.exports.red = '';
          module.exports.gray = '';
          module.exports.clear = '';
          module.exports.reset = '';
          module.exports.hasColors = false;
        }
      },
    };

    module.exports.refresh();
  },
  "internal/util/debuglog": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      MathFloor,
      Number,
      NumberPrototypeToFixed,
      ObjectDefineProperty,
      RegExp,
      RegExpPrototypeExec,
      SafeArrayIterator,
      SafeMap,
      StringPrototypePadStart,
      StringPrototypeSplit,
      StringPrototypeToLowerCase,
      StringPrototypeToUpperCase,
    } = primordials;
    const { inspect, format, formatWithOptions } = require('internal/util/inspect');
    const {
      categoryEnabledChecker,
      trace,
      nodeTraceEventCategory,
      kAsyncBegin,
      kAsyncEnd,
      kTraceInstant,
    } = require('internal/trace_events');

    let debugImpls;
    let testEnabled;

    function initializeDebugEnv(debugEnv) {
      debugImpls = { __proto__: null };
      if (debugEnv) {
        debugEnv = debugEnv.replace(/[|\\{}()[\]^$+?.]/g, '\\$&')
          .replaceAll('*', '.*')
          .replaceAll(',', '$|^');
        const debugEnvRegex = new RegExp(`^${debugEnv}$`, 'i');
        testEnabled = (str) => debugEnvRegex.exec(str) !== null;
      } else {
        testEnabled = () => false;
      }
    }

    function emitWarningIfNeeded(set) {
      if ('HTTP' === set || 'HTTP2' === set) {
        process.emitWarning('Setting the NODE_DEBUG environment variable ' +
          'to \'' + set.toLowerCase() + '\' can expose sensitive ' +
          'data (such as passwords, tokens and authentication headers) ' +
          'in the resulting log.');
      }
    }

    const noop = () => {};

    let utilColors;
    function lazyUtilColors() {
      utilColors ??= require('internal/util/colors');
      return utilColors;
    }

    function debuglogImpl(enabled, set) {
      if (debugImpls[set] === undefined) {
        if (enabled) {
          const pid = process.pid;
          emitWarningIfNeeded(set);
          debugImpls[set] = function debug(...args) {
            const colors = lazyUtilColors().shouldColorize(process.stderr);
            const msg = formatWithOptions({ colors }, ...args);
            const coloredPID = inspect(pid, { colors });
            process.stderr.write(format('%s %s: %s\n', set, coloredPID, msg));
          };
        } else {
          debugImpls[set] = noop;
        }
      }
      return debugImpls[set];
    }

    function debuglog(set, cb) {
      function init() {
        set = set.toUpperCase();
        enabled = testEnabled(set);
      }
      let debug = (...args) => {
        init();
        debug = debuglogImpl(enabled, set);
        if (typeof cb === 'function') {
          Object.defineProperty(debug, 'enabled', {
            __proto__: null,
            get() {
              return enabled;
            },
            configurable: true,
            enumerable: true,
          });
          cb(debug);
        }
        switch (args.length) {
          case 1: return debug(args[0]);
          case 2: return debug(args[0], args[1]);
          default: return debug(...new SafeArrayIterator(args));
        }
      };
      let enabled;
      let test = () => {
        init();
        test = () => enabled;
        return enabled;
      };
      const logger = (...args) => {
        if (enabled === false) return;
        switch (args.length) {
          case 1: return debug(args[0]);
          case 2: return debug(args[0], args[1]);
          default: return debug(...new SafeArrayIterator(args));
        }
      };
      Object.defineProperty(logger, 'enabled', {
        __proto__: null,
        get() {
          return test();
        },
        configurable: true,
        enumerable: true,
      });
      return logger;
    }

    function pad(value) {
      return `${value}`.padStart(2, '0');
    }

    const kNone = 1 << 0;
    const kSkipLog = 1 << 1;
    const kSkipTrace = 1 << 2;
    const kShouldSkipAll = kSkipLog | kSkipTrace;

    const kSecond = 1000;
    const kMinute = 60 * kSecond;
    const kHour = 60 * kMinute;

    function formatTime(ms) {
      let hours = 0;
      let minutes = 0;
      let seconds = 0;

      if (ms >= kSecond) {
        if (ms >= kMinute) {
          if (ms >= kHour) {
            hours = Math.floor(ms / kHour);
            ms = ms % kHour;
          }
          minutes = Math.floor(ms / kMinute);
          ms = ms % kMinute;
        }
        seconds = ms / kSecond;
      }

      if (hours !== 0 || minutes !== 0) {
        ({ 0: seconds, 1: ms } = seconds.toFixed(3).split('.', 2));
        const res = hours !== 0 ? `${hours}:${pad(minutes)}` : minutes;
        return `${res}:${pad(seconds)}.${ms} (${hours !== 0 ? 'h:m' : ''}m:ss.mmm)`;
      }

      if (seconds !== 0) {
        return `${seconds.toFixed(3)}s`;
      }

      return `${Number(ms.toFixed(3))}ms`;
    }

    function safeTraceLabel(label) {
      return label.replaceAll('\\', '\\\\').replaceAll('"', '\\"');
    }

    function timeLogImpl(timesStore, implementation, logImp, label, args) {
      const time = timesStore.get(label);
      if (time === undefined) {
        process.emitWarning(`No such label '${label}' for ${implementation}`);
        return;
      }

      const duration = process.hrtime(time);
      const ms = duration[0] * 1000 + duration[1] / 1e6;

      const formatted = formatTime(ms);

      if (args === undefined) {
        logImp(label, formatted);
      } else {
        logImp(label, formatted, args);
      }
    }

    function time(timesStore, traceCategory, implementation, timerFlags, logLabel = 'default', traceLabel = undefined) {
      logLabel = `${logLabel}`;

      if (traceLabel !== undefined) {
        traceLabel = `${traceLabel}`;
      } else {
        traceLabel = logLabel;
      }

      if (timesStore.has(logLabel)) {
        process.emitWarning(`Label '${logLabel}' already exists for ${implementation}`);
        return;
      }

      if ((timerFlags & kSkipTrace) === 0) {
        traceLabel = safeTraceLabel(traceLabel);
        trace(kAsyncBegin, traceCategory, traceLabel, 0);
      }

      timesStore.set(logLabel, process.hrtime());
    }

    function timeEnd(
      timesStore,
      traceCategory,
      implementation,
      timerFlags,
      logImpl,
      logLabel = 'default',
      traceLabel = undefined,
    ) {
      logLabel = `${logLabel}`;

      if (traceLabel !== undefined) {
        traceLabel = `${traceLabel}`;
      } else {
        traceLabel = logLabel;
      }

      if ((timerFlags & kSkipLog) === 0) {
        timeLogImpl(timesStore, implementation, logImpl, logLabel);
      }

      if ((timerFlags & kSkipTrace) === 0) {
        traceLabel = safeTraceLabel(traceLabel);
        trace(kAsyncEnd, traceCategory, traceLabel, 0);
      }

      timesStore.delete(logLabel);
    }

    function timeLog(
      timesStore,
      traceCategory,
      implementation,
      timerFlags,
      logImpl,
      logLabel = 'default',
      traceLabel = undefined,
      args,
    ) {
      logLabel = `${logLabel}`;

      if (traceLabel !== undefined) {
        traceLabel = `${traceLabel}`;
      } else {
        traceLabel = logLabel;
      }

      if ((timerFlags & kSkipLog) === 0) {
        timeLogImpl(timesStore, implementation, logImpl, logLabel, args);
      }

      if ((timerFlags & kSkipTrace) === 0) {
        traceLabel = safeTraceLabel(traceLabel);
        trace(kTraceInstant, traceCategory, traceLabel, 0);
      }
    }

    let tracesStores;

    function debugWithTimer(set, cb) {
      set = set.toUpperCase();

      if (tracesStores === undefined) {
        tracesStores = { __proto__: null };
      }

        function logImpl(label, timeFormatted, args) {
        const pid = process.pid;
        const colors = { colors: lazyUtilColors().shouldColorize(process.stderr) };
        const coloredPID = inspect(pid, colors);

        if (args === undefined)
          process.stderr.write(format('%s %s %s: %s\n', set, coloredPID, label, timeFormatted));
        else
          process.stderr.write(
            format(
              '%s %s %s: %s\n',
              set,
              coloredPID,
              label,
              timeFormatted,
              ...new SafeArrayIterator(args),
            ),
          );
      }

      const traceCategory = nodeTraceEventCategory(`node.${set.toLowerCase()}`);
      let traceCategoryEnabled;
      let debugLogCategoryEnabled = false;
      let timerFlags = kNone;

      function ensureTimerFlagsAreUpdated() {
        timerFlags &= ~kSkipTrace;

        if (!traceCategoryEnabled()) {
          timerFlags |= kSkipTrace;
        }
      }

        function internalStartTimer(logLabel, traceLabel) {
        ensureTimerFlagsAreUpdated();

        if ((timerFlags & kShouldSkipAll) === kShouldSkipAll) {
          return;
        }

        time(
          tracesStores[set],
          traceCategory,
          'debuglog.time',
          timerFlags,
          logLabel,
          traceLabel,
        );
      }

        function internalEndTimer(logLabel, traceLabel) {
        ensureTimerFlagsAreUpdated();

        if ((timerFlags & kShouldSkipAll) === kShouldSkipAll) {
          return;
        }

        timeEnd(
          tracesStores[set],
          traceCategory,
          'debuglog.timeEnd',
          timerFlags,
          logImpl,
          logLabel,
          traceLabel,
        );
      }

        function internalLogTimer(logLabel, traceLabel, args) {
        ensureTimerFlagsAreUpdated();

        if ((timerFlags & kShouldSkipAll) === kShouldSkipAll) {
          return;
        }

        timeLog(
          tracesStores[set],
          traceCategory,
          'debuglog.timeLog',
          timerFlags,
          logImpl,
          logLabel,
          traceLabel,
          args,
        );
      }

      function init() {
        if (tracesStores[set] === undefined) {
          tracesStores[set] = new SafeMap();
        }
        emitWarningIfNeeded(set);
        debugLogCategoryEnabled = testEnabled(set);
        traceCategoryEnabled = categoryEnabledChecker(traceCategory);

        timerFlags = kNone;

        if (!debugLogCategoryEnabled) {
          timerFlags |= kSkipLog;
        }

        if (!traceCategoryEnabled()) {
          timerFlags |= kSkipTrace;
        }

        cb(internalStartTimer, internalEndTimer, internalLogTimer);
      }

        const startTimer = (logLabel, traceLabel) => {
        init();

        if ((timerFlags & kShouldSkipAll) !== kShouldSkipAll)
          internalStartTimer(logLabel, traceLabel);
      };

        const endTimer = (logLabel, traceLabel) => {
        init();

        if ((timerFlags & kShouldSkipAll) !== kShouldSkipAll)
          internalEndTimer(logLabel, traceLabel);
      };

        const logTimer = (logLabel, traceLabel, args) => {
        init();

        if ((timerFlags & kShouldSkipAll) !== kShouldSkipAll)
          internalLogTimer(logLabel, traceLabel, args);
      };

      return {
        startTimer,
        endTimer,
        logTimer,
      };
    }

    module.exports = {
      kNone,
      kSkipLog,
      kSkipTrace,
      formatTime,
      time,
      timeEnd,
      timeLog,
      debuglog,
      debugWithTimer,
      initializeDebugEnv,
    };
  },
};

const loaded = new Map();

// returns a module this file holds, looked up by its node name
function own(name) {
  if (loaded.has(name)) return loaded.get(name).exports;
  if (Object.hasOwn(shims, name)) {
    const made = { exports: shims[name]() };
    loaded.set(name, made);
    return made.exports;
  }
  if (!Object.hasOwn(files, name)) {
    throw new Error("no module " + name + " in this port");
  }
  // loading process can ask for this same file
  const process = shims.process();
  if (loaded.has(name)) return loaded.get(name).exports;
  const made = { exports: {} };
  loaded.set(name, made);
  files[name](
    made,
    made.exports,
    load,
    process,
    shims.primordials,
    shims.internalBinding,
  );
  shims.afterLoad?.[name]?.(made.exports);
  return made.exports;
}

// lets other ports load the files here, but not the stand-ins, which only
// answer this port's own requires
function shared(name) {
  if (!Object.hasOwn(files, name)) {
    throw new Error("no module " + name + " in this port");
  }
  return own(name);
}

// the files here call this as require. It tries this file's modules first,
// then the fallback
function load(name) {
  if (
    loaded.has(name) ||
    Object.hasOwn(shims, name) ||
    Object.hasOwn(files, name) ||
    shims.fallback === undefined
  ) {
    return own(name);
  }
  return shims.fallback(name);
}

// runs files taken from node. A file's requires are answered from `standIns`,
// then `files`, then the public modules the port's own `require` reaches, then
// whatever other ports hold
function port(require, files, standIns = {}) {
  const loaded = new Map();

  function own(name) {
    if (loaded.has(name)) return loaded.get(name).exports;
    if (Object.hasOwn(standIns, name)) {
      const made = { exports: undefined };
      made.exports = standIns[name](name);
      loaded.set(name, made);
      return made.exports;
    }
    if (!Object.hasOwn(files, name)) {
      throw new Error("no module " + name + " in this port");
    }
    const process = processForFiles();
    if (loaded.has(name)) return loaded.get(name).exports;
    const made = { exports: {} };
    loaded.set(name, made);
    try {
      files[name](
        made,
        made.exports,
        load,
        process,
        primordials,
        internalBinding,
      );
    } catch (error) {
      loaded.delete(name);
      throw error;
    }
    return made.exports;
  }

  function shared(name) {
    if (!Object.hasOwn(files, name)) {
      throw new Error("no module " + name + " in this port");
    }
    return own(name);
  }

  function load(name) {
    if (Object.hasOwn(standIns, name) || Object.hasOwn(files, name)) {
      return own(name);
    }
    if (require.reaches(name)) return require(name);
    return loadAnywhere(name);
  }

  addLoader(shared, own);
  return load;
}

// a stand-in for a file that a public module's port holds
function within(require, specifier) {
  return (name) => {
    require(specifier);
    return loadAnywhere(name);
  };
}

// goes on once a native's promise is settled, whatever the script did to
// promises
function whenDone(promise, next, failed) {
  native.whenSettled(promise, next, failed, throwFromJob);
}
function throwFromJob(error) {
  internalBinding("errors").triggerUncaughtException(error, false);
}

function addBinding(name, make) {
  madeBindings.delete(name);
  bindings[name] = make;
}

module.exports = {
  transferable,
  // the classes whose objects c++ would make in node
  hostKinds: [AsyncWrap],
  AsyncWrap,
  asyncHooks,
  makeCallback,
  callInside,
  completeRequest,
  queueMicrotask,
  whenDone,
  load,
  find: loadAnywhere,
  addLoader,
  addBinding,
  port,
  within,
  primordials,
  internalBinding,
  errnoOf,
  process: processForFiles,
};
