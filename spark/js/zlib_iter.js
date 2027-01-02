"use strict";

// node's node:zlib/iter, which is only there with --experimental-stream-iter

const internal = require("spark:internal");
// it drives the same handles
require("node:zlib");

const load = internal.port(require, {
  "internal/streams/iter/transform": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeMap,
      ArrayPrototypePush,
      ArrayPrototypeShift,
      FunctionPrototypeCall,
      MathMax,
      NumberIsNaN,
      ObjectEntries,
      ObjectKeys,
      PromisePrototypeThen,
      PromiseResolve,
      PromiseWithResolvers,
      StringPrototypeStartsWith,
      SymbolAsyncIterator,
      TypedArrayPrototypeFill,
      TypedArrayPrototypeGetByteLength,
      TypedArrayPrototypeSlice,
      Uint32Array,
    } = primordials;

    const { Buffer } = require('buffer');
    const {
      codes: {
        ERR_BROTLI_INVALID_PARAM,
        ERR_INVALID_ARG_TYPE,
        ERR_OUT_OF_RANGE,
        ERR_ZSTD_INVALID_PARAM,
      },
      genericNodeError,
    } = require('internal/errors');
    const { isArrayBufferView, isAnyArrayBuffer } = require('internal/util/types');
    const { kValidatedTransform } = require('internal/streams/iter/types');
    const {
      checkRangesOrGetDefault,
      kValidateObjectAllowArray,
      validateFiniteNumber,
      validateObject,
    } = require('internal/validators');
    const binding = internalBinding('zlib');
    const { markPromiseAsHandled } = internalBinding('util');
    const constants = internalBinding('constants').zlib;

    const {

      DEFLATE, INFLATE, GZIP, GUNZIP,
      BROTLI_ENCODE, BROTLI_DECODE,
      ZSTD_COMPRESS, ZSTD_DECOMPRESS,

      Z_NO_FLUSH, Z_FINISH,

      Z_DEFAULT_WINDOWBITS,
      Z_DEFAULT_STRATEGY,

      BROTLI_OPERATION_PROCESS, BROTLI_OPERATION_FINISH,

      Z_MIN_CHUNK, Z_MIN_WINDOWBITS, Z_MAX_WINDOWBITS,
      Z_MIN_LEVEL, Z_MAX_LEVEL,
      Z_MIN_MEMLEVEL, Z_MAX_MEMLEVEL,
      Z_FIXED,

      ZSTD_e_continue, ZSTD_e_end,
    } = constants;

    const DEFAULT_OUTPUT_SIZE = 64 * 1024;

    const BATCH_HWM = DEFAULT_OUTPUT_SIZE;

    const kEmpty = Buffer.alloc(0);

    function validateChunkSize(options) {
      let chunkSize = options.chunkSize;
      if (!validateFiniteNumber(chunkSize, 'options.chunkSize')) {
        chunkSize = DEFAULT_OUTPUT_SIZE;
      } else if (chunkSize < Z_MIN_CHUNK) {
        throw new ERR_OUT_OF_RANGE('options.chunkSize',
                                   `>= ${Z_MIN_CHUNK}`, chunkSize);
      }
      return chunkSize;
    }

    function validateDictionary(dictionary) {
      if (dictionary === undefined) return undefined;
      if (isArrayBufferView(dictionary)) return dictionary;
      if (isAnyArrayBuffer(dictionary)) return Buffer.from(dictionary);
      throw new ERR_INVALID_ARG_TYPE(
        'options.dictionary',
        ['Buffer', 'TypedArray', 'DataView', 'ArrayBuffer'],
        dictionary);
    }

    function validateParams(params, maxParam, errClass) {
      if (params === undefined) return;
      validateObject(params, 'options.params', kValidateObjectAllowArray);
      const keys = ObjectKeys(params);
      for (let i = 0; i < keys.length; i++) {
        const origKey = keys[i];
        const key = +origKey;
        if (NumberIsNaN(key) || key < 0 || key > maxParam) {
          throw new errClass(origKey);
        }
        const value = params[origKey];
        if (typeof value !== 'number' && typeof value !== 'boolean') {
          throw new ERR_INVALID_ARG_TYPE('options.params[key]', 'number', value);
        }
      }
    }

    const kMaxBrotliParam = MathMax(
      ...ArrayPrototypeMap(
        ObjectEntries(constants),
        ({ 0: key, 1: value }) =>
          (StringPrototypeStartsWith(key, 'BROTLI_PARAM_') ? value : 0),
      ),
    );
    const brotliInitParamsArray = new Uint32Array(kMaxBrotliParam + 1);

    const kMaxZstdCParam = MathMax(
      ...ArrayPrototypeMap(
        ObjectKeys(constants),
        (key) => (StringPrototypeStartsWith(key, 'ZSTD_c_') ? constants[key] : 0),
      ),
    );
    const zstdInitCParamsArray = new Uint32Array(kMaxZstdCParam + 1);

    const kMaxZstdDParam = MathMax(
      ...ArrayPrototypeMap(
        ObjectKeys(constants),
        (key) => (StringPrototypeStartsWith(key, 'ZSTD_d_') ? constants[key] : 0),
      ),
    );
    const zstdInitDParamsArray = new Uint32Array(kMaxZstdDParam + 1);

    function createZlibHandle(mode, options, processCallback, onError) {

      const chunkSize = validateChunkSize(options);
      const windowBits = checkRangesOrGetDefault(
        options.windowBits, 'options.windowBits',
        Z_MIN_WINDOWBITS, Z_MAX_WINDOWBITS, Z_DEFAULT_WINDOWBITS);

      const level = checkRangesOrGetDefault(
        options.level, 'options.level',
        Z_MIN_LEVEL, Z_MAX_LEVEL, 4);

      const memLevel = checkRangesOrGetDefault(
        options.memLevel, 'options.memLevel',
        Z_MIN_MEMLEVEL, Z_MAX_MEMLEVEL, 9);
      const strategy = checkRangesOrGetDefault(
        options.strategy, 'options.strategy',
        Z_DEFAULT_STRATEGY, Z_FIXED, Z_DEFAULT_STRATEGY);
      const dictionary = validateDictionary(options.dictionary);

      const handle = new binding.Zlib(mode);
      const writeState = new Uint32Array(2);

      handle.onerror = onError;
      handle.init(
        windowBits, level, memLevel, strategy,
        writeState, processCallback, dictionary,
      );

      return { __proto__: null, handle, writeState, chunkSize };
    }

    function createBrotliHandle(mode, options, processCallback, onError) {

      const chunkSize = validateChunkSize(options);
      const dictionary = validateDictionary(options.dictionary);
      validateParams(options.params, kMaxBrotliParam, ERR_BROTLI_INVALID_PARAM);

      const handle = mode === BROTLI_ENCODE ?
        new binding.BrotliEncoder(mode) : new binding.BrotliDecoder(mode);
      const writeState = new Uint32Array(2);

      TypedArrayPrototypeFill(brotliInitParamsArray, -1);

      if (mode === BROTLI_ENCODE) {
        brotliInitParamsArray[constants.BROTLI_PARAM_QUALITY] = 6;
        brotliInitParamsArray[constants.BROTLI_PARAM_LGWIN] = 20;
      }
      if (options.params) {

        const params = options.params;
        const keys = ObjectKeys(params);
        for (let i = 0; i < keys.length; i++) {
          const key = +keys[i];
          brotliInitParamsArray[key] = params[keys[i]];
        }
      }

      handle.onerror = onError;
      handle.init(
        brotliInitParamsArray,
        writeState,
        processCallback,
        dictionary,
      );

      return { __proto__: null, handle, writeState, chunkSize };
    }

    function createZstdHandle(mode, options, processCallback, onError) {
      const isCompress = mode === ZSTD_COMPRESS;

      const chunkSize = validateChunkSize(options);
      const dictionary = validateDictionary(options.dictionary);
      const maxParam = isCompress ? kMaxZstdCParam : kMaxZstdDParam;
      validateParams(options.params, maxParam, ERR_ZSTD_INVALID_PARAM);

      const pledgedSrcSize = options.pledgedSrcSize;

      const handle = isCompress ?
        new binding.ZstdCompress() : new binding.ZstdDecompress();
      const writeState = new Uint32Array(2);

      const initArray = isCompress ? zstdInitCParamsArray : zstdInitDParamsArray;
      TypedArrayPrototypeFill(initArray, -1);
      if (options.params) {
        const params = options.params;
        const keys = ObjectKeys(params);
        for (let i = 0; i < keys.length; i++) {
          const key = +keys[i];
          initArray[key] = params[keys[i]];
        }
      }

      handle.onerror = onError;
      handle.init(
        initArray,
        pledgedSrcSize,
        writeState,
        processCallback,
        dictionary,
      );

      return { __proto__: null, handle, writeState, chunkSize };
    }

    function makeZlibTransform(createHandleFn, processFlag, finishFlag) {
      return {
        __proto__: null,
        [kValidatedTransform]: true,
        transform: async function*(source, options) {
          const { signal } = options;

          signal?.throwIfAborted();

          let outBuf;
          let outOffset = 0;
          let chunkSize;
          let pending = [];
          let pendingBytes = 0;

          let resolveWrite, rejectWrite;
          let writeInput, writeFlush;
          let writeInOff, writeAvailIn, writeAvailOutBefore;

          function onWriteComplete() {
            const availOut = writeState[0];
            const availInAfter = writeState[1];
            const have = writeAvailOutBefore - availOut;
            const bufferExhausted = availOut === 0 || outOffset + have >= chunkSize;

            if (have > 0) {
              if (bufferExhausted && outOffset === 0) {

                ArrayPrototypePush(pending, outBuf);
              } else if (bufferExhausted) {

                ArrayPrototypePush(pending,
                                   outBuf.subarray(outOffset, outOffset + have));
              } else {

                ArrayPrototypePush(pending,
                                   TypedArrayPrototypeSlice(outBuf,
                                                            outOffset,
                                                            outOffset + have));
              }
              pendingBytes += have;
              outOffset += have;
            }

            if (bufferExhausted) {
              outBuf = Buffer.allocUnsafe(chunkSize);
              outOffset = 0;
            }

            if (availOut === 0) {

              if (!resolveWrite) return;

              const consumed = writeAvailIn - availInAfter;
              writeInOff += consumed;
              writeAvailIn = availInAfter;
              writeAvailOutBefore = chunkSize - outOffset;

              if (pendingBytes >= BATCH_HWM) {
                const resolve = resolveWrite;
                resolveWrite = undefined;
                rejectWrite = undefined;
                resolve(false);
                return;
              }

              handle.write(writeFlush,
                           writeInput, writeInOff, writeAvailIn,
                           outBuf, outOffset, writeAvailOutBefore);
              return;
            }

            handle.buffer = null;
            const resolve = resolveWrite;
            resolveWrite = undefined;
            rejectWrite = undefined;
            if (resolve) resolve(true);
          }

          function onError(message, errno, code) {
            const error = genericNodeError(message, { __proto__: null, errno, code });
            error.errno = errno;
            error.code = code;
            const reject = rejectWrite;
            resolveWrite = undefined;
            rejectWrite = undefined;
            if (reject) reject(error);
          }

          const result = createHandleFn(onWriteComplete, onError);
          const handle = result.handle;
          const writeState = result.writeState;
          chunkSize = result.chunkSize;
          outBuf = Buffer.allocUnsafe(chunkSize);

          const onAbort = () => {
            const reject = rejectWrite;
            resolveWrite = undefined;
            rejectWrite = undefined;
            if (reject) {
              reject(signal.reason);
            }
          };
          signal.addEventListener('abort', onAbort, { __proto__: null, once: true });

          function continueInputAsync() {
            const { promise, resolve, reject } = PromiseWithResolvers();
            resolveWrite = resolve;
            rejectWrite = reject;
            writeAvailOutBefore = chunkSize - outOffset;

            handle.write(writeFlush,
                         writeInput, writeInOff, writeAvailIn,
                         outBuf, outOffset, writeAvailOutBefore);
            return promise;
          }

          function processInputAsync(input, flushFlag) {
            writeInput = input;
            writeFlush = flushFlag;
            writeInOff = 0;
            writeAvailIn = TypedArrayPrototypeGetByteLength(input);

            handle.buffer = input;
            return continueInputAsync();
          }

          function drainBatch() {
            if (pendingBytes <= BATCH_HWM) {

              const batch = pending;
              pending = [];
              pendingBytes = 0;
              return batch;
            }
            const batch = [];
            let batchBytes = 0;
            while (pending.length > 0 && batchBytes < BATCH_HWM) {
              const buf = ArrayPrototypeShift(pending);
              ArrayPrototypePush(batch, buf);
              const len = TypedArrayPrototypeGetByteLength(buf);
              batchBytes += len;
              pendingBytes -= len;
            }
            return batch;
          }

          async function* processInputBatches(input, flushFlag) {
            let complete = await processInputAsync(input, flushFlag);
            while (!complete) {
              while (pendingBytes >= BATCH_HWM) {
                yield drainBatch();
              }
              signal?.throwIfAborted();
              complete = await continueInputAsync();
            }
          }

          let finalized = false;

          const iter = source[SymbolAsyncIterator]();
          const nextMethod = iter.next;
          let returnMethod;
          try {
            returnMethod = iter.return;
          } catch {

          }

          function readNext() {
            const result = PromisePrototypeThen(
              PromiseResolve(FunctionPrototypeCall(nextMethod, iter)),
              undefined,
              undefined);
            markPromiseAsHandled(result);
            return result;
          }

          try {

            let nextResult = readNext();

            while (true) {
              const { value: chunks, done } = await nextResult;
              if (done) break;

              signal?.throwIfAborted();

              if (chunks === null) {

                if (!finalized) {
                  finalized = true;
                  for await (const batch of
                    processInputBatches(kEmpty, finishFlag)) {
                    yield batch;
                  }
                  while (pending.length > 0) {
                    yield drainBatch();
                  }
                }
                nextResult = readNext();
                continue;
              }

              nextResult = readNext();

              for (let i = 0; i < chunks.length; i++) {
                for await (const batch of
                  processInputBatches(chunks[i], processFlag)) {
                  yield batch;
                }
              }

              if (pendingBytes >= BATCH_HWM) {
                while (pending.length > 0 && pendingBytes >= BATCH_HWM) {
                  yield drainBatch();
                }
              }
              if (pending.length > 0) {
                yield drainBatch();
              }
            }

            if (!finalized && !signal.aborted) {
              finalized = true;
              for await (const batch of
                processInputBatches(kEmpty, finishFlag)) {
                yield batch;
              }
              while (pending.length > 0) {
                yield drainBatch();
              }
            }
          } finally {
            signal.removeEventListener('abort', onAbort);
            handle.close();

            if (typeof returnMethod === 'function') {
              try {
                const returned = FunctionPrototypeCall(returnMethod, iter);
                const cleanup = PromisePrototypeThen(
                  PromiseResolve(returned), undefined, undefined);
                markPromiseAsHandled(cleanup);
              } catch {

              }
            }
          }
        },
      };
    }

    function makeZlibTransformSync(createHandleFn, processFlag, finishFlag) {
      return {
        __proto__: null,
        transform: function*(source) {

          let error = null;
          function onError(message, errno, code) {
            error = genericNodeError(message, { __proto__: null, errno, code });
            error.errno = errno;
            error.code = code;
          }

          const result = createHandleFn(() => {}, onError);
          const handle = result.handle;
          const writeState = result.writeState;
          const chunkSize = result.chunkSize;
          let outBuf = Buffer.allocUnsafe(chunkSize);
          let outOffset = 0;
          let pending = [];
          let pendingBytes = 0;

          function processSyncInput(input, flushFlag) {
            let inOff = 0;
            let availIn = TypedArrayPrototypeGetByteLength(input);
            let availOutBefore = chunkSize - outOffset;

            handle.writeSync(flushFlag,
                             input, inOff, availIn,
                             outBuf, outOffset, availOutBefore);
            if (error) throw error;

            while (true) {
              const availOut = writeState[0];
              const availInAfter = writeState[1];
              const have = availOutBefore - availOut;
              const bufferExhausted = availOut === 0 ||
                                      outOffset + have >= chunkSize;

              if (have > 0) {
                if (bufferExhausted && outOffset === 0) {

                  ArrayPrototypePush(pending, outBuf);
                } else if (bufferExhausted) {

                  ArrayPrototypePush(pending,
                                     outBuf.subarray(outOffset, outOffset + have));
                } else {

                  ArrayPrototypePush(pending,
                                     TypedArrayPrototypeSlice(outBuf,
                                                              outOffset,
                                                              outOffset + have));
                }
                pendingBytes += have;
                outOffset += have;
              }

              if (bufferExhausted) {
                outBuf = Buffer.allocUnsafe(chunkSize);
                outOffset = 0;
              }

              if (availOut === 0) {

                const consumed = availIn - availInAfter;
                inOff += consumed;
                availIn = availInAfter;
                availOutBefore = chunkSize - outOffset;

                handle.writeSync(flushFlag,
                                 input, inOff, availIn,
                                 outBuf, outOffset, availOutBefore);
                if (error) throw error;
                continue;
              }

              break;
            }
          }

          function drainBatch() {
            if (pendingBytes <= BATCH_HWM) {
              const batch = pending;
              pending = [];
              pendingBytes = 0;
              return batch;
            }
            const batch = [];
            let batchBytes = 0;
            while (pending.length > 0 && batchBytes < BATCH_HWM) {
              const buf = ArrayPrototypeShift(pending);
              const len = TypedArrayPrototypeGetByteLength(buf);
              ArrayPrototypePush(batch, buf);
              batchBytes += len;
              pendingBytes -= len;
            }
            return batch;
          }

          try {
            for (const batch of source) {
              if (batch === null) {

                processSyncInput(Buffer.alloc(0), finishFlag);
                while (pending.length > 0) {
                  yield drainBatch();
                }
                continue;
              }

              for (let i = 0; i < batch.length; i++) {
                processSyncInput(batch[i], processFlag);
              }

              if (pendingBytes >= BATCH_HWM) {
                while (pending.length > 0 && pendingBytes >= BATCH_HWM) {
                  yield drainBatch();
                }
              }
              if (pending.length > 0) {
                yield drainBatch();
              }
            }
          } finally {
            handle.close();
          }
        },
      };
    }

    const kNullPrototype = { __proto__: null };

    function compressGzip(options = kNullPrototype) {
      validateObject(options, 'options');
      return makeZlibTransform(
        (cb, onErr) => createZlibHandle(GZIP, options, cb, onErr),
        Z_NO_FLUSH, Z_FINISH,
      );
    }

    function compressDeflate(options = kNullPrototype) {
      validateObject(options, 'options');
      return makeZlibTransform(
        (cb, onErr) => createZlibHandle(DEFLATE, options, cb, onErr),
        Z_NO_FLUSH, Z_FINISH,
      );
    }

    function compressBrotli(options = kNullPrototype) {
      validateObject(options, 'options');
      return makeZlibTransform(
        (cb, onErr) => createBrotliHandle(BROTLI_ENCODE, options, cb, onErr),
        BROTLI_OPERATION_PROCESS, BROTLI_OPERATION_FINISH,
      );
    }

    function compressZstd(options = kNullPrototype) {
      validateObject(options, 'options');
      return makeZlibTransform(
        (cb, onErr) => createZstdHandle(ZSTD_COMPRESS, options, cb, onErr),
        ZSTD_e_continue, ZSTD_e_end,
      );
    }

    function decompressGzip(options = kNullPrototype) {
      validateObject(options, 'options');
      return makeZlibTransform(
        (cb, onErr) => createZlibHandle(GUNZIP, options, cb, onErr),
        Z_NO_FLUSH, Z_FINISH,
      );
    }

    function decompressDeflate(options = kNullPrototype) {
      validateObject(options, 'options');
      return makeZlibTransform(
        (cb, onErr) => createZlibHandle(INFLATE, options, cb, onErr),
        Z_NO_FLUSH, Z_FINISH,
      );
    }

    function decompressBrotli(options = kNullPrototype) {
      validateObject(options, 'options');
      return makeZlibTransform(
        (cb, onErr) => createBrotliHandle(BROTLI_DECODE, options, cb, onErr),
        BROTLI_OPERATION_PROCESS, BROTLI_OPERATION_FINISH,
      );
    }

    function decompressZstd(options = kNullPrototype) {
      validateObject(options, 'options');
      return makeZlibTransform(
        (cb, onErr) => createZstdHandle(ZSTD_DECOMPRESS, options, cb, onErr),
        ZSTD_e_continue, ZSTD_e_end,
      );
    }

    function compressGzipSync(options = kNullPrototype) {
      validateObject(options, 'options');
      return makeZlibTransformSync(
        (cb, onErr) => createZlibHandle(GZIP, options, cb, onErr),
        Z_NO_FLUSH, Z_FINISH,
      );
    }

    function compressDeflateSync(options = kNullPrototype) {
      validateObject(options, 'options');
      return makeZlibTransformSync(
        (cb, onErr) => createZlibHandle(DEFLATE, options, cb, onErr),
        Z_NO_FLUSH, Z_FINISH,
      );
    }

    function compressBrotliSync(options = kNullPrototype) {
      validateObject(options, 'options');
      return makeZlibTransformSync(
        (cb, onErr) => createBrotliHandle(BROTLI_ENCODE, options, cb, onErr),
        BROTLI_OPERATION_PROCESS, BROTLI_OPERATION_FINISH,
      );
    }

    function compressZstdSync(options = kNullPrototype) {
      validateObject(options, 'options');
      return makeZlibTransformSync(
        (cb, onErr) => createZstdHandle(ZSTD_COMPRESS, options, cb, onErr),
        ZSTD_e_continue, ZSTD_e_end,
      );
    }

    function decompressGzipSync(options = kNullPrototype) {
      validateObject(options, 'options');
      return makeZlibTransformSync(
        (cb, onErr) => createZlibHandle(GUNZIP, options, cb, onErr),
        Z_NO_FLUSH, Z_FINISH,
      );
    }

    function decompressDeflateSync(options = kNullPrototype) {
      validateObject(options, 'options');
      return makeZlibTransformSync(
        (cb, onErr) => createZlibHandle(INFLATE, options, cb, onErr),
        Z_NO_FLUSH, Z_FINISH,
      );
    }

    function decompressBrotliSync(options = kNullPrototype) {
      validateObject(options, 'options');
      return makeZlibTransformSync(
        (cb, onErr) => createBrotliHandle(BROTLI_DECODE, options, cb, onErr),
        BROTLI_OPERATION_PROCESS, BROTLI_OPERATION_FINISH,
      );
    }

    function decompressZstdSync(options = kNullPrototype) {
      validateObject(options, 'options');
      return makeZlibTransformSync(
        (cb, onErr) => createZstdHandle(ZSTD_DECOMPRESS, options, cb, onErr),
        ZSTD_e_continue, ZSTD_e_end,
      );
    }

    module.exports = {
      compressBrotli,
      compressBrotliSync,
      compressDeflate,
      compressDeflateSync,
      compressGzip,
      compressGzipSync,
      compressZstd,
      compressZstdSync,
      decompressBrotli,
      decompressBrotliSync,
      decompressDeflate,
      decompressDeflateSync,
      decompressGzip,
      decompressGzipSync,
      decompressZstd,
      decompressZstdSync,
    };
  },

  "zlib/iter": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const { emitExperimentalWarning } = require('internal/util');
    emitExperimentalWarning('zlib/iter');

    const {
      compressGzip,
      compressGzipSync,
      compressDeflate,
      compressDeflateSync,
      compressBrotli,
      compressBrotliSync,
      compressZstd,
      compressZstdSync,
      decompressGzip,
      decompressGzipSync,
      decompressDeflate,
      decompressDeflateSync,
      decompressBrotli,
      decompressBrotliSync,
      decompressZstd,
      decompressZstdSync,
    } = require('internal/streams/iter/transform');

    module.exports = {

      compressGzip,
      compressDeflate,
      compressBrotli,
      compressZstd,

      compressGzipSync,
      compressDeflateSync,
      compressBrotliSync,
      compressZstdSync,

      decompressGzip,
      decompressDeflate,
      decompressBrotli,
      decompressZstd,

      decompressGzipSync,
      decompressDeflateSync,
      decompressBrotliSync,
      decompressZstdSync,
    };
  },
});

module.exports = load("zlib/iter");
