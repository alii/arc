"use strict";

// node's node:stream/iter, which is only there with --experimental-stream-iter

const internal = require("spark:internal");

const load = internal.port(require, {
  "internal/streams/iter/broadcast": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayIsArray,
      ArrayPrototypePush,
      ArrayPrototypeShift,
      FunctionPrototypeCall,
      ObjectSetPrototypeOf,
      PromisePrototypeThen,
      PromiseReject,
      PromiseResolve,
      PromiseWithResolvers,
      SafePromisePrototypeFinally,
      SafePromiseRace,
      SafeSet,
      Symbol,
      SymbolAsyncDispose,
      SymbolAsyncIterator,
      SymbolDispose,
    } = primordials;

    const { lazyDOMException } = require('internal/util');
    const {
      AbortController,
      abortSignal,
    } = require('internal/abort_controller');

    const { markPromiseAsHandled } = internalBinding('util');

    const {
      codes: {
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_RETURN_VALUE,
        ERR_INVALID_STATE,
      },
    } = require('internal/errors');
    const {
      validateInteger,
    } = require('internal/validators');

    const {
      broadcastProtocol,
      drainableProtocol,
    } = require('internal/streams/iter/types');

    const {
      from,
      isAsyncIterable,
      isSyncIterable,
    } = require('internal/streams/iter/from');

    const {
      pullWithConsumerCleanup,
    } = require('internal/streams/iter/pull');

    const {
      kMultiConsumerDefaultBudget,
      kResolvedPromise,
      convertChunks,
      createBatchEntry,
      getProtocolMethod,
      getWriterSignal,
      getMinCursor,
      onSignalAbort,
      parsePullArgs,
      toWriterUint8Array,
      validateBatchEntry,
      yieldAbortable,
    } = require('internal/streams/iter/utils');
    const {
      converters,
    } = require('internal/streams/iter/webidl');

    const {
      RingBuffer,
    } = require('internal/streams/iter/ringbuffer');

    const kCancelWriter = Symbol('kCancelWriter');
    const kWrite = Symbol('kWrite');
    const kEnd = Symbol('kEnd');
    const kAbort = Symbol('kAbort');
    const kCanWrite = Symbol('kCanWrite');
    const kOnBufferDrained = Symbol('kOnBufferDrained');
    const kOnEndDrained = Symbol('kOnEndDrained');
    const kOnCancel = Symbol('kOnCancel');
    const kPendingWriteRemoved = Symbol('kPendingWriteRemoved');
    const kNoBroadcastError = Symbol('kNoBroadcastError');
    const kSetFactorySignal = Symbol('kSetFactorySignal');

    function raceEndWithSignal(promise, signal) {
      if (!signal) return promise;

      const { promise: aborted, reject } = PromiseWithResolvers();
      const onAbort = () => reject(signal.reason);
      signal.addEventListener('abort', onAbort, { __proto__: null, once: true });
      if (signal.aborted) onAbort();

      return SafePromisePrototypeFinally(
        SafePromiseRace([promise, aborted]),
        () => signal.removeEventListener('abort', onAbort),
      );
    }

    class BroadcastImpl {
      #buffer = new RingBuffer();
      #bufferStart = 0;
      #consumers = new SafeSet();
      #waiters = new SafeSet();
      #ended = false;
      #error;
      #errored = false;
      #cancelled = false;
      #options;
      #writer = null;
      #cachedMinCursor = 0;
      #cachedMinCursorConsumers = 0;
      #abortHandler;

      #bufferedBytes = 0;

      constructor(options) {
        this.#options = options;
        this[kOnBufferDrained] = null;
        this[kOnEndDrained] = null;
        this[kOnCancel] = null;
      }

      setWriter(writer) {
        this.#writer = writer;
      }

      [kSetFactorySignal](signal) {
        this.#abortHandler = () => this.cancel(signal.reason);
        onSignalAbort(signal, this.#abortHandler);
      }

      get backpressurePolicy() {
        return this.#options.backpressure;
      }

      get consumerCount() {
        return this.#consumers.size;
      }

      push(...args) {
        const parsed = parsePullArgs(args);
        const { transforms } = parsed;
        const options = converters.PullOptions(parsed.options, {
          __proto__: null,
          context: 'options',
        });
        const { signal } = options;

        if (signal?.aborted) {
          return {
            __proto__: null,

            async *[SymbolAsyncIterator]() {
              throw signal.reason;
            },
          };
        }

        const rawConsumer = this.#createRawConsumer();

        if (transforms.length > 0 || signal) {
          return pullWithConsumerCleanup(rawConsumer, transforms, signal);
        }
        return rawConsumer;
      }

      #createRawConsumer() {
        const state = ObjectSetPrototypeOf({

          cursor: this.#bufferStart,
          resolve: null,
          reject: null,
          pending: [],
          detached: false,
          error: kNoBroadcastError,
        }, null);

        this.#consumers.add(state);
        if (this.#consumers.size === 1) {
          this.#cachedMinCursor = state.cursor;
          this.#cachedMinCursorConsumers = 1;
        } else if (state.cursor === this.#cachedMinCursor) {
          this.#cachedMinCursorConsumers++;
        } else {
          this.#recomputeMinCursor();
        }
        const self = this;

        const kDone = PromiseResolve(
          { __proto__: null, done: true, value: undefined });

        function detach() {
          state.detached = true;
          self.#waiters.delete(state);
          if (state.resolve) {
            state.resolve({ __proto__: null, done: true, value: undefined });
          }
          self.#resolvePendingDone(state);
          if (self.#deleteConsumer(state)) {
            self.#tryTrimBuffer();
          }
          self.#notifyEndDrained();
        }

        return {
          __proto__: null,
          [SymbolAsyncIterator]() {
            return {
              __proto__: null,
              next() {
                if (state.detached) {
                  if (state.error !== kNoBroadcastError) {
                    return PromiseReject(state.error);
                  }
                  return kDone;
                }

                const bufferIndex = state.cursor - self.#bufferStart;
                if (bufferIndex < self.#buffer.length) {
                  const chunk = self.#readEntry(self.#buffer.get(bufferIndex));
                  if (chunk === null) return PromiseReject(self.#error);
                  const cursor = state.cursor;
                  state.cursor++;
                  if (cursor === self.#cachedMinCursor &&
                      --self.#cachedMinCursorConsumers === 0) {
                    self.#tryTrimBuffer();
                  }
                  return PromiseResolve(
                    { __proto__: null, done: false, value: chunk });
                }

                if (self.#errored) {
                  state.detached = true;
                  state.error = self.#error;
                  self.#deleteConsumer(state);
                  return PromiseReject(self.#error);
                }

                if (self.#ended || self.#cancelled) {
                  detach();
                  return kDone;
                }

                if (state.resolve) {
                  const { promise, resolve, reject } = PromiseWithResolvers();
                  ArrayPrototypePush(state.pending,
                                     { __proto__: null, resolve, reject });
                  return promise;
                }

                const { promise, resolve, reject } = PromiseWithResolvers();
                state.resolve = resolve;
                state.reject = reject;
                self.#waiters.add(state);
                return promise;
              },

              return() {
                detach();
                return kDone;
              },

              throw() {
                detach();
                return kDone;
              },
            };
          },
        };
      }

      cancel(reason) {
        if (this.#cancelled) return;
        const hasReason = arguments.length > 0;
        this.#cancelled = true;
        this.#ended = true;

        if (hasReason) {
          this.#error = reason;
          this.#errored = true;
        }

        this.#writer?.[kCancelWriter]();

        for (const consumer of this.#consumers) {
          if (consumer.resolve) {
            if (hasReason) {
              consumer.reject?.(reason);
            } else {
              consumer.resolve({ __proto__: null, done: true, value: undefined });
            }
            consumer.resolve = null;
            consumer.reject = null;
          }
          if (hasReason) {
            consumer.error = reason;
            this.#rejectPending(consumer, reason);
          } else {
            this.#resolvePendingDone(consumer);
          }
          consumer.detached = true;
        }
        this.#consumers.clear();
        this.#waiters.clear();
        this.#cachedMinCursorConsumers = 0;
        this.#cleanupFactorySignal();
        const onCancel = this[kOnCancel];
        this[kOnCancel] = null;
        onCancel?.(reason);
      }

      [SymbolDispose]() {
        this.cancel();
      }

      [kWrite](entry) {
        if (this.#ended || this.#cancelled) return false;

        const batchSize = entry.byteLength;
        let droppedOldest = false;

        if (batchSize === 0) return true;

        if (this.#bufferedBytes >= this.#options.budget) {
          switch (this.#options.backpressure) {
            case 'strict':
            case 'unbounded':
              return false;
            case 'drop-oldest':
              droppedOldest = true;
              while (this.#bufferedBytes >= this.#options.budget &&
                     this.#buffer.length > 0) {
                const evicted = this.#buffer.shift();
                this.#bufferedBytes -= evicted.byteLength;
                this.#bufferStart++;
              }
              for (const consumer of this.#consumers) {
                if (consumer.cursor < this.#bufferStart) {
                  this.#deleteConsumerFromMin(consumer);
                  consumer.cursor = this.#bufferStart;
                }
              }
              this.#recomputeMinCursor();
              break;
            case 'drop-newest':
              return true;
          }
        }

        this.#buffer.push(entry);
        this.#bufferedBytes += batchSize;
        this.#notifyConsumers();
        if (droppedOldest &&
            this.#bufferedBytes < this.#options.budget) {
          this[kOnBufferDrained]?.();
        }
        return true;
      }

      [kEnd]() {
        if (this.#ended) return;
        this.#ended = true;

        for (const consumer of this.#consumers) {
          while (consumer.resolve) {
            const bufferIndex = consumer.cursor - this.#bufferStart;
            if (bufferIndex < this.#buffer.length) {
              const chunk = this.#readEntry(this.#buffer.get(bufferIndex));
              if (chunk === null) return;
              const cursor = consumer.cursor;
              consumer.cursor++;
              if (cursor === this.#cachedMinCursor &&
                  --this.#cachedMinCursorConsumers === 0) {
                this.#tryTrimBuffer();
              }
              consumer.resolve({ __proto__: null, done: false, value: chunk });
            } else {
              consumer.resolve({ __proto__: null, done: true, value: undefined });
              this.#resolvePendingDone(consumer);
              consumer.detached = true;
            }
            consumer.resolve = null;
            consumer.reject = null;
            if (consumer.detached && this.#deleteConsumer(consumer)) {
              this.#tryTrimBuffer();
              break;
            }
          }
        }
        this.#waiters.clear();
        this.#notifyEndDrained();
      }

      [kAbort](reason) {
        if (this.#errored) return;
        this.#errored = true;
        this.#error = reason;
        this.#ended = true;

        for (const consumer of this.#consumers) {
          if (consumer.reject) {
            consumer.reject(reason);
            consumer.resolve = null;
            consumer.reject = null;
          }
          this.#rejectPending(consumer, reason);
          consumer.error = reason;
          consumer.detached = true;
        }
        this.#consumers.clear();
        this.#waiters.clear();
        this.#cachedMinCursorConsumers = 0;
        this.#cleanupFactorySignal();
      }

      [kCanWrite]() {
        if (this.#ended || this.#cancelled) return null;
        if (this.#bufferedBytes >= this.#options.budget) {
          return false;
        }
        return true;
      }

      #notifyEndDrained() {
        if (this.#ended && this.#consumers.size === 0) {
          this.#cleanupFactorySignal();
          this[kOnEndDrained]?.();
        }
      }

      #cleanupFactorySignal() {
        if (this.#abortHandler !== undefined) {
          this.#options.signal.removeEventListener('abort', this.#abortHandler);
          this.#abortHandler = undefined;
        }
      }

      #recomputeMinCursor() {
        const { minCursor, minCursorConsumers } = getMinCursor(
          this.#consumers, this.#bufferStart + this.#buffer.length);
        this.#cachedMinCursor = minCursor;
        this.#cachedMinCursorConsumers = minCursorConsumers;
      }

      #tryTrimBuffer() {

        if (this.#consumers.size === 0) return;
        if (this.#cachedMinCursorConsumers === 0) {
          this.#recomputeMinCursor();
        }
        const trimCount = this.#cachedMinCursor - this.#bufferStart;
        if (trimCount > 0) {
          for (let i = 0; i < trimCount; i++) {
            const evicted = this.#buffer.get(i);
            this.#bufferedBytes -= evicted.byteLength;
          }
          this.#buffer.trimFront(trimCount);
          this.#bufferStart = this.#cachedMinCursor;

          if (this[kOnBufferDrained] &&
              this.#bufferedBytes < this.#options.budget) {
            this[kOnBufferDrained]();
          }
        }
      }

      #readEntry(entry) {
        try {
          return validateBatchEntry(entry);
        } catch (error) {
          this.#writer.fail(error);
          if (!this.#errored) this[kAbort](error);
          this.#buffer.clear();
          this.#bufferedBytes = 0;
          return null;
        }
      }

      #notifyConsumers() {
        const waiters = this.#waiters;
        if (waiters.size === 0) return;

        this.#waiters = new SafeSet();
        for (const consumer of waiters) {
          if (consumer.resolve) {
            const bufferIndex = consumer.cursor - this.#bufferStart;
            if (bufferIndex < this.#buffer.length) {
              const chunk = this.#readEntry(this.#buffer.get(bufferIndex));
              if (chunk === null) return;
              const cursor = consumer.cursor;
              consumer.cursor++;
              if (cursor === this.#cachedMinCursor &&
                  --this.#cachedMinCursorConsumers === 0) {
                this.#tryTrimBuffer();
              }
              const resolve = consumer.resolve;
              consumer.resolve = null;
              consumer.reject = null;
              resolve({ __proto__: null, done: false, value: chunk });
              if (consumer.detached && this.#deleteConsumer(consumer)) {
                this.#tryTrimBuffer();
              } else if (this.#promotePending(consumer)) {
                this.#waiters.add(consumer);
              }
            } else {

              this.#waiters.add(consumer);
            }
          }
        }
      }

      #deleteConsumerFromMin(consumer) {
        if (consumer.cursor === this.#cachedMinCursor) {
          this.#cachedMinCursorConsumers--;
          return this.#cachedMinCursorConsumers === 0;
        }
        return false;
      }

      #deleteConsumer(consumer) {
        if (this.#consumers.delete(consumer)) {
          return this.#deleteConsumerFromMin(consumer);
        }
        return false;
      }

      #promotePending(consumer) {
        const next = ArrayPrototypeShift(consumer.pending);
        if (next === undefined) return false;
        consumer.resolve = next.resolve;
        consumer.reject = next.reject;
        return true;
      }

      #resolvePendingDone(consumer) {
        if (consumer.resolve) {
          consumer.resolve = null;
          consumer.reject = null;
        }
        while (consumer.pending.length > 0) {
          ArrayPrototypeShift(consumer.pending).resolve(
            { __proto__: null, done: true, value: undefined });
        }
      }

      #rejectPending(consumer, reason) {
        while (consumer.pending.length > 0) {
          ArrayPrototypeShift(consumer.pending).reject(reason);
        }
      }
    }

    let getBroadcastPendingWrites;

    class BroadcastWriter {
      #broadcast;
      #totalBytes = 0;
      #state = 'open';
      #error;
      #pendingEnd;
      #pendingWrites = new RingBuffer();
      #pendingDrains = [];

      static {

        getBroadcastPendingWrites = (obj) => obj.#pendingWrites;
      }

      constructor(broadcastImpl) {
        this.#broadcast = broadcastImpl;

        this.#broadcast[kOnBufferDrained] = () => {
          this.#resolvePendingWrites();
          if (this.#state === 'open') {
            this.#resolvePendingDrains(true);
          }
        };
        this.#broadcast[kOnEndDrained] = () => this.#endDrained();
      }

      [drainableProtocol]() {
        const canWrite = this.canWrite;
        if (canWrite === null) return null;
        if (canWrite) return PromiseResolve(true);
        const { promise, resolve, reject } = PromiseWithResolvers();
        ArrayPrototypePush(this.#pendingDrains, { __proto__: null, resolve, reject });
        return promise;
      }

      get canWrite() {
        return this.#state === 'open' ? this.#broadcast[kCanWrite]() : null;
      }

      #canUseWriteFastPath(signal) {
        return !signal && this.#state === 'open' &&
            this.#broadcast[kCanWrite]();
      }

      write(chunk, options) {
        const converted = toWriterUint8Array(chunk);
        const signal = getWriterSignal(options);

        if (this.#canUseWriteFastPath(signal)) {
          const batch = createBatchEntry([converted]);
          this.#broadcast[kWrite](batch);
          this.#totalBytes += batch.byteLength;
          return kResolvedPromise;
        }
        return this.#writeBatchSlow(createBatchEntry([converted]), signal);
      }

      writev(chunks, options) {
        const converted = convertChunks(chunks);
        const signal = getWriterSignal(options);
        const batch = createBatchEntry(converted);

        if (this.#canUseWriteFastPath(signal)) {
          if (this.#state === 'open' && this.#broadcast[kWrite](batch)) {
            this.#totalBytes += batch.byteLength;
            return kResolvedPromise;
          }
          return this.#writeBatchSlow(batch, signal);
        }
        return this.#writeBatchSlow(batch, signal);
      }

      async #writeBatchSlow(batch, signal) {
        if (this.#state === 'errored') {
          throw this.#error;
        }
        if (this.#state !== 'open') {
          throw new ERR_INVALID_STATE.TypeError('Writer is closed');
        }

        signal?.throwIfAborted();

        if (this.#broadcast[kWrite](batch)) {
          this.#totalBytes += batch.byteLength;
          return;
        }

        const policy = this.#broadcast.backpressurePolicy;

        if (policy === 'strict') {
          if (this.#pendingWrites.length >= 1) {
            throw new ERR_INVALID_STATE.RangeError(
              'Backpressure violation: too many pending writes. ' +
              'Await each write() call to respect backpressure.');
          }
          return this.#createPendingWrite(batch, signal);
        }

        return this.#createPendingWrite(batch, signal);
      }

      writeSync(chunk) {
        const converted = toWriterUint8Array(chunk);
        if (this.#state !== 'open') return false;
        const batch = createBatchEntry([converted]);
        if (this.#broadcast[kWrite](batch)) {
          this.#totalBytes += batch.byteLength;
          return true;
        }
        return false;
      }

      writevSync(chunks) {
        const converted = convertChunks(chunks);
        if (this.#state !== 'open') return false;
        const batch = createBatchEntry(converted);
        if (this.#broadcast[kWrite](batch)) {
          this.#totalBytes += batch.byteLength;
          return true;
        }
        return false;
      }

      end(options) {
        const signal = getWriterSignal(options);
        if (this.#state === 'errored') return PromiseReject(this.#error);
        if (this.#state === 'closed') return PromiseResolve(this.#totalBytes);
        if (signal?.aborted) return PromiseReject(signal.reason);

        const endPromise = this.#getEndPromise();
        if (this.#state === 'open') {
          this.#state = 'closing';
          this.#resolvePendingDrains(false);
          this.#finishEndIfReady();
        }

        return raceEndWithSignal(endPromise, signal);
      }

      endSync() {
        if (this.#state === 'closed') return this.#totalBytes;
        if (this.#state === 'errored' || this.#state === 'closing') return -1;

        this.#state = 'closing';
        this.#resolvePendingDrains(false);
        this.#finishEndIfReady();
        return this.#state === 'closed' ? this.#totalBytes : -1;
      }

      fail(reason) {
        if (this.#state === 'errored' || this.#state === 'closed') return;
        this.#state = 'errored';
        this.#error = reason;
        this.#rejectPendingWrites(reason);
        this.#rejectPendingDrains(reason);
        this.#pendingEnd?.reject(reason);
        this.#broadcast[kAbort](reason);
      }

      [SymbolAsyncDispose]() {
        if (this.#state === 'closing') return this.#getEndPromise();
        this.fail();
        return PromiseResolve();
      }

      [SymbolDispose]() {
        this.fail();
      }

      [kCancelWriter]() {
        if (this.#state === 'closed' || this.#state === 'errored') return;
        this.#state = 'closed';
        this.#rejectPendingWrites(
          lazyDOMException('Broadcast cancelled', 'AbortError'));
        this.#resolvePendingDrains(false);
        this.#pendingEnd?.resolve(this.#totalBytes);
      }

      #getEndPromise() {
        this.#pendingEnd ??= PromiseWithResolvers();
        return this.#pendingEnd.promise;
      }

      #finishEndIfReady() {
        if (this.#state === 'closing' && this.#pendingWrites.length === 0) {
          this.#broadcast[kEnd]();
        }
      }

      #endDrained() {
        if (this.#state !== 'closing') return;
        this.#state = 'closed';
        this.#pendingEnd?.resolve(this.#totalBytes);
      }

      [kPendingWriteRemoved]() {
        this.#finishEndIfReady();
      }

      #createPendingWrite(batch, signal) {
        const { promise, resolve, reject } = PromiseWithResolvers();
        const entry = { __proto__: null, batch, resolve, reject };
        this.#pendingWrites.push(entry);
        if (signal) {
          wireBroadcastWriteSignal(entry, signal, resolve, reject, this);
        }
        return promise;
      }

      #resolvePendingWrites() {
        while (this.#pendingWrites.length > 0 && this.#broadcast[kCanWrite]()) {
          const pending = this.#pendingWrites.shift();
          try {
            validateBatchEntry(pending.batch);
            if (this.#broadcast[kWrite](pending.batch)) {
              this.#totalBytes += pending.batch.byteLength;
              pending.resolve();
            } else {
              this.#pendingWrites.unshift(pending);
              break;
            }
          } catch (error) {
            pending.reject(error);
          }
        }
        this.#finishEndIfReady();
      }

      #rejectPendingWrites(error) {
        while (this.#pendingWrites.length > 0) {
          this.#pendingWrites.shift().reject(error);
        }
      }

      #resolvePendingDrains(canWrite) {
        const drains = this.#pendingDrains;
        this.#pendingDrains = [];
        for (let i = 0; i < drains.length; i++) {
          drains[i].resolve(canWrite);
        }
      }

      #rejectPendingDrains(error) {
        const drains = this.#pendingDrains;
        this.#pendingDrains = [];
        for (let i = 0; i < drains.length; i++) {
          drains[i].reject(error);
        }
      }
    }

    function wireBroadcastWriteSignal(entry, signal, resolve, reject, self) {
      const onAbort = () => {
        const pendingWrites = getBroadcastPendingWrites(self);
        const idx = pendingWrites.indexOf(entry);
        if (idx !== -1) pendingWrites.removeAt(idx);
        entry.batch = null;
        reject(signal.reason);
        if (idx !== -1) self[kPendingWriteRemoved]();
      };
      entry.resolve = function() {
        signal.removeEventListener('abort', onAbort);
        entry.batch = null;
        resolve();
      };
      entry.reject = function(reason) {
        signal.removeEventListener('abort', onAbort);
        entry.batch = null;
        reject(reason);
      };
      signal.addEventListener('abort', onAbort, { __proto__: null, once: true });
    }

    function broadcast(options = { __proto__: null }) {
      options = converters.BroadcastOptions(options, {
        __proto__: null,
        context: 'options',
      });
      const {
        budget = kMultiConsumerDefaultBudget,
        backpressure = 'strict',
        signal,
      } = options;
      validateInteger(budget, 'options.budget', 16384);

      const opts = {
        __proto__: null,
        budget,
        backpressure,
        signal,
      };

      const broadcastImpl = new BroadcastImpl(opts);
      const writer = new BroadcastWriter(broadcastImpl);
      broadcastImpl.setWriter(writer);

      if (signal) {
        broadcastImpl[kSetFactorySignal](signal);
      }

      return { __proto__: null, writer, broadcast: broadcastImpl };
    }

    const Broadcast = {
      __proto__: null,
      from(input, options) {
        const protocol = getProtocolMethod(input, broadcastProtocol);
        if (protocol !== undefined) {
          const bc = FunctionPrototypeCall(protocol, input, options);
          if (bc === null || typeof bc !== 'object') {
            throw new ERR_INVALID_RETURN_VALUE(
              'an object', '[Symbol.for(\'Stream.broadcastProtocol\')]', bc);
          }
          return bc;
        }

        const source = from(input);

        if (!isAsyncIterable(source) && !isSyncIterable(source)) {
          throw new ERR_INVALID_ARG_TYPE(
            'input', ['Broadcastable', 'AsyncIterable', 'Iterable'], input);
        }

        options = converters.BroadcastOptions(options, {
          __proto__: null,
          context: 'options',
        });
        const result = broadcast(options);
        const { signal } = options;
        const controller = new AbortController();
        if (signal?.aborted) {
          abortSignal(controller.signal, signal.reason);
        }
        const onCancel = (reason) => {
          if (!controller.signal.aborted) {
            abortSignal(controller.signal, reason);
          }
        };
        result.broadcast[kOnCancel] = onCancel;

        const pump = async () => {
          const w = result.writer;
          try {
            if (isAsyncIterable(source)) {
              for await (const chunks of yieldAbortable(source, controller.signal)) {
                controller.signal.throwIfAborted();
                if (ArrayIsArray(chunks)) {
                  if (!w.writevSync(chunks)) {
                    await w.writev(chunks, signal ? { signal } : undefined);
                  }
                } else if (!w.writeSync(chunks)) {
                  await w.write(chunks, signal ? { signal } : undefined);
                }
              }
            } else if (isSyncIterable(source)) {
              for (const chunks of source) {
                controller.signal.throwIfAborted();
                if (ArrayIsArray(chunks)) {
                  if (!w.writevSync(chunks)) {
                    await w.writev(chunks, signal ? { signal } : undefined);
                  }
                } else if (!w.writeSync(chunks)) {
                  await w.write(chunks, signal ? { signal } : undefined);
                }
              }
            }
            if (w.endSync() < 0) {
              await w.end(signal ? { signal } : undefined);
            }
          } catch (error) {
            if (!controller.signal.aborted) {
              w.fail(error);
            }
          } finally {
            if (result.broadcast[kOnCancel] === onCancel) {
              result.broadcast[kOnCancel] = null;
            }
          }
        };

        const pumpPromise = PromisePrototypeThen(
          pump(), undefined, undefined);
        markPromiseAsHandled(pumpPromise);

        return result;
      },
    };

    module.exports = {
      Broadcast,
      broadcast,
    };
  },

  "internal/streams/iter/classic": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypePush,
      FunctionPrototypeCall,
      Promise,
      PromisePrototypeThen,
      PromiseReject,
      PromiseResolve,
      PromiseWithResolvers,
      SafeMap,
      SafeWeakMap,
      SymbolAsyncDispose,
      SymbolAsyncIterator,
      SymbolDispose,
      SymbolIterator,
      TypedArrayPrototypeGetByteLength,
    } = primordials;

    const {
      AbortError,
      aggregateTwoErrors,
      codes: {
        ERR_FALSY_VALUE_REJECTION,
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_ARG_VALUE,
        ERR_INVALID_STATE,
        ERR_OPERATION_FAILED,
        ERR_STREAM_WRITE_AFTER_END,
      },
    } = require('internal/errors');

    const {
      validateInteger,
      validateObject,
    } = require('internal/validators');

    const { eos } = require('internal/streams/end-of-stream');
    const {
      addAbortSignal: addAbortSignalNoValidate,
    } = require('internal/streams/add-abort-signal');
    const {
      queueMicrotask,
    } = require('internal/process/task_queues');

    const {
      toAsyncStreamable: kToAsyncStreamable,
      kValidatedSource,
      drainableProtocol,
    } = require('internal/streams/iter/types');

    const {
      convertChunks,
      getWriterSignal,
      onSignalAbort,
      validateBackpressure,
      toWriterUint8Array,
    } = require('internal/streams/iter/utils');

    const { Buffer } = require('buffer');
    const destroyImpl = require('internal/streams/destroy');
    const { isError } = require('internal/util');
    const { RingBuffer } = require('internal/streams/iter/ringbuffer');

    function toClassicError(reason, reasonMap) {
      try {
        if (isError(reason)) return reason;
      } catch {

      }
      let error;
      if (!reason) {
        error = new ERR_FALSY_VALUE_REJECTION.HideStackFramesError(reason);
      } else {
        error = new ERR_OPERATION_FAILED('Non-Error value');
        error.reason = reason;
      }
      reasonMap?.set(error, { __proto__: null, reason });
      return error;
    }

    function raceWithSignal(promise, signal) {
      if (signal === undefined) return promise;
      if (signal.aborted) return PromiseReject(signal.reason);

      const {
        promise: signaledPromise,
        resolve,
        reject,
      } = PromiseWithResolvers();
      const onAbort = () => reject(signal.reason);
      signal.addEventListener('abort', onAbort, {
        __proto__: null,
        once: true,
      });
      PromisePrototypeThen(
        promise,
        (value) => {
          signal.removeEventListener('abort', onAbort);
          resolve(value);
        },
        (reason) => {
          signal.removeEventListener('abort', onAbort);
          reject(reason);
        },
      );
      return signaledPromise;
    }

    let Readable;
    let Writable;

    function lazyReadable() {
      if (Readable === undefined) {
        Readable = require('internal/streams/readable');
      }
      return Readable;
    }

    function lazyWritable() {
      if (Writable === undefined) {
        Writable = require('internal/streams/writable');
      }
      return Writable;
    }

    const fromReadableCache = new SafeWeakMap();

    const MAX_DRAIN_BATCH = 128;

    const { normalizeAsyncValue } = require('internal/streams/iter/from');
    const { isUint8Array } = require('internal/util/types');

    async function normalizeBatch(raw) {
      const batch = [];
      for (let i = 0; i < raw.length; i++) {
        const value = raw[i];
        if (isUint8Array(value)) {
          ArrayPrototypePush(batch, value);
        } else {

          for await (const normalized of normalizeAsyncValue(value)) {
            ArrayPrototypePush(batch, normalized);
          }
        }
      }
      return batch.length > 0 ? batch : null;
    }

    const nop = () => {};

    function createBatchedAsyncIterator(stream, normalize) {
      let callback = nop;
      let canceled = false;
      let started = false;

      function next(resolve) {
        if (this === stream) {
          callback();
          callback = nop;
        } else {
          callback = resolve;
        }
      }

      function wake() {
        callback();
        callback = nop;
      }

      async function* generate() {
        stream.on('readable', next);

        let error;
        const cleanup = eos(stream, { writable: false }, (err) => {
          error = err ? aggregateTwoErrors(error, err) : null;
          stream.removeListener('readable', next);
          wake();
        });
        const cleanupAll = () => {
          stream.removeListener('close', cleanupAll);
          cleanup();
        };
        stream.on('close', cleanupAll);

        try {
          while (!canceled) {
            const chunk = stream.destroyed ? null : stream.read();
            if (chunk !== null) {
              const batch = [chunk];
              while (batch.length < MAX_DRAIN_BATCH &&
                     stream._readableState?.length > 0) {
                const c = stream.read();
                if (c === null) break;
                ArrayPrototypePush(batch, c);
              }
              if (normalize !== null) {
                const result = await normalize(batch);
                if (result !== null) {
                  yield result;
                }
              } else {
                yield batch;
              }
            } else if (error) {
              throw error;
            } else if (error === null) {
              return;
            } else {
              await new Promise(next);
            }
          }
        } catch (err) {
          error = aggregateTwoErrors(error, err);
          throw error;
        } finally {
          stream.removeListener('readable', next);
          if (error === undefined ||
              (stream._readableState?.autoDestroy)) {
            destroyImpl.destroyer(stream, null);
            if (stream._readableState?.closeEmitted) cleanupAll();
          } else {
            cleanupAll();
          }
        }
      }

      const iterator = generate();
      const iteratorNext = iterator.next;
      const iteratorReturn = iterator.return;
      const iteratorThrow = iterator.throw;

      iterator.next = function(value) {
        started = true;
        return FunctionPrototypeCall(iteratorNext, iterator, value);
      };
      iterator.return = function(value) {
        canceled = true;
        wake();
        if (!started) stream.destroy();
        return FunctionPrototypeCall(iteratorReturn, iterator, value);
      };
      iterator.throw = function(reason) {
        canceled = true;
        wake();
        if (!started) stream.destroy();
        return FunctionPrototypeCall(iteratorThrow, iterator, reason);
      };

      return iterator;
    }

    function fromReadable(readable) {
      if (readable == null || typeof readable !== 'object') {
        throw new ERR_INVALID_ARG_TYPE('readable', 'Readable', readable);
      }

      const cached = fromReadableCache.get(readable);
      if (cached !== undefined) return cached;

      if (typeof readable[kToAsyncStreamable] === 'function') {
        const result = readable[kToAsyncStreamable]();
        fromReadableCache.set(readable, result);
        return result;
      }

      if (typeof readable.read !== 'function' ||
          typeof readable.pipe !== 'function' ||
          typeof readable.destroy !== 'function' ||
          typeof readable.on !== 'function' ||
          typeof readable.removeListener !== 'function') {
        throw new ERR_INVALID_ARG_TYPE('readable', 'Readable', readable);
      }

      const state = readable._readableState;
      const normalize = (state && (state.objectMode || state.encoding)) ?
        normalizeBatch : null;

      const iter = createBatchedAsyncIterator(readable, normalize);
      iter[kValidatedSource] = true;
      iter.stream = readable;

      fromReadableCache.set(readable, iter);
      return iter;
    }

    const kNullPrototype = { __proto__: null };

    function toReadable(source, options = kNullPrototype) {
      if (typeof source?.[SymbolAsyncIterator] !== 'function') {
        throw new ERR_INVALID_ARG_TYPE('source', 'AsyncIterable', source);
      }

      validateObject(options, 'options');
      const {
        highWaterMark = 64 * 1024,
        signal,
      } = options;
      validateInteger(highWaterMark, 'options.highWaterMark', 0);

      const ReadableCtor = lazyReadable();
      const iterator = source[SymbolAsyncIterator]();
      let backpressure;
      let pumping = false;
      let done = false;

      const readable = new ReadableCtor({
        __proto__: null,
        highWaterMark,
        read() {
          if (backpressure) {
            const { resolve } = backpressure;
            backpressure = null;
            resolve();
          } else if (!pumping && !done) {
            pumping = true;
            pump();
          }
        },
        destroy(err, cb) {
          done = true;

          if (backpressure) {
            backpressure.resolve();
            backpressure = null;
          }
          try {
            const returnMethod = iterator.return;
            if (typeof returnMethod !== 'function') {
              cb(err);
              return;
            }
            const returned = FunctionPrototypeCall(returnMethod, iterator);
            PromisePrototypeThen(PromiseResolve(returned), () => cb(err),
                                 (error) => cb(err || toClassicError(error)));
          } catch (error) {
            cb(err || toClassicError(error));
          }
        },
      });

      if (signal) {
        addAbortSignalNoValidate(signal, readable);
      }

      async function pump() {
        try {
          while (!done) {
            const { value: batch, done: iterDone } = await iterator.next();
            if (iterDone) {
              done = true;
              readable.push(null);
              return;
            }
            for (let i = 0; i < batch.length; i++) {
              if (!readable.push(batch[i])) {
                backpressure = PromiseWithResolvers();
                await backpressure.promise;
                if (done) return;
              }
            }
          }
        } catch (err) {
          done = true;
          readable.destroy(toClassicError(err));
        }
      }

      return readable;
    }

    function toReadableSync(source, options = kNullPrototype) {
      if (typeof source?.[SymbolIterator] !== 'function') {
        throw new ERR_INVALID_ARG_TYPE('source', 'Iterable', source);
      }

      validateObject(options, 'options');
      const {
        highWaterMark = 64 * 1024,
      } = options;
      validateInteger(highWaterMark, 'options.highWaterMark', 0);

      const ReadableCtor = lazyReadable();
      const iterator = source[SymbolIterator]();
      let hasBatch = false;
      let batch;
      let batchIndex = 0;

      return new ReadableCtor({
        __proto__: null,
        highWaterMark,
        read() {
          try {
            for (;;) {
              if (hasBatch) {
                while (batchIndex < batch.length) {
                  if (!this.push(batch[batchIndex++])) return;
                }
                batch = undefined;
                hasBatch = false;
                batchIndex = 0;
              }

              const result = iterator.next();
              const { done } = result;
              if (done) {
                this.push(null);
                return;
              }
              batch = result.value;
              hasBatch = true;
            }
          } catch (error) {
            const classicError = toClassicError(error);
            throw classicError;
          }
        },
        destroy(err, cb) {
          batch = undefined;
          hasBatch = false;
          try {
            const returnMethod = iterator.return;
            if (typeof returnMethod === 'function') {
              FunctionPrototypeCall(returnMethod, iterator);
            }
          } catch (error) {
            cb(err || toClassicError(error));
            return;
          }
          cb(err);
        },
      });
    }

    const fromWritableCache = new SafeWeakMap();

    function fromWritable(writable, options = kNullPrototype) {
      if (writable == null ||
          typeof writable.write !== 'function' ||
          typeof writable.end !== 'function' ||
          typeof writable.destroy !== 'function' ||
          typeof writable.on !== 'function' ||
          typeof writable.removeListener !== 'function') {
        throw new ERR_INVALID_ARG_TYPE('writable', 'Writable', writable);
      }

      validateObject(options, 'options');
      const {
        backpressure = 'strict',
      } = options;
      validateBackpressure(backpressure);

      if (writable.writableObjectMode) {
        throw new ERR_INVALID_STATE(
          'Cannot create a stream/iter Writer from an object-mode Writable');
      }

      if (backpressure === 'drop-oldest') {
        throw new ERR_INVALID_ARG_VALUE('options.backpressure', backpressure,
                                        'drop-oldest is not supported for classic stream.Writable');
      }

      let cachedByBackpressure = fromWritableCache.get(writable);
      if (cachedByBackpressure !== undefined) {
        const cached = cachedByBackpressure.get(backpressure);
        if (cached !== undefined) return cached;
      } else {
        cachedByBackpressure = new SafeMap();
        fromWritableCache.set(writable, cachedByBackpressure);
      }

      const hwm = writable.writableHighWaterMark ?? 16384;
      let totalBytes = 0;
      let errored = false;
      let error;
      let ending = false;
      let endStarted = false;
      let pendingEnd;
      let needsDrain = false;
      let finished = false;
      let pendingWrites = new RingBuffer();
      let drainWaiters = [];
      let drainListenerInstalled = false;
      let terminalListenersInstalled = false;

      function installDrainListener() {
        if (drainListenerInstalled) return;
        drainListenerInstalled = true;
        writable.on('drain', onDrain);
      }

      function removeDrainListenerIfIdle() {
        if (!drainListenerInstalled ||
            pendingWrites.length !== 0 ||
            drainWaiters.length !== 0) {
          return;
        }
        drainListenerInstalled = false;
        writable.removeListener('drain', onDrain);
      }

      function removeTerminalListeners() {
        if (!terminalListenersInstalled) return;
        terminalListenersInstalled = false;
        writable.removeListener('error', onError);
        writable.removeListener('finish', onFinish);
        writable.removeListener('close', onClose);
      }

      function cleanupPendingSignal(entry) {
        if (entry.signal === undefined) return;
        entry.signal.removeEventListener('abort', entry.onAbort);
        entry.signal = undefined;
        entry.onAbort = undefined;
      }

      function cleanup(
        reason,
        preserveReason = false,
        keepTerminalListeners = false,
      ) {
        const pending = drainWaiters;
        drainWaiters = [];
        for (let i = 0; i < pending.length; i++) {
          if (preserveReason) {
            pending[i].reject(reason);
          } else {
            pending[i].close();
          }
        }

        const writes = pendingWrites;
        pendingWrites = new RingBuffer();
        while (writes.length !== 0) {
          const entry = writes.shift();
          cleanupPendingSignal(entry);
          entry.reject(preserveReason ? reason : new AbortError());
        }

        if (drainListenerInstalled) {
          drainListenerInstalled = false;
          writable.removeListener('drain', onDrain);
        }
        if (!keepTerminalListeners) removeTerminalListeners();
      }

      function isUnderlyingWritable() {
        syncWritableError();

        return !errored && !finished &&
               !(writable.destroyed ?? false) &&
               !(writable.writableFinished ?? false) &&
               !(writable.writableEnded ?? false);
      }

      function isWritable() {
        return !ending && isUnderlyingWritable();
      }

      function isFull() {
        return needsDrain ||
               (writable.writableNeedDrain ?? false) ||
               (hwm > 0 && (writable.writableLength ?? 0) >= hwm);
      }

      function writeChunks(chunks) {
        let ok = true;
        for (let i = 0; i < chunks.length; i++) {
          const bytes = chunks[i];
          if (!writable.write(bytes)) {
            needsDrain = true;
            ok = false;
          }
          totalBytes += TypedArrayPrototypeGetByteLength(bytes);
        }
        return ok;
      }

      function writeBatch(chunks) {
        if (typeof writable.cork !== 'function' ||
            typeof writable.uncork !== 'function') {
          return writeChunks(chunks);
        }
        writable.cork();
        try {
          return writeChunks(chunks);
        } finally {
          writable.uncork();
        }
      }

      function maybeStartEnd() {
        if (ending && pendingWrites.length === 0) startEnd();
      }

      function settleDrainWaiters(value) {
        const pending = drainWaiters;
        drainWaiters = [];
        for (let i = 0; i < pending.length; i++) {
          pending[i].resolve(value);
        }
      }

      function flushPendingWrites() {
        while (pendingWrites.length !== 0 &&
               isUnderlyingWritable() &&
               !isFull()) {
          const entry = pendingWrites.shift();
          cleanupPendingSignal(entry);
          let ok;
          try {
            ok = writeBatch(entry.chunks);
          } catch (reason) {
            entry.reject(reason);
            continue;
          }
          if (errored) {
            entry.reject(error);
            break;
          }
          entry.resolve();
          if (!ok) break;
        }

        if (pendingWrites.length !== 0) installDrainListener();
        if (pendingWrites.length === 0) {
          if (ending) {
            settleDrainWaiters(false);
          } else if (isUnderlyingWritable() && !isFull()) {
            settleDrainWaiters(true);
          }
        }
        removeDrainListenerIfIdle();
        maybeStartEnd();
      }

      function queueWrite(chunks, signal) {
        const { promise, resolve, reject } = PromiseWithResolvers();
        const entry = {
          __proto__: null,
          chunks,
          resolve,
          reject,
          signal: undefined,
          onAbort: undefined,
        };
        pendingWrites.push(entry);
        installDrainListener();

        if (signal !== undefined) {
          entry.signal = signal;
          entry.onAbort = () => {
            const index = pendingWrites.indexOf(entry);

            if (index === -1) return;
            pendingWrites.removeAt(index);
            cleanupPendingSignal(entry);
            reject(signal.reason);
            removeDrainListenerIfIdle();
            flushPendingWrites();
          };
          onSignalAbort(signal, entry.onAbort);
        }

        return promise;
      }

      function onDrain() {
        needsDrain = false;
        flushPendingWrites();
      }

      function finishWithError(reason, keepTerminalListeners = false) {

        if (errored) return;
        errored = true;
        error = reason;
        ending = false;
        const end = pendingEnd;
        pendingEnd = undefined;
        cleanup(reason, true, keepTerminalListeners);
        end?.reject(reason);
      }

      function syncWritableError() {
        if (errored) return;
        const reason = writable.errored;
        if (reason !== undefined && reason !== null) {
          finishWithError(reason, true);
        }
      }

      function onError(reason) {
        if (errored) {
          removeTerminalListeners();
          return;
        }
        finishWithError(reason);
      }

      function onFinish() {
        if (errored || finished) return;
        finished = true;
        ending = false;
        const end = pendingEnd;
        pendingEnd = undefined;
        cleanup();
        end?.resolve(totalBytes);
      }

      function onClose() {
        syncWritableError();
        if (errored) {
          removeTerminalListeners();
          return;
        }

        if (writable.writableFinished ?? false) {
          onFinish();
          removeTerminalListeners();
          return;
        }

        finished = true;
        ending = false;
        const end = pendingEnd;
        pendingEnd = undefined;
        const reason = new AbortError();
        cleanup(reason, true);
        end?.reject(reason);
      }

      function startEnd() {

        if (endStarted || pendingEnd === undefined) return;
        endStarted = true;
        const end = pendingEnd;

        try {
          if (!(writable.writableEnded ?? false)) writable.end();
          syncWritableError();
          if (!errored && (writable.writableFinished ?? false)) onFinish();
        } catch (reason) {
          pendingEnd = undefined;
          ending = false;
          errored = true;
          error = reason;
          cleanup(reason, true, true);
          end.reject(reason);
          try {
            writable.destroy(toClassicError(reason));
          } catch {
            removeTerminalListeners();
          }
        }
      }

      writable.on('error', onError);
      writable.on('finish', onFinish);
      writable.on('close', onClose);
      terminalListenersInstalled = true;
      syncWritableError();
      if (!errored && (writable.writableFinished ?? false)) {
        onFinish();
      } else if (!errored && (writable.destroyed ?? false)) {
        onClose();
      }

      const writer = {
        __proto__: null,

        get canWrite() {
          if (!isWritable()) return null;
          return pendingWrites.length === 0 && !isFull();
        },

        writeSync(chunk) {
          toWriterUint8Array(chunk);
          return false;
        },

        writevSync(chunks) {
          convertChunks(chunks);
          return false;
        },

        write(chunk, options) {
          const bytes = toWriterUint8Array(chunk);
          const signal = getWriterSignal(options);
          syncWritableError();
          if (errored) return PromiseReject(error);
          if (!isWritable()) {
            return PromiseReject(new ERR_STREAM_WRITE_AFTER_END());
          }
          if (signal?.aborted) return PromiseReject(signal.reason);

          if (pendingWrites.length !== 0 || isFull()) {
            if (backpressure === 'drop-newest') {
              totalBytes += TypedArrayPrototypeGetByteLength(bytes);
              return PromiseResolve();
            }
            if (backpressure === 'strict' && pendingWrites.length !== 0) {
              return PromiseReject(new ERR_INVALID_STATE.RangeError(
                'Backpressure violation: too many pending writes. ' +
                'Await each write() call to respect backpressure.'));
            }
            return queueWrite([bytes], signal);
          }

          try {
            writeChunks([bytes]);
          } catch (reason) {
            return PromiseReject(reason);
          }
          if (errored) return PromiseReject(error);
          return PromiseResolve();
        },

        writev(chunks, options) {
          chunks = convertChunks(chunks);
          const signal = getWriterSignal(options);
          syncWritableError();
          if (errored) return PromiseReject(error);
          if (!isWritable()) {
            return PromiseReject(new ERR_STREAM_WRITE_AFTER_END());
          }
          if (signal?.aborted) return PromiseReject(signal.reason);
          if (chunks.length === 0) return PromiseResolve();

          if (pendingWrites.length !== 0 || isFull()) {
            if (backpressure === 'drop-newest') {
              for (let i = 0; i < chunks.length; i++) {
                totalBytes += TypedArrayPrototypeGetByteLength(chunks[i]);
              }
              return PromiseResolve();
            }
            if (backpressure === 'strict' && pendingWrites.length !== 0) {
              return PromiseReject(new ERR_INVALID_STATE.RangeError(
                'Backpressure violation: too many pending writes. ' +
                'Await each write() call to respect backpressure.'));
            }
            return queueWrite(chunks, signal);
          }

          try {
            writeBatch(chunks);
          } catch (reason) {
            return PromiseReject(reason);
          }

          if (errored) return PromiseReject(error);
          return PromiseResolve();
        },

        endSync() {
          return -1;
        },

        end(options) {
          const signal = getWriterSignal(options);
          syncWritableError();
          if (errored) return PromiseReject(error);
          if (signal?.aborted) return PromiseReject(signal.reason);
          if (pendingEnd) return raceWithSignal(pendingEnd.promise, signal);
          if ((writable.writableFinished ?? false) ||
              (writable.destroyed ?? false)) {
            cleanup();
            return raceWithSignal(PromiseResolve(totalBytes), signal);
          }

          pendingEnd = PromiseWithResolvers();
          const { promise } = pendingEnd;
          ending = true;
          maybeStartEnd();
          return raceWithSignal(promise, signal);
        },

        fail(reason) {
          syncWritableError();
          if (errored ||
              (writable.writableFinished ?? false) ||
              (writable.destroyed ?? false)) {
            return;
          }
          errored = true;
          error = reason;
          ending = false;
          pendingEnd?.reject(reason);
          pendingEnd = undefined;
          cleanup(reason, true, true);
          try {
            writable.destroy(toClassicError(reason));
          } catch (destroyError) {
            removeTerminalListeners();
            throw destroyError;
          }
        },

        [SymbolAsyncDispose]() {
          if (pendingEnd) return pendingEnd.promise;
          if (isWritable()) {
            this.fail();
          }
          return PromiseResolve();
        },

        [SymbolDispose]() {
          this.fail();
        },
      };

      writer[drainableProtocol] = function() {
        if (!isWritable()) return null;
        if (pendingWrites.length === 0 && !isFull()) {
          return PromiseResolve(true);
        }
        const { promise, resolve, reject } = PromiseWithResolvers();
        ArrayPrototypePush(drainWaiters, {
          __proto__: null,
          resolve,
          reject,
          close() { resolve(false); },
        });
        installDrainListener();
        return promise;
      };

      cachedByBackpressure.set(backpressure, writer);
      return writer;
    }

    function toWritable(writer) {
      if (typeof writer?.write !== 'function') {
        throw new ERR_INVALID_ARG_TYPE('writer', 'Writer', writer);
      }

      const WritableCtor = lazyWritable();

      const hasWriteSync = typeof writer.writeSync === 'function';
      const hasWritev = typeof writer.writev === 'function';
      const hasWritevSync = hasWritev &&
                            typeof writer.writevSync === 'function';
      const hasEnd = typeof writer.end === 'function';
      const hasEndSync = hasEnd &&
                          typeof writer.endSync === 'function';
      const hasFail = typeof writer.fail === 'function';
      const hasDispose = typeof writer[SymbolDispose] === 'function';
      const hasAsyncDispose = typeof writer[SymbolAsyncDispose] === 'function';
      let writerEnded = false;
      const classicErrorReasons = new SafeWeakMap();

      function _write(chunk, encoding, cb) {
        const bytes = typeof chunk === 'string' ?
          Buffer.from(chunk, encoding) : chunk;
        if (hasWriteSync) {
          try {
            if (writer.writeSync(bytes)) {
              queueMicrotask(cb);
              return;
            }

          } catch (err) {
            cb(toClassicError(err, classicErrorReasons));
            return;
          }
        }
        try {
          PromisePrototypeThen(
            writer.write(bytes), () => cb(),
            (err) => cb(toClassicError(err, classicErrorReasons)));
        } catch (err) {
          cb(toClassicError(err, classicErrorReasons));
        }
      }

      function _writev(entries, cb) {
        const chunks = [];
        for (let i = 0; i < entries.length; i++) {
          const { chunk, encoding } = entries[i];
          chunks[i] = typeof chunk === 'string' ?
            Buffer.from(chunk, encoding) : chunk;
        }
        if (hasWritevSync) {
          try {
            if (writer.writevSync(chunks)) {
              queueMicrotask(cb);
              return;
            }

          } catch (err) {
            cb(toClassicError(err, classicErrorReasons));
            return;
          }
        }
        try {
          PromisePrototypeThen(
            writer.writev(chunks), () => cb(),
            (err) => cb(toClassicError(err, classicErrorReasons)));
        } catch (err) {
          cb(toClassicError(err, classicErrorReasons));
        }
      }

      function _final(cb) {
        if (!hasEnd) {
          writerEnded = true;
          queueMicrotask(cb);
          return;
        }
        if (hasEndSync) {
          try {
            const result = writer.endSync();
            if (result >= 0) {
              writerEnded = true;
              queueMicrotask(cb);
              return;
            }

          } catch (err) {
            cb(toClassicError(err, classicErrorReasons));
            return;
          }
        }
        try {
          PromisePrototypeThen(
            writer.end(), () => {
              writerEnded = true;
              cb();
            },
            (err) => cb(toClassicError(err, classicErrorReasons)));
        } catch (err) {
          cb(toClassicError(err, classicErrorReasons));
        }
      }

      function _destroy(err, cb) {
        if (!err && writerEnded) {
          cb();
          return;
        }

        let result;
        try {
          if (hasFail) {
            if (err) {
              const wrapped = classicErrorReasons.get(err);
              classicErrorReasons.delete(err);
              writer.fail(wrapped === undefined ? err : wrapped.reason);
            } else {
              writer.fail();
            }
          } else if (hasDispose) {
            writer[SymbolDispose]();
          } else if (hasAsyncDispose) {
            result = writer[SymbolAsyncDispose]();
          }
        } catch (error) {
          cb(err || toClassicError(error, classicErrorReasons));
          return;
        }

        if (result !== undefined) {
          PromisePrototypeThen(
            PromiseResolve(result),
            () => cb(err),
            (error) => cb(err || toClassicError(error, classicErrorReasons)));
          return;
        }
        cb(err);
      }

      const writableOptions = {
        __proto__: null,
        write: _write,
        final: _final,
        destroy: _destroy,
      };

      if (hasWritev) {
        writableOptions.writev = _writev;
      }

      return new WritableCtor(writableOptions);
    }

    module.exports = {

      createBatchedAsyncIterator,
      normalizeBatch,

      fromReadable,
      fromWritable,
      toReadable,
      toReadableSync,
      toWritable,
    };
  },

  "internal/streams/iter/consumers": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayBufferIsView,
      ArrayBufferPrototypeGetByteLength,
      ArrayBufferPrototypeSlice,
      ArrayPrototypeMap,
      ArrayPrototypePush,
      ArrayPrototypeShift,
      ArrayPrototypeSlice,
      FunctionPrototypeCall,
      Promise,
      PromisePrototypeThen,
      SafePromiseAllReturnVoid,
      SafeSet,
      Symbol,
      SymbolAsyncIterator,
      TypedArrayPrototypeGetBuffer,
      TypedArrayPrototypeGetByteLength,
      TypedArrayPrototypeGetByteOffset,
      TypedArrayPrototypeSet,
      Uint8Array,
    } = primordials;

    const {
      codes: {
        ERR_INVALID_ARG_VALUE,
        ERR_OUT_OF_RANGE,
      },
    } = require('internal/errors');
    const { TextDecoder } = require('internal/encoding');
    const {
      validateFunction,
    } = require('internal/validators');

    const {
      markPromiseAsHandled,
    } = internalBinding('util');

    const {
      from,
      fromSync,
      isAsyncIterable,
      isSyncIterable,
    } = require('internal/streams/iter/from');

    const {
      concatBytes,
      createBatchEntry,
      getProtocolMethod,
      validateBatchEntry,
      yieldAbortable,
    } = require('internal/streams/iter/utils');

    const {
      drainableProtocol,
      toAsyncStreamable,
      toStreamable,
    } = require('internal/streams/iter/types');
    const {
      converters,
    } = require('internal/streams/iter/webidl');

    const {
      isAnyArrayBuffer,
      isSharedArrayBuffer,
    } = require('internal/util/types');

    function isMergeOptions(value) {
      return (
        value !== null &&
        typeof value === 'object' &&
        !ArrayBufferIsView(value) &&
        typeof value[toStreamable] !== 'function' &&
        typeof value[toAsyncStreamable] !== 'function' &&
        !isAsyncIterable(value) &&
        !isSyncIterable(value) &&
        !isAnyArrayBuffer(value)
      );
    }

    function flattenBatchEntries(entries) {
      const chunks = [];
      for (let i = 0; i < entries.length; i++) {
        const batch = validateBatchEntry(entries[i]);
        for (let j = 0; j < batch.length; j++) {
          ArrayPrototypePush(chunks, batch[j]);
        }
      }
      return chunks;
    }

    function collectSync(source, limit) {

      const normalized = fromSync(source);
      const entries = [];
      let totalBytes = 0;

      for (const batch of normalized) {
        const entry = createBatchEntry(batch);
        if (limit !== undefined) {
          for (let i = 0; i < entry.views.length; i++) {
            totalBytes += entry.views[i].byteLength;
            if (totalBytes > limit) {
              throw new ERR_OUT_OF_RANGE('totalBytes', `<= ${limit}`, totalBytes);
            }
          }
        }
        ArrayPrototypePush(entries, entry);
      }

      return flattenBatchEntries(entries);
    }

    async function collectAsync(source, signal, limit) {
      signal?.throwIfAborted();

      const normalized = from(source);
      const entries = [];

      if (!signal && limit === undefined) {
        for await (const batch of normalized) {
          ArrayPrototypePush(entries, createBatchEntry(batch));
        }
        return flattenBatchEntries(entries);
      }

      let totalBytes = 0;
      const iterable = signal ? yieldAbortable(normalized, signal) : normalized;

      for await (const batch of iterable) {
        signal?.throwIfAborted();
        const entry = createBatchEntry(batch);
        if (limit !== undefined) {
          for (let i = 0; i < entry.views.length; i++) {
            totalBytes += entry.views[i].byteLength;
            if (totalBytes > limit) {
              throw new ERR_OUT_OF_RANGE('totalBytes', `<= ${limit}`, totalBytes);
            }
          }
        }
        ArrayPrototypePush(entries, entry);
      }

      return flattenBatchEntries(entries);
    }

    function toArrayBuffer(data) {
      const byteOffset = TypedArrayPrototypeGetByteOffset(data);
      const byteLength = TypedArrayPrototypeGetByteLength(data);
      const buffer = TypedArrayPrototypeGetBuffer(data);
      if (isSharedArrayBuffer(buffer)) {
        const copy = new Uint8Array(byteLength);
        TypedArrayPrototypeSet(copy, data);
        return TypedArrayPrototypeGetBuffer(copy);
      }
      if (byteOffset === 0 &&
          byteLength === ArrayBufferPrototypeGetByteLength(buffer)) {
        return buffer;
      }
      return ArrayBufferPrototypeSlice(buffer, byteOffset,
                                       byteOffset + byteLength);
    }

    const kNullPrototype = { __proto__: null };

    function bytesSync(source, options = kNullPrototype) {
      options = converters.ConsumeSyncOptions(options, {
        __proto__: null,
        context: 'options',
      });
      return concatBytes(collectSync(source, options.limit));
    }

    function textSync(source, options = kNullPrototype) {
      options = converters.TextConsumeSyncOptions(options, {
        __proto__: null,
        context: 'options',
      });
      try {
        new TextDecoder(options.encoding);
      } catch {
        throw new ERR_INVALID_ARG_VALUE.RangeError(
          'options.encoding', options.encoding);
      }
      const data = concatBytes(collectSync(source, options.limit));
      const decoder = new TextDecoder(options.encoding, {
        __proto__: null,
        fatal: true,
      });
      return decoder.decode(data);
    }

    function arrayBufferSync(source, options = kNullPrototype) {
      options = converters.ConsumeSyncOptions(options, {
        __proto__: null,
        context: 'options',
      });
      return toArrayBuffer(concatBytes(collectSync(source, options.limit)));
    }

    function arraySync(source, options = kNullPrototype) {
      options = converters.ConsumeSyncOptions(options, {
        __proto__: null,
        context: 'options',
      });
      return collectSync(source, options.limit);
    }

    async function bytes(source, options = kNullPrototype) {
      options = converters.ConsumeOptions(options, {
        __proto__: null,
        context: 'options',
      });
      const chunks = await collectAsync(source, options.signal, options.limit);
      return concatBytes(chunks);
    }

    async function text(source, options = kNullPrototype) {
      options = converters.TextConsumeOptions(options, {
        __proto__: null,
        context: 'options',
      });
      try {
        new TextDecoder(options.encoding);
      } catch {
        throw new ERR_INVALID_ARG_VALUE.RangeError(
          'options.encoding', options.encoding);
      }
      const chunks = await collectAsync(source, options.signal, options.limit);
      const data = concatBytes(chunks);
      const decoder = new TextDecoder(options.encoding, {
        __proto__: null,
        fatal: true,
      });
      return decoder.decode(data);
    }

    async function arrayBuffer(source, options = kNullPrototype) {
      options = converters.ConsumeOptions(options, {
        __proto__: null,
        context: 'options',
      });
      const chunks = await collectAsync(source, options.signal, options.limit);
      return toArrayBuffer(concatBytes(chunks));
    }

    async function array(source, options = kNullPrototype) {
      options = converters.ConsumeOptions(options, {
        __proto__: null,
        context: 'options',
      });
      return collectAsync(source, options.signal, options.limit);
    }

    function tap(callback) {
      validateFunction(callback, 'callback');
      return async (chunks, options) => {
        await callback(chunks, options);
        return chunks;
      };
    }

    function tapSync(callback) {
      validateFunction(callback, 'callback');
      return (chunks) => {
        callback(chunks);
        return chunks;
      };
    }

    function ondrain(drainable) {
      if (
        drainable === null ||
        drainable === undefined ||
        typeof drainable !== 'object'
      ) {
        return null;
      }

      const protocol = getProtocolMethod(drainable, drainableProtocol);
      return protocol === undefined ?
        null : FunctionPrototypeCall(protocol, drainable);
    }

    const kNoMergeError = Symbol('kNoMergeError');

    function merge(...args) {
      let sources;
      let options;

      if (args.length > 0 && isMergeOptions(args[args.length - 1])) {
        options = args[args.length - 1];
        sources = ArrayPrototypeSlice(args, 0, -1);
      } else {
        sources = args;
      }

      options = converters.MergeOptions(options, {
        __proto__: null,
        context: 'options',
      });

      const normalized = ArrayPrototypeMap(sources, (source) => from(source));

      return {
        __proto__: null,
        async *[SymbolAsyncIterator]() {
          const { signal } = options;

          signal?.throwIfAborted();

          if (normalized.length === 0) return;

          if (normalized.length === 1) {
            const source = signal !== undefined && isAsyncIterable(sources[0]) ?
              from(yieldAbortable(sources[0], signal)) :
              yieldAbortable(normalized[0], signal);
            for await (const batch of source) {
              yield batch;
            }
            return;
          }

          const ready = [];
          const pendingPulls = new SafeSet();
          let activeCount = normalized.length;
          let waitResolve = null;
          let onAbort;
          let stopped = false;

          if (signal) {
            onAbort = () => {
              if (waitResolve) {
                waitResolve();
                waitResolve = null;
              }
            };
            signal.addEventListener('abort', onAbort, {
              __proto__: null,
              once: true,
            });
          }

          const onSettled = (iterator, result) => {
            pendingPulls.delete(iterator);
            if (stopped) return;
            if (result.done) {
              activeCount--;
            } else {
              ArrayPrototypePush(ready, {
                __proto__: null,
                kind: 'value',
                iterator,
                value: result.value,
              });
            }
            if (waitResolve) {
              waitResolve();
              waitResolve = null;
            }
          };

          const onRejected = (iterator, reason) => {
            pendingPulls.delete(iterator);
            if (stopped) return;
            ArrayPrototypePush(ready, {
              __proto__: null,
              kind: 'error',
              reason,
            });
            if (waitResolve) {
              waitResolve();
              waitResolve = null;
            }
          };

          const iterators = [];
          for (let i = 0; i < normalized.length; i++) {
            const iterator = normalized[i][SymbolAsyncIterator]();
            ArrayPrototypePush(iterators, iterator);
            pendingPulls.add(iterator);
            PromisePrototypeThen(
              iterator.next(),
              (r) => onSettled(iterator, r),
              (reason) => onRejected(iterator, reason),
            );
          }

          let primaryError = kNoMergeError;
          try {
            while (activeCount > 0 || ready.length > 0) {
              signal?.throwIfAborted();

              while (ready.length > 0) {
                const item = ArrayPrototypeShift(ready);
                if (item.kind === 'error') {
                  throw item.reason;
                }
                yield item.value;
                pendingPulls.add(item.iterator);
                PromisePrototypeThen(
                  item.iterator.next(),
                  (r) => onSettled(item.iterator, r),
                  (reason) => onRejected(item.iterator, reason),
                );
              }

              if (activeCount > 0) {
                await new Promise((resolve) => {
                  waitResolve = resolve;
                  if (signal?.aborted) {
                    waitResolve = null;
                    resolve();
                  }
                });
              }
            }
          } catch (err) {
            primaryError = err;
          } finally {
            stopped = true;
            if (onAbort !== undefined) {
              signal.removeEventListener('abort', onAbort);
            }

            await cleanupIterators(
              iterators,
              primaryError,
              pendingPulls,
            );
          }
        },
      };
    }

    async function cleanupIterators(iterators, primaryError, pendingPulls) {
      let cleanupError = kNoMergeError;
      await SafePromiseAllReturnVoid(iterators, async (iterator) => {
        if (iterator.return) {
          try {
            const result = iterator.return();
            if (pendingPulls.has(iterator)) {
              markPromiseAsHandled(result);
            } else {
              await result;
            }
          } catch (err) {

            if (cleanupError === kNoMergeError) cleanupError = err;
          }
        }
      });
      if (cleanupError !== kNoMergeError) {
        if (primaryError !== kNoMergeError) {

          throw new SuppressedError(primaryError, cleanupError);
        }

        throw cleanupError;
      }
      if (primaryError !== kNoMergeError) {
        throw primaryError;
      }
    }

    module.exports = {
      array,
      arrayBuffer,
      arrayBufferSync,
      arraySync,
      bytes,
      bytesSync,
      merge,
      ondrain,
      tap,
      tapSync,
      text,
      textSync,
    };
  },

  "internal/streams/iter/duplex": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      SafePromiseAllReturnVoid,
      SymbolAsyncDispose,
      SymbolAsyncIterator,
    } = primordials;

    const {
      isConsumerReturnError,
      push,
    } = require('internal/streams/iter/push');
    const {
      converters,
    } = require('internal/streams/iter/webidl');

    function duplex(options = { __proto__: null }) {
      options = converters.DuplexOptions(options, {
        __proto__: null,
        context: 'options',
      });
      const { budget, backpressure, signal, a, b } = options;

      const { writer: aWriter, readable: bReadable } = push({
        budget: a?.budget ?? budget,
        backpressure: a?.backpressure ?? backpressure,
      });

      const { writer: bWriter, readable: aReadable } = push({
        budget: b?.budget ?? budget,
        backpressure: b?.backpressure ?? backpressure,
      });

      let cleanupSignal;
      const onClose = () => cleanupSignal?.();
      const channelA = createDuplexChannel(aWriter, aReadable, onClose);
      const channelB = createDuplexChannel(bWriter, bReadable, onClose);

      if (signal) {
        const abortBoth = () => {
          const reason = signal.reason;
          aWriter.fail(reason);
          bWriter.fail(reason);
          cleanupSignal?.();
        };
        cleanupSignal = () => {
          signal.removeEventListener('abort', abortBoth);
          cleanupSignal = undefined;
        };
        if (signal.aborted) {
          abortBoth();
        } else {
          signal.addEventListener('abort', abortBoth,
                                  { __proto__: null, once: true });
        }
      }

      return [channelA, channelB];
    }

    function createDuplexChannel(writer, readable, onClose) {

      const closeIterator = readable[SymbolAsyncIterator]();
      let closePromise;

      return {
        __proto__: null,
        get writer() { return writer; },
        get readable() { return readable; },
        close() {
          closePromise ??= closeDuplexChannel(writer, closeIterator, onClose);
          return closePromise;
        },
        [SymbolAsyncDispose]() {
          return this.close();
        },
      };
    }

    async function closeDuplexChannel(writer, closeIterator, onClose) {
      try {
        const result = writer.endSync();
        const endPromise = result < 0 ? writer.end() : undefined;
        const returnPromise = closeIterator.return();

        if (endPromise !== undefined) {
          try {
            await SafePromiseAllReturnVoid([endPromise, returnPromise]);
          } catch (error) {
            if (!isConsumerReturnError(error)) throw error;
          }
        } else {
          await returnPromise;
        }
      } finally {
        onClose();
      }
    }

    module.exports = {
      duplex,
    };
  },

  "internal/streams/iter/from": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayBufferIsView,
      ArrayIsArray,
      ArrayPrototypeEvery,
      ArrayPrototypePush,
      ArrayPrototypeSlice,
      DataViewPrototypeGetBuffer,
      DataViewPrototypeGetByteLength,
      DataViewPrototypeGetByteOffset,
      FunctionPrototypeCall,
      PromisePrototypeThen,
      PromiseResolve,
      PromiseWithResolvers,
      SafePromiseRace,
      Symbol,
      SymbolAsyncIterator,
      SymbolIterator,
      TypedArrayPrototypeGetBuffer,
      TypedArrayPrototypeGetByteLength,
      TypedArrayPrototypeGetByteOffset,
      Uint8Array,
    } = primordials;

    const { markPromiseAsHandled } = internalBinding('util');

    const {
      codes: {
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_RETURN_VALUE,
      },
    } = require('internal/errors');
    const { lazyDOMException } = require('internal/util');

    const {
      isAnyArrayBuffer,
      isPromise,
      isTypedArray,
      isUint8Array,
    } = require('internal/util/types');

    const {
      kValidatedSource,
      toStreamable,
      toAsyncStreamable,
    } = require('internal/streams/iter/types');

    const {
      getProtocolMethod,
      toUint8Array,
    } = require('internal/streams/iter/utils');

    const FROM_BATCH_SIZE = 128;
    const kNormalizationCancelled = Symbol('kNormalizationCancelled');

    function createNormalizationContext() {
      return {
        __proto__: null,
        cancelled: false,
        reason: undefined,
        resolve: null,
        suppressCleanup: false,
      };
    }

    function cancelNormalization(context, reason, suppressCleanup = false) {
      if (context.cancelled) return;
      context.cancelled = true;
      context.reason = reason;
      context.suppressCleanup = suppressCleanup;
      context.resolve?.(kNormalizationCancelled);
    }

    function throwIfNormalizationCancelled(context) {
      if (context?.cancelled) throw context.reason;
    }

    async function waitForNormalization(value, context) {
      if (context === undefined) return value;
      const { promise, resolve } = PromiseWithResolvers();
      if (context.cancelled) {
        resolve(kNormalizationCancelled);
      } else {
        context.resolve = resolve;
      }
      try {
        const result = await SafePromiseRace([
          PromiseResolve(value),
          promise,
        ]);
        throwIfNormalizationCancelled(context);
        return result;
      } finally {
        if (context.resolve === resolve) context.resolve = null;
      }
    }

    function createNormalizationIterator(createIterator) {
      const context = createNormalizationContext();
      const iterator = createIterator(context);
      return {
        __proto__: null,
        next(value) {
          return FunctionPrototypeCall(iterator.next, iterator, value);
        },
        return(value) {
          cancelNormalization(
            context, lazyDOMException('Aborted', 'AbortError'));
          return FunctionPrototypeCall(iterator.return, iterator, value);
        },
        throw(error) {
          cancelNormalization(context, error, true);
          return FunctionPrototypeCall(iterator.throw, iterator, error);
        },
        [SymbolAsyncIterator]() {
          return this;
        },
      };
    }

    function createNormalizationSource(createIterator) {
      return {
        __proto__: null,
        [SymbolAsyncIterator]() {
          return createNormalizationIterator(createIterator);
        },
      };
    }

    function isPrimitiveChunk(value) {
      return typeof value === 'string' || isAnyArrayBuffer(value) || ArrayBufferIsView(value);
    }

    function isSyncIterable(value) {

      return typeof value !== 'string' &&
          typeof value?.[SymbolIterator] === 'function';
    }

    function isAsyncIterable(value) {
      return typeof value?.[SymbolAsyncIterator] === 'function';
    }

    function primitiveToUint8Array(chunk) {
      if (typeof chunk === 'string') {
        return toUint8Array(chunk);
      }
      if (isAnyArrayBuffer(chunk)) {
        return new Uint8Array(chunk);
      }
      if (isUint8Array(chunk)) {
        return chunk;
      }

      return arrayBufferViewToUint8Array(chunk);
    }

    function arrayBufferViewToUint8Array(chunk) {
      if (isTypedArray(chunk)) {
        return new Uint8Array(
          TypedArrayPrototypeGetBuffer(chunk),
          TypedArrayPrototypeGetByteOffset(chunk),
          TypedArrayPrototypeGetByteLength(chunk),
        );
      }
      return new Uint8Array(
        DataViewPrototypeGetBuffer(chunk),
        DataViewPrototypeGetByteOffset(chunk),
        DataViewPrototypeGetByteLength(chunk),
      );
    }

    function* normalizeSyncValue(value) {

      if (isPrimitiveChunk(value)) {
        yield primitiveToUint8Array(value);
        return;
      }

      const streamableMethod = getProtocolMethod(value, toStreamable);
      if (streamableMethod !== undefined) {
        const result = FunctionPrototypeCall(streamableMethod, value);
        yield* normalizeSyncValue(result);
        return;
      }

      if (ArrayIsArray(value)) {
        for (let i = 0; i < value.length; i++) {
          yield* normalizeSyncValue(value[i]);
        }
        return;
      }

      if (isSyncIterable(value)) {
        for (const item of value) {
          yield* normalizeSyncValue(item);
        }
        return;
      }

      throw new ERR_INVALID_ARG_TYPE(
        'value',
        ['string', 'ArrayBuffer', 'ArrayBufferView', 'Iterable', 'toStreamable'],
        value,
      );
    }

    function isUint8ArrayBatch(value) {
      if (!ArrayIsArray(value)) return false;
      const len = value.length;
      if (len === 0) return true;

      if (len === 1) return isUint8Array(value[0]);

      if (!isUint8Array(value[0]) || !isUint8Array(value[len - 1])) return false;
      if (len === 2) return true;
      for (let i = 1; i < len - 1; i++) {
        if (!isUint8Array(value[i])) return false;
      }
      return true;
    }

    function* yieldBoundedBatch(batch) {
      if (batch.length === 0) {
        return;
      }
      if (batch.length <= FROM_BATCH_SIZE) {
        yield batch;
        return;
      }
      for (let i = 0; i < batch.length; i += FROM_BATCH_SIZE) {
        yield ArrayPrototypeSlice(batch, i, i + FROM_BATCH_SIZE);
      }
    }

    function* normalizeSyncSource(source) {
      let batch = [];

      for (const value of source) {

        if (isUint8ArrayBatch(value)) {
          if (batch.length > 0) {
            yield batch;
            batch = [];
          }
          yield* yieldBoundedBatch(value);
          continue;
        }

        if (isUint8Array(value)) {
          ArrayPrototypePush(batch, value);
          if (batch.length === FROM_BATCH_SIZE) {
            yield batch;
            batch = [];
          }
          continue;
        }

        if (batch.length > 0) {
          yield batch;
          batch = [];
        }
        let valueBatch = [];
        for (const chunk of normalizeSyncValue(value)) {
          ArrayPrototypePush(valueBatch, chunk);
          if (valueBatch.length === FROM_BATCH_SIZE) {
            yield valueBatch;
            valueBatch = [];
          }
        }
        if (valueBatch.length > 0) {
          yield valueBatch;
        }
      }

      if (batch.length > 0) {
        yield batch;
      }
    }

    function yieldNormalizationAbortable(source, context) {
      if (context === undefined) return source;
      return {
        __proto__: null,
        [SymbolAsyncIterator]() {
          const iteratorMethod = source[SymbolAsyncIterator];
          const iterator = FunctionPrototypeCall(iteratorMethod, source);
          const nextMethod = iterator.next;
          let completed = false;
          let closed = false;
          let reading = false;

          async function closeSource(suppressError) {
            if (closed) return;
            closed = true;
            completed = true;

            if (suppressError) {
              try {
                const returnMethod = iterator.return;
                if (typeof returnMethod === 'function') {
                  const cleanup = PromisePrototypeThen(
                    PromiseResolve(),
                    () => FunctionPrototypeCall(returnMethod, iterator));
                  markPromiseAsHandled(cleanup);
                }
              } catch {

              }
              return;
            }

            const returnMethod = iterator.return;
            if (typeof returnMethod === 'function') {
              const result = await FunctionPrototypeCall(returnMethod, iterator);
              if ((typeof result !== 'object' && typeof result !== 'function') ||
                  result === null) {
                throw new ERR_INVALID_RETURN_VALUE(
                  'an object', 'iterator.return()', result);
              }
            }
          }

          return {
            __proto__: null,
            async next() {
              if (completed) {
                return { __proto__: null, done: true, value: undefined };
              }
              throwIfNormalizationCancelled(context);
              reading = true;

              try {
                const next = FunctionPrototypeCall(nextMethod, iterator);
                const result = await waitForNormalization(next, context);
                if ((typeof result !== 'object' && typeof result !== 'function') ||
                    result === null) {
                  throw new ERR_INVALID_RETURN_VALUE(
                    'an object', 'iterator.next()', result);
                }
                if (result.done) {
                  reading = false;
                  throwIfNormalizationCancelled(context);
                  completed = true;
                  closed = true;
                  return { __proto__: null, done: true, value: result.value };
                }
                const value = result.value;
                reading = false;
                throwIfNormalizationCancelled(context);
                return { __proto__: null, done: false, value };
              } catch (error) {
                if (context.cancelled) await closeSource(true);
                reading = false;
                throw error;
              }
            },
            async return(value) {
              await closeSource(
                context.suppressCleanup || (context.cancelled && reading));
              return { __proto__: null, done: true, value };
            },
            async throw(error) {
              await closeSource(
                context.suppressCleanup || (context.cancelled && reading));
              throw error;
            },
            [SymbolAsyncIterator]() {
              return this;
            },
          };
        },
      };
    }

    async function* normalizeAsyncValue(
      value, allowNestedAsyncStreamables = true, context) {
      throwIfNormalizationCancelled(context);

      if (isPromise(value)) {
        const resolved = await waitForNormalization(value, context);
        yield* normalizeAsyncValue(
          resolved, allowNestedAsyncStreamables, context);
        return;
      }

      if (isPrimitiveChunk(value)) {
        yield primitiveToUint8Array(value);
        return;
      }

      const hasDisallowedAsyncIterator =
        !allowNestedAsyncStreamables && isAsyncIterable(value);
      const asyncStreamableMethod = hasDisallowedAsyncIterator ?
        undefined : getProtocolMethod(value, toAsyncStreamable);
      if (hasDisallowedAsyncIterator ||
          (!allowNestedAsyncStreamables && asyncStreamableMethod !== undefined)) {
        throw new ERR_INVALID_ARG_TYPE(
          'value',
          ['string', 'ArrayBuffer', 'ArrayBufferView', 'Iterable', 'toStreamable'],
          value,
        );
      }

      if (asyncStreamableMethod !== undefined) {
        const result = FunctionPrototypeCall(asyncStreamableMethod, value);
        if (isPromise(result)) {
          yield* normalizeAsyncValue(
            await waitForNormalization(result, context),
            allowNestedAsyncStreamables,
            context);
        } else {
          yield* normalizeAsyncValue(
            result, allowNestedAsyncStreamables, context);
        }
        return;
      }

      const streamableMethod = getProtocolMethod(value, toStreamable);
      if (streamableMethod !== undefined) {
        const result = FunctionPrototypeCall(streamableMethod, value);
        yield* normalizeAsyncValue(result, allowNestedAsyncStreamables, context);
        return;
      }

      if (ArrayIsArray(value)) {
        for (let i = 0; i < value.length; i++) {
          yield* normalizeAsyncValue(
            value[i], allowNestedAsyncStreamables, context);
        }
        return;
      }

      if (isAsyncIterable(value)) {
        const iterable = yieldNormalizationAbortable(value, context);
        for await (const item of iterable) {
          yield* normalizeAsyncValue(item, allowNestedAsyncStreamables, context);
        }
        return;
      }

      if (isSyncIterable(value)) {
        for (const item of value) {
          yield* normalizeAsyncValue(item, allowNestedAsyncStreamables, context);
        }
        return;
      }

      throw new ERR_INVALID_ARG_TYPE(
        'value',
        ['string', 'ArrayBuffer', 'ArrayBufferView', 'Iterable', 'AsyncIterable',
         'toStreamable', 'toAsyncStreamable'],
        value,
      );
    }

    async function* normalizeAsyncSource(source, context) {
      throwIfNormalizationCancelled(context);

      if (isAsyncIterable(source)) {
        const iterable = yieldNormalizationAbortable(source, context);
        for await (const value of iterable) {

          if (isUint8ArrayBatch(value)) {
            if (value.length > 0) {
              yield value;
            }
            continue;
          }

          if (isUint8Array(value)) {
            yield [value];
            continue;
          }

          let batch = [];
          for await (const chunk of normalizeAsyncValue(value, true, context)) {
            ArrayPrototypePush(batch, chunk);
            if (batch.length === FROM_BATCH_SIZE) {
              yield batch;
              batch = [];
            }
          }
          if (batch.length > 0) {
            yield batch;
          }
        }
        return;
      }

      if (isSyncIterable(source)) {
        let batch = [];

        for (const value of source) {
          throwIfNormalizationCancelled(context);

          if (isUint8ArrayBatch(value)) {

            if (batch.length > 0) {
              yield batch;
              batch = [];
            }
            yield* yieldBoundedBatch(value);
            continue;
          }

          if (isUint8Array(value)) {
            ArrayPrototypePush(batch, value);
            if (batch.length === FROM_BATCH_SIZE) {
              yield batch;
              batch = [];
            }
            continue;
          }

          if (batch.length > 0) {
            yield batch;
            batch = [];
          }
          let asyncBatch = [];
          for await (const chunk of normalizeAsyncValue(value, false, context)) {
            ArrayPrototypePush(asyncBatch, chunk);
            if (asyncBatch.length === FROM_BATCH_SIZE) {
              yield asyncBatch;
              asyncBatch = [];
            }
          }
          if (asyncBatch.length > 0) {
            yield asyncBatch;
          }
        }

        if (batch.length > 0) {
          yield batch;
        }
        return;
      }

      throw new ERR_INVALID_ARG_TYPE(
        'source',
        ['Iterable', 'AsyncIterable'],
        source,
      );
    }

    async function* normalizeAsyncStreamableResult(result, context) {
      const resolved = await waitForNormalization(result, context);
      const source = resolved?.[kValidatedSource] ? resolved : from(resolved);
      yield* yieldNormalizationAbortable(source, context);
    }

    function fromSync(input) {
      if (input == null) {
        throw new ERR_INVALID_ARG_TYPE('input', 'a non-null value', input);
      }

      if (isPrimitiveChunk(input)) {
        const chunk = primitiveToUint8Array(input);
        return {
          __proto__: null,
          *[SymbolIterator]() {
            yield [chunk];
          },
        };
      }

      const streamableMethod = getProtocolMethod(input, toStreamable);
      if (streamableMethod !== undefined) {
        return fromSync(FunctionPrototypeCall(streamableMethod, input));
      }

      if (ArrayIsArray(input)) {
        if (input.length === 0) {
          return {
            __proto__: null,
            *[SymbolIterator]() {

            },
          };
        }

        if (isUint8Array(input[0])) {
          const allUint8 = ArrayPrototypeEvery(input, isUint8Array);
          if (allUint8) {
            const batch = input;
            return {
              __proto__: null,
              *[SymbolIterator]() {
                if (batch.length <= FROM_BATCH_SIZE) {
                  yield batch;
                } else {
                  for (let i = 0; i < batch.length; i += FROM_BATCH_SIZE) {
                    yield ArrayPrototypeSlice(batch, i, i + FROM_BATCH_SIZE);
                  }
                }
              },
            };
          }
        }
      }

      const isIterable = isSyncIterable(input);

      if (!isIterable && isAsyncIterable(input)) {
        throw new ERR_INVALID_ARG_TYPE(
          'input',
          'a synchronous input (not AsyncIterable)',
          input,
        );
      }
      if (!isIterable &&
          typeof input === 'object' &&
          input !== null &&
          typeof input.then === 'function') {
        throw new ERR_INVALID_ARG_TYPE(
          'input',
          'a synchronous input (not Promise)',
          input,
        );
      }

      if (!isIterable) {
        throw new ERR_INVALID_ARG_TYPE(
          'input',
          ['string', 'ArrayBuffer', 'ArrayBufferView', 'Iterable', 'toStreamable'],
          input,
        );
      }

      return {
        __proto__: null,
        *[SymbolIterator]() {
          yield* normalizeSyncSource(input);
        },
      };
    }

    function from(input) {
      if (input == null) {
        throw new ERR_INVALID_ARG_TYPE('input', 'a non-null value', input);
      }

      if (isPrimitiveChunk(input)) {
        const chunk = primitiveToUint8Array(input);
        return {
          __proto__: null,
          async *[SymbolAsyncIterator]() {
            yield [chunk];
          },
        };
      }

      const asyncStreamableMethod = getProtocolMethod(input, toAsyncStreamable);
      if (asyncStreamableMethod !== undefined) {
        let result = FunctionPrototypeCall(asyncStreamableMethod, input);
        if (isPromise(result)) {
          result = PromisePrototypeThen(result, undefined, undefined);
          markPromiseAsHandled(result);
        }

        if (result?.[kValidatedSource]) {
          return result;
        }
        return createNormalizationSource(
          (context) => normalizeAsyncStreamableResult(result, context));
      }

      const streamableMethod = getProtocolMethod(input, toStreamable);
      if (streamableMethod !== undefined) {
        return from(FunctionPrototypeCall(streamableMethod, input));
      }

      if (input[kValidatedSource]) {
        return input;
      }

      if (ArrayIsArray(input)) {
        if (input.length === 0) {
          return {
            __proto__: null,
            async *[SymbolAsyncIterator]() {

            },
          };
        }
        if (isUint8Array(input[0])) {
          const allUint8 = ArrayPrototypeEvery(input, isUint8Array);
          if (allUint8) {
            const batch = input;
            return {
              __proto__: null,
              async *[SymbolAsyncIterator]() {
                if (batch.length <= FROM_BATCH_SIZE) {
                  yield batch;
                } else {
                  for (let i = 0; i < batch.length; i += FROM_BATCH_SIZE) {
                    yield ArrayPrototypeSlice(batch, i, i + FROM_BATCH_SIZE);
                  }
                }
              },
            };
          }
        }
      }

      if (!isSyncIterable(input) && !isAsyncIterable(input)) {
        throw new ERR_INVALID_ARG_TYPE(
          'input',
          ['string', 'ArrayBuffer', 'ArrayBufferView', 'Iterable',
           'AsyncIterable', 'toStreamable', 'toAsyncStreamable'],
          input,
        );
      }

      return createNormalizationIterator(
        (context) => normalizeAsyncSource(input, context));
    }

    module.exports = {
      arrayBufferViewToUint8Array,
      from,
      fromSync,
      isAsyncIterable,
      isPrimitiveChunk,
      isSyncIterable,
      isUint8ArrayBatch,
      normalizeAsyncSource,
      normalizeAsyncValue,
      normalizeSyncSource,
      normalizeSyncValue,
      primitiveToUint8Array,
    };
  },

  "internal/streams/iter/pull": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayBufferIsView,
      ArrayPrototypePush,
      ArrayPrototypeSlice,
      FunctionPrototypeCall,
      PromisePrototypeThen,
      PromiseResolve,
      SymbolAsyncIterator,
      SymbolIterator,
      Uint8Array,
    } = primordials;

    const {
      codes: {
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_ARG_VALUE,
        ERR_INVALID_STATE,
        ERR_OUT_OF_RANGE,
      },
    } = require('internal/errors');
    const { lazyDOMException } = require('internal/util');
    const {
      isAnyArrayBuffer,
      isPromise,
      isUint8Array,
    } = require('internal/util/types');
    const {
      AbortController,
      AbortSignal,
      abortSignal,
    } = require('internal/abort_controller');

    const {
      arrayBufferViewToUint8Array,
      from,
      fromSync,
      isSyncIterable,
      isAsyncIterable,
      isUint8ArrayBatch,
    } = require('internal/streams/iter/from');

    const {
      createBatchEntry,
      isTransformObject,
      parsePullArgs,
      snapshotTransform,
      toUint8Array,
      validateBatchEntry,
      validateByteView,
      yieldAbortable,
    } = require('internal/streams/iter/utils');
    const {
      converters,
    } = require('internal/streams/iter/webidl');

    const {
      kValidatedTransform,
    } = require('internal/streams/iter/types');

    const { markPromiseAsHandled } = internalBinding('util');

    function hasMethod(value, name) {
      return typeof value?.[name] === 'function';
    }

    function parsePipeToArgs(args, requiredMethod) {
      if (args.length === 0) {
        throw new ERR_INVALID_ARG_VALUE('args', args, 'pipeTo requires a writer argument');
      }

      let options;
      let writerIndex = args.length - 1;

      const last = args[args.length - 1];
      if (snapshotTransform(last) === undefined &&
          !hasMethod(last, requiredMethod)) {
        options = last;
        writerIndex = args.length - 2;
      }

      if (writerIndex < 0) {
        throw new ERR_INVALID_ARG_VALUE('args', args, 'pipeTo requires a writer argument');
      }

      const writer = args[writerIndex];
      if (!hasMethod(writer, requiredMethod)) {
        throw new ERR_INVALID_ARG_TYPE(
          'writer', `object with a ${requiredMethod} method`, writer);
      }

      const transforms = ArrayPrototypeSlice(args, 0, writerIndex);
      for (let i = 0; i < transforms.length; i++) {
        const transform = snapshotTransform(transforms[i]);
        if (transform === undefined) {
          throw new ERR_INVALID_ARG_TYPE(
            `transforms[${i}]`, ['Function', 'Object with transform()'],
            transforms[i]);
        }
        transforms[i] = transform;
      }

      return {
        __proto__: null,
        transforms,
        writer,
        options,
      };
    }

    function* flattenTransformYieldSync(value) {
      if (isUint8Array(value)) {
        yield value;
        return;
      }
      if (typeof value === 'string') {
        yield toUint8Array(value);
        return;
      }
      if (isAnyArrayBuffer(value)) {
        yield new Uint8Array(value);
        return;
      }
      if (ArrayBufferIsView(value)) {
        yield arrayBufferViewToUint8Array(value);
        return;
      }

      if (isSyncIterable(value)) {
        for (const item of value) {
          yield* flattenTransformYieldSync(item);
        }
        return;
      }
      throw new ERR_INVALID_ARG_TYPE(
        'value',
        ['Uint8Array', 'string', 'ArrayBuffer', 'ArrayBufferView', 'Iterable'],
        value);
    }

    async function* flattenTransformYieldAsync(value) {
      if (isUint8Array(value)) {
        yield value;
        return;
      }
      if (typeof value === 'string') {
        yield toUint8Array(value);
        return;
      }
      if (isAnyArrayBuffer(value)) {
        yield new Uint8Array(value);
        return;
      }
      if (ArrayBufferIsView(value)) {
        yield arrayBufferViewToUint8Array(value);
        return;
      }

      if (isAsyncIterable(value)) {
        for await (const item of value) {
          yield* flattenTransformYieldAsync(item);
        }
        return;
      }

      if (isSyncIterable(value)) {
        for (const item of value) {
          yield* flattenTransformYieldSync(item);
        }
        return;
      }
      throw new ERR_INVALID_ARG_TYPE(
        'value',
        ['Uint8Array', 'string', 'ArrayBuffer', 'ArrayBufferView',
         'Iterable', 'AsyncIterable'],
        value);
    }

    function* processTransformResultSync(result) {
      if (result === null) {
        return;
      }

      if (isUint8Array(result)) {
        yield [result];
        return;
      }

      if (typeof result === 'string') {
        yield [toUint8Array(result)];
        return;
      }

      if (isAnyArrayBuffer(result)) {
        yield [new Uint8Array(result)];
        return;
      }
      if (ArrayBufferIsView(result)) {
        yield [arrayBufferViewToUint8Array(result)];
        return;
      }

      if (isUint8ArrayBatch(result)) {
        if (result.length > 0) {
          yield result;
        }
        return;
      }

      if (isSyncIterable(result)) {
        const batch = [];
        for (const item of result) {
          for (const chunk of flattenTransformYieldSync(item)) {
            ArrayPrototypePush(batch, chunk);
          }
        }
        if (batch.length > 0) {
          yield batch;
        }
        return;
      }
      throw new ERR_INVALID_ARG_TYPE(
        'result',
        ['null', 'Uint8Array', 'string', 'ArrayBuffer',
         'ArrayBufferView', 'Array', 'Iterable'],
        result);
    }

    function appendTransformResultSync(target, result) {
      if (result === null) {
        return;
      }
      if (isUint8ArrayBatch(result)) {
        if (result.length > 0) {
          ArrayPrototypePush(target, result);
        }
        return;
      }
      if (isUint8Array(result)) {
        ArrayPrototypePush(target, [result]);
        return;
      }
      if (typeof result === 'string') {
        ArrayPrototypePush(target, [toUint8Array(result)]);
        return;
      }
      if (isAnyArrayBuffer(result)) {
        ArrayPrototypePush(target, [new Uint8Array(result)]);
        return;
      }
      if (ArrayBufferIsView(result)) {
        ArrayPrototypePush(target, [arrayBufferViewToUint8Array(result)]);
        return;
      }
      for (const batch of processTransformResultSync(result)) {
        ArrayPrototypePush(target, batch);
      }
    }

    async function* processTransformResultAsync(result) {

      if (isPromise(result)) {
        const resolved = await result;
        yield* processTransformResultAsync(resolved);
        return;
      }
      if (result === null) {
        return;
      }

      if (isUint8Array(result)) {
        yield [result];
        return;
      }

      if (typeof result === 'string') {
        yield [toUint8Array(result)];
        return;
      }

      if (isAnyArrayBuffer(result)) {
        yield [new Uint8Array(result)];
        return;
      }
      if (ArrayBufferIsView(result)) {
        yield [arrayBufferViewToUint8Array(result)];
        return;
      }

      if (isUint8ArrayBatch(result)) {
        if (result.length > 0) {
          yield result;
        }
        return;
      }

      if (isAsyncIterable(result)) {
        const batch = [];
        for await (const item of result) {
          if (isUint8Array(item)) {
            ArrayPrototypePush(batch, item);
            continue;
          }
          for await (const chunk of flattenTransformYieldAsync(item)) {
            ArrayPrototypePush(batch, chunk);
          }
        }
        if (batch.length > 0) {
          yield batch;
        }
        return;
      }

      if (isSyncIterable(result)) {
        const batch = [];
        for (const item of result) {
          if (isUint8Array(item)) {
            ArrayPrototypePush(batch, item);
            continue;
          }

          for (const chunk of flattenTransformYieldSync(item)) {
            ArrayPrototypePush(batch, chunk);
          }
        }
        if (batch.length > 0) {
          yield batch;
        }
        return;
      }
      throw new ERR_INVALID_ARG_TYPE(
        'result',
        ['null', 'Uint8Array', 'string', 'ArrayBuffer',
         'ArrayBufferView', 'Array', 'Iterable', 'AsyncIterable', 'Promise'],
        result);
    }

    function appendTransformResultAsync(target, result) {
      if (result === null) {
        return;
      }
      if (isUint8ArrayBatch(result)) {
        if (result.length > 0) {
          ArrayPrototypePush(target, result);
        }
        return;
      }
      if (isUint8Array(result)) {
        ArrayPrototypePush(target, [result]);
        return;
      }
      if (typeof result === 'string') {
        ArrayPrototypePush(target, [toUint8Array(result)]);
        return;
      }
      if (isAnyArrayBuffer(result)) {
        ArrayPrototypePush(target, [new Uint8Array(result)]);
        return;
      }
      if (ArrayBufferIsView(result)) {
        ArrayPrototypePush(target, [arrayBufferViewToUint8Array(result)]);
        return;
      }
      return appendTransformResultAsyncSlow(target, result);
    }

    async function appendTransformResultAsyncSlow(target, result) {
      for await (const batch of processTransformResultAsync(result)) {
        ArrayPrototypePush(target, batch);
      }
    }

    function normalizeTransformResultFast(result) {
      if (isUint8ArrayBatch(result)) {
        return result.length === 0 ? null : result;
      }
      if (isUint8Array(result)) return [result];
      if (typeof result === 'string') return [toUint8Array(result)];
      if (isAnyArrayBuffer(result)) return [new Uint8Array(result)];
      if (ArrayBufferIsView(result)) return [arrayBufferViewToUint8Array(result)];
    }

    function* applyFusedStatelessSyncTransforms(source, run) {
      for (const chunks of source) {
        let current = chunks;
        for (let i = 0; i < run.length; i++) {
          const result = run[i](current);
          if (result === null) {
            current = null;
            break;
          }
          if (i === run.length - 1) {
            current = result;
            continue;
          }
          current = normalizeTransformResultFast(result);
          if (current === undefined) {
            const normalized = [];
            appendTransformResultSync(normalized, result);
            current = normalized.length === 0 ? null : normalized[0];
          }
          if (current === null) break;
        }
        if (current === null) continue;

        if (isUint8ArrayBatch(current)) {
          if (current.length > 0) yield current;
        } else if (isUint8Array(current)) {
          yield [current];
        } else if (typeof current === 'string') {
          yield [toUint8Array(current)];
        } else if (isAnyArrayBuffer(current)) {
          yield [new Uint8Array(current)];
        } else if (ArrayBufferIsView(current)) {
          yield [arrayBufferViewToUint8Array(current)];
        } else {
          yield* processTransformResultSync(current);
        }
      }

      let pending = [];
      for (let i = 0; i < run.length; i++) {
        const next = [];
        for (let j = 0; j < pending.length; j++) {
          appendTransformResultSync(next, run[i](pending[j]));
        }
        appendTransformResultSync(next, run[i](null));
        pending = next;
      }
      for (let i = 0; i < pending.length; i++) {
        yield pending[i];
      }
    }

    function* withFlushSync(source) {
      yield* source;
      yield null;
    }

    function* applyStatefulSyncTransform(source, transform, receiver) {
      const output = FunctionPrototypeCall(
        transform, receiver, withFlushSync(source));
      for (const item of output) {
        if (item === null) continue;
        const batch = [];
        for (const chunk of flattenTransformYieldSync(item)) {
          ArrayPrototypePush(batch, chunk);
        }
        if (batch.length > 0) {
          yield batch;
        }
      }
    }

    function* createSyncPipeline(source, transforms) {
      let current = source;

      let statelessRun = [];

      for (let i = 0; i < transforms.length; i++) {
        const transform = transforms[i];
        if (isTransformObject(transform)) {
          if (statelessRun.length > 0) {
            current = applyFusedStatelessSyncTransforms(current, statelessRun);
            statelessRun = [];
          }
          current = applyStatefulSyncTransform(
            current, transform.transform, transform.receiver);
        } else {
          ArrayPrototypePush(statelessRun, transform);
        }
      }
      if (statelessRun.length > 0) {
        current = applyFusedStatelessSyncTransforms(current, statelessRun);
      }

      yield* current;
    }

    async function* applyFusedStatelessAsyncTransforms(source, run, signal) {
      for await (const chunks of source) {
        let current = chunks;
        for (let i = 0; i < run.length; i++) {
          let result = run[i](current, { __proto__: null, signal });
          if (isPromise(result)) result = await result;
          if (result === null) {
            current = null;
            break;
          }
          if (i === run.length - 1) {
            current = result;
            continue;
          }
          current = normalizeTransformResultFast(result);
          if (current === undefined) {
            const normalized = [];
            const pendingResult = appendTransformResultAsync(normalized, result);
            if (pendingResult !== undefined) await pendingResult;
            current = normalized.length === 0 ? null : normalized[0];
          }
          if (current === null) break;
        }
        if (current === null) continue;

        if (isUint8ArrayBatch(current)) {
          if (current.length > 0) yield current;
        } else if (isUint8Array(current)) {
          yield [current];
        } else if (typeof current === 'string') {
          yield [toUint8Array(current)];
        } else if (isAnyArrayBuffer(current)) {
          yield [new Uint8Array(current)];
        } else if (ArrayBufferIsView(current)) {
          yield [arrayBufferViewToUint8Array(current)];
        } else {
          yield* processTransformResultAsync(current);
        }
      }

      let pending = [];
      for (let i = 0; i < run.length; i++) {
        const next = [];
        for (let j = 0; j < pending.length; j++) {
          const pendingResult = appendTransformResultAsync(
            next,
            run[i](pending[j], { __proto__: null, signal }));
          if (pendingResult !== undefined) {
            await pendingResult;
          }
        }
        const flushResult = appendTransformResultAsync(
          next,
          run[i](null, { __proto__: null, signal }));
        if (flushResult !== undefined) {
          await flushResult;
        }
        pending = next;
      }
      for (let i = 0; i < pending.length; i++) {
        yield pending[i];
      }
    }

    async function* withFlushAsync(source) {
      yield* source;
      yield null;
    }

    async function* applyStatefulAsyncTransform(
      source, transform, receiver, options) {
      const output = FunctionPrototypeCall(
        transform, receiver, withFlushAsync(source), options);
      for await (const item of output) {
        if (item === null) continue;

        if (isUint8ArrayBatch(item)) {
          if (item.length > 0) {
            yield item;
          }
          continue;
        }

        if (isUint8Array(item)) {
          yield [item];
          continue;
        }

        const batch = [];
        for await (const chunk of flattenTransformYieldAsync(item)) {
          ArrayPrototypePush(batch, chunk);
        }
        if (batch.length > 0) {
          yield batch;
        }
      }
    }

    async function* applyValidatedStatefulAsyncTransform(
      source, transform, receiver, options) {
      const output = FunctionPrototypeCall(
        transform, receiver, source, options);
      for await (const batch of output) {
        if (batch.length > 0) {
          yield batch;
        }
      }

      options.signal?.throwIfAborted();
    }

    async function* createAsyncPipeline(source, transforms, signal) {

      signal?.throwIfAborted();

      if (transforms.length === 0) {
        yield* yieldAbortable(source, signal);
        return;
      }

      const normalized = yieldAbortable(source, signal);

      const controller = new AbortController();
      let abortHandler;
      if (signal) {
        abortHandler = () => {
          abortSignal(controller.signal, signal.reason);
        };
        signal.addEventListener('abort', abortHandler, { __proto__: null, once: true });
      }

      let completed = false;
      try {

        let current = normalized;
        const transformSignal = controller.signal;
        let statelessRun = [];

        for (let i = 0; i < transforms.length; i++) {
          const transform = transforms[i];
          if (isTransformObject(transform)) {

            if (statelessRun.length > 0) {
              current = applyFusedStatelessAsyncTransforms(current, statelessRun,
                                                           transformSignal);
              statelessRun = [];
            }
            const opts = { __proto__: null, signal: transformSignal };
            if (transform[kValidatedTransform]) {
              current = applyValidatedStatefulAsyncTransform(
                current, transform.transform, transform.receiver, opts);
            } else {
              current = applyStatefulAsyncTransform(
                current, transform.transform, transform.receiver, opts);
            }
          } else {
            ArrayPrototypePush(statelessRun, transform);
          }
        }

        if (statelessRun.length > 0) {
          current = applyFusedStatelessAsyncTransforms(current, statelessRun,
                                                       transformSignal);
        }

        for await (const batch of current) {
          controller.signal.throwIfAborted();
          yield batch;
        }

        controller.signal.throwIfAborted();
        completed = true;
      } catch (error) {
        if (!controller.signal.aborted) {
          abortSignal(controller.signal, error);
        }
        throw error;
      } finally {
        if (!completed && !controller.signal.aborted) {

          controller.abort(lazyDOMException('Aborted', 'AbortError'));
        }

        if (signal && abortHandler) {
          signal.removeEventListener('abort', abortHandler);
        }
      }
    }

    function pullSync(source, ...transforms) {
      const normalized = fromSync(source);
      for (let i = 0; i < transforms.length; i++) {
        const transform = snapshotTransform(transforms[i]);
        if (transform === undefined) {
          throw new ERR_INVALID_ARG_TYPE(
            `transforms[${i}]`, ['Function', 'Object with transform()'],
            transforms[i]);
        }
        transforms[i] = transform;
      }
      return {
        __proto__: null,
        *[SymbolIterator]() {
          yield* createSyncPipeline(normalized, transforms);
        },
      };
    }

    function pull(source, ...args) {
      const parsed = parsePullArgs(args);
      const { transforms } = parsed;
      const options = converters.PullOptions(parsed.options, {
        __proto__: null,
        context: 'options',
      });
      const { signal } = options;
      const normalized = from(source);
      signal?.throwIfAborted();

      return {
        __proto__: null,
        [SymbolAsyncIterator]() {
          const controller = new AbortController();
          const iteratorSignal = signal === undefined ?
            controller.signal : AbortSignal.any([signal, controller.signal]);

          async function* pipeline() {
            yield* createAsyncPipeline(normalized, transforms, iteratorSignal);
          }
          const iterator = pipeline();

          return {
            __proto__: null,
            next(value) {
              return iterator.next(value);
            },
            return(value) {
              controller.abort(lazyDOMException('Aborted', 'AbortError'));
              return iterator.return(value);
            },
            throw(error) {
              abortSignal(controller.signal, error);
              return iterator.throw(error);
            },
            [SymbolAsyncIterator]() {
              return this;
            },
          };
        },
      };
    }

    function pullWithConsumerCleanup(source, transforms, signal) {
      const sourceIterator = source[SymbolAsyncIterator]();
      const pipelineSource = {
        __proto__: null,
        [SymbolAsyncIterator]() {
          return sourceIterator;
        },
      };
      let sourceClosed = false;
      let abortHandler;

      function closeSource(method, value) {
        if (sourceClosed) return;
        sourceClosed = true;
        if (abortHandler !== undefined) {
          signal.removeEventListener('abort', abortHandler);
        }
        const close = sourceIterator[method] ?? sourceIterator.return;
        if (typeof close === 'function') {
          const result = FunctionPrototypeCall(close, sourceIterator, value);
          const cleanup = PromisePrototypeThen(
            PromiseResolve(result), undefined, undefined);
          markPromiseAsHandled(cleanup);
        }
      }

      if (signal?.aborted) {
        closeSource('throw', signal.reason);
        return {
          __proto__: null,

          async *[SymbolAsyncIterator]() {
            throw signal.reason;
          },
        };
      }

      const pipeline = signal === undefined ?
        pull(pipelineSource, ...transforms) :
        pull(pipelineSource, ...transforms, { __proto__: null, signal });

      if (signal !== undefined) {
        abortHandler = () => closeSource('throw', signal.reason);
        signal.addEventListener('abort', abortHandler,
                                { __proto__: null, once: true });
        if (signal.aborted) abortHandler();
      }

      return {
        __proto__: null,
        [SymbolAsyncIterator]() {
          const iterator = pipeline[SymbolAsyncIterator]();
          return {
            __proto__: null,
            next(value) {
              return PromisePrototypeThen(
                iterator.next(value),
                (result) => {
                  if (result.done) closeSource('return');
                  return result;
                },
                (error) => {
                  closeSource('throw', error);
                  throw error;
                });
            },
            return(value) {
              closeSource('return', value);
              return iterator.return(value);
            },
            throw(error) {
              closeSource('throw', error);
              return iterator.throw(error);
            },
            [SymbolAsyncIterator]() {
              return this;
            },
          };
        },
      };
    }

    function pipeToSync(source, ...args) {
      const parsed = parsePipeToArgs(args, 'writeSync');
      const { transforms, writer } = parsed;
      const options = converters.PipeToSyncOptions(parsed.options, {
        __proto__: null,
        context: 'options',
      });
      const hasWritevSync = typeof writer.writevSync === 'function';
      const endSync = writer.endSync;

      if (!options.preventClose && typeof endSync !== 'function') {
        throw new ERR_INVALID_ARG_TYPE(
          'writer.endSync', 'Function', endSync);
      }

      const normalized = fromSync(source);
      const pipeline = transforms.length > 0 ?
        createSyncPipeline(normalized, transforms) :
        normalized;

      let totalBytes = 0;

      try {
        for (const batch of pipeline) {
          const entry = createBatchEntry(batch);
          if (hasWritevSync && batch.length > 1) {
            const accepted = writer.writevSync(validateBatchEntry(entry));
            validateBatchEntry(entry);
            if (accepted === false) {
              throw new ERR_OUT_OF_RANGE(
                'write', 'within byte budget', 'budget exhausted');
            }
            totalBytes += entry.byteLength;
          } else {
            for (let i = 0; i < entry.views.length; i++) {
              const view = entry.views[i];
              const chunk = validateByteView(view);
              const accepted = writer.writeSync(chunk);
              validateByteView(view);
              if (accepted === false) {
                throw new ERR_OUT_OF_RANGE(
                  'write', 'within byte budget', 'budget exhausted');
              }
              totalBytes += view.byteLength;
            }
          }
        }

        if (!options.preventClose) {
          if (FunctionPrototypeCall(endSync, writer) < 0) {
            throw new ERR_INVALID_STATE(
              'Writer could not be closed synchronously');
          }
        }
      } catch (error) {
        if (!options.preventFail) {
          writer.fail?.(error);
        }
        throw error;
      }

      return totalBytes;
    }

    async function pipeTo(source, ...args) {
      const parsed = parsePipeToArgs(args, 'write');
      const { transforms, writer } = parsed;
      const options = converters.PipeToOptions(parsed.options, {
        __proto__: null,
        context: 'options',
      });
      const { signal } = options;

      function failWriter(error) {
        if (!options.preventFail) {
          writer.fail?.(error);
        }
      }

      try {
        signal?.throwIfAborted();
      } catch (error) {
        failWriter(error);
        throw error;
      }

      const hasWriteSync = typeof writer.writeSync === 'function';
      const normalized = from(source);

      let totalBytes = 0;
      const hasWritev = typeof writer.writev === 'function';
      const hasWritevSync = typeof writer.writevSync === 'function';
      const hasEndSync = typeof writer.endSync === 'function';

      async function writeBatchAsyncFallback(entry, startIndex) {
        for (let i = startIndex; i < entry.views.length; i++) {
          const view = entry.views[i];
          if (hasWriteSync) {
            const chunk = validateByteView(view);
            if (writer.writeSync(chunk)) {
              validateByteView(view);
              totalBytes += view.byteLength;
              continue;
            }
            validateByteView(view);
          }
          const result = writer.write(
            validateByteView(view),
            signal ? { __proto__: null, signal } : undefined);
          if (result !== undefined) {
            await result;
          }
          validateByteView(view);
          totalBytes += view.byteLength;
        }
      }

      function writeBatch(batch) {
        const entry = createBatchEntry(batch);
        if (hasWritev && batch.length > 1) {
          if (!hasWritevSync ||
              !writer.writevSync(validateBatchEntry(entry))) {
            validateBatchEntry(entry);
            const opts = signal ? { __proto__: null, signal } : undefined;
            const writevResult = writer.writev(validateBatchEntry(entry), opts);
            if (writevResult === undefined) {
              validateBatchEntry(entry);
              totalBytes += entry.byteLength;
              return;
            }
            return PromisePrototypeThen(PromiseResolve(writevResult), () => {
              validateBatchEntry(entry);
              totalBytes += entry.byteLength;
            });
          }
          validateBatchEntry(entry);
          totalBytes += entry.byteLength;
          return;
        }
        for (let i = 0; i < entry.views.length; i++) {
          const view = entry.views[i];
          const chunk = validateByteView(view);
          if (!hasWriteSync || !writer.writeSync(chunk)) {
            if (hasWriteSync) validateByteView(view);

            return writeBatchAsyncFallback(entry, i);
          }
          validateByteView(view);
          totalBytes += view.byteLength;
        }
      }

      try {
        if (transforms.length === 0) {

          if (signal) {
            for await (const batch of yieldAbortable(normalized, signal)) {
              signal.throwIfAborted();
              const p = writeBatch(batch);
              if (p) await p;
            }
          } else {
            for await (const batch of normalized) {
              const p = writeBatch(batch);
              if (p) await p;
            }
          }
        } else {
          const pipeline = createAsyncPipeline(normalized, transforms, signal);

          if (signal) {
            for await (const batch of pipeline) {
              signal.throwIfAborted();
              const p = writeBatch(batch);
              if (p) await p;
            }
          } else {
            for await (const batch of pipeline) {
              const p = writeBatch(batch);
              if (p) await p;
            }
          }
        }

        if (!options.preventClose) {
          if (!hasEndSync || writer.endSync() < 0) {
            await writer.end?.(signal ? { __proto__: null, signal } : undefined);
          }
        }
      } catch (error) {
        failWriter(error);
        throw error;
      }

      return totalBytes;
    }

    module.exports = {
      pipeTo,
      pipeToSync,
      pull,
      pullSync,
      pullWithConsumerCleanup,
    };
  },

  "internal/streams/iter/push": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypePush,
      PromisePrototypeThen,
      PromiseReject,
      PromiseResolve,
      PromiseWithResolvers,
      SafeWeakSet,
      SymbolAsyncDispose,
      SymbolAsyncIterator,
      SymbolDispose,
    } = primordials;

    const {
      codes: {
        ERR_INVALID_STATE,
      },
    } = require('internal/errors');
    const {
      validateInteger,
    } = require('internal/validators');

    const {
      drainableProtocol,
    } = require('internal/streams/iter/types');

    const {
      kPushDefaultBudget,
      kResolvedPromise,
      createBatchEntry,
      onSignalAbort,
      toWriterUint8Array,
      convertChunks,
      getWriterSignal,
      parsePullArgs,
      validateBatchEntry,
    } = require('internal/streams/iter/utils');
    const {
      converters,
    } = require('internal/streams/iter/webidl');

    const {
      pullWithConsumerCleanup,
    } = require('internal/streams/iter/pull');

    const {
      RingBuffer,
    } = require('internal/streams/iter/ringbuffer');

    const consumerReturnErrors = new SafeWeakSet();

    function isConsumerReturnError(error) {
      return consumerReturnErrors.has(error);
    }

    function raceEndWithSignal(promise, signal) {
      if (!signal) return promise;
      if (signal.aborted) return PromiseReject(signal.reason);

      const {
        promise: signaledPromise,
        resolve,
        reject,
      } = PromiseWithResolvers();
      const onAbort = () => reject(signal.reason);

      signal.addEventListener('abort', onAbort, {
        __proto__: null,
        once: true,
      });
      PromisePrototypeThen(
        promise,
        (value) => {
          signal.removeEventListener('abort', onAbort);
          resolve(value);
        },
        (reason) => {
          signal.removeEventListener('abort', onAbort);
          reject(reason);
        },
      );
      return signaledPromise;
    }

    class PushQueue {

      #slots = new RingBuffer();

      #pendingWrites = new RingBuffer();

      #pendingReads = new RingBuffer();

      #pendingDrains = [];

      #writerState = 'open';

      #consumerState = 'active';

      #writerError;

      #consumerError;

      #bytesWritten = 0;

      #pendingEnd = null;

      #budget;
      #backpressure;
      #signal;
      #abortHandler;

      #bufferedBytes = 0;

      constructor(options = { __proto__: null }) {
        options = converters.PushStreamOptions(options, {
          __proto__: null,
          context: 'options',
        });
        const {
          budget = kPushDefaultBudget,
          backpressure = 'strict',
          signal,
        } = options;
        validateInteger(budget, 'options.budget', 16384);
        this.#budget = budget;
        this.#backpressure = backpressure;
        this.#signal = signal;
        this.#abortHandler = undefined;

        if (this.#signal) {
          this.#abortHandler = () => {
            this.fail(this.#signal.reason);
          };
          onSignalAbort(this.#signal, this.#abortHandler);
        }
      }

      get canWrite() {
        if (this.#writerState !== 'open' || this.#consumerState !== 'active') {
          return null;
        }
        if (this.#bufferedBytes >= this.#budget) {
          return false;
        }
        return true;
      }

      get signal() {
        return this.#signal;
      }

      canWriteSync() {
        if (this.#writerState !== 'open') return false;
        if (this.#consumerState !== 'active') return false;
        if ((this.#backpressure === 'strict' ||
              this.#backpressure === 'unbounded') &&
            this.#bufferedBytes >= this.#budget) {
          return false;
        }
        return true;
      }

      writeSync(chunks) {
        if (this.#writerState !== 'open') return false;
        if (this.#consumerState !== 'active') return false;

        return this.#writeEntry(createBatchEntry(chunks));
      }

      #writeEntry(entry) {
        const batchSize = entry.byteLength;

        if (batchSize === 0) return true;

        if (this.#bufferedBytes >= this.#budget) {
          switch (this.#backpressure) {
            case 'strict':
              return false;
            case 'unbounded':
              return false;
            case 'drop-oldest':
              while (this.#bufferedBytes >= this.#budget &&
                     this.#slots.length > 0) {
                const evicted = this.#slots.shift();
                this.#bufferedBytes -= evicted.byteLength;
              }
              break;
            case 'drop-newest':

              this.#bytesWritten += batchSize;
              return true;
          }
        }

        this.#slots.push(entry);
        this.#bufferedBytes += batchSize;
        this.#bytesWritten += batchSize;

        this.#resolvePendingReads();

        if (this.#bufferedBytes < this.#budget) {
          this.#resolvePendingDrains(true);
        }
        return true;
      }

      async writeAsync(chunks, signal) {

        if (this.#writerState === 'closed') {
          throw new ERR_INVALID_STATE.TypeError('Writer is closed');
        }
        if (this.#writerState === 'closing') {
          throw new ERR_INVALID_STATE.TypeError('Writer is closing');
        }
        if (this.#writerState === 'errored') {
          throw this.#writerError;
        }
        if (this.#consumerState !== 'active') {
          if (this.#consumerState === 'thrown') throw this.#consumerError;
          throw new ERR_INVALID_STATE.TypeError('Stream closed by consumer');
        }

        signal?.throwIfAborted();

        const entry = createBatchEntry(chunks);
        if (this.#writeEntry(entry)) {
          return;
        }

        switch (this.#backpressure) {
          case 'strict':
            if (this.#pendingWrites.length >= 1) {
              throw new ERR_INVALID_STATE.RangeError(
                'Backpressure violation: too many pending writes. ' +
                'Await each write() call to respect backpressure.');
            }
            return this.#createPendingWrite(entry, signal);
          case 'unbounded':
            return this.#createPendingWrite(entry, signal);
          default:
            throw new ERR_INVALID_STATE(
              'Unexpected: writeSync should have handled non-strict policy');
        }
      }

      #createPendingWrite(batch, signal) {
        const { promise, resolve, reject } = PromiseWithResolvers();
        const entry = { __proto__: null, batch, resolve, reject };
        this.#pendingWrites.push(entry);

        if (signal) {
          const onAbort = () => {

            const idx = this.#pendingWrites.indexOf(entry);
            if (idx !== -1) {
              this.#pendingWrites.removeAt(idx);
              this.#resolvePendingReads();
            }
            reject(signal.reason);
          };

          entry.resolve = function() {
            signal.removeEventListener('abort', onAbort);
            resolve();
          };
          entry.reject = function(reason) {
            signal.removeEventListener('abort', onAbort);
            reject(reason);
          };

          signal.addEventListener('abort', onAbort, { __proto__: null, once: true });
        }

        return promise;
      }

      end() {
        if (this.#writerState === 'errored') {
          return -2;
        }
        if (this.#writerState === 'closing') {
          return -3;
        }
        if (this.#writerState === 'closed') {
          return this.#bytesWritten;
        }

        this.#resolvePendingDrains(false);

        if (this.#slots.length === 0 && this.#pendingWrites.length === 0) {
          this.#writerState = 'closed';
          this.#cleanup();
          this.#resolvePendingReads();
          return this.#bytesWritten;
        }

        this.#writerState = 'closing';
        return -3;
      }

      endDrained() {
        if (this.#writerState !== 'closing' ||
            this.#slots.length > 0 ||
            this.#pendingWrites.length > 0) {
          return;
        }
        this.#writerState = 'closed';
        this.#cleanup();
        if (this.#pendingEnd) {
          this.#pendingEnd.resolve(this.#bytesWritten);
          this.#pendingEnd = null;
        }
      }

      fail(reason) {
        if (this.#writerState === 'errored' || this.#writerState === 'closed') {
          return;
        }

        const wasClosing = this.#writerState === 'closing';
        this.#writerState = 'errored';
        this.#writerError = reason;
        this.#cleanup();
        this.#rejectPendingReads(this.#writerError);
        this.#rejectPendingDrains(this.#writerError);
        this.#rejectPendingWrites(this.#writerError);

        if (wasClosing) {

          if (this.#pendingEnd) {
            this.#pendingEnd.reject(this.#writerError);
            this.#pendingEnd = null;
          }
        }
      }

      get totalBytesWritten() {
        return this.#bytesWritten;
      }

      get error() {
        return this.#writerError;
      }

      get backpressurePolicy() {
        return this.#backpressure;
      }

      get writerState() {
        return this.#writerState;
      }

      getPendingEndPromise() {
        if (this.#pendingEnd === null) {
          const { promise, resolve, reject } = PromiseWithResolvers();
          this.#pendingEnd = { __proto__: null, promise, resolve, reject };
        }
        return this.#pendingEnd.promise;
      }

      waitForDrain() {
        const { promise, resolve, reject } = PromiseWithResolvers();
        ArrayPrototypePush(this.#pendingDrains, { __proto__: null, resolve, reject });
        return promise;
      }

      async read() {
        if (this.#consumerState === 'returned') {
          return { __proto__: null, done: true, value: undefined };
        }
        if (this.#consumerState === 'thrown') {
          throw this.#consumerError;
        }

        if (this.#slots.length > 0) {
          const result = this.#drain();
          this.#resolvePendingWrites();
          return { __proto__: null, done: false, value: result };
        }

        if (this.#writerState === 'closing') {
          this.endDrained();
          return { __proto__: null, done: true, value: undefined };
        }

        if (this.#writerState === 'closed') {
          return { __proto__: null, done: true, value: undefined };
        }

        if (this.#writerState === 'errored') {
          throw this.#writerError;
        }

        const { promise, resolve, reject } = PromiseWithResolvers();
        this.#pendingReads.push({ __proto__: null, resolve, reject });
        return promise;
      }

      consumerReturn() {
        if (this.#consumerState !== 'active') return;
        this.#consumerState = 'returned';
        const error = new ERR_INVALID_STATE.TypeError('Stream closed by consumer');
        consumerReturnErrors.add(error);
        this.#terminateWriterFromConsumer(error);
        this.#resolvePendingReads();

        this.#resolvePendingDrains(false);
      }

      consumerThrow(error) {
        if (this.#consumerState !== 'active') return;
        this.#consumerState = 'thrown';
        this.#consumerError = error;
        this.#terminateWriterFromConsumer(error);
        this.#rejectPendingReads(error);

        this.#rejectPendingDrains(error);
      }

      #drain() {
        try {
          if (this.#slots.length === 1) {
            const result = validateBatchEntry(this.#slots.shift());
            this.#bufferedBytes = 0;
            return result;
          }

          const result = [];
          for (let i = 0; i < this.#slots.length; i++) {
            const batch = validateBatchEntry(this.#slots.get(i));
            for (let j = 0; j < batch.length; j++) {
              ArrayPrototypePush(result, batch[j]);
            }
          }
          this.#slots.clear();
          this.#bufferedBytes = 0;
          return result;
        } catch (error) {
          this.#slots.clear();
          this.#bufferedBytes = 0;
          this.fail(error);
          throw error;
        }
      }

      #terminateWriterFromConsumer(error) {
        this.#slots.clear();
        this.#bufferedBytes = 0;
        if (this.#writerState === 'open' || this.#writerState === 'closing') {
          this.#writerState = 'errored';
          this.#writerError = error;
        }
        this.#cleanup();
        this.#rejectPendingWrites(error);
        if (this.#pendingEnd) {
          this.#pendingEnd.reject(error);
          this.#pendingEnd = null;
        }
      }

      #resolvePendingReads() {
        while (this.#pendingReads.length > 0) {
          if (this.#consumerState === 'returned') {
            const pending = this.#pendingReads.shift();
            pending.resolve({ __proto__: null, done: true, value: undefined });
          } else if (this.#consumerState === 'thrown') {
            const pending = this.#pendingReads.shift();
            pending.reject(this.#consumerError);
          } else if (this.#slots.length > 0) {
            const pending = this.#pendingReads.shift();
            try {
              const result = this.#drain();
              this.#resolvePendingWrites();
              pending.resolve({ __proto__: null, done: false, value: result });
            } catch (error) {
              pending.reject(error);
            }
          } else if (this.#writerState === 'closing' &&
                     this.#slots.length === 0 &&
                     this.#pendingWrites.length === 0) {
            this.endDrained();
            const pending = this.#pendingReads.shift();
            pending.resolve({ __proto__: null, done: true, value: undefined });
          } else if (this.#writerState === 'closed') {
            const pending = this.#pendingReads.shift();
            pending.resolve({ __proto__: null, done: true, value: undefined });
          } else if (this.#writerState === 'errored') {
            const pending = this.#pendingReads.shift();
            pending.reject(this.#writerError);
          } else {
            break;
          }
        }
      }

      #resolvePendingWrites() {
        while (this.#pendingWrites.length > 0 &&
              this.#bufferedBytes < this.#budget) {
          const pending = this.#pendingWrites.shift();
          try {
            validateBatchEntry(pending.batch);
            this.#slots.push(pending.batch);
            this.#bufferedBytes += pending.batch.byteLength;
            this.#bytesWritten += pending.batch.byteLength;
            pending.resolve();
          } catch (error) {
            pending.reject(error);
          }
        }

        if (this.#bufferedBytes < this.#budget) {
          this.#resolvePendingDrains(true);
        }
      }

      #resolvePendingDrains(canWrite) {
        const drains = this.#pendingDrains;
        this.#pendingDrains = [];
        for (let i = 0; i < drains.length; i++) {
          drains[i].resolve(canWrite);
        }
      }

      #rejectPendingDrains(error) {
        const drains = this.#pendingDrains;
        this.#pendingDrains = [];
        for (let i = 0; i < drains.length; i++) {
          drains[i].reject(error);
        }
      }

      #rejectPendingReads(error) {
        while (this.#pendingReads.length > 0) {
          this.#pendingReads.shift().reject(error);
        }
      }

      #rejectPendingWrites(error) {
        while (this.#pendingWrites.length > 0) {
          this.#pendingWrites.shift().reject(error);
        }
      }

      #cleanup() {
        if (this.#signal && this.#abortHandler) {
          this.#signal.removeEventListener('abort', this.#abortHandler);
          this.#abortHandler = undefined;
        }
      }
    }

    class PushWriter {
      #queue;

      constructor(queue) {
        this.#queue = queue;
      }

      [drainableProtocol]() {
        const canWrite = this.canWrite;
        if (canWrite === null) return null;
        if (canWrite) return PromiseResolve(true);
        return this.#queue.waitForDrain();
      }

      get canWrite() {
        return this.#queue.canWrite;
      }

      write(chunk, options) {
        const bytes = toWriterUint8Array(chunk);
        const signal = getWriterSignal(options);
        if (!signal && this.#queue.canWriteSync()) {
          this.#queue.writeSync([bytes]);
          return kResolvedPromise;
        }
        return this.#queue.writeAsync([bytes], signal);
      }

      writev(chunks, options) {
        const bytes = convertChunks(chunks);
        const signal = getWriterSignal(options);
        if (!signal && this.#queue.writeSync(bytes)) {
          return kResolvedPromise;
        }
        return this.#queue.writeAsync(bytes, signal);
      }

      writeSync(chunk) {
        const bytes = toWriterUint8Array(chunk);
        return this.#queue.writeSync([bytes]);
      }

      writevSync(chunks) {
        const bytes = convertChunks(chunks);
        return this.#queue.writeSync(bytes);
      }

      end(options) {
        const signal = getWriterSignal(options);
        const state = this.#queue.writerState;
        if (state === 'errored') return PromiseReject(this.#queue.error);
        if (state === 'closed') {
          return PromiseResolve(this.#queue.totalBytesWritten);
        }
        if (signal?.aborted) return PromiseReject(signal.reason);

        const result = this.#queue.end();
        if (result === -2) {

          return PromiseReject(this.#queue.error);
        }
        if (result === -3) {
          return raceEndWithSignal(this.#queue.getPendingEndPromise(), signal);
        }

        return PromiseResolve(result);
      }

      endSync() {
        const result = this.#queue.end();
        if (result === -2) return -1;
        if (result === -3) return -1;
        return result;
      }

      fail(reason) {
        this.#queue.fail(reason);
      }

      [SymbolAsyncDispose]() {
        const state = this.#queue.writerState;
        if (state === 'closing') {
          return this.#queue.getPendingEndPromise();
        }
        if (state === 'open') {
          this.fail();
        }
        return PromiseResolve();
      }

      [SymbolDispose]() {
        this.fail();
      }
    }

    function createReadable(queue) {
      return {
        __proto__: null,
        [SymbolAsyncIterator]() {
          return {
            __proto__: null,
            async next() {
              return queue.read();
            },
            async return() {
              queue.consumerReturn();
              return { __proto__: null, done: true, value: undefined };
            },
            async throw(error) {
              queue.consumerThrow(error);
              throw error;
            },
          };
        },
      };
    }

    function parseArgs(args) {
      const result = parsePullArgs(args);

      if (result.options === undefined) {
        result.options = { __proto__: null };
      }
      return result;
    }

    function push(...args) {
      const { transforms, options } = parseArgs(args);

      const queue = new PushQueue(options);
      const writer = new PushWriter(queue);
      const rawReadable = createReadable(queue);

      let readable;
      if (transforms.length > 0) {
        readable = pullWithConsumerCleanup(
          rawReadable, transforms, queue.signal);
      } else {
        readable = rawReadable;
      }

      return { __proto__: null, writer, readable };
    }

    module.exports = {
      isConsumerReturnError,
      push,
    };
  },

  "internal/streams/iter/ringbuffer": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      Array,
    } = primordials;

    class RingBuffer {
      #backing;
      #head = 0;
      #size = 0;
      #mask;

      constructor(initialCapacity = 16) {
        this.#mask = initialCapacity - 1;
        this.#backing = new Array(initialCapacity);
      }

      get length() {
        return this.#size;
      }

      push(item) {
        if (this.#size > this.#mask) {
          this.#grow();
        }
        this.#backing[(this.#head + this.#size) & this.#mask] = item;
        this.#size++;
      }

      unshift(item) {
        if (this.#size > this.#mask) {
          this.#grow();
        }
        this.#head = (this.#head - 1 + this.#mask + 1) & this.#mask;
        this.#backing[this.#head] = item;
        this.#size++;
      }

      shift() {
        if (this.#size === 0) return undefined;
        const item = this.#backing[this.#head];
        this.#backing[this.#head] = undefined;
        this.#head = (this.#head + 1) & this.#mask;
        this.#size--;
        return item;
      }

      get(index) {
        if (index < 0 || index >= this.#size) return undefined;
        return this.#backing[(this.#head + index) & this.#mask];
      }

      trimFront(count) {
        if (count <= 0) return;
        if (count >= this.#size) {
          this.clear();
          return;
        }
        for (let i = 0; i < count; i++) {
          this.#backing[(this.#head + i) & this.#mask] = undefined;
        }
        this.#head = (this.#head + count) & this.#mask;
        this.#size -= count;
      }

      indexOf(item) {
        for (let i = 0; i < this.#size; i++) {
          if (this.#backing[(this.#head + i) & this.#mask] === item) {
            return i;
          }
        }
        return -1;
      }

      removeAt(index) {
        if (index < 0 || index >= this.#size) return;
        for (let i = index; i < this.#size - 1; i++) {
          const from = (this.#head + i + 1) & this.#mask;
          const to = (this.#head + i) & this.#mask;
          this.#backing[to] = this.#backing[from];
        }
        const last = (this.#head + this.#size - 1) & this.#mask;
        this.#backing[last] = undefined;
        this.#size--;
      }

      clear() {
        for (let i = 0; i < this.#size; i++) {
          this.#backing[(this.#head + i) & this.#mask] = undefined;
        }
        this.#head = 0;
        this.#size = 0;
      }

      #grow() {
        const newCapacity = (this.#mask + 1) * 2;
        const newBacking = new Array(newCapacity);
        for (let i = 0; i < this.#size; i++) {
          newBacking[i] = this.#backing[(this.#head + i) & this.#mask];
        }
        this.#backing = newBacking;
        this.#head = 0;
        this.#mask = newCapacity - 1;
      }
    }

    module.exports = { RingBuffer };
  },

  "internal/streams/iter/share": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypePush,
      FunctionPrototypeCall,
      ObjectSetPrototypeOf,
      PromisePrototypeThen,
      PromiseResolve,
      PromiseWithResolvers,
      SafePromiseRace,
      SafeSet,
      Symbol,
      SymbolAsyncIterator,
      SymbolDispose,
      SymbolIterator,
    } = primordials;

    const {
      shareProtocol,
      shareSyncProtocol,
    } = require('internal/streams/iter/types');

    const {
      from,
      fromSync,
      isAsyncIterable,
      isSyncIterable,
    } = require('internal/streams/iter/from');

    const {
      pullSync: pullSyncWithTransforms,
      pullWithConsumerCleanup,
    } = require('internal/streams/iter/pull');

    const {
      kMultiConsumerDefaultBudget,
      createBatchEntry,
      getProtocolMethod,
      getMinCursor,
      onSignalAbort,
      parsePullArgs,
      validateBatchEntry,
    } = require('internal/streams/iter/utils');
    const {
      converters,
    } = require('internal/streams/iter/webidl');

    const {
      RingBuffer,
    } = require('internal/streams/iter/ringbuffer');

    const {
      codes: {
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_ARG_VALUE,
        ERR_INVALID_RETURN_VALUE,
        ERR_OUT_OF_RANGE,
      },
    } = require('internal/errors');
    const {
      validateInteger,
    } = require('internal/validators');

    const { markPromiseAsHandled } = internalBinding('util');

    const kNoShareError = Symbol('kNoShareError');
    const kShareCancelled = Symbol('kShareCancelled');
    const kSetFactorySignal = Symbol('kSetFactorySignal');

    class ShareImpl {
      #source;
      #options;
      #buffer = new RingBuffer();
      #bufferStart = 0;
      #consumers = new SafeSet();
      #sourceIterator = null;
      #sourceExhausted = false;
      #sourceError = kNoShareError;
      #cancelled = false;
      #pulling = false;
      #pullWaiters = [];
      #cancelPromise;
      #resolveCancel;
      #cancelError = kNoShareError;
      #cachedMinCursor = 0;
      #cachedMinCursorConsumers = 0;
      #abortHandler;

      #bufferedBytes = 0;

      constructor(source, options) {
        this.#source = source;
        this.#options = options;
        const { promise, resolve } = PromiseWithResolvers();
        this.#cancelPromise = promise;
        this.#resolveCancel = resolve;
      }

      get consumerCount() {
        return this.#consumers.size;
      }

      [kSetFactorySignal](signal) {
        this.#abortHandler = () => this.cancel(signal.reason);
        onSignalAbort(signal, this.#abortHandler);
      }

      pull(...args) {
        const parsed = parsePullArgs(args);
        const { transforms } = parsed;
        const options = converters.PullOptions(parsed.options, {
          __proto__: null,
          context: 'options',
        });
        const { signal } = options;

        if (signal?.aborted) {
          return {
            __proto__: null,

            async *[SymbolAsyncIterator]() {
              throw signal.reason;
            },
          };
        }

        const rawConsumer = this.#createRawConsumer();

        if (transforms.length > 0 || signal) {
          return pullWithConsumerCleanup(rawConsumer, transforms, signal);
        }
        return rawConsumer;
      }

      #createRawConsumer() {
        const state = ObjectSetPrototypeOf({
          cursor: this.#bufferStart,
          resolve: null,
          reject: null,
          detached: false,
          error: kNoShareError,
          pendingNext: PromiseResolve(),
        }, null);

        this.#consumers.add(state);
        if (this.#consumers.size === 1) {
          this.#cachedMinCursor = state.cursor;
          this.#cachedMinCursorConsumers = 1;
        } else if (state.cursor === this.#cachedMinCursor) {
          this.#cachedMinCursorConsumers++;
        } else {
          this.#recomputeMinCursor();
        }
        const self = this;

        return {
          __proto__: null,
          [SymbolAsyncIterator]() {
            const getNext = async () => {

              for (;;) {
                if (state.detached) {
                  if (state.error !== kNoShareError) throw state.error;
                  return { __proto__: null, done: true, value: undefined };
                }

                if (self.#cancelled) {
                  state.detached = true;
                  state.error = self.#cancelError;
                  self.#deleteConsumer(state);
                  if (state.error !== kNoShareError) throw state.error;
                  return { __proto__: null, done: true, value: undefined };
                }

                const bufferIndex = state.cursor - self.#bufferStart;
                if (bufferIndex < self.#buffer.length) {
                  const chunk = self.#readEntry(self.#buffer.get(bufferIndex));
                  const cursor = state.cursor;
                  state.cursor++;
                  if (cursor === self.#cachedMinCursor &&
                      --self.#cachedMinCursorConsumers === 0) {
                    self.#tryTrimBuffer();
                  }
                  return { __proto__: null, done: false, value: chunk };
                }

                if (self.#sourceExhausted) {
                  state.detached = true;
                  self.#deleteConsumer(state);
                  if (self.#sourceError !== kNoShareError) {
                    state.error = self.#sourceError;
                    throw state.error;
                  }
                  return { __proto__: null, done: true, value: undefined };
                }

                let shouldBuffer;
                try {
                  shouldBuffer = await self.#waitForBufferSpace();
                } catch (error) {
                  state.detached = true;
                  if (self.#deleteConsumer(state)) {
                    self.#tryTrimBuffer();
                  }
                  throw error;
                }
                if (shouldBuffer === null) {
                  state.detached = true;
                  state.error = self.#cancelError;
                  self.#deleteConsumer(state);
                  if (state.error !== kNoShareError) throw state.error;
                  return { __proto__: null, done: true, value: undefined };
                }

                await self.#pullFromSource(!shouldBuffer);
                if (!shouldBuffer) {
                  await self.#waitForBufferSpaceAfterDrop();
                }
              }
            };

            return {
              __proto__: null,
              next() {
                const next = PromisePrototypeThen(
                  state.pendingNext,
                  getNext,
                  getNext);
                state.pendingNext = next;
                markPromiseAsHandled(state.pendingNext);
                return next;
              },

              async return() {
                state.detached = true;
                state.resolve = null;
                state.reject = null;
                if (self.#deleteConsumer(state)) {
                  self.#tryTrimBuffer();
                }
                return { __proto__: null, done: true, value: undefined };
              },

              async throw() {
                state.detached = true;
                state.resolve = null;
                state.reject = null;
                if (self.#deleteConsumer(state)) {
                  self.#tryTrimBuffer();
                }
                return { __proto__: null, done: true, value: undefined };
              },
            };
          },
        };
      }

      cancel(reason) {
        if (this.#cancelled) return;
        const hasReason = arguments.length > 0;
        this.#cancelled = true;

        if (hasReason) {
          this.#cancelError = reason;
        }

        this.#resolveCancel(kShareCancelled);
        this.#resolveCancel = null;

        try {
          const returnMethod = this.#sourceIterator?.return;
          if (typeof returnMethod === 'function') {
            const cleanup = PromisePrototypeThen(
              PromiseResolve(FunctionPrototypeCall(
                returnMethod, this.#sourceIterator)),
              undefined,
              undefined);
            markPromiseAsHandled(cleanup);
          }
        } catch {

        }

        for (const consumer of this.#consumers) {
          consumer.error = this.#cancelError;
          if (consumer.resolve) {
            if (hasReason) {
              consumer.reject?.(reason);
            } else {
              consumer.resolve({ __proto__: null, done: true, value: undefined });
            }
            consumer.resolve = null;
            consumer.reject = null;
          }
          consumer.detached = true;
        }
        this.#consumers.clear();
        this.#buffer.clear();
        this.#bufferedBytes = 0;
        this.#cleanupFactorySignal();

        for (let i = 0; i < this.#pullWaiters.length; i++) {
          this.#pullWaiters[i]();
        }
        this.#pullWaiters = [];
      }

      [SymbolDispose]() {
        this.cancel();
      }

      async #waitForBufferSpace() {
        while (this.#bufferedBytes >= this.#options.budget) {
          if (this.#cancelled ||
              this.#sourceError !== kNoShareError ||
              this.#sourceExhausted) {
            return this.#cancelled ? null : true;
          }

          switch (this.#options.backpressure) {
            case 'strict':
              throw new ERR_OUT_OF_RANGE(
                'buffered bytes', `< ${this.#options.budget}`,
                this.#bufferedBytes);
            case 'unbounded': {
              const { promise, resolve } = PromiseWithResolvers();
              ArrayPrototypePush(this.#pullWaiters, resolve);
              await promise;
              break;
            }
            case 'drop-oldest':
              while (this.#bufferedBytes >= this.#options.budget &&
                     this.#buffer.length > 0) {
                const evicted = this.#buffer.shift();
                this.#bufferedBytes -= evicted.byteLength;
                this.#bufferStart++;
              }
              for (const consumer of this.#consumers) {
                if (consumer.cursor < this.#bufferStart) {
                  this.#deleteConsumerFromMin(consumer);
                  consumer.cursor = this.#bufferStart;
                }
              }
              this.#recomputeMinCursor();
              return true;
            case 'drop-newest':
              return false;
          }
        }
        return true;
      }

      async #waitForBufferSpaceAfterDrop() {
        while (this.#bufferedBytes >= this.#options.budget &&
               !this.#cancelled &&
               this.#sourceError === kNoShareError &&
               !this.#sourceExhausted) {
          const { promise, resolve } = PromiseWithResolvers();
          ArrayPrototypePush(this.#pullWaiters, resolve);
          await promise;
        }
      }

      #pullFromSource(discard = false) {
        if (this.#sourceExhausted || this.#cancelled) {
          return PromiseResolve();
        }

        if (this.#pulling) {
          const { promise, resolve } = PromiseWithResolvers();
          ArrayPrototypePush(this.#pullWaiters, resolve);
          return promise;
        }

        this.#pulling = true;

        return (async () => {
          try {
            if (!this.#sourceIterator) {
              if (isAsyncIterable(this.#source)) {
                this.#sourceIterator =
                  this.#source[SymbolAsyncIterator]();
              } else if (isSyncIterable(this.#source)) {
                const syncIterator =
                  this.#source[SymbolIterator]();
                this.#sourceIterator = {
                  __proto__: null,
                  async next() {
                    return syncIterator.next();
                  },
                  async return() {
                    return syncIterator.return?.() ??
                           { __proto__: null, done: true, value: undefined };
                  },
                };
              } else {
                throw new ERR_INVALID_ARG_TYPE(
                  'source', ['AsyncIterable', 'Iterable'], this.#source);
              }
            }

            const result = await SafePromiseRace([
              this.#sourceIterator.next(),
              this.#cancelPromise,
            ]);

            if (this.#cancelled || result === kShareCancelled) return;

            if (result.done) {
              this.#sourceExhausted = true;
            } else if (!discard) {
              const entry = createBatchEntry(result.value);
              this.#buffer.push(entry);
              this.#bufferedBytes += entry.byteLength;
            }
          } catch (error) {
            this.#sourceError = error;
            this.#sourceExhausted = true;
          } finally {
            if (this.#sourceExhausted && this.#consumers.size === 0) {
              this.#cleanupFactorySignal();
            }
            this.#pulling = false;
            for (let i = 0; i < this.#pullWaiters.length; i++) {
              this.#pullWaiters[i]();
            }
            this.#pullWaiters = [];
          }
        })();
      }

      #tryTrimBuffer() {
        if (this.#cachedMinCursorConsumers === 0) {
          this.#recomputeMinCursor();
        }
        const trimCount = this.#cachedMinCursor - this.#bufferStart;
        if (trimCount > 0) {
          for (let i = 0; i < trimCount; i++) {
            const evicted = this.#buffer.get(i);
            this.#bufferedBytes -= evicted.byteLength;
          }
          this.#buffer.trimFront(trimCount);
          this.#bufferStart = this.#cachedMinCursor;
          for (let i = 0; i < this.#pullWaiters.length; i++) {
            this.#pullWaiters[i]();
          }
          this.#pullWaiters = [];
        }
      }

      #readEntry(entry) {
        try {
          return validateBatchEntry(entry);
        } catch (error) {
          this.cancel(error);
          this.#buffer.clear();
          this.#bufferedBytes = 0;
          throw error;
        }
      }

      #recomputeMinCursor() {
        const { minCursor, minCursorConsumers } = getMinCursor(
          this.#consumers, this.#bufferStart + this.#buffer.length);
        this.#cachedMinCursor = minCursor;
        this.#cachedMinCursorConsumers = minCursorConsumers;
      }

      #cleanupFactorySignal() {
        if (this.#abortHandler !== undefined) {
          this.#options.signal.removeEventListener('abort', this.#abortHandler);
          this.#abortHandler = undefined;
        }
      }

      #deleteConsumerFromMin(consumer) {
        if (consumer.cursor === this.#cachedMinCursor) {
          this.#cachedMinCursorConsumers--;
          return this.#cachedMinCursorConsumers === 0;
        }
        return false;
      }

      #deleteConsumer(consumer) {
        if (this.#consumers.delete(consumer)) {
          const shouldTrimBuffer = this.#deleteConsumerFromMin(consumer);
          if (this.#sourceExhausted && this.#consumers.size === 0) {
            this.#cleanupFactorySignal();
          }
          return shouldTrimBuffer;
        }
        return false;
      }
    }

    class SyncShareImpl {
      #source;
      #options;
      #buffer = new RingBuffer();
      #bufferStart = 0;
      #consumers = new SafeSet();
      #sourceIterator = null;
      #sourceExhausted = false;
      #sourceError = kNoShareError;
      #cancelled = false;
      #cachedMinCursor = 0;
      #cachedMinCursorConsumers = 0;

      #bufferedBytes = 0;

      constructor(source, options) {
        this.#source = source;
        this.#options = options;
      }

      get consumerCount() {
        return this.#consumers.size;
      }

      pull(...transforms) {
        const rawConsumer = this.#createRawConsumer();

        if (transforms.length > 0) {
          return pullSyncWithTransforms(rawConsumer, ...transforms);
        }
        return rawConsumer;
      }

      #createRawConsumer() {
        const state = ObjectSetPrototypeOf({
          cursor: this.#bufferStart,
          detached: false,
          error: kNoShareError,
        }, null);

        this.#consumers.add(state);
        if (this.#consumers.size === 1) {
          this.#cachedMinCursor = state.cursor;
          this.#cachedMinCursorConsumers = 1;
        } else if (state.cursor === this.#cachedMinCursor) {
          this.#cachedMinCursorConsumers++;
        } else {
          this.#recomputeMinCursor();
        }
        const self = this;

        return {
          __proto__: null,
          [SymbolIterator]() {
            return {
              __proto__: null,
              next() {
                if (state.detached) {
                  if (state.error !== kNoShareError) throw state.error;
                  return { __proto__: null, done: true, value: undefined };
                }
                if (self.#sourceError !== kNoShareError) {
                  state.detached = true;
                  state.error = self.#sourceError;
                  self.#deleteConsumer(state);
                  throw state.error;
                }
                if (self.#cancelled) {
                  state.detached = true;
                  self.#deleteConsumer(state);
                  return { __proto__: null, done: true, value: undefined };
                }

                const bufferIndex = state.cursor - self.#bufferStart;
                if (bufferIndex < self.#buffer.length) {
                  const chunk = self.#readEntry(self.#buffer.get(bufferIndex));
                  const cursor = state.cursor;
                  state.cursor++;
                  if (cursor === self.#cachedMinCursor &&
                      --self.#cachedMinCursorConsumers === 0) {
                    self.#tryTrimBuffer();
                  }
                  return { __proto__: null, done: false, value: chunk };
                }

                if (self.#sourceExhausted) {
                  state.detached = true;
                  self.#deleteConsumer(state);
                  return { __proto__: null, done: true, value: undefined };
                }

                let dropped = false;
                if (self.#bufferedBytes >= self.#options.budget) {
                  switch (self.#options.backpressure) {
                    case 'strict':
                      throw new ERR_OUT_OF_RANGE(
                        'buffered bytes', `< ${self.#options.budget}`,
                        self.#bufferedBytes);
                    case 'drop-oldest':
                      while (self.#bufferedBytes >= self.#options.budget &&
                             self.#buffer.length > 0) {
                        const evicted = self.#buffer.shift();
                        self.#bufferedBytes -= evicted.byteLength;
                        self.#bufferStart++;
                      }
                      for (const consumer of self.#consumers) {
                        if (consumer.cursor < self.#bufferStart) {
                          self.#deleteConsumerFromMin(consumer);
                          consumer.cursor = self.#bufferStart;
                        }
                      }
                      self.#recomputeMinCursor();
                      break;
                    case 'drop-newest':

                      self.#pullFromSource(true);
                      dropped = true;
                      break;
                  }
                }

                if (!dropped) {
                  self.#pullFromSource();
                }

                if (self.#sourceError !== kNoShareError) {
                  state.detached = true;
                  state.error = self.#sourceError;
                  self.#deleteConsumer(state);
                  throw state.error;
                }

                const newBufferIndex = state.cursor - self.#bufferStart;
                if (newBufferIndex < self.#buffer.length) {
                  const chunk = self.#readEntry(self.#buffer.get(newBufferIndex));
                  const cursor = state.cursor;
                  state.cursor++;
                  if (cursor === self.#cachedMinCursor &&
                      --self.#cachedMinCursorConsumers === 0) {
                    self.#tryTrimBuffer();
                  }
                  return { __proto__: null, done: false, value: chunk };
                }

                if (self.#sourceExhausted) {
                  state.detached = true;
                  self.#deleteConsumer(state);
                  return { __proto__: null, done: true, value: undefined };
                }

                return { __proto__: null, done: true, value: undefined };
              },

              return() {
                state.detached = true;
                if (self.#deleteConsumer(state)) {
                  self.#tryTrimBuffer();
                }
                return { __proto__: null, done: true, value: undefined };
              },

              throw() {
                state.detached = true;
                if (self.#deleteConsumer(state)) {
                  self.#tryTrimBuffer();
                }
                return { __proto__: null, done: true, value: undefined };
              },
            };
          },
        };
      }

      cancel(reason) {
        if (this.#cancelled) return;
        const hasReason = arguments.length > 0;
        this.#cancelled = true;

        if (hasReason) {
          this.#sourceError = reason;
        }

        try {
          const returnMethod = this.#sourceIterator?.return;
          if (typeof returnMethod === 'function') {
            FunctionPrototypeCall(returnMethod, this.#sourceIterator);
          }
        } catch {

        }

        for (const consumer of this.#consumers) {
          if (hasReason) consumer.error = reason;
          consumer.detached = true;
        }
        this.#consumers.clear();
      }

      [SymbolDispose]() {
        this.cancel();
      }

      #pullFromSource(discard = false) {
        if (this.#sourceExhausted || this.#cancelled) return;

        try {
          this.#sourceIterator ||= this.#source[SymbolIterator]();

          const result = this.#sourceIterator.next();

          if (result.done) {
            this.#sourceExhausted = true;
          } else if (!discard) {
            const entry = createBatchEntry(result.value);
            this.#buffer.push(entry);
            this.#bufferedBytes += entry.byteLength;
          }
        } catch (error) {
          this.#sourceError = error;
          this.#sourceExhausted = true;
        }
      }

      #tryTrimBuffer() {
        if (this.#cachedMinCursorConsumers === 0) {
          this.#recomputeMinCursor();
        }
        const trimCount = this.#cachedMinCursor - this.#bufferStart;
        if (trimCount > 0) {
          for (let i = 0; i < trimCount; i++) {
            const evicted = this.#buffer.get(i);
            this.#bufferedBytes -= evicted.byteLength;
          }
          this.#buffer.trimFront(trimCount);
          this.#bufferStart = this.#cachedMinCursor;
        }
      }

      #readEntry(entry) {
        try {
          return validateBatchEntry(entry);
        } catch (error) {
          this.cancel(error);
          this.#buffer.clear();
          this.#bufferedBytes = 0;
          throw error;
        }
      }

      #recomputeMinCursor() {
        const { minCursor, minCursorConsumers } = getMinCursor(
          this.#consumers, this.#bufferStart + this.#buffer.length);
        this.#cachedMinCursor = minCursor;
        this.#cachedMinCursorConsumers = minCursorConsumers;
      }

      #deleteConsumerFromMin(consumer) {
        if (consumer.cursor === this.#cachedMinCursor) {
          this.#cachedMinCursorConsumers--;
          return this.#cachedMinCursorConsumers === 0;
        }
        return false;
      }

      #deleteConsumer(consumer) {
        if (this.#consumers.delete(consumer)) {
          return this.#deleteConsumerFromMin(consumer);
        }
        return false;
      }
    }

    function share(source, options = { __proto__: null }) {

      const normalized = from(source);
      options = converters.ShareOptions(options, {
        __proto__: null,
        context: 'options',
      });
      const {
        budget = kMultiConsumerDefaultBudget,
        backpressure = 'strict',
        signal,
      } = options;
      validateInteger(budget, 'options.budget', 16384);

      const opts = {
        __proto__: null,
        budget,
        backpressure,
        signal,
      };

      const shareImpl = new ShareImpl(normalized, opts);

      if (signal) {
        shareImpl[kSetFactorySignal](signal);
      }

      return shareImpl;
    }

    function shareSync(source, options = { __proto__: null }) {

      const normalized = fromSync(source);
      options = converters.ShareSyncOptions(options, {
        __proto__: null,
        context: 'options',
      });
      const {
        budget = kMultiConsumerDefaultBudget,
        backpressure = 'strict',
      } = options;
      validateInteger(budget, 'options.budget', 16384);
      if (backpressure === 'unbounded') {
        throw new ERR_INVALID_ARG_VALUE(
          'options.backpressure', backpressure,
          'unbounded is not supported by shareSync()');
      }

      const opts = {
        __proto__: null,
        budget,
        backpressure,
      };

      return new SyncShareImpl(normalized, opts);
    }

    const Share = {
      __proto__: null,
      from(input, options) {
        const protocol = getProtocolMethod(input, shareProtocol);
        if (protocol !== undefined) {
          const result = FunctionPrototypeCall(protocol, input, options);
          if (result === null || typeof result !== 'object') {
            throw new ERR_INVALID_RETURN_VALUE(
              'an object', '[Symbol.for(\'Stream.shareProtocol\')]', result);
          }
          return result;
        }
        if (isAsyncIterable(input) || isSyncIterable(input)) {
          return share(input, options);
        }
        throw new ERR_INVALID_ARG_TYPE(
          'input', ['Shareable', 'AsyncIterable', 'Iterable'], input);
      },
    };

    const SyncShare = {
      __proto__: null,
      fromSync(input, options) {
        const protocol = getProtocolMethod(input, shareSyncProtocol);
        if (protocol !== undefined) {
          const result = FunctionPrototypeCall(protocol, input, options);
          if (result === null || typeof result !== 'object') {
            throw new ERR_INVALID_RETURN_VALUE(
              'an object', '[Symbol.for(\'Stream.shareSyncProtocol\')]', result);
          }
          return result;
        }
        if (isSyncIterable(input)) {
          return shareSync(input, options);
        }
        throw new ERR_INVALID_ARG_TYPE(
          'input', ['SyncShareable', 'Iterable'], input);
      },
    };

    module.exports = {
      Share,
      SyncShare,
      share,
      shareSync,
    };
  },

  "internal/streams/iter/types": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      Symbol,
      SymbolFor,
    } = primordials;

    const toStreamable = SymbolFor('Stream.toStreamable');

    const toAsyncStreamable = SymbolFor('Stream.toAsyncStreamable');

    const broadcastProtocol = SymbolFor('Stream.broadcastProtocol');

    const shareProtocol = SymbolFor('Stream.shareProtocol');

    const shareSyncProtocol = SymbolFor('Stream.shareSyncProtocol');

    const drainableProtocol = SymbolFor('Stream.drainableProtocol');

    const kValidatedTransform = Symbol('kValidatedTransform');

    const kValidatedSource = Symbol('kValidatedSource');

    module.exports = {
      broadcastProtocol,
      drainableProtocol,
      kValidatedSource,
      kValidatedTransform,
      shareProtocol,
      shareSyncProtocol,
      toAsyncStreamable,
      toStreamable,
    };
  },

  "internal/streams/iter/utils": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      Array,
      ArrayBufferPrototypeGetByteLength,
      ArrayBufferPrototypeGetDetached,
      ArrayPrototypeSlice,
      PromiseResolve,
      PromiseWithResolvers,
      SafePromisePrototypeFinally,
      SafePromiseRace,
      SafeWeakSet,
      SymbolAsyncIterator,
      TypedArrayPrototypeGetBuffer,
      TypedArrayPrototypeGetByteLength,
      TypedArrayPrototypeGetByteOffset,
      TypedArrayPrototypeSet,
      Uint8Array,
    } = primordials;

    const {
      markPromiseAsHandled,
    } = internalBinding('util');

    const { TextEncoder } = require('internal/encoding');
    const {
      codes: {
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_STATE,
      },
    } = require('internal/errors');

    const { isSharedArrayBuffer, isUint8Array } = require('internal/util/types');

    const {
      validateOneOf,
    } = require('internal/validators');
    const {
      converters,
    } = require('internal/streams/iter/webidl');
    const {
      kValidatedTransform,
    } = require('internal/streams/iter/types');

    const kResolvedPromise = PromiseResolve();

    const encoder = new TextEncoder();

    const kPushDefaultBudget = 16384;

    const kMultiConsumerDefaultBudget = 65536;

    function onSignalAbort(signal, handler) {
      if (signal.aborted) {
        handler();
      } else {
        signal.addEventListener('abort', handler, { __proto__: null, once: true });
      }
    }

    function getOnAbort(reject, signal) {
      return () => reject(signal.reason);
    }

    function abortableNext(iterator, signal) {
      if (signal === undefined) {
        return iterator.next();
      }

      signal.throwIfAborted();

      const next = iterator.next();
      const { promise, reject } = PromiseWithResolvers();
      const onAbort = getOnAbort(reject, signal);
      signal.addEventListener('abort', onAbort, { __proto__: null, once: true });
      if (signal.aborted) {
        onAbort();
      }

      return SafePromisePrototypeFinally(SafePromiseRace([next, promise]), () => {
        signal.removeEventListener('abort', onAbort);
      });
    }

    function yieldAbortable(source, signal) {
      if (signal === undefined) {
        return source;
      }

      return {
        __proto__: null,
        async *[SymbolAsyncIterator]() {
          const iterator = source[SymbolAsyncIterator]();
          let completed = false;
          let aborted = false;

          try {
            while (true) {
              const { done, value } = await abortableNext(iterator, signal);
              if (done) {
                completed = true;
                return;
              }
              signal.throwIfAborted();
              yield value;
            }
          } catch (error) {
            aborted = signal.aborted;
            throw error;
          } finally {
            if (!completed && typeof iterator.return === 'function') {
              const result = iterator.return();
              if (aborted) {

                markPromiseAsHandled(PromiseResolve(result));
              } else {
                await result;
              }
            }
          }
        },
      };
    }

    function getMinCursor(consumers, fallback) {
      let minCursor = fallback;
      let minCursorConsumers = 0;
      for (const consumer of consumers) {
        if (consumer.cursor < minCursor) {
          minCursor = consumer.cursor;
          minCursorConsumers = 1;
        } else if (consumer.cursor === minCursor) {
          minCursorConsumers++;
        }
      }
      return { __proto__: null, minCursor, minCursorConsumers };
    }

    function toUint8Array(chunk) {
      if (typeof chunk === 'string') {
        return encoder.encode(chunk);
      }
      if (!isUint8Array(chunk)) {
        throw new ERR_INVALID_ARG_TYPE('chunk', ['string', 'Uint8Array'], chunk);
      }
      return chunk;
    }

    function snapshotByteView(value) {
      const buffer = TypedArrayPrototypeGetBuffer(value);
      const sharedBufferView = isSharedArrayBuffer(buffer) ?
        new Uint8Array(buffer) : undefined;
      return {
        __proto__: null,
        value,
        buffer,
        bufferByteLength: sharedBufferView === undefined ?
          ArrayBufferPrototypeGetByteLength(buffer) :
          TypedArrayPrototypeGetByteLength(sharedBufferView),
        byteLength: TypedArrayPrototypeGetByteLength(value),
        byteOffset: TypedArrayPrototypeGetByteOffset(value),
        detached: sharedBufferView === undefined &&
          ArrayBufferPrototypeGetDetached(buffer),
        sharedBufferView,
      };
    }

    function validateByteView(snapshot) {
      const {
        value,
        buffer,
        bufferByteLength,
        byteLength,
        byteOffset,
        detached,
        sharedBufferView,
      } = snapshot;
      const currentBufferByteLength = sharedBufferView === undefined ?
        ArrayBufferPrototypeGetByteLength(buffer) :
        TypedArrayPrototypeGetByteLength(sharedBufferView);
      const currentDetached = sharedBufferView === undefined &&
        ArrayBufferPrototypeGetDetached(buffer);

      if (TypedArrayPrototypeGetBuffer(value) !== buffer ||
          currentBufferByteLength !== bufferByteLength ||
          TypedArrayPrototypeGetByteLength(value) !== byteLength ||
          TypedArrayPrototypeGetByteOffset(value) !== byteOffset ||
          currentDetached !== detached) {
        throw new ERR_INVALID_STATE.TypeError(
          'Byte view was resized or detached after being accepted');
      }
      return value;
    }

    function createBatchEntry(chunks) {
      const views = new Array(chunks.length);
      let byteLength = 0;
      for (let i = 0; i < chunks.length; i++) {
        const view = snapshotByteView(chunks[i]);
        views[i] = view;
        byteLength += view.byteLength;
      }
      return { __proto__: null, views, byteLength };
    }

    function validateBatchEntry(entry) {
      const chunks = new Array(entry.views.length);
      for (let i = 0; i < entry.views.length; i++) {
        chunks[i] = validateByteView(entry.views[i]);
      }
      return chunks;
    }

    function copyBytes(chunk) {
      const copy = new Uint8Array(TypedArrayPrototypeGetByteLength(chunk));
      TypedArrayPrototypeSet(copy, chunk);
      return copy;
    }

    function concatBytes(chunks) {

      if (chunks.length === 0) {
        return new Uint8Array(0);
      }

      if (chunks.length === 1) {
        const chunk = chunks[0];

        if (TypedArrayPrototypeGetByteOffset(chunk) === 0) {
          const buf = TypedArrayPrototypeGetBuffer(chunk);
          if (
            !isSharedArrayBuffer(buf) &&
            TypedArrayPrototypeGetByteLength(chunk) ===
              ArrayBufferPrototypeGetByteLength(buf)
          ) {
            return chunk;
          }
        }
        return copyBytes(chunk);
      }

      let totalByteLength = 0;
      for (let i = 0; i < chunks.length; i++) {
        totalByteLength += TypedArrayPrototypeGetByteLength(chunks[i]);
      }
      const concatenated = new Uint8Array(totalByteLength);
      let offset = 0;
      for (let i = 0; i < chunks.length; i++) {
        TypedArrayPrototypeSet(concatenated, chunks[i], offset);
        offset += TypedArrayPrototypeGetByteLength(chunks[i]);
      }
      return concatenated;
    }

    function convertChunks(chunks) {
      chunks = converters.WriterChunkSequence(chunks, {
        __proto__: null,
        context: 'chunks',
      });
      const len = chunks.length;
      const result = new Array(len);
      for (let i = 0; i < len; i++) {
        result[i] = toUint8Array(chunks[i]);
      }
      return result;
    }

    function getWriterSignal(options) {
      return converters.WriteOptions(options, {
        __proto__: null,
        context: 'options',
      }).signal;
    }

    function toWriterUint8Array(chunk) {
      return toUint8Array(converters.WriterChunk(chunk, {
        __proto__: null,
        context: 'chunk',
      }));
    }

    function getProtocolMethod(value, symbol) {
      if (value === null || typeof value !== 'object' || !(symbol in value)) {
        return undefined;
      }
      const method = value[symbol];
      return typeof method === 'function' ? method : undefined;
    }

    function hasProtocol(value, symbol) {
      return getProtocolMethod(value, symbol) !== undefined;
    }

    const transformRecords = new SafeWeakSet();

    function snapshotTransform(value) {
      if (typeof value === 'function') return value;
      if (transformRecords.has(value)) return value;

      const transform = value?.transform;
      if (typeof transform !== 'function') return undefined;

      const record = {
        __proto__: null,
        transform,
        receiver: value,
        [kValidatedTransform]: value[kValidatedTransform],
      };
      transformRecords.add(record);
      return record;
    }

    function isTransformObject(value) {
      return transformRecords.has(value) || typeof value?.transform === 'function';
    }

    function isTransform(value) {
      return typeof value === 'function' || isTransformObject(value);
    }

    function parsePullArgs(args) {
      if (args.length === 0) {
        return { __proto__: null, transforms: [], options: undefined };
      }

      let transforms;
      let options;
      const last = args[args.length - 1];
      const lastTransform = snapshotTransform(last);
      if (lastTransform === undefined) {
        transforms = ArrayPrototypeSlice(args, 0, -1);
        options = last;
      } else {
        transforms = ArrayPrototypeSlice(args);
        transforms[transforms.length - 1] = lastTransform;
        options = undefined;
      }

      for (let i = 0; i < transforms.length; i++) {
        const transform = snapshotTransform(transforms[i]);
        if (transform === undefined) {
          throw new ERR_INVALID_ARG_TYPE(
            `transforms[${i}]`, ['Function', 'Object with transform()'],
            transforms[i]);
        }
        transforms[i] = transform;
      }

      return { __proto__: null, transforms, options };
    }

    function validateBackpressure(value) {
      validateOneOf(value, 'options.backpressure', [
        'strict',
        'unbounded',
        'drop-oldest',
        'drop-newest',
      ]);
    }

    module.exports = {
      kMultiConsumerDefaultBudget,
      kPushDefaultBudget,
      kResolvedPromise,
      concatBytes,
      convertChunks,
      createBatchEntry,
      getProtocolMethod,
      getWriterSignal,
      getMinCursor,
      hasProtocol,
      isTransform,
      isTransformObject,
      onSignalAbort,
      parsePullArgs,
      snapshotTransform,
      toUint8Array,
      toWriterUint8Array,
      validateBackpressure,
      validateBatchEntry,
      validateByteView,
      yieldAbortable,
    };
  },

  "internal/streams/iter/webidl": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      converters: baseConverters,
      convertToInt,
      createDictionaryConverter,
      createEnumConverter,
      createSequenceConverter,
    } = require('internal/webidl');

    require('internal/abort_controller');
    const { isUint8Array } = require('internal/util/types');

    const converters = { __proto__: null };

    function unsignedLongLong(value, options) {
      return convertToInt(value, 64, 'unsigned', options);
    }

    function enforceRangeUnsignedLongLong(value, options = { __proto__: null }) {
      return convertToInt(value, 64, 'unsigned', {
        __proto__: null,
        prefix: options.prefix,
        context: options.context,
        code: options.code,
        enforceRange: true,
      });
    }

    function allowStreamBufferOptions(options) {
      return {
        __proto__: null,
        prefix: options.prefix,
        context: options.context,
        code: options.code,
        allowShared: true,
        allowResizable: true,
      };
    }

    converters.AbortSignal = baseConverters.AbortSignal;
    converters.BackpressurePolicy = createEnumConverter('BackpressurePolicy', [
      'strict',
      'unbounded',
      'drop-oldest',
      'drop-newest',
    ]);
    converters.unsignedLongLong = unsignedLongLong;
    converters.enforceRangeUnsignedLongLong = enforceRangeUnsignedLongLong;
    converters.WriterChunk = (value, options = { __proto__: null }) => {
      if (isUint8Array(value)) {
        return baseConverters.Uint8Array(
          value, allowStreamBufferOptions(options));
      }
      return baseConverters.USVString(value, options);
    };
    converters.WriterChunkSequence = createSequenceConverter(
      converters.WriterChunk);

    const signalMember = {
      __proto__: null,
      key: 'signal',
      converter: converters.AbortSignal,
    };
    const budgetMember = {
      __proto__: null,
      key: 'budget',
      converter: converters.unsignedLongLong,
    };
    const backpressureMember = {
      __proto__: null,
      key: 'backpressure',
      converter: converters.BackpressurePolicy,
      defaultValue: () => 'strict',
    };
    const limitMember = {
      __proto__: null,
      key: 'limit',
      converter: converters.enforceRangeUnsignedLongLong,
    };

    converters.WriteOptions = createDictionaryConverter('WriteOptions', [
      signalMember,
    ]);
    converters.PushStreamOptions = createDictionaryConverter(
      'PushStreamOptions', [budgetMember, backpressureMember, signalMember]);
    converters.PullOptions = createDictionaryConverter('PullOptions', [
      signalMember,
    ]);
    converters.PipeToOptions = createDictionaryConverter('PipeToOptions', [
      {
        __proto__: null,
        key: 'preventClose',
        converter: baseConverters.boolean,
        defaultValue: () => false,
      },
      {
        __proto__: null,
        key: 'preventFail',
        converter: baseConverters.boolean,
        defaultValue: () => false,
      },
      signalMember,
    ]);
    converters.PipeToSyncOptions = createDictionaryConverter(
      'PipeToSyncOptions', [
        {
          __proto__: null,
          key: 'preventClose',
          converter: baseConverters.boolean,
          defaultValue: () => false,
        },
        {
          __proto__: null,
          key: 'preventFail',
          converter: baseConverters.boolean,
          defaultValue: () => false,
        },
      ]);
    converters.ConsumeOptions = createDictionaryConverter('ConsumeOptions', [
      limitMember,
      signalMember,
    ]);
    converters.ConsumeSyncOptions = createDictionaryConverter(
      'ConsumeSyncOptions', [limitMember]);
    const encodingMember = {
      __proto__: null,
      key: 'encoding',
      converter: baseConverters.DOMString,
      defaultValue: () => 'utf-8',
    };
    converters.TextConsumeOptions = createDictionaryConverter(
      'TextConsumeOptions', [
        [limitMember, signalMember],
        [encodingMember],
      ]);
    converters.TextConsumeSyncOptions = createDictionaryConverter(
      'TextConsumeSyncOptions', [
        [limitMember],
        [encodingMember],
      ]);
    converters.MergeOptions = createDictionaryConverter('MergeOptions', [
      signalMember,
    ]);
    converters.BroadcastOptions = createDictionaryConverter(
      'BroadcastOptions', [budgetMember, backpressureMember, signalMember]);
    converters.ShareOptions = createDictionaryConverter(
      'ShareOptions', [budgetMember, backpressureMember, signalMember]);
    converters.ShareSyncOptions = createDictionaryConverter(
      'ShareSyncOptions', [budgetMember, backpressureMember]);
    converters.DuplexDirectionOptions = createDictionaryConverter(
      'DuplexDirectionOptions', [
        budgetMember,
        {
          __proto__: null,
          key: 'backpressure',
          converter: converters.BackpressurePolicy,
        },
      ]);
    converters.DuplexOptions = createDictionaryConverter('DuplexOptions', [
      {
        __proto__: null,
        key: 'a',
        converter: converters.DuplexDirectionOptions,
      },
      {
        __proto__: null,
        key: 'b',
        converter: converters.DuplexDirectionOptions,
      },
      budgetMember,
      backpressureMember,
      signalMember,
    ]);

    module.exports = { converters };
  },

  "stream/iter": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ObjectFreeze,
    } = primordials;

    const { emitExperimentalWarning } = require('internal/util');
    emitExperimentalWarning('stream/iter');

    const {
      toStreamable,
      toAsyncStreamable,
      broadcastProtocol,
      shareProtocol,
      shareSyncProtocol,
      drainableProtocol,
    } = require('internal/streams/iter/types');

    const { push } = require('internal/streams/iter/push');
    const { duplex } = require('internal/streams/iter/duplex');
    const { from, fromSync } = require('internal/streams/iter/from');

    const {
      pull,
      pullSync,
      pipeTo,
      pipeToSync,
    } = require('internal/streams/iter/pull');

    const {
      bytes,
      bytesSync,
      text,
      textSync,
      arrayBuffer,
      arrayBufferSync,
      array,
      arraySync,
      tap,
      tapSync,
      merge,
      ondrain,
    } = require('internal/streams/iter/consumers');

    const {
      fromReadable,
      fromWritable,
      toReadable,
      toReadableSync,
      toWritable,
    } = require('internal/streams/iter/classic');

    const { broadcast, Broadcast } = require('internal/streams/iter/broadcast');
    const {
      share,
      shareSync,
      Share,
      SyncShare,
    } = require('internal/streams/iter/share');

    const Stream = ObjectFreeze({

      push,
      duplex,
      from,
      fromSync,

      pull,
      pullSync,

      pipeTo,
      pipeToSync,

      bytes,
      text,
      arrayBuffer,
      array,

      bytesSync,
      textSync,
      arrayBufferSync,
      arraySync,

      merge,

      broadcast,

      share,
      shareSync,

      tap,
      tapSync,

      ondrain,

      toStreamable,
      toAsyncStreamable,
      broadcastProtocol,
      shareProtocol,
      shareSyncProtocol,
      drainableProtocol,
    });

    module.exports = {

      Stream,

      toStreamable,
      toAsyncStreamable,
      broadcastProtocol,
      shareProtocol,
      shareSyncProtocol,
      drainableProtocol,

      push,
      duplex,
      from,
      fromSync,

      pull,
      pullSync,
      pipeTo,
      pipeToSync,

      bytes,
      text,
      arrayBuffer,
      array,

      bytesSync,
      textSync,
      arrayBufferSync,
      arraySync,

      merge,

      broadcast,
      Broadcast,
      share,
      shareSync,
      Share,
      SyncShare,

      tap,
      tapSync,
      ondrain,

      fromReadable,
      fromWritable,
      toReadable,
      toReadableSync,
      toWritable,
    };
  },
});

module.exports = load("stream/iter");
