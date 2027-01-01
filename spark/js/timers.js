"use strict";

// node's lib/timers.js, lib/timers/promises.js and lib/internal/timers.js. The
// embedder's loop does the waiting, and runs one callback per step

const loop = require("spark:loop");
const internal = require("spark:internal");

const startedAt = native.now();
const now = () => native.now() - startedAt;

// node counts these in arrays its native side can read
const timeoutInfo = [0];
const immediateInfo = [0, 0, 0];
const { kCount, kRefCount, kHasOutstanding } = {
  kCount: 0,
  kRefCount: 1,
  kHasOutstanding: 2,
};

internal.addBinding("timers", () => ({
  timeoutInfo,
  immediateInfo,
  getLibuvNow: now,
  scheduleTimer() {},
  toggleTimerRef() {},
  toggleImmediateRef() {},
}));

const load = internal.port(require, {
  "timers": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      MathTrunc,
      ObjectDefineProperties,
      ObjectDefineProperty,
      SymbolDispose,
      SymbolToPrimitive,
    } = primordials;

    const binding = internalBinding('timers');
    const {
      immediateInfo,
    } = binding;
    const L = require('internal/linkedlist');
    const {
      async_id_symbol,
      Timeout,
      Immediate,
      cleanTimer,
      cleanImmediate,
      decRefCount,
      immediateInfoFields: {
        kCount,
        kRefCount,
      },
      kRefed,
      kHasPrimitive,
      timerListMap,
      timerListQueue,
      immediateQueue,
      insert,
      knownTimersById,
    } = require('internal/timers');
    const {
      promisify: { custom: customPromisify },
    } = require('internal/util');
    let debug = require('internal/util/debuglog').debuglog('timer', (fn) => {
      debug = fn;
    });
    const { validateFunction } = require('internal/validators');

    let timersPromises;
    let timers;

    const {

      emitDestroy,
    } = require('internal/async_hooks');

    function unenroll(item) {
      if (item._destroyed) {
        cleanTimer(item);
        return;
      }

      const wasEnrolled = item._idleNext !== null || item._idlePrev !== null;
      item._destroyed = true;

      if (item[kHasPrimitive])
        delete knownTimersById[item[async_id_symbol]];

      emitDestroy(item[async_id_symbol]);

      L.remove(item);

      if (item[kRefed]) {

        const msecs = MathTrunc(item._idleTimeout);
        const list = timerListMap[msecs];
        if (list !== undefined && L.isEmpty(list)) {
          debug('unenroll: list empty');
          timerListQueue.removeAt(list.priorityQueuePosition);
          delete timerListMap[list.msecs];
        }

        decRefCount();
      }

      if (wasEnrolled)
        cleanTimer(item);

      item._idleTimeout = -1;
    }

    function setTimeout(callback, after, ...args) {
      validateFunction(callback, 'callback');
      const timeout = new Timeout(callback, after, args.length ? args : undefined, false, true);
      insert(timeout, timeout._idleTimeout);
      return timeout;
    }

    ObjectDefineProperty(setTimeout, customPromisify, {
      __proto__: null,
      enumerable: true,
      get() {
        timersPromises ??= require('timers/promises');
        return timersPromises.setTimeout;
      },
    });

    function clearTimeout(timer) {
      if (timer?._onTimeout) {
        timer._onTimeout = null;
        unenroll(timer);
        return;
      }
      if (typeof timer === 'number' || typeof timer === 'string') {
        const timerInstance = knownTimersById[timer];
        if (timerInstance !== undefined) {
          timerInstance._onTimeout = null;
          unenroll(timerInstance);
        }
      }
    }

    function setInterval(callback, repeat, ...args) {
      validateFunction(callback, 'callback');
      const timeout = new Timeout(callback, repeat, args.length ? args : undefined, true, true);
      insert(timeout, timeout._idleTimeout);
      return timeout;
    }

    function clearInterval(timer) {

      clearTimeout(timer);
    }

    Timeout.prototype.close = function() {
      clearTimeout(this);
      return this;
    };

    Timeout.prototype[SymbolDispose] = function() {
      clearTimeout(this);
    };

    Timeout.prototype[SymbolToPrimitive] = function() {
      const id = this[async_id_symbol];
      if (!this[kHasPrimitive]) {
        this[kHasPrimitive] = true;
        knownTimersById[id] = this;
      }
      return id;
    };

    function setImmediate(callback, ...args) {
      validateFunction(callback, 'callback');
      return new Immediate(callback, args.length ? args : undefined);
    }

    ObjectDefineProperty(setImmediate, customPromisify, {
      __proto__: null,
      enumerable: true,
      get() {
        timersPromises ??= require('timers/promises');
        return timersPromises.setImmediate;
      },
    });

    function clearImmediate(immediate) {
      if (!immediate?._onImmediate || immediate._destroyed)
        return;

      immediateInfo[kCount]--;
      immediate._destroyed = true;

      if (immediate[kRefed] && --immediateInfo[kRefCount] === 0) {

        binding.toggleImmediateRef(false);
      }
      immediate[kRefed] = null;

      emitDestroy(immediate[async_id_symbol]);

      cleanImmediate(immediate);

      immediateQueue.remove(immediate);
    }

    Immediate.prototype[SymbolDispose] = function() {
      clearImmediate(this);
    };

    module.exports = timers = {
      setTimeout,
      clearTimeout,
      setImmediate,
      clearImmediate,
      setInterval,
      clearInterval,
    };

    ObjectDefineProperties(timers, {
      promises: {
        __proto__: null,
        configurable: true,
        enumerable: true,
        get() {
          timersPromises ??= require('timers/promises');
          return timersPromises;
        },
      },
    });
  },

  "timers/promises": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      FunctionPrototypeBind,
      Promise,
      PromiseReject,
      PromiseWithResolvers,
      ReflectConstruct,
      SafePromisePrototypeFinally,
      Symbol,
    } = primordials;

    const {
      Timeout,
      Immediate,
      insert,
    } = require('internal/timers');
    const {
      clearImmediate,
      clearInterval,
      clearTimeout,
    } = require('timers');

    const {
      AbortError,
      codes: {
        ERR_ILLEGAL_CONSTRUCTOR,
        ERR_INVALID_THIS,
      },
    } = require('internal/errors');

    const {
      validateAbortSignal,
      validateBoolean,
      validateObject,
      validateNumber,
    } = require('internal/validators');

    const {
      kEmptyObject,
    } = require('internal/util');

    const kScheduler = Symbol('kScheduler');
    let kResistStopPropagation;

    function cancelListenerHandler(clear, reject, signal) {
      if (!this._destroyed) {
        clear(this);
        reject(new AbortError(undefined, { cause: signal?.reason }));
      }
    }

    function setTimeout(after, value, options = kEmptyObject) {
      try {
        if (typeof after !== 'undefined') {
          validateNumber(after, 'delay');
        }

        validateObject(options, 'options');

        if (typeof options?.signal !== 'undefined') {
          validateAbortSignal(options.signal, 'options.signal');
        }

        if (typeof options?.ref !== 'undefined') {
          validateBoolean(options.ref, 'options.ref');
        }
      } catch (err) {
        return PromiseReject(err);
      }

      const { signal, ref = true } = options;

      if (signal?.aborted) {
        return PromiseReject(new AbortError(undefined, { cause: signal.reason }));
      }

      let oncancel;
      const { promise, resolve, reject } = PromiseWithResolvers();
      const timeout = new Timeout(resolve, after, [value], false, ref);
      insert(timeout, timeout._idleTimeout);
      if (signal) {
        oncancel = FunctionPrototypeBind(cancelListenerHandler,
                                         timeout, clearTimeout, reject, signal);
        kResistStopPropagation ??= require('internal/event_target').kResistStopPropagation;
        signal.addEventListener('abort', oncancel, { __proto__: null, [kResistStopPropagation]: true });
      }
      return oncancel !== undefined ?
        SafePromisePrototypeFinally(
          promise,
          () => signal.removeEventListener('abort', oncancel)) : promise;
    }

    function setImmediate(value, options = kEmptyObject) {
      try {
        validateObject(options, 'options');

        if (typeof options?.signal !== 'undefined') {
          validateAbortSignal(options.signal, 'options.signal');
        }

        if (typeof options?.ref !== 'undefined') {
          validateBoolean(options.ref, 'options.ref');
        }
      } catch (err) {
        return PromiseReject(err);
      }

      const { signal, ref = true } = options;

      if (signal?.aborted) {
        return PromiseReject(new AbortError(undefined, { cause: signal.reason }));
      }

      let oncancel;
      const { promise, resolve, reject } = PromiseWithResolvers();
      const immediate = new Immediate(resolve, [value]);
      if (!ref) immediate.unref();
      if (signal) {
        oncancel = FunctionPrototypeBind(cancelListenerHandler,
                                         immediate, clearImmediate, reject,
                                         signal);
        kResistStopPropagation ??= require('internal/event_target').kResistStopPropagation;
        signal.addEventListener('abort', oncancel, { __proto__: null, [kResistStopPropagation]: true });
      }
      return oncancel !== undefined ?
        SafePromisePrototypeFinally(
          promise,
          () => signal.removeEventListener('abort', oncancel)) : promise;
    }

    async function* setInterval(after, value, options = kEmptyObject) {
      if (typeof after !== 'undefined') {
        validateNumber(after, 'delay');
      }

      validateObject(options, 'options');

      if (typeof options?.signal !== 'undefined') {
        validateAbortSignal(options.signal, 'options.signal');
      }

      if (typeof options?.ref !== 'undefined') {
        validateBoolean(options.ref, 'options.ref');
      }

      const { signal, ref = true } = options;

      if (signal?.aborted) {
        throw new AbortError(undefined, { cause: signal.reason });
      }

      let onCancel;
      let interval;
      try {
        let notYielded = 0;
        let callback;
        interval = new Timeout(() => {
          notYielded++;
          if (callback) {
            callback();
            callback = undefined;
          }
        }, after, undefined, true, ref);
        insert(interval, interval._idleTimeout);
        if (signal) {
          onCancel = () => {
            clearInterval(interval);
            if (callback) {
              callback(
                PromiseReject(
                  new AbortError(undefined, { cause: signal.reason })));
              callback = undefined;
            }
          };
          kResistStopPropagation ??= require('internal/event_target').kResistStopPropagation;
          signal.addEventListener('abort', onCancel, { __proto__: null, once: true, [kResistStopPropagation]: true });
        }

        while (!signal?.aborted) {
          if (notYielded === 0) {
            await new Promise((resolve) => callback = resolve);
          }
          for (; notYielded > 0; notYielded--) {
            yield value;
          }
        }
        throw new AbortError(undefined, { cause: signal?.reason });
      } finally {
        clearInterval(interval);
        signal?.removeEventListener('abort', onCancel);
      }
    }

    class Scheduler {
      constructor() {
        throw new ERR_ILLEGAL_CONSTRUCTOR();
      }

      yield() {
        if (!this[kScheduler])
          throw new ERR_INVALID_THIS('Scheduler');
        return setImmediate();
      }

      wait(delay, options) {
        if (!this[kScheduler])
          throw new ERR_INVALID_THIS('Scheduler');
        return setTimeout(delay, undefined, options);
      }
    }

    module.exports = {
      setTimeout,
      setImmediate,
      setInterval,
      scheduler: ReflectConstruct(function() {
        this[kScheduler] = true;
      }, [], Scheduler),
    };
  },

  "internal/timers": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      MathMax,
      MathTrunc,
      NumberIsFinite,
      NumberIsNaN,
      NumberMIN_SAFE_INTEGER,
      ReflectApply,
      Symbol,
    } = primordials;

    const binding = internalBinding('timers');
    const {
      immediateInfo,
      timeoutInfo,
    } = binding;
    const {
      enqueueMicrotask,
    } = internalBinding('task_queue');

    const {
      getDefaultTriggerAsyncId,
      newAsyncId,
      initHooksExist,

      emitInit,
      emitBefore,
      emitAfter,
      emitDestroy,
      symbols: {
        async_local_storage_context_symbol,
      },
    } = require('internal/async_hooks');

    const async_id_symbol = Symbol('asyncId');
    const trigger_async_id_symbol = Symbol('triggerId');

    const kHasPrimitive = Symbol('kHasPrimitive');

    const {
      ERR_OUT_OF_RANGE,
    } = require('internal/errors').codes;
    const {
      validateFunction,
      validateNumber,
    } = require('internal/validators');

    const L = require('internal/linkedlist');
    const PriorityQueue = require('internal/priority_queue');

    const { inspect } = require('internal/util/inspect');
    let debug = require('internal/util/debuglog').debuglog('timer', (fn) => {
      debug = fn;
    });

    const AsyncContextFrame = require('internal/async_context_frame');

    const async_context_frame = Symbol('kAsyncContextFrame');

    function removeStoresFromResource(resource) {
      if (AsyncContextFrame.enabled) {
        if (resource[async_context_frame] !== undefined) {
          resource[async_context_frame] = undefined;
        }
      } else if (resource[async_local_storage_context_symbol] !== undefined) {
        resource[async_local_storage_context_symbol] = undefined;
      }
    }

    function cleanTimer(timer) {
      removeStoresFromResource(timer);
      timer._onTimeout = undefined;
      timer._timerArgs = undefined;
    }

    function cleanImmediate(immediate) {
      removeStoresFromResource(immediate);
      immediate._onImmediate = undefined;
      immediate._argv = undefined;
    }

    function enqueueRemoveStoresFromResource(resource) {
      enqueueMicrotask(() => removeStoresFromResource(resource));
    }

    function enqueueRemoveStoresIfNotReinserted(resource) {
      enqueueMicrotask(() => {
        if (!resource._idleNext && !resource._idlePrev)
          removeStoresFromResource(resource);
      });
    }

    const kCount = 0;
    const kRefCount = 1;
    const kHasOutstanding = 2;

    const TIMEOUT_MAX = 2 ** 31 - 1;

    let timerListId = NumberMIN_SAFE_INTEGER;

    const kRefed = Symbol('refed');

    let nextExpiry = Infinity;

    timeoutInfo[0] = 0;

    const timerListQueue = new PriorityQueue(compareTimersLists, setPosition);

    const timerListMap = { __proto__: null };

    const knownTimersById = { __proto__: null };

    function initAsyncResource(resource, type) {
      const asyncId = resource[async_id_symbol] = newAsyncId();
      const triggerAsyncId =
        resource[trigger_async_id_symbol] = getDefaultTriggerAsyncId();
      resource[async_context_frame] = AsyncContextFrame.current();
      if (initHooksExist())
        emitInit(asyncId, type, triggerAsyncId, resource);
    }

    let warnedNegativeNumber = false;
    let warnedNotNumber = false;

    class Timeout {

      constructor(callback, after, args, isRepeat, isRefed) {
        if (after === undefined) {
          after = 1;
        } else {
          after *= 1;
        }

        if (!(after >= 1 && after <= TIMEOUT_MAX)) {
          if (after > TIMEOUT_MAX) {
            process.emitWarning(`${after} does not fit into` +
                                ' a 32-bit signed integer.' +
                                '\nTimeout duration was set to 1.',
                                'TimeoutOverflowWarning');
          } else if (after < 0 && !warnedNegativeNumber) {
            warnedNegativeNumber = true;
            process.emitWarning(`${after} is a negative number.` +
                                '\nTimeout duration was set to 1.',
                                'TimeoutNegativeWarning');
          } else if (NumberIsNaN(after) && !warnedNotNumber) {
            warnedNotNumber = true;
            process.emitWarning(`${after} is not a number.` +
                                '\nTimeout duration was set to 1.',
                                'TimeoutNaNWarning');
          }
          after = 1;
        }

        this._idleTimeout = after;
        this._idlePrev = this;
        this._idleNext = this;
        this._idleStart = null;
        this._onTimeout = callback;
        this._timerArgs = args;
        this._repeat = isRepeat ? after : null;
        this._destroyed = false;

        if (isRefed)
          incRefCount();
        this[kRefed] = isRefed;
        this[kHasPrimitive] = false;

        initAsyncResource(this, 'Timeout');
      }

      [inspect.custom](_, options) {
        return inspect(this, {
          ...options,

          depth: 0,

          customInspect: false,
        });
      }

      refresh() {
        if (this[kRefed])
          active(this);
        else
          unrefActive(this);

        return this;
      }

      unref() {
        if (this[kRefed]) {
          this[kRefed] = false;
          if (!this._destroyed)
            decRefCount();
        }
        return this;
      }

      ref() {
        if (!this[kRefed]) {
          this[kRefed] = true;
          if (!this._destroyed)
            incRefCount();
        }
        return this;
      }

      hasRef() {
        return this[kRefed];
      }
    }

    class TimersList {
      constructor(expiry, msecs) {
        this._idleNext = this;
        this._idlePrev = this;
        this.expiry = expiry;
        this.id = timerListId++;
        this.msecs = msecs;
        this.priorityQueuePosition = null;
      }

      [inspect.custom](_, options) {
        return inspect(this, {
          ...options,

          depth: 0,

          customInspect: false,
        });
      }
    }

    class ImmediateList {
      constructor() {
        this.head = null;
        this.tail = null;
      }

      append(item) {
        if (this.tail !== null) {
          this.tail._idleNext = item;
          item._idlePrev = this.tail;
        } else {
          this.head = item;
        }
        this.tail = item;
      }

      remove(item) {
        if (item._idleNext) {
          item._idleNext._idlePrev = item._idlePrev;
        }

        if (item._idlePrev) {
          item._idlePrev._idleNext = item._idleNext;
        }

        if (item === this.head)
          this.head = item._idleNext;
        if (item === this.tail)
          this.tail = item._idlePrev;

        item._idleNext = null;
        item._idlePrev = null;
      }
    }

    const immediateQueue = new ImmediateList();

    function incRefCount() {
      if (timeoutInfo[0]++ === 0) {

        binding.toggleTimerRef(true);
      }
    }

    function decRefCount() {
      if (--timeoutInfo[0] === 0) {

        binding.toggleTimerRef(false);
      }
    }

    function active(item) {
      insertGuarded(item, true);
    }

    function unrefActive(item) {
      insertGuarded(item, false);
    }

    function insertGuarded(item, refed) {
      const msecs = item._idleTimeout;
      if (msecs < 0 || msecs === undefined)
        return;

      insert(item, msecs);

      const isDestroyed = item._destroyed;
      if (isDestroyed || !item[async_id_symbol]) {
        item._destroyed = false;
        initAsyncResource(item, 'Timeout');
      }

      if (isDestroyed) {
        if (refed)
          incRefCount();
      } else if (refed === !item[kRefed]) {
        if (refed)
          incRefCount();
        else
          decRefCount();
      }
      item[kRefed] = refed;
    }

    function insert(item, msecs, start = binding.getLibuvNow()) {

      msecs = MathTrunc(msecs);
      item._idleStart = start;

      let list = timerListMap[msecs];
      if (list === undefined) {
        debug('no %d list was found in insert, creating a new one', msecs);
        const expiry = start + msecs;
        timerListMap[msecs] = list = new TimersList(expiry, msecs);
        timerListQueue.insert(list);

        if (nextExpiry > expiry) {

          binding.scheduleTimer(msecs);
          nextExpiry = expiry;
        }
      }

      L.append(list, item);
    }

    function setUnrefTimeout(callback, after) {

      validateFunction(callback, 'callback');

      const timer = new Timeout(callback, after, undefined, false, false);
      insert(timer, timer._idleTimeout);

      return timer;
    }

    function reuseOrCreateUnrefTimeout(timer, callback, after, arg) {
      if (timer !== undefined && timer !== null &&
          timer._destroyed && timer._repeat === null && !timer[kHasPrimitive]) {
        timer._idleTimeout = after;
        timer._onTimeout = callback;
        const args = timer._timerArgs;
        if (args === undefined) {
          timer._timerArgs = [arg];
        } else {
          args[0] = arg;
        }

        unrefActive(timer);
        return timer;
      }

      timer = new Timeout(callback, after, [arg], false, false);
      insert(timer, timer._idleTimeout);

      return timer;
    }

    function getTimerDuration(msecs, name) {
      validateNumber(msecs, name);
      if (msecs < 0 || !NumberIsFinite(msecs)) {
        throw new ERR_OUT_OF_RANGE(name, 'a non-negative finite number', msecs);
      }

      if (msecs > TIMEOUT_MAX) {
        process.emitWarning(`${msecs} does not fit into a 32-bit signed integer.` +
                            `\nTimer duration was truncated to ${TIMEOUT_MAX}.`,
                            'TimeoutOverflowWarning');
        return TIMEOUT_MAX;
      }

      return msecs;
    }

    function compareTimersLists(a, b) {
      const expiryDiff = a.expiry - b.expiry;
      if (expiryDiff === 0) {
        return a.id - b.id;
      }
      return expiryDiff;
    }

    function setPosition(node, pos) {
      node.priorityQueuePosition = pos;
    }

    function getTimerCallbacks(runNextTicks) {

      const outstandingQueue = new ImmediateList();

      let prevImmediate;
      function processImmediate() {
        const queue = outstandingQueue.head !== null ?
          outstandingQueue : immediateQueue;
        let immediate = queue.head;

        if (queue !== outstandingQueue) {
          queue.head = queue.tail = null;
          immediateInfo[kHasOutstanding] = 1;
        }

        let ranAtLeastOneImmediate = false;
        while (immediate !== null) {
          if (ranAtLeastOneImmediate)
            runNextTicks();
          else
            ranAtLeastOneImmediate = true;

          if (immediate._destroyed) {
            outstandingQueue.head = immediate = prevImmediate._idleNext;
            continue;
          }

          immediate._destroyed = true;

          immediateInfo[kCount]--;
          if (immediate[kRefed])
            immediateInfo[kRefCount]--;
          immediate[kRefed] = null;

          prevImmediate = immediate;

          const priorContextFrame =
            AsyncContextFrame.exchange(immediate[async_context_frame]);

          const asyncId = immediate[async_id_symbol];
          emitBefore(asyncId, immediate[trigger_async_id_symbol], immediate);

          let threw = true;
          try {
            const argv = immediate._argv;
            if (!argv)
              immediate._onImmediate();
            else
              immediate._onImmediate(...argv);
            threw = false;
          } finally {
            if (threw) {
              immediate._onImmediate = undefined;
              immediate._argv = undefined;
              enqueueRemoveStoresFromResource(immediate);
            } else {
              cleanImmediate(immediate);
            }

            emitDestroy(asyncId);

            outstandingQueue.head = immediate = immediate._idleNext;
          }

          emitAfter(asyncId);

          AsyncContextFrame.set(priorContextFrame);
        }

        if (queue === outstandingQueue)
          outstandingQueue.head = null;
        immediateInfo[kHasOutstanding] = 0;
      }

      function processTimers(now) {
        debug('process timer lists %d', now);
        nextExpiry = Infinity;

        let list;
        let ranAtLeastOneList = false;
        while ((list = timerListQueue.peek()) != null) {
          if (list.expiry > now) {
            nextExpiry = list.expiry;
            return timeoutInfo[0] > 0 ? nextExpiry : -nextExpiry;
          }
          if (ranAtLeastOneList)
            runNextTicks();
          else
            ranAtLeastOneList = true;
          listOnTimeout(list, now);
        }
        return 0;
      }

      function listOnTimeout(list, now) {
        const msecs = list.msecs;

        debug('timeout callback %d', msecs);

        let ranAtLeastOneTimer = false;
        let timer;
        while ((timer = L.peek(list)) != null) {
          const diff = now - timer._idleStart;

          if (diff < msecs) {
            list.expiry = MathMax(timer._idleStart + msecs, now + 1);
            list.id = timerListId++;
            timerListQueue.percolateDown(1);
            debug('%d list wait because diff is %d', msecs, diff);
            return;
          }

          if (ranAtLeastOneTimer)
            runNextTicks();
          else
            ranAtLeastOneTimer = true;

          L.remove(timer);

          const asyncId = timer[async_id_symbol];

          if (!timer._onTimeout) {
            if (!timer._destroyed) {
              timer._destroyed = true;

              cleanTimer(timer);

              if (timer[kHasPrimitive])
                delete knownTimersById[asyncId];

              if (timer[kRefed])
                timeoutInfo[0]--;

              emitDestroy(asyncId);
            }
            continue;
          }

          const priorContextFrame =
            AsyncContextFrame.exchange(timer[async_context_frame]);

          emitBefore(asyncId, timer[trigger_async_id_symbol], timer);

          let start;
          if (timer._repeat) {

            start = binding.getLibuvNow();
          }

          let threw = true;
          try {
            const args = timer._timerArgs;
            if (args === undefined)
              timer._onTimeout();
            else
              ReflectApply(timer._onTimeout, timer, args);
            threw = false;
          } finally {
            if (timer._repeat && timer._idleTimeout !== -1) {
              timer._idleTimeout = timer._repeat;
              insert(timer, timer._idleTimeout, start);
            } else if (!timer._idleNext && !timer._idlePrev) {
              if (timer._destroyed) {
                timer._onTimeout = undefined;
                timer._timerArgs = undefined;
                if (threw)
                  enqueueRemoveStoresIfNotReinserted(timer);
                else
                  removeStoresFromResource(timer);
              } else {
                if (threw)
                  enqueueRemoveStoresIfNotReinserted(timer);
                else
                  removeStoresFromResource(timer);

                timer._destroyed = true;

                if (timer[kHasPrimitive])
                  delete knownTimersById[asyncId];

                if (timer[kRefed])
                  timeoutInfo[0]--;

                emitDestroy(asyncId);
              }
            }
          }

          emitAfter(asyncId);

          AsyncContextFrame.set(priorContextFrame);
        }

        debug('%d list empty', msecs);

        if (list === timerListMap[msecs]) {
          delete timerListMap[msecs];
          timerListQueue.shift();
        }
      }

      return {
        processImmediate,
        processTimers,
      };
    }

    class Immediate {
      constructor(callback, args) {
        this._idleNext = null;
        this._idlePrev = null;
        this._onImmediate = callback;
        this._argv = args;
        this._destroyed = false;
        this[kRefed] = false;

        initAsyncResource(this, 'Immediate');

        this.ref();
        immediateInfo[kCount]++;

        immediateQueue.append(this);
      }

      ref() {
        if (this[kRefed] === false) {
          this[kRefed] = true;

          if (immediateInfo[kRefCount]++ === 0) {

            binding.toggleImmediateRef(true);
          }
        }
        return this;
      }

      unref() {
        if (this[kRefed] === true) {
          this[kRefed] = false;
          if (--immediateInfo[kRefCount] === 0) {

            binding.toggleImmediateRef(false);
          }
        }
        return this;
      }

      hasRef() {
        return !!this[kRefed];
      }
    }

    module.exports = {
      TIMEOUT_MAX,
      kTimeout: Symbol('timeout'),
      async_id_symbol,
      trigger_async_id_symbol,
      async_context_frame,
      Timeout,
      Immediate,
      cleanImmediate,
      cleanTimer,
      kRefed,
      kHasPrimitive,
      initAsyncResource,
      setUnrefTimeout,
      reuseOrCreateUnrefTimeout,
      getTimerDuration,
      immediateQueue,
      getTimerCallbacks,
      immediateInfoFields: {
        kCount,
        kRefCount,
        kHasOutstanding,
      },
      active,
      unrefActive,
      insert,
      timerListMap,
      timerListQueue,
      decRefCount,
      incRefCount,
      knownTimersById,
    };
  },

  "internal/linkedlist": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    function init(list) {
      list._idleNext = list;
      list._idlePrev = list;
      return list;
    }

    function peek(list) {
      if (list._idlePrev === list) return null;
      return list._idlePrev;
    }

    function remove(item) {
      if (item._idleNext) {
        item._idleNext._idlePrev = item._idlePrev;
      }

      if (item._idlePrev) {
        item._idlePrev._idleNext = item._idleNext;
      }

      item._idleNext = null;
      item._idlePrev = null;
    }

    function append(list, item) {
      if (item._idleNext || item._idlePrev) {
        remove(item);
      }

      item._idleNext = list._idleNext;
      item._idlePrev = list;

      list._idleNext._idlePrev = item;
      list._idleNext = item;
    }

    function isEmpty(list) {
      return list._idleNext === list;
    }

    module.exports = {
      init,
      peek,
      remove,
      append,
      isEmpty,
    };
  },

  "internal/priority_queue": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    module.exports = class PriorityQueue {
      #compare = (a, b) => a - b;
      #heap = [undefined, undefined];
      #setPosition;
      #size = 0;

      constructor(comparator, setPosition) {
        if (comparator !== undefined)
          this.#compare = comparator;
        if (setPosition !== undefined)
          this.#setPosition = setPosition;
      }

      insert(value) {
        const heap = this.#heap;
        const pos = ++this.#size;
        heap[pos] = value;

        this.percolateUp(pos);
      }

      peek() {
        return this.#heap[1];
      }

      peekBottom() {
        return this.#heap[this.#size];
      }

      percolateDown(pos) {
        const compare = this.#compare;
        const setPosition = this.#setPosition;
        const hasSetPosition = setPosition !== undefined;
        const heap = this.#heap;
        const size = this.#size;
        const hsize = size >> 1;
        const item = heap[pos];

        while (pos <= hsize) {
          let child = pos << 1;
          const nextChild = child + 1;
          let childItem = heap[child];

          if (nextChild <= size && compare(heap[nextChild], childItem) < 0) {
            child = nextChild;
            childItem = heap[nextChild];
          }

          if (compare(item, childItem) <= 0) break;

          if (hasSetPosition)
            setPosition(childItem, pos);

          heap[pos] = childItem;
          pos = child;
        }

        heap[pos] = item;
        if (hasSetPosition)
          setPosition(item, pos);
      }

      percolateUp(pos) {
        const heap = this.#heap;
        const compare = this.#compare;
        const setPosition = this.#setPosition;
        const hasSetPosition = setPosition !== undefined;
        const item = heap[pos];

        while (pos > 1) {
          const parent = pos >> 1;
          const parentItem = heap[parent];
          if (compare(parentItem, item) <= 0)
            break;
          heap[pos] = parentItem;
          if (hasSetPosition)
            setPosition(parentItem, pos);
          pos = parent;
        }

        heap[pos] = item;
        if (hasSetPosition)
          setPosition(item, pos);
      }

      removeAt(pos) {
        const heap = this.#heap;
        let size = this.#size;
        heap[pos] = heap[size];
        heap[size] = undefined;
        size = --this.#size;

        if (size > 0 && pos <= size) {
          if (pos > 1 && this.#compare(heap[pos >> 1], heap[pos]) > 0)
            this.percolateUp(pos);
          else
            this.percolateDown(pos);
        }
      }

      shift() {
        const heap = this.#heap;
        const value = heap[1];
        if (value === undefined)
          return;

        this.removeAt(1);

        return value;
      }
    };
  },
});

const timers = load("internal/timers");
internal.asyncHooks.setTimers(timers);
const AsyncContextFrame = internal.find("internal/async_context_frame");

// node runs ticks and promise jobs between callbacks. That's for the embedder
// to do here, so we leave node's loop there and carry on in the next step
const paused = Symbol("paused");
const { processTimers, processImmediate } = timers.getTimerCallbacks(() => {
  throw paused;
});

const { apply } = Reflect;
// node goes on at once after an error that the program took, and leaves ticks and
// promise jobs for after the next callback
function run(callbacks, hasMore, ...args) {
  do {
    try {
      apply(callbacks, undefined, args);
      return;
    } catch (thrown) {
      if (thrown === paused) return;
      if (!loop.modules.has("node:process") || !hasMore()) throw thrown;
      loop.modules.load("node:process");
      internal.internalBinding("errors").triggerUncaughtException(thrown, false);
      AsyncContextFrame.set(undefined);
    }
  } while (hasMore());
}

// like libuv, each turn of the loop runs the timers that were due when it
// began, looks for answers from outside, runs the immediates and then tells of
// the handles that were closed
const dueTimers = 0;
const answers = 1;
const setImmediates = 2;
const closes = 3;
let phase = dueTimers;
let turnedAt;
let steps = 0;
let outstanding = false;
// what node's native side leaves for later, which goes before the immediates.
// What isn't refed doesn't keep the loop going, and waits for something that does
const natively = [];
let nativelyRefed = 0;
internal.soon = (callback, refed = true) => {
  if (refed) nativelyRefed++;
  natively.push(refed ? () => (nativelyRefed--, callback()) : callback);
};

const closed = [];
// how many of them are for this turn
let closing = 0;
internal.closed = (callback) => {
  closed.push(callback);
};

const nextExpiry = () => timers.timerListQueue.peek()?.expiry;
const isBusy = () =>
  nativelyRefed > 0 || closed.length > 0 || immediateInfo[kRefCount] > 0;
const hasImmediates = () =>
  immediateInfo[kHasOutstanding] !== 0 || immediateInfo[kCount] > 0;

loop.addSource({
  step() {
    // other sources may never run out of things to do
    if (phase === answers && ++steps > 1000) phase = setImmediates;
    if (phase === setImmediates) {
      if (!outstanding && natively.length > 0) {
        natively.shift()();
        return true;
      }
      if (outstanding || hasImmediates()) {
        outstanding = true;
        run(processImmediate, () => immediateInfo[kHasOutstanding] !== 0);
        outstanding = immediateInfo[kHasOutstanding] !== 0;
        if (!outstanding) startCloses();
        return true;
      }
      startCloses();
    }
    if (phase === closes) {
      if (closing > 0) {
        closing--;
        closed.shift()();
        return true;
      }
      startTurn();
    }
    if (phase === dueTimers) {
      turnedAt ??= now();
      if (nextExpiry() <= turnedAt) {
        run(processTimers, () => nextExpiry() <= turnedAt, turnedAt);
        return true;
      }
      phase = answers;
      steps = 0;
    }
    return false;
  },
  // asked once no source has anything to do, just before the embedder looks for
  // answers
  wait() {
    phase = setImmediates;
    if (isBusy() || natively.length > 0 || immediateInfo[kHasOutstanding] !== 0) return 0;
    const expiry = nextExpiry();
    return expiry === undefined ? -1 : Math.max(expiry - now(), 0);
  },
  alive: () => timeoutInfo[0] > 0 || isBusy() || (natively.length > 0 && turnedAt !== undefined),
  resources: () => [
    ...new Array(timeoutInfo[0]).fill("Timeout"),
    ...new Array(immediateInfo[kRefCount]).fill("Immediate"),
  ],
});

function startCloses() {
  phase = closes;
  closing = closed.length;
}

function startTurn() {
  phase = dueTimers;
  turnedAt = undefined;
}

module.exports = load("timers");
