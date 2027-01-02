"use strict";

// node's lib/async_hooks.js and what it stands on. Its internal/async_hooks goes
// by another name here, as the one that other files get only hands over to it
// once a program uses it: see "async_hooks" in spark:internal

const internal = require("spark:internal");

const files = {
  "async_hooks": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeIncludes,
      ArrayPrototypeIndexOf,
      ArrayPrototypePush,
      ArrayPrototypeSplice,
      ArrayPrototypeUnshift,
      FunctionPrototypeBind,
      NumberIsSafeInteger,
      ObjectDefineProperties,
      ObjectFreeze,
      ReflectApply,
      Symbol,
    } = primordials;

    const {
      ERR_ASYNC_CALLBACK,
      ERR_ASYNC_TYPE,
      ERR_INVALID_ASYNC_ID,
      ERR_INVALID_ARG_VALUE,
    } = require('internal/errors').codes;
    const {
      kEmptyObject,
    } = require('internal/util');
    const {
      validateBoolean,
      validateFunction,
      validateString,
    } = require('internal/validators');
    const internal_async_hooks = require('internal/async_hooks');

    const AsyncContextFrame = require('internal/async_context_frame');

    const { registerDestroyHook, kNoPromiseHook } = internal_async_hooks;
    const {
      asyncWrap,
      executionAsyncId,
      triggerAsyncId,

      hasAsyncIdStack,
      getHookArrays,
      enableHooks,
      disableHooks,
      updatePromiseHookMode,
      executionAsyncResource,

      newAsyncId,
      getDefaultTriggerAsyncId,
      emitInit,
      emitBefore,
      emitAfter,
      emitDestroy,
      initHooksExist,
      destroyHooksExist,
    } = internal_async_hooks;

    const {
      async_id_symbol, trigger_async_id_symbol,
      init_symbol, before_symbol, after_symbol, destroy_symbol,
      promise_resolve_symbol,
    } = internal_async_hooks.symbols;

    const {
      kInit, kBefore, kAfter, kDestroy, kTotals, kPromiseResolve,
    } = internal_async_hooks.constants;

    class AsyncHook {
      constructor({ init, before, after, destroy, promiseResolve, trackPromises }) {
        if (init !== undefined && typeof init !== 'function')
          throw new ERR_ASYNC_CALLBACK('hook.init');
        if (before !== undefined && typeof before !== 'function')
          throw new ERR_ASYNC_CALLBACK('hook.before');
        if (after !== undefined && typeof after !== 'function')
          throw new ERR_ASYNC_CALLBACK('hook.after');
        if (destroy !== undefined && typeof destroy !== 'function')
          throw new ERR_ASYNC_CALLBACK('hook.destroy');
        if (promiseResolve !== undefined && typeof promiseResolve !== 'function')
          throw new ERR_ASYNC_CALLBACK('hook.promiseResolve');
        if (trackPromises !== undefined) {
          validateBoolean(trackPromises, 'trackPromises');
        }

        this[init_symbol] = init;
        this[before_symbol] = before;
        this[after_symbol] = after;
        this[destroy_symbol] = destroy;
        this[promise_resolve_symbol] = promiseResolve;
        if (trackPromises === false) {
          if (promiseResolve) {
            throw new ERR_INVALID_ARG_VALUE('trackPromises',
                                            trackPromises, 'must not be false when promiseResolve is enabled');
          }
          this[kNoPromiseHook] = true;
        } else {

          this[kNoPromiseHook] = false;
        }
      }

      enable() {

        const { 0: hooks_array, 1: hook_fields } = getHookArrays();

        if (ArrayPrototypeIncludes(hooks_array, this))
          return this;

        const prev_kTotals = hook_fields[kTotals];

        hook_fields[kTotals] = hook_fields[kInit] += +!!this[init_symbol];
        hook_fields[kTotals] += hook_fields[kBefore] += +!!this[before_symbol];
        hook_fields[kTotals] += hook_fields[kAfter] += +!!this[after_symbol];
        hook_fields[kTotals] += hook_fields[kDestroy] += +!!this[destroy_symbol];
        hook_fields[kTotals] +=
            hook_fields[kPromiseResolve] += +!!this[promise_resolve_symbol];
        ArrayPrototypePush(hooks_array, this);

        if (prev_kTotals === 0 && hook_fields[kTotals] > 0) {
          enableHooks();
        }

        if (!this[kNoPromiseHook]) {
          updatePromiseHookMode();
        }

        return this;
      }

      disable() {
        const { 0: hooks_array, 1: hook_fields } = getHookArrays();

        const index = ArrayPrototypeIndexOf(hooks_array, this);
        if (index === -1)
          return this;

        const prev_kTotals = hook_fields[kTotals];

        hook_fields[kTotals] = hook_fields[kInit] -= +!!this[init_symbol];
        hook_fields[kTotals] += hook_fields[kBefore] -= +!!this[before_symbol];
        hook_fields[kTotals] += hook_fields[kAfter] -= +!!this[after_symbol];
        hook_fields[kTotals] += hook_fields[kDestroy] -= +!!this[destroy_symbol];
        hook_fields[kTotals] +=
            hook_fields[kPromiseResolve] -= +!!this[promise_resolve_symbol];
        ArrayPrototypeSplice(hooks_array, index, 1);

        if (prev_kTotals > 0 && hook_fields[kTotals] === 0) {
          disableHooks();
        }

        return this;
      }
    }

    function createHook(fns) {
      return new AsyncHook(fns);
    }

    const destroyedSymbol = Symbol('destroyed');
    const contextFrameSymbol = Symbol('context_frame');

    class AsyncResource {
      constructor(type, opts = kEmptyObject) {
        validateString(type, 'type');

        let triggerAsyncId = opts;
        let requireManualDestroy = false;
        if (typeof opts !== 'number') {
          triggerAsyncId = opts.triggerAsyncId === undefined ?
            getDefaultTriggerAsyncId() : opts.triggerAsyncId;
          requireManualDestroy = !!opts.requireManualDestroy;
        }

        if (!NumberIsSafeInteger(triggerAsyncId) || triggerAsyncId < -1) {
          throw new ERR_INVALID_ASYNC_ID('triggerAsyncId', triggerAsyncId);
        }

        this[contextFrameSymbol] = AsyncContextFrame.current();

        const asyncId = newAsyncId();
        this[async_id_symbol] = asyncId;
        this[trigger_async_id_symbol] = triggerAsyncId;

        if (initHooksExist()) {
          if (type.length === 0) {
            throw new ERR_ASYNC_TYPE(type);
          }

          emitInit(asyncId, type, triggerAsyncId, this);
        }

        if (!requireManualDestroy && destroyHooksExist()) {

          const destroyed = { destroyed: false };
          this[destroyedSymbol] = destroyed;
          registerDestroyHook(this, asyncId, destroyed);
        }
      }

      runInAsyncScope(fn, thisArg, ...args) {
        const asyncId = this[async_id_symbol];
        emitBefore(asyncId, this[trigger_async_id_symbol], this);

        const contextFrame = this[contextFrameSymbol];
        const prior = AsyncContextFrame.exchange(contextFrame);
        try {
          return ReflectApply(fn, thisArg, args);
        } finally {
          AsyncContextFrame.set(prior);
          if (hasAsyncIdStack())
            emitAfter(asyncId);
        }
      }

      emitDestroy() {
        if (this[destroyedSymbol] !== undefined) {
          this[destroyedSymbol].destroyed = true;
        }
        emitDestroy(this[async_id_symbol]);
        return this;
      }

      asyncId() {
        return this[async_id_symbol];
      }

      triggerAsyncId() {
        return this[trigger_async_id_symbol];
      }

      bind(fn, thisArg) {
        validateFunction(fn, 'fn');
        let bound;
        if (thisArg === undefined) {
          const resource = this;
          bound = function(...args) {
            ArrayPrototypeUnshift(args, fn, this);
            return ReflectApply(resource.runInAsyncScope, resource, args);
          };
        } else {
          bound = FunctionPrototypeBind(this.runInAsyncScope, this, fn, thisArg);
        }
        ObjectDefineProperties(bound, {
          'length': {
            __proto__: null,
            configurable: true,
            enumerable: false,
            value: fn.length,
            writable: false,
          },
        });
        return bound;
      }

      static bind(fn, type, thisArg) {
        type ||= fn.name;
        return (new AsyncResource(type || 'bound-anonymous-fn')).bind(fn, thisArg);
      }
    }

    module.exports = {

      get AsyncLocalStorage() {
        return AsyncContextFrame.enabled ?
          require('internal/async_local_storage/async_context_frame') :
          require('internal/async_local_storage/async_hooks');
      },
      createHook,
      executionAsyncId,
      triggerAsyncId,
      executionAsyncResource,
      asyncWrapProviders: ObjectFreeze({ __proto__: null, ...asyncWrap.Providers }),

      AsyncResource,
    };
  },

  "internal/async_hooks": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeSlice,
      ErrorCaptureStackTrace,
      ObjectDefineProperty,
      ObjectPrototypeHasOwnProperty,
      ReflectApply,
      Symbol,
    } = primordials;

    const { exitCodes: { kGenericUserError } } = internalBinding('errors');

    const async_wrap = internalBinding('async_wrap');
    const { setCallbackTrampoline } = async_wrap;

    const {
      async_hook_fields,
      async_id_fields,
      execution_async_resources,
    } = async_wrap;

    const {
      pushAsyncContext: pushAsyncContext_,
      popAsyncContext: popAsyncContext_,
      executionAsyncResource: executionAsyncResource_,
      clearAsyncIdStack,
    } = async_wrap;

    const active_hooks = {

      array: [],

      call_depth: 0,

      tmp_array: null,

      tmp_fields: null,
    };

    const { registerDestroyHook } = async_wrap;
    const { enqueueMicrotask } = internalBinding('task_queue');
    const { resource_symbol, owner_symbol } = internalBinding('symbols');

    const {
      kInit, kBefore, kAfter, kDestroy, kTotals, kPromiseResolve,
      kCheck, kExecutionAsyncId, kAsyncIdCounter, kTriggerAsyncId,
      kDefaultTriggerAsyncId, kStackLength, kUsesExecutionAsyncResource,
    } = async_wrap.constants;

    const { async_id_symbol,
            trigger_async_id_symbol } = internalBinding('symbols');

    let inspect;

    const {
      init_symbol, before_symbol, after_symbol, destroy_symbol,
      promise_resolve_symbol, async_local_storage_context_symbol,
      kNoPromiseHook,
    } = async_wrap.names;
    const emitBeforeNative = emitHookFactory(before_symbol, 'emitBeforeNative');
    const emitAfterNative = emitHookFactory(after_symbol, 'emitAfterNative');
    const emitDestroyNative = emitHookFactory(destroy_symbol, 'emitDestroyNative');
    const emitPromiseResolveNative =
        emitHookFactory(promise_resolve_symbol, 'emitPromiseResolveNative');

    let domain_cb;
    function useDomainTrampoline(fn) {
      domain_cb = fn;
    }

    function callbackTrampoline(asyncId, resource, cb, ...args) {
      const index = async_hook_fields[kStackLength] - 1;
      execution_async_resources[index] = resource;

      if (asyncId !== 0 && hasHooks(kBefore))
        emitBeforeNative(asyncId);

      let result;
      if (asyncId === 0 && typeof domain_cb === 'function') {
        args.unshift(cb);
        result = ReflectApply(domain_cb, this, args);
      } else {
        result = ReflectApply(cb, this, args);
      }

      if (asyncId !== 0 && hasHooks(kAfter))
        emitAfterNative(asyncId);

      execution_async_resources.pop();
      return result;
    }

    const topLevelResource = {};

    function executionAsyncResource() {

      async_hook_fields[kUsesExecutionAsyncResource] = 1;

      const index = async_hook_fields[kStackLength] - 1;
      if (index === -1) return topLevelResource;
      const resource = execution_async_resources[index] ||
        executionAsyncResource_(index);
      return lookupPublicResource(resource);
    }

    function inspectExceptionValue(e) {
      inspect ??= require('internal/util/inspect').inspect;
      return { message: inspect(e) };
    }

    function fatalError(e) {
      if (typeof e?.stack === 'string') {
        process._rawDebug(e.stack);
      } else {
        const o = inspectExceptionValue(e);
        ErrorCaptureStackTrace(o, fatalError);
        process._rawDebug(o.stack);
      }

      const { getOptionValue } = require('internal/options');
      if (getOptionValue('--abort-on-uncaught-exception')) {
        process.abort();
      }
      process.exit(kGenericUserError);
    }

    function lookupPublicResource(resource) {
      if (typeof resource !== 'object' || resource === null) return resource;

      const publicResource = resource[resource_symbol];
      if (publicResource !== undefined)
        return publicResource;
      return resource;
    }

    function emitInitNative(asyncId, type, triggerAsyncId, resource, isPromiseHook) {
      active_hooks.call_depth += 1;
      resource = lookupPublicResource(resource);

      try {

        for (var i = 0; i < active_hooks.array.length; i++) {
          if (typeof active_hooks.array[i][init_symbol] === 'function') {
            if (isPromiseHook &&
                active_hooks.array[i][kNoPromiseHook]) {
              continue;
            }
            active_hooks.array[i][init_symbol](
              asyncId, type, triggerAsyncId,
              resource,
            );
          }
        }
      } catch (e) {
        fatalError(e);
      } finally {
        active_hooks.call_depth -= 1;
      }

      if (active_hooks.call_depth === 0 && active_hooks.tmp_array !== null) {
        restoreActiveHooks();
      }
    }

    function emitHook(symbol, asyncId, isPromiseHook) {
      active_hooks.call_depth += 1;

      try {

        for (var i = 0; i < active_hooks.array.length; i++) {
          if (typeof active_hooks.array[i][symbol] === 'function') {
            if (isPromiseHook &&
                active_hooks.array[i][kNoPromiseHook]) {
              continue;
            }
            active_hooks.array[i][symbol](asyncId);
          }
        }
      } catch (e) {
        fatalError(e);
      } finally {
        active_hooks.call_depth -= 1;
      }

      if (active_hooks.call_depth === 0 && active_hooks.tmp_array !== null) {
        restoreActiveHooks();
      }
    }

    function emitHookFactory(symbol, name) {
      const fn = emitHook.bind(undefined, symbol);

      ObjectDefineProperty(fn, 'name', {
        __proto__: null,
        value: name,
      });
      return fn;
    }

    function getHookArrays() {
      if (active_hooks.call_depth === 0)
        return [active_hooks.array, async_hook_fields];

      if (active_hooks.tmp_array === null)
        storeActiveHooks();
      return [active_hooks.tmp_array, active_hooks.tmp_fields];
    }

    function storeActiveHooks() {
      active_hooks.tmp_array = ArrayPrototypeSlice(active_hooks.array);

      active_hooks.tmp_fields = [];
      copyHooks(active_hooks.tmp_fields, async_hook_fields);
    }

    function copyHooks(destination, source) {
      destination[kInit] = source[kInit];
      destination[kBefore] = source[kBefore];
      destination[kAfter] = source[kAfter];
      destination[kDestroy] = source[kDestroy];
      destination[kPromiseResolve] = source[kPromiseResolve];
    }

    function restoreActiveHooks() {
      active_hooks.array = active_hooks.tmp_array;
      copyHooks(async_hook_fields, active_hooks.tmp_fields);

      active_hooks.tmp_array = null;
      active_hooks.tmp_fields = null;
    }

    function trackPromise(promise, parent) {
      if (promise[async_id_symbol]) {
        return;
      }

      const triggerAsyncId = parent ? getOrSetAsyncId(parent) :
        getDefaultTriggerAsyncId();

      promise[async_id_symbol] = newAsyncId();
      promise[trigger_async_id_symbol] = triggerAsyncId;
    }

    function promiseInitHook(promise, parent) {
      trackPromise(promise, parent);
      const asyncId = promise[async_id_symbol];
      const triggerAsyncId = promise[trigger_async_id_symbol];
      emitInitScript(asyncId, 'PROMISE', triggerAsyncId, promise, true);
    }

    function promiseInitHookWithDestroyTracking(promise, parent) {
      promiseInitHook(promise, parent);
      destroyTracking(promise, parent);
    }

    function destroyTracking(promise, parent) {
      trackPromise(promise, parent);
      const asyncId = promise[async_id_symbol];
      registerDestroyHook(promise, asyncId);
    }

    function promiseBeforeHook(promise) {
      trackPromise(promise);
      const asyncId = promise[async_id_symbol];
      const triggerId = promise[trigger_async_id_symbol];
      emitBeforeScript(asyncId, triggerId, promise, true);
    }

    function promiseAfterHook(promise) {
      trackPromise(promise);
      const asyncId = promise[async_id_symbol];
      if (hasHooks(kAfter)) {
        emitAfterNative(asyncId, true);
      }
      if (asyncId === executionAsyncId()) {

        popAsyncContext(asyncId);
      }
    }

    function promiseResolveHook(promise) {
      trackPromise(promise);
      const asyncId = promise[async_id_symbol];
      emitPromiseResolveNative(asyncId, true);
    }

    let wantPromiseHook = false;
    function enableHooks() {
      async_hook_fields[kCheck] += 1;

      setCallbackTrampoline(callbackTrampoline);
    }

    let stopPromiseHook;
    function updatePromiseHookMode() {
      wantPromiseHook = true;
      let initHook;
      if (initHooksExist()) {
        initHook = destroyHooksExist() ? promiseInitHookWithDestroyTracking :
          promiseInitHook;
      } else if (destroyHooksExist()) {
        initHook = destroyTracking;
      }
      if (stopPromiseHook) stopPromiseHook();
      const promiseHooks = require('internal/promise_hooks');
      stopPromiseHook = promiseHooks.createHook({
        init: initHook,
        before: promiseBeforeHook,
        after: promiseAfterHook,
        settled: promiseResolveHooksExist() ? promiseResolveHook : undefined,
      });
    }

    function disableHooks() {
      async_hook_fields[kCheck] -= 1;

      wantPromiseHook = false;

      setCallbackTrampoline();

      enqueueMicrotask(disablePromiseHookIfNecessary);
    }

    function disablePromiseHookIfNecessary() {
      if (!wantPromiseHook && stopPromiseHook) {
        stopPromiseHook();
      }
    }

    function newAsyncId() {
      return ++async_id_fields[kAsyncIdCounter];
    }

    function getOrSetAsyncId(object) {
      if (ObjectPrototypeHasOwnProperty(object, async_id_symbol)) {
        return object[async_id_symbol];
      }

      return object[async_id_symbol] = newAsyncId();
    }

    function getDefaultTriggerAsyncId() {
      const defaultTriggerAsyncId = async_id_fields[kDefaultTriggerAsyncId];

      if (defaultTriggerAsyncId < 0)
        return async_id_fields[kExecutionAsyncId];
      return defaultTriggerAsyncId;
    }

    function clearDefaultTriggerAsyncId() {
      async_id_fields[kDefaultTriggerAsyncId] = -1;
    }

    function defaultTriggerAsyncIdScope(triggerAsyncId, block, ...args) {
      if (triggerAsyncId === undefined)
        return ReflectApply(block, null, args);

      const oldDefaultTriggerAsyncId = async_id_fields[kDefaultTriggerAsyncId];
      async_id_fields[kDefaultTriggerAsyncId] = triggerAsyncId;

      try {
        return ReflectApply(block, null, args);
      } finally {
        async_id_fields[kDefaultTriggerAsyncId] = oldDefaultTriggerAsyncId;
      }
    }

    function hasHooks(key) {
      return async_hook_fields[key] > 0;
    }

    function enabledHooksExist() {
      return active_hooks.array.length > 0;
    }

    function initHooksExist() {
      return hasHooks(kInit);
    }

    function afterHooksExist() {
      return hasHooks(kAfter);
    }

    function destroyHooksExist() {
      return hasHooks(kDestroy);
    }

    function promiseResolveHooksExist() {
      return hasHooks(kPromiseResolve);
    }

    function emitInitScript(asyncId, type, triggerAsyncId, resource, isPromiseHook = false) {

      if (!hasHooks(kInit))
        return;

      if (triggerAsyncId === null) {
        triggerAsyncId = getDefaultTriggerAsyncId();
      }

      emitInitNative(asyncId, type, triggerAsyncId, resource, isPromiseHook);
    }

    function emitBeforeScript(asyncId, triggerAsyncId, resource, isPromiseHook = false) {
      pushAsyncContext(asyncId, triggerAsyncId, resource);

      if (hasHooks(kBefore))
        emitBeforeNative(asyncId, isPromiseHook);
    }

    function emitAfterScript(asyncId) {
      if (hasHooks(kAfter))
        emitAfterNative(asyncId);

      popAsyncContext(asyncId);
    }

    function emitDestroyScript(asyncId) {

      if (!hasHooks(kDestroy) || !(asyncId > 0))
        return;
      async_wrap.queueDestroyAsyncId(asyncId);
    }

    function hasAsyncIdStack() {
      return hasHooks(kStackLength);
    }

    function pushAsyncContext(asyncId, triggerAsyncId, resource) {
      const offset = async_hook_fields[kStackLength];
      execution_async_resources[offset] = resource;
      if (offset * 2 >= async_wrap.async_ids_stack.length)
        return pushAsyncContext_(asyncId, triggerAsyncId);
      async_wrap.async_ids_stack[offset * 2] = async_id_fields[kExecutionAsyncId];
      async_wrap.async_ids_stack[offset * 2 + 1] = async_id_fields[kTriggerAsyncId];
      async_hook_fields[kStackLength]++;
      async_id_fields[kExecutionAsyncId] = asyncId;
      async_id_fields[kTriggerAsyncId] = triggerAsyncId;
    }

    function popAsyncContext(asyncId) {
      const stackLength = async_hook_fields[kStackLength];
      if (stackLength === 0) return false;

      if (async_hook_fields[kCheck] > 0 && async_id_fields[kExecutionAsyncId] !== asyncId) {

        return popAsyncContext_(asyncId);
      }

      const offset = stackLength - 1;
      async_id_fields[kExecutionAsyncId] = async_wrap.async_ids_stack[2 * offset];
      async_id_fields[kTriggerAsyncId] = async_wrap.async_ids_stack[2 * offset + 1];
      execution_async_resources.pop();
      async_hook_fields[kStackLength] = offset;
      return offset > 0;
    }

    function executionAsyncId() {
      return async_id_fields[kExecutionAsyncId];
    }

    function triggerAsyncId() {
      return async_id_fields[kTriggerAsyncId];
    }

    
    module.exports = {
      executionAsyncId,
      triggerAsyncId,

      getHookArrays,
      symbols: {
        async_id_symbol, trigger_async_id_symbol,
        init_symbol, before_symbol, after_symbol, destroy_symbol,
        promise_resolve_symbol, async_local_storage_context_symbol,
        owner_symbol,
      },
      constants: {
        kInit, kBefore, kAfter, kDestroy, kTotals, kPromiseResolve,
      },
      enableHooks,
      disableHooks,
      updatePromiseHookMode,
      clearDefaultTriggerAsyncId,
      clearAsyncIdStack,
      hasAsyncIdStack,
      executionAsyncResource,

      newAsyncId,
      getOrSetAsyncId,
      getDefaultTriggerAsyncId,
      defaultTriggerAsyncIdScope,
      enabledHooksExist,
      initHooksExist,
      afterHooksExist,
      destroyHooksExist,
      emitInit: emitInitScript,
      emitBefore: emitBeforeScript,
      emitAfter: emitAfterScript,
      emitDestroy: emitDestroyScript,
      pushAsyncContext,
      popAsyncContext,
      registerDestroyHook,
      useDomainTrampoline,
      nativeHooks: {
        init: emitInitNative,
        before: emitBeforeNative,
        after: emitAfterNative,
        destroy: emitDestroyNative,
        promise_resolve: emitPromiseResolveNative,
      },
      asyncWrap: {
        Providers: async_wrap.Providers,
      },
      kNoPromiseHook,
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

  "internal/async_local_storage/async_context_frame": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ObjectIs,
      ReflectApply,
    } = primordials;

    const {
      validateObject,
    } = require('internal/validators');

    const AsyncContextFrame = require('internal/async_context_frame');
    const { AsyncResource } = require('async_hooks');

    const RunScope = require('internal/async_local_storage/run_scope');
    const { kEmptyObject } = require('internal/util');

    class AsyncLocalStorage {
      #defaultValue = undefined;
      #name = undefined;

      constructor(options = kEmptyObject) {
        validateObject(options, 'options');
        this.#defaultValue = options.defaultValue;

        if (options.name !== undefined) {
          this.#name = `${options.name}`;
        }
      }

      get name() { return this.#name || ''; }

      static bind(fn) {
        return AsyncResource.bind(fn);
      }

      static snapshot() {
        return AsyncLocalStorage.bind((cb, ...args) => cb(...args));
      }

      disable() {
        AsyncContextFrame.disable(this);
      }

      enterWith(data) {
        const frame = new AsyncContextFrame(this, data);
        AsyncContextFrame.set(frame);
      }

      run(data, fn, ...args) {
        const prior = this.getStore();
        if (ObjectIs(prior, data)) {
          return ReflectApply(fn, null, args);
        }
        this.enterWith(data);
        try {
          return ReflectApply(fn, null, args);
        } finally {
          this.enterWith(prior);
        }
      }

      exit(fn, ...args) {
        return this.run(undefined, fn, ...args);
      }

      getStore() {
        const frame = AsyncContextFrame.current();
        if (!frame?.has(this)) {
          return this.#defaultValue;
        }
        return frame?.get(this);
      }

      withScope(store) {
        return new RunScope(this, store);
      }
    }

    module.exports = AsyncLocalStorage;
  },

  "internal/async_local_storage/async_hooks": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeIndexOf,
      ArrayPrototypePush,
      ArrayPrototypeSplice,
      ObjectIs,
      ReflectApply,
      Symbol,
    } = primordials;

    const {
      validateObject,
    } = require('internal/validators');
    const {
      symbols: {
        async_local_storage_context_symbol,
      },
    } = require('internal/async_hooks');

    const {
      AsyncResource,
      createHook,
      executionAsyncResource,
    } = require('async_hooks');

    const RunScope = require('internal/async_local_storage/run_scope');
    const { kEmptyObject } = require('internal/util');

    const storageList = [];

    function getOrCreateResourceStore(resource) {
      return resource[async_local_storage_context_symbol] ??= { __proto__: null };
    }

    const storageHook = createHook({
      init(asyncId, type, triggerAsyncId, resource) {
        const currentResource = executionAsyncResource();

        for (let i = 0; i < storageList.length; ++i) {
          storageList[i]._propagate(resource, currentResource, type);
        }
      },
    });

    class AsyncLocalStorage {
      #defaultValue = undefined;
      #name = undefined;

      constructor(options = kEmptyObject) {
        this.kResourceStore = Symbol('kResourceStore');
        this.enabled = false;
        validateObject(options, 'options');
        this.#defaultValue = options.defaultValue;

        if (options.name !== undefined) {
          this.#name = `${options.name}`;
        }

        this._enable();
      }

      get name() { return this.#name || ''; }

      static bind(fn) {
        return AsyncResource.bind(fn);
      }

      static snapshot() {
        return AsyncLocalStorage.bind((cb, ...args) => cb(...args));
      }

      disable() {
        if (this.enabled) {
          this.enabled = false;

          const index = ArrayPrototypeIndexOf(storageList, this);
          ArrayPrototypeSplice(storageList, index, 1);
          if (storageList.length === 0) {
            storageHook.disable();
          }
        }
      }

      _enable() {
        if (!this.enabled) {
          this.enabled = true;
          ArrayPrototypePush(storageList, this);
          storageHook.enable();
        }
      }

      _propagate(resource, triggerResource, type) {
        const store = triggerResource[async_local_storage_context_symbol]?.[this.kResourceStore];
        if (this.enabled) {
          const resourceStore = getOrCreateResourceStore(resource);
          resourceStore[this.kResourceStore] = store;
        }
      }

      enterWith(store) {
        this._enable();
        const resource = executionAsyncResource();
        const resourceStore = getOrCreateResourceStore(resource);
        resourceStore[this.kResourceStore] = store;
      }

      run(store, callback, ...args) {

        if (ObjectIs(store, this.getStore())) {
          return ReflectApply(callback, null, args);
        }

        this._enable();

        const resource = executionAsyncResource();
        const resourceStore = getOrCreateResourceStore(resource);
        const oldStore = resourceStore[this.kResourceStore];

        resourceStore[this.kResourceStore] = store;

        try {
          return ReflectApply(callback, null, args);
        } finally {
          resourceStore[this.kResourceStore] = oldStore;
        }
      }

      exit(callback, ...args) {
        if (!this.enabled) {
          return ReflectApply(callback, null, args);
        }
        this.disable();
        try {
          return ReflectApply(callback, null, args);
        } finally {
          this._enable();
        }
      }

      getStore() {
        if (this.enabled) {
          const resource = executionAsyncResource();
          const resourceStore = resource[async_local_storage_context_symbol];
          if (resourceStore === undefined || !(this.kResourceStore in resourceStore)) {
            return this.#defaultValue;
          }
          return resourceStore[this.kResourceStore];
        }
        return this.#defaultValue;
      }

      withScope(store) {
        return new RunScope(this, store);
      }
    }

    module.exports = AsyncLocalStorage;
  },

  "internal/async_local_storage/run_scope": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      SymbolDispose,
    } = primordials;

    class RunScope {
      #storage;
      #previousStore;
      #disposed = false;

      constructor(storage, store) {
        this.#storage = storage;
        this.#previousStore = storage.getStore();
        storage.enterWith(store);
      }

      dispose() {
        if (this.#disposed) {
          return;
        }
        this.#disposed = true;
        this.#storage.enterWith(this.#previousStore);
      }

      [SymbolDispose]() {
        this.dispose();
      }
    }

    module.exports = RunScope;
  },
};
files["internal/async_hooks/tracked"] = files["internal/async_hooks"];
delete files["internal/async_hooks"];

const load = internal.port(require, files);

module.exports = load("async_hooks");
