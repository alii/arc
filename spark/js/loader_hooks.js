"use strict";

// node's lib/internal/modules/esm/hooks.js and worker.js: the hooks that
// module.register() and --experimental-loader add, in a thread of their own

const internal = require("spark:internal");
const Module = require("node:module");

const { getOptionValue } = internal.find("internal/options");

const load = internal.port(require, {
  "internal/modules/esm/hooks": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypePush,
      ArrayPrototypePushApply,
      AtomicsLoad,
      AtomicsWait,
      AtomicsWaitAsync,
      Int32Array,
      ObjectAssign,
      ObjectDefineProperty,
      ObjectSetPrototypeOf,
      Promise,
      ReflectSet,
      SafeSet,
      StringPrototypeSlice,
      StringPrototypeToUpperCase,
    } = primordials;

    const {
      ERR_ASYNC_LOADER_REQUEST_NEVER_SETTLED,
      ERR_INTERNAL_ASSERTION,
      ERR_INVALID_ARG_TYPE,
      ERR_INVALID_ARG_VALUE,
      ERR_INVALID_RETURN_PROPERTY_VALUE,
      ERR_INVALID_RETURN_VALUE,
      ERR_LOADER_CHAIN_INCOMPLETE,
      ERR_WORKER_UNSERIALIZABLE_ERROR,
    } = require('internal/errors').codes;
    const { URLParse } = require('internal/url');
    const { canParse: URLCanParse } = internalBinding('url');
    const { receiveMessageOnPort } = require('worker_threads');
    const {
      isAnyArrayBuffer,
      isArrayBufferView,
    } = require('internal/util/types');
    const {
      validateObject,
      validateString,
    } = require('internal/validators');
    const {
      constructSharedArrayBuffer,
      kEmptyObject,
    } = require('internal/util');

    const {
      defaultResolve,
      throwIfInvalidParentURL,
    } = require('internal/modules/esm/resolve');
    const {
      getDefaultConditions,
    } = require('internal/modules/esm/utils');
    const { deserializeError } = require('internal/error_serdes');
    const {
      SHARED_MEMORY_BYTE_LENGTH,
      WORKER_TO_MAIN_THREAD_NOTIFICATION,
    } = require('internal/modules/esm/shared_constants');
    let debug = require('internal/util/debuglog').debuglog('async_loader_worker', (fn) => {
      debug = fn;
    });

    let importAssertionAlreadyWarned = false;

    function emitImportAssertionWarning() {
      if (!importAssertionAlreadyWarned) {
        importAssertionAlreadyWarned = true;
        process.emitWarning('Use `importAttributes` instead of `importAssertions`', 'ExperimentalWarning');
      }
    }

    function defineImportAssertionAlias(context) {
      return ObjectDefineProperty(context, 'importAssertions', {
        __proto__: null,
        configurable: true,
        get() {
          emitImportAssertionWarning();
          return this.importAttributes;
        },
        set(value) {
          emitImportAssertionWarning();
          return ReflectSet(this, 'importAttributes', value);
        },
      });
    }

    class AsyncLoaderHooksOnLoaderHookWorker {
      #chains = {

        resolve: [
          {
            fn: defaultResolve,
            url: 'node:internal/modules/esm/resolve',
          },
        ],

        load: [
          {
            fn: require('internal/modules/esm/load').defaultLoad,
            url: 'node:internal/modules/esm/load',
          },
        ],
      };

      #validatedUrls = new SafeSet();

      isForAsyncLoaderHookWorker = true;

      async register(urlOrSpecifier, parentURL, data, isInternal) {
        const cascadedLoader = require('internal/modules/esm/loader').getOrInitializeCascadedLoader();
        const keyedExports = isInternal ?
          require(urlOrSpecifier) :
          await cascadedLoader.import(
            urlOrSpecifier,
            parentURL,
            kEmptyObject,
          );
        await this.addCustomLoader(urlOrSpecifier, keyedExports, data);
      }

      addCustomLoader(url, exports, data) {
        const {
          initialize,
          resolve,
          load,
        } = pluckHooks(exports);

        if (resolve) {
          const next = this.#chains.resolve[this.#chains.resolve.length - 1];
          ArrayPrototypePush(this.#chains.resolve, { __proto__: null, fn: resolve, url, next });
        }
        if (load) {
          const next = this.#chains.load[this.#chains.load.length - 1];
          ArrayPrototypePush(this.#chains.load, { __proto__: null, fn: load, url, next });
        }
        return initialize?.(data);
      }

      async resolve(
        originalSpecifier,
        parentURL,
        importAttributes = { __proto__: null },
      ) {
        throwIfInvalidParentURL(parentURL);

        const chain = this.#chains.resolve;
        const context = {
          conditions: getDefaultConditions(),
          importAttributes,
          parentURL,
        };
        const meta = {
          chainFinished: null,
          context,
          hookErrIdentifier: '',
          hookName: 'resolve',
          shortCircuited: false,
        };

        const validateArgs = (hookErrIdentifier, suppliedSpecifier, ctx) => {
          validateString(
            suppliedSpecifier,
            `${hookErrIdentifier} specifier`,
          );

          if (ctx) { validateObject(ctx, `${hookErrIdentifier} context`); }
        };
        const validateOutput = (hookErrIdentifier, output) => {
          if (typeof output !== 'object' || output === null) {
            throw new ERR_INVALID_RETURN_VALUE(
              'an object',
              hookErrIdentifier,
              output,
            );
          }
        };

        const nextResolve = nextHookFactory(chain[chain.length - 1], meta, { validateArgs, validateOutput });

        const resolution = await nextResolve(originalSpecifier, defineImportAssertionAlias(context));
        const { hookErrIdentifier } = meta;

        validateOutput(hookErrIdentifier, resolution);

        if (resolution?.shortCircuit === true) { meta.shortCircuited = true; }

        if (!meta.chainFinished && !meta.shortCircuited) {
          throw new ERR_LOADER_CHAIN_INCOMPLETE(hookErrIdentifier);
        }

        let resolvedImportAttributes;
        const {
          format,
          url,
        } = resolution;

        if (typeof url !== 'string') {

          throw new ERR_INVALID_RETURN_PROPERTY_VALUE(
            'a URL string',
            hookErrIdentifier,
            'url',
            url,
          );
        }

        if (!this.#validatedUrls.has(url)) {

          if (!URLCanParse(url)) {
            throw new ERR_INVALID_RETURN_PROPERTY_VALUE(
              'a URL string',
              hookErrIdentifier,
              'url',
              url,
            );
          }

          this.#validatedUrls.add(url);
        }

        if (!('importAttributes' in resolution) && ('importAssertions' in resolution)) {
          emitImportAssertionWarning();
          resolvedImportAttributes = resolution.importAssertions;
        } else {
          resolvedImportAttributes = resolution.importAttributes;
        }

        if (
          resolvedImportAttributes != null &&
          typeof resolvedImportAttributes !== 'object'
        ) {
          throw new ERR_INVALID_RETURN_PROPERTY_VALUE(
            'an object',
            hookErrIdentifier,
            'importAttributes',
            resolvedImportAttributes,
          );
        }

        if (
          format != null &&
          typeof format !== 'string'
        ) {
          throw new ERR_INVALID_RETURN_PROPERTY_VALUE(
            'a string',
            hookErrIdentifier,
            'format',
            format,
          );
        }

        return {
          __proto__: null,
          format,
          importAttributes: resolvedImportAttributes,
          url,
        };
      }

      async load(url, context = kEmptyObject) {
        const chain = this.#chains.load;
        const meta = {
          chainFinished: null,
          context,
          hookErrIdentifier: '',
          hookName: 'load',
          shortCircuited: false,
        };

        const validateArgs = (hookErrIdentifier, nextUrl, ctx) => {
          if (typeof nextUrl !== 'string') {

            throw new ERR_INVALID_ARG_TYPE(
              `${hookErrIdentifier} url`,
              'a URL string',
              nextUrl,
            );
          }

          if (!this.#validatedUrls.has(nextUrl)) {

            if (!URLCanParse(nextUrl)) {
              throw new ERR_INVALID_ARG_VALUE(
                `${hookErrIdentifier} url`,
                nextUrl,
                'should be a URL string',
              );
            }

            this.#validatedUrls.add(nextUrl);
          }

          if (ctx) { validateObject(ctx, `${hookErrIdentifier} context`); }
        };
        const validateOutput = (hookErrIdentifier, output) => {
          if (typeof output !== 'object' || output === null) {
            throw new ERR_INVALID_RETURN_VALUE(
              'an object',
              hookErrIdentifier,
              output,
            );
          }
        };

        const nextLoad = nextHookFactory(chain[chain.length - 1], meta, { validateArgs, validateOutput });

        const loaded = await nextLoad(url, defineImportAssertionAlias(context));
        const { hookErrIdentifier } = meta;

        validateOutput(hookErrIdentifier, loaded);

        if (loaded?.shortCircuit === true) { meta.shortCircuited = true; }

        if (!meta.chainFinished && !meta.shortCircuited) {
          throw new ERR_LOADER_CHAIN_INCOMPLETE(hookErrIdentifier);
        }

        const {
          format,
          source,
        } = loaded;
        let responseURL = loaded.responseURL;

        if (responseURL === undefined) {
          responseURL = url;
        }

        let responseURLObj;
        if (typeof responseURL === 'string') {
          responseURLObj = URLParse(responseURL);
        }

        if (responseURLObj?.href !== responseURL) {
          throw new ERR_INVALID_RETURN_PROPERTY_VALUE(
            'undefined or a fully resolved URL string',
            hookErrIdentifier,
            'responseURL',
            responseURL,
          );
        }

        if (format == null) {
          require('internal/modules/esm/load').throwUnknownModuleFormat(url, format);
        }

        if (typeof format !== 'string') {
          throw new ERR_INVALID_RETURN_PROPERTY_VALUE(
            'a string',
            hookErrIdentifier,
            'format',
            format,
          );
        }

        if (
          source != null &&
          typeof source !== 'string' &&
          !isAnyArrayBuffer(source) &&
          !isArrayBufferView(source)
        ) {
          throw new ERR_INVALID_RETURN_PROPERTY_VALUE(
            'a string, an ArrayBuffer, or a TypedArray',
            hookErrIdentifier,
            'source',
            source,
          );
        }

        return {
          __proto__: null,
          format,
          responseURL,
          source,
        };
      }

      waitForLoaderHookInitialization() {

      }
    }
    ObjectSetPrototypeOf(AsyncLoaderHooksOnLoaderHookWorker.prototype, null);

    let MessageChannel;

    class AsyncLoaderHookWorker {

      #lock;

      #worker;

      #workerNotificationLastId = 0;

      #numberOfPendingAsyncResponses = 0;

      #isReady = false;

      constructor() {
        const { InternalWorker } = require('internal/worker');
        MessageChannel ??= require('internal/worker/io').MessageChannel;

        const lock = constructSharedArrayBuffer(SHARED_MEMORY_BYTE_LENGTH);
        this.#lock = new Int32Array(lock);

        this.#worker = new InternalWorker('internal/modules/esm/worker', {
          stderr: false,
          stdin: false,
          stdout: false,
          trackUnmanagedFds: false,
          workerData: {
            lock,
          },
        });
        this.#worker.unref();
        this.#worker.on('exit', process.exit);
      }

      waitForWorker() {
        if (!this.#isReady) {
          const { kIsOnline } = require('internal/worker');
          if (!this.#worker[kIsOnline]) {
            debug('wait for signal from worker');
            AtomicsWait(this.#lock, WORKER_TO_MAIN_THREAD_NOTIFICATION, 0);
            const response = this.#worker.receiveMessageSync();
            if (response == null) { return; }
            if (response.message.status === 'exit') {
              process.exit(response.message.body);
            }

            this.#unwrapMessage(response);
          }

          this.#isReady = true;
        }
      }

      async makeAsyncRequest(method, transferList, ...args) {
        this.waitForWorker();

        MessageChannel ??= require('internal/worker/io').MessageChannel;
        const asyncCommChannel = new MessageChannel();

        debug('post async message to worker', { method, args, transferList });
        const finalTransferList = [asyncCommChannel.port2];
        if (transferList) {
          ArrayPrototypePushApply(finalTransferList, transferList);
        }
        this.#worker.postMessage({
          __proto__: null,
          method, args,
          port: asyncCommChannel.port2,
        }, finalTransferList);

        if (this.#numberOfPendingAsyncResponses++ === 0) {

          this.#worker.ref();
        }

        let response;
        do {
          debug('wait for async response from worker', { method, args });
          await AtomicsWaitAsync(this.#lock, WORKER_TO_MAIN_THREAD_NOTIFICATION, this.#workerNotificationLastId).value;
          this.#workerNotificationLastId = AtomicsLoad(this.#lock, WORKER_TO_MAIN_THREAD_NOTIFICATION);

          response = receiveMessageOnPort(asyncCommChannel.port1);
        } while (response == null);
        debug('got async response from worker', { method, args }, this.#lock);

        if (--this.#numberOfPendingAsyncResponses === 0) {

          this.#worker.unref();
        }

        const body = this.#unwrapMessage(response);
        asyncCommChannel.port1.close();
        return body;
      }

      makeSyncRequest(method, transferList, ...args) {
        this.waitForWorker();

        debug('post sync message to worker', { method, args, transferList });
        this.#worker.postMessage({ __proto__: null, method, args }, transferList);

        let response;
        do {
          debug('wait for sync response from worker', { method, args });

          AtomicsWait(this.#lock, WORKER_TO_MAIN_THREAD_NOTIFICATION, this.#workerNotificationLastId);
          this.#workerNotificationLastId = AtomicsLoad(this.#lock, WORKER_TO_MAIN_THREAD_NOTIFICATION);

          response = this.#worker.receiveMessageSync();
          debug('got sync message from worker', { method, args, response });
        } while (response == null);

        if (response.message.status === 'never-settle') {
          const error = new ERR_ASYNC_LOADER_REQUEST_NEVER_SETTLED();
          error.details = { method, args };
          throw error;
        } else if (response.message.status === 'exit') {
          process.exit(response.message.body);
        }
        return this.#unwrapMessage(response);
      }

      #unwrapMessage(response) {
        if (response.message.status === 'never-settle') {
          return new Promise(() => {});
        }
        const { status, body } = response.message;
        if (status === 'error') {
          if (body == null || typeof body !== 'object') { throw body; }
          if (body.serializationFailed || body.serialized == null) {
            throw new ERR_WORKER_UNSERIALIZABLE_ERROR();
          }

          throw deserializeError(body.serialized);
        } else {
          return body;
        }
      }
    }
    ObjectSetPrototypeOf(AsyncLoaderHookWorker.prototype, null);

    let globalPreloadWarningWasEmitted = false;

    function pluckHooks({
      globalPreload,
      initialize,
      resolve,
      load,
    }) {
      const acceptedHooks = { __proto__: null };

      if (resolve) {
        acceptedHooks.resolve = resolve;
      }
      if (load) {
        acceptedHooks.load = load;
      }

      if (initialize) {
        acceptedHooks.initialize = initialize;
      } else if (globalPreload && !globalPreloadWarningWasEmitted) {
        process.emitWarning(
          '`globalPreload` has been removed; use `initialize` instead.',
          'UnsupportedWarning',
        );
        globalPreloadWarningWasEmitted = true;
      }

      return acceptedHooks;
    }

    function nextHookFactory(current, meta, { validateArgs, validateOutput }) {

      const { hookName } = meta;
      const {
        fn: hook,
        url: hookFilePath,
        next,
      } = current;

      const nextHookName = `next${
        StringPrototypeToUpperCase(hookName[0]) +
        StringPrototypeSlice(hookName, 1)
      }`;

      let nextNextHook;
      if (next) {
        nextNextHook = nextHookFactory(next, meta, { validateArgs, validateOutput });
      } else {

        nextNextHook = function chainAdvancedTooFar() {
          throw new ERR_INTERNAL_ASSERTION(
            `ESM custom loader '${hookName}' advanced beyond the end of the chain.`,
          );
        };
      }

      return ObjectDefineProperty(
        async (arg0 = undefined, context) => {

          meta.hookErrIdentifier = `${hookFilePath} '${hookName}'`;

          validateArgs(`${meta.hookErrIdentifier} hook's ${nextHookName}()`, arg0, context);

          const outputErrIdentifier = `${hookFilePath} '${hookName}' hook's ${nextHookName}()`;

          if (!next) { meta.chainFinished = true; }

          if (context) {
            ObjectAssign(meta.context, context);
          }

          const output = await hook(arg0, meta.context, nextNextHook);
          validateOutput(outputErrIdentifier, output);

          if (output?.shortCircuit === true) { meta.shortCircuited = true; }

          return output;
        },
        'name',
        { __proto__: null, value: nextHookName },
      );
    }

    let asyncLoaderHookWorker;

    function getAsyncLoaderHookWorker() {
      asyncLoaderHookWorker ??= new AsyncLoaderHookWorker();
      return asyncLoaderHookWorker;
    }

    class AsyncLoaderHooksProxiedToLoaderHookWorker {

      isForAsyncLoaderHookWorker = false;

      constructor() {
        getAsyncLoaderHookWorker();
      }

      register(originalSpecifier, parentURL, data, transferList, isInternal) {
        return asyncLoaderHookWorker.makeSyncRequest('register', transferList, originalSpecifier, parentURL,
                                                     data, isInternal);
      }

      resolve(originalSpecifier, parentURL, importAttributes) {
        return asyncLoaderHookWorker.makeAsyncRequest('resolve', undefined, originalSpecifier, parentURL, importAttributes);
      }

      resolveSync(originalSpecifier, parentURL, importAttributes) {

        return asyncLoaderHookWorker.makeSyncRequest('resolve', undefined, originalSpecifier, parentURL, importAttributes);
      }

      load(url, context) {
        return asyncLoaderHookWorker.makeAsyncRequest('load', undefined, url, context);
      }
      loadSync(url, context) {
        return asyncLoaderHookWorker.makeSyncRequest('load', undefined, url, context);
      }

      waitForLoaderHookInitialization() {
        asyncLoaderHookWorker.waitForWorker();
      }
    }

    exports.AsyncLoaderHooksProxiedToLoaderHookWorker = AsyncLoaderHooksProxiedToLoaderHookWorker;
    exports.AsyncLoaderHooksOnLoaderHookWorker = AsyncLoaderHooksOnLoaderHookWorker;
    exports.AsyncLoaderHookWorker = AsyncLoaderHookWorker;
  },

  "internal/modules/esm/worker": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      AtomicsAdd,
      AtomicsNotify,
      DataViewPrototypeGetBuffer,
      Int32Array,
      PromisePrototypeThen,
      ReflectApply,
      SafeSet,
      TypedArrayPrototypeGetBuffer,
    } = primordials;
    const assert = require('internal/assert');
    const { clearImmediate, setImmediate } = require('timers');
    const {
      hasUncaughtExceptionCaptureCallback,
    } = require('internal/process/execution');
    const {
      isArrayBuffer,
      isDataView,
      isTypedArray,
    } = require('util/types');

    const { getOptionValue } = require('internal/options');
    const {
      loadPreloadModules,
      initializeModuleLoaders,
      initializeFrozenIntrinsics,
    } = require('internal/process/pre_execution');
    const { receiveMessageOnPort } = require('internal/worker/io');
    const {
      WORKER_TO_MAIN_THREAD_NOTIFICATION,
    } = require('internal/modules/esm/shared_constants');
    const { isMarkedAsUntransferable } = require('internal/buffer');
    const { getCWDURL } = require('internal/util');
    const { isCascadedLoaderInitialized, getOrInitializeCascadedLoader } = require('internal/modules/esm/loader');
    const { AsyncLoaderHooksOnLoaderHookWorker } = require('internal/modules/esm/hooks');

    async function initializeAsyncLoaderHooksOnLoaderHookWorker() {
      const customLoaderURLs = getOptionValue('--experimental-loader');

      const shouldSpawnLoaderHookWorker = false;

      const shouldPreloadModules = false;
      initializeModuleLoaders({ shouldSpawnLoaderHookWorker, shouldPreloadModules });

      assert(!isCascadedLoaderInitialized(),
             'ModuleLoader should be initialized in initializeAsyncLoaderHooksOnLoaderHookWorker()');
      const asyncLoaderHooks = new AsyncLoaderHooksOnLoaderHookWorker();
      getOrInitializeCascadedLoader(asyncLoaderHooks);

      loadPreloadModules();
      initializeFrozenIntrinsics();

      const parentURL = getCWDURL().href;
      for (let i = 0; i < customLoaderURLs.length; i++) {
        await asyncLoaderHooks.register(customLoaderURLs[i], parentURL);
      }

      return asyncLoaderHooks;
    }

    function transferArrayBuffer(hasError, source) {
      if (hasError || source == null) { return; }
      let arrayBuffer;
      if (isArrayBuffer(source)) {
        arrayBuffer = source;
      } else if (isTypedArray(source)) {
        arrayBuffer = TypedArrayPrototypeGetBuffer(source);
      } else if (isDataView(source)) {
        arrayBuffer = DataViewPrototypeGetBuffer(source);
      }
      if (arrayBuffer && !isMarkedAsUntransferable(arrayBuffer)) {
        return [arrayBuffer];
      }
    }

    function wrapMessage(status, body) {
      if (status === 'success' || body === null ||
         (typeof body !== 'object' &&
          typeof body !== 'function' &&
          typeof body !== 'symbol')) {
        return { status, body };
      }

      let serialized;
      let serializationFailed;
      try {
        const { serializeError } = require('internal/error_serdes');
        serialized = serializeError(body);
      } catch {
        serializationFailed = true;
      }

      return {
        status,
        body: {
          serialized,
          serializationFailed,
        },
      };
    }

    async function customizedModuleWorker(lock, syncCommPort, errorHandler) {
      let asyncLoaderHooks;
      let initializationError;
      let hasInitializationError = false;

      {

        const { exit } = process;
        process.exit = function(code) {
          syncCommPort.postMessage(wrapMessage('exit', code ?? process.exitCode));
          AtomicsAdd(lock, WORKER_TO_MAIN_THREAD_NOTIFICATION, 1);
          AtomicsNotify(lock, WORKER_TO_MAIN_THREAD_NOTIFICATION);
          return ReflectApply(exit, this, arguments);
        };
      }

      try {
        asyncLoaderHooks = await initializeAsyncLoaderHooksOnLoaderHookWorker();
      } catch (exception) {

        hasInitializationError = true;
        initializationError = exception;
      }

      syncCommPort.on('message', handleMessage);

      if (hasInitializationError) {
        syncCommPort.postMessage(wrapMessage('error', initializationError));
      } else {
        syncCommPort.postMessage(wrapMessage('success'));
      }

      AtomicsAdd(lock, WORKER_TO_MAIN_THREAD_NOTIFICATION, 1);
      AtomicsNotify(lock, WORKER_TO_MAIN_THREAD_NOTIFICATION);

      let immediate;

      function checkForMessages() {
        immediate = setImmediate(checkForMessages).unref();

        const response = receiveMessageOnPort(syncCommPort);

        if (response !== undefined) {
          PromisePrototypeThen(handleMessage(response.message), undefined, errorHandler);
        }
      }

      const unsettledResponsePorts = new SafeSet();

      process.on('beforeExit', () => {
        for (const port of unsettledResponsePorts) {
          port.postMessage(wrapMessage('never-settle'));
        }
        unsettledResponsePorts.clear();

        AtomicsAdd(lock, WORKER_TO_MAIN_THREAD_NOTIFICATION, 1);
        AtomicsNotify(lock, WORKER_TO_MAIN_THREAD_NOTIFICATION);

        syncCommPort.on('message', handleMessage);

        clearImmediate(immediate);
        checkForMessages();

        clearImmediate(immediate);

        setImmediate(() => {});
      });

      async function handleMessage({ method, args, port }) {

        let hasError = false;
        let shouldRemoveGlobalErrorHandler = false;
        assert(typeof asyncLoaderHooks[method] === 'function', `${method} is not implemented in the loader worker`);
        if (port == null && !hasUncaughtExceptionCaptureCallback()) {

          process.on('uncaughtException', errorHandler);
          shouldRemoveGlobalErrorHandler = true;
        }

        syncCommPort.off('message', handleMessage);

        clearImmediate(immediate);
        immediate = setImmediate(checkForMessages).unref();

        unsettledResponsePorts.add(port ?? syncCommPort);

        let response;
        try {
          response = await ReflectApply(asyncLoaderHooks[method], asyncLoaderHooks, args);
        } catch (exception) {
          hasError = true;
          response = exception;
        }

        unsettledResponsePorts.delete(port ?? syncCommPort);

        try {
          (port ?? syncCommPort).postMessage(
            wrapMessage(hasError ? 'error' : 'success', response),
            transferArrayBuffer(hasError, response?.source),
          );
        } catch (exception) {

          (port ?? syncCommPort).postMessage(wrapMessage('error', exception));
        }

        if (shouldRemoveGlobalErrorHandler) {
          process.off('uncaughtException', errorHandler);
        }

        syncCommPort.off('message', handleMessage);

        clearImmediate(immediate);
        immediate = setImmediate(checkForMessages).unref();

        AtomicsAdd(lock, WORKER_TO_MAIN_THREAD_NOTIFICATION, 1);
        AtomicsNotify(lock, WORKER_TO_MAIN_THREAD_NOTIFICATION);
      }
    }

    module.exports = function setupModuleWorker(workerData, syncCommPort) {
      const lock = new Int32Array(workerData.lock);

      function errorHandler(err, origin = 'unhandledRejection') {
        AtomicsAdd(lock, WORKER_TO_MAIN_THREAD_NOTIFICATION, 1);
        AtomicsNotify(lock, WORKER_TO_MAIN_THREAD_NOTIFICATION);
        process.off('uncaughtException', errorHandler);
        if (hasUncaughtExceptionCaptureCallback()) {
          process._fatalException(err);
          return;
        }
        internalBinding('errors').triggerUncaughtException(
          err,
          origin === 'unhandledRejection',
        );
      }

      return PromisePrototypeThen(
        customizedModuleWorker(lock, syncCommPort, errorHandler),
        undefined,
        errorHandler,
      );
    };
  },

  "internal/modules/esm/shared_constants": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    module.exports = {
      WORKER_TO_MAIN_THREAD_NOTIFICATION: 0,

      SHARED_MEMORY_BYTE_LENGTH: 1 * 4,
    };
  },
}, {
  "internal/buffer": () => require("node:worker_threads"),
  "internal/process/execution": () => require("node:process"),
  "internal/process/pre_execution": () => ({
    initializeFrozenIntrinsics() {},
    initializeModuleLoaders({ shouldSpawnLoaderHookWorker }) {
      internal.find("internal/modules/esm/utils").initializeESM(shouldSpawnLoaderHookWorker);
    },
    loadPreloadModules: () => Module._preloadModules(getOptionValue("--require")),
  }),
});

module.exports = {
  hooks: load("internal/modules/esm/hooks"),
  // what the thread itself runs
  run: (workerData, port) => load("internal/modules/esm/worker")(workerData, port),
};
