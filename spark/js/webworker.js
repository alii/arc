"use strict";

// node's lib/internal/webworker.js: the web's Worker over node's own, and the
// globals in such a worker. It's there with --experimental-web-worker

const internal = require("spark:internal");
const loop = require("spark:loop");

const load = internal.port(require, {
  "internal/webworker": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypePush,
      FunctionPrototypeBind,
      ObjectDefineProperties,
      ObjectDefineProperty,
            ObjectSetPrototypeOf,
      ReflectDeleteProperty,
      RegExpPrototypeExec,
      SafeSet,
      StringPrototypeSlice,
      Symbol,
      SymbolFor,
      SymbolIterator,
      SymbolToStringTag,
      globalThis,
    } = primordials;

    const { extname } = require('path');

    const {
      ERR_ILLEGAL_CONSTRUCTOR,
      ERR_INVALID_STATE,
      ERR_NO_CRYPTO,
    } = require('internal/errors').codes;

    const {
      EventTarget,
      defineEventHandler,
      initEventTarget,
    } = require('internal/event_target');

    const { getOptionValue } = require('internal/options');

    const {
      assignFunctionName,
      defineOperation,
      exposeInterface,
      getCWDURL,
      getLazy,
      kEmptyObject,
      kEnumerableProperty,
      lazyDOMException,
    } = require('internal/util');

    const {
      validateThisInternalField,
    } = require('internal/validators');

    const {
      converters,
      createDictionaryConverter,
      createEnumConverter,
      requiredArguments,
    } = require('internal/webidl');

    const {
      Worker: NodeWorker,
      kPublicPort,
      kWebWorkerData,
    } = require('internal/worker');

    const {
      MessageChannel,
      lazyMessageEvent,
    } = require('internal/worker/io');

    const {
      vm_dynamic_import_default_internal,
    } = internalBinding('symbols');

    const {
      hasOpenSSL,
    } = internalBinding('config');

    const {
      Navigator,
      kInitialize: kInitializeNavigator,
    } = require('internal/navigator');

    const {
      URL,
      URLParse,
      fileURLToPath,
    } = require('internal/url');

    const {
      kType: kBlobType,
      getBlobDataSync,
      resolveObjectURL,
    } = require('internal/blob');

    const kCurrentlyReceivingPorts =
      SymbolFor('nodejs.internal.kCurrentlyReceivingPorts');
    const kRef = SymbolFor('nodejs.ref');
    const kUnref = SymbolFor('nodejs.unref');

    const kCreate = Symbol('kCreate');
    const kInsidePort = Symbol('kInsidePort');
    const kLocation = Symbol('kLocation');
    const kName = Symbol('kName');
    const kNavigator = Symbol('kNavigator');
    const kNavigatorBrand = Symbol('kNavigatorBrand');
    const kOutsidePort = Symbol('kOutsidePort');
    const kRemoveMessageListeners = Symbol('kRemoveMessageListeners');
    const kType = Symbol('kType');
    const kURL = Symbol('kURL');
    const kWorker = Symbol('kWorker');

    let scopeBaseURL = null;

    const lazyErrorEvent =
      getLazy(() => require('internal/deps/undici/undici').ErrorEvent);

    const lazyStripTypeScriptModuleTypes = getLazy(
      () => require('internal/modules/typescript').stripTypeScriptModuleTypes);

    function createErrorEvent(init) {
      const ErrorEvent = lazyErrorEvent();
      return new ErrorEvent('error', init);
    }

    function forwardMessageEvents(port, target) {
      const onMessage = (data) =>
        target.dispatchEvent(lazyMessageEvent('message', {
          data,
          ports: port[kCurrentlyReceivingPorts],
        }));
      const onMessageError = (data) =>
        target.dispatchEvent(lazyMessageEvent('messageerror', {
          data,
        }));
      port.on('message', onMessage);
      port.on('messageerror', onMessageError);
      return () => {
        port.removeListener('message', onMessage);
        port.removeListener('messageerror', onMessageError);
      };
    }

    function replaceAttribute(receiver, key, value) {
      ObjectDefineProperty(receiver, key, {
        __proto__: null,
        configurable: true,
        enumerable: true,
        writable: true,
        value,
      });
    }

    const kJavaScriptMIMETypes = new SafeSet([
      'application/ecmascript',
      'application/javascript',
      'application/x-ecmascript',
      'application/x-javascript',
      'text/ecmascript',
      'text/javascript',
      'text/javascript1.0',
      'text/javascript1.1',
      'text/javascript1.2',
      'text/javascript1.3',
      'text/javascript1.4',
      'text/javascript1.5',
      'text/jscript',
      'text/livescript',
      'text/x-ecmascript',
      'text/x-javascript',
    ]);

    function isJavaScriptMIMEType(essence) {
      return kJavaScriptMIMETypes.has(essence);
    }

    function mimeTypeEssence(type) {
      const { MIMEType } = require('internal/mime');
      try {
        return new MIMEType(type).essence;
      } catch {
        return undefined;
      }
    }

    function utf8Decode(bytes) {
      return require('internal/encoding').getUtf8Decoder().decode(bytes);
    }

    function readDataURLScript(url) {
      const { dataURLProcessor } = require('internal/data_url');
      const data = dataURLProcessor(url);
      if (data === 'failure' || !isJavaScriptMIMEType(data.mimeType.essence)) {
        return undefined;
      }
      return utf8Decode(data.body);
    }

    function getScriptBlobData(blob, allowEmptyType = false) {
      if (blob === undefined ||
          (!(allowEmptyType && blob[kBlobType] === '') &&
           !isJavaScriptMIMEType(mimeTypeEssence(blob[kBlobType])))) {
        return undefined;
      }
      return getBlobDataSync(blob);
    }

    function runClassicScriptSource(source, url) {
      const {
        makeContextifyScript,
        runScriptInThisContext,
      } = require('internal/vm');
      const script = makeContextifyScript(
        source,
        url,
        0,
        0,
        undefined,
        false,
        undefined,
        vm_dynamic_import_default_internal,
        vm_dynamic_import_default_internal,
      );

      return runScriptInThisContext(script, true, false);
    }

    function runModuleScriptSource(source, url) {
      return require('internal/modules/run_main').runEntryPointWithESMLoader(
        (loader) => {
          const parsedURL = new URL(url);
          if (parsedURL.protocol === 'file:' && getOptionValue('--strip-types')) {
            const filename = fileURLToPath(parsedURL);
            const extension = extname(filename);
            if (extension === '.ts' || extension === '.mts' || extension === '.cts') {
              source = lazyStripTypeScriptModuleTypes()(source, filename, url);
            }
          }

          RegExpPrototypeExec(/^/, '');
          return loader.eval(source, url, true);
        },
      );
    }

    function fetchClassicScriptSourceSync(url, blob) {
      switch (url.protocol) {
        case 'file:':
          try {
            return require('fs').readFileSync(url, 'utf8');
          } catch {
            break;
          }
        case 'data:': {
          const source = readDataURLScript(url);
          if (source !== undefined) {
            return source;
          }
          break;
        }
        case 'blob:': {
          const data = getScriptBlobData(blob);
          if (data !== undefined) {
            return utf8Decode(data);
          }
          break;
        }
      }

      throw lazyDOMException(`Failed to load script: ${url.href}`, 'NetworkError');
    }

    function normalizeTransfer(transferOrOptions, options) {
      if ((typeof transferOrOptions === 'object' && transferOrOptions !== null) ||
          typeof transferOrOptions === 'function') {
        const method = transferOrOptions[SymbolIterator];
        if (method != null) {
          return converters['sequence<object>'](transferOrOptions, options, method);
        }
      }
      return converters.StructuredSerializeOptions(transferOrOptions, options)
        .transfer;
    }

    const kScopePostMessageOptions = {
      __proto__: null,
      prefix: "Failed to execute 'postMessage' on 'DedicatedWorkerGlobalScope'",
      context: 'Argument 2',
    };

    const kWorkerPostMessageOptions = {
      __proto__: null,
      prefix: "Failed to execute 'postMessage' on 'Worker'",
      context: 'Argument 2',
    };

    class WorkerNavigator extends Navigator {
      constructor(guard = undefined) {
        if (guard !== kCreate)
          throw new ERR_ILLEGAL_CONSTRUCTOR();
        super(kInitializeNavigator);
        this[kNavigatorBrand] = true;
      }

      get appVersion() {
        validateThisInternalField(this, kNavigatorBrand, 'WorkerNavigator');
        return StringPrototypeSlice(process.version, 1);
      }

      get locks() {
        return super.locks;
      }
    }

    const kNavigatorConstants = [
      ['appCodeName', 'Mozilla'],
      ['appName', 'Netscape'],
      ['product', 'Gecko'],
      ['onLine', true],
    ];
    for (let i = 0; i < kNavigatorConstants.length; i++) {
      const { 0: key, 1: value } = kNavigatorConstants[i];
      ObjectDefineProperty(WorkerNavigator.prototype, key, {
        __proto__: null,
        configurable: true,
        enumerable: true,
        get: assignFunctionName(`get ${key}`, function() {
          validateThisInternalField(this, kNavigatorBrand, 'WorkerNavigator');
          return value;
        }),
      });
    }

    ObjectDefineProperties(WorkerNavigator.prototype, {
      appVersion: kEnumerableProperty,
      locks: kEnumerableProperty,
      [SymbolToStringTag]: {
        __proto__: null,
        configurable: true,
        value: 'WorkerNavigator',
      },
    });

    class WorkerLocation {
      constructor(guard = undefined, url = undefined) {
        if (guard !== kCreate)
          throw new ERR_ILLEGAL_CONSTRUCTOR();

        this[kURL] = url;
      }

      toString() {
        validateThisInternalField(this, kURL, 'WorkerLocation');
        return this[kURL].href;
      }
    }

    const kWorkerLocationAttributes = [
      'href', 'origin', 'protocol', 'host', 'hostname', 'port', 'pathname',
      'search', 'hash',
    ];
    for (let i = 0; i < kWorkerLocationAttributes.length; i++) {
      const key = kWorkerLocationAttributes[i];
      ObjectDefineProperty(WorkerLocation.prototype, key, {
        __proto__: null,
        configurable: true,
        enumerable: true,
        get: assignFunctionName(`get ${key}`, function() {
          validateThisInternalField(this, kURL, 'WorkerLocation');
          return this[kURL][key];
        }),
      });
    }

    ObjectDefineProperties(WorkerLocation.prototype, {
      toString: kEnumerableProperty,
      [SymbolToStringTag]: {
        __proto__: null,
        configurable: true,
        value: 'WorkerLocation',
      },
    });

    class WorkerGlobalScope extends EventTarget {
      constructor(guard = undefined) {
        if (guard !== kCreate)
          throw new ERR_ILLEGAL_CONSTRUCTOR();
        super();
      }

      get self() {
        validateThisInternalField(this, kLocation, 'WorkerGlobalScope');

        return this;
      }

      get location() {
        validateThisInternalField(this, kLocation, 'WorkerGlobalScope');

        return this[kLocation];
      }

      get navigator() {
        validateThisInternalField(this, kLocation, 'WorkerGlobalScope');

        return this[kNavigator] ??= new WorkerNavigator(kCreate);
      }

      importScripts(...urls) {
        validateThisInternalField(this, kLocation, 'WorkerGlobalScope');
        const prefix = "Failed to execute 'importScripts' on 'WorkerGlobalScope'";

        for (let i = 0; i < urls.length; i++) {
          urls[i] = converters.USVString(
            urls[i], { prefix, context: `Argument ${i + 1}` });
        }

        if (this[kType] === 'module') {
          throw new ERR_INVALID_STATE.TypeError(
            'importScripts() cannot be used in a module worker');
        }

        if (urls.length === 0)
          return;

        const urlRecords = [];

        for (let i = 0; i < urls.length; i++) {
          const url = urls[i];

          const urlRecord = URLParse(url, this[kLocation].href);

          if (urlRecord === null) {

            throw lazyDOMException(`Failed to parse URL: ${url}`, 'SyntaxError');
          }

          const blob = urlRecord.protocol === 'blob:' ?
            resolveObjectURL(urlRecord.href) : undefined;

          ArrayPrototypePush(urlRecords, { url: urlRecord, blob });
        }

        for (let i = 0; i < urlRecords.length; i++) {

          const { url, blob } = urlRecords[i];
          const script = fetchClassicScriptSourceSync(url, blob);

          runClassicScriptSource(script, url.href);
        }
      }
    }

    ObjectDefineProperties(WorkerGlobalScope.prototype, {
      self: kEnumerableProperty,
      location: kEnumerableProperty,
      navigator: kEnumerableProperty,
      importScripts: kEnumerableProperty,
      [SymbolToStringTag]: {
        __proto__: null,
        configurable: true,
        value: 'WorkerGlobalScope',
      },
    });

    defineEventHandler(WorkerGlobalScope.prototype, 'error');

    defineEventHandler(WorkerGlobalScope.prototype, 'languagechange');

    defineEventHandler(WorkerGlobalScope.prototype, 'offline');

    defineEventHandler(WorkerGlobalScope.prototype, 'online');

    defineEventHandler(WorkerGlobalScope.prototype, 'rejectionhandled');

    defineEventHandler(WorkerGlobalScope.prototype, 'unhandledrejection');

    const lazyCrypto = getLazy(() => require('internal/crypto/webcrypto').crypto);
    ObjectDefineProperty(WorkerGlobalScope.prototype, 'crypto', {
      __proto__: null,
      configurable: true,
      enumerable: true,
      get: assignFunctionName('get crypto', function() {
        validateThisInternalField(this, kLocation, 'WorkerGlobalScope');
        if (!hasOpenSSL)
          throw new ERR_NO_CRYPTO();
        return lazyCrypto();
      }),
    });

    const lazyPerformance = getLazy(() => require('perf_hooks').performance);
    ObjectDefineProperty(WorkerGlobalScope.prototype, 'performance', {
      __proto__: null,
      configurable: true,
      enumerable: true,
      get: assignFunctionName('get performance', function() {
        validateThisInternalField(this, kLocation, 'WorkerGlobalScope');
        return lazyPerformance();
      }),
      set: assignFunctionName('set performance', function(value) {
        validateThisInternalField(this, kLocation, 'WorkerGlobalScope');
        replaceAttribute(this, 'performance', value);
      }),
    });

    function includeMessageEventTarget(prototype) {

      defineEventHandler(prototype, 'message');

      defineEventHandler(prototype, 'messageerror');
    }

    class DedicatedWorkerGlobalScope extends WorkerGlobalScope {

      get name() {
        validateThisInternalField(this, kInsidePort, 'DedicatedWorkerGlobalScope');

        return this[kName];
      }

      set name(value) {
        validateThisInternalField(this, kInsidePort, 'DedicatedWorkerGlobalScope');
        replaceAttribute(this, 'name', value);
      }

      postMessage(message, transferOrOptions = kEmptyObject) {
        validateThisInternalField(this, kInsidePort, 'DedicatedWorkerGlobalScope');
        requiredArguments(arguments.length, 1, kScopePostMessageOptions);

        const transfer = transferOrOptions === kEmptyObject ? undefined :
          normalizeTransfer(transferOrOptions, kScopePostMessageOptions);

        this[kInsidePort]?.postMessage(message, transfer);
      }

      close() {
        validateThisInternalField(this, kInsidePort, 'DedicatedWorkerGlobalScope');

        process.exit();
      }
    }

    ObjectDefineProperties(DedicatedWorkerGlobalScope.prototype, {
      name: kEnumerableProperty,
      postMessage: kEnumerableProperty,
      close: kEnumerableProperty,
      [SymbolToStringTag]: {
        __proto__: null,
        configurable: true,
        value: 'DedicatedWorkerGlobalScope',
      },
    });

    includeMessageEventTarget(DedicatedWorkerGlobalScope.prototype);

    function includeAbstractWorker(prototype) {

      defineEventHandler(prototype, 'error');
    }

    const convertWorkerType = createEnumConverter('WorkerType', [
      'classic',
      'module',
    ]);

    const convertRequestCredentials = createEnumConverter('RequestCredentials', [
      'omit',
      'same-origin',
      'include',
    ]);

    const convertWorkerOptions = createDictionaryConverter(
      'WorkerOptions', [
        {

          key: 'name',
          converter: converters.DOMString,
          defaultValue: () => '',
        },
        {

          key: 'type',
          converter: convertWorkerType,
          defaultValue: () => 'classic',
        },
        {

          key: 'credentials',
          converter: convertRequestCredentials,
          defaultValue: () => 'same-origin',
        },
      ]);

    function resolveWorkerEntry(workerURL) {
      switch (workerURL.protocol) {
        case 'file:':
          return { value: workerURL };
        case 'data:': {
          const source = readDataURLScript(workerURL);
          if (source === undefined) {
            return null;
          }
          return { source };
        }
        case 'blob:': {
          const blob = resolveObjectURL(workerURL.href);

          const data = getScriptBlobData(blob, true);
          if (data === undefined) {
            return null;
          }
          return { source: utf8Decode(data) };
        }
        default:
          throw lazyDOMException(
            `Worker scripts must be file:, data: or blob: URLs: ${workerURL.href}`,
            'NotSupportedError');
      }
    }

    class Worker extends EventTarget {

      constructor(scriptURL, options = kEmptyObject) {
        const prefix = "Failed to construct 'Worker'";
        requiredArguments(arguments.length, 1, { prefix });
        super();
        scriptURL = converters.USVString(
          scriptURL, { prefix, context: 'Argument 1' });
        options = convertWorkerOptions(options, { prefix, context: 'Argument 2' });

        const workerURL = URLParse(scriptURL, scopeBaseURL ?? getCWDURL());

        if (workerURL === null) {

          throw lazyDOMException(
            `Failed to parse URL: ${scriptURL}`, 'SyntaxError');
        }

        this[kWorker] = null;
        const entry = resolveWorkerEntry(workerURL);
        if (entry === null) {

          const { port1, port2 } = new MessageChannel();
          port1.close();
          port2.close();
          this[kOutsidePort] = port1;

          const { setImmediate } = require('timers');
          setImmediate(() => {
            this.dispatchEvent(createErrorEvent({
              message: `Failed to fetch the worker script: ${workerURL.href}`,
              cancelable: true,
            }));
          });
          return;
        }

        this[kWorker] = new NodeWorker(entry.value ?? '', {
          name: options.name,
          eval: entry.source !== undefined,
          [kWebWorkerData]: {
            url: workerURL.href,
            name: options.name,
            type: options.type,
            source: entry.source,
          },
        });

        this[kOutsidePort] = this[kWorker][kPublicPort];
        this[kRemoveMessageListeners] = forwardMessageEvents(this[kOutsidePort], this);

        this[kWorker].on('error', (error) =>
          this.dispatchEvent(createErrorEvent({
            message: `${error?.message ?? error}`,
            error,
            cancelable: true,
          })));
      }

      terminate() {
        validateThisInternalField(this, kWorker, 'Worker');

        this[kRemoveMessageListeners]?.();
        this[kOutsidePort].close();
        this[kWorker]?.terminate();
      }

      postMessage(message, transferOrOptions = kEmptyObject) {
        validateThisInternalField(this, kWorker, 'Worker');
        requiredArguments(arguments.length, 1, kWorkerPostMessageOptions);

        const transfer = transferOrOptions === kEmptyObject ? undefined :
          normalizeTransfer(transferOrOptions, kWorkerPostMessageOptions);

        this[kOutsidePort].postMessage(message, transfer);
      }

      [kRef]() {
        validateThisInternalField(this, kWorker, 'Worker');
        this[kWorker]?.ref();
      }

      [kUnref]() {
        validateThisInternalField(this, kWorker, 'Worker');
        this[kWorker]?.unref();
      }
    }

    ObjectDefineProperties(Worker.prototype, {
      terminate: kEnumerableProperty,
      postMessage: kEnumerableProperty,
      [SymbolToStringTag]: {
        __proto__: null,
        configurable: true,
        value: 'Worker',
      },
    });

    includeAbstractWorker(Worker.prototype);

    includeMessageEventTarget(Worker.prototype);

    const kScopeOperations = [

      'addEventListener', 'dispatchEvent', 'removeEventListener',

      'importScripts',

      'postMessage', 'close',
    ];

    function installDedicatedWorkerGlobalScope(url, {
      name = '',
      type = 'classic',
      port = require('worker_threads').parentPort,
    } = kEmptyObject) {
      const locationURL = new URL(url);

      if (type === 'classic' && locationURL.protocol === 'file:') {
        const { Module } = require('internal/modules/cjs/loader');
        ObjectDefineProperty(globalThis, 'require', {
          __proto__: null,
          configurable: true,
          writable: true,
          value: Module.createRequire(locationURL),
        });
      }

      const globalProto = {};
      ObjectSetPrototypeOf(globalThis, globalProto);
      ObjectSetPrototypeOf(globalProto, DedicatedWorkerGlobalScope.prototype);
      ObjectDefineProperty(globalProto, 'constructor', {
        __proto__: null,
        configurable: true,
        writable: true,
        value: DedicatedWorkerGlobalScope,
      });

      initEventTarget(globalThis);

      globalThis[kLocation] = new WorkerLocation(kCreate, locationURL);
      globalThis[kName] = `${name}`;
      globalThis[kType] = type;

      globalThis[kInsidePort] = port;
      scopeBaseURL = locationURL;

      if (port !== null) {

        forwardMessageEvents(port, globalThis);
      }

      ReflectDeleteProperty(globalThis, 'navigator');
      ReflectDeleteProperty(globalThis, 'Navigator');
      ReflectDeleteProperty(globalThis, 'crypto');
      ReflectDeleteProperty(globalThis, 'performance');

      for (let i = 0; i < kScopeOperations.length; i++) {
        const key = kScopeOperations[i];
        defineOperation(globalThis, key, assignFunctionName(
          key, FunctionPrototypeBind(globalThis[key], globalThis)));
      }

      exposeInterface(globalThis, 'WorkerGlobalScope', WorkerGlobalScope);
      exposeInterface(
        globalThis, 'DedicatedWorkerGlobalScope', DedicatedWorkerGlobalScope);
      exposeInterface(globalThis, 'WorkerNavigator', WorkerNavigator);
      exposeInterface(globalThis, 'WorkerLocation', WorkerLocation);
      return globalThis;
    }

    module.exports = {
      Worker,
      installDedicatedWorkerGlobalScope,
      runClassicScriptSource,
      runModuleScriptSource,
    };
  },
}, {
  "internal/crypto/webcrypto": () => ({ crypto: loop.modules.load("node:crypto").webcrypto }),
});

module.exports = load("internal/webworker");
