"use strict";

// node's navigator and the web locks in it, from lib/internal/navigator.js and
// lib/internal/locks.js, over what src/node_locks.cc does

const internal = require("spark:internal");

const { ArrayPrototypeSplice, PromisePrototypeThen, PromiseWithResolvers } =
  internal.primordials;
const { isPromise } = internal.internalBinding("types");

const { locks } = internal;
// what this thread does once it gets or loses each of its locks, by their ids
const mine = new Map();
let made = 0;

const areCompatible = (one, other) =>
  one.mode === "shared" && other.mode === "shared";

const infoOf = ({ name, mode, clientId }) => ({ name, mode, clientId });

// takes this thread's oldest request that can be answered off the queue. One
// with ifAvailable can always be, if only with no
function takeRequest(table) {
  const first = new Map();
  for (let i = 0; i < table.pending.length; i++) {
    const request = table.pending[i];
    const { name } = request;
    if (!first.has(name)) first.set(name, request);
    const earliest = first.get(name);
    const granted =
      (earliest === request || areCompatible(earliest, request)) &&
      (request.steal ||
        table.held.every((lock) => lock.name !== name || areCompatible(lock, request)));
    if (!granted && !request.ifAvailable) continue;
    if (request.thread !== locks.thread) continue;
    ArrayPrototypeSplice(table.pending, i, 1);
    if (request.steal) table.held = table.held.filter((lock) => lock.name !== name);
    if (granted) table.held.push(request);
    return { request, granted };
  }
  return undefined;
}

function noticeStolen({ held }) {
  for (const [id, { isHeld, reject }] of mine) {
    if (!isHeld || held.some((lock) => lock.id === id)) continue;
    mine.delete(id);
    reject(new Error("LOCK_STOLEN"));
  }
}

// whoever holds a lock has it until the callback's promise settles
function grant(lock) {
  const { id } = lock;
  const one = mine.get(id);
  one.isHeld = true;
  const settle = (how) => (value) => {
    if (mine.delete(id)) {
      locks.change((table) => {
        table.held = table.held.filter((other) => other.id !== id);
      });
      how(value);
    }
    processQueue();
  };
  let result;
  try {
    result = one.callback(infoOf(lock));
  } catch (error) {
    return settle(one.reject)(error);
  }
  if (isPromise(result)) {
    PromisePrototypeThen(result, settle(one.resolve), settle(one.reject));
  } else {
    settle(one.resolve)(result);
  }
}

function refuse({ id }) {
  const { callback, resolve, reject } = mine.get(id);
  mine.delete(id);
  let result;
  try {
    result = callback(null);
  } catch (error) {
    return reject(error);
  }
  // resolve would look at the promise some jobs later than node does
  if (isPromise(result)) PromisePrototypeThen(result, resolve, reject);
  else resolve(result);
}

function processQueue() {
  let next;
  while ((next = locks.change(takeRequest)) !== undefined) {
    if (next.request.steal) noticeStolen(locks.read());
    if (next.granted) grant(next.request);
    else refuse(next.request);
  }
}

// other threads' changes matter for as long as this one holds or wants a lock
let isListening = false;
function listen() {
  if (locks.shared === undefined || isListening || mine.size === 0) return;
  isListening = true;
  internal.whenDone(locks.shared.changed(), () => {
    isListening = false;
    noticeStolen(locks.read());
    processQueue();
    listen();
  });
}
locks.onShared = listen;

internal.addBinding("locks", () => ({
  LOCK_MODE_SHARED: "shared",
  LOCK_MODE_EXCLUSIVE: "exclusive",
  LOCK_STOLEN_ERROR: "LOCK_STOLEN",
  request(name, clientId, mode, steal, ifAvailable, callback) {
    const { promise, resolve, reject } = PromiseWithResolvers();
    const { thread } = locks;
    made += 1;
    const id = `${thread}${made}`;
    mine.set(id, { callback, resolve, reject, isHeld: false });
    const request = { id, thread, name, clientId, mode, steal, ifAvailable };
    locks.change(({ pending }) => {
      if (steal) pending.unshift(request);
      else pending.push(request);
    });
    processQueue();
    listen();
    return promise;
  },
  async query() {
    const { held, pending } = locks.read();
    const isMine = (lock) => lock.thread === locks.thread;
    return {
      held: held.filter(isMine).map(infoOf),
      pending: pending.filter(isMine).map(infoOf),
    };
  },
}));

const load = internal.port(require, {
  "internal/navigator": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ObjectDefineProperties,
      ObjectFreeze,
      StringPrototypeIndexOf,
      StringPrototypeSlice,
      StringPrototypeToUpperCase,
      Symbol,
    } = primordials;

    const {
      ERR_ILLEGAL_CONSTRUCTOR,
    } = require('internal/errors').codes;

    const {
      kEnumerableProperty,
    } = require('internal/util');

    const {
      getAvailableParallelism,
    } = internalBinding('os');

    const kInitialize = Symbol('kInitialize');

    const {
      platform,
      arch,
      version: nodeVersion,
    } = require('internal/process/per_thread');

    const {
      getDefaultLocale,
    } = internalBinding('config');

    /**
     * @param {string} arch
     * @param {string} platform
     * @returns {string}
     */
    function getNavigatorPlatform(arch, platform) {
      if (platform === 'darwin') {
        // On macOS, modern browsers return 'MacIntel' even if running on Apple Silicon.
        return 'MacIntel';
      } else if (platform === 'win32') {
        // On Windows, modern browsers return 'Win32' even if running on a 64-bit version of Windows.
        // https://developer.mozilla.org/en-US/docs/Web/API/Navigator/platform#usage_notes
        return 'Win32';
      } else if (platform === 'linux') {
        if (arch === 'ia32') {
          return 'Linux i686';
        } else if (arch === 'x64') {
          return 'Linux x86_64';
        }
        return `Linux ${arch}`;
      } else if (platform === 'freebsd') {
        if (arch === 'ia32') {
          return 'FreeBSD i386';
        } else if (arch === 'x64') {
          return 'FreeBSD amd64';
        }
        return `FreeBSD ${arch}`;
      } else if (platform === 'openbsd') {
        if (arch === 'ia32') {
          return 'OpenBSD i386';
        } else if (arch === 'x64') {
          return 'OpenBSD amd64';
        }
        return `OpenBSD ${arch}`;
      } else if (platform === 'sunos') {
        if (arch === 'ia32') {
          return 'SunOS i86pc';
        }
        return `SunOS ${arch}`;
      } else if (platform === 'aix') {
        return 'AIX';
      }
      return `${StringPrototypeToUpperCase(platform[0])}${StringPrototypeSlice(platform, 1)} ${arch}`;
    }

    class Navigator {
      // Private properties are used to avoid brand validations: reading a private
      // field from a non-Navigator receiver throws a TypeError on its own.
      #availableParallelism;
      #locks;
      #userAgent;
      #platform;
      #languages;

      constructor() {
        if (arguments[0] === kInitialize) {
          return;
        }
        throw new ERR_ILLEGAL_CONSTRUCTOR();
      }

      /**
       * @returns {number}
       */
      get hardwareConcurrency() {
        this.#availableParallelism ??= getAvailableParallelism();
        return this.#availableParallelism;
      }

      /**
       * @returns {LockManager}
       */
      get locks() {
        this.#locks ??= require('internal/locks').locks;
        return this.#locks;
      }

      /**
       * @returns {string}
       */
      get language() {
        // `language` does not read a private field, so brand-check explicitly
        // to keep parity with the other getters when called on a non-Navigator
        // receiver (e.g. `Navigator.prototype.language`).
        this.#languages; // eslint-disable-line no-unused-expressions
        // The default locale might be changed dynamically, so always invoke the
        // binding.
        return getDefaultLocale() || 'en-US';
      }

      /**
       * @returns {Array<string>}
       */
      get languages() {
        this.#languages ??= ObjectFreeze([this.language]);
        return this.#languages;
      }

      /**
       * @returns {string}
       */
      get userAgent() {
        this.#userAgent ??= `Node.js/${StringPrototypeSlice(nodeVersion, 1, StringPrototypeIndexOf(nodeVersion, '.'))}`;
        return this.#userAgent;
      }

      /**
       * @returns {string}
       */
      get platform() {
        this.#platform ??= getNavigatorPlatform(arch, platform);
        return this.#platform;
      }
    }

    ObjectDefineProperties(Navigator.prototype, {
      hardwareConcurrency: kEnumerableProperty,
      language: kEnumerableProperty,
      languages: kEnumerableProperty,
      userAgent: kEnumerableProperty,
      platform: kEnumerableProperty,
      locks: kEnumerableProperty,
    });

    module.exports = {
      getNavigatorPlatform,
      kInitialize,
      navigator: new Navigator(kInitialize),
      Navigator,
    };
  },

  "internal/locks": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ObjectDefineProperties,
      Promise,
      PromisePrototypeThen,
      PromiseResolve,
      SafePromisePrototypeFinally,
      Symbol,
      SymbolToStringTag,
    } = primordials;

    const {
      ERR_ILLEGAL_CONSTRUCTOR,
      ERR_INVALID_THIS,
    } = require('internal/errors').codes;
    const {
      kEmptyObject,
      lazyDOMException,
      kEnumerableProperty,
    } = require('internal/util');
    const {
      validateAbortSignal,
      validateFunction,
    } = require('internal/validators');
    const { threadId } = require('internal/worker');
    const {
      converters,
      createEnumConverter,
      createDictionaryConverter,
    } = require('internal/webidl');
    const dc = require('diagnostics_channel');

    const locks = internalBinding('locks');
    const lockRequestStartChannel = dc.channel('locks.request.start');
    const lockRequestGrantChannel = dc.channel('locks.request.grant');
    const lockRequestMissChannel = dc.channel('locks.request.miss');
    const lockRequestEndChannel = dc.channel('locks.request.end');

    const kName = Symbol('kName');
    const kMode = Symbol('kMode');
    const kConstructLock = Symbol('kConstructLock');
    const kConstructLockManager = Symbol('kConstructLockManager');

    // WebIDL dictionary LockOptions
    const convertLockOptions = createDictionaryConverter('LockOptions', [
      {
        key: 'mode',
        converter: createEnumConverter('LockMode', [
          'shared',
          'exclusive',
        ]),
        defaultValue: () => 'exclusive',
      },
      {
        key: 'ifAvailable',
        converter: (value) => !!value,
        defaultValue: () => false,
      },
      {
        key: 'steal',
        converter: (value) => !!value,
        defaultValue: () => false,
      },
      {
        key: 'signal',
        converter: converters.object,
      },
    ]);

    // https://w3c.github.io/web-locks/#api-lock
    class Lock {
      constructor(symbol = undefined, name, mode) {
        if (symbol !== kConstructLock) {
          throw new ERR_ILLEGAL_CONSTRUCTOR();
        }
        this[kName] = name;
        this[kMode] = mode;
      }

      get name() {
        if (this instanceof Lock) {
          return this[kName];
        }
        throw new ERR_INVALID_THIS('Lock');
      }

      get mode() {
        if (this instanceof Lock) {
          return this[kMode];
        }
        throw new ERR_INVALID_THIS('Lock');
      }
    }

    ObjectDefineProperties(Lock.prototype, {
      name: kEnumerableProperty,
      mode: kEnumerableProperty,
      [SymbolToStringTag]: {
        __proto__: null,
        value: 'Lock',
        writable: false,
        enumerable: false,
        configurable: true,
      },
    });

    // Helper to create Lock objects from internal C++ lock data
    function createLock(internalLock) {
      return internalLock === null ? null : new Lock(kConstructLock, internalLock.name, internalLock.mode);
    }

    // Convert LOCK_STOLEN_ERROR to AbortError DOMException
    function convertLockError(error) {
      if (error?.message === locks.LOCK_STOLEN_ERROR) {
        return lazyDOMException('The operation was aborted', 'AbortError');
      }
      return error;
    }

    function publishLockRequestStart(name, mode) {
      if (lockRequestStartChannel.hasSubscribers) {
        lockRequestStartChannel.publish({ name, mode });
      }
    }

    function publishLockRequestGrant(name, mode) {
      if (lockRequestGrantChannel.hasSubscribers) {
        lockRequestGrantChannel.publish({ name, mode });
      }
    }

    function publishLockRequestMiss(name, mode, ifAvailable) {
      if (ifAvailable && lockRequestMissChannel.hasSubscribers) {
        lockRequestMissChannel.publish({ name, mode });
      }
    }

    function publishLockRequestEnd(name, mode, ifAvailable, steal, error) {
      if (lockRequestEndChannel.hasSubscribers) {
        lockRequestEndChannel.publish({ name, mode, ifAvailable, steal, error });
      }
    }

    // https://w3c.github.io/web-locks/#api-lock-manager
    class LockManager {
      constructor(symbol = undefined) {
        if (symbol !== kConstructLockManager) {
          throw new ERR_ILLEGAL_CONSTRUCTOR();
        }
      }

      /**
       * Request a Web Lock for a named resource.
       * @param {string} name - The name of the lock resource
       * @param {object} [options] - Lock options (optional)
       * @param {string} [options.mode] - Lock mode: 'exclusive' or 'shared' default is exclusive
       * @param {boolean} [options.ifAvailable] - Only grant if immediately available
       * @param {boolean} [options.steal] - Steal existing locks with same name
       * @param {AbortSignal} [options.signal] - Signal to abort pending lock request
       * @param {Function} [callback] - Function called when lock is granted
       * @returns {Promise} Promise that resolves when the lock is released
       * @throws {TypeError} When name is not a string or callback is not a function
       * @throws {DOMException} When validation fails or operation is not supported
       */
      // https://w3c.github.io/web-locks/#api-lock-manager-request
      async request(name, options, callback = undefined) {
        if (callback === undefined) {
          callback = options;
          options = undefined;
        }

        name = converters.DOMString(name);
        validateFunction(callback, 'callback');

        if (options === undefined || typeof options === 'function') {
          options = kEmptyObject;
        }

        // Convert LockOptions dictionary
        options = convertLockOptions(options);

        const { mode, ifAvailable, steal, signal } = options;

        validateAbortSignal(signal, 'options.signal');

        if (signal) {
          signal.throwIfAborted();
        }

        if (name[0] === '-') {
          // If name starts with U+002D HYPHEN-MINUS (-), then reject promise with a
          // "NotSupportedError" DOMException.
          throw lazyDOMException('Lock name may not start with hyphen',
                                 'NotSupportedError');
        }

        if (ifAvailable === true && steal === true) {
          // If both options' steal dictionary member and option's
          // ifAvailable dictionary member are true, then reject promise with a
          // "NotSupportedError" DOMException.
          throw lazyDOMException('ifAvailable and steal are mutually exclusive',
                                 'NotSupportedError');
        }

        if (mode !== locks.LOCK_MODE_EXCLUSIVE && steal === true) {
          // If options' steal dictionary member is true and options' mode
          // dictionary member is not "exclusive", then return a promise rejected
          // with a "NotSupportedError" DOMException.
          throw lazyDOMException(`mode: "${locks.LOCK_MODE_SHARED}" and steal are mutually exclusive`,
                                 'NotSupportedError');
        }

        if (signal && (steal === true || ifAvailable === true)) {
          // If options' signal dictionary member is present, and either of
          // options' steal dictionary member or options' ifAvailable dictionary
          // member is true, then return a promise rejected with a
          // "NotSupportedError" DOMException.
          throw lazyDOMException('signal cannot be used with steal or ifAvailable',
                                 'NotSupportedError');
        }

        const clientId = `node-${process.pid}-${threadId}`;
        publishLockRequestStart(name, mode);

        // Handle requests with AbortSignal
        if (signal) {
          return new Promise((resolve, reject) => {
            let lockGranted = false;

            const abortListener = () => {
              if (!lockGranted) {
                reject(signal.reason || lazyDOMException('The operation was aborted', 'AbortError'));
              }
            };

            signal.addEventListener('abort', abortListener, { once: true });

            const wrappedCallback = (lock) => {
              return PromisePrototypeThen(PromiseResolve(), () => {
                if (signal.aborted) {
                  return undefined;
                }
                lockGranted = true;
                publishLockRequestGrant(name, mode);

                return callback(createLock(lock));
              });
            };

            try {
              const released = locks.request(
                name,
                clientId,
                mode,
                steal,
                ifAvailable,
                wrappedCallback,
              );

              // When released promise settles, clean up listener and resolve main promise
              SafePromisePrototypeFinally(
                PromisePrototypeThen(
                  released,
                  (result) => {
                    publishLockRequestEnd(name, mode, ifAvailable, steal, undefined);
                    resolve(result);
                  },
                  (error) => {
                    const convertedError = convertLockError(error);
                    publishLockRequestEnd(name, mode, ifAvailable, steal, convertedError);
                    reject(convertedError);
                  },
                ),
                () => signal.removeEventListener('abort', abortListener),
              );
            } catch (error) {
              signal.removeEventListener('abort', abortListener);
              const convertedError = convertLockError(error);
              publishLockRequestEnd(name, mode, ifAvailable, steal, convertedError);
              reject(convertedError);
            }
          });
        }

        // When ifAvailable: true and lock is not available, C++ passes null to indicate no lock granted
        const wrapCallback = (internalLock) => {
          if (internalLock === null) {
            publishLockRequestMiss(name, mode, ifAvailable);
          } else {
            publishLockRequestGrant(name, mode);
          }
          const lock = createLock(internalLock);
          return callback(lock);
        };

        // Standard request without signal
        try {
          const result = await locks.request(name, clientId, mode, steal, ifAvailable, wrapCallback);
          publishLockRequestEnd(name, mode, ifAvailable, steal, undefined);

          return result;
        } catch (error) {
          const convertedError = convertLockError(error);
          publishLockRequestEnd(name, mode, ifAvailable, steal, convertedError);
          throw convertedError;
        }
      }

      /**
       * Query the current state of locks for this environment.
       * @returns {Promise<{held: Array<object>, pending: Array<object>}>} Promise resolving to lock manager snapshot
       */
      // https://w3c.github.io/web-locks/#api-lock-manager-query
      async query() {
        if (this instanceof LockManager) {
          return locks.query();
        }
        throw new ERR_INVALID_THIS('LockManager');
      }
    }

    ObjectDefineProperties(LockManager.prototype, {
      request: kEnumerableProperty,
      query: kEnumerableProperty,
      [SymbolToStringTag]: {
        __proto__: null,
        value: 'LockManager',
        writable: false,
        enumerable: false,
        configurable: true,
      },
    });

    module.exports = {
      Lock,
      LockManager,
      locks: new LockManager(kConstructLockManager),
    };
  },
}, {
  "internal/worker": () => ({ threadId: internal.thread.id }),
});

module.exports = load("internal/navigator");
