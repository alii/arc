"use strict";

// node's process object. Its methods come from node's own
// lib/internal/process files, over the natives here

const loop = require("spark:loop");
const given = native.facts();
loop.thread = { id: given.threadId, name: given.threadName, port: given.threadPort };
const isMainThread = loop.thread.id === 0;

// node's process is an EventEmitter two steps up. Its prototype is an object
// named process, whose own prototype is EventEmitter's
function ProcessPrototype() {}
Object.defineProperty(ProcessPrototype, "name", { value: "process" });
const process = Object.create(ProcessPrototype.prototype);
// the internals ask for process while they load, so it has to be here, with its
// facts, before anything requires them
module.exports = process;

function fixed(name, value) {
  Object.defineProperty(process, name, {
    value,
    enumerable: true,
    configurable: true,
  });
}

function nextTick(callback, ...args) {
  validators().validateFunction(callback, "callback");
  if (process._exiting) return;
  loop.nextTick({
    callback,
    args: args.length > 0 ? args : undefined,
    context: native.getContext(),
  });
}

loop.runTick = ({ callback, args, context }) => {
  // left as it is if this throws, for the listeners of uncaughtException
  const prior = native.setContext(context);
  if (args === undefined) callback();
  else Reflect.apply(callback, undefined, args);
  native.setContext(prior);
};

fixed("version", given.version);
fixed("versions", Object.freeze(given.versions));
fixed("arch", given.arch);
fixed("platform", given.platform);
fixed("release", {
  name: "node",
  sourceUrl: `https://nodejs.org/download/release/${given.version}/node-${given.version}.tar.gz`,
  headersUrl: `https://nodejs.org/download/release/${given.version}/node-${given.version}-headers.tar.gz`,
});
fixed("moduleLoadList", []);
Object.defineProperty(process, Symbol.toStringTag, {
  enumerable: false,
  writable: true,
  configurable: false,
  value: "process",
});

function refusedProperty(message) {
  const error = new TypeError(message);
  error.code = "ERR_INVALID_OBJECT_DEFINE_PROPERTY";
  return error;
}

const { env } = given;
// what threads that share their environment have it in
let shared;

function takeEnv(now) {
  for (const name of Object.keys(env)) delete env[name];
  Object.assign(env, now);
}

function changeEnv(change) {
  if (shared === undefined) change(env);
  else shared.change((value) => (change(value), change(env)));
  return true;
}

// like node's, setting a variable turns its value into a string
const envTraps = {
  set(_target, name, value) {
    if (typeof name === "symbol" || typeof value === "symbol") {
      throw new TypeError("Cannot convert a Symbol value to a string");
    }
    const text = `${value}`;
    // the system has no variables with names like these, and node says nothing
    if (name === "" || name.includes("=")) return true;
    return changeEnv((target) => (target[name] = text));
  },
  defineProperty(_target, name, descriptor) {
    if ("value" in descriptor) {
      if (!descriptor.configurable || !descriptor.writable || !descriptor.enumerable) {
        throw refusedProperty(
          "'process.env' only accepts a configurable, writable, and enumerable data descriptor",
        );
      }
      const text = `${descriptor.value}`;
      return changeEnv((target) => (target[name] = text));
    }
    if ("get" in descriptor || "set" in descriptor) {
      throw refusedProperty(
        "'process.env' does not accept an accessor(getter/setter) descriptor",
      );
    }
    throw refusedProperty(
      "'process.env' only accepts a configurable, writable, and enumerable data descriptor",
    );
  },
};
process.env = new Proxy(env, envTraps);
process.argv = given.argv;
process.execArgv = given.execArgv;
fixed("pid", given.pid);
process.ppid = given.ppid;
process.execPath = given.execPath;
process.debugPort = 9229;
Object.defineProperty(process, "argv0", {
  value: given.argv0,
  enumerable: true,
});
process.nextTick = nextTick;
process._tickCallback = () => {};
process.emitWarning = function emitWarning(...args) {
  load("internal/process/warning").emitWarning(...args);
};

const EventEmitter = require("node:events");
Object.setPrototypeOf(ProcessPrototype.prototype, EventEmitter.prototype);
EventEmitter.call(process);
process.domain = null;

const internal = require("spark:internal");
const { codes, ErrnoException } = internal.load("internal/errors");
const errors = () => internal.load("internal/errors");
const validators = () => internal.load("internal/validators");

internal.transferable.plain.add(process.env);

// the memory for another thread, or from there
internal.shareEnv = (memory) => {
  if (shared !== undefined) return shared.memory;
  shared = new internal.SharedValue(memory, { ...env }, takeEnv);
  for (const name of ["get", "has", "ownKeys", "getOwnPropertyDescriptor"]) {
    envTraps[name] = (...args) => {
      shared.read();
      return Reflect[name](...args);
    };
  }
  envTraps.deleteProperty = (_target, name) => changeEnv((target) => delete target[name]);
  return shared.memory;
};

function optional(specifier) {
  try {
    return require(specifier);
  } catch (error) {
    if (require.reaches(specifier)) return undefined;
    throw error;
  }
}

// the directory and umask the program sees. Only scripts can change them, so
// they live here and node:fs takes them into account
let directory = given.cwd;
let umask = given.umask;

function lost(syscall, code) {
  return typeof code === "string"
    ? new ErrnoException(internal.errnoOf(code), syscall)
    : code;
}

// an embedder may not measure these
function measured(name, count) {
  try {
    return native[name]();
  } catch (code) {
    if (typeof code !== "string") throw code;
    return new Array(count).fill(0);
  }
}

const nanoseconds = () => measured("clock", 1)[0] || native.now() * 1e6;

const cpu = (values) => {
  const [user, system] = measured("cpuTime", 2);
  values[0] = user;
  values[1] = system;
};

const processMethods = {
  hrtimeBuffer: new Uint32Array(3),
  hrtime() {
    const time = nanoseconds();
    const seconds = Math.floor(time / 1e9);
    this.hrtimeBuffer[0] = Math.floor(seconds / 0x100000000);
    this.hrtimeBuffer[1] = seconds % 0x100000000;
    this.hrtimeBuffer[2] = time % 1e9;
  },
  hrtimeBigInt() {
    new BigUint64Array(this.hrtimeBuffer.buffer, 0, 1)[0] = BigInt(nanoseconds());
  },
  cpuUsage: cpu,
  threadCpuUsage: cpu,
  memoryUsage(values) {
    const [total, heap, binary] = measured("memory", 3);
    values[0] = total;
    values[1] = heap + binary;
    values[2] = heap;
    values[3] = binary;
    values[4] = binary;
  },
  rss: () => measured("memory", 3)[0],
  resourceUsage(values) {
    cpu(values);
    values[2] = Math.floor(measured("memory", 3)[0] / 1024);
  },
  loadEnvFile(path = ".env") {
    const text = require("node:fs").readFileSync(path, "utf8");
    const parsed = require("node:util").parseEnv(text);
    for (const name of Object.keys(parsed)) {
      if (process.env[name] === undefined) process.env[name] = parsed[name];
    }
  },
  _rawDebug(text) {
    native.write(2, text + "\n");
  },
  setEmitWarningSync() {},
  chdir(path) {
    const before = directory;
    const resolved = require("node:path").resolve(directory, path);
    try {
      if (!require("node:fs").statSync(resolved).isDirectory()) throw { code: "ENOTDIR" };
      directory = require("node:fs").realpathSync(resolved);
    } catch (error) {
      const failed = new ErrnoException(
        internal.errnoOf(error.code),
        "chdir",
        undefined,
      );
      failed.message += ` ${before} -> '${path}'`;
      failed.path = before;
      failed.dest = path;
      throw failed;
    }
  },
  cwd: () => directory,
};
internal.addBinding("process_methods", () => processMethods);

const load = internal.port(require, {
  "internal/process/finalization": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      SafeFinalizationRegistry,
      SafeSet,
      SafeWeakRef,
    } = primordials;
    const { validateObject, kValidateObjectAllowFunction } = require('internal/validators');
    const { emitExperimentalWarning } = require('internal/util');

    function createFinalization() {

      let registry = null;

      const refs = {
        __proto__: null,
        exit: new SafeSet(),
        beforeExit: new SafeSet(),
      };

      const functions = {
        __proto__: null,
        exit: onExit,
        beforeExit: onBeforeExit,
      };

      function install(event) {
        if (refs[event].size > 0) {
          return;
        }

        process.on(event, functions[event]);
      }

      function uninstall(event) {
        if (refs[event].size > 0) {
          return;
        }

        process.removeListener(event, functions[event]);

        if (refs.exit.size === 0 && refs.beforeExit.size === 0) {
          registry = null;
        }
      }

      function onExit() {
        callRefsToFree('exit');
      }

      function onBeforeExit() {
        callRefsToFree('beforeExit');
      }

      function callRefsToFree(event) {
        for (const ref of refs[event]) {
          const obj = ref.deref();
          const fn = ref.fn;

          if (obj !== undefined) {
            fn(obj, event);
          }
        }
        refs[event].clear();
      }

      function clear(ref) {
        for (const event of ['exit', 'beforeExit']) {
          if (refs[event].delete(ref)) {
            uninstall(event);
          }
        }
      }

      function _register(event, obj, fn) {
        install(event);

        const ref = new SafeWeakRef(obj);
        ref.fn = fn;

        registry ||= new SafeFinalizationRegistry(clear);
        registry.register(obj, ref);

        refs[event].add(ref);
      }

      function register(obj, fn) {
        emitExperimentalWarning('process.finalization.register');
        validateObject(obj, 'obj', kValidateObjectAllowFunction);

        _register('exit', obj, fn);
      }

      function registerBeforeExit(obj, fn) {
        emitExperimentalWarning('process.finalization.registerBeforeExit');
        validateObject(obj, 'obj', kValidateObjectAllowFunction);

        _register('beforeExit', obj, fn);
      }

      function unregister(obj) {
        emitExperimentalWarning('process.finalization.unregister');
        if (!registry) {
          return;
        }
        registry.unregister(obj);
        for (const event of ['exit', 'beforeExit']) {
          for (const ref of refs[event]) {
            const _obj = ref.deref();
            if (!_obj || _obj === obj) {
              refs[event].delete(ref);
            }
          }
          uninstall(event);
        }
      }

      return {
        register,
        registerBeforeExit,
        unregister,
      };
    }

    module.exports = {
      createFinalization,
    };
  },

  "internal/process/per_thread": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeEvery,
      ArrayPrototypeForEach,
      ArrayPrototypeIncludes,
      ArrayPrototypeMap,
      ArrayPrototypePush,
      ArrayPrototypeSplice,
      BigUint64Array,
      Float64Array,
      FunctionPrototypeCall,
      NumberMAX_SAFE_INTEGER,
      ObjectDefineProperty,
      ObjectEntries,
      ObjectFreeze,
      ReflectApply,
      RegExpPrototypeExec,
      SafeArrayIterator,
      Set,
      SetPrototypeEntries,
      SetPrototypeValues,
      StringPrototypeEndsWith,
      StringPrototypeIncludes,
      StringPrototypeReplace,
      StringPrototypeSlice,
      Symbol,
      SymbolFor,
      SymbolIterator,
    } = primordials;

    const {
      ErrnoException,
      codes: {
        ERR_FEATURE_UNAVAILABLE_ON_PLATFORM,
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_ARG_VALUE,
        ERR_OPERATION_FAILED,
        ERR_OUT_OF_RANGE,
        ERR_UNKNOWN_SIGNAL,
        ERR_WORKER_UNSUPPORTED_OPERATION,
      },
    } = require('internal/errors');
    const { emitExperimentalWarning } = require('internal/util');
    const format = require('internal/util/inspect').format;
    const {
      validateArray,
      validateNumber,
      validateObject,
      validateString,
    } = require('internal/validators');

    const dc = require('diagnostics_channel');
    const execveDiagnosticChannel = dc.channel('process.execve');

    const constants = internalBinding('constants').os.signals;

    let getValidatedPath;

    const kInternal = Symbol('internal properties');

    const { exitCodes: { kNoFailure } } = internalBinding('errors');

    const binding = internalBinding('process_methods');

    const hrValues = binding.hrtimeBuffer;

    const hrBigintValues = new BigUint64Array(binding.hrtimeBuffer.buffer, 0, 1);

    function hrtime(time) {
      binding.hrtime();

      if (time !== undefined) {
        validateArray(time, 'time');
        if (time.length !== 2) {
          throw new ERR_OUT_OF_RANGE('time', 2, time.length);
        }

        const sec = (hrValues[0] * 0x100000000 + hrValues[1]) - time[0];
        const nsec = hrValues[2] - time[1];
        const needsBorrow = nsec < 0;
        return [needsBorrow ? sec - 1 : sec, needsBorrow ? nsec + 1e9 : nsec];
      }

      return [
        hrValues[0] * 0x100000000 + hrValues[1],
        hrValues[2],
      ];
    }

    function hrtimeBigInt() {
      binding.hrtimeBigInt();
      return hrBigintValues[0];
    }

    function nop() {}

    function wrapProcessMethods(binding) {
      const {
        cpuUsage: _cpuUsage,
        threadCpuUsage: _threadCpuUsage,
        memoryUsage: _memoryUsage,
        rss,
        resourceUsage: _resourceUsage,
        loadEnvFile: _loadEnvFile,
        execve: _execve,
      } = binding;

      function _rawDebug(...args) {
        binding._rawDebug(ReflectApply(format, null, args));
      }

      const cpuValues = new Float64Array(2);

      function cpuUsage(prevValue) {

        if (prevValue) {
          if (!previousValueIsValid(prevValue.user)) {
            validateObject(prevValue, 'prevValue');

            validateNumber(prevValue.user, 'prevValue.user');
            throw new ERR_INVALID_ARG_VALUE.RangeError('prevValue.user',
                                                       prevValue.user);
          }

          if (!previousValueIsValid(prevValue.system)) {
            validateNumber(prevValue.system, 'prevValue.system');
            throw new ERR_INVALID_ARG_VALUE.RangeError('prevValue.system',
                                                       prevValue.system);
          }
        }

        _cpuUsage(cpuValues);

        if (prevValue) {
          return {
            user: cpuValues[0] - prevValue.user,
            system: cpuValues[1] - prevValue.system,
          };
        }

        return {
          user: cpuValues[0],
          system: cpuValues[1],
        };
      }

      const threadCpuValues = new Float64Array(2);

      function threadCpuUsage(prevValue) {

        if (prevValue) {
          if (!previousValueIsValid(prevValue.user)) {
            validateObject(prevValue, 'prevValue');

            validateNumber(prevValue.user, 'prevValue.user');
            throw new ERR_INVALID_ARG_VALUE.RangeError('prevValue.user',
                                                       prevValue.user);
          }

          if (!previousValueIsValid(prevValue.system)) {
            validateNumber(prevValue.system, 'prevValue.system');
            throw new ERR_INVALID_ARG_VALUE.RangeError('prevValue.system',
                                                       prevValue.system);
          }
        }

        if (process.platform === 'sunos') {
          throw new ERR_OPERATION_FAILED('threadCpuUsage is not available on SunOS');
        }

        _threadCpuUsage(threadCpuValues);

        if (prevValue) {
          return {
            user: threadCpuValues[0] - prevValue.user,
            system: threadCpuValues[1] - prevValue.system,
          };
        }

        return {
          user: threadCpuValues[0],
          system: threadCpuValues[1],
        };
      }

      function previousValueIsValid(num) {
        return typeof num === 'number' &&
            num <= NumberMAX_SAFE_INTEGER &&
            num >= 0;
      }

      const memValues = new Float64Array(5);
      function memoryUsage() {
        _memoryUsage(memValues);
        return {
          rss: memValues[0],
          heapTotal: memValues[1],
          heapUsed: memValues[2],
          external: memValues[3],
          arrayBuffers: memValues[4],
        };
      }

      memoryUsage.rss = rss;

      function exit(code) {
        if (arguments.length !== 0) {
          process.exitCode = code;
        }

        if (!process._exiting) {
          process._exiting = true;
          process.emit('exit', process.exitCode || kNoFailure);
        }

        process.reallyExit(process.exitCode || kNoFailure);

        nop();
      }

      function kill(pid, sig) {
        let err;

        if (pid != (pid | 0)) {
          throw new ERR_INVALID_ARG_TYPE('pid', 'number', pid);
        }

        if (sig === (sig | 0)) {

          err = process._kill(pid, sig);
        } else {
          sig ||= 'SIGTERM';
          if (constants[sig]) {
            err = process._kill(pid, constants[sig]);
          } else {
            throw new ERR_UNKNOWN_SIGNAL(sig);
          }
        }

        if (err)
          throw new ErrnoException(err, 'kill');

        return true;
      }

      function execve(execPath, args = [], env = process.env) {
        emitExperimentalWarning('process.execve');

        const { isMainThread } = require('internal/worker');

        if (!isMainThread) {
          throw new ERR_WORKER_UNSUPPORTED_OPERATION('Calling process.execve');
        } else if (process.platform === 'win32' || process.platform === 'os400') {
          throw new ERR_FEATURE_UNAVAILABLE_ON_PLATFORM('process.execve');
        }

        validateString(execPath, 'execPath');
        validateArray(args, 'args');

        for (let i = 0; i < args.length; i++) {
          const arg = args[i];
          if (typeof arg !== 'string' || StringPrototypeIncludes(arg, '\u0000')) {
            throw new ERR_INVALID_ARG_VALUE(`args[${i}]`, arg, 'must be a string without null bytes');
          }
        }

        const envArray = [];
        validateObject(env, 'env');

        for (const { 0: key, 1: value } of ObjectEntries(env)) {
          if (
            typeof key !== 'string' ||
            typeof value !== 'string' ||
            StringPrototypeIncludes(key, '\u0000') ||
            StringPrototypeIncludes(value, '\u0000')
          ) {
            throw new ERR_INVALID_ARG_VALUE(
              'env', env, 'must be an object with string keys and values without null bytes',
            );
          } else {
            ArrayPrototypePush(envArray, `${key}=${value}`);
          }
        }

        if (execveDiagnosticChannel.hasSubscribers) {
          execveDiagnosticChannel.publish({ execPath, args, env: envArray });
        }

        _execve(execPath, args, envArray);
      }

      const resourceValues = new Float64Array(16);
      function resourceUsage() {
        _resourceUsage(resourceValues);
        return {
          userCPUTime: resourceValues[0],
          systemCPUTime: resourceValues[1],
          maxRSS: resourceValues[2],
          sharedMemorySize: resourceValues[3],
          unsharedDataSize: resourceValues[4],
          unsharedStackSize: resourceValues[5],
          minorPageFault: resourceValues[6],
          majorPageFault: resourceValues[7],
          swappedOut: resourceValues[8],
          fsRead: resourceValues[9],
          fsWrite: resourceValues[10],
          ipcSent: resourceValues[11],
          ipcReceived: resourceValues[12],
          signalsCount: resourceValues[13],
          voluntaryContextSwitches: resourceValues[14],
          involuntaryContextSwitches: resourceValues[15],
        };
      }

      function loadEnvFile(path = undefined) {
        if (path != null) {
          getValidatedPath ??= require('internal/fs/utils').getValidatedPath;
          path = getValidatedPath(path);
          _loadEnvFile(path);
        } else {
          _loadEnvFile();
        }
      }

      return {
        _rawDebug,
        cpuUsage,
        threadCpuUsage,
        resourceUsage,
        memoryUsage,
        kill,
        exit,
        execve,
        loadEnvFile,
      };
    }

    const replaceUnderscoresRegex = /_/g;
    const leadingDashesRegex = /^--?/;
    const trailingValuesRegex = /=.*$/;

    function buildAllowedFlags() {
      const {
        envSettings: { kAllowedInEnvvar },
        types: { kBoolean },
      } = internalBinding('options');
      const { getCLIOptionsInfo } = require('internal/options');
      const { options, aliases } = getCLIOptionsInfo();

      const allowedNodeEnvironmentFlags = [];
      for (const { 0: name, 1: info } of options) {

        if (name[0] === '[') continue;
        if (info.envVarSettings === kAllowedInEnvvar) {
          ArrayPrototypePush(allowedNodeEnvironmentFlags, name);
          if (info.type === kBoolean) {
            const negatedName = `--no-${name.slice(2)}`;
            ArrayPrototypePush(allowedNodeEnvironmentFlags, negatedName);
          }
        }
      }

      function isAccepted(to) {
        if (!to.length || to[0] !== '-' || to === '--') return true;
        const recursiveExpansion = aliases.get(to);
        if (recursiveExpansion) {
          if (recursiveExpansion[0] === to)
            ArrayPrototypeSplice(recursiveExpansion, 0, 1);
          return ArrayPrototypeEvery(recursiveExpansion, isAccepted);
        }
        return options.get(to).envVarSettings === kAllowedInEnvvar;
      }
      for (const { 0: from, 1: expansion } of aliases) {
        if (ArrayPrototypeEvery(expansion, isAccepted)) {
          let canonical = from;
          if (StringPrototypeEndsWith(canonical, '='))
            canonical = StringPrototypeSlice(canonical, 0, canonical.length - 1);
          if (StringPrototypeEndsWith(canonical, ' <arg>'))
            canonical = StringPrototypeSlice(canonical, 0, canonical.length - 4);
          ArrayPrototypePush(allowedNodeEnvironmentFlags, canonical);
        }
      }

      const trimLeadingDashes =
        (flag) => StringPrototypeReplace(flag, leadingDashesRegex, '');

      const nodeFlags = ArrayPrototypeMap(allowedNodeEnvironmentFlags,
                                          trimLeadingDashes);

      class NodeEnvironmentFlagsSet extends Set {
        constructor(array) {
          super();
          this[kInternal] = { array };
        }

        add() {

          return this;
        }

        delete() {

          return false;
        }

        clear() {

        }

        has(key) {

          if (typeof key === 'string') {
            key = StringPrototypeReplace(key, replaceUnderscoresRegex, '-');
            if (RegExpPrototypeExec(leadingDashesRegex, key) !== null) {
              key = StringPrototypeReplace(key, trailingValuesRegex, '');
              return ArrayPrototypeIncludes(this[kInternal].array, key);
            }
            return ArrayPrototypeIncludes(nodeFlags, key);
          }
          return false;
        }

        entries() {
          this[kInternal].set ??=
            new Set(new SafeArrayIterator(this[kInternal].array));
          return SetPrototypeEntries(this[kInternal].set);
        }

        forEach(callback, thisArg = undefined) {
          ArrayPrototypeForEach(
            this[kInternal].array,
            (v) => FunctionPrototypeCall(callback, thisArg, v, v, this),
          );
        }

        get size() {
          return this[kInternal].array.length;
        }

        values() {
          this[kInternal].set ??=
            new Set(new SafeArrayIterator(this[kInternal].array));
          return SetPrototypeValues(this[kInternal].set);
        }
      }
      const flagSetValues = NodeEnvironmentFlagsSet.prototype.values;
      ObjectDefineProperty(NodeEnvironmentFlagsSet.prototype, SymbolIterator, {
        __proto__: null,
        value: flagSetValues,
      });
      ObjectDefineProperty(NodeEnvironmentFlagsSet.prototype, 'keys', {
        __proto__: null,
        value: flagSetValues,
      });

      ObjectFreeze(NodeEnvironmentFlagsSet.prototype.constructor);
      ObjectFreeze(NodeEnvironmentFlagsSet.prototype);

      return ObjectFreeze(new NodeEnvironmentFlagsSet(
        allowedNodeEnvironmentFlags,
      ));
    }

    let traceEventsAsyncHook;

    function toggleTraceCategoryState(asyncHooksEnabled) {
      if (asyncHooksEnabled) {
        traceEventsAsyncHook ||= require('internal/trace_events_async_hooks').createHook();
        traceEventsAsyncHook.enable();
      } else if (traceEventsAsyncHook) {
        traceEventsAsyncHook.disable();
      }
    }

    // node runs this file before any script could change these
    const { arch, platform, version } = given;

    let refSymbol;
    function ref(maybeRefable) {
      if (maybeRefable == null) return;
      const fn = maybeRefable[refSymbol ??= SymbolFor('nodejs.ref')] || maybeRefable.ref;
      if (typeof fn === 'function') FunctionPrototypeCall(fn, maybeRefable);
    }

    let unrefSymbol;
    function unref(maybeRefable) {
      if (maybeRefable == null) return;
      const fn = maybeRefable[unrefSymbol ??= SymbolFor('nodejs.unref')] || maybeRefable.unref;
      if (typeof fn === 'function') FunctionPrototypeCall(fn, maybeRefable);
    }

    module.exports = {
      toggleTraceCategoryState,
      buildAllowedFlags,
      wrapProcessMethods,
      hrtime,
      hrtimeBigInt,
      arch,
      platform,
      version,
      ref,
      unref,
    };
  },

  "internal/process/signal": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      FunctionPrototypeBind,
      SafeMap,
    } = primordials;

    const {
      ErrnoException,
    } = require('internal/errors');

    const { signals } = internalBinding('constants').os;

    let Signal;
    const signalWraps = new SafeMap();

    function isSignal(event) {
      return typeof event === 'string' && signals[event] !== undefined;
    }

    function startListeningIfSignal(type) {
      if (isSignal(type) && !signalWraps.has(type)) {
        if (Signal === undefined)
          Signal = internalBinding('signal_wrap').Signal;
        const wrap = new Signal();

        wrap.unref();

        wrap.onsignal = FunctionPrototypeBind(process.emit, process, type, type);

        const signum = signals[type];
        const err = wrap.start(signum);
        if (err) {
          wrap.close();
          throw new ErrnoException(err, 'uv_signal_start');
        }

        signalWraps.set(type, wrap);
      }
    }

    function stopListeningIfSignal(type) {
      const wrap = signalWraps.get(type);
      if (wrap !== undefined && process.listenerCount(type) === 0) {
        wrap.close();
        signalWraps.delete(type);
      }
    }

    module.exports = {
      startListeningIfSignal,
      stopListeningIfSignal,
    };
  },

  "internal/process/warning": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayIsArray,
      Error,
      ErrorCaptureStackTrace,
      ErrorPrototypeToString,
      SafeSet,
      String,
    } = primordials;

    const {
      getOptionValue,
    } = require('internal/options');

    const assert = require('internal/assert');
    const {
      codes: {
        ERR_INVALID_ARG_TYPE,
      },
      isErrorStackTraceLimitWritable,
    } = require('internal/errors');
    const { validateString } = require('internal/validators');

    let fs;
    let fd;
    let warningFile;
    let traceWarningHelperShown = false;

    function resetForSerialization() {
      if (fd !== undefined) {
        process.removeListener('exit', closeFdOnExit);
      }
      fd = undefined;
      warningFile = undefined;
      traceWarningHelperShown = false;
    }

    function lazyOption() {

      if (warningFile === undefined) {
        const diagnosticDir = getOptionValue('--diagnostic-dir');
        const redirectWarnings = getOptionValue('--redirect-warnings');
        warningFile = diagnosticDir || redirectWarnings || '';
      }
      return warningFile;
    }

    let error;
    function writeOut(message) {
      error ??= require('internal/console/global').error;
      error(message);
    }

    function closeFdOnExit() {
      try {
        fs.closeSync(fd);
      } catch {

      }
    }

    function writeToFile(message) {
      if (fd === undefined) {
        fs = require('fs');
        try {
          fd = fs.openSync(warningFile, 'a');
        } catch {
          return writeOut(message);
        }
        process.on('exit', closeFdOnExit);
      }
      fs.appendFile(fd, `${message}\n`, (err) => {
        if (err) {
          writeOut(message);
        }
      });
    }

    function doEmitWarning(warning) {
      process.emit('warning', warning);
    }

    let disableWarningSet;

    function onWarning(warning) {
      if (!disableWarningSet) {
        disableWarningSet = new SafeSet();
        const disableWarningValues = getOptionValue('--disable-warning');
        for (let i = 0; i < disableWarningValues.length; i++) {
          disableWarningSet.add(disableWarningValues[i]);
        }
      }
      if ((warning?.code && disableWarningSet.has(warning.code)) ||
          (warning?.name && disableWarningSet.has(warning.name))) return;

      if (!(warning instanceof Error)) return;

      const isDeprecation = warning.name === 'DeprecationWarning';
      if (isDeprecation && process.noDeprecation) return;
      const trace = process.traceProcessWarnings ||
                    (isDeprecation && process.traceDeprecation);
      let msg = `(${process.release.name}:${process.pid}) `;
      if (warning.code)
        msg += `[${warning.code}] `;
      if (trace && warning.stack) {
        msg += `${warning.stack}`;
      } else {
        msg +=
          typeof warning.toString === 'function' ?
            `${warning.toString()}` :
            ErrorPrototypeToString(warning);
      }
      if (typeof warning.detail === 'string') {
        msg += `\n${warning.detail}`;
      }
      if (!trace && !traceWarningHelperShown) {
        const flag = isDeprecation ? '--trace-deprecation' : '--trace-warnings';
        const argv0 = require('path').basename(process.argv0 || 'node', '.exe');
        msg += `\n(Use \`${argv0} ${flag} ...\` to show where the warning ` +
               'was created)';
        traceWarningHelperShown = true;
      }
      const warningFile = lazyOption();
      if (warningFile) {
        return writeToFile(msg);
      }
      writeOut(msg);
    }

    function emitWarning(warning, type, code, ctor) {

      if (process.noDeprecation && type === 'DeprecationWarning') {
        return;
      }
      let detail;
      if (type !== null && typeof type === 'object' && !ArrayIsArray(type)) {
        ctor = type.ctor;
        code = type.code;
        if (typeof type.detail === 'string')
          detail = type.detail;
        type = type.type || 'Warning';
      } else if (typeof type === 'function') {
        ctor = type;
        code = undefined;
        type = 'Warning';
      }
      if (type !== undefined)
        validateString(type, 'type');
      if (typeof code === 'function') {
        ctor = code;
        code = undefined;
      } else if (code !== undefined) {
        validateString(code, 'code');
      }
      if (typeof warning === 'string') {
        warning = createWarningObject(warning, type, code, ctor, detail);
      } else if (!(warning instanceof Error)) {
        throw new ERR_INVALID_ARG_TYPE('warning', ['Error', 'string'], warning);
      }
      if (warning.name === 'DeprecationWarning') {
        if (process.noDeprecation)
          return;
        if (process.throwDeprecation) {

          return process.nextTick(() => {
            throw warning;
          });
        }
      }
      process.nextTick(doEmitWarning, warning);
    }

    function emitWarningSync(warning, type, code, ctor) {
      process.emit('warning', createWarningObject(warning, type, code, ctor));
    }

    function createWarningObject(warning, type, code, ctor, detail) {
      assert(typeof warning === 'string');

      const tmpStackLimit = Error.stackTraceLimit;
      if (isErrorStackTraceLimitWritable()) Error.stackTraceLimit = 0;

      warning = new Error(warning);
      if (isErrorStackTraceLimitWritable()) Error.stackTraceLimit = tmpStackLimit;
      warning.name = String(type || 'Warning');
      if (code !== undefined) warning.code = code;
      if (detail !== undefined) warning.detail = detail;
      ErrorCaptureStackTrace(warning, ctor || process.emitWarning);
      return warning;
    }

    module.exports = {
      emitWarning,
      emitWarningSync,
      onWarning,
      resetForSerialization,
    };
  },
}, {
  "internal/worker": () => ({ isMainThread }),
});

let perThread;
let wrapped;
const lazyPerThread = () => (perThread ??= load("internal/process/per_thread"));
const lazyWrapped = () =>
  (wrapped ??= lazyPerThread().wrapProcessMethods(processMethods));

// a method that loads node's file for it on the first call
function later(name, make) {
  const method = {
    [name](...args) {
      return Reflect.apply(make()[name], this, args);
    },
  }[name];
  return method;
}

let exiting = false;
let exitCode;
Object.defineProperty(process, "_exiting", {
  get: () => exiting,
  set(value) {
    exiting = Boolean(value);
  },
  enumerable: true,
  configurable: true,
});
Object.defineProperty(process, "exitCode", {
  get: () => exitCode,
  set(code) {
    if (code === null || code === undefined) {
      exitCode = undefined;
      return;
    }
    let value = code;
    if (typeof code === "string" && code !== "" && Number.isNaN((value = Number(code)))) {
      value = code;
    }
    validators().validateInteger(value, "code");
    exitCode = value;
  },
  enumerable: true,
  configurable: false,
});

function freeze(value) {
  for (const key of Object.keys(value)) {
    if (typeof value[key] === "object") freeze(value[key]);
  }
  return Object.freeze(value);
}

let config;
Object.defineProperty(process, "config", {
  enumerable: true,
  configurable: true,
  get: () =>
    (config ??= freeze({
      target_defaults: {
        cflags: [],
        conditions: [],
        configurations: { Debug: {}, Release: {} },
        default_configuration: "Release",
        defines: [],
        include_dirs: [],
        libraries: [],
      },
      variables: {
        asan: 0,
        coverage: false,
        debug_nghttp2: false,
        debug_node: false,
        host_arch: given.arch,
        is_debug: 0,
        napi_build_version: "10",
        node_builtin_shareable_builtins: [],
        node_byteorder: "little",
        node_fipsinstall: false,
        node_install_corepack: false,
        node_install_npm: false,
        node_module_version: 147,
        node_no_browser_globals: false,
        node_prefix: "/",
        node_release_urlbase: "",
        node_shared: false,
        node_shared_openssl: false,
        node_tag: "",
        node_use_amaro: false,
        node_use_openssl: true,
        node_use_quic: false,
        openssl_is_fips: false,
        shlib_suffix: "so.147",
        single_executable_application: false,
        target_arch: given.arch,
        ubsan: 0,
        v8_enable_i18n_support: 0,
        v8_enable_inspector: 0,
      },
    })),
});

process.dlopen = function dlopen() {
  throw new codes.ERR_FEATURE_UNAVAILABLE_ON_PLATFORM("process.dlopen");
};
process.uptime = function uptime() {
  return (native.now() - loop.startedAt.clock) / 1000;
};
process._getActiveRequests = () => [];
process._getActiveHandles = () => [];
process.getActiveResourcesInfo = function getActiveResourcesInfo() {
  return loop.resources();
};
process.reallyExit = function reallyExit(code) {
  if (getOptionValue("--trace-exit")) {
    const limit = Error.stackTraceLimit;
    // one more, for this function
    Reflect.set(Error, "stackTraceLimit", limit + 1);
    const stack = new Error().stack.split("\n").slice(2).join("\n");
    const place = isMainThread ? "" : `, thread:${loop.thread.id}`;
    process._rawDebug(
      `(node:${process.pid}${place}) WARNING: Exited the environment with code ${code & 0xff}\n${stack}`,
    );
  }
  try {
    native.exit(code & 0xff);
  } catch (error) {
    throw lost("exit", error);
  }
};
process._kill = function _kill(pid, signal) {
  try {
    native.kill(pid, signal);
    return 0;
  } catch (code) {
    if (typeof code !== "string") throw code;
    return internal.errnoOf(code);
  }
};
process.loadEnvFile = {
  loadEnvFile(...args) {
    return lazyWrapped().loadEnvFile(...args);
  },
}.loadEnvFile;
process._rawDebug = later("_rawDebug", lazyWrapped);
process.cpuUsage = later("cpuUsage", lazyWrapped);
process.threadCpuUsage = later("threadCpuUsage", lazyWrapped);
process.resourceUsage = later("resourceUsage", lazyWrapped);
process.memoryUsage = later("memoryUsage", lazyWrapped);
process.memoryUsage.rss = processMethods.rss;
process.constrainedMemory = () => 0;
process.availableMemory = () => 0;
process.kill = function kill(pid, sig) {
  return lazyWrapped().kill(pid, sig);
};
process.exit = function exit(code) {
  if (arguments.length !== 0) process.exitCode = code;
  if (!process._exiting) {
    process._exiting = true;
    process.emit("exit", process.exitCode || 0);
  }
  process.reallyExit(process.exitCode || 0);
};
process.execve = later("execve", lazyWrapped);
process.ref = later("ref", lazyPerThread);
process.unref = later("unref", lazyPerThread);

let finalization;
Object.defineProperty(process, "finalization", {
  get: () =>
    (finalization ??= load("internal/process/finalization").createFinalization()),
  set(value) {
    finalization = value;
  },
  enumerable: true,
  configurable: true,
});

process.hrtime = function hrtime(time) {
  return lazyPerThread().hrtime(time);
};
process.hrtime.bigint = function hrtimeBigInt() {
  return BigInt(nanoseconds());
};
process.openStdin = function () {
  process.stdin.resume();
  return process.stdin;
};
process.getuid = function getuid() {
  return given.uid;
};
process.geteuid = function geteuid() {
  return given.uid;
};
process.getgid = function getgid() {
  return given.gid;
};
process.getegid = function getegid() {
  return given.gid;
};
process.getgroups = function getgroups() {
  return [given.gid];
};

let allowedFlags;
Object.defineProperty(process, "allowedNodeEnvironmentFlags", {
  get: () => (allowedFlags ??= new Set()),
  set(value) {
    allowedFlags = value;
  },
  enumerable: true,
  configurable: true,
});

const hasCrypto = Boolean(given.versions.openssl);
Object.defineProperty(process, "features", {
  enumerable: true,
  value: {
    inspector: false,
    debug: false,
    uv: true,
    ipv6: true,
    tls_alpn: hasCrypto,
    tls_sni: hasCrypto,
    tls_ocsp: hasCrypto,
    tls: hasCrypto,
    openssl_is_boringssl: false,
    get cached_builtins() {
      return true;
    },
    get require_module() {
      return internal.load("internal/options").getOptionValue("--require-module");
    },
    get dtls() {
      return false;
    },
    get quic() {
      return false;
    },
    get typescript() {
      return false;
    },
  },
});

// what to do with an error nobody caught

const handlers = { capture: null, auxiliary: [] };
const report = {
  compact: false,
  directory: "",
  excludeNetwork: false,
  excludeEnv: false,
  filename: "",
  // no handle is listed, since an id or an address would mean nothing here
  getReport: () => ({ libuv: [] }),
  reportOnFatalError: false,
  reportOnSignal: false,
  reportOnUncaughtException: false,
  signal: "SIGUSR2",
  writeReport: () => "",
};
Object.defineProperty(process, "report", {
  get: () => report,
  enumerable: true,
  configurable: true,
});

process.setUncaughtExceptionCaptureCallback =
  function setUncaughtExceptionCaptureCallback(fn) {
    if (fn === null) {
      handlers.capture = null;
      return;
    }
    if (typeof fn !== "function") {
      throw new codes.ERR_INVALID_ARG_TYPE("fn", ["Function", "null"], fn);
    }
    if (handlers.capture !== null) {
      throw new codes.ERR_UNCAUGHT_EXCEPTION_CAPTURE_ALREADY_SET();
    }
    handlers.capture = fn;
  };
process.addUncaughtExceptionCaptureCallback =
  function addUncaughtExceptionCaptureCallback(fn) {
    validators().validateFunction(fn, "fn");
    handlers.auxiliary.push(fn);
  };
process.hasUncaughtExceptionCaptureCallback =
  function hasUncaughtExceptionCaptureCallback() {
    return handlers.capture !== null;
  };

// true if the program took the error. If not, the program is ending: `exit`
// was emitted, and once the embedder has reported the error it calls `die`
function fatalException(error, fromPromise) {
  const origin = fromPromise ? "unhandledRejection" : "uncaughtException";
  process.emit("uncaughtExceptionMonitor", error, origin);
  if (handlers.capture !== null) {
    handlers.capture(error);
    return true;
  }
  for (let i = handlers.auxiliary.length - 1; i >= 0; i--) {
    if (handlers.auxiliary[i](error) === true) return true;
  }
  if (process.emit("uncaughtException", error, origin)) return true;
  try {
    if (!process._exiting) {
      process._exiting = true;
      process.exitCode = 1;
      process.emit("exit", 1);
    }
  } catch {
    // node ignores these too, since the program is ending
  }
  return false;
}
process._fatalException = fatalException;

function die(code) {
  try {
    process.reallyExit(code ?? process.exitCode ?? 1);
  } catch {
    // the embedder keeps running after an error, so the program goes on
    process._exiting = false;
    exitCode = undefined;
  }
}

// writes an error the way node does when it ends a program, or gives false if
// there's nowhere to write to
function reportFatal(error) {
  const {
    arrow_message_private_symbol: arrow,
    decorated_private_symbol: decorated,
  } = internal.internalBinding("util").privateSymbols;
  const place = (error) =>
    error[arrow] === undefined || error[decorated] ? "" : `${error[arrow]}\n`;
  const { inspect } = internal.load("internal/util/inspect");
  let text;
  try {
    text = isErrorLike(error)
      ? `${place(error)}${inspect(error)}`
      : `Uncaught:\n${inspect(error)}\n(Use \`node --trace-uncaught ...\` to show where the exception was thrown)`;
  } catch {
    text = String(error?.stack);
  }
  try {
    native.write(2, `${text}\n\nNode.js ${process.version}\n`);
    return true;
  } catch {
    return false;
  }
}

loop.uncaught = (error, fromPromise) => {
  let code;
  const taken = process._fatalException;
  if (typeof taken !== "function") {
    return { taken: false, error, code: 6, reported: reportFatal(error) };
  }
  try {
    if (taken(error, fromPromise)) return { taken: true };
  } catch (thrown) {
    // a listener for the error threw one of its own
    error = thrown;
    code = 7;
  }
  return { taken: false, error, code, reported: reportFatal(error) };
};
loop.die = die;

// an error's stack isn't its own property in this engine, as it is in node's
const isErrorLike = (value) =>
  Error.isError(value) ||
  (typeof value === "object" && value !== null && Object.hasOwn(value, "stack"));

const rejectionWarning = "UnhandledPromiseRejectionWarning";
const warned = new WeakMap();
let rejections = 0;

function describe(value) {
  try {
    return typeof value === "object" && value !== null ? "#<Object>" : String(value);
  } catch {
    return "[object]";
  }
}

function warnOfRejection(uid, reason) {
  process.emitWarning(
    isErrorLike(reason) ? reason.stack : describe(reason),
    rejectionWarning,
  );
  const warning = new Error(
    "Unhandled promise rejection. This error originated either by " +
      "throwing inside of an async function without a catch block, " +
      "or by rejecting a promise which was not handled with .catch(). " +
      "To terminate the node process on unhandled promise " +
      "rejection, use the CLI flag `--unhandled-rejections=strict` (see " +
      "https://nodejs.org/api/cli.html#cli_unhandled_rejections_mode). " +
      `(rejection id: ${uid})`,
  );
  warning.name = rejectionWarning;
  process.emitWarning(warning);
}

class UnhandledPromiseRejection extends Error {
  code = "ERR_UNHANDLED_REJECTION";
  constructor(reason) {
    super(
      "This error originated either by throwing inside of an " +
        "async function without a catch block, or by rejecting a promise which was " +
        "not handled with .catch(). The promise rejected with the reason \"" +
        describe(reason) +
        "\".",
    );
    this.name = "UnhandledPromiseRejection";
  }
}

const asError = (reason) =>
  isErrorLike(reason) ? reason : new UnhandledPromiseRejection(reason);

// decides about a promise that rejected with nobody listening. Returns the
// error to treat as uncaught, if there is one
loop.rejected = (promise, reason) => {
  const mode = internal
    .find("internal/options")
    .getOptionValue("--unhandled-rejections");
  const uid = ++rejections;
  warned.set(promise, uid);
  const emit = () =>
    promise.domain
      ? promise.domain.emit("error", reason)
      : process.emit("unhandledRejection", reason, promise);
  switch (mode) {
    case "none":
      emit();
      return undefined;
    case "warn":
      emit();
      warnOfRejection(uid, reason);
      return undefined;
    case "strict": {
      const result = loop.uncaught(asError(reason), true);
      if (!result.taken) return result;
      if (!emit()) warnOfRejection(uid, reason);
      return undefined;
    }
    case "warn-with-error-code":
      if (!emit()) {
        warnOfRejection(uid, reason);
        process.exitCode = 1;
      }
      return undefined;
    default: {
      if (emit()) return undefined;
      const result = loop.uncaught(asError(reason), true);
      return result.taken ? undefined : result;
    }
  }
};
// a promise that was reported got a handler after all
loop.handled = (promise) => {
  const uid = warned.get(promise);
  if (uid === undefined) return;
  warned.delete(promise);
  if (process.emit("rejectionHandled", promise)) return;
  const warning = new Error(
    `Promise rejection was handled asynchronously (rejection id: ${uid})`,
  );
  warning.name = "PromiseRejectionHandledWarning";
  warning.id = uid;
  process.emitWarning(warning);
};
loop.beforeExit = () => {
  if (!process._exiting) process.emit("beforeExit", process.exitCode || 0);
};
loop.exit = () => {
  if (!process._exiting) {
    process._exiting = true;
    if (!process.exitCode) {
      const unsettled = loop.unsettled?.();
      if (unsettled !== undefined) {
        process.exitCode = 13;
        const told = getOptionValue("--warnings") ? unsettled : [];
        for (const place of told) {
          native.write(2, `Warning: Detected unsettled top-level await at ${place}\n\n\n`);
        }
      }
    }
    process.emit("exit", process.exitCode || 0);
  }
  return process.exitCode || 0;
};

process.sourceMapsEnabled = false;
process.setSourceMapsEnabled = function setSourceMapsEnabled(value) {
  validators().validateBoolean(value, "val");
  process.sourceMapsEnabled = value;
};
process.getBuiltinModule = function getBuiltinModule(id) {
  validators().validateString(id, "id");
  const name = loop.modules.find(id);
  return name === undefined ? undefined : loop.modules.load(name);
};
process._debugProcess = () => {};
process._debugEnd = () => {};
process._startProfilerIdleNotifier = () => {};
process._stopProfilerIdleNotifier = () => {};

// the standard streams, each made when it's first used

function dummyDestroy(error, callback) {
  callback(error);
  this._undestroy();
  if (!this._writableState.emitClose) {
    process.nextTick(() => this.emit("close"));
  }
}

// without node:stream there is only this
function plainStream(fd) {
  return {
    fd,
    writable: true,
    isTTY: kindOf(fd) === "TTY" || undefined,
    write(chunk, encoding, callback) {
      if (typeof encoding === "function") callback = encoding;
      if (typeof chunk !== "string") {
        throw new codes.ERR_INVALID_ARG_TYPE(
          "chunk",
          ["string", "Buffer", "TypedArray", "DataView"],
          chunk,
        );
      }
      let error = null;
      try {
        native.write(fd, chunk);
      } catch (thrown) {
        if (typeof thrown !== "string") throw thrown;
        error = lost("write", thrown);
      }
      if (typeof callback === "function") {
        nextTick(callback, error);
      } else if (error !== null) {
        throw error;
      }
      return true;
    },
  };
}

function fileOutput(fd) {
  const { Writable } = require("node:stream");
  return new Writable({
    decodeStrings: false,
    autoDestroy: true,
    write(chunk, encoding, callback) {
      if (typeof chunk === "string" && encoding !== "utf8" && encoding !== "utf-8") {
        chunk = require("node:buffer").Buffer.from(chunk, encoding);
      }
      try {
        native.write(fd, chunk);
      } catch (thrown) {
        callback(lost("write", thrown));
        return;
      }
      callback();
    },
  });
}

const { kindOf } = native;
const isPipe = (kind) => kind === "PIPE" || kind === "TCP";

function outputStream(fd) {
  if (optional("node:stream") === undefined) return plainStream(fd);
  const kind = kindOf(fd);
  let out;
  if (kind === "TTY" && optional("node:tty") !== undefined) {
    const { WriteStream } = require("node:tty");
    out = new WriteStream(fd);
    out._type = "tty";
    process.on("SIGWINCH", () => out._refreshSize());
  } else if (isPipe(kind) && optional("node:net") !== undefined) {
    const { Socket } = require("node:net");
    out = new Socket({ fd, readable: false, writable: true });
    out._type = "pipe";
  } else {
    out = fileOutput(fd);
    out._type = "fs";
  }
  out.fd = fd;
  out._isStdio = true;
  out.destroySoon = out.destroy;
  out._destroy = dummyDestroy;
  return out;
}

function inputStream() {
  const kind = kindOf(0);
  let input;
  if (kind === "TTY" && optional("node:tty") !== undefined) {
    const { ReadStream } = require("node:tty");
    input = new ReadStream(0);
  } else if (isPipe(kind) && optional("node:net") !== undefined) {
    const { Socket } = require("node:net");
    input = new Socket({ fd: 0, readable: true, writable: false, manualStart: true });
    // so that nothing can end it
    input._writableState.ended = true;
  } else if (kind !== "UNKNOWN" && optional("node:fs") !== undefined) {
    const { ReadStream } = require("node:fs");
    input = new ReadStream(null, { fd: 0, autoClose: false });
  } else {
    const { Readable } = require("node:stream");
    input = new Readable({ read() {} });
    input.push(null);
  }
  input.fd = 0;
  const stopReading = () => {
    input._handle.reading = false;
    input._readableState.reading = false;
    input._handle.readStop();
  };
  // it starts out paused
  if (input._handle?.readStop) stopReading();
  // once paused it lets the program end
  input.on("pause", () => {
    process.nextTick(() => {
      if (input._handle?.reading && !input.readableFlowing) stopReading();
    });
  });
  return input;
}

const streams = {
  stdout: () => outputStream(1),
  stdin: inputStream,
  stderr: () => outputStream(2),
};
// another thread's go through the thread that started it
let threadStreams;
function streamOfThread(name) {
  if (threadStreams === undefined) {
    const io = loop.modules.load("node:worker_threads") && internal.find("internal/worker/io");
    threadStreams = io.createWorkerStdio();
    process.on("exit", () => {
      threadStreams.stdout[io.kStdioWantsMoreDataCallback]();
      threadStreams.stderr[io.kStdioWantsMoreDataCallback]();
    });
  }
  return threadStreams[name];
}
for (const name of Object.keys(streams)) {
  let stream;
  Object.defineProperty(process, name, {
    get: () => (stream ??= isMainThread ? streams[name]() : streamOfThread(name)),
    enumerable: true,
    configurable: true,
  });
}

process.abort = function abort() {
  native.exit(134);
};
process.umask = function (mask) {
  const old = umask;
  if (mask !== undefined) umask = validators().parseFileMode(mask, "mask") & 0o777;
  return old;
};
process.chdir = function chdir(path) {
  validators().validateString(path, "directory");
  processMethods.chdir(path);
};
process.cwd = () => processMethods.cwd();

const setter = (syscall, type) =>
  ({
    [syscall](id) {
      if (typeof id === "number") {
        validators().validateUint32(id, "id");
      } else if (typeof id !== "string") {
        throw new codes.ERR_INVALID_ARG_TYPE("id", ["number", "string"], id);
      } else {
        throw new codes.ERR_UNKNOWN_CREDENTIAL(type, id);
      }
      if (id !== given.uid && id !== given.gid) throw lost(syscall, "EPERM");
    },
  })[syscall];
process.setegid = setter("setegid", "Group");
process.seteuid = setter("seteuid", "User");
process.setgid = setter("setgid", "Group");
process.setuid = setter("setuid", "User");
process.initgroups = function initgroups(user, extraGroup) {
  for (const [id, name] of [[user, "user"], [extraGroup, "extraGroup"]]) {
    if (typeof id === "number") validators().validateUint32(id, name);
    else if (typeof id !== "string") {
      throw new codes.ERR_INVALID_ARG_TYPE(name, ["number", "string"], id);
    }
  }
  if (typeof extraGroup === "string") {
    throw new codes.ERR_UNKNOWN_CREDENTIAL("Group", extraGroup);
  }
};
process.setgroups = function setgroups(groups) {
  validators().validateArray(groups, "groups");
  groups.forEach((id, i) => {
    if (typeof id === "number") validators().validateUint32(id, `groups[${i}]`);
    else if (typeof id !== "string") {
      throw new codes.ERR_INVALID_ARG_TYPE(`groups[${i}]`, ["number", "string"], id);
    } else throw new codes.ERR_UNKNOWN_CREDENTIAL("Group", id);
  });
};

// a listener for a signal keeps it from ending the program. Only the first thread
// gets any
for (const [event, name] of isMainThread ? [
  ["newListener", "startListeningIfSignal"],
  ["removeListener", "stopListeningIfSignal"],
] : []) {
  process.on(event, (type) => {
    if (typeof type !== "string" || !type.startsWith("SIG")) return;
    if (!loop.modules.has("spark:handles")) return;
    loop.modules.load("spark:handles");
    load("internal/process/signal")[name](type);
  });
}

function unavailable(name) {
  function unavailableInWorker() {
    throw new codes.ERR_WORKER_UNSUPPORTED_OPERATION(name);
  }
  unavailableInWorker.disabled = true;
  return unavailableInWorker;
}

// what's the whole program's isn't for its other threads to change
if (!isMainThread) {
  for (const name of [
    "abort", "chdir", "initgroups", "setgroups", "setegid", "seteuid", "setgid", "setuid",
  ]) {
    process[name] = unavailable(`process.${name}()`);
  }
  const { umask } = process;
  process.umask = (mask) => {
    if (mask === undefined) return umask();
    throw new codes.ERR_WORKER_UNSUPPORTED_OPERATION("Setting process.umask()");
  };
  delete process._debugProcess;
  delete process._debugEnd;
  delete process._startProfilerIdleNotifier;
  delete process._stopProfilerIdleNotifier;
  // the program that started this one talks to the first thread
  if (process.env.NODE_CHANNEL_FD) {
    for (const name of ["channel", "connected"]) {
      Object.defineProperty(process, name, {
        enumerable: false,
        get: unavailable(`process.${name}`),
      });
    }
    process.send = unavailable("process.send()");
    process.disconnect = unavailable("process.disconnect()");
  }
}

process.binding = function binding(name) {
  return internal.internalBinding(String(name));
};
process._linkedBinding = process.binding;

const { getOptionValue } = internal.find("internal/options");
process.title = getOptionValue("--title") || "node";
const stackTraceLimit = getOptionValue("--stack-trace-limit");
if (stackTraceLimit !== Error.stackTraceLimit) Error.stackTraceLimit = stackTraceLimit;
for (const [name, option, enumerable = true] of [
  ["_eval", "--eval"],
  ["_print_eval", "--print"],
  ["_syntax_check_only", "--check"],
  ["_forceRepl", "--interactive"],
  ["_preload_modules", "--require"],
  ["noDeprecation", "--no-deprecation"],
  ["noProcessWarnings", "--no-warnings"],
  ["traceProcessWarnings", "--trace-warnings"],
  ["throwDeprecation", "--throw-deprecation"],
  ["profProcess", "--prof-process"],
  ["traceDeprecation", "--trace-deprecation"],
  ["_breakFirstLine", "--inspect-brk", false],
  ["_breakNodeFirstLine", "--inspect-brk-node", false],
]) {
  const value = getOptionValue(option);
  if (value) Object.defineProperty(process, name, { configurable: true, enumerable, value });
}

if (process.env.NODE_NO_WARNINGS !== "1" && getOptionValue("--warnings")) {
  process.on("warning", (warning) => load("internal/process/warning").onWarning(warning));
}
