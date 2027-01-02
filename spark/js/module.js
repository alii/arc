"use strict";

// node's own commonjs loader, lib/internal/modules/cjs/loader.js, and the
// files it's made of. The bindings below read package.json files and compile
// source for it

const loop = require("spark:loop");
const wraps = require("spark:module_wrap");
const internal = require("spark:internal");
const fs = require("node:fs");
const path = require("node:path");
const process = require("node:process");
const { fileURLToPath, pathToFileURL } = require("node:url");
const { codes } = internal.load("internal/errors");
const { getOptionValue } = internal.find("internal/options");

const { ModuleWrap } = wraps.binding;

const exposed = () => getOptionValue("--expose-internals");

// modules that only load with their node: prefix
const schemeOnly = new Set([
  "bench", "dtls", "ffi", "quic", "sea", "sqlite", "test", "test/reporters",
  "vfs",
]);

const bare = (name) => (name.startsWith("node:") ? name.slice(5) : name);

// node's own files are only in here once a test has asked for one
class BuiltinModules extends Map {
  get(id) {
    const known = super.get(id);
    if (known !== undefined || !id.startsWith("internal/")) return known;
    const exports = internalModule(id);
    if (exports === undefined) return undefined;
    const found = new BuiltinModule(id);
    Object.defineProperty(found, "exports", { value: exports });
    found.compileForPublicLoader = () => exports;
    return found;
  }
}

class BuiltinModule {
  static map = new BuiltinModules(
    loop.modules
      .names()
      .filter((name) => name.startsWith("node:"))
      .map((name) => [bare(name), new BuiltinModule(bare(name))]),
  );
  constructor(id) {
    this.id = id;
    this.filename = `${id}.js`;
    this.loaded = false;
    this.canBeRequiredByUsers = true;
  }
  static exists(id) {
    return id.startsWith("internal/") || BuiltinModule.map.has(id);
  }
  static canBeRequiredByUsers(id) {
    if (BuiltinModule.map.has(id)) return true;
    return id.startsWith("internal/") && exposed() && internalModule(id) !== undefined;
  }
  static canBeRequiredWithoutScheme(id) {
    return !schemeOnly.has(id) && BuiltinModule.canBeRequiredByUsers(id);
  }
  static normalizeRequirableId(id) {
    if (id.startsWith("node:")) {
      const name = id.slice(5);
      if (BuiltinModule.canBeRequiredByUsers(name)) return name;
    } else if (BuiltinModule.canBeRequiredWithoutScheme(id)) {
      return id;
    }
    return undefined;
  }
  static isBuiltin(id) {
    return (
      BuiltinModule.canBeRequiredWithoutScheme(id) ||
      (typeof id === "string" &&
        id.startsWith("node:") &&
        BuiltinModule.canBeRequiredByUsers(id.slice(5)))
    );
  }
  static getSchemeOnlyModuleNames() {
    return [...schemeOnly];
  }
  static getAllBuiltinModuleIds() {
    return [...BuiltinModule.map.keys()]
      .map((id) => (schemeOnly.has(id) ? `node:${id}` : id))
      .sort();
  }
  static getCanBeRequiredByUsersWithoutSchemeList() {
    return [...BuiltinModule.map.keys()].filter((id) => !schemeOnly.has(id));
  }
  compileForPublicLoader() {
    this.loaded = true;
    return loop.modules.load(`node:${this.id}`);
  }
  get exports() {
    return this.compileForPublicLoader();
  }
  // the module that `import` gets, which has a copy of each export
  getESMFacade() {
    if (this.module !== undefined) return this.module;
    this.exportKeys = Object.keys(this.exports).filter((key) => key !== "default");
    const builtin = this;
    this.module = new ModuleWrap(`node:${this.id}`, undefined, [...this.exportKeys, "default"], function () {
      builtin.syncExports();
      this.setExport("default", builtin.exports);
    });
    this.module.instantiate();
    this.module.evaluate(-1, false);
    return this.module;
  }
  syncExports() {
    if (this.module === undefined) return;
    const { exports } = this;
    for (const key of this.exportKeys) {
      this.module.setExport(key, Object.hasOwn(exports, key) ? exports[key] : undefined);
    }
  }
}

let testBinding;
function makeTestBinding() {
  process.emitWarning(
    "These APIs are for internal testing only. Do not use them.",
    "internal/test/binding",
  );
  return {
    internalBinding: internal.internalBinding,
    primordials: internal.primordials,
    filterOwnProperties: (source, keys) =>
      Object.fromEntries(
        keys.filter((key) => Object.hasOwn(source, key)).map((key) => [key, source[key]]),
      ),
  };
}

// what node's --expose-internals lets a test require
function internalModule(id) {
  if (id === "internal/test/binding") return (testBinding ??= makeTestBinding());
  for (const [port, prefixes] of Object.entries(homes)) {
    if (prefixes.some((prefix) => id.startsWith(prefix)) && loop.modules.find(port)) {
      loop.modules.load(port);
    }
  }
  try {
    return internal.find(id);
  } catch (error) {
    if (String(error?.message).startsWith("no module ")) return undefined;
    throw error;
  }
}

// the module whose port holds each family of node's internal files
const homes = {
  "node:assert": ["internal/assert"],
  "node:buffer": ["internal/buffer"],
  "node:child_process": ["internal/child_process", "internal/socket"],
  "node:console": ["internal/console", "internal/cli_table"],
  "node:crypto": ["internal/crypto"],
  "node:dns": ["internal/dns"],
  "node:events": ["internal/events"],
  "node:fs": ["internal/fs"],
  "node:http": ["internal/http", "_http"],
  "node:net": ["internal/net", "internal/blocklist", "internal/socketaddress", "internal/js_stream_socket"],
  "node:perf_hooks": ["internal/perf", "internal/histogram"],
  "node:querystring": ["internal/querystring"],
  "node:readline": ["internal/readline"],
  "node:stream": ["internal/streams"],
  "node:stream/web": ["internal/webstreams"],
  "node:test": ["internal/test_runner", "internal/error_serdes", "internal/watch_mode"],
  "node:timers": ["internal/timers", "internal/linkedlist", "internal/priority_queue"],
  "node:url": ["internal/url"],
  "node:util": [
    "internal/util", "internal/mime", "internal/encoding", "internal/error",
  ],
  "node:v8": ["internal/heap_utils", "internal/v8"],
  "node:vm": ["internal/vm"],
  "node:worker_threads": ["internal/worker"],
};

internal.addLoader(
  (id) => {
    throw new Error("no module " + id + " here");
  },
  (id) => {
    if (id !== "internal/bootstrap/realm") throw new Error("no module " + id + " here");
    return { BuiltinModule, internalBinding: internal.internalBinding };
  },
);

// the parts of a package.json the loader reads, in the order node's native
// side gives them
function readPackage(file, specifier, base) {
  let text;
  try {
    text = fs.readFileSync(file, "utf8");
  } catch {
    return undefined;
  }
  let parsed;
  try {
    parsed = JSON.parse(text.charCodeAt(0) === 0xfeff ? text.slice(1) : text);
    if (typeof parsed !== "object" || parsed === null) throw new Error("");
  } catch (error) {
    throw new codes.ERR_INVALID_PACKAGE_CONFIG(
      file,
      base === undefined
        ? undefined
        : specifier === undefined
          ? base
          : `"${specifier}" from ${base.startsWith("file:") ? fileURLToPath(base) : base}`,
      error.message || undefined,
    );
  }
  const text_ = (value) => (typeof value === "string" ? value : undefined);
  const either = (value) =>
    typeof value === "object" && value !== null ? JSON.stringify(value) : null;
  return [
    text_(parsed.name),
    text_(parsed.main),
    parsed.type === "module" || parsed.type === "commonjs" ? parsed.type : "none",
    either(parsed.imports),
    typeof parsed.exports === "string" ? parsed.exports : either(parsed.exports),
    file,
  ];
}

function nearestPackage(file) {
  let directory = path.dirname(file);
  // node doesn't look in the root folder
  while (path.dirname(directory) !== directory) {
    // a package in node_modules doesn't take after the one it's installed in
    if (path.basename(directory) === "node_modules") return undefined;
    const found = readPackage(path.join(directory, "package.json"));
    if (found !== undefined) return found;
    directory = path.dirname(directory);
  }
  return undefined;
}

function packageScope(resolved) {
  let url = new URL("./package.json", resolved);
  for (;;) {
    if (url.pathname.endsWith("/node_modules/package.json")) break;
    const file = fileURLToPath(url);
    const found = readPackage(file);
    if (found !== undefined) return found;
    const last = url;
    url = new URL("../package.json", url);
    if (url.pathname === last.pathname) break;
  }
  return fileURLToPath(url);
}

internal.addBinding("modules", () => ({
  readPackageJSON: (file, isESM, base, specifier) => readPackage(file, specifier, base),
  getNearestParentPackageJSON: nearestPackage,
  getNearestParentPackageJSONType: (file) => nearestPackage(file)?.[2] ?? "none",
  getPackageScopeConfig: packageScope,
  getPackageType(url) {
    const scope = packageScope(url);
    return typeof scope === "string" || scope[2] === "none" ? undefined : scope[2];
  },
  enableCompileCache: () => [3],
  getCompileCacheDir: () => undefined,
  flushCompileCache() {},
  compileCacheStatus: ["FAILED", "ENABLED", "ALREADY_ENABLED", "DISABLED"],
  cachedCodeTypes: { kStrippedTypeScript: 0, kTransformedTypeScript: 1, kTransformedTypeScriptWithSourceMaps: 2 },
  getCompileCacheEntry() {},
}));

const compiler = {
  containsModuleSyntax(source) {
    return !native.isFunctionBody(source, parameters) && native.isModule(source);
  },
  compileFunctionForCJSLoader(source, filename, isSeaMain, detectModule) {
    let compiled;
    try {
      compiled = wraps.compileFunction(source, filename, parameters);
    } catch (error) {
      if (native.isModule(source)) {
        if (detectModule) return { canParseAsESM: true, function: undefined, sourceMapURL: undefined };
        internal.find("internal/process/warning").emitWarningSync(
          `Failed to load the ES module: ${filename}. Make sure to set "type": "module" ` +
            "in the nearest package.json file or use the .mjs extension.",
        );
      }
      wraps.decorate(error);
      throw error;
    }
    return {
      canParseAsESM: false,
      cachedDataRejected: false,
      sourceMapURL: undefined,
      function: compiled,
    };
  },
};

// what a CommonJS file is given, joined the way natives take a list
const parameters = "exports\0require\0module\0__filename\0__dirname\0";

internal.addBinding("contextify", () => ({ ...compiler }));
internal.addBinding("credentials", () => ({
  safeGetenv: (name) => process.env[name],
  implementsPosixCredentials: true,
}));
internal.addBinding("url", () => ({
  canParse: (input, base) => URL.canParse(input, base),
}));
internal.addBinding("module_wrap", () => wraps.binding);
internal.addBinding("cjs_lexer", () => ({
  parse(source) {
    try {
      const { exports: names, reexports } = require("spark:cjs_lexer").parse(source ?? "");
      return [new Set(names), reexports];
    } catch {
      // it's an es module, or not javascript at all
      return [new Set(), []];
    }
  },
}));
wraps.setDefaultId(internal.internalBinding("symbols").vm_dynamic_import_default_internal);
internal.addBinding("wasm_web_api", () => ({}));

const load = internal.port(require, {
  "internal/modules/cjs/loader": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayIsArray,
      ArrayPrototypeFilter,
      ArrayPrototypeIncludes,
      ArrayPrototypeIndexOf,
      ArrayPrototypeJoin,
      ArrayPrototypeMap,
      ArrayPrototypePush,
      ArrayPrototypePushApply,
      ArrayPrototypeSlice,
      ArrayPrototypeSplice,
      ArrayPrototypeUnshift,
      ArrayPrototypeUnshiftApply,
      Boolean,
      Error,
      FunctionPrototypeCall,
      JSONParse,
      ObjectDefineProperty,
      ObjectFreeze,
      ObjectGetOwnPropertyDescriptor,
      ObjectGetPrototypeOf,
      ObjectHasOwn,
      ObjectKeys,
      ObjectPrototype,
      ObjectPrototypeHasOwnProperty,
      ObjectSetPrototypeOf,
      Proxy,
      ReflectSet,
      RegExpPrototypeExec,
      SafeMap,
      SafeSet,
      String,
      StringPrototypeCharAt,
      StringPrototypeCharCodeAt,
      StringPrototypeEndsWith,
      StringPrototypeIndexOf,
      StringPrototypeRepeat,
      StringPrototypeSlice,
      StringPrototypeSplit,
      StringPrototypeStartsWith,
      Symbol,
    } = primordials;
    const {
      privateSymbols: {
        module_source_private_symbol,
        module_export_names_private_symbol,
        module_circular_visited_private_symbol,
        module_export_private_symbol,
        module_first_parent_private_symbol,
        module_last_parent_private_symbol,
      },
      isInsideNodeModules,
    } = internalBinding('util');

    const { kEvaluated, createRequiredModuleFacade } = internalBinding('module_wrap');

    const kModuleSource = module_source_private_symbol;

    const kModuleExportNames = module_export_names_private_symbol;

    const kModuleCircularVisited = module_circular_visited_private_symbol;

    const kModuleExport = module_export_private_symbol;

    const kFirstModuleParent = module_first_parent_private_symbol;

    const kLastModuleParent = module_last_parent_private_symbol;

    const kIsMainSymbol = Symbol('kIsMainSymbol');
    const kIsCachedByESMLoader = Symbol('kIsCachedByESMLoader');
    const kRequiredModuleSymbol = Symbol('kRequiredModuleSymbol');
    const kIsExecuting = Symbol('kIsExecuting');

    const kURL = Symbol('kURL');
    const kFormat = Symbol('kFormat');

    module.exports = {
      purgeModuleCachesForPrefix,
      kModuleSource,
      kModuleExport,
      kModuleExportNames,
      kModuleCircularVisited,
      initializeCJS,
      Module,
      findLongestRegisteredExtension,
      resolveForCJSWithHooks,
      loadSourceForCJSWithHooks: loadSource,
      populateCJSExportsFromESM,
      wrapSafe,
      wrapModuleLoad,
      kIsMainSymbol,
      kIsCachedByESMLoader,
      kRequiredModuleSymbol,
      kIsExecuting,
    };

    const { BuiltinModule } = require('internal/bootstrap/realm');
    const {
      maybeCacheSourceMap,
    } = require('internal/source_map/source_map_cache');
    const { pathToFileURL, fileURLToPath, isURL, URL } = require('internal/url');
    const {
      pendingDeprecate,
      emitExperimentalWarning,
      kEmptyObject,
      setOwnProperty,
      getLazy,
      isWindows,
      isUnderNodeModules,
    } = require('internal/util');
    const {
      makeContextifyScript,
      runScriptInThisContext,
    } = require('internal/vm');
    const {
      containsModuleSyntax,
      compileFunctionForCJSLoader,
    } = internalBinding('contextify');

    const assert = require('internal/assert');
    const path = require('path');
    const { safeGetenv } = internalBinding('credentials');
    const {
      cleanForVfsPrefix,
      getCjsConditions,
      getCjsConditionsArray,
      initializeCjsConditions,
      loaderMethods,
      loadBuiltinModule,
      makeRequireFunction,
      setHasStartedUserCJSExecution,
      stripBOM,
      getRequireStack,
    } = require('internal/modules/helpers');
    const {
      convertCJSFilenameToURL,
      convertURLToCJSFilename,
      loadHooks,
      loadWithHooks,
      registerHooks,
      resolveHooks,
      resolveWithHooks,
      validateLoadStrict,
    } = require('internal/modules/customization_hooks');
    const lazyTypeScript = getLazy(() => require('internal/modules/typescript'));
    const packageJsonReader = require('internal/modules/package_json_reader');
    const { getOptionValue, getEmbedderOptions } = require('internal/options');
    const shouldReportRequiredModules = getLazy(() => process.env.WATCH_REPORT_DEPENDENCIES);

    const {
      hasPackageMap,
      packageMapResolve,
    } = require('internal/modules/package_map');

    const {
      vm_dynamic_import_default_internal,
    } = internalBinding('symbols');

    const {
      codes: {
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_ARG_VALUE,
        ERR_INVALID_MODULE_SPECIFIER,
        ERR_REQUIRE_CYCLE_MODULE,
        ERR_REQUIRE_ESM,
        ERR_UNKNOWN_BUILTIN_MODULE,
        ERR_UNKNOWN_MODULE_FORMAT,
      },
      setArrowMessage,
    } = require('internal/errors');
    const { validateString } = require('internal/validators');

    const {
      CHAR_BACKWARD_SLASH,
      CHAR_COLON,
      CHAR_DOT,
      CHAR_FORWARD_SLASH,
    } = require('internal/constants');

    const {
      isProxy,
    } = require('internal/util/types');

    const { debuglog, debugWithTimer } = require('internal/util/debuglog');

    let { startTimer, endTimer } = debugWithTimer('module_timer', (start, end) => {
      startTimer = start;
      endTimer = end;
    });

    const { tracingChannel } = require('diagnostics_channel');
    const onRequire = getLazy(() => tracingChannel('module.require'));

    const relativeResolveCache = new SafeMap();

    let requireDepth = 0;
    let isPreloading = false;
    let statCache = null;

    function wrapModuleLoad(request, parent, isMain, options) {
      const logLabel = `[${parent?.id || ''}] [${request}]`;
      const traceLabel = `require('${request}')`;
      const channel = onRequire();

      startTimer(logLabel, traceLabel);

      try {
        if (channel.hasSubscribers) {
          return onRequire().traceSync(Module._load, {
            __proto__: null,
            parentFilename: parent?.filename,
            id: request,
          }, Module, request, parent, isMain, options);
        }

        return Module._load(request, parent, isMain, options);
      } finally {
        endTimer(logLabel, traceLabel);
      }
    }

    function stat(filename) {

      assert(typeof filename === 'string');

      filename = path.toNamespacedPath(filename);
      if (statCache !== null) {
        const result = statCache.get(filename);
        if (result !== undefined) { return result; }
      }
      const result = loaderMethods.internalModuleStat(filename);
      if (statCache !== null && result >= 0) {

        statCache.set(filename, result);
      }
      return result;
    }

    function purgeModuleCachesForPrefix(mountPoint) {
      cleanForVfsPrefix(Module._cache, mountPoint);

      cleanForVfsPrefix(Module._pathCache, mountPoint, true);
      if (statCache !== null) { cleanForVfsPrefix(statCache, mountPoint); }
    }

    let _stat = stat;
    ObjectDefineProperty(Module, '_stat', {
      __proto__: null,
      get() { return _stat; },
      set(stat) {
        emitExperimentalWarning('Module._stat');
        _stat = stat;
        return true;
      },
      configurable: true,
    });

    function updateChildren(parent, child, scan) {
      const children = parent?.children;
      if (children && !(scan && ArrayPrototypeIncludes(children, child))) {
        ArrayPrototypePush(children, child);
      }
    }

    function reportModuleToWatchMode(filename) {
      if (shouldReportRequiredModules() && process.send) {
        process.send({ 'watch:require': [filename] });
      }
    }

    function reportModuleNotFoundToWatchMode(basePath, extensions) {
      if (shouldReportRequiredModules() && process.send) {
        process.send({ 'watch:require': ArrayPrototypeMap(extensions, (ext) => path.resolve(`${basePath}${ext}`)) });
      }
    }

    function reportModuleToWatchModeFromWorker(filename) {
      if (!shouldReportRequiredModules()) {
        return;
      }
      const { isMainThread } = internalBinding('worker');
      if (isMainThread) {
        return;
      }

      const { parentPort } = require('worker_threads');
      if (!parentPort) {
        return;
      }
      parentPort.postMessage({ 'watch:require': [filename] });
    }

    function Module(id = '', parent) {
      this.id = id;
      this.path = path.dirname(id);
      setOwnProperty(this, 'exports', {});
      this[kFirstModuleParent] = parent;
      this[kLastModuleParent] = parent;
      updateChildren(parent, this, false);
      this.filename = null;
      this.loaded = false;
      this.children = [];
    }

    Module._cache = { __proto__: null };

    Module._pathCache = { __proto__: null };

    Module._extensions = { __proto__: null };

    let modulePaths = [];

    Module.globalPaths = [];

    let patched = false;

    let wrap = function(script) {
      return Module.wrapper[0] + script + Module.wrapper[1];
    };

    const wrapper = [
      '(function (exports, require, module, __filename, __dirname) { ',
      '\n});',
    ];

    let wrapperProxy = new Proxy(wrapper, {
      __proto__: null,

      set(target, property, value, receiver) {
        patched = true;
        return ReflectSet(target, property, value, receiver);
      },

      defineProperty(target, property, descriptor) {
        patched = true;
        return ObjectDefineProperty(target, property, descriptor);
      },
    });

    ObjectDefineProperty(Module, 'wrap', {
      __proto__: null,
      get() {
        return wrap;
      },

      set(value) {
        patched = true;
        wrap = value;
      },
    });

    ObjectDefineProperty(Module, 'wrapper', {
      __proto__: null,
      get() {
        return wrapperProxy;
      },

      set(value) {
        patched = true;
        wrapperProxy = value;
      },
    });

    const isPreloadingDesc = { get() { return isPreloading; } };
    ObjectDefineProperty(Module.prototype, 'isPreloading', isPreloadingDesc);
    ObjectDefineProperty(BuiltinModule.prototype, 'isPreloading', isPreloadingDesc);

    function getModuleParent() {
      return this[kFirstModuleParent];
    }

    function setModuleParent(value) {
      this[kFirstModuleParent] = value;
    }

    let debug = debuglog('module', (fn) => {
      debug = fn;
    });

    ObjectDefineProperty(Module.prototype, 'parent', {
      __proto__: null,
      get: pendingDeprecate(
        getModuleParent,
        'module.parent is deprecated due to accuracy issues. Please use ' +
          'require.main to find program entry point instead.',
        'DEP0144',
      ),
      set: pendingDeprecate(
        setModuleParent,
        'module.parent is deprecated due to accuracy issues. Please use ' +
          'require.main to find program entry point instead.',
        'DEP0144',
      ),
    });
    Module.isBuiltin = BuiltinModule.isBuiltin;

    function initializeCJS() {

      Module.builtinModules = ObjectFreeze(BuiltinModule.getAllBuiltinModuleIds());

      initializeCjsConditions();

      if (!getEmbedderOptions().noGlobalSearchPaths) {
        Module._initPaths();
      }

      Module.runMain =
        require('internal/modules/run_main').executeUserEntryPoint;
    }

    let _readPackage = (requestPath) => packageJsonReader.read(path.resolve(requestPath, 'package.json'));
    ObjectDefineProperty(Module, '_readPackage', {
      __proto__: null,
      get() { return _readPackage; },
      set(readPackage) {
        emitExperimentalWarning('Module._readPackage');
        _readPackage = readPackage;
        return true;
      },
      configurable: true,
    });

    function tryPackage(requestPath, exts, isMain, originalPath) {
      const { main: pkg, pjsonPath } = _readPackage(requestPath);

      if (!pkg) {
        return tryExtensions(path.resolve(requestPath, 'index'), exts, isMain);
      }

      const filename = path.resolve(requestPath, pkg);
      let actual = tryFile(filename, isMain) ||
        tryExtensions(filename, exts, isMain) ||
        tryExtensions(path.resolve(filename, 'index'), exts, isMain);
      if (actual === false) {
        actual = tryExtensions(path.resolve(requestPath, 'index'), exts, isMain);
        if (!actual) {

          const err = new Error(
            `Cannot find module '${filename}'. ` +
            'Please verify that the package.json has a valid "main" entry',
          );
          err.code = 'MODULE_NOT_FOUND';
          err.path = pjsonPath;
          err.requestPath = originalPath;

          throw err;
        } else {
          process.emitWarning(
            `Invalid 'main' field in '${pjsonPath}' of '${pkg}'. ` +
              'Please either fix that or report it to the module author',
            'DeprecationWarning',
            'DEP0128',
          );
        }
      }
      return actual;
    }

    function tryFile(requestPath, isMain) {
      const rc = _stat(requestPath);
      if (rc !== 0) { return; }
      if (getOptionValue(isMain ? '--preserve-symlinks-main' : '--preserve-symlinks')) {
        return path.resolve(requestPath);
      }
      return loaderMethods.realpathSync(requestPath);
    }

    function tryExtensions(basePath, exts, isMain) {
      for (let i = 0; i < exts.length; i++) {
        const filename = tryFile(basePath + exts[i], isMain);

        if (filename) {
          return filename;
        }
      }
      return false;
    }

    function findLongestRegisteredExtension(filename) {
      const name = path.basename(filename);
      let currentExtension;
      let index;
      let startIndex = 0;
      while ((index = StringPrototypeIndexOf(name, '.', startIndex)) !== -1) {
        startIndex = index + 1;
        if (index === 0) { continue; }
        currentExtension = StringPrototypeSlice(name, index);
        if (Module._extensions[currentExtension]) { return currentExtension; }
      }
      return '.js';
    }

    function trySelfParentPath(parent) {
      if (!parent) { return false; }

      if (parent.filename) {
        return parent.filename;
      } else if (parent.id === '<repl>' || parent.id === 'internal/preload') {
        try {
          return process.cwd() + path.sep;
        } catch {
          return false;
        }
      }
    }

    function trySelf(parentPath, request, conditions) {
      if (!parentPath) { return false; }

      const pkg = packageJsonReader.getNearestParentPackageJSON(parentPath);
      if (pkg?.data.exports === undefined || pkg.data.name === undefined) {
        return false;
      }

      let expansion;
      if (request === pkg.data.name) {
        expansion = '.';
      } else if (StringPrototypeStartsWith(request, `${pkg.data.name}/`)) {
        expansion = '.' + StringPrototypeSlice(request, pkg.data.name.length);
      } else {
        return false;
      }

      return resolveExpansion(expansion, pkg.path, pkg.data, parentPath, conditions);
    }

    function tryPackageMapResolveCJS(request, parent, conditions) {
      if (!hasPackageMap()) { return undefined; }

      const parentPath = trySelfParentPath(parent);
      if (!parentPath) { return undefined; }

      const mapped = packageMapResolve(request, parentPath);
      if (mapped === undefined) {
        const requireStack = getRequireStack(parent);
        const message = getRequireStackMessage(request, requireStack);

        const err = new Error(message);
        setOwnProperty(err, 'code', 'MODULE_NOT_FOUND');
        setOwnProperty(err, 'requireStack', requireStack);
        throw err;
      }

      const { packagePath, subpath } = mapped;

      const packageJSONPath = path.resolve(packagePath, 'package.json');
      const pkg = packageJsonReader.read(packageJSONPath);
      if (pkg.exports !== undefined) {
        return resolveExpansion(subpath, packageJSONPath, pkg, parentPath, conditions);
      }

      return Module._findPath(subpath, [packagePath], false, conditions);
    }

    function resolveExpansion(expansion, pkgJsonPath, pkgData, parentPath, conditions) {
      const pkgPath = path.dirname(pkgJsonPath);
      try {
        const { packageExportsResolve } = require('internal/modules/esm/resolve');
        return finalizeEsmResolution(packageExportsResolve(
          pathToFileURL(pkgJsonPath), expansion, pkgData,
          pathToFileURL(parentPath), conditions), parentPath, pkgPath);
      } catch (e) {
        if (e.code === 'ERR_MODULE_NOT_FOUND') {
          throw createEsmNotFoundErr(expansion, pkgPath);
        }
        throw e;
      }
    }

    const EXPORTS_PATTERN = /^((?:@[^/\\%]+\/)?[^./\\%][^/\\%]*)(\/.*)?$/;

    function resolveExports(nmPath, request, conditions) {

      const { 1: name, 2: expansion = '' } =
        RegExpPrototypeExec(EXPORTS_PATTERN, request) || kEmptyObject;
      if (!name) { return; }
      const pkgPath = path.resolve(nmPath, name);
      const pkg = _readPackage(pkgPath);
      if (pkg.exists && pkg.exports != null) {
        try {
          const { packageExportsResolve } = require('internal/modules/esm/resolve');
          return finalizeEsmResolution(packageExportsResolve(
            pathToFileURL(pkgPath + '/package.json'), '.' + expansion, pkg, null,
            conditions), null, pkgPath);
        } catch (e) {
          if (e.code === 'ERR_MODULE_NOT_FOUND') {
            throw createEsmNotFoundErr(request, pkgPath + '/package.json');
          }
          throw e;
        }
      }
    }

    Module._findPath = function(request, paths, isMain, conditions = getCjsConditions()) {
      const absoluteRequest = path.isAbsolute(request);
      if (absoluteRequest) {
        paths = [''];
      } else if (!paths || paths.length === 0) {
        return false;
      }

      const cacheKey = request + '\x00' + ArrayPrototypeJoin(paths, '\x00');
      const entry = Module._pathCache[cacheKey];
      if (entry) {
        return entry;
      }

      let exts;
      const trailingSlash = request.length > 0 &&
        (StringPrototypeCharCodeAt(request, request.length - 1) === CHAR_FORWARD_SLASH || (
          StringPrototypeCharCodeAt(request, request.length - 1) === CHAR_DOT &&
          (
            request.length === 1 ||
            StringPrototypeCharCodeAt(request, request.length - 2) === CHAR_FORWARD_SLASH ||
            (StringPrototypeCharCodeAt(request, request.length - 2) === CHAR_DOT && (
              request.length === 2 ||
              StringPrototypeCharCodeAt(request, request.length - 3) === CHAR_FORWARD_SLASH
            ))
          )
        ));

      let insidePath = true;
      if (isRelative(request)) {
        const normalizedRequest = path.normalize(request);
        if (StringPrototypeStartsWith(normalizedRequest, '..')) {
          insidePath = false;
        }
      }

      for (let i = 0; i < paths.length; i++) {

        const curPath = paths[i];
        if (typeof curPath !== 'string') {
          throw new ERR_INVALID_ARG_TYPE('paths', 'array of strings', paths);
        }
        if (insidePath && curPath && _stat(curPath) < 1) {
          continue;
        }

        if (!absoluteRequest) {
          const exportsResolved = resolveExports(curPath, request, conditions);
          if (exportsResolved) {
            return exportsResolved;
          }
        }

        const basePath = path.resolve(curPath, request);
        let filename;

        const rc = _stat(basePath);
        if (!trailingSlash) {
          if (rc === 0) {
            if (!isMain) {
              if (getOptionValue('--preserve-symlinks')) {
                filename = path.resolve(basePath);
              } else {
                filename = loaderMethods.realpathSync(basePath);
              }
            } else if (getOptionValue('--preserve-symlinks-main')) {

              filename = path.resolve(basePath);
            } else {
              filename = loaderMethods.realpathSync(basePath);
            }
          }

          if (!filename) {

            if (exts === undefined) {
              exts = ObjectKeys(Module._extensions);
            }
            filename = tryExtensions(basePath, exts, isMain);
          }
        }

        if (!filename && rc === 1) {

          if (exts === undefined) {
            exts = ObjectKeys(Module._extensions);
          }
          filename = tryPackage(basePath, exts, isMain, request);
        }

        if (filename) {
          Module._pathCache[cacheKey] = filename;
          return filename;
        }

        const extensions = [''];
        if (exts !== undefined) {
          ArrayPrototypePushApply(extensions, exts);
        }
        reportModuleNotFoundToWatchMode(basePath, extensions);
      }

      return false;
    };

    const nmChars = [ 115, 101, 108, 117, 100, 111, 109, 95, 101, 100, 111, 110 ];
    const nmLen = nmChars.length;
    if (isWindows) {

      Module._nodeModulePaths = function(from) {

        from = path.resolve(from);

        if (StringPrototypeCharCodeAt(from, from.length - 1) ===
              CHAR_BACKWARD_SLASH &&
            StringPrototypeCharCodeAt(from, from.length - 2) === CHAR_COLON) {
          return [from + 'node_modules'];
        }

        const resolutionRoot = loaderMethods.getResolutionRoot(from);
        const stopLen = resolutionRoot === undefined ? -1 : resolutionRoot.length;

        const paths = [];
        for (let i = from.length - 1, p = 0, last = from.length; i >= 0; --i) {
          const code = StringPrototypeCharCodeAt(from, i);

          if (code === CHAR_BACKWARD_SLASH ||
              code === CHAR_FORWARD_SLASH ||
              code === CHAR_COLON) {
            if (p !== nmLen) {
              ArrayPrototypePush(
                paths,
                StringPrototypeSlice(from, 0, last) + '\\node_modules',
              );
            }
            if (last === stopLen) {
              return paths;
            }
            last = i;
            p = 0;
          } else if (p !== -1) {
            if (nmChars[p] === code) {
              ++p;
            } else {
              p = -1;
            }
          }
        }

        return paths;
      };
    } else {

      Module._nodeModulePaths = function(from) {

        from = path.resolve(from);

        if (from === '/') {
          return ['/node_modules'];
        }

        const resolutionRoot = loaderMethods.getResolutionRoot(from);
        const stopLen = resolutionRoot === undefined ? -1 : resolutionRoot.length;

        const paths = [];
        for (let i = from.length - 1, p = 0, last = from.length; i >= 0; --i) {
          const code = StringPrototypeCharCodeAt(from, i);
          if (code === CHAR_FORWARD_SLASH) {
            if (p !== nmLen) {
              ArrayPrototypePush(
                paths,
                StringPrototypeSlice(from, 0, last) + '/node_modules',
              );
            }
            if (last === stopLen) {
              return paths;
            }
            last = i;
            p = 0;
          } else if (p !== -1) {
            if (nmChars[p] === code) {
              ++p;
            } else {
              p = -1;
            }
          }
        }

        ArrayPrototypePush(paths, '/node_modules');

        return paths;
      };
    }

    Module._resolveLookupPaths = function(request, parent) {
      if (BuiltinModule.normalizeRequirableId(request)) {
        debug('looking for %j in []', request);
        return null;
      }

      if (StringPrototypeCharAt(request, 0) !== '.' ||
          (request.length > 1 &&
          StringPrototypeCharAt(request, 1) !== '.' &&
          StringPrototypeCharAt(request, 1) !== '/' &&
          (!isWindows || StringPrototypeCharAt(request, 1) !== '\\'))) {

        let paths;
        if (parent?.paths?.length) {
          paths = ArrayPrototypeSlice(modulePaths);
          ArrayPrototypeUnshiftApply(paths, parent.paths);
        } else {
          paths = modulePaths;
        }

        debug('looking for %j in %j', request, paths);
        return paths.length > 0 ? paths : null;
      }

      if (!parent || !parent.id || !parent.filename) {

        const mainPaths = ['.'];

        debug('looking for %j in %j', request, mainPaths);
        return mainPaths;
      }

      debug('RELATIVE: requested: %s from parent.id %s', request, parent.id);

      const parentDir = [path.dirname(parent.filename)];
      debug('looking for %j', parentDir);
      return parentDir;
    };

    function emitCircularRequireWarning(prop) {
      process.emitWarning(
        `Accessing non-existent property '${String(prop)}' of module exports ` +
        'inside circular dependency',
      );
    }

    const CircularRequirePrototypeWarningProxy = new Proxy({}, {
      __proto__: null,

      get(target, prop) {

        if (prop in target || prop === '__esModule') { return target[prop]; }
        emitCircularRequireWarning(prop);
        return undefined;
      },

      getOwnPropertyDescriptor(target, prop) {
        if (ObjectPrototypeHasOwnProperty(target, prop) || prop === '__esModule') {
          return ObjectGetOwnPropertyDescriptor(target, prop);
        }
        emitCircularRequireWarning(prop);
        return undefined;
      },
    });

    function getExportsForCircularRequire(module) {
      const requiredESM = module[kRequiredModuleSymbol];
      if (requiredESM && requiredESM.getStatus() !== kEvaluated) {
        let message = `Cannot require() ES Module ${module.id} in a cycle.`;
        const parent = module[kLastModuleParent];
        if (parent) {
          message += ` (from ${parent.filename})`;
        }
        throw new ERR_REQUIRE_CYCLE_MODULE(message);
      }

      if (module.exports &&
          !isProxy(module.exports) &&
          ObjectGetPrototypeOf(module.exports) === ObjectPrototype &&

          !module.exports.__esModule) {

        ObjectSetPrototypeOf(
          module.exports, CircularRequirePrototypeWarningProxy);
      }

      return module.exports;
    }

    function wrapResolveFilename(specifier, parent, isMain, options) {
      const filename = Module._resolveFilename(specifier, parent, isMain, options).toString();
      return { __proto__: null, url: undefined, format: undefined, filename };
    }

    function defaultResolveImplForCJSLoading(specifier, parent, isMain, options) {

      let normalized;
      if (StringPrototypeStartsWith(specifier, 'node:')) {
        normalized = BuiltinModule.normalizeRequirableId(specifier);
        if (!normalized) {
          throw new ERR_UNKNOWN_BUILTIN_MODULE(specifier);
        }
        return { __proto__: null, url: specifier, format: 'builtin', filename: normalized };
      }
      return wrapResolveFilename(specifier, parent, isMain, options);
    }

    function resolveForCJSWithHooks(specifier, parent, isMain, internalOptions) {
      const { requireResolveOptions, shouldSkipModuleHooks } = internalOptions;
      const defaultResolveImpl = requireResolveOptions ?
        wrapResolveFilename : defaultResolveImplForCJSLoading;

      if (!resolveHooks.length || shouldSkipModuleHooks) {
        return defaultResolveImpl(specifier, parent, isMain, requireResolveOptions);
      }

      let parentURL;
      if (parent) {
        if (!parent[kURL] && parent.filename) {
          parent[kURL] = convertCJSFilenameToURL(parent.filename);
        }
        parentURL = parent[kURL];
      }

      function defaultResolve(specifier, context) {

        let conditionSet;
        const conditions = context.conditions;
        if (conditions !== undefined && conditions !== getCjsConditionsArray()) {
          if (!ArrayIsArray(conditions)) {
            throw new ERR_INVALID_ARG_VALUE('context.conditions', conditions,
                                            'expected an array');
          }
          conditionSet = new SafeSet(conditions);
        } else {
          conditionSet = getCjsConditions();
        }

        const result = defaultResolveImpl(specifier, parent, isMain, {
          __proto__: null,
          paths: requireResolveOptions?.paths,
          conditions: conditionSet,
        });

        result.url ??= convertCJSFilenameToURL(result.filename);

        return { __proto__: null, url: result.url, format: result.format };
      }

      const resolveResult = resolveWithHooks(specifier, parentURL,  undefined,
                                             getCjsConditionsArray(), defaultResolve);
      const { url, format } = resolveResult;

      const filename = convertURLToCJSFilename(url);
      const result = { __proto__: null, url, format, filename, parentURL };
      debug('resolveForCJSWithHooks', specifier, parent?.id, isMain, shouldSkipModuleHooks, '->', result);
      return result;
    }

    function defaultLoadImpl(filename, format) {
      switch (format) {
        case undefined:
        case null:
        case 'module':
        case 'commonjs':
        case 'json':
        case 'module-typescript':
        case 'commonjs-typescript':
        case 'typescript': {
          return loaderMethods.readFileSync(filename, 'utf8');
        }
        case 'builtin':
          return null;
        default:

          throw new ERR_UNKNOWN_MODULE_FORMAT(format, convertCJSFilenameToURL(filename));
      }
    }

    function getDefaultLoad(url, filename) {
      return function defaultLoad(urlFromHook, context) {

        const isLoadingOriginalModule = (urlFromHook === url);
        const filenameFromHook = isLoadingOriginalModule ? filename : convertURLToCJSFilename(urlFromHook);
        const source = defaultLoadImpl(filenameFromHook, context.format);

        return { source, format: context.format };
      };
    }

    function loadBuiltinWithHooks(id, url, format) {
      let resultFromHook;
      if (loadHooks.length) {
        url ??= `node:${id}`;
        debug('loadBuiltinWithHooks ', loadHooks.length, id, url, format);

        resultFromHook = loadWithHooks(url, format || 'builtin',  undefined,
                                       getCjsConditionsArray(), getDefaultLoad(url, id), validateLoadStrict);
        if (resultFromHook.format && resultFromHook.format !== 'builtin') {
          debug('loadBuiltinWithHooks overriding module', id, url, resultFromHook);

          return { builtinExports: undefined, resultFromHook };
        }
      }

      const mod = loadBuiltinModule(id);
      return { builtinExports: mod.exports, resultFromHook: undefined };
    }

    Module._load = function(request, parent, isMain, internalOptions = kEmptyObject) {
      let parentPath;
      let relResolveCacheByDir;
      if (parent) {
        debug('Module._load REQUEST %s parent: %s', request, parent.id);

        parentPath = parent.path;
        relResolveCacheByDir = relativeResolveCache.get(parentPath);
        const filename = relResolveCacheByDir?.[request];
        if (filename !== undefined) {
          reportModuleToWatchMode(filename);
          reportModuleToWatchModeFromWorker(filename);
          const cachedModule = Module._cache[filename];
          if (cachedModule !== undefined) {
            updateChildren(parent, cachedModule, true);
            if (!cachedModule.loaded) {
              return getExportsForCircularRequire(cachedModule);
            }
            return cachedModule.exports;
          }
          delete relResolveCacheByDir[request];
        }
      }

      const resolveResult = internalOptions.resolved ??
        resolveForCJSWithHooks(request, parent, isMain, internalOptions);
      let { format } = resolveResult;
      const { url, filename } = resolveResult;

      let resultFromLoadHook;

      if (request === url && StringPrototypeStartsWith(request, 'node:')) {
        const normalized = BuiltinModule.normalizeRequirableId(request);
        if (normalized) {
          const { resultFromHook, builtinExports } = loadBuiltinWithHooks(normalized, url, format);
          if (builtinExports) {
            return builtinExports;
          }

          resultFromLoadHook = resultFromHook;
          format = resultFromLoadHook.format;
        }
      }

      let cachedModule;
      if (resultFromLoadHook === undefined) {
        cachedModule = Module._cache[filename];
        debug('Module._load checking cache for', filename, !!cachedModule);
        if (cachedModule !== undefined) {
          updateChildren(parent, cachedModule, true);
          if (cachedModule.loaded) {
            return cachedModule.exports;
          }

          if (!cachedModule[kIsCachedByESMLoader]) {
            return getExportsForCircularRequire(cachedModule);
          }

          if (cachedModule[kModuleCircularVisited]) {
            return getExportsForCircularRequire(cachedModule);
          }

          cachedModule[kModuleCircularVisited] = true;
        }
      }

      if (resultFromLoadHook === undefined && BuiltinModule.canBeRequiredWithoutScheme(filename)) {
        const { resultFromHook, builtinExports } = loadBuiltinWithHooks(filename, url, format);
        if (builtinExports) {
          return builtinExports;
        }

        resultFromLoadHook = resultFromHook;
        format = resultFromLoadHook.format;
      }

      const module = cachedModule || new Module(filename, parent);

      if (!cachedModule) {
        if (isMain) {
          setOwnProperty(process, 'mainModule', module);
          setOwnProperty(module.require, 'main', process.mainModule);
          module.id = '.';
          module[kIsMainSymbol] = true;
        } else {
          module[kIsMainSymbol] = false;
        }
        if (resultFromLoadHook !== undefined) {
          module[kModuleSource] = resultFromLoadHook.source;
        }

        reportModuleToWatchMode(filename);
        reportModuleToWatchModeFromWorker(filename);
        Module._cache[filename] = module;
        module[kIsCachedByESMLoader] = false;

        module[kURL] = url;
        module[kFormat] = format;
      } else {
        module[kLastModuleParent] = parent;
      }

      if (internalOptions.source !== undefined) {
        module[kModuleSource] ??= internalOptions.source;
        module[kURL] ??= url;
        module[kFormat] ??= format;
      }

      if (parent) {

        if (relResolveCacheByDir === undefined) {

          relResolveCacheByDir = { __proto__: null };
          relativeResolveCache.set(parentPath, relResolveCacheByDir);
        }
        relResolveCacheByDir[request] = filename;
      }

      let threw = true;
      try {
        module.load(filename);
        threw = false;
      } finally {
        if (threw) {
          delete Module._cache[filename];
          if (parent !== undefined) {
            if (relResolveCacheByDir !== undefined) {
              delete relResolveCacheByDir[request];
            }
            const children = parent?.children;
            if (ArrayIsArray(children)) {
              const index = ArrayPrototypeIndexOf(children, module);
              if (index !== -1) {
                ArrayPrototypeSplice(children, index, 1);
              }
            }
          }
        } else if (module.exports &&
                   !isProxy(module.exports) &&
                   ObjectGetPrototypeOf(module.exports) ===
                     CircularRequirePrototypeWarningProxy) {
          ObjectSetPrototypeOf(module.exports, ObjectPrototype);
        }
      }

      return module.exports;
    };

    Module._resolveFilename = function(request, parent, isMain, options) {
      if (BuiltinModule.normalizeRequirableId(request)) {
        return request;
      }
      const conditions = (options?.conditions) || getCjsConditions();

      if (!isRelative(request) && !path.isAbsolute(request)) {
        const resolved = tryPackageMapResolveCJS(request, parent, conditions);
        if (resolved !== undefined) {
          return resolved;
        }
      }

      let paths;

      if (typeof options === 'object' && options !== null) {
        if (ArrayIsArray(options.paths)) {
          if (isRelative(request)) {
            paths = options.paths;
          } else {
            const fakeParent = new Module('', null);

            paths = [];

            for (let i = 0; i < options.paths.length; i++) {
              const path = options.paths[i];
              fakeParent.paths = Module._nodeModulePaths(path);
              const lookupPaths = Module._resolveLookupPaths(request, fakeParent);

              for (let j = 0; j < lookupPaths.length; j++) {
                if (!ArrayPrototypeIncludes(paths, lookupPaths[j])) {
                  ArrayPrototypePush(paths, lookupPaths[j]);
                }
              }
            }
          }
        } else if (options.paths === undefined) {
          paths = Module._resolveLookupPaths(request, parent);
        } else {
          throw new ERR_INVALID_ARG_VALUE('options.paths', options.paths);
        }
      } else {
        paths = Module._resolveLookupPaths(request, parent);
      }

      const parentPath = trySelfParentPath(parent);

      if (request[0] === '#' && (parent.filename || parent.id === '<repl>')) {
        const pkg = packageJsonReader.getNearestParentPackageJSON(parentPath);
        if (pkg?.data.imports != null) {
          try {
            const { packageImportsResolve } = require('internal/modules/esm/resolve');
            return finalizeEsmResolution(
              packageImportsResolve(request, pathToFileURL(parentPath), conditions),
              parentPath,
              pkg.path,
            );
          } catch (e) {
            if (e.code === 'ERR_MODULE_NOT_FOUND') {
              throw createEsmNotFoundErr(request);
            }
            throw e;
          }
        }
      }

      const selfResolved = trySelf(parentPath, request, conditions);
      if (selfResolved) {
        const cacheKey = request + '\x00' +
             (paths.length === 1 ? paths[0] : ArrayPrototypeJoin(paths, '\x00'));
        Module._pathCache[cacheKey] = selfResolved;
        return selfResolved;
      }

      const filename = Module._findPath(request, paths, isMain, conditions);
      if (filename) { return filename; }

      const requireStack = getRequireStack(parent);
      const message = getRequireStackMessage(request, requireStack);

      const err = new Error(message);
      setOwnProperty(err, 'code', 'MODULE_NOT_FOUND');
      setOwnProperty(err, 'requireStack', requireStack);

      throw err;
    };

    function getRequireStackMessage(request, requireStack) {
      let message = `Cannot find module '${request}'`;
      if (requireStack.length > 0) {
        message = message + '\nRequire stack:\n- ' +
                  ArrayPrototypeJoin(requireStack, '\n- ');
      }
      return message;
    }

    function finalizeEsmResolution(resolved, parentPath, pkgPath) {
      const { encodedSepRegEx } = require('internal/modules/esm/resolve');
      if (RegExpPrototypeExec(encodedSepRegEx, resolved) !== null) {
        throw new ERR_INVALID_MODULE_SPECIFIER(
          resolved, 'must not include encoded "/" or "\\" characters', parentPath);
      }
      const filename = fileURLToPath(resolved);
      const actual = tryFile(filename);
      if (actual) {
        return actual;
      }
      throw createEsmNotFoundErr(filename, pkgPath);
    }

    function createEsmNotFoundErr(request, path) {

      const err = new Error(`Cannot find module '${request}'`);
      err.code = 'MODULE_NOT_FOUND';
      if (path) {
        err.path = path;
      }

      return err;
    }

    function getExtensionForFormat(format) {
      switch (format) {
        case 'addon':
          return '.node';
        case 'json':
          return '.json';
        default:
          return '.js';
      }
    }

    Module.prototype.load = function(filename) {
      debug('load %j for module %j', filename, this.id);

      assert(!this.loaded);
      this.filename ??= filename;
      this.paths ??= Module._nodeModulePaths(path.dirname(filename));

      let extension;
      if (this[kFormat] !== undefined) {
        extension = getExtensionForFormat(this[kFormat]);
      } else {
        extension = findLongestRegisteredExtension(filename);
      }

      Module._extensions[extension](this, filename);
      this.loaded = true;

      const exports = this.exports;

      this[kModuleExport] = exports;
    };

    Module.prototype.require = function(id) {
      validateString(id, 'id');
      if (id === '') {
        throw new ERR_INVALID_ARG_VALUE('id', id,
                                        'must be a non-empty string');
      }
      requireDepth++;
      try {
        return wrapModuleLoad(id, this,  false);
      } finally {
        requireDepth--;
      }
    };

    let requireModuleWarningMode;

    function loadESMFromCJS(mod, filename, format, source) {
      const cascadedLoader = require('internal/modules/esm/loader').getOrInitializeCascadedLoader();
      const isMain = mod[kIsMainSymbol];
      if (isMain) {
        require('internal/modules/run_main').runEntryPointWithESMLoader((cascadedLoader) => {
          const mainURL = pathToFileURL(filename).href;
          return cascadedLoader.import(mainURL, undefined, { __proto__: null }, undefined, true);
        });

        setOwnProperty(process, 'mainModule', undefined);
      } else {
        const parent = mod[kLastModuleParent];

        requireModuleWarningMode ??= getOptionValue('--trace-require-module');
        if (requireModuleWarningMode) {
          let shouldEmitWarning = false;
          if (requireModuleWarningMode === 'no-node-modules') {

            if (parent) {
              shouldEmitWarning = !isUnderNodeModules(parent.filename);
            } else if (mod[kIsCachedByESMLoader]) {

              shouldEmitWarning = !isInsideNodeModules();
            }
          } else {
            shouldEmitWarning = true;
          }
          if (shouldEmitWarning) {
            let messagePrefix;
            if (parent) {

              let from = parent.filename || parent.id;

              const to = mod.id || mod.filename;
              if (from === 'internal/preload') {
                from = '--require';
              } else if (from === '<repl>') {
                from = 'The REPL';
              } else if (from === '.') {
                from = 'The entry point';
              } else {
                from &&= `CommonJS module ${from}`;
              }
              if (from && to) {
                messagePrefix = `${from} is loading ES Module ${to} using require().\n`;
              }
            }
            emitExperimentalWarning('Support for loading ES Module in require()',
                                    messagePrefix,
                                    undefined,
                                    parent?.require);
            requireModuleWarningMode = true;
          }
        }
        const {
          wrap,
          namespace,
        } = cascadedLoader.importSyncForRequire(mod, filename, source, isMain, parent);

        populateCJSExportsFromESM(mod, wrap, namespace);
      }
    }

    function populateCJSExportsFromESM(mod, wrap, namespace) {

      if (ObjectHasOwn(namespace, 'module.exports')) {
        mod.exports = namespace['module.exports'];
      } else if (!ObjectHasOwn(namespace, 'default') || ObjectHasOwn(namespace, '__esModule')) {
        mod.exports = namespace;
      } else {
        mod.exports = createRequiredModuleFacade(wrap);
      }
    }

    function wrapSafe(filename, content, cjsModuleInstance, format) {
      assert(format !== 'module', 'ESM should be handled in loadESMFromCJS()');
      const hostDefinedOptionId = vm_dynamic_import_default_internal;
      const importModuleDynamically = vm_dynamic_import_default_internal;
      if (patched) {
        const wrapped = Module.wrap(content);
        const script = makeContextifyScript(
          wrapped,
          filename,
          0,
          0,
          undefined,
          false,
          undefined,
          hostDefinedOptionId,
          importModuleDynamically,
        );

        const { sourceMapURL, sourceURL } = script;
        if (sourceMapURL) {
          maybeCacheSourceMap(filename, content, cjsModuleInstance, false, sourceURL, sourceMapURL);
        }

        return {
          __proto__: null,
          function: runScriptInThisContext(script, true, false),
          sourceMapURL,
        };
      }

      let shouldDetectModule = false;
      if (format !== 'commonjs') {
        if (cjsModuleInstance?.[kIsMainSymbol]) {

          shouldDetectModule = getOptionValue('--experimental-detect-module');
        } else {

          shouldDetectModule = getOptionValue('--require-module');
        }
      }
      const result = compileFunctionForCJSLoader(content, filename, false , shouldDetectModule);

      if (result.sourceMapURL) {
        maybeCacheSourceMap(filename, content, cjsModuleInstance, false, result.sourceURL, result.sourceMapURL);
      }

      return result;
    }

    Module.prototype._compile = function(content, filename, format) {
      if (format === 'commonjs-typescript' || format === 'module-typescript' || format === 'typescript') {
        this[kURL] ??= convertCJSFilenameToURL(filename);
        content = lazyTypeScript().stripTypeScriptModuleTypes(content, filename, this[kURL]);
        switch (format) {
          case 'commonjs-typescript': {
            format = 'commonjs';
            break;
          }
          case 'module-typescript': {
            format = 'module';
            break;
          }

          default:
            format = undefined;
            break;
        }
      }

      let compiledWrapper;
      if (format !== 'module') {
        const result = wrapSafe(filename, content, this, format);
        compiledWrapper = result.function;
        if (result.canParseAsESM) {
          format = 'module';
        }
      }

      if (format === 'module') {
        loadESMFromCJS(this, filename, format, content);
        return;
      }

      const dirname = path.dirname(filename);
      const require = makeRequireFunction(this);
      let result;
      const exports = this.exports;
      const thisValue = exports;
      const module = this;
      if (requireDepth === 0) { statCache = new SafeMap(); }
      setHasStartedUserCJSExecution();
      this[kIsExecuting] = true;
      if (this[kIsMainSymbol] && getOptionValue('--inspect-brk')) {
        const { callAndPauseOnStart } = internalBinding('inspector');
        result = callAndPauseOnStart(compiledWrapper, thisValue, exports,
                                     require, module, filename, dirname);
      } else {
        result = FunctionPrototypeCall(compiledWrapper, thisValue, exports, require, module, filename, dirname);
      }
      this[kIsExecuting] = false;
      if (requireDepth === 0) { statCache = null; }
      return result;
    };

    function loadSource(mod, filename, formatFromNode) {
      if (mod[kFormat] === undefined) {
        mod[kFormat] = formatFromNode;
      }

      if (mod[kModuleSource] !== undefined) {
        return { source: mod[kModuleSource], format: mod[kFormat] };
      }

      if (!loadHooks.length) {
        const source = defaultLoadImpl(filename, formatFromNode);
        return { source, format: formatFromNode };
      }

      if (mod[kURL] === undefined) {
        mod[kURL] = convertCJSFilenameToURL(filename);
      }

      const defaultLoad = getDefaultLoad(mod[kURL], filename);
      const loadResult = loadWithHooks(mod[kURL], mod[kFormat],  undefined,
                                       getCjsConditionsArray(), defaultLoad, validateLoadStrict);

      if (loadResult.format !== undefined) {
        mod[kFormat] = loadResult.format;
      }
      mod[kModuleSource] = loadResult.source;
      return { source: mod[kModuleSource], format: mod[kFormat] };
    }

    function reconstructErrorStack(err, parentPath, parentSource) {
      const errLine = StringPrototypeSplit(
        StringPrototypeSlice(err.stack, StringPrototypeIndexOf(
          err.stack, '    at ')), '\n', 1)[0];
      const { 1: line, 2: col } =
        RegExpPrototypeExec(/(\d+):(\d+)\)/, errLine) || [];
      if (line && col) {
        const srcLine = StringPrototypeSplit(parentSource, '\n', line)[line - 1];
        const frame = `${parentPath}:${line}\n${srcLine}\n${StringPrototypeRepeat(' ', col - 1)}^\n`;
        setArrowMessage(err, frame);
      }
    }

    function getRequireESMError(mod, pkg, content, filename) {

      const parent = mod[kFirstModuleParent];
      const parentPath = parent?.filename;
      const packageJsonPath = pkg?.path;
      const usesEsm = containsModuleSyntax(content, filename);
      const err = new ERR_REQUIRE_ESM(filename, usesEsm, parentPath,
                                      packageJsonPath);

      const parentModule = Module._cache[parentPath];
      if (parentModule) {
        let parentSource;
        try {
          ({ source: parentSource } = loadSource(parentModule, parentPath));
        } catch {

        }
        if (parentSource) {

          reconstructErrorStack(err, parentPath, parentSource);
        }
      }
      return err;
    }

    Module._extensions['.js'] = function(module, filename) {
      let format, pkg;
      const tsEnabled = getOptionValue('--strip-types');
      if (StringPrototypeEndsWith(filename, '.cjs')) {
        format = 'commonjs';
      } else if (StringPrototypeEndsWith(filename, '.mjs')) {
        format = 'module';
      } else if (StringPrototypeEndsWith(filename, '.js')) {
        pkg = packageJsonReader.getNearestParentPackageJSON(filename);
        const typeFromPjson = pkg?.data.type;
        if (typeFromPjson === 'module' || typeFromPjson === 'commonjs' || !typeFromPjson) {
          format = typeFromPjson;
        }
      } else if (StringPrototypeEndsWith(filename, '.mts') && tsEnabled) {
        format = 'module-typescript';
      } else if (StringPrototypeEndsWith(filename, '.cts') && tsEnabled) {
        format = 'commonjs-typescript';
      } else if (StringPrototypeEndsWith(filename, '.ts') && tsEnabled) {
        pkg = packageJsonReader.getNearestParentPackageJSON(filename);
        const typeFromPjson = pkg?.data.type;
        if (typeFromPjson === 'module') {
          format = 'module-typescript';
        } else if (typeFromPjson === 'commonjs') {
          format = 'commonjs-typescript';
        } else {
          format = 'typescript';
        }
      } else if (path.extname(filename) === '') {

        pkg = packageJsonReader.getNearestParentPackageJSON(filename);
        const typeFromPjson = pkg?.data?.type;
        if (typeFromPjson === 'commonjs' || typeFromPjson === 'module') {
          format = typeFromPjson;
        }
      }
      const { source, format: loadedFormat } = loadSource(module, filename, format);

      if ((loadedFormat === 'module' || loadedFormat === 'module-typescript') &&
        !getOptionValue('--require-module')) {
        const err = getRequireESMError(module, pkg, source, filename);
        throw err;
      }
      module._compile(source, filename, loadedFormat);
    };

    Module._extensions['.json'] = function(module, filename) {
      const { source: content } = loadSource(module, filename, 'json');

      try {
        setOwnProperty(module, 'exports', JSONParse(stripBOM(content)));
      } catch (err) {
        err.message = filename + ': ' + err.message;
        throw err;
      }
    };

    Module._extensions['.node'] = function(module, filename) {

      return process.dlopen(module, path.toNamespacedPath(filename));
    };

    function createRequireFromPath(filename, fileURL) {

      const trailingSlash =
        StringPrototypeEndsWith(filename, '/') ||
        (isWindows && StringPrototypeEndsWith(filename, '\\'));

      const proxyPath = trailingSlash ?
        path.join(filename, 'noop.js') :
        filename;

      const m = new Module(proxyPath);
      m.filename = proxyPath;
      if (fileURL !== undefined) {

        m[kURL] = fileURL.href;
      }

      m.paths = Module._nodeModulePaths(m.path);
      return makeRequireFunction(m, null);
    }

    const createRequireError = 'must be a file URL object, file URL string, or ' +
      'absolute path string';

    function createRequire(filenameOrURL) {
      let filepath, fileURL;

      if (isURL(filenameOrURL) ||
          (typeof filenameOrURL === 'string' && !path.isAbsolute(filenameOrURL))) {
        try {

          fileURL = new URL(filenameOrURL);
          filepath = fileURLToPath(fileURL);
        } catch {
          throw new ERR_INVALID_ARG_VALUE('filename', filenameOrURL,
                                          createRequireError);
        }
      } else if (typeof filenameOrURL !== 'string') {
        throw new ERR_INVALID_ARG_VALUE('filename', filenameOrURL, createRequireError);
      } else {
        filepath = filenameOrURL;
      }
      return createRequireFromPath(filepath, fileURL);
    }

    function isRelative(path) {
      if (StringPrototypeCharCodeAt(path, 0) !== CHAR_DOT) { return false; }

      return path.length === 1 || path === '..' ||
      StringPrototypeStartsWith(path, './') ||
      StringPrototypeStartsWith(path, '../') ||
      ((isWindows && StringPrototypeStartsWith(path, '.\\')) ||
      StringPrototypeStartsWith(path, '..\\'));
    }

    Module.createRequire = createRequire;

    Module._initPaths = function() {
      const homeDir = isWindows ? process.env.USERPROFILE : safeGetenv('HOME');
      const nodePath = isWindows ? process.env.NODE_PATH : safeGetenv('NODE_PATH');

      const prefixDir = isWindows ?
        path.resolve(process.execPath, '..') :
        path.resolve(process.execPath, '..', '..');

      const paths = [path.resolve(prefixDir, 'lib', 'node')];

      if (homeDir) {
        ArrayPrototypeUnshift(paths, path.resolve(homeDir, '.node_libraries'));
        ArrayPrototypeUnshift(paths, path.resolve(homeDir, '.node_modules'));
      }

      if (nodePath) {
        ArrayPrototypeUnshiftApply(paths, ArrayPrototypeFilter(
          StringPrototypeSplit(nodePath, path.delimiter),
          Boolean,
        ));
      }

      modulePaths = paths;

      Module.globalPaths = ArrayPrototypeSlice(modulePaths);
    };

    Module._preloadModules = function(requests) {
      if (!ArrayIsArray(requests)) { return; }

      isPreloading = true;

      const parent = new Module('internal/preload', null);
      try {
        parent.paths = Module._nodeModulePaths(process.cwd());
      } catch (e) {
        if (e.code !== 'ENOENT') {
          isPreloading = false;
          throw e;
        }
      }
      for (let n = 0; n < requests.length; n++) {
        parent.require(requests[n]);
      }
      isPreloading = false;
    };

    Module.syncBuiltinESMExports = function syncBuiltinESMExports() {
      for (const mod of BuiltinModule.map.values()) {
        if (BuiltinModule.canBeRequiredWithoutScheme(mod.id)) {
          mod.syncExports();
        }
      }
    };

    ObjectDefineProperty(Module.prototype, 'constructor', {
      __proto__: null,
      get: function() {
        return Module;
      },
      configurable: false,
      enumerable: false,
    });

    Module.Module = Module;
    Module.registerHooks = registerHooks;
  },

  "internal/modules/helpers": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeForEach,
      ArrayPrototypePush,
      MapPrototypeForEach,
      MapPrototypeGet,
      ObjectDefineProperty,
      ObjectFreeze,
      ObjectKeys,
      ObjectPrototypeHasOwnProperty,
      ReflectApply,
      SafeMap,
      SafeSet,
      StringPrototypeCharCodeAt,
      StringPrototypeIncludes,
      StringPrototypeSlice,
      StringPrototypeStartsWith,
      Symbol,
    } = primordials;
    const {
      ERR_INVALID_ARG_TYPE,
      ERR_INVALID_RETURN_PROPERTY_VALUE,
      ERR_UNKNOWN_BUILTIN_MODULE,
    } = require('internal/errors').codes;
    const { BuiltinModule } = require('internal/bootstrap/realm');

    const { validateString } = require('internal/validators');
    const fs = require('fs');
    const internalFS = require('internal/fs/utils');
    const path = require('path');
    const { pathToFileURL, fileURLToPath, URL } = require('internal/url');
    const assert = require('internal/assert');

    const { getOptionValue } = require('internal/options');
    const { kEmptyObject, setOwnProperty, getLazy } = require('internal/util');
    const { inspect } = require('internal/util/inspect');
    const { emitWarningSync } = require('internal/process/warning');
    const {
      privateSymbols: {
        module_first_parent_private_symbol: kFirstModuleParent,
      },
    } = internalBinding('util');
    const lazyTmpdir = getLazy(() => require('os').tmpdir());
    const { join } = path;

    const internalFsBinding = internalBinding('fs');
    const { canParse: URLCanParse } = internalBinding('url');
    const modulesBinding = internalBinding('modules');
    const {
      enableCompileCache: _enableCompileCache,
      getCompileCacheDir: _getCompileCacheDir,
      compileCacheStatus: _compileCacheStatus,
      flushCompileCache,
    } = modulesBinding;

    const lazyCJSLoader = getLazy(() => require('internal/modules/cjs/loader'));
    let debug = require('internal/util/debuglog').debuglog('module', (fn) => {
      debug = fn;
    });

    const realpathCache = new SafeMap();

    const nativeLoaderMethods = {
      internalModuleStat: (filename) => internalFsBinding.internalModuleStat(filename),
      readFileSync: (filename, options) => fs.readFileSync(filename, options),
      realpathSync: (requestPath) => fs.realpathSync(requestPath, {
        [internalFS.realpathCacheKey]: realpathCache,
      }),
      legacyMainResolve: (pkgPath, main, base) =>
        internalFsBinding.legacyMainResolve(pkgPath, main, base),
      getFormatOfExtensionlessFile: (filePath) =>
        internalFsBinding.getFormatOfExtensionlessFile(filePath),
      readPackageJSON: (jsonPath, isESM, base, specifier) =>
        modulesBinding.readPackageJSON(jsonPath, isESM, base, specifier),
      getNearestParentPackageJSON: (checkPath) =>
        modulesBinding.getNearestParentPackageJSON(checkPath),
      getNearestParentPackageJSONType: (checkPath) =>
        modulesBinding.getNearestParentPackageJSONType(checkPath),
      getPackageScopeConfig: (resolved) =>
        modulesBinding.getPackageScopeConfig(resolved),
      getPackageType: (url) => modulesBinding.getPackageType(url),

      getResolutionRoot: () => undefined,
    };
    const loaderMethodKeys = ObjectKeys(nativeLoaderMethods);

    const kLoaderOverrideNoResult = Symbol('kLoaderOverrideNoResult');
    const loaderOverrides = new SafeMap();
    let hasLoaderOverrides = false;

    function wrapLoaderMethod(key, originalFn) {
      return function loaderMethodWrapper(...args) {
        if (hasLoaderOverrides) {
          const override = MapPrototypeGet(loaderOverrides, key);
          if (override !== undefined) {
            const result = ReflectApply(override, undefined, args);
            if (result === kLoaderOverrideNoResult) { return undefined; }
            if (result !== undefined) { return result; }
          }
        }
        return ReflectApply(originalFn, undefined, args);
      };
    }

    const loaderMethods = { __proto__: null };
    for (let i = 0; i < loaderMethodKeys.length; i++) {
      const key = loaderMethodKeys[i];
      loaderMethods[key] = wrapLoaderMethod(key, nativeLoaderMethods[key]);
    }

    function setLoaderOverrides(overrides = kEmptyObject) {
      for (let i = 0; i < loaderMethodKeys.length; i++) {
        const key = loaderMethodKeys[i];
        const override = overrides[key];
        if (override) {
          loaderOverrides.set(key, override);
        } else {
          loaderOverrides.delete(key);
        }
      }
      hasLoaderOverrides = loaderOverrides.size > 0;
    }

    function cleanForVfsPrefix(cache, mountPoint, byValue = false) {
      const prefix = mountPoint + path.sep;
      const owns = (s) =>
        typeof s === 'string' &&
        (s === mountPoint || StringPrototypeStartsWith(s, prefix));
      if (typeof cache.forEach === 'function') {
        MapPrototypeForEach(cache, (v, k) => {
          if (owns(byValue ? v : k)) { cache.delete(k); }
        });
      } else {
        ArrayPrototypeForEach(ObjectKeys(cache), (k) => {
          if (owns(byValue ? cache[k] : k)) { delete cache[k]; }
        });
      }
    }

    function purgeRealpathCacheForPrefix(mountPoint) {
      cleanForVfsPrefix(realpathCache, mountPoint);
    }

    let cjsConditions;

    let cjsConditionsArray;

    function initializeCjsConditions() {
      const userConditions = getOptionValue('--conditions');
      const noAddons = getOptionValue('--no-addons');
      const addonConditions = noAddons ? [] : ['node-addons'];

      cjsConditionsArray = [
        'require',
        'node',
        ...addonConditions,
        ...userConditions,
      ];
      if (getOptionValue('--require-module')) {
        cjsConditionsArray.push('module-sync');
      }
      ObjectFreeze(cjsConditionsArray);
      cjsConditions = new SafeSet(cjsConditionsArray);
    }

    function getCjsConditions() {
      if (cjsConditions === undefined) {
        initializeCjsConditions();
      }
      return cjsConditions;
    }

    function getCjsConditionsArray() {
      if (cjsConditionsArray === undefined) {
        initializeCjsConditions();
      }
      return cjsConditionsArray;
    }

    function loadBuiltinModule(id) {
      if (!BuiltinModule.canBeRequiredByUsers(id)) {
        return;
      }

      const mod = BuiltinModule.map.get(id);
      debug('load built-in module %s', id);

      mod.compileForPublicLoader();
      return mod;
    }

    let isSEABuiltinWarningNeeded_;
    function isSEABuiltinWarningNeeded() {
      if (isSEABuiltinWarningNeeded_ === undefined) {
        const { isExperimentalSeaWarningNeeded, isSea } = internalBinding('sea');
        isSEABuiltinWarningNeeded_ = isSea() && isExperimentalSeaWarningNeeded();
      }
      return isSEABuiltinWarningNeeded_;
    }

    let warnedAboutBuiltins = false;

    function loadBuiltinModuleForEmbedder(id) {
      const normalized = BuiltinModule.normalizeRequirableId(id);
      if (normalized) {
        const mod = loadBuiltinModule(normalized);
        if (mod) {
          return mod;
        }
      }
      if (isSEABuiltinWarningNeeded() && !warnedAboutBuiltins) {
        emitWarningSync(
          'Currently the require() provided to the main script embedded into ' +
          'single-executable applications only supports loading built-in modules.\n' +
          'To load a module from disk after the single executable application is ' +
          'launched, use require("module").createRequire().\n' +
          'Support for bundled module loading or virtual file systems are under ' +
          'discussions in https://github.com/nodejs/single-executable');
        warnedAboutBuiltins = true;
      }
      throw new ERR_UNKNOWN_BUILTIN_MODULE(id);
    }

    let $Module = null;

    function lazyModule() {
      return $Module ??= require('internal/modules/cjs/loader').Module;
    }

    function makeRequireFunction(mod) {

      const Module = lazyModule();
      if (mod instanceof Module !== true) {
        throw new ERR_INVALID_ARG_TYPE('mod', 'Module', mod);
      }

      function require(path) {
        return mod.require(path);
      }

      function resolve(request, options) {
        validateString(request, 'request');
        const { resolveForCJSWithHooks } = lazyCJSLoader();

        const { filename, url } = resolveForCJSWithHooks(
          request, mod,  false, {
            __proto__: null,
            shouldSkipModuleHooks: false,
            requireResolveOptions: options ?? {},
          });
        if (url === request && StringPrototypeStartsWith(request, 'node:')) {
          return url;
        }
        return filename;
      }

      require.resolve = resolve;

      function paths(request) {
        validateString(request, 'request');
        return Module._resolveLookupPaths(request, mod);
      }

      resolve.paths = paths;

      setOwnProperty(require, 'main', process.mainModule);

      require.extensions = Module._extensions;

      require.cache = Module._cache;

      return require;
    }

    function stripBOM(content) {
      if (StringPrototypeCharCodeAt(content) === 0xFEFF) {
        content = StringPrototypeSlice(content, 1);
      }
      return content;
    }

    function addBuiltinLibsToObject(object, dummyModuleName) {

      const Module = require('internal/modules/cjs/loader').Module;
      const { builtinModules } = Module;

      const dummyModule = new Module(dummyModuleName);

      ArrayPrototypeForEach(builtinModules, (name) => {

        if (name[0] === '_' ||
            StringPrototypeIncludes(name, '/') ||
            ObjectPrototypeHasOwnProperty(object, name)) {
          return;
        }

        const setReal = (val) => {

          delete object[name];
          object[name] = val;
        };

        ObjectDefineProperty(object, name, {
          __proto__: null,
          get: () => {
            const lib = dummyModule.require(name);

            try {

              ObjectDefineProperty(object, name, {
                __proto__: null,
                get: () => lib,
                set: setReal,
                configurable: true,
                enumerable: false,
              });
            } catch {

            }

            return lib;
          },
          set: setReal,
          configurable: true,
          enumerable: false,
        });
      });
    }

    function normalizeReferrerURL(referrerName) {
      if (referrerName === null || referrerName === undefined) {
        return undefined;
      }

      if (typeof referrerName === 'string') {
        if (path.isAbsolute(referrerName)) {
          return pathToFileURL(referrerName).href;
        }

        if (StringPrototypeStartsWith(referrerName, 'file://') ||
        URLCanParse(referrerName)) {
          return referrerName;
        }

        return undefined;
      }

      assert.fail('Unreachable code reached by ' + inspect(referrerName));
    }

    function urlToFilename(url) {
      if (url && StringPrototypeStartsWith(url, 'file://')) {
        let urlObj;
        try {
          urlObj = new URL(url);
        } catch {

          return url;
        }
        try {
          return fileURLToPath(urlObj);
        } catch {

          return urlObj.pathname;
        }
      }

      return url;
    }

    let _hasStartedUserCJSExecution = false;

    let _hasStartedUserESMExecution = false;

    function getBuiltinModule(id) {
      validateString(id, 'id');
      const normalizedId = BuiltinModule.normalizeRequirableId(id);
      return normalizedId ? require(normalizedId) : undefined;
    }

    let _TYPES = null;

    function lazyTypes() {
      if (_TYPES !== null) { return _TYPES; }
      return _TYPES = require('internal/util/types');
    }

    function assertBufferSource(body, allowString, hookName) {
      if (allowString && typeof body === 'string') {
        return;
      }
      const { isArrayBufferView, isAnyArrayBuffer } = lazyTypes();
      if (isArrayBufferView(body) || isAnyArrayBuffer(body)) {
        return;
      }
      throw new ERR_INVALID_RETURN_PROPERTY_VALUE(
        `${allowString ? 'string, ' : ''}array buffer, or typed array`,
        hookName,
        'source',
        body,
      );
    }

    function stringify(body) {
      if (typeof body === 'string') { return body; }
      assertBufferSource(body, false, 'load');
      return require('internal/encoding').getUtf8Decoder().decode(body);
    }

    function enableCompileCache(options) {
      let portable;
      let readOnly;
      let directory;

      if (typeof options === 'object' && options !== null) {
        ({ directory, portable, readOnly } = options);
      } else {
        directory = options;
      }
      if (directory === undefined) {
        directory = process.env.NODE_COMPILE_CACHE || join(lazyTmpdir(), 'node-compile-cache');
      }
      if (portable === undefined) {
        portable = process.env.NODE_COMPILE_CACHE_PORTABLE === '1';
      }
      if (readOnly === undefined) {
        readOnly = process.env.NODE_COMPILE_CACHE_READONLY === '1';
      }
      const nativeResult = _enableCompileCache(directory, portable, readOnly);
      const result = { status: nativeResult[0] };
      if (nativeResult[1]) {
        result.message = nativeResult[1];
      }
      if (nativeResult[2]) {
        result.directory = nativeResult[2];
      }
      return result;
    }

    const compileCacheStatus = { __proto__: null };
    for (let i = 0; i < _compileCacheStatus.length; ++i) {
      compileCacheStatus[_compileCacheStatus[i]] = i;
    }
    ObjectFreeze(compileCacheStatus);
    const constants = { __proto__: null, compileCacheStatus };
    ObjectFreeze(constants);

    function getCompileCacheDir() {
      return _getCompileCacheDir() || undefined;
    }

    function getRequireStack(parent) {
      const requireStack = [];
      for (let cursor = parent;
        cursor;

        cursor = cursor[kFirstModuleParent]) {
        ArrayPrototypePush(requireStack, cursor.filename || cursor.id);
      }
      return requireStack;
    }

    const legacyMainResolveExtensions = [
      '',
      '.js',
      '.json',
      '.node',
      '/index.js',
      '/index.json',
      '/index.node',
      './index.js',
      './index.json',
      './index.node',
    ];

    const legacyMainResolveExtensionsIndexes = {

      kResolvedByMain: 0,
      kResolvedByMainJs: 1,
      kResolvedByMainJson: 2,
      kResolvedByMainNode: 3,
      kResolvedByMainIndexJs: 4,
      kResolvedByMainIndexJson: 5,
      kResolvedByMainIndexNode: 6,

      kResolvedByPackageAndJs: 7,
      kResolvedByPackageAndJson: 8,
      kResolvedByPackageAndNode: 9,
    };

    module.exports = {
      addBuiltinLibsToObject,
      assertBufferSource,
      cleanForVfsPrefix,
      purgeRealpathCacheForPrefix,
      constants,
      enableCompileCache,
      flushCompileCache,
      getBuiltinModule,
      getCjsConditions,
      getCjsConditionsArray,
      getCompileCacheDir,
      initializeCjsConditions,
      legacyMainResolveExtensions,
      legacyMainResolveExtensionsIndexes,
      kLoaderOverrideNoResult,
      loaderMethods,
      loadBuiltinModuleForEmbedder,
      loadBuiltinModule,
      makeRequireFunction,
      normalizeReferrerURL,
      setLoaderOverrides,
      stringify,
      stripBOM,
      hasStartedUserCJSExecution() {
        return _hasStartedUserCJSExecution;
      },
      setHasStartedUserCJSExecution() {
        _hasStartedUserCJSExecution = true;
      },
      hasStartedUserESMExecution() {
        return _hasStartedUserESMExecution;
      },
      setHasStartedUserESMExecution() {
        _hasStartedUserESMExecution = true;
      },
      urlToFilename,
      getRequireStack,
    };
  },

  "internal/modules/package_json_reader": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayIsArray,
      JSONParse,
      ObjectDefineProperty,
      RegExpPrototypeExec,
      SafeMap,
      StringPrototypeIndexOf,
      StringPrototypeSlice,
      StringPrototypeStartsWith,
    } = primordials;
    const {
      fileURLToPath,
      isURL,
      pathToFileURL,
      URL,
    } = require('internal/url');
    const { canParse: URLCanParse } = internalBinding('url');
    const {
      codes: {
        ERR_INVALID_MODULE_SPECIFIER,
        ERR_MISSING_ARGS,
        ERR_MODULE_NOT_FOUND,
      },
    } = require('internal/errors');
    const { kEmptyObject, isWindows } = require('internal/util');
    const permission = require('internal/process/permission');
    const path = require('path');
    const { validateString } = require('internal/validators');
    const {
      cleanForVfsPrefix,
      loaderMethods,
    } = require('internal/modules/helpers');

    function deserializePackageJSON(path, contents) {
      if (contents === undefined) {
        return {
          data: {
            __proto__: null,
            type: 'none',
          },
          exists: false,
          path,
        };
      }

      const {
        0: name,
        1: main,
        2: type,
        3: plainImports,
        4: plainExports,
        5: optionalFilePath,
      } = contents;

      const pjsonPath = optionalFilePath ?? path;

      const data = {
        __proto__: null,
        ...(name != null && { name }),
        ...(main != null && { main }),
        ...(type != null && { type }),
      };

      if (plainExports !== null) {
        ObjectDefineProperty(data, 'exports', {
          __proto__: null,
          configurable: true,
          enumerable: true,
          get() {
            const value = requiresJSONParse(plainExports) ? JSONParse(plainExports) : plainExports;
            ObjectDefineProperty(data, 'exports', { __proto__: null, enumerable: true, value });
            return value;
          },
        });
      }

      if (plainImports !== null) {
        ObjectDefineProperty(data, 'imports', {
          __proto__: null,
          configurable: true,
          enumerable: true,
          get() {
            const value = requiresJSONParse(plainImports) ? JSONParse(plainImports) : plainImports;
            ObjectDefineProperty(data, 'imports', { __proto__: null, enumerable: true, value });
            return value;
          },
        });
      }

      return {
        data,
        exists: true,
        path: pjsonPath,
      };
    }

    const requiresJSONParse = (value) => (value !== undefined && (value[0] === '[' || value[0] === '{'));

    function read(jsonPath, { base, specifier, isESM } = kEmptyObject) {

      const parsed = loaderMethods.readPackageJSON(
        jsonPath,
        isESM,
        base == null ? undefined : `${base}`,
        specifier == null ? undefined : `${specifier}`,
      );

      const result = deserializePackageJSON(jsonPath, parsed);

      return {
        __proto__: null,
        ...result.data,
        exists: result.exists,
        pjsonPath: result.path,
      };
    }

    const directoryToParentPackageJSONPathCache = new SafeMap();

    const moduleToParentPackageJSONCache = new SafeMap();

    const deserializedPackageJSONCache = new SafeMap();

    function getTraversalStartDirectory(checkPath) {
      const last = checkPath[checkPath.length - 1];
      if (last === '/' || (isWindows && last === '\\')) {
        return StringPrototypeSlice(checkPath, 0, -1);
      }
      return path.dirname(checkPath);
    }

    function getNearestParentPackageJSON(checkPath) {
      const permissionEnabled = permission.isEnabled();
      const cache = permissionEnabled ? moduleToParentPackageJSONCache : directoryToParentPackageJSONPathCache;
      const key = permissionEnabled ? checkPath : getTraversalStartDirectory(checkPath);
      let parentPackageJSONPath = cache.get(key);
      if (parentPackageJSONPath === undefined) {
        const result = loaderMethods.getNearestParentPackageJSON(checkPath);
        if (result === undefined) {
          parentPackageJSONPath = null;
        } else {
          const packageConfig = deserializePackageJSON(checkPath, result);
          parentPackageJSONPath = packageConfig.path;
          if (!deserializedPackageJSONCache.has(parentPackageJSONPath)) {
            deserializedPackageJSONCache.set(parentPackageJSONPath, packageConfig);
          }
        }
        cache.set(key, parentPackageJSONPath);
      }

      if (parentPackageJSONPath === null) {

        return deserializePackageJSON(checkPath, undefined);
      }
      return deserializedPackageJSONCache.get(parentPackageJSONPath);
    }

    function getPackageScopeConfig(resolved) {
      const result = loaderMethods.getPackageScopeConfig(`${resolved}`);

      if (ArrayIsArray(result)) {
        const { data, exists, path } = deserializePackageJSON(`${resolved}`, result);

        return {
          __proto__: null,
          ...data,
          exists,
          pjsonPath: path,
        };
      }

      return {
        __proto__: null,
        pjsonPath: result,
        exists: false,
        type: 'none',
      };
    }

    function getPackageType(url) {
      const type = loaderMethods.getPackageType(`${url}`);
      return type ?? 'none';
    }

    const invalidPackageNameRegEx = /^\.|%|\\/;

    function parsePackageName(specifier, base) {
      let separatorIndex = StringPrototypeIndexOf(specifier, '/');
      let validPackageName = true;
      let isScoped = false;
      if (specifier[0] === '@') {
        isScoped = true;
        if (separatorIndex === -1 || specifier.length === 0) {
          validPackageName = false;
        } else {
          separatorIndex = StringPrototypeIndexOf(
            specifier, '/', separatorIndex + 1);
        }
      }

      const packageName = separatorIndex === -1 ?
        specifier : StringPrototypeSlice(specifier, 0, separatorIndex);

      if (RegExpPrototypeExec(invalidPackageNameRegEx, packageName) !== null) {
        validPackageName = false;
      }

      if (!validPackageName) {
        throw new ERR_INVALID_MODULE_SPECIFIER(
          specifier, 'is not a valid package name', fileURLToPath(base));
      }

      const packageSubpath = '.' + (separatorIndex === -1 ? '' :
        StringPrototypeSlice(specifier, separatorIndex));

      return { packageName, packageSubpath, isScoped };
    }

    function getPackageJSONURL(specifier, base) {
      const { packageName, packageSubpath, isScoped } = parsePackageName(specifier, base);

      const packageConfig = getPackageScopeConfig(base);
      if (packageConfig.exists) {
        if (packageConfig.exports != null && packageConfig.name === packageName) {
          const packageJSONPath = packageConfig.pjsonPath;
          return { packageJSONUrl: pathToFileURL(packageJSONPath), packageJSONPath, packageSubpath };
        }
      }

      let packageJSONUrl = new URL(`./node_modules/${packageName}/package.json`, base);
      let packageJSONPath = fileURLToPath(packageJSONUrl);

      const resolutionRoot = loaderMethods.getResolutionRoot(packageJSONPath);
      const resolutionRootPrefix =
        resolutionRoot === undefined ? undefined : resolutionRoot + path.sep;
      let lastPath;
      do {
        const stat = loaderMethods.internalModuleStat(
          StringPrototypeSlice(packageJSONPath, 0, packageJSONPath.length - 13),
        );

        if (stat !== 1) {
          lastPath = packageJSONPath;
          packageJSONUrl = new URL(
            `${isScoped ? '../' : ''}../../../node_modules/${packageName}/package.json`,
            packageJSONUrl,
          );
          packageJSONPath = fileURLToPath(packageJSONUrl);
          if (resolutionRootPrefix !== undefined &&
              !StringPrototypeStartsWith(packageJSONPath, resolutionRootPrefix)) {
            break;
          }
          continue;
        }

        return { packageJSONUrl, packageJSONPath, packageSubpath };
      } while (packageJSONPath.length !== lastPath.length);

      throw new ERR_MODULE_NOT_FOUND(packageName, fileURLToPath(base), null);
    }

    let defaultResolve;

    function findPackageJSON(specifier, base = 'data:') {
      if (arguments.length === 0) {
        throw new ERR_MISSING_ARGS('specifier');
      }
      try {
        specifier = `${specifier}`;
      } catch {
        validateString(specifier, 'specifier');
      }

      let parentURL = base;
      if (!isURL(base)) {
        validateString(base, 'base');
        parentURL = path.isAbsolute(base) ? pathToFileURL(base) : new URL(base);
      }

      if (specifier && specifier[0] !== '.' && specifier[0] !== '/' && !URLCanParse(specifier)) {

        const { packageJSONPath } = getPackageJSONURL(specifier, parentURL);
        return packageJSONPath;
      }

      let resolvedTarget;
      defaultResolve ??= require('internal/modules/esm/resolve').defaultResolve;

      try {

        resolvedTarget = defaultResolve(specifier, { parentURL: `${parentURL}` }).url;
      } catch (err) {
        if (err.code === 'ERR_UNSUPPORTED_DIR_IMPORT') {
          resolvedTarget = err.url;
        } else {
          throw err;
        }
      }

      const pkg = getNearestParentPackageJSON(fileURLToPath(resolvedTarget));

      return pkg?.path;
    }

    function purgePackageJSONCacheForPrefix(mountPoint) {
      cleanForVfsPrefix(directoryToParentPackageJSONPathCache, mountPoint);
      cleanForVfsPrefix(moduleToParentPackageJSONCache, mountPoint);
      cleanForVfsPrefix(deserializedPackageJSONCache, mountPoint);
    }

    module.exports = {
      read,
      getNearestParentPackageJSON,
      getPackageScopeConfig,
      getPackageType,
      getPackageJSONURL,
      findPackageJSON,
      purgePackageJSONCacheForPrefix,
    };
  },

  "internal/modules/customization_hooks": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeFindIndex,
      ArrayPrototypePush,
      ArrayPrototypeSplice,
      ObjectAssign,
      ObjectFreeze,
      StringPrototypeSlice,
      StringPrototypeStartsWith,
      Symbol,
      SymbolDispose,
    } = primordials;
    const {
      isAnyArrayBuffer,
      isArrayBufferView,
    } = require('internal/util/types');

    const { BuiltinModule } = require('internal/bootstrap/realm');
    const {
      ERR_INVALID_RETURN_PROPERTY_VALUE,
    } = require('internal/errors').codes;
    const { validateFunction } = require('internal/validators');
    const { isAbsolute } = require('path');
    const { pathToFileURL, fileURLToPath } = require('internal/url');

    let debug = require('internal/util/debuglog').debuglog('module_hooks', (fn) => {
      debug = fn;
    });

    const resolveHooks = [];

    const loadHooks = [];
    const hookId = Symbol('kModuleHooksIdKey');
    let nextHookId = 0;

    class ModuleHooks {

      constructor(resolve, load) {
        this[hookId] = Symbol(`module-hook-${nextHookId++}`);

        this.resolve = resolve;
        this.load = load;

        if (resolve) {
          ArrayPrototypePush(resolveHooks, this);
        }
        if (load) {
          ArrayPrototypePush(loadHooks, this);
        }

        ObjectFreeze(this);
      }

      deregister() {
        const id = this[hookId];
        let index = ArrayPrototypeFindIndex(resolveHooks, (hook) => hook[hookId] === id);
        if (index !== -1) {
          ArrayPrototypeSplice(resolveHooks, index, 1);
        }
        index = ArrayPrototypeFindIndex(loadHooks, (hook) => hook[hookId] === id);
        if (index !== -1) {
          ArrayPrototypeSplice(loadHooks, index, 1);
        }
      }
    };

    ModuleHooks.prototype[SymbolDispose] = ModuleHooks.prototype.deregister;

    function registerHooks(hooks) {
      const { resolve, load } = hooks;
      if (resolve) {
        validateFunction(resolve, 'hooks.resolve');
      }
      if (load) {
        validateFunction(load, 'hooks.load');
      }
      return new ModuleHooks(resolve, load);
    }

    function convertCJSFilenameToURL(filename) {
      if (!filename) { return filename; }
      let normalizedId = filename;
      if (StringPrototypeStartsWith(filename, 'node:')) {
        normalizedId = StringPrototypeSlice(filename, 5);
      }
      if (BuiltinModule.canBeRequiredByUsers(normalizedId)) {
        return `node:${normalizedId}`;
      }

      if (isAbsolute(filename)) {
        return pathToFileURL(filename).href;
      }
      return filename;
    }

    function convertURLToCJSFilename(url) {
      if (!url) { return url; }
      const builtinId = BuiltinModule.normalizeRequirableId(url);
      if (builtinId) {
        return builtinId;
      }
      if (StringPrototypeStartsWith(url, 'file://')) {
        return fileURLToPath(url);
      }
      return url;
    }

    function buildHooks(hooks, name, defaultStep, validate, mergedContext) {
      let lastRunIndex = hooks.length;

      function wrapHook(index, userHookOrDefault, next) {
        return function nextStep(arg0, context) {
          lastRunIndex = index;
          if (context && context !== mergedContext) {
            ObjectAssign(mergedContext, context);
          }
          const hookResult = userHookOrDefault(arg0, mergedContext, next);
          if (lastRunIndex > 0 && lastRunIndex === index && !hookResult.shortCircuit) {
            throw new ERR_INVALID_RETURN_PROPERTY_VALUE('true', name, 'shortCircuit',
                                                        hookResult.shortCircuit);
          }
          return validate(arg0, mergedContext, hookResult);
        };
      }
      const chain = [wrapHook(0, defaultStep)];
      for (let i = 0; i < hooks.length; ++i) {
        const wrappedHook = wrapHook(i + 1, hooks[i][name], chain[i]);
        ArrayPrototypePush(chain, wrappedHook);
      }
      return chain[chain.length - 1];
    }

    function validateResolve(specifier, context, result) {
      const { url, format, importAttributes } = result;
      if (typeof url !== 'string') {
        throw new ERR_INVALID_RETURN_PROPERTY_VALUE(
          'a URL string',
          'resolve',
          'url',
          url,
        );
      }

      if (format && typeof format !== 'string') {
        throw new ERR_INVALID_RETURN_PROPERTY_VALUE(
          'a string',
          'resolve',
          'format',
          format,
        );
      }

      if (importAttributes && typeof importAttributes !== 'object') {
        throw new ERR_INVALID_RETURN_PROPERTY_VALUE(
          'an object',
          'resolve',
          'importAttributes',
          importAttributes,
        );
      }

      return {
        __proto__: null,
        url,
        format,
        importAttributes,
      };
    }

    function validateLoadStrict(url, context, result) {
      validateSourceStrict(url, context, result);
      validateFormat(url, context, result);
      return result;
    }

    function validateLoadSloppy(url, context, result) {
      validateSourcePermissive(url, context, result);
      validateFormat(url, context, result);
      return result;
    }

    function validateSourceStrict(url, context, result) {
      const { source, format } = result;

      if (!StringPrototypeStartsWith(url, 'node:') &&
        typeof result.source !== 'string' &&
          !isAnyArrayBuffer(source) &&
          !isArrayBufferView(source) &&
          format !== 'addon') {
        throw new ERR_INVALID_RETURN_PROPERTY_VALUE(
          'a string, an ArrayBuffer, or a TypedArray',
          'load',
          'source',
          source,
        );
      }
    }

    function validateSourcePermissive(url, context, result) {
      const { source, format } = result;
      if (format === 'commonjs' && source == null) {

        return;
      }
      validateSourceStrict(url, context, result);
    }

    function validateFormat(url, context, result) {
      const { format } = result;
      if (typeof format !== 'string' && format !== undefined) {
        throw new ERR_INVALID_RETURN_PROPERTY_VALUE(
          'a string',
          'load',
          'format',
          format,
        );
      }
    }

    class ModuleResolveContext {

      constructor(parentURL, importAttributes, conditions) {
        this.parentURL = parentURL;
        this.importAttributes = importAttributes;
        this.conditions = conditions;

      }
    };

    class ModuleLoadContext {

      constructor(format, importAttributes, conditions) {
        this.format = format;
        this.importAttributes = importAttributes;
        this.conditions = conditions;
      }
    };

    let decoder;

    function loadWithHooks(url, originalFormat, importAttributes, conditions, defaultLoad, validateLoad) {
      debug('loadWithHooks', url, originalFormat);
      const context = new ModuleLoadContext(originalFormat, importAttributes, conditions);
      if (loadHooks.length === 0) {
        return defaultLoad(url, context);
      }

      const runner = buildHooks(loadHooks, 'load', defaultLoad, validateLoad, context);

      const result = runner(url, context);
      const { source, format } = result;
      if (!isAnyArrayBuffer(source) && !isArrayBufferView(source)) {
        return result;
      }

      switch (format) {

        case undefined:
        case 'module':
        case 'commonjs':
        case 'json':
        case 'module-typescript':
        case 'commonjs-typescript':
        case 'typescript': {
          decoder ??= new (require('internal/encoding').TextDecoder)();
          result.source = decoder.decode(source);
          break;
        }
        default:
          break;
      }
      return result;
    }

    function resolveWithHooks(specifier, parentURL, importAttributes, conditions, defaultResolve) {
      debug('resolveWithHooks', specifier, parentURL, importAttributes);
      const context = new ModuleResolveContext(parentURL, importAttributes, conditions);
      if (resolveHooks.length === 0) {
        return defaultResolve(specifier, context);
      }

      const runner = buildHooks(resolveHooks, 'resolve', defaultResolve, validateResolve, context);

      return runner(specifier, context);
    }

    module.exports = {
      convertCJSFilenameToURL,
      convertURLToCJSFilename,
      loadHooks,
      loadWithHooks,
      registerHooks,
      resolveHooks,
      resolveWithHooks,
      validateLoadStrict,
      validateLoadSloppy,
    };
  },

  "internal/modules/package_map": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      JSONParse,
      ObjectEntries,
      SafeMap,
      StringPrototypeIndexOf,
      StringPrototypeSlice,
    } = primordials;

    const assert = require('internal/assert');
    const { emitExperimentalWarning, getLazy, setOwnProperty } = require('internal/util');
    const { dirname, resolve: pathResolve } = require('path');
    const { fileURLToPath, pathToFileURL, URL } = require('internal/url');

    const getPackageMapPath = getLazy(() =>
      require('internal/options').getOptionValue('--experimental-package-map'),
    );
    const fs = require('fs');

    const {
      ERR_PACKAGE_MAP_EXTERNAL_FILE,
      ERR_PACKAGE_MAP_INVALID,
      ERR_PACKAGE_MAP_KEY_NOT_FOUND,
    } = require('internal/errors').codes;

    let packageMap;
    let packageMapPath;

    class PackageMap {

      #configPath;

      #baseURL;

      #packages;

      #pathToKey;

      #pathToKeyCache;

      constructor(configPath, data) {
        this.#configPath = configPath;
        this.#baseURL = new URL('./', pathToFileURL(configPath));
        this.#packages = new SafeMap();
        this.#pathToKey = new SafeMap();
        this.#pathToKeyCache = new SafeMap();

        this.#parse(data);
      }

      #parse(data) {
        if (!data.packages || typeof data.packages !== 'object') {
          throw new ERR_PACKAGE_MAP_INVALID(this.#configPath, 'missing "packages" object');
        }

        const entries = ObjectEntries(data.packages);
        for (let i = 0; i < entries.length; i++) {
          const { 0: key, 1: entry } = entries[i];

          const { url } = entry;
          switch (typeof url) {
            case 'string':
              if (url === '') {
                throw new ERR_PACKAGE_MAP_INVALID(this.#configPath, `package "${key}" has an empty "url" field`);
              }
              break;
            case 'undefined':
              throw new ERR_PACKAGE_MAP_INVALID(this.#configPath, `package "${key}" is missing "url" field`);
            default:
              throw new ERR_PACKAGE_MAP_INVALID(this.#configPath, `package "${key}" has invalid "url" field: expected string, got ${typeof url}`);
          }
          let packageURL;
          try {
            packageURL = new URL(entry.url, this.#baseURL);
          } catch (err) {
            const error = new ERR_PACKAGE_MAP_INVALID(
              this.#configPath,
              `package "${key}" has invalid url "${entry.url}"`,
            );
            setOwnProperty(error, 'cause', err);
            throw error;
          }

          if (packageURL.protocol !== 'file:') {
            throw new ERR_PACKAGE_MAP_INVALID(
              this.#configPath,
              `package "${key}" has unsupported URL scheme in url "${entry.url}"; only file: URLs and relative URLs are currently supported`,
            );
          }

          let absolutePath;
          try {
            absolutePath = pathResolve(fileURLToPath(packageURL));
          } catch (err) {
            const error = new ERR_PACKAGE_MAP_INVALID(
              this.#configPath,
              `package "${key}" has invalid file url "${entry.url}"`,
            );
            setOwnProperty(error, 'cause', err);
            throw error;
          }

          this.#packages.set(key, {
            path: absolutePath,
            dependencies: new SafeMap(ObjectEntries(entry.dependencies ?? {})),
          });

          const existingKey = this.#pathToKey.get(absolutePath);
          if (existingKey != null) {
            throw new ERR_PACKAGE_MAP_INVALID(
              this.#configPath,
              `packages "${existingKey}" and "${key}" have the same url "${entry.url}"; this will be supported in the future`,
            );
          }

          this.#pathToKey.set(absolutePath, key);
        }
      }

      #getKeyForPath(filePath) {
        filePath = pathResolve(filePath);

        const cached = this.#pathToKeyCache.get(filePath);
        if (cached !== undefined) { return cached; }

        let checkPath = filePath;
        while (true) {
          const key = this.#pathToKey.get(checkPath);
          if (key !== undefined) {
            this.#pathToKeyCache.set(filePath, key);
            return key;
          }
          const parent = dirname(checkPath);
          if (parent === checkPath) { break; }
          checkPath = parent;
        }

        this.#pathToKeyCache.set(filePath, null);
        return null;
      }

      resolve(specifier, parentPath) {
        const parentKey = this.#getKeyForPath(parentPath);

        if (parentKey === null) {
          throw new ERR_PACKAGE_MAP_EXTERNAL_FILE(specifier, parentPath, this.#configPath);
        }

        const { packageName, subpath } = parsePackageName(specifier);
        const parentEntry = this.#packages.get(parentKey);

        const targetKey = parentEntry.dependencies.get(packageName);
        if (targetKey === undefined) {

          return undefined;
        }

        const targetEntry = this.#packages.get(targetKey);
        if (!targetEntry) {
          throw new ERR_PACKAGE_MAP_KEY_NOT_FOUND(targetKey, this.#configPath);
        }

        return { packagePath: targetEntry.path, subpath };
      }
    }

    function parsePackageName(specifier) {
      const isScoped = specifier[0] === '@';
      let slashIndex = StringPrototypeIndexOf(specifier, '/');

      if (isScoped) {
        if (slashIndex === -1) {

          return { packageName: specifier, subpath: '.' };
        }
        slashIndex = StringPrototypeIndexOf(specifier, '/', slashIndex + 1);
      }

      if (slashIndex === -1) {
        return { packageName: specifier, subpath: '.' };
      }

      return {
        packageName: StringPrototypeSlice(specifier, 0, slashIndex),
        subpath: '.' + StringPrototypeSlice(specifier, slashIndex),
      };
    }

    function loadPackageMap(configPath) {
      let content;
      try {
        content = fs.readFileSync(configPath);
      } catch (err) {
        const error = new ERR_PACKAGE_MAP_INVALID(configPath, 'failed to read');
        setOwnProperty(error, 'cause', err);
        throw error;
      }

      configPath = fs.realpathSync(configPath);

      let data;
      try {
        data = JSONParse(content);
      } catch (err) {
        const error = new ERR_PACKAGE_MAP_INVALID(configPath, `invalid JSON`);
        setOwnProperty(error, 'cause', err);
        throw error;
      }

      return new PackageMap(configPath, data);
    }

    function getPackageMap() {
      if (packageMap !== undefined) { return packageMap; }

      packageMapPath = getPackageMapPath();
      if (!packageMapPath) {
        packageMap = null;
        return null;
      }

      emitExperimentalWarning('Package maps');

      try {
        packageMap = loadPackageMap(pathResolve(packageMapPath));
      } catch (err) {

        packageMap = new PackageMap(packageMapPath, { packages: {} });
        throw err;
      }

      return packageMap;
    }

    function hasPackageMap() {
      return !!getPackageMapPath();
    }

    function packageMapResolve(specifier, parentPath) {
      const map = getPackageMap();
      assert(map !== null, 'Package map is not enabled');
      return map.resolve(specifier, parentPath);
    }

    module.exports = {
      hasPackageMap,
      packageMapResolve,
    };
  },

  "internal/modules/esm/resolve": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayIsArray,
      ArrayPrototypeJoin,
      ArrayPrototypeMap,
      JSONStringify,
      ObjectGetOwnPropertyNames,
      ObjectPrototypeHasOwnProperty,
      RegExpPrototypeExec,
      RegExpPrototypeSymbolReplace,
      SafeSet,
      String,
      StringPrototypeEndsWith,
      StringPrototypeIncludes,
      StringPrototypeIndexOf,
      StringPrototypeLastIndexOf,
      StringPrototypeReplace,
      StringPrototypeSlice,
      StringPrototypeSplit,
      StringPrototypeStartsWith,
      encodeURIComponent,
    } = primordials;
    const assert = require('internal/assert');
    const { BuiltinModule } = require('internal/bootstrap/realm');
    const { getOptionValue } = require('internal/options');

    const { sep, posix: { relative: relativePosixPath }, resolve, join } = require('path');
    const { URL, pathToFileURL, fileURLToPath, isURL, URLParse } = require('internal/url');
    const { getCWDURL, setOwnProperty, kEmptyObject } = require('internal/util');
    const { canParse: URLCanParse } = internalBinding('url');
    const {
      ERR_INPUT_TYPE_NOT_ALLOWED,
      ERR_INVALID_ARG_TYPE,
      ERR_INVALID_MODULE_SPECIFIER,
      ERR_INVALID_PACKAGE_CONFIG,
      ERR_INVALID_PACKAGE_TARGET,
      ERR_INVALID_URL,
      ERR_MODULE_NOT_FOUND,
      ERR_PACKAGE_IMPORT_NOT_DEFINED,
      ERR_PACKAGE_PATH_NOT_EXPORTED,
      ERR_UNSUPPORTED_DIR_IMPORT,
      ERR_UNSUPPORTED_RESOLVE_REQUEST,
    } = require('internal/errors').codes;
    const { defaultGetFormatWithoutErrors } = require('internal/modules/esm/get_format');
    const { getConditionsSet } = require('internal/modules/esm/utils');
    const packageJsonReader = require('internal/modules/package_json_reader');
    const {
      legacyMainResolveExtensions,
      legacyMainResolveExtensionsIndexes,
      loaderMethods,
    } = require('internal/modules/helpers');

    const { hasPackageMap, packageMapResolve } = require('internal/modules/package_map');

    const emittedPackageWarnings = new SafeSet();

    function emitTrailingSlashPatternDeprecation(match, pjsonUrl, base) {
      if (process.noDeprecation) {
        return;
      }
      const pjsonPath = fileURLToPath(pjsonUrl);
      if (emittedPackageWarnings.has(pjsonPath + '|' + match)) { return; }
      emittedPackageWarnings.add(pjsonPath + '|' + match);
      process.emitWarning(
        `Use of deprecated trailing slash pattern mapping "${match}" in the ` +
        `"exports" field module resolution of the package at ${pjsonPath}${
          base ? ` imported from ${fileURLToPath(base)}` :
            ''}. Mapping specifiers ending in "/" is no longer supported.`,
        'DeprecationWarning',
        'DEP0155',
      );
    }

    const doubleSlashRegEx = /[/\\][/\\]/;

    function emitInvalidSegmentDeprecation(target, request, match, pjsonUrl, internal, base, isTarget) {
      if (process.noDeprecation) {
        return;
      }
      const pjsonPath = fileURLToPath(pjsonUrl);
      const double = RegExpPrototypeExec(doubleSlashRegEx, isTarget ? target : request) !== null;
      process.emitWarning(
        `Use of deprecated ${double ? 'double slash' :
          'leading or trailing slash matching'} resolving "${target}" for module ` +
          `request "${request}" ${request !== match ? `matched to "${match}" ` : ''
          }in the "${internal ? 'imports' : 'exports'}" field module resolution of the package at ${
            pjsonPath}${base ? ` imported from ${fileURLToPath(base)}` : ''}.`,
        'DeprecationWarning',
        'DEP0166',
      );
    }

    function emitLegacyIndexDeprecation(url, path, pkgPath, base, main) {
      if (process.noDeprecation) {
        return;
      }
      const format = defaultGetFormatWithoutErrors(url);
      if (format !== 'module') { return; }
      const basePath = fileURLToPath(base);
      if (!main) {
        process.emitWarning(
          `No "main" or "exports" field defined in the package.json for ${pkgPath
          } resolving the main entry point "${
            StringPrototypeSlice(path, pkgPath.length)}", imported from ${basePath
          }.\nDefault "index" lookups for the main are deprecated for ES modules.`,
          'DeprecationWarning',
          'DEP0151',
        );
      } else if (resolve(pkgPath, main) !== path) {
        process.emitWarning(
          `Package ${pkgPath} has a "main" field set to "${main}", ` +
          `excluding the full filename and extension to the resolved file at "${
            StringPrototypeSlice(path, pkgPath.length)}", imported from ${
            basePath}.\n Automatic extension resolution of the "main" field is ` +
          'deprecated for ES modules.',
          'DeprecationWarning',
          'DEP0151',
        );
      }
    }

    function legacyMainResolve(packageJSONUrl, packageConfig, base) {
      assert(isURL(packageJSONUrl));
      const pkgPath = fileURLToPath(new URL('.', packageJSONUrl));

      const baseStringified = isURL(base) ? base.href : base;

      const resolvedOption = loaderMethods.legacyMainResolve(pkgPath, packageConfig.main, baseStringified);

      const maybeMain = resolvedOption <= legacyMainResolveExtensionsIndexes.kResolvedByMainIndexNode ?
        packageConfig.main || './' : '';
      const resolvedPath = resolve(pkgPath, maybeMain + legacyMainResolveExtensions[resolvedOption]);
      const resolvedUrl = pathToFileURL(resolvedPath);

      emitLegacyIndexDeprecation(resolvedUrl, resolvedPath, pkgPath, base, packageConfig.main);

      return resolvedUrl;
    }

    const encodedSepRegEx = /%2F|%5C/i;

    function finalizeResolution(resolved, base, preserveSymlinks) {
      if (RegExpPrototypeExec(encodedSepRegEx, resolved.pathname) !== null) {
        let basePath;
        try {
          basePath = fileURLToPath(base);
        } catch {
          basePath = base;
        }
        throw new ERR_INVALID_MODULE_SPECIFIER(
          resolved.pathname, 'must not include encoded "/" or "\\" characters',
          basePath);
      }

      let path;
      try {
        path = fileURLToPath(resolved);
      } catch (err) {
        setOwnProperty(err, 'input', `${resolved}`);
        setOwnProperty(err, 'module', `${base}`);
        throw err;
      }

      const stats = loaderMethods.internalModuleStat(
        StringPrototypeEndsWith(path, '/') ? StringPrototypeSlice(path, -1) : path,
      );

      if (stats === 1) {
        let basePath;
        try {
          basePath = fileURLToPath(base);
        } catch {
          basePath = base;
        }
        throw new ERR_UNSUPPORTED_DIR_IMPORT(path, basePath, String(resolved));
      } else if (stats !== 0) {

        if (process.env.WATCH_REPORT_DEPENDENCIES && process.send) {
          process.send({ 'watch:require': [path || resolved.pathname] });
        }
        let basePath;
        try {
          basePath = fileURLToPath(base);
        } catch {
          basePath = base;
        }
        throw new ERR_MODULE_NOT_FOUND(
          path || resolved.pathname, basePath, resolved);
      }

      if (!preserveSymlinks) {

        const real = loaderMethods.realpathSync(path);
        const { search, hash } = resolved;
        resolved =
            pathToFileURL(real + (StringPrototypeEndsWith(path, sep) ? '/' : ''));
        resolved.search = search;
        resolved.hash = hash;
      }

      return resolved;
    }

    function importNotDefined(specifier, packageJSONUrl, base) {
      return new ERR_PACKAGE_IMPORT_NOT_DEFINED(
        specifier, packageJSONUrl && fileURLToPath(new URL('.', packageJSONUrl)),
        fileURLToPath(base));
    }

    function exportsNotFound(subpath, packageJSONUrl, base) {
      return new ERR_PACKAGE_PATH_NOT_EXPORTED(
        fileURLToPath(new URL('.', packageJSONUrl)), subpath,
        base && fileURLToPath(base));
    }

    function throwInvalidSubpath(request, match, packageJSONUrl, internal, base) {
      const reason = `request is not a valid match in pattern "${match}" for the "${
        internal ? 'imports' : 'exports'}" resolution of ${
        fileURLToPath(packageJSONUrl)}`;
      throw new ERR_INVALID_MODULE_SPECIFIER(request, reason,
                                             base && fileURLToPath(base));
    }

    function invalidPackageTarget(
      subpath, target, packageJSONUrl, internal, base) {
      if (typeof target === 'object' && target !== null) {
        target = JSONStringify(target, null, '');
      } else {
        target = `${target}`;
      }
      return new ERR_INVALID_PACKAGE_TARGET(
        fileURLToPath(new URL('.', packageJSONUrl)), subpath, target,
        internal, base && fileURLToPath(base));
    }

    const invalidSegmentRegEx = /(^|\\|\/)((\.|%2e)(\.|%2e)?|(n|%6e|%4e)(o|%6f|%4f)(d|%64|%44)(e|%65|%45)(_|%5f)(m|%6d|%4d)(o|%6f|%4f)(d|%64|%44)(u|%75|%55)(l|%6c|%4c)(e|%65|%45)(s|%73|%53))?(\\|\/|$)/i;
    const deprecatedInvalidSegmentRegEx = /(^|\\|\/)((\.|%2e)(\.|%2e)?|(n|%6e|%4e)(o|%6f|%4f)(d|%64|%44)(e|%65|%45)(_|%5f)(m|%6d|%4d)(o|%6f|%4f)(d|%64|%44)(u|%75|%55)(l|%6c|%4c)(e|%65|%45)(s|%73|%53))(\\|\/|$)/i;
    const patternRegEx = /\*/g;

    function resolvePackageTargetString(
      target,
      subpath,
      match,
      packageJSONUrl,
      base,
      pattern,
      internal,
      isPathMap,
      conditions,
    ) {

      if (subpath !== '' && !pattern && target[target.length - 1] !== '/') {
        throw invalidPackageTarget(match, target, packageJSONUrl, internal, base);
      }

      if (!StringPrototypeStartsWith(target, './')) {
        if (internal &&
            target[0] !== '/' &&
            !StringPrototypeStartsWith(target, '../')) {

          if (!URLCanParse(target)) {
            const exportTarget = pattern ?
              RegExpPrototypeSymbolReplace(patternRegEx, target, () => subpath) :
              target + subpath;
            return packageResolve(
              exportTarget, packageJSONUrl, conditions);
          }
        }
        throw invalidPackageTarget(match, target, packageJSONUrl, internal, base);
      }

      if (RegExpPrototypeExec(invalidSegmentRegEx, StringPrototypeSlice(target, 2)) !== null) {
        if (RegExpPrototypeExec(deprecatedInvalidSegmentRegEx, StringPrototypeSlice(target, 2)) === null) {
          if (!isPathMap) {
            const request = pattern ?
              StringPrototypeReplace(match, '*', () => subpath) :
              match + subpath;
            const resolvedTarget = pattern ?
              RegExpPrototypeSymbolReplace(patternRegEx, target, () => subpath) :
              target;
            emitInvalidSegmentDeprecation(resolvedTarget, request, match, packageJSONUrl, internal, base, true);
          }
        } else {
          throw invalidPackageTarget(match, target, packageJSONUrl, internal, base);
        }
      }

      const resolved = new URL(target, packageJSONUrl);
      const resolvedPath = resolved.pathname;
      const packagePath = new URL('.', packageJSONUrl).pathname;

      if (!StringPrototypeStartsWith(resolvedPath, packagePath)) {
        throw invalidPackageTarget(match, target, packageJSONUrl, internal, base);
      }

      if (subpath === '') { return resolved; }

      if (RegExpPrototypeExec(invalidSegmentRegEx, subpath) !== null) {
        const request = pattern ? StringPrototypeReplace(match, '*', () => subpath) : match + subpath;
        if (RegExpPrototypeExec(deprecatedInvalidSegmentRegEx, subpath) === null) {
          if (!isPathMap) {
            const resolvedTarget = pattern ?
              RegExpPrototypeSymbolReplace(patternRegEx, target, () => subpath) :
              target;
            emitInvalidSegmentDeprecation(resolvedTarget, request, match, packageJSONUrl, internal, base, false);
          }
        } else {
          throwInvalidSubpath(request, match, packageJSONUrl, internal, base);
        }
      }

      if (pattern) {
        return new URL(
          RegExpPrototypeSymbolReplace(patternRegEx, resolved.href, () => subpath),
        );
      }

      return new URL(subpath, resolved);
    }

    function isArrayIndex(key) {
      const keyNum = +key;
      if (`${keyNum}` !== key) { return false; }
      return keyNum >= 0 && keyNum < 0xFFFF_FFFF;
    }

    function resolvePackageTarget(packageJSONUrl, target, subpath, packageSubpath,
                                  base, pattern, internal, isPathMap, conditions) {
      if (typeof target === 'string') {
        return resolvePackageTargetString(
          target, subpath, packageSubpath, packageJSONUrl, base, pattern, internal,
          isPathMap, conditions);
      } else if (ArrayIsArray(target)) {
        if (target.length === 0) {
          return null;
        }

        let lastException;
        for (let i = 0; i < target.length; i++) {
          const targetItem = target[i];
          let resolveResult;
          try {
            resolveResult = resolvePackageTarget(
              packageJSONUrl, targetItem, subpath, packageSubpath, base, pattern,
              internal, isPathMap, conditions);
          } catch (e) {
            lastException = e;
            if (e.code === 'ERR_INVALID_PACKAGE_TARGET') {
              continue;
            }
            throw e;
          }
          if (resolveResult === undefined) {
            continue;
          }
          if (resolveResult === null) {
            lastException = null;
            continue;
          }
          return resolveResult;
        }
        if (lastException == null) {
          return lastException;
        }
        throw lastException;
      } else if (typeof target === 'object' && target !== null) {
        const keys = ObjectGetOwnPropertyNames(target);
        for (let i = 0; i < keys.length; i++) {
          const key = keys[i];
          if (isArrayIndex(key)) {
            throw new ERR_INVALID_PACKAGE_CONFIG(
              fileURLToPath(packageJSONUrl), base,
              '"exports" cannot contain numeric property keys.');
          }
        }
        for (let i = 0; i < keys.length; i++) {
          const key = keys[i];
          if (key === 'default' || conditions.has(key)) {
            const conditionalTarget = target[key];
            const resolveResult = resolvePackageTarget(
              packageJSONUrl, conditionalTarget, subpath, packageSubpath, base,
              pattern, internal, isPathMap, conditions);
            if (resolveResult === undefined) { continue; }
            return resolveResult;
          }
        }
        return undefined;
      } else if (target === null) {
        return null;
      }
      throw invalidPackageTarget(packageSubpath, target, packageJSONUrl, internal,
                                 base);
    }

    function isConditionalExportsMainSugar(exports, packageJSONUrl, base) {
      if (typeof exports === 'string' || ArrayIsArray(exports)) { return true; }
      if (typeof exports !== 'object' || exports === null) { return false; }

      const keys = ObjectGetOwnPropertyNames(exports);
      let isConditionalSugar = false;
      let i = 0;
      for (let j = 0; j < keys.length; j++) {
        const key = keys[j];
        const curIsConditionalSugar = key === '' || key[0] !== '.';
        if (i++ === 0) {
          isConditionalSugar = curIsConditionalSugar;
        } else if (isConditionalSugar !== curIsConditionalSugar) {
          throw new ERR_INVALID_PACKAGE_CONFIG(
            fileURLToPath(packageJSONUrl), base,
            '"exports" cannot contain some keys starting with \'.\' and some not.' +
            ' The exports object must either be an object of package subpath keys' +
            ' or an object of main entry condition name keys only.');
        }
      }
      return isConditionalSugar;
    }

    function packageExportsResolve(
      packageJSONUrl, packageSubpath, packageConfig, base, conditions) {
      let { exports } = packageConfig;
      if (isConditionalExportsMainSugar(exports, packageJSONUrl, base)) {
        exports = { '.': exports };
      }

      if (ObjectPrototypeHasOwnProperty(exports, packageSubpath) &&
          !StringPrototypeIncludes(packageSubpath, '*') &&
          !StringPrototypeEndsWith(packageSubpath, '/')) {
        const target = exports[packageSubpath];
        const resolveResult = resolvePackageTarget(
          packageJSONUrl, target, '', packageSubpath, base, false, false, false,
          conditions,
        );

        if (resolveResult == null) {
          throw exportsNotFound(packageSubpath, packageJSONUrl, base);
        }

        return resolveResult;
      }

      let bestMatch = '';
      let bestMatchSubpath;
      const keys = ObjectGetOwnPropertyNames(exports);
      for (let i = 0; i < keys.length; i++) {
        const key = keys[i];
        const patternIndex = StringPrototypeIndexOf(key, '*');
        if (patternIndex !== -1 &&
            StringPrototypeStartsWith(packageSubpath,
                                      StringPrototypeSlice(key, 0, patternIndex))) {

          if (StringPrototypeEndsWith(packageSubpath, '/')) {
            emitTrailingSlashPatternDeprecation(packageSubpath, packageJSONUrl,
                                                base);
          }
          const patternTrailer = StringPrototypeSlice(key, patternIndex + 1);
          if (packageSubpath.length >= key.length &&
              StringPrototypeEndsWith(packageSubpath, patternTrailer) &&
              patternKeyCompare(bestMatch, key) === 1 &&
              StringPrototypeLastIndexOf(key, '*') === patternIndex) {
            bestMatch = key;
            bestMatchSubpath = StringPrototypeSlice(
              packageSubpath, patternIndex,
              packageSubpath.length - patternTrailer.length);
          }
        }
      }

      if (bestMatch) {
        const target = exports[bestMatch];
        const resolveResult = resolvePackageTarget(
          packageJSONUrl,
          target,
          bestMatchSubpath,
          bestMatch,
          base,
          true,
          false,
          StringPrototypeEndsWith(packageSubpath, '/'),
          conditions);

        if (resolveResult == null) {
          throw exportsNotFound(packageSubpath, packageJSONUrl, base);
        }
        return resolveResult;
      }

      throw exportsNotFound(packageSubpath, packageJSONUrl, base);
    }

    function patternKeyCompare(a, b) {
      const aPatternIndex = StringPrototypeIndexOf(a, '*');
      const bPatternIndex = StringPrototypeIndexOf(b, '*');
      const baseLenA = aPatternIndex === -1 ? a.length : aPatternIndex + 1;
      const baseLenB = bPatternIndex === -1 ? b.length : bPatternIndex + 1;
      if (baseLenA > baseLenB) { return -1; }
      if (baseLenB > baseLenA) { return 1; }
      if (aPatternIndex === -1) { return 1; }
      if (bPatternIndex === -1) { return -1; }
      if (a.length > b.length) { return -1; }
      if (b.length > a.length) { return 1; }
      return 0;
    }

    function packageImportsResolve(name, base, conditions) {
      if (name === '#' || StringPrototypeEndsWith(name, '/')) {
        const reason = 'is not a valid internal imports specifier name';
        throw new ERR_INVALID_MODULE_SPECIFIER(name, reason, fileURLToPath(base));
      }
      let packageJSONUrl;
      const packageConfig = packageJsonReader.getPackageScopeConfig(base);
      if (packageConfig.exists) {
        packageJSONUrl = pathToFileURL(packageConfig.pjsonPath);
        const imports = packageConfig.imports;
        if (imports) {
          if (ObjectPrototypeHasOwnProperty(imports, name) &&
              !StringPrototypeIncludes(name, '*')) {
            const resolveResult = resolvePackageTarget(
              packageJSONUrl, imports[name], '', name, base, false, true, false,
              conditions,
            );
            if (resolveResult != null) {
              return resolveResult;
            }
          } else {
            let bestMatch = '';
            let bestMatchSubpath;
            const keys = ObjectGetOwnPropertyNames(imports);
            for (let i = 0; i < keys.length; i++) {
              const key = keys[i];
              const patternIndex = StringPrototypeIndexOf(key, '*');
              if (patternIndex !== -1 &&
                  StringPrototypeStartsWith(name,
                                            StringPrototypeSlice(key, 0,
                                                                 patternIndex))) {
                const patternTrailer = StringPrototypeSlice(key, patternIndex + 1);
                if (name.length >= key.length &&
                    StringPrototypeEndsWith(name, patternTrailer) &&
                    patternKeyCompare(bestMatch, key) === 1 &&
                    StringPrototypeLastIndexOf(key, '*') === patternIndex) {
                  bestMatch = key;
                  bestMatchSubpath = StringPrototypeSlice(
                    name, patternIndex, name.length - patternTrailer.length);
                }
              }
            }

            if (bestMatch) {
              const target = imports[bestMatch];
              const resolveResult = resolvePackageTarget(packageJSONUrl, target,
                                                         bestMatchSubpath,
                                                         bestMatch, base, true,
                                                         true, false, conditions);
              if (resolveResult != null) {
                return resolveResult;
              }
            }
          }
        }
      }
      throw importNotDefined(name, packageJSONUrl, base);
    }

    function packageResolve(specifier, base, conditions) {

      if (BuiltinModule.canBeRequiredWithoutScheme(specifier)) {
        return new URL('node:' + specifier);
      }

      let packageJSONUrl, packageJSONPath, packageSubpath;

      if (hasPackageMap()) {

        const parentPath = fileURLToPath(base);
        const mapped = packageMapResolve(specifier, parentPath);
        if (mapped === undefined) {
          throw new ERR_MODULE_NOT_FOUND(specifier, fileURLToPath(base), null);
        }
        const { packagePath, subpath } = mapped;
        packageJSONPath = join(packagePath, 'package.json');
        packageJSONUrl = pathToFileURL(packageJSONPath);
        packageSubpath = subpath;
      } else {

        ({ packageJSONUrl, packageJSONPath, packageSubpath } =
          packageJsonReader.getPackageJSONURL(specifier, base));
      }

      const packageConfig = packageJsonReader.read(packageJSONPath, {
        __proto__: null, specifier, base, isESM: true,
      });

      if (packageConfig.exports != null) {
        return packageExportsResolve(
          packageJSONUrl, packageSubpath, packageConfig, base, conditions);
      }
      if (packageSubpath === '.') {
        return legacyMainResolve(packageJSONUrl, packageConfig, base);
      }

      return new URL(packageSubpath, packageJSONUrl);
    }

    function isBareSpecifier(specifier) {
      return specifier[0] && specifier[0] !== '/' && specifier[0] !== '.';
    }

    function isRelativeSpecifier(specifier) {
      if (specifier[0] === '.') {
        if (specifier.length === 1 || specifier[1] === '/') { return true; }
        if (specifier[1] === '.') {
          if (specifier.length === 2 || specifier[2] === '/') { return true; }
        }
      }
      return false;
    }

    function shouldBeTreatedAsRelativeOrAbsolutePath(specifier) {
      if (specifier === '') { return false; }
      if (specifier[0] === '/') { return true; }
      return isRelativeSpecifier(specifier);
    }

    function moduleResolve(specifier, base, conditions, preserveSymlinks) {
      const protocol = typeof base === 'string' ?
        StringPrototypeSlice(base, 0, StringPrototypeIndexOf(base, ':') + 1) :
        base.protocol;
      const isData = protocol === 'data:';

      let resolved;
      if (shouldBeTreatedAsRelativeOrAbsolutePath(specifier)) {
        try {
          resolved = new URL(specifier, base);
        } catch (cause) {
          const error = new ERR_UNSUPPORTED_RESOLVE_REQUEST(specifier, base);
          setOwnProperty(error, 'cause', cause);
          throw error;
        }
      } else if (protocol === 'file:' && specifier[0] === '#') {
        resolved = packageImportsResolve(specifier, base, conditions);
      } else {
        const url = URLParse(specifier);
        if (url !== null) {
          resolved = url;
        } else {
          if (isData && !BuiltinModule.canBeRequiredWithoutScheme(specifier)) {
            const error = new ERR_UNSUPPORTED_RESOLVE_REQUEST(specifier, base);
            setOwnProperty(error, 'cause', new ERR_INVALID_URL(specifier));
            throw error;
          }
          resolved = packageResolve(specifier, base, conditions);
        }
      }
      if (resolved.protocol !== 'file:') {
        return resolved;
      }
      return finalizeResolution(resolved, base, preserveSymlinks);
    }

    function resolveAsCommonJS(specifier, parentURL) {
      try {
        const { Module: CJSModule } = require('internal/modules/cjs/loader');
        const parent = fileURLToPath(parentURL);
        const tmpModule = new CJSModule(parent, null);
        tmpModule.paths = CJSModule._nodeModulePaths(parent);

        let found = CJSModule._resolveFilename(specifier, tmpModule, false);

        if (isRelativeSpecifier(specifier)) {
          const foundURL = pathToFileURL(found).pathname;
          found = relativePosixPath(
            StringPrototypeSlice(parentURL, 'file://'.length, StringPrototypeLastIndexOf(parentURL, '/')),
            foundURL);

          if (!StringPrototypeStartsWith(found, '../')) {
            found = `./${found}`;
          }
        } else if (isBareSpecifier(specifier)) {

          const i = StringPrototypeIndexOf(specifier, '/');
          const pkg = i === -1 ? specifier : StringPrototypeSlice(specifier, 0, i);
          const needle = `${sep}node_modules${sep}${pkg}${sep}`;
          const index = StringPrototypeLastIndexOf(found, needle);
          if (index !== -1) {
            found = pkg + '/' + ArrayPrototypeJoin(
              ArrayPrototypeMap(
                StringPrototypeSplit(StringPrototypeSlice(found, index + needle.length), sep),

                encodeURIComponent,
              ),
              '/',
            );
          } else {
            found = `${pathToFileURL(found)}`;
          }
        }
        return found;
      } catch {
        return false;
      }
    }

    function throwIfInvalidParentURL(parentURL) {
      if (parentURL === undefined) {
        return;
      }
      if (typeof parentURL !== 'string' && !isURL(parentURL)) {
        throw new ERR_INVALID_ARG_TYPE('parentURL', ['string', 'URL'], parentURL);
      }
    }

    function defaultResolve(specifier, context = kEmptyObject) {
      let { parentURL, conditions } = context;
      throwIfInvalidParentURL(parentURL);

      let parsedParentURL;
      if (parentURL) {
        parsedParentURL = URLParse(parentURL);
      }

      let parsed, protocol;
      if (shouldBeTreatedAsRelativeOrAbsolutePath(specifier)) {
        parsed = URLParse(specifier, parsedParentURL);
      } else {
        parsed = URLParse(specifier);
      }

      if (parsed != null) {

        protocol = parsed.protocol;

        if (protocol === 'data:') {
          return { __proto__: null, url: parsed.href };
        }
      }

      protocol ??= parsed?.protocol;
      if (protocol === 'node:') { return { __proto__: null, url: specifier }; }

      const isMain = parentURL === undefined;
      if (isMain) {
        parentURL = getCWDURL().href;

        if (getOptionValue('--input-type')) { throw new ERR_INPUT_TYPE_NOT_ALLOWED(); }
      }

      conditions = getConditionsSet(conditions);
      let url;
      try {
        url = moduleResolve(
          specifier,
          parentURL,
          conditions,
          isMain ? getOptionValue('--preserve-symlinks-main') : getOptionValue('--preserve-symlinks'),
        );
      } catch (error) {

        if (error.code === 'ERR_MODULE_NOT_FOUND' ||
            error.code === 'ERR_UNSUPPORTED_DIR_IMPORT') {
          if (StringPrototypeStartsWith(specifier, 'file://')) {
            specifier = fileURLToPath(specifier);
          }
          decorateErrorWithCommonJSHints(error, specifier, parentURL);
        }
        throw error;
      }

      return {
        __proto__: null,

        url: url.href,
        format: defaultGetFormatWithoutErrors(url, context),
      };
    }

    function decorateErrorWithCommonJSHints(error, specifier, parentURL) {
      const found = resolveAsCommonJS(specifier, parentURL);
      if (found && found !== specifier) {

        const endOfFirstLine = StringPrototypeIndexOf(error.stack, '\n');
        const hint = `Did you mean to import ${JSONStringify(found)}?`;
        error.stack =
          StringPrototypeSlice(error.stack, 0, endOfFirstLine) + '\n' +
          hint +
          StringPrototypeSlice(error.stack, endOfFirstLine);
        error.message += `\n${hint}`;
      }
    }

    module.exports = {
      decorateErrorWithCommonJSHints,
      defaultResolve,
      encodedSepRegEx,
      legacyMainResolve,
      packageExportsResolve,
      packageImportsResolve,
      packageResolve,
      throwIfInvalidParentURL,
    };
  },

  "internal/modules/esm/get_format": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ObjectPrototypeHasOwnProperty,
      RegExpPrototypeExec,
      SafeSet,
      StringPrototypeCharCodeAt,
      StringPrototypeIncludes,
      StringPrototypeSlice,
    } = primordials;
    const { getOptionValue } = require('internal/options');
    const { getValidatedPath } = require('internal/fs/utils');
    const { internal: internalConstants } = internalBinding('constants');

    const extensionFormatMap = {
      '__proto__': null,
      '.cjs': 'commonjs',
      '.js': 'module',
      '.json': 'json',
      '.mjs': 'module',
      '.wasm': 'wasm',
      get '.node'() { return getOptionValue('--experimental-addon-modules') ? 'addon' : undefined; },
      get '.ts'() { return typeScript('module-typescript'); },
      get '.mts'() { return typeScript('module-typescript'); },
      get '.cts'() { return typeScript('commonjs-typescript'); },
    };

    const typeScript = (format) => (getOptionValue('--strip-types') ? format : undefined);

    const initializeExtensionFormatMap = () => {};

    function mimeToFormat(mime) {
      if (
        RegExpPrototypeExec(
          /^\s*(text|application)\/javascript\s*(;\s*charset=utf-?8\s*)?$/i,
          mime,
        ) !== null
      ) { return 'module'; }
      if (mime === 'application/json') { return 'json'; }
      if (mime === 'application/wasm') { return 'wasm'; }
      if (
        getOptionValue('--experimental-import-text') &&
        RegExpPrototypeExec(
          /^\s*text\/plain\s*(;\s*charset=utf-?8\s*)?$/i,
          mime,
        ) !== null
      ) { return 'text'; }
      return null;
    }

    function getFormatOfExtensionlessFile(url) {
      const path = getValidatedPath(url);
      const { loaderMethods } = require('internal/modules/helpers');
      switch (loaderMethods.getFormatOfExtensionlessFile(path)) {
        case internalConstants.EXTENSIONLESS_FORMAT_WASM:
          return 'wasm';
        default:
          return 'module';
      }
    }
    const { containsModuleSyntax } = internalBinding('contextify');
    const { getPackageScopeConfig, getPackageType } = require('internal/modules/package_json_reader');
    const { fileURLToPath } = require('internal/url');
    const { ERR_UNKNOWN_FILE_EXTENSION } = require('internal/errors').codes;

    const protocolHandlers = {
      '__proto__': null,
      'data:': getDataProtocolModuleFormat,
      'file:': getFileProtocolModuleFormat,
      'node:'() { return 'builtin'; },
    };

    function detectModuleFormat(source, url) {
      const detectModule = getOptionValue('--experimental-detect-module');
      if (!source) { return detectModule ? null : 'commonjs'; }
      if (!detectModule) { return 'commonjs'; }
      return containsModuleSyntax(`${source}`, fileURLToPath(url), url) ? 'module' : 'commonjs';
    }

    function getDataProtocolModuleFormat(parsed) {
      const { 1: mime } = RegExpPrototypeExec(
        /^([^/]+\/[^;,]+)(?:;[^,]*)?,/,
        parsed.pathname,
      ) || [ null, null, null ];

      return mimeToFormat(mime);
    }

    const DOT_CODE = 46;
    const SLASH_CODE = 47;

    function extname(url) {
      const { pathname } = url;
      for (let i = pathname.length - 1; i > 0; i--) {
        switch (StringPrototypeCharCodeAt(pathname, i)) {
          case SLASH_CODE:
            return '';

          case DOT_CODE:
            return StringPrototypeCharCodeAt(pathname, i - 1) === SLASH_CODE ? '' : StringPrototypeSlice(pathname, i);
        }
      }
      return '';
    }

    function underNodeModules(url) {
      if (url.protocol !== 'file:') { return false; }

      return StringPrototypeIncludes(url.pathname, '/node_modules/');
    }

    let typelessPackageJsonFilesWarnedAbout;
    function warnTypelessPackageJsonFile(pjsonPath, url) {
      typelessPackageJsonFilesWarnedAbout ??= new SafeSet();
      if (!underNodeModules(url) && !typelessPackageJsonFilesWarnedAbout.has(pjsonPath)) {
        const warning = `Module type of ${url} is not specified and it doesn't parse as CommonJS.\n` +
          'Reparsing as ES module because module syntax was detected. This incurs a performance overhead.\n' +
          `To eliminate this warning, add "type": "module" to ${pjsonPath}.`;
        process.emitWarning(warning, {
          code: 'MODULE_TYPELESS_PACKAGE_JSON',
        });
        typelessPackageJsonFilesWarnedAbout.add(pjsonPath);
      }
    }

    function getFileProtocolModuleFormat(url, context = { __proto__: null }, ignoreErrors) {
      const { source } = context;
      const ext = extname(url);

      if (ext === '.js') {
        const { type: packageType, pjsonPath, exists: foundPackageJson } = getPackageScopeConfig(url);
        if (packageType !== 'none') {
          return packageType;
        }

        const format = detectModuleFormat(source, url);
        if (format === 'module' && foundPackageJson) {

          warnTypelessPackageJsonFile(pjsonPath, url);
        }
        return format;
      }
      if (ext === '.ts' && getOptionValue('--strip-types')) {
        const { type: packageType, pjsonPath, exists: foundPackageJson } = getPackageScopeConfig(url);
        if (packageType !== 'none') {
          return `${packageType}-typescript`;
        }

        if (!source) { return null; }
        const { stringify } = require('internal/modules/helpers');
        const { stripTypeScriptModuleTypes } = require('internal/modules/typescript');
        const stringifiedSource = stringify(source);
        const parsedSource = stripTypeScriptModuleTypes(stringifiedSource, fileURLToPath(url));
        const detectedFormat = detectModuleFormat(parsedSource, url);
        const format = `${detectedFormat}-typescript`;
        if (format === 'module-typescript' && foundPackageJson) {

          warnTypelessPackageJsonFile(pjsonPath, url);
        }
        return format;
      }

      if (ext === '') {
        const packageType = getPackageType(url);
        if (packageType === 'module') {
          return getFormatOfExtensionlessFile(url);
        }
        if (packageType !== 'none') {
          return packageType;
        }

        if (!source) {
          return null;
        }
        const format = getFormatOfExtensionlessFile(url);
        if (format === 'wasm') {
          return format;
        }
        return detectModuleFormat(source, url);
      }

      const format = extensionFormatMap[ext];
      if (format) { return format; }

      if (ignoreErrors) { return undefined; }
      const filepath = fileURLToPath(url);
      throw new ERR_UNKNOWN_FILE_EXTENSION(ext, filepath);
    }

    function isExperimentalTextImport(importAttributes) {
      return getOptionValue('--experimental-import-text') &&
        importAttributes?.type === 'text';
    }

    function defaultGetFormatWithoutErrors(url, context) {
      if (isExperimentalTextImport(context?.importAttributes)) {
        return 'text';
      }

      const protocol = url.protocol;
      if (!ObjectPrototypeHasOwnProperty(protocolHandlers, protocol)) {
        return null;
      }
      return protocolHandlers[protocol](url, context, true);
    }

    function defaultGetFormat(url, context) {
      if (isExperimentalTextImport(context?.importAttributes)) {
        return 'text';
      }

      const protocol = url.protocol;
      if (!ObjectPrototypeHasOwnProperty(protocolHandlers, protocol)) {
        return null;
      }
      return protocolHandlers[protocol](url, context, false);
    }

    module.exports = {
      defaultGetFormat,
      defaultGetFormatWithoutErrors,
      extensionFormatMap,
      extname,
      initializeExtensionFormatMap,
    };
  },

  "internal/modules/esm/assert": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeFilter,
      ArrayPrototypeIncludes,
      ArrayPrototypePush,
      ObjectKeys,
      ObjectPrototypeHasOwnProperty,
      ObjectValues,
    } = primordials;
    const { validateString } = require('internal/validators');
    const { getOptionValue } = require('internal/options');

    const {
      ERR_IMPORT_ATTRIBUTE_TYPE_INCOMPATIBLE,
      ERR_IMPORT_ATTRIBUTE_MISSING,
      ERR_IMPORT_ATTRIBUTE_UNSUPPORTED,
    } = require('internal/errors').codes;

    const kImplicitTypeAttribute = 'javascript';

    const formatTypeMap = {
      '__proto__': null,
      'builtin': kImplicitTypeAttribute,
      'commonjs': kImplicitTypeAttribute,
      'json': 'json',
      'module': kImplicitTypeAttribute,
      'wasm': kImplicitTypeAttribute,
    };

    const supportedTypeAttributes = ArrayPrototypeFilter(
      ObjectValues(formatTypeMap),
      (type) => type !== kImplicitTypeAttribute);

    let importAttributesInitialized = false;

    function initializeImportAttributes() {
      if (importAttributesInitialized) {
        return;
      }

      importAttributesInitialized = true;

      if (getOptionValue('--experimental-import-text')) {
        formatTypeMap.text = 'text';
        ArrayPrototypePush(supportedTypeAttributes, 'text');
      }
    }

    function validateAttributes(url, format,
                                importAttributes = { __proto__: null }) {
      initializeImportAttributes();

      const keys = ObjectKeys(importAttributes);
      for (let i = 0; i < keys.length; i++) {
        if (keys[i] !== 'type') {
          throw new ERR_IMPORT_ATTRIBUTE_UNSUPPORTED(keys[i], importAttributes[keys[i]], url);
        }
      }
      const validType = formatTypeMap[format];

      switch (validType) {
        case undefined:

          return true;

        case kImplicitTypeAttribute:

          if (!ObjectPrototypeHasOwnProperty(importAttributes, 'type')) {
            return true;
          }
          return handleInvalidType(url, importAttributes.type);

        case importAttributes.type:

          return true;

        default:

          if (!ObjectPrototypeHasOwnProperty(importAttributes, 'type')) {

            throw new ERR_IMPORT_ATTRIBUTE_MISSING(url, 'type', validType);
          }
          return handleInvalidType(url, importAttributes.type);
      }
    }

    function handleInvalidType(url, type) {

      validateString(type, 'type');

      if (!ArrayPrototypeIncludes(supportedTypeAttributes, type)) {
        throw new ERR_IMPORT_ATTRIBUTE_UNSUPPORTED('type', type, url);
      }

      throw new ERR_IMPORT_ATTRIBUTE_TYPE_INCOMPATIBLE(url, type);
    }

    module.exports = {
      kImplicitTypeAttribute,
      validateAttributes,
    };
  },

  "internal/modules/esm/create_dynamic_module": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeJoin,
      ArrayPrototypeMap,
      JSONStringify,
      SafeSet,
    } = primordials;

    let debug = require('internal/util/debuglog').debuglog('esm', (fn) => {
      debug = fn;
    });

    function createImport(impt, index) {
      const imptPath = JSONStringify(impt);
      return `import * as $import_${index} from ${imptPath};
import.meta.imports[${imptPath}] = $import_${index};`;
    }

    function createExport(expt, index) {
      const nameStringLit = JSONStringify(expt);
      return `let $export_${index};
export { $export_${index} as ${nameStringLit} };
import.meta.exports[${nameStringLit}] = {
  get: () => $export_${index},
  set: (v) => $export_${index} = v,
};`;
    }

    const createDynamicModule = (imports, exports, url = '', evaluate) => {
      debug('creating ESM facade for %s with exports: %j', url, exports);
      const source = `
${ArrayPrototypeJoin(ArrayPrototypeMap(imports, createImport), '\n')}
${ArrayPrototypeJoin(ArrayPrototypeMap(exports, createExport), '\n')}
import.meta.done();
`;
      const {
        registerModule, compileSourceTextModule, SourceTextModuleTypes: { kFacade },
      } = require('internal/modules/esm/utils');
      const m = compileSourceTextModule(`${url}`, source, kFacade);

      const readyfns = new SafeSet();

      const reflect = {
        exports: { __proto__: null },
        onReady: (cb) => { readyfns.add(cb); },
      };

      if (imports.length) {
        reflect.imports = { __proto__: null };
      }
      registerModule(m, {
        __proto__: null,
        initializeImportMeta: (meta, wrap) => {
          meta.exports = reflect.exports;
          if (reflect.imports) {
            meta.imports = reflect.imports;
          }
          meta.done = () => {
            evaluate(reflect);
            reflect.onReady = (cb) => cb(reflect);
            for (const fn of readyfns) {
              readyfns.delete(fn);
              fn(reflect);
            }
          };
        },
      });

      return {
        module: m,
        reflect,
      };
    };

    module.exports = createDynamicModule;
  },

  "internal/modules/esm/load": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      RegExpPrototypeExec,
    } = primordials;
    const {
      kEmptyObject,
    } = require('internal/util');

    const { defaultGetFormat } = require('internal/modules/esm/get_format');
    const { validateAttributes, emitImportAssertionWarning } = require('internal/modules/esm/assert');
    const { loaderMethods } = require('internal/modules/helpers');

    const { Buffer: { from: BufferFrom } } = require('buffer');

    const { URL } = require('internal/url');
    const {
      ERR_INVALID_URL,
      ERR_UNKNOWN_MODULE_FORMAT,
      ERR_UNSUPPORTED_ESM_URL_SCHEME,
    } = require('internal/errors').codes;

    function getSourceSync(url, context) {
      const { protocol, href } = url;
      const responseURL = href;
      let source;
      if (protocol === 'file:') {

        source = loaderMethods.readFileSync(url);
      } else if (protocol === 'data:') {
        const { dataURLProcessor } = require('internal/data_url');
        const result = dataURLProcessor(url);
        if (result === 'failure') {
          throw new ERR_INVALID_URL(responseURL);
        }
        source = BufferFrom(result.body);
      } else {
        const supportedSchemes = ['file', 'data'];
        throw new ERR_UNSUPPORTED_ESM_URL_SCHEME(url, supportedSchemes);
      }
      return { __proto__: null, responseURL, source };
    }

    function defaultLoad(url, context = kEmptyObject) {
      let responseURL = url;
      let {
        importAttributes,
        format,
        source,
      } = context;

      if (importAttributes == null && !('importAttributes' in context) && 'importAssertions' in context) {
        emitImportAssertionWarning();
        importAttributes = context.importAssertions;

        context = {
          ...context,
          importAttributes,
        };
      }

      const urlInstance = new URL(url);

      throwIfUnsupportedURLScheme(urlInstance);

      if (urlInstance.protocol === 'node:') {
        source = null;
        format ??= 'builtin';
      } else if (format === 'addon') {

        source = null;
      } else if (format !== 'commonjs') {
        if (source == null) {
          ({ responseURL, source } = getSourceSync(urlInstance, context));
          context = { __proto__: context, source };
        }

        if (format == null) {

          format = defaultGetFormat(urlInstance, context);

          if (format === 'commonjs') {

            source = null;
          }
        }
      }

      validateAttributes(url, format, importAttributes);

      return {
        __proto__: null,
        format,
        responseURL,
        source,
      };
    }

    function defaultLoadSync(url, context = kEmptyObject) {
      let responseURL = url;
      const { importAttributes } = context;
      let {
        format,
        source,
      } = context;

      const urlInstance = new URL(url);

      throwIfUnsupportedURLScheme(urlInstance, false);

      if (urlInstance.protocol === 'node:') {
        source = null;
        format ??= 'builtin';
      } else if (format === 'addon') {

        source = null;
      } else {
        if (source == null) {
          ({ responseURL, source } = getSourceSync(urlInstance, context));
          context = { __proto__: context, source };
        }

        format ??= defaultGetFormat(urlInstance, context);
      }
      validateAttributes(url, format, importAttributes);

      return {
        __proto__: null,
        format,
        responseURL,
        source,
      };
    }

    function throwIfUnsupportedURLScheme(parsed) {

      const protocol = parsed?.protocol;
      if (
        protocol &&
        protocol !== 'file:' &&
        protocol !== 'data:' &&
        protocol !== 'node:' &&
        (
          protocol !== 'https:' &&
          protocol !== 'http:'
        )
      ) {
        const schemes = ['file', 'data', 'node'];
        throw new ERR_UNSUPPORTED_ESM_URL_SCHEME(parsed, schemes);
      }
    }

    function throwUnknownModuleFormat(url, format) {
      const dataUrl = RegExpPrototypeExec(
        /^data:([^/]+\/[^;,]+)(?:;[^,]*)?,/,
        url,
      );

      throw new ERR_UNKNOWN_MODULE_FORMAT(
        dataUrl ? dataUrl[1] : format,
        url);
    }

    module.exports = {
      defaultLoad,
      defaultLoadSync,
      getSourceSync,
      throwUnknownModuleFormat,
    };
  },

  "internal/modules/esm/loader": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeJoin,
      ArrayPrototypeMap,
      ArrayPrototypeReduce,
      FunctionPrototypeCall,
      JSONStringify,
      ObjectSetPrototypeOf,
      Promise,
      PromisePrototypeThen,
      RegExpPrototypeSymbolReplace,
      encodeURIComponent,
      hardenRegExp,
    } = primordials;

    const { LoadCache, ResolveCache } = require('internal/modules/esm/module_map');
    const { ModuleJob, ModuleJobSync } = require('internal/modules/esm/module_job');

    const {
      kIsExecuting,
      kRequiredModuleSymbol,
    } = require('internal/modules/cjs/loader');
    const { imported_cjs_symbol } = internalBinding('symbols');

    const assert = require('internal/assert');
    const {
      ERR_REQUIRE_CYCLE_MODULE,
      ERR_REQUIRE_ESM,
      ERR_REQUIRE_ESM_RACE_CONDITION,
      ERR_UNKNOWN_MODULE_FORMAT,
    } = require('internal/errors').codes;
    const { getOptionValue } = require('internal/options');
    const { isURL, pathToFileURL } = require('internal/url');
    const {
      getDeprecationWarningEmitter,
      kEmptyObject,
    } = require('internal/util');
    const {
      compileSourceTextModule,
      SourceTextModuleTypes: { kUser },
      getDefaultConditions,
      shouldSpawnLoaderHookWorker,
      requestTypes: { kImportInRequiredESM, kRequireInImportedCJS, kImportInImportedESM },
    } = require('internal/modules/esm/utils');

    const { kImplicitTypeAttribute } = require('internal/modules/esm/assert');
    const {
      ModuleWrap,
      kEvaluated,
      kEvaluating,
      kEvaluationPhase,
      kInstantiated,
      kUninstantiated,
      kErrored,
      kSourcePhase,
      throwIfPromiseRejected,
      setImportMetaResolveInitializer,
    } = internalBinding('module_wrap');
    const {
      urlToFilename,
    } = require('internal/modules/helpers');
    const {
      resolveHooks: syncResolveHooks,
      resolveWithHooks: resolveWithSyncHooks,
      loadHooks: syncLoadHooks,
      loadWithHooks: loadWithSyncHooks,
      validateLoadSloppy,
    } = require('internal/modules/customization_hooks');

    const { tracingChannel } = require('diagnostics_channel');
    const onImport = tracingChannel('module.import');

    let debug = require('internal/util/debuglog').debuglog('esm', (fn) => {
      debug = fn;
    });

    const { isPromise } = require('internal/util/types');

    const { translators } = require('internal/modules/esm/translators');
    const { defaultResolve } = require('internal/modules/esm/resolve');
    const { defaultLoadSync, throwUnknownModuleFormat } = require('internal/modules/esm/load');

    class ModuleLoader {

      #defaultConditions = getDefaultConditions();

      #resolveCache = new ResolveCache();

      loadCache = new LoadCache();

      isForAsyncLoaderHookWorker = false;

      #asyncLoaderHooks;

      constructor(asyncLoaderHooks) {
        this.#setAsyncLoaderHooks(asyncLoaderHooks);
      }

      #setAsyncLoaderHooks(asyncLoaderHooks) {
        this.#asyncLoaderHooks = asyncLoaderHooks;
        if (asyncLoaderHooks) {
          this.isForAsyncLoaderHookWorker = asyncLoaderHooks.isForAsyncLoaderHookWorker;
        } else {
          this.isForAsyncLoaderHookWorker = false;
        }
      }

      createModuleWrap(source, url, context = kEmptyObject) {
        return compileSourceTextModule(url, source, kUser, context);
      }

      async executeModuleJob(url, wrap, isEntryPoint = false) {
        const module = await onImport.tracePromise(async () => {
          const job = new ModuleJob(this, url, undefined, wrap, kEvaluationPhase, false, false, kImportInImportedESM);
          this.loadCache.set(url, undefined, job);
          const { module } = await job.run(isEntryPoint);
          return module;
        }, {
          __proto__: null,
          parentURL: '<eval>',
          url,
        });

        return {
          __proto__: null,
          namespace: module.getNamespace(),
          module,
        };
      }

      eval(source, url, isEntryPoint = false) {
        const context = isEntryPoint ? { isMain: true } : undefined;
        const wrap = this.createModuleWrap(source, url, context);
        return this.executeModuleJob(url, wrap, isEntryPoint);
      }

      importSyncForRequire(mod, filename, source, isMain, parent) {
        const url = pathToFileURL(filename).href;
        if (!getOptionValue('--require-module')) {
          throw new ERR_REQUIRE_ESM(url, true);
        }

        let job = this.loadCache.get(url, kImplicitTypeAttribute);

        debug('importSyncForRequire', parent?.filename, '->', filename, job);
        if (job !== undefined) {
          mod[kRequiredModuleSymbol] = job.module;
          const parentFilename = urlToFilename(parent?.filename);

          if (!job.module) {
            throw new ERR_REQUIRE_ESM_RACE_CONDITION(filename, parentFilename, this.isForAsyncLoaderHookWorker);
          }
          const status = job.module.getStatus();
          debug('Module status', job, status);

          if (status >= kInstantiated) {
            job.throwIfAsyncGraph(parent);
          }
          if (status === kEvaluated) {
            return { wrap: job.module, namespace: job.module.getNamespace() };
          } else if (status === kInstantiated) {

            mod[kRequiredModuleSymbol] = job.module;
            const { namespace } = job.runSync(parent);
            return { wrap: job.module, namespace: namespace || job.module.getNamespace() };
          } else if (status === kErrored) {

            throw job.module.getError();
          }

          if (job.instantiated) {
            throwIfPromiseRejected(job.instantiated);
          }
          if (status !== kEvaluating) {
            assert(status === kUninstantiated, `Unexpected module status ${status}`);

            throw new ERR_REQUIRE_ESM_RACE_CONDITION(filename, parentFilename, false);
          }
          let message = `Cannot require() ES Module ${filename} in a cycle.`;
          if (parentFilename) {
            message += ` (from ${parentFilename})`;
          }
          message += ' A cycle involving require(esm) is not allowed to maintain ';
          message += 'invariants mandated by the ECMAScript specification. ';
          message += 'Try making at least part of the dependency in the graph lazily loaded.';
          throw new ERR_REQUIRE_CYCLE_MODULE(message);

        }

        const wrap = compileSourceTextModule(url, source, kUser);
        const inspectBrk = (isMain && getOptionValue('--inspect-brk'));

        job = new ModuleJobSync(this, url, kEmptyObject, wrap, kEvaluationPhase, isMain, inspectBrk,
                                kImportInRequiredESM);
        this.loadCache.set(url, kImplicitTypeAttribute, job);
        mod[kRequiredModuleSymbol] = job.module;
        return { wrap: job.module, namespace: job.runSync(parent).namespace };
      }

      #checkCachedJobForRequireESM(specifier, url, parentURL, job) {

        if (!job.module) {
          throw new ERR_REQUIRE_ESM_RACE_CONDITION(url, parentURL, this.isForAsyncLoaderHookWorker);
        }

        if (job.module.getStatus() === kEvaluating) {
          const parentFilename = urlToFilename(parentURL);
          let message = `Cannot import Module ${specifier} in a cycle.`;
          if (parentFilename) {
            message += ` (from ${parentFilename})`;
          }
          throw new ERR_REQUIRE_CYCLE_MODULE(message);
        }

      }

      loadAndTranslateForImportInRequiredESM(resolveResult, loadContext, parentURL, request) {
        const { url } = resolveResult;
        const loadResult = this.#loadSync(url, loadContext);

        const formatFromLoad = loadResult.format;
        const translatorKey = (formatFromLoad === 'commonjs' || formatFromLoad === 'commonjs-typescript') ?
          'commonjs-sync' : formatFromLoad;
        const translateContext = {
          ...resolveResult,
          ...loadResult,
          translatorKey,
          __proto__: null,
        };
        const wrap = this.#translate(url, translateContext, parentURL);
        assert(wrap instanceof ModuleWrap, `Translator used for require(${url}) should not be async`);

        const cjsModule = wrap[imported_cjs_symbol];
        if (cjsModule) {

          if (cjsModule?.[kIsExecuting]) {
            const parentFilename = urlToFilename(parentURL);
            let message = `Cannot import CommonJS Module ${request.specifier} in a cycle.`;
            if (parentFilename) {
              message += ` (from ${parentFilename})`;
            }
            throw new ERR_REQUIRE_CYCLE_MODULE(message);
          }
        }

        return wrap;
      }

      #translate(url, translateContext, parentURL) {
        const { translatorKey, format } = translateContext;
        this.validateLoadResult(url, format);
        const translator = translators.get(translatorKey);

        if (!translator) {
          throw new ERR_UNKNOWN_MODULE_FORMAT(translatorKey, url);
        }

        const result = FunctionPrototypeCall(translator, this, url, translateContext, parentURL);
        assert(result instanceof ModuleWrap, `The ${format} module returned is not a ModuleWrap`);
        if (format === 'commonjs' || format === 'commonjs-sync' || format === 'require-commonjs') {
          result.isCommonJS = true;
        }
        return result;
      }

      loadAndTranslateForRequireInImportedCJS(resolveResult, loadContext, parentURL) {
        const { url } = resolveResult;
        const loadResult = this.#loadSync(url, loadContext);
        const formatFromLoad = loadResult.format;

        if (formatFromLoad === 'wasm') {
          throw new ERR_UNKNOWN_MODULE_FORMAT(formatFromLoad, url);
        }

        if (formatFromLoad === 'module' || formatFromLoad === 'module-typescript') {
          if (!getOptionValue('--require-module')) {
            throw new ERR_REQUIRE_ESM(url, true);
          }
        }

        let translatorKey = formatFromLoad;
        if (formatFromLoad === 'commonjs') {
          translatorKey = 'require-commonjs';
        }
        if (formatFromLoad === 'commonjs-typescript') {
          translatorKey = 'require-commonjs-typescript';
        }

        const translateContext = {
          ...resolveResult,
          ...loadResult,
          translatorKey,
          __proto__: null,
        };
        const wrap = this.#translate(url, translateContext, parentURL);
        assert(wrap instanceof ModuleWrap, `Translator used for require(${url}) should not be async`);
        return wrap;
      }

      loadAndTranslate(resolveResult, loadContext, parentURL) {
        const { url } = resolveResult;
        const maybePromise = this.load(url, loadContext);
        const afterLoad = (loadResult) => {
          const translateContext = {
            ...resolveResult,
            ...loadResult,
            translatorKey: loadResult.format,
            __proto__: null,
          };
          return this.#translate(url, translateContext, parentURL);
        };
        if (isPromise(maybePromise)) {
          return PromisePrototypeThen(maybePromise, afterLoad);
        }
        return afterLoad(maybePromise);
      }

      #getOrCreateModuleJobAfterResolve(parentURL, resolveResult, request, requestType) {
        const { url, format } = resolveResult;

        if (process.env.WATCH_REPORT_DEPENDENCIES && process.send) {
          const type = requestType === kRequireInImportedCJS ? 'require' : 'import';
          process.send({ [`watch:${type}`]: [url] });
        }

        if (process.env.WATCH_REPORT_DEPENDENCIES && !process.send) {
          const { isMainThread } = internalBinding('worker');
          if (!isMainThread) {
            const { parentPort } = require('worker_threads');
            if (parentPort) {
              parentPort.postMessage({ 'watch:import': [url] });
            }
          }
        }

        const importAttributes = resolveResult.importAttributes ?? request.attributes;
        let job = this.loadCache.get(url, importAttributes.type);

        if (job !== undefined) {
          if (requestType === kImportInRequiredESM) {
            this.#checkCachedJobForRequireESM(request.specifier, url, parentURL, job);
          }
          job.ensurePhase(request.phase, requestType);
          return job;
        }

        const context = { format, importAttributes, __proto__: null };

        let moduleOrModulePromise;
        if (requestType === kRequireInImportedCJS) {
          moduleOrModulePromise = this.loadAndTranslateForRequireInImportedCJS(resolveResult, context, parentURL);
        } else if (requestType === kImportInRequiredESM) {
          moduleOrModulePromise = this.loadAndTranslateForImportInRequiredESM(resolveResult, context, parentURL, request);
        } else {
          moduleOrModulePromise = this.loadAndTranslate(resolveResult, context, parentURL);
        }

        if (requestType === kImportInRequiredESM || requestType === kRequireInImportedCJS ||
            !this.isForAsyncLoaderHookWorker) {
          assert(moduleOrModulePromise instanceof ModuleWrap, `Expected ModuleWrap for loading ${url}`);
        }

        const ModuleJobCtor = (requestType === kImportInRequiredESM ? ModuleJobSync : ModuleJob);
        const isMain = (parentURL === undefined);
        const inspectBrk = (isMain && getOptionValue('--inspect-brk'));
        job = new ModuleJobCtor(
          this,
          url,
          importAttributes,
          moduleOrModulePromise,
          request.phase,
          isMain,
          inspectBrk,
          requestType,
        );

        this.loadCache.set(url, importAttributes.type, job);

        return job;
      }

      getOrCreateModuleJob(parentURL, request, requestType) {
        let maybePromise;
        if (requestType === kRequireInImportedCJS || requestType === kImportInRequiredESM) {

          maybePromise = this.resolveSync(parentURL, request);
          assert(!isPromise(maybePromise));
        } else {
          maybePromise = this.#resolve(parentURL, request);
        }

        const afterResolve = (resolveResult) => {
          return this.#getOrCreateModuleJobAfterResolve(parentURL, resolveResult, request, requestType);
        };

        if (isPromise(maybePromise)) {
          return PromisePrototypeThen(maybePromise, afterResolve);
        }
        return afterResolve(maybePromise);
      }

      async import(specifier, parentURL, importAttributes, phase = kEvaluationPhase, isEntryPoint = false) {
        return onImport.tracePromise(async () => {
          const request = { specifier, phase, attributes: importAttributes, __proto__: null };
          let moduleJob;
          try {
            moduleJob = await this.getOrCreateModuleJob(parentURL, request);
          } catch (e) {
            if (e?.code === 'ERR_ASYNC_LOADER_REQUEST_NEVER_SETTLED') {
              return new Promise(() => {});
            }
            throw e;
          }
          if (phase === kSourcePhase) {
            const module = await moduleJob.modulePromise;
            return module.getModuleSourceObject();
          }
          const { module } = await moduleJob.run(isEntryPoint);
          return module.getNamespace();
        }, {
          __proto__: null,
          parentURL,
          url: specifier,
        });
      }

      register(specifier, parentURL, data, transferList, isInternal) {
        if (!this.#asyncLoaderHooks) {

          const { AsyncLoaderHooksProxiedToLoaderHookWorker } = require('internal/modules/esm/hooks');
          this.#setAsyncLoaderHooks(new AsyncLoaderHooksProxiedToLoaderHookWorker());
        }
        return this.#asyncLoaderHooks.register(`${specifier}`, `${parentURL}`, data, transferList, isInternal);
      }

      #resolve(parentURL, request) {
        if (this.isForAsyncLoaderHookWorker) {
          const specifier = `${request.specifier}`;
          const importAttributes = request.attributes ?? kEmptyObject;

          return this.#asyncLoaderHooks.resolve(specifier, parentURL, importAttributes);
        }

        return this.resolveSync(parentURL, request);
      }

      #cachedDefaultResolve(specifier, context) {
        const { parentURL, importAttributes } = context;
        const requestKey = this.#resolveCache.serializeKey(specifier, importAttributes);
        const cachedResult = this.#resolveCache.get(requestKey, parentURL);
        if (cachedResult != null) {
          return cachedResult;
        }

        const result = defaultResolve(specifier, context);
        this.#resolveCache.set(requestKey, parentURL, result);
        return result;
      }

      #resolveAndMaybeBlockOnLoaderThread(out, specifier, context) {
        if (this.#asyncLoaderHooks?.resolveSync) {
          return this.#asyncLoaderHooks.resolveSync(specifier, context.parentURL, context.importAttributes);
        }
        out.isResolvedByDefaultResolve = true;
        return this.#cachedDefaultResolve(specifier, context);
      }

      resolveSync(parentURL, request, shouldSkipSyncHooks = false) {
        const specifier = `${request.specifier}`;
        const importAttributes = request.attributes ?? kEmptyObject;

        const out = { isResolvedByDefaultResolve: false, __proto__: null };

        let result;
        let isResolvedBySyncHooks = false;
        if (!shouldSkipSyncHooks && syncResolveHooks.length) {

          result = resolveWithSyncHooks(specifier, parentURL, importAttributes, this.#defaultConditions,
                                        this.#resolveAndMaybeBlockOnLoaderThread.bind(this, out));

          isResolvedBySyncHooks = !out.isResolvedByDefaultResolve;
        } else {
          const context = {
            ...request,
            conditions: this.#defaultConditions,
            parentURL,
            importAttributes,
            __proto__: null,
          };
          result = this.#resolveAndMaybeBlockOnLoaderThread(out, specifier, context);
        }
        result.isResolvedBySyncHooks = isResolvedBySyncHooks;
        return result;
      }

      load(url, context) {
        if (this.isForAsyncLoaderHookWorker) {

          return this.#asyncLoaderHooks.load(url, context);
        }
        return this.#loadSync(url, context);
      }

      #loadAndMaybeBlockOnLoaderThread(out, url, context) {
        if (this.#asyncLoaderHooks?.loadSync) {
          out.isSourceLoadedSynchronously = false;
          return this.#asyncLoaderHooks.loadSync(url, context);
        }
        out.isSourceLoadedSynchronously = true;
        return defaultLoadSync(url, context);
      }

      #loadSync(url, context) {

        const out = {
          isSourceLoadedSynchronously: true,
          __proto__: null,
        };
        let result;
        if (syncLoadHooks.length) {

          result = loadWithSyncHooks(
            url,
            context.format,
            context.importAttributes,
            this.#defaultConditions,
            this.#loadAndMaybeBlockOnLoaderThread.bind(this, out),
            validateLoadSloppy,
          );
        } else {
          result = this.#loadAndMaybeBlockOnLoaderThread(out, url, context);
        }
        result.isSourceLoadedSynchronously = out.isSourceLoadedSynchronously;
        return result;
      }

      validateLoadResult(url, format) {
        if (format == null) {
          throwUnknownModuleFormat(url, format);
        }
      }

      waitForAsyncLoaderHookInitialization() {
        this.#asyncLoaderHooks?.waitForLoaderHookInitialization();
      }
    }
    ObjectSetPrototypeOf(ModuleLoader.prototype, null);

    let emittedLoaderFlagWarning = false;

    function createModuleLoader(asyncLoaderHooks) {

      if (shouldSpawnLoaderHookWorker()) {
        assert(asyncLoaderHooks === undefined, 'asyncLoaderHooks should only be provided on the loader hook thread itself');
        const userLoaderPaths = getOptionValue('--experimental-loader');
        if (userLoaderPaths.length > 0) {
          if (!emittedLoaderFlagWarning) {
            const readableURIEncode = (string) => ArrayPrototypeReduce(
              [
                [/'/g, '%27'],
                [/%22/g, '"'],
                [/%2F/ig, '/'],
              ],
              (str, { 0: regex, 1: replacement }) => RegExpPrototypeSymbolReplace(hardenRegExp(regex), str, replacement),
              encodeURIComponent(string));
            process.emitWarning(
              '`--experimental-loader` may be removed in the future; instead use `register()`:\n' +
              `--import 'data:text/javascript,import { register } from "node:module"; import { pathToFileURL } from "node:url"; ${ArrayPrototypeJoin(
                ArrayPrototypeMap(userLoaderPaths, (loader) => `register(${readableURIEncode(JSONStringify(loader))}, pathToFileURL("./"))`),
                '; ',
              )};'`,
              'ExperimentalWarning',
            );
            emittedLoaderFlagWarning = true;
          }
          const { AsyncLoaderHooksProxiedToLoaderHookWorker } = require('internal/modules/esm/hooks');
          asyncLoaderHooks = new AsyncLoaderHooksProxiedToLoaderHookWorker();
        }
      }

      return new ModuleLoader(asyncLoaderHooks);
    }

    let allowImportMetaResolveParentURL;

    function createImportMetaResolve(loader, moduleURL) {

      return function resolve(specifier, parentURL) {

        allowImportMetaResolveParentURL ??= getOptionValue('--experimental-import-meta-resolve');
        parentURL = allowImportMetaResolveParentURL ? (parentURL ?? moduleURL) : moduleURL;

        let url;
        try {
          ({ url } = loader.resolveSync(parentURL, { specifier, __proto__: null }));
          return url;
        } catch (error) {
          switch (error?.code) {
            case 'ERR_UNSUPPORTED_DIR_IMPORT':
            case 'ERR_MODULE_NOT_FOUND':
              ({ url } = error);
              if (url) {
                return url;
              }
          }
          throw error;
        }
      };
    }

    let cascadedLoader;

    function getOrInitializeCascadedLoader(asyncLoaderHooks) {
      if (!cascadedLoader) {
        cascadedLoader = createModuleLoader(asyncLoaderHooks);

        if (!(asyncLoaderHooks?.isForAsyncLoaderHookWorker)) {
          setImportMetaResolveInitializer(createImportMetaResolve.bind(null, cascadedLoader));
        }
      }
      return cascadedLoader;
    }

    function isCascadedLoaderInitialized() {
      return cascadedLoader !== undefined;
    }

    const emitRegisterDeprecation = getDeprecationWarningEmitter(
      'DEP0205',
      '`module.register()` is deprecated. Use `module.registerHooks()` instead.',
      undefined,
      false,
    );

    function register(specifier, parentURL = undefined, options) {
      emitRegisterDeprecation();

      if (parentURL != null && typeof parentURL === 'object' && !isURL(parentURL)) {
        options = parentURL;
        parentURL = options.parentURL;
      }
      getOrInitializeCascadedLoader().register(
        specifier,
        parentURL ?? 'data:',
        options?.data,
        options?.transferList,
      );
    }

    module.exports = {
      createModuleLoader,
      getOrInitializeCascadedLoader,
      isCascadedLoaderInitialized,
      register,
    };
  },

  "internal/modules/esm/module_job": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      Array,
      ArrayIsArray,
      ArrayPrototypeFind,
      ArrayPrototypeJoin,
      ArrayPrototypePop,
      ArrayPrototypePush,
      ArrayPrototypeSort,
      FunctionPrototype,
      ObjectAssign,
      ObjectSetPrototypeOf,
      PromisePrototypeThen,
      PromiseResolve,
      RegExpPrototypeExec,
      RegExpPrototypeSymbolReplace,
      RegExpPrototypeSymbolSplit,
      SafePromiseAllReturnArrayLike,
      SafePromiseAllReturnVoid,
      SafeSet,
      StringPrototypeIncludes,
      StringPrototypeReplace,
      StringPrototypeSplit,
      StringPrototypeStartsWith,
      globalThis,
    } = primordials;
    let debug = require('internal/util/debuglog').debuglog('esm', (fn) => {
      debug = fn;
    });

    const {
      ModuleWrap,
      kErrored,
      kEvaluated,
      kEvaluating,
      kDeferPhase,
      kEvaluationPhase,
      kInstantiated,
      kUninstantiated,
    } = internalBinding('module_wrap');
    const {
      getPromiseDetails,
      privateSymbols: {
        entry_point_module_private_symbol,
        module_source_private_symbol: kModuleSource,
      },
    } = internalBinding('util');

    const { decorateErrorStack } = require('internal/util');
    const { isPromise } = require('internal/util/types');
    const {
      getSourceMapsSupport,
    } = require('internal/source_map/source_map_cache');
    const assert = require('internal/assert');
    const resolvedPromise = PromiseResolve();
    const {
      setHasStartedUserESMExecution,
      urlToFilename,
    } = require('internal/modules/helpers');
    const { getOptionValue } = require('internal/options');
    const noop = FunctionPrototype;
    const {
      ERR_REQUIRE_ASYNC_MODULE,
      ERR_REQUIRE_ESM_RACE_CONDITION,
    } = require('internal/errors').codes;
    let hasPausedEntry = false;

    const CJSGlobalLike = [
      'require',
      'module',
      'exports',
      '__filename',
      '__dirname',
    ];
    const findCommonJSGlobalLikeNotDefinedError = (errorMessage) =>
      ArrayPrototypeFind(
        CJSGlobalLike,
        (globalLike) => errorMessage === `${globalLike} is not defined`,
      );

    // an error has written its message into its stack by now
    const explainCommonJSGlobalLikeNotDefinedError = (e, url, hasTopLevelAwait) => {
      const message = e?.message;
      explainMessage(e, url, hasTopLevelAwait);
      if (e?.message === message) return;
      e.stack = StringPrototypeReplace(e.stack, message, () => e.message);
    };

    const explainMessage = (e, url, hasTopLevelAwait) => {
      const notDefinedGlobalLike = e?.name === 'ReferenceError' && findCommonJSGlobalLikeNotDefinedError(e.message);

      if (notDefinedGlobalLike) {
        if (hasTopLevelAwait) {
          let advice;
          switch (notDefinedGlobalLike) {
            case 'require':
              advice = 'replace require() with import';
              break;
            case 'module':
            case 'exports':
              advice = 'use export instead of module.exports/exports';
              break;
            case '__filename':
              advice = 'use import.meta.filename instead';
              break;
            case '__dirname':
              advice = 'use import.meta.dirname instead';
              break;
          }

          e.message = `Cannot determine intended module format because both '${notDefinedGlobalLike}' and top-level await are present. If the code is intended to be CommonJS, wrap await in an async function. If the code is intended to be an ES module, ${advice}.`;
          e.code = 'ERR_AMBIGUOUS_MODULE_SYNTAX';
          return;
        }

        e.message += ' in ES module scope';

        if (StringPrototypeStartsWith(e.message, 'require ')) {
          e.message += ', you can use import instead';
        }

        const packageConfig =
          StringPrototypeStartsWith(url, 'file://') &&
            RegExpPrototypeExec(/\.js(\?[^#]*)?(#.*)?$/, url) !== null &&
            require('internal/modules/package_json_reader')
              .getPackageScopeConfig(url);
        if (packageConfig.type === 'module') {
          e.message +=
            '\nThis file is being treated as an ES module because it has a ' +
            `'.js' file extension and '${packageConfig.pjsonPath}' contains ` +
            '"type": "module". To treat it as a CommonJS script, rename it ' +
            'to use the \'.cjs\' file extension.';
        }
      }
    };

    function findTopLevelAwait(source) {
      const { Parser } = require('internal/deps/acorn/acorn/dist/acorn');
      const walk = require('internal/deps/acorn/acorn-walk/dist/walk');
      let ast;
      try {
        ast = Parser.parse(source, {
          __proto__: null, ecmaVersion: 'latest', sourceType: 'module', locations: true,
        });
      } catch {
        return [];
      }

      const baseVisitor = ObjectAssign({ __proto__: null }, walk.base, { Function: noop });
      const found = [];
      walk.simple(ast, {
        __proto__: null,
        AwaitExpression(node) { ArrayPrototypePush(found, node); },

        ForOfStatement(node) {
          if (node.await) { ArrayPrototypePush(found, node); }
        },

        VariableDeclaration(node) {
          if (node.kind === 'await using') { ArrayPrototypePush(found, node); }
        },
      }, baseVisitor);
      ArrayPrototypeSort(found, (a, b) => a.start - b.start);
      return found;
    }

    function findModulesWithTopLevelAwait(root) {
      const found = [];
      const seen = new SafeSet();
      const stack = [root];
      while (stack.length > 0) {
        const job = ArrayPrototypePop(stack);
        if (seen.has(job)) { continue; }
        seen.add(job);
        if (job.module?.hasTopLevelAwait) {
          ArrayPrototypePush(found, job.module);
        }
        let linked = job.linked;
        if (isPromise(linked)) {
          linked = getPromiseDetails(linked)?.[1];
        }

        if (ArrayIsArray(linked)) {
          for (let i = 0; i < linked.length; i++) {
            ArrayPrototypePush(stack, linked[i]);
          }
        }
      }
      return found;
    }

    function getTopLevelAwaitLocations(root) {
      const modules = findModulesWithTopLevelAwait(root);
      const locations = [];
      for (let i = 0; i < modules.length; i++) {
        const module = modules[i];
        const source = module[kModuleSource];
        if (typeof source !== 'string') { continue; }
        const found = findTopLevelAwait(source);
        if (found.length === 0) { continue; }
        const lines = RegExpPrototypeSymbolSplit(/\r?\n/, source);
        for (let j = 0; j < found.length; j++) {
          const { start } = found[j].loc;
          ArrayPrototypePush(locations, {
            __proto__: null,
            url: module.url,
            line: start.line,

            column: start.column + 1,
            sourceLine: lines[start.line - 1],
          });
        }
      }
      return locations;
    }

    class ModuleJobBase {
      constructor(loader, url, importAttributes, phase, isMain, inspectBrk) {
        assert(typeof phase === 'number');
        this.loader = loader;
        this.importAttributes = importAttributes;
        this.phase = phase;
        this.isMain = isMain;
        this.inspectBrk = inspectBrk;

        this.url = url;
      }

      syncLink(requestType) {

        const hadPreviousEntry = this.loader.loadCache.get(this.url, this.type) !== undefined;
        this.loader.loadCache.set(this.url, this.type, this);
        const moduleRequests = this.module.getModuleRequests();

        const modules = Array(moduleRequests.length);
        const evaluationDepJobs = [];
        this.commonJsDeps = Array(moduleRequests.length);
        try {
          for (let idx = 0; idx < moduleRequests.length; idx++) {
            const request = moduleRequests[idx];

            const job = this.loader.getOrCreateModuleJob(this.url, request, requestType);
            debug(`ModuleJobBase.syncLink() ${this.url} -> ${request.specifier}`, job);
            assert(!isPromise(job));
            assert(job.module instanceof ModuleWrap);
            if (this.shouldRunModule(request.phase)) {
              ArrayPrototypePush(evaluationDepJobs, job);
            }
            modules[idx] = job.module;
            this.commonJsDeps[idx] = job.module.isCommonJS;
          }
          this.module.link(modules);
        } finally {
          if (!hadPreviousEntry) {

            this.loader.loadCache.delete(this.url, this.type);
          }

        }

        return evaluationDepJobs;
      }

      throwIfAsyncGraph(parent) {
        if (!this.module.hasAsyncGraph) {
          return;
        }
        const locations = getOptionValue('--experimental-print-required-tla') ? getTopLevelAwaitLocations(this) : [];
        const filename = urlToFilename(this.url);
        throw new ERR_REQUIRE_ASYNC_MODULE(filename, parent, locations);
      }

      ensurePhase(phase, requestType) {
        if (this.phase < phase) {
          this.phase = phase;
          this.linked = this.link(requestType);
          if (isPromise(this.linked)) {
            PromisePrototypeThen(this.linked, undefined, noop);
          }
        }
      }

      shouldLinkModule(phase) {
        return phase >= kDeferPhase;
      }
      shouldRunModule(phase) {
        return phase === kEvaluationPhase;
      }
    }

    class ModuleJob extends ModuleJobBase {

      constructor(loader, url, importAttributes = { __proto__: null }, moduleOrModulePromise,
                  phase = kEvaluationPhase, isMain, inspectBrk, requestType) {
        super(loader, url, importAttributes, phase, isMain, inspectBrk);

        if (isPromise(moduleOrModulePromise)) {
          this.modulePromise = moduleOrModulePromise;
        } else {
          this.module = moduleOrModulePromise;
          this.modulePromise = PromiseResolve(moduleOrModulePromise);
        }

        if (this.shouldLinkModule(this.phase)) {

          this.linked = this.link(requestType);

          if (isPromise(this.linked)) {
            PromisePrototypeThen(this.linked, undefined, noop);
          }
        }

        this.instantiated = undefined;
      }

      link(requestType) {
        if (this.loader.isForAsyncLoaderHookWorker) {
          return this.#asyncLink(requestType);
        }
        return this.syncLink(requestType);
      }

      async #asyncLink(requestType) {
        assert(this.loader.isForAsyncLoaderHookWorker);
        this.module = await this.modulePromise;
        assert(this.module instanceof ModuleWrap);
        const moduleRequests = this.module.getModuleRequests();

        const modulePromises = Array(moduleRequests.length);
        const evaluationDepJobs = [];
        this.commonJsDeps = Array(moduleRequests.length);
        for (let idx = 0; idx < moduleRequests.length; idx++) {
          const request = moduleRequests[idx];

          const dependencyJobPromise = this.loader.getOrCreateModuleJob(this.url, request, requestType);
          const modulePromise = PromisePrototypeThen(dependencyJobPromise, (job) => {
            debug(`ModuleJob.asyncLink() ${this.url} -> ${request.specifier}`, job);
            if (this.shouldRunModule(request.phase)) {
              ArrayPrototypePush(evaluationDepJobs, job);
            }
            return job.modulePromise;
          });
          modulePromises[idx] = modulePromise;
        }
        const modules = await SafePromiseAllReturnArrayLike(modulePromises);
        for (let idx = 0; idx < moduleRequests.length; idx++) {
          this.commonJsDeps[idx] = modules[idx].isCommonJS;
        }

        this.module.link(modules);
        return evaluationDepJobs;
      }

      #instantiate() {
        if (this.instantiated === undefined) {
          this.instantiated = this.#asyncInstantiate();
        }
        return this.instantiated;
      }

      async #asyncInstantiate() {
        const jobsInGraph = new SafeSet();

        const addJobsToDependencyGraph = async (moduleJob) => {
          debug(`async addJobsToDependencyGraph() ${this.url}`, moduleJob);

          if (jobsInGraph.has(moduleJob)) {
            return;
          }
          jobsInGraph.add(moduleJob);
          const dependencyJobs = isPromise(moduleJob.linked) ? await moduleJob.linked : moduleJob.linked;
          return SafePromiseAllReturnVoid(dependencyJobs, addJobsToDependencyGraph);
        };
        await addJobsToDependencyGraph(this);

        try {
          if (!hasPausedEntry && this.inspectBrk) {
            hasPausedEntry = true;
            const initWrapper = internalBinding('inspector').callAndPauseOnStart;
            initWrapper(this.module.instantiate, this.module);
          } else {
            this.module.instantiate();
          }
        } catch (e) {
          decorateErrorStack(e);

          if (!getSourceMapsSupport().enabled &&
              StringPrototypeIncludes(e.message,
                                      ' does not provide an export named')) {
            const splitStack = StringPrototypeSplit(e.stack, '\n', 2);
            const { 1: childSpecifier, 2: name } = RegExpPrototypeExec(
              /module '(.*)' does not provide an export named '(.+)'/,
              e.message);
            const moduleRequests = this.module.getModuleRequests();
            let isCommonJS = false;
            for (let i = 0; i < moduleRequests.length; ++i) {
              if (moduleRequests[i].specifier === childSpecifier) {
                isCommonJS = this.commonJsDeps[i];
                break;
              }
            }

            if (isCommonJS) {
              const importStatement = splitStack[1];

              const oneLineNamedImports = RegExpPrototypeExec(/{.*}/, importStatement);
              const destructuringAssignment = oneLineNamedImports &&
                RegExpPrototypeSymbolReplace(/\s+as\s+/g, oneLineNamedImports, ': ');
              e.message = `Named export '${name}' not found. The requested module` +
                ` '${childSpecifier}' is a CommonJS module, which may not support` +
                ' all module.exports as named exports.\nCommonJS modules can ' +
                'always be imported via the default export, for example using:' +
                `\n\nimport pkg from '${childSpecifier}';\n${
                  destructuringAssignment ?
                    `const ${destructuringAssignment} = pkg;\n` : ''}`;
              const newStack = StringPrototypeSplit(e.stack, '\n');
              newStack[3] = `SyntaxError: ${e.message}`;
              e.stack = ArrayPrototypeJoin(newStack, '\n');
            }
          }
          throw e;
        }

        for (const dependencyJob of jobsInGraph) {

          dependencyJob.instantiated = resolvedPromise;
        }
      }

      runSync(parent) {
        assert(this.shouldRunModule(this.phase));
        assert(this.module instanceof ModuleWrap);
        let status = this.module.getStatus();

        debug('ModuleJob.runSync()', status, this.module);
        if (status === kUninstantiated) {

          if (this.module.getModuleRequests().length === 0) {
            this.module.link([]);
          }
          this.module.instantiate();
          status = this.module.getStatus();
        }
        if (status === kInstantiated || status === kErrored) {
          this.throwIfAsyncGraph(parent);
          if (status === kInstantiated) {
            setHasStartedUserESMExecution();
            const namespace = this.module.evaluateSync();
            return { __proto__: null, module: this.module, namespace };
          }
          throw this.module.getError();
        } else if (status === kEvaluating || status === kEvaluated) {
          this.throwIfAsyncGraph(parent);

          return { __proto__: null, module: this.module, namespace: this.module.getNamespace() };
        }
        assert(status === kUninstantiated, `Unexpected module status ${status}.`);
        throw new ERR_REQUIRE_ESM_RACE_CONDITION();
      }

      async run(isEntryPoint = false) {
        debug('ModuleJob.run()', this.module);
        assert(this.shouldRunModule(this.phase));
        await this.#instantiate();
        if (isEntryPoint) {
          globalThis[entry_point_module_private_symbol] = this.module;
        }
        const timeout = -1;
        const breakOnSigint = false;
        setHasStartedUserESMExecution();
        try {
          await this.module.evaluate(timeout, breakOnSigint);
        } catch (e) {
          explainCommonJSGlobalLikeNotDefinedError(e, this.module.url, this.module.hasTopLevelAwait);
          throw e;
        }
        return { __proto__: null, module: this.module };
      }
    }

    class ModuleJobSync extends ModuleJobBase {

      constructor(loader, url, importAttributes, moduleWrap, phase = kEvaluationPhase, isMain,
                  inspectBrk, requestType) {
        super(loader, url, importAttributes, phase, isMain, inspectBrk);

        this.module = moduleWrap;

        assert(this.module instanceof ModuleWrap);
        this.linked = undefined;
        this.type = importAttributes.type;
        if (this.shouldLinkModule(phase)) {
          this.linked = this.link(requestType);
        }
      }

      link(requestType) {

        return this.syncLink(requestType);
      }

      get modulePromise() {
        return PromiseResolve(this.module);
      }

      async run() {
        assert(this.shouldRunModule(this.phase));

        const status = this.module.getStatus();
        debug('ModuleJobSync.run()', status, this.module);

        if (status === kErrored) {
          throw this.module.getError();
        } else if (status > kInstantiated) {
          if (this.evaluationPromise) {
            await this.evaluationPromise;
          }
          return { __proto__: null, module: this.module };
        } else if (status === kInstantiated || status === kUninstantiated) {

          if (status === kUninstantiated) {
            this.module.instantiate();
          }
          const timeout = -1;
          const breakOnSigint = false;
          this.evaluationPromise = this.module.evaluate(timeout, breakOnSigint);
          await this.evaluationPromise;
          this.evaluationPromise = undefined;
          return { __proto__: null, module: this.module };
        }

        assert.fail('Unexpected status of a module that is imported again after being required. ' +
                    `Status = ${status}`);
      }

      runSync(parent) {
        debug('ModuleJobSync.runSync()', this.module);
        assert(this.shouldRunModule(this.phase));

        this.module.instantiate();

        this.throwIfAsyncGraph(parent);
        setHasStartedUserESMExecution();
        try {
          const namespace = this.module.evaluateSync();
          return { __proto__: null, module: this.module, namespace };
        } catch (e) {
          explainCommonJSGlobalLikeNotDefinedError(e, this.module.url, this.module.hasTopLevelAwait);
          throw e;
        }
      }
    }

    ObjectSetPrototypeOf(ModuleJobBase.prototype, null);
    module.exports = {
      ModuleJob, ModuleJobSync, ModuleJobBase,
    };
  },

  "internal/modules/esm/module_map": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeJoin,
      ArrayPrototypeMap,
      ArrayPrototypeSort,
      JSONStringify,
      ObjectKeys,
      SafeMap,
    } = primordials;
    const { kImplicitTypeAttribute } = require('internal/modules/esm/assert');
    let debug = require('internal/util/debuglog').debuglog('esm', (fn) => {
      debug = fn;
    });
    const { ERR_INVALID_ARG_TYPE } = require('internal/errors').codes;
    const { validateString } = require('internal/validators');

    class ResolveCache extends SafeMap {

      serializeKey(specifier, importAttributes) {

        const keys = ObjectKeys(importAttributes);

        if (keys.length === 0) {
          return specifier + '::';
        }

        return specifier + '::' + ArrayPrototypeJoin(
          ArrayPrototypeMap(
            ArrayPrototypeSort(keys),
            (key) => JSONStringify(key) + JSONStringify(importAttributes[key])),
          ',');
      }

      #getModuleCachedImports(parentURL) {
        let internalCache = super.get(parentURL);
        if (internalCache == null) {
          super.set(parentURL, internalCache = { __proto__: null });
        }
        return internalCache;
      }

      get(serializedKey, parentURL) {
        return this.#getModuleCachedImports(parentURL)[serializedKey];
      }

      set(serializedKey, parentURL, result) {
        this.#getModuleCachedImports(parentURL)[serializedKey] = result;
        return this;
      }

      has(serializedKey, parentURL) {
        return serializedKey in this.#getModuleCachedImports(parentURL);
      }
    }

    class LoadCache extends SafeMap {
      get(url, type = kImplicitTypeAttribute) {
        validateString(url, 'url');
        validateString(type, 'type');
        return super.get(url)?.[type];
      }
      set(url, type = kImplicitTypeAttribute, job) {
        validateString(url, 'url');
        validateString(type, 'type');

        const { ModuleJobBase } = require('internal/modules/esm/module_job');
        if (job instanceof ModuleJobBase !== true &&
            typeof job !== 'function') {
          throw new ERR_INVALID_ARG_TYPE('job', 'ModuleJob', job);
        }
        debug(`Storing ${url} (${
          type === kImplicitTypeAttribute ? 'implicit type' : type
        }) in ModuleLoadMap`);
        const cachedJobsForUrl = super.get(url) ?? { __proto__: null };
        cachedJobsForUrl[type] = job;
        return super.set(url, cachedJobsForUrl);
      }
      has(url, type = kImplicitTypeAttribute) {
        validateString(url, 'url');
        validateString(type, 'type');
        return super.get(url)?.[type] !== undefined;
      }
      delete(url, type = kImplicitTypeAttribute) {
        const cached = super.get(url);
        if (cached) {
          cached[type] = undefined;
        }
      }
    }

    module.exports = {
      LoadCache,
      ResolveCache,
    };
  },

  "internal/modules/esm/translators": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypePush,
      FunctionPrototypeCall,
      JSONParse,
      ObjectAssign,
      ObjectPrototypeHasOwnProperty,
      SafeMap,
      SafeSet,
      SafeWeakMap,
      StringPrototypeIncludes,
      StringPrototypeReplaceAll,
      StringPrototypeSlice,
      StringPrototypeStartsWith,
      globalThis,
    } = primordials;

    const {
      compileFunctionForCJSLoader,
    } = internalBinding('contextify');

    const { BuiltinModule } = require('internal/bootstrap/realm');
    const assert = require('internal/assert');
    const { dirname, extname } = require('path');
    const {
      assertBufferSource,
      loadBuiltinModule,
      stringify,
      stripBOM,
      urlToFilename,
    } = require('internal/modules/helpers');
    function stripTypeScriptModuleTypes(source, url) {

      return require('internal/modules/typescript').stripTypeScriptModuleTypes(source, url);
    }
    const {
      kIsCachedByESMLoader,
      Module: CJSModule,
      wrapModuleLoad,
      kModuleSource,
      kModuleExport,
      kModuleExportNames,
      findLongestRegisteredExtension,
      resolveForCJSWithHooks,
      loadSourceForCJSWithHooks,
      populateCJSExportsFromESM,
    } = require('internal/modules/cjs/loader');
    const { fileURLToPath, pathToFileURL, URL } = require('internal/url');
    let debug = require('internal/util/debuglog').debuglog('esm', (fn) => {
      debug = fn;
    });
    const { emitExperimentalWarning, kEmptyObject, setOwnProperty, isWindows } = require('internal/util');
    const {
      ERR_INVALID_RETURN_PROPERTY_VALUE,
      ERR_UNKNOWN_BUILTIN_MODULE,
    } = require('internal/errors').codes;
    const { maybeCacheSourceMap } = require('internal/source_map/source_map_cache');
    const moduleWrap = internalBinding('module_wrap');
    const { ModuleWrap, kEvaluationPhase } = moduleWrap;

    const { getSourceSync } = require('internal/modules/esm/load');

    const { parse: cjsParse } = internalBinding('cjs_lexer');

    const translators = new SafeMap();
    exports.translators = translators;

    function errPath(url) {
      const parsed = new URL(url);
      if (parsed.protocol === 'file:') {
        return fileURLToPath(parsed);
      }
      return url;
    }

    translators.set('module', function moduleStrategy(url, translateContext, parentURL) {
      let { source } = translateContext;
      const isMain = (parentURL === undefined);
      assertBufferSource(source, true, 'load');
      source = stringify(source);
      debug(`Translating StandardModule ${url}`, translateContext);
      const {
        compileSourceTextModule, SourceTextModuleTypes: { kUser },
      } = require('internal/modules/esm/utils');
      const context = isMain ? { isMain } : undefined;
      const module = compileSourceTextModule(url, source, kUser, context);
      return module;
    });

    const { requestTypes: { kRequireInImportedCJS } } = require('internal/modules/esm/utils');
    const kShouldSkipModuleHooks = { __proto__: null, shouldSkipModuleHooks: true };
    const kShouldNotSkipModuleHooks = { __proto__: null, shouldSkipModuleHooks: false };

    function loadCJSModuleWithSpecialRequire(module, source, url, filename, isMain, translateContext) {

      const compileResult = compileFunctionForCJSLoader(source, url, false , false);

      const { function: compiledWrapper, sourceMapURL, sourceURL } = compileResult;

      if (sourceMapURL) {
        maybeCacheSourceMap(url, source, module, false, sourceURL, sourceMapURL);
      }
      const cascadedLoader = require('internal/modules/esm/loader').getOrInitializeCascadedLoader();
      const __dirname = dirname(filename);

      const requireFn = function require(specifier) {
        let importAttributes = kEmptyObject;
        if (!StringPrototypeStartsWith(specifier, 'node:') && !BuiltinModule.normalizeRequirableId(specifier)) {

          const path = CJSModule._resolveFilename(specifier, module);
          switch (extname(path)) {
            case '.json':
              importAttributes = { __proto__: null, type: 'json' };
              break;
            case '.node':

              return wrapModuleLoad(specifier, module, false, kShouldSkipModuleHooks);
            default:

          }
          specifier = `${pathToFileURL(path)}`;
        }

        const request = { specifier, attributes: importAttributes, phase: kEvaluationPhase, __proto__: null };
        const job = cascadedLoader.getOrCreateModuleJob(url, request, kRequireInImportedCJS);
        job.runSync(module);
        let mod = cjsCache.get(job.url);
        assert(job.module, `Imported CJS module ${url} failed to load module ${job.url} using require() due to race condition`);

        if (job.module.synthetic) {
          assert(mod, `Imported CJS module ${url} failed to load module ${job.url} using require() due to missed cache`);
          return mod.exports;
        }

        if (!mod) {
          mod = cjsEmplaceModuleCacheEntry(job.url);
          cjsCache.set(job.url, mod);
        }

        if (!mod.loaded) {
          debug('populateCJSExportsFromESM from require(esm) in imported CJS', url, mod, job.module);
          populateCJSExportsFromESM(mod, job.module, job.module.getNamespace());
          mod.loaded = true;
        }
        return mod.exports;
      };
      setOwnProperty(requireFn, 'resolve', function resolve(specifier) {
        if (!StringPrototypeStartsWith(specifier, 'node:')) {
          const {
            filename, url: resolvedURL,
          } = resolveForCJSWithHooks(specifier, module, false, kShouldNotSkipModuleHooks);
          if (specifier !== filename) {
            specifier = resolvedURL ?? `${pathToFileURL(filename)}`;
          }
        }

        const request = { specifier, __proto__: null, attributes: kEmptyObject };

        const { url: resolvedURL } = cascadedLoader.resolveSync(url, request,  true);
        return urlToFilename(resolvedURL);
      });
      setOwnProperty(requireFn, 'main', process.mainModule);

      FunctionPrototypeCall(compiledWrapper, module.exports,
                            module.exports, requireFn, module, filename, __dirname);
      setOwnProperty(module, 'loaded', true);
    }

    const cjsCache = new SafeMap();

    function createCJSModuleWrap(url, translateContext, parentURL) {
      debug(`Translating CJSModule ${url}`, translateContext);

      const { format: sourceFormat } = translateContext;
      let { source } = translateContext;
      const isMain = (parentURL === undefined);
      const filename = urlToFilename(url);
      try {

        source = stringify(source ?? getSourceSync(new URL(url)).source);
      } catch {

      }

      const { exportNames, module } = cjsPreparseModuleExports(filename, source, sourceFormat);
      cjsCache.set(url, module);

      const wrapperNames = [...exportNames];
      if (!exportNames.has('default')) {
        ArrayPrototypePush(wrapperNames, 'default');
      }
      if (!exportNames.has('module.exports')) {
        ArrayPrototypePush(wrapperNames, 'module.exports');
      }

      if (isMain) {
        setOwnProperty(process, 'mainModule', module);
      }

      return new ModuleWrap(url, undefined, wrapperNames, function() {
        debug(`Loading CJSModule ${url}`);

        if (!module.loaded) {

          if (translateContext.translatorKey === 'commonjs-sync' ||
              translateContext.isSourceLoadedSynchronously ||
              translateContext.source == null) {
            loadCJSModuleWithModuleLoad(module, source, url, filename, !!isMain, translateContext);
          } else {

            loadCJSModuleWithSpecialRequire(module, source, url, filename, !!isMain, translateContext);
          }
        }

        let exports;
        if (module[kModuleExport] !== undefined) {
          exports = module[kModuleExport];
          module[kModuleExport] = undefined;
        } else {
          ({ exports } = module);
        }
        for (const exportName of exportNames) {
          if (exportName === 'default' || exportName === 'module.exports' ||
              !ObjectPrototypeHasOwnProperty(exports, exportName)) {
            continue;
          }

          let value;
          try {
            value = exports[exportName];
          } catch {

          }
          this.setExport(exportName, value);
        }
        this.setExport('default', exports);
        this.setExport('module.exports', exports);
      }, module);
    }

    function createCJSNoSourceModuleWrap(url, parentURL) {
      debug(`Translating CJSModule without source ${url}`);
      const isMain = (parentURL === undefined);

      const filename = urlToFilename(url);

      const module = cjsEmplaceModuleCacheEntry(filename);
      cjsCache.set(url, module);

      if (isMain) {
        setOwnProperty(process, 'mainModule', module);
      }

      const exportNames = ['default', 'module.exports'];
      return new ModuleWrap(url, undefined, exportNames, function evaluationCallback() {
        debug(`Loading CJSModule ${url}`);

        if (!module.loaded) {

          wrapModuleLoad(filename, null, isMain, kShouldSkipModuleHooks);
        }

        let exports;
        if (module[kModuleExport] !== undefined) {
          exports = module[kModuleExport];
          module[kModuleExport] = undefined;
        } else {
          ({ exports } = module);
        }

        this.setExport('default', exports);
        this.setExport('module.exports', exports);
      }, module);
    }

    translators.set('commonjs-sync', function requireCommonJS(url, translateContext, parentURL) {
      return createCJSModuleWrap(url, translateContext, parentURL);
    });

    translators.set('require-commonjs', (url, translateContext, parentURL) => {
      return createCJSModuleWrap(url, translateContext, parentURL);
    });

    translators.set('require-commonjs-typescript', (url, translateContext, parentURL) => {
      translateContext.source = stripTypeScriptModuleTypes(stringify(translateContext.source), url);
      return createCJSModuleWrap(url, translateContext, parentURL);
    });

    function loadCJSModuleWithModuleLoad(module, source, url, filename, isMain, translateContext) {
      assert(module === CJSModule._cache[filename]);
      debug(`loadCJSModuleWithModuleLoad ${url}`);
      let exports;
      if (translateContext.isResolvedBySyncHooks) {
        exports = wrapModuleLoad(filename, undefined, isMain, {
          __proto__: null,
          resolved: {
            __proto__: null,
            filename,
            format: translateContext.format,
            url,
          },
          shouldSkipModuleHooks: true,
          source,
        });
      } else {

        exports = wrapModuleLoad(filename, undefined, isMain, kShouldSkipModuleHooks);
      }

      if (!module.loaded) {
        module.exports = exports;
        module.loaded = true;
      }
      module[kModuleExport] = exports;
    }

    translators.set('commonjs', function commonjsStrategy(url, translateContext, parentURL) {
      return createCJSModuleWrap(url, translateContext, parentURL);
    });

    function cjsEmplaceModuleCacheEntry(filename, parent) {

      let cjsMod = CJSModule._cache[filename];
      if (cjsMod) {
        return cjsMod;
      }

      cjsMod = new CJSModule(filename, parent);
      cjsMod.filename = filename;
      cjsMod.paths = CJSModule._nodeModulePaths(cjsMod.path);
      cjsMod[kIsCachedByESMLoader] = true;
      CJSModule._cache[filename] = cjsMod;

      return cjsMod;
    }

    function cjsPreparseModuleExports(filename, source, format) {
      const module = cjsEmplaceModuleCacheEntry(filename);
      if (module[kModuleExportNames] !== undefined) {
        return { module, exportNames: module[kModuleExportNames] };
      }

      if (source === undefined) {
        ({ source } = loadSourceForCJSWithHooks(module, filename, format));
      }
      module[kModuleSource] = source;

      debug(`Preparsing exports of ${filename}`);
      const { 0: exportNames, 1: reexports } = cjsParse(source);

      module[kModuleExportNames] = exportNames;

      if (reexports.length) {
        module.filename ??= filename;
        module.paths ??= CJSModule._nodeModulePaths(dirname(filename));

        for (let i = 0; i < reexports.length; i++) {
          debug(`Preparsing re-exports of '${filename}'`);
          const reexport = reexports[i];
          let resolved;
          let format;
          try {
            ({ format, filename: resolved } = resolveForCJSWithHooks(reexport, module, false, kShouldNotSkipModuleHooks));
          } catch (e) {
            debug(`Failed to resolve '${reexport}', skipping`, e);
            continue;
          }

          if (format === 'commonjs' ||
            (!BuiltinModule.normalizeRequirableId(resolved) && findLongestRegisteredExtension(resolved) === '.js')) {
            const { exportNames: reexportNames } = cjsPreparseModuleExports(resolved, undefined, format);
            for (const name of reexportNames) {
              exportNames.add(name);
            }
          }
        }
      }

      return { module, exportNames };
    }

    translators.set('builtin', function builtinStrategy(url, translateContext) {
      debug(`Translating BuiltinModule ${url}`, translateContext);

      const id = StringPrototypeSlice(url, 5);
      const module = loadBuiltinModule(id, url);
      cjsCache.set(url, module);
      if (!StringPrototypeStartsWith(url, 'node:') || !module) {
        throw new ERR_UNKNOWN_BUILTIN_MODULE(url);
      }
      debug(`Loading BuiltinModule ${url}`);
      return module.getESMFacade();
    });

    translators.set('json', function jsonStrategy(url, translateContext) {
      let { source } = translateContext;
      assertBufferSource(source, true, 'load');
      debug(`Loading JSONModule ${url}`);
      const pathname = StringPrototypeStartsWith(url, 'file:') ?
        fileURLToPath(url) : null;
      const shouldCheckAndPopulateCJSModuleCache =

        pathname && !StringPrototypeIncludes(url, '?') && !StringPrototypeIncludes(url, '#');
      let modulePath;
      let module;
      if (shouldCheckAndPopulateCJSModuleCache) {
        modulePath = isWindows ?
          StringPrototypeReplaceAll(pathname, '/', '\\') : pathname;
        module = CJSModule._cache[modulePath];
        if (module?.loaded) {
          const exports = module.exports;
          return new ModuleWrap(url, undefined, ['default'], function() {
            this.setExport('default', exports);
          });
        }
      }
      source = stringify(source);
      if (shouldCheckAndPopulateCJSModuleCache) {

        module = CJSModule._cache[modulePath];
        if (module?.loaded) {
          const exports = module.exports;
          return new ModuleWrap(url, undefined, ['default'], function() {
            this.setExport('default', exports);
          });
        }
      }
      try {
        const exports = JSONParse(stripBOM(source));
        module = {
          exports,
          loaded: true,
        };
      } catch (err) {

        err.message = errPath(url) + ': ' + err.message;
        throw err;
      }
      if (shouldCheckAndPopulateCJSModuleCache) {
        CJSModule._cache[modulePath] = module;
      }
      cjsCache.set(url, module);
      return new ModuleWrap(url, undefined, ['default'], function() {
        debug(`Parsing JSONModule ${url}`);
        this.setExport('default', module.exports);
      });
    });

    const wasmInstances = new SafeWeakMap();
    translators.set('wasm', function(url, translateContext) {
      const { source } = translateContext;

      const { WebAssembly } = globalThis;
      assertBufferSource(source, false, 'load');

      debug(`Translating WASMModule ${url}`, translateContext);

      let compiled;
      try {
        compiled = new WebAssembly.Module(source, {
          builtins: ['js-string'],
          importedStringConstants: 'wasm:js/string-constants',
        });
      } catch (err) {
        err.message = errPath(url) + ': ' + err.message;
        throw err;
      }

      const importsList = new SafeSet();
      const wasmGlobalImports = [];
      for (const impt of WebAssembly.Module.imports(compiled)) {
        if (impt.kind === 'global') {
          ArrayPrototypePush(wasmGlobalImports, impt);
        }

        if (impt.module.startsWith('wasm-js:')) {
          throw new WebAssembly.LinkError(`Invalid Wasm import "${impt.module}" in ${url}`);
        }
        if (impt.name.startsWith('wasm:') || impt.name.startsWith('wasm-js:')) {
          throw new WebAssembly.LinkError(`Invalid Wasm import name "${impt.name}" in ${url}`);
        }
        importsList.add(impt.module);
      }

      const exportsList = new SafeSet();
      const wasmGlobalExports = new SafeSet();
      for (const expt of WebAssembly.Module.exports(compiled)) {
        if (expt.kind === 'global') {
          wasmGlobalExports.add(expt.name);
        }
        if (expt.name.startsWith('wasm:') || expt.name.startsWith('wasm-js:')) {
          throw new WebAssembly.LinkError(`Invalid Wasm export name "${expt.name}" in ${url}`);
        }
        exportsList.add(expt.name);
      }

      const createDynamicModule = require('internal/modules/esm/create_dynamic_module');

      const { module } = createDynamicModule([...importsList], [...exportsList], url, (reflect) => {
        emitExperimentalWarning('Importing WebAssembly module instances');
        for (const impt of importsList) {
          const importNs = reflect.imports[impt];
          const wasmInstance = wasmInstances.get(importNs);
          if (wasmInstance) {
            const wrappedModule = ObjectAssign({ __proto__: null }, reflect.imports[impt]);
            for (const { module, name } of wasmGlobalImports) {
              if (module !== impt) {
                continue;
              }

              wrappedModule[name] = wasmInstance[name];
            }
            reflect.imports[impt] = wrappedModule;
          }
        }

        const { exports } = new WebAssembly.Instance(compiled, reflect.imports);
        wasmInstances.set(module.getNamespace(), exports);
        for (const expt of exportsList) {
          let val = exports[expt];

          if (wasmGlobalExports.has(expt)) {
            try {

              val = val.value;
            } catch {

              continue;
            }
          }
          reflect.exports[expt].set(val);
        }
      });

      module.setModuleSourceObject(compiled);
      return module;
    });

    translators.set('addon', function translateAddon(url, translateContext, parentURL) {
      emitExperimentalWarning('Importing addons');

      const { source } = translateContext;

      if (source !== null) {
        throw new ERR_INVALID_RETURN_PROPERTY_VALUE(
          'null',
          'load',
          'source',
          source);
      }

      debug(`Translating addon ${url}`, translateContext);

      return createCJSNoSourceModuleWrap(url, parentURL);
    });

    translators.set('commonjs-typescript', function(url, translateContext, parentURL) {
      const { source } = translateContext;
      assertBufferSource(source, true, 'load');
      debug(`Translating TypeScript ${url}`, translateContext);
      translateContext.source = stripTypeScriptModuleTypes(stringify(source), url);
      return FunctionPrototypeCall(translators.get('commonjs'), this, url, translateContext, parentURL);
    });

    translators.set('module-typescript', function(url, translateContext, parentURL) {
      const { source } = translateContext;
      assertBufferSource(source, true, 'load');
      debug(`Translating TypeScript ${url}`, translateContext);
      translateContext.source = stripTypeScriptModuleTypes(stringify(source), url);
      return FunctionPrototypeCall(translators.get('module'), this, url, translateContext, parentURL);
    });

    translators.set('text', function textStrategy(url, translateContext) {
      emitExperimentalWarning('Text import');
      let { source } = translateContext;
      assertBufferSource(source, true, 'load');
      source = stringify(source);
      return new ModuleWrap(url, undefined, ['default'], function() {
        this.setExport('default', source);
      });
    });
  },

  "internal/modules/esm/utils": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayIsArray,
      ObjectFreeze,
      SafeSet,
      SafeWeakMap,
      Symbol,
    } = primordials;

    const {
      privateSymbols: {
        host_defined_option_symbol,
        module_source_private_symbol: kModuleSource,
      },
    } = internalBinding('util');
    const {
      embedder_module_hdo,
      source_text_module_default_hdo,
      vm_dynamic_import_default_internal,
      vm_dynamic_import_main_context_default,
      vm_dynamic_import_missing_flag,
      vm_dynamic_import_no_callback,
    } = internalBinding('symbols');

    const {
      ModuleWrap,
      setImportModuleDynamicallyCallback,
      setInitializeImportMetaObjectCallback,
    } = internalBinding('module_wrap');
    const {
      maybeCacheSourceMap,
    } = require('internal/source_map/source_map_cache');

    const {
      ERR_VM_DYNAMIC_IMPORT_CALLBACK_MISSING_FLAG,
      ERR_VM_DYNAMIC_IMPORT_CALLBACK_MISSING,
      ERR_INVALID_ARG_VALUE,
    } = require('internal/errors').codes;
    const { getOptionValue } = require('internal/options');
    const {
      emitExperimentalWarning,
      kEmptyObject,
    } = require('internal/util');
    const assert = require('internal/assert');
    const {
      normalizeReferrerURL,
      loadBuiltinModuleForEmbedder,
    } = require('internal/modules/helpers');

    let defaultConditions;

    function getDefaultConditions() {
      assert(defaultConditions !== undefined);
      return defaultConditions;
    }

    let defaultConditionsSet;

    function getDefaultConditionsSet() {
      assert(defaultConditionsSet !== undefined);
      return defaultConditionsSet;
    }

    function initializeDefaultConditions() {
      const userConditions = getOptionValue('--conditions');
      const noAddons = getOptionValue('--no-addons');
      const addonConditions = noAddons ? [] : ['node-addons'];
      const moduleConditions = getOptionValue('--require-module') ? ['module-sync'] : [];
      defaultConditions = ObjectFreeze([
        'node',
        'import',
        ...moduleConditions,
        ...addonConditions,
        ...userConditions,
      ]);
      defaultConditionsSet = new SafeSet(defaultConditions);
    }

    function getConditionsSet(conditions) {
      if (conditions !== undefined && conditions !== getDefaultConditions()) {
        if (!ArrayIsArray(conditions)) {
          throw new ERR_INVALID_ARG_VALUE('conditions', conditions,
                                          'expected an array');
        }
        return new SafeSet(conditions);
      }
      return getDefaultConditionsSet();
    }

    const moduleRegistries = new SafeWeakMap();

    function registerModule(referrer, registry) {
      const idSymbol = internalBinding('module_wrap').idOf(referrer);
      if (idSymbol === vm_dynamic_import_no_callback ||
          idSymbol === vm_dynamic_import_missing_flag ||
          idSymbol === vm_dynamic_import_main_context_default ||
          idSymbol === vm_dynamic_import_default_internal) {

        return;
      }

      registry.callbackReferrer ??= referrer;
      moduleRegistries.set(idSymbol, registry);
    }

    function initializeImportMetaObject(symbol, meta, wrap) {
      const data = moduleRegistries.get(symbol);
      assert(data, `import.meta registry not found for ${wrap.url}`);
      const { initializeImportMeta, callbackReferrer } = data;
      if (initializeImportMeta !== undefined) {
        meta = initializeImportMeta(meta, callbackReferrer);
      }
    }

    function defaultImportModuleDynamicallyForModule(specifier, phase, attributes, referrerName) {
      const cascadedLoader = require('internal/modules/esm/loader').getOrInitializeCascadedLoader();
      return cascadedLoader.import(specifier, referrerName, attributes, phase);
    }

    function defaultImportModuleDynamicallyForScript(specifier, phase, attributes, referrerName) {
      const parentURL = normalizeReferrerURL(referrerName);
      const cascadedLoader = require('internal/modules/esm/loader').getOrInitializeCascadedLoader();
      return cascadedLoader.import(specifier, parentURL, attributes, phase);
    }

    function getBuiltinModuleWrapForEmbedder(specifier) {
      return loadBuiltinModuleForEmbedder(specifier).getESMFacade();
    }

    function importModuleDynamicallyForEmbedder(specifier, phase, attributes, referrerName) {

      return getBuiltinModuleWrapForEmbedder(specifier).getNamespace();
    }

    async function importModuleDynamicallyCallback(referrerSymbol, specifier, phase, attributes,
                                                   referrerName) {

      if (referrerSymbol === vm_dynamic_import_main_context_default) {
        emitExperimentalWarning('vm.USE_MAIN_CONTEXT_DEFAULT_LOADER');
        return defaultImportModuleDynamicallyForScript(specifier, phase, attributes, referrerName);
      }

      if (referrerSymbol === vm_dynamic_import_default_internal) {
        return defaultImportModuleDynamicallyForScript(specifier, phase, attributes, referrerName);
      }

      if (referrerSymbol === source_text_module_default_hdo) {
        return defaultImportModuleDynamicallyForModule(specifier, phase, attributes, referrerName);
      }

      if (referrerSymbol === embedder_module_hdo) {
        return importModuleDynamicallyForEmbedder(specifier, phase, attributes, referrerName);
      }

      if (moduleRegistries.has(referrerSymbol)) {
        const { importModuleDynamically, callbackReferrer } = moduleRegistries.get(referrerSymbol);
        if (importModuleDynamically !== undefined) {
          return importModuleDynamically(specifier, callbackReferrer, attributes, phase);
        }
      }
      if (referrerSymbol === vm_dynamic_import_missing_flag) {
        throw new ERR_VM_DYNAMIC_IMPORT_CALLBACK_MISSING_FLAG();
      }
      throw new ERR_VM_DYNAMIC_IMPORT_CALLBACK_MISSING();
    }

    let _shouldSpawnLoaderHookWorker = true;

    function initializeESM(shouldSpawnLoaderHookWorker = true) {
      _shouldSpawnLoaderHookWorker = shouldSpawnLoaderHookWorker;
      initializeDefaultConditions();

      setInitializeImportMetaObjectCallback(initializeImportMetaObject);
      setImportModuleDynamicallyCallback(importModuleDynamicallyCallback);
    }

    function shouldSpawnLoaderHookWorker() {
      return _shouldSpawnLoaderHookWorker;
    }

    const SourceTextModuleTypes = {
      kInternal: 'internal',
      kEmbedder: 'embedder',
      kUser: 'user',
      kFacade: 'facade',
    };

    function compileSourceTextModule(url, source, type, context = kEmptyObject) {
      let hostDefinedOptions;
      switch (type) {
        case SourceTextModuleTypes.kFacade:
        case SourceTextModuleTypes.kInternal:
          hostDefinedOptions = undefined;
          break;
        case SourceTextModuleTypes.kEmbedder:
          hostDefinedOptions = embedder_module_hdo;
          break;
        case SourceTextModuleTypes.kUser:
          hostDefinedOptions = source_text_module_default_hdo;
          break;
        default:
          assert.fail(`Unknown SourceTextModule type: ${type}`);
      }

      const wrap = new ModuleWrap(url, undefined, source, 0, 0, hostDefinedOptions);

      if (type === SourceTextModuleTypes.kFacade) {
        return wrap;
      }

      const { isMain } = context;
      if (isMain) {
        wrap.isMain = true;
      }

      if (wrap.hasTopLevelAwait &&
          getOptionValue('--experimental-print-required-tla')) {
        wrap[kModuleSource] = source;
      }

      if (wrap.sourceMapURL) {
        maybeCacheSourceMap(url, source, wrap, false, wrap.sourceURL, wrap.sourceMapURL);
      }

      if (type === SourceTextModuleTypes.kEmbedder) {

        const requests = wrap.getModuleRequests();
        const modules = requests.map(({ specifier }) => getBuiltinModuleWrapForEmbedder(specifier));
        wrap.link(modules);
        wrap.instantiate();
        wrap.evaluate(-1, false);
      }
      return wrap;
    }

    const kImportInImportedESM = Symbol('kImportInImportedESM');
    const kImportInRequiredESM = Symbol('kImportInRequiredESM');
    const kRequireInImportedCJS = Symbol('kRequireInImportedCJS');

    const requestTypes = { kImportInImportedESM, kImportInRequiredESM, kRequireInImportedCJS };

    module.exports = {
      embedder_module_hdo,
      registerModule,
      initializeESM,
      getDefaultConditions,
      getConditionsSet,
      shouldSpawnLoaderHookWorker,
      compileSourceTextModule,
      SourceTextModuleTypes,
      requestTypes,
    };
  },

  "internal/modules/run_main": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      StringPrototypeEndsWith,
      globalThis,
    } = primordials;

    const { getOptionValue } = require('internal/options');

    const { loaderMethods } = require('internal/modules/helpers');
    const path = require('path');
    const { pathToFileURL, URL } = require('internal/url');
    const { kEmptyObject, getCWDURL } = require('internal/util');
    const {
      hasUncaughtExceptionCaptureCallback,
    } = require('internal/process/execution');
    const {
      triggerUncaughtException,
    } = internalBinding('errors');
    const {
      privateSymbols: {
        entry_point_promise_private_symbol,
      },
    } = internalBinding('util');

    function resolveMainPath(main) {

      let mainPath;

      const { Module } = require('internal/modules/cjs/loader');
      mainPath = Module._findPath(path.resolve(main), null, true);
      if (!mainPath) { return; }

      const preserveSymlinksMain = getOptionValue('--preserve-symlinks-main');
      if (!preserveSymlinksMain) {
        mainPath = loaderMethods.realpathSync(mainPath);
      }

      return mainPath;
    }

    function shouldUseESMLoader(mainPath) {

      const userLoaders = getOptionValue('--experimental-loader');

      const userImports = getOptionValue('--import');
      if (userLoaders.length > 0 || userImports.length > 0) { return true; }

      if (mainPath && StringPrototypeEndsWith(mainPath, '.mjs')) { return true; }
      if (mainPath && StringPrototypeEndsWith(mainPath, '.wasm')) { return true; }
      if (!mainPath || StringPrototypeEndsWith(mainPath, '.cjs')) { return false; }

      if (getOptionValue('--strip-types')) {
        if (!mainPath || StringPrototypeEndsWith(mainPath, '.cts')) { return false; }

        if (mainPath && StringPrototypeEndsWith(mainPath, '.mts')) { return true; }
      }

      const type = loaderMethods.getNearestParentPackageJSONType(mainPath);

      if (type === undefined || type === 'none') {
        return false;
      }

      return type === 'module';
    }

    async function asyncRunEntryPointWithESMLoader(callback) {
      const cascadedLoader = require('internal/modules/esm/loader').getOrInitializeCascadedLoader();
      try {
        const userImports = getOptionValue('--import');
        if (userImports.length > 0) {
          const parentURL = getCWDURL().href;
          for (let i = 0; i < userImports.length; i++) {
            await cascadedLoader.import(userImports[i], parentURL, kEmptyObject);
          }
        } else {
          cascadedLoader.waitForAsyncLoaderHookInitialization();
        }

        require('internal/process/pre_execution').finishVfsMounts();
        await callback(cascadedLoader);
      } catch (err) {
        if (hasUncaughtExceptionCaptureCallback()) {
          process._fatalException(err);
          return;
        }
        triggerUncaughtException(
          err,
          true,
        );
      }
    }

    function runEntryPointWithESMLoader(callback) {
      const promise = asyncRunEntryPointWithESMLoader(callback);

      globalThis[entry_point_promise_private_symbol] = promise;
      return promise;
    }

    function executeUserEntryPoint(main = process.argv[1]) {
      if (getOptionValue('[vfs_load_set]')) {

        runEntryPointWithESMLoader(() => {
          const { getVfsLoadRoot } = require('internal/process/pre_execution');
          const { wrapModuleLoad } = require('internal/modules/cjs/loader');
          return wrapModuleLoad(getVfsLoadRoot(), null, true);
        });
        return;
      }
      let useESMLoader;
      let resolvedMain;
      if (getOptionValue('--entry-url')) {
        useESMLoader = true;
      } else {
        resolvedMain = resolveMainPath(main);
        useESMLoader = shouldUseESMLoader(resolvedMain);
      }

      if (!useESMLoader) {
        const cjsLoader = require('internal/modules/cjs/loader');
        const { wrapModuleLoad } = cjsLoader;
        wrapModuleLoad(main, null, true);
      } else {
        const mainPath = resolvedMain || main;
        const mainURL = getOptionValue('--entry-url') ? new URL(mainPath, getCWDURL()) : pathToFileURL(mainPath);

        runEntryPointWithESMLoader((cascadedLoader) => {

          return cascadedLoader.import(mainURL, undefined, { __proto__: null }, undefined, true);
        });
      }
    }

    module.exports = {
      executeUserEntryPoint,
      runEntryPointWithESMLoader,
    };
  },

  "internal/data_url": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      RegExpPrototypeExec,
      RegExpPrototypeSymbolReplace,
      StringFromCharCodeApply,
      StringPrototypeCharCodeAt,
      StringPrototypeIndexOf,
      StringPrototypeSlice,
      TypedArrayPrototypeSubarray,
      Uint8Array,
    } = primordials;

    const assert = require('internal/assert');
    const { Buffer } = require('buffer');
    const { MIMEType } = require('internal/mime');

    let encoder;
    function lazyEncoder() {
      if (encoder === undefined) {
        const { TextEncoder } = require('internal/encoding');
        encoder = new TextEncoder();
      }

      return encoder;
    }

    const ASCII_WHITESPACE_REPLACE_REGEX = /[\u0009\u000A\u000C\u000D\u0020]/g

    function dataURLProcessor(dataURL) {

      assert(dataURL.protocol === 'data:');

      let input = URLSerializer(dataURL, true);

      input = StringPrototypeSlice(input, 5);

      const position = { position: 0 };

      let mimeType = collectASequenceOfCodePointsFast(
        ',',
        input,
        position,
      );

      const mimeTypeLength = mimeType.length;
      mimeType = removeASCIIWhitespace(mimeType, true, true);

      if (position.position >= input.length) {
        return 'failure';
      }

      position.position++;

      const encodedBody = StringPrototypeSlice(input, mimeTypeLength + 1);

      let body = stringPercentDecode(encodedBody);

      if (RegExpPrototypeExec(/;(\u0020){0,}base64$/i, mimeType) !== null) {

        const stringBody = isomorphicDecode(body);

        body = forgivingBase64(stringBody);

        if (body === 'failure') {
          return 'failure';
        }

        mimeType = StringPrototypeSlice(mimeType, 0, -6);

        mimeType = RegExpPrototypeSymbolReplace(/(\u0020)+$/, mimeType, '');

        mimeType = StringPrototypeSlice(mimeType, 0, -1);
      }

      if (mimeType[0] === ';') {
        mimeType = 'text/plain' + mimeType;
      }

      const mimeTypeRecord = MIMEType.parse(mimeType) ||
          new MIMEType('text/plain;charset=US-ASCII');

      return { mimeType: mimeTypeRecord, body };
    }

    function URLSerializer(url, excludeFragment = false) {
      const { href } = url;

      if (!excludeFragment) {
        return href;
      }

      const hashLength = url.hash.length;
      const serialized = hashLength === 0 ? href : StringPrototypeSlice(href, 0, href.length - hashLength);

      if (!hashLength && href[href.length - 1] === '#') {
        return StringPrototypeSlice(serialized, 0, -1);
      }

      return serialized;
    }

    function collectASequenceOfCodePointsFast(char, input, position) {
      const idx = StringPrototypeIndexOf(input, char, position.position);
      const start = position.position;

      if (idx === -1) {
        position.position = input.length;
        return StringPrototypeSlice(input, start);
      }

      position.position = idx;
      return StringPrototypeSlice(input, start, position.position);
    }

    function stringPercentDecode(input) {

      const bytes = lazyEncoder().encode(input);

      return percentDecode(bytes);
    }

    function isHexCharByte(byte) {

      return (byte >= 0x30 && byte <= 0x39) || (byte >= 0x41 && byte <= 0x46) || (byte >= 0x61 && byte <= 0x66);
    }

    function hexByteToNumber(byte) {
      return (

        byte >= 0x30 && byte <= 0x39 ?
          (byte - 48) :

          ((byte & 0xDF) - 55)
      );
    }

    function percentDecode(input) {
      const length = input.length;

      const output = new Uint8Array(length);
      let j = 0;

      for (let i = 0; i < length; ++i) {
        const byte = input[i];

        if (byte !== 0x25) {
          output[j++] = byte;

        } else if (
          byte === 0x25 &&
          !(isHexCharByte(input[i + 1]) && isHexCharByte(input[i + 2]))
        ) {
          output[j++] = 0x25;

        } else {

          output[j++] = (hexByteToNumber(input[i + 1]) << 4) | hexByteToNumber(input[i + 2]);

          i += 2;
        }
      }

      return length === j ? output : TypedArrayPrototypeSubarray(output, 0, j);
    }

    function forgivingBase64(data) {

      data = RegExpPrototypeSymbolReplace(ASCII_WHITESPACE_REPLACE_REGEX, data, '');

      let dataLength = data.length;

      if (dataLength % 4 === 0) {

        if (data[dataLength - 1] === '=') {
          --dataLength;
          if (data[dataLength - 1] === '=') {
            --dataLength;
          }
        }
      }

      if (dataLength % 4 === 1) {
        return 'failure';
      }

      if (RegExpPrototypeExec(/[^+/0-9A-Za-z]/, data.length === dataLength ? data : StringPrototypeSlice(data, 0, dataLength)) !== null) {
        return 'failure';
      }

      const buffer = Buffer.from(data, 'base64');
      return new Uint8Array(buffer.buffer, buffer.byteOffset, buffer.byteLength);
    }

    function isASCIIWhitespace(char) {

      return char === 0x00d || char === 0x00a || char === 0x009 || char === 0x00c || char === 0x020;
    }

    function removeASCIIWhitespace(str, leading = true, trailing = true) {
      return removeChars(str, leading, trailing, isASCIIWhitespace);
    }

    function removeChars(str, leading, trailing, predicate) {
      let lead = 0;
      let trail = str.length - 1;

      if (leading) {
        while (lead < str.length && predicate(StringPrototypeCharCodeAt(str, lead))) lead++;
      }

      if (trailing) {
        while (trail > 0 && predicate(StringPrototypeCharCodeAt(str, trail))) trail--;
      }

      return lead === 0 && trail === str.length - 1 ? str : StringPrototypeSlice(str, lead, trail + 1);
    }

    function isomorphicDecode(input) {

      const length = input.length;
      if ((2 << 15) - 1 > length) {
        return StringFromCharCodeApply(input);
      }
      let result = ''; let i = 0;
      let addition = (2 << 15) - 1;
      while (i < length) {
        if (i + addition > length) {
          addition = length - i;
        }
        result += StringFromCharCodeApply(TypedArrayPrototypeSubarray(input, i, i += addition));
      }
      return result;
    }

    module.exports = {
      dataURLProcessor,
      percentDecode,
    };
  },
  "internal/modules/typescript": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      validateOneOf,
      validateObject,
      validateString,
    } = require('internal/validators');
    const {
      emitExperimentalWarning,
      isUnderNodeModules,
      kEmptyObject,
    } = require('internal/util');
    const {
      ERR_INVALID_TYPESCRIPT_SYNTAX,
      ERR_UNSUPPORTED_NODE_MODULES_TYPE_STRIPPING,
      ERR_UNSUPPORTED_TYPESCRIPT_SYNTAX,
    } = require('internal/errors').codes;
    const assert = require('internal/assert');
    const {
      getCompileCacheEntry,
      saveCompileCacheEntry,
      cachedCodeTypes: { kStrippedTypeScript },
    } = internalBinding('modules');

    function stripTypeScriptTypes(code, options = kEmptyObject) {
      emitExperimentalWarning('stripTypeScriptTypes');
      validateString(code, 'code');
      validateObject(options, 'options');

      const {
        sourceMap = false,
        sourceUrl = '',
      } = options;
      const { mode = 'strip' } = options;
      validateOneOf(mode, 'options.mode', ['strip']);
      validateString(sourceUrl, 'options.sourceUrl');
      validateOneOf(sourceMap, 'options.sourceMap', [false, undefined]);

      return processTypeScriptCode(code, { filename: sourceUrl });
    }

    function processTypeScriptCode(code, { filename }) {
      const stripped = native.stripTypes(code);
      if (typeof stripped === 'string') {
        return filename ? `${stripped}\n\n//# sourceURL=${filename}` : stripped;
      }
      const [isUnsupported, message, line, snippet] = stripped;
      const error = isUnsupported ?
        new ERR_UNSUPPORTED_TYPESCRIPT_SYNTAX(message) :
        new ERR_INVALID_TYPESCRIPT_SYNTAX(message);
      error.stack = `${filename}:${line}\n${snippet}\n\n${error.stack}`;
      throw error;
    }

    function stripTypeScriptTypesForCoverage(code) {
      validateString(code, 'code');
      return processTypeScriptCode(code, {});
    }

    function stripTypeScriptModuleTypes(source, filename, sourceURL) {
      assert(typeof source === 'string');
      if (isUnderNodeModules(filename)) {
        throw new ERR_UNSUPPORTED_NODE_MODULES_TYPE_STRIPPING(filename);
      }
      const cached = (filename ? getCompileCacheEntry(source, filename, kStrippedTypeScript) : undefined);
      if (cached?.transpiled) {
        return cached.transpiled;
      }

      const transpiled = processTypeScriptCode(source, { filename: sourceURL ?? filename });
      if (cached) {
        saveCompileCacheEntry(cached.external, transpiled);
      }
      return transpiled;
    }

    module.exports = {
      stripTypeScriptModuleTypes,
      stripTypeScriptTypes,
      stripTypeScriptTypesForCoverage,
    };
  },
}, {
  "internal/bootstrap/realm": () => ({ BuiltinModule }),
  "internal/process/permission": internal.processPermission,
  "internal/fs/utils": internal.within(require, "node:fs"),
  "internal/source_map/source_map_cache": () => ({
    maybeCacheSourceMap() {},
    findSourceMap: () => undefined,
    getSourceMapsSupport: () => ({ enabled: false, nodeModules: false, generatedCode: false }),
  }),
  "internal/vm": () => ({
    makeContextifyScript: (code, filename) => ({ code, filename }),
    runScriptInThisContext: (script) => wraps.evaluate(script.code, script.filename),
  }),
  "internal/process/execution": () => process,
  "internal/process/pre_execution": () => ({ finishVfsMounts() {} }),
  // these run in a thread of their own
  "internal/modules/esm/hooks": () => {
    throw new codes.ERR_FEATURE_UNAVAILABLE_ON_PLATFORM("module.register()");
  },
});

const loader = load("internal/modules/cjs/loader");
const { Module } = loader;
const { privateSymbols } = internal.internalBinding("util");
loader.initializeCJS();
load("internal/modules/esm/utils").initializeESM(false);
const { runEntryPointWithESMLoader } = load("internal/modules/run_main");

// runs a program whose source the embedder has already read
function runSource(filename, source) {
  const full = path.resolve(filename);
  const main = new Module(full, null);
  main.id = ".";
  main.filename = full;
  main.paths = Module._nodeModulePaths(path.dirname(full));
  main[loader.kIsMainSymbol] = true;
  main[privateSymbols.module_source_private_symbol] = source;
  process.mainModule = main;
  Module._cache[full] = main;
  try {
    main.load(full);
  } catch (error) {
    delete Module._cache[full];
    throw error;
  }
  return main.exports;
}

loop.runSource = runSource;

const {
  entry_point_module_private_symbol: entryModule,
  entry_point_promise_private_symbol: entryPromise,
} = privateSymbols;
for (const symbol of [entryModule, entryPromise]) {
  Object.defineProperty(globalThis, symbol, { configurable: true, writable: true });
}

// where the program's own module still waits, if that's why it is ending
loop.unsettled = () => {
  const { [entryModule]: wrap, [entryPromise]: promise } = globalThis;
  if (wrap === undefined || promise === undefined) return undefined;
  const [state] = internal.internalBinding("util").getPromiseDetails(promise);
  return state === 0 ? wraps.waiting(wrap) : undefined;
};

// a program that fork started talks to the one that did over a channel, and
// node tells it so through its environment
function openChannel() {
  const { env } = require("node:process");
  const { NODE_CHANNEL_FD: fd, NODE_CHANNEL_SERIALIZATION_MODE: mode } = env;
  if (fd === undefined) return;
  delete env.NODE_CHANNEL_FD;
  delete env.NODE_CHANNEL_SERIALIZATION_MODE;
  if (!loop.modules.has("node:child_process")) return;
  loop.modules.load("node:child_process")._forkChild(Number(fd), mode ?? "json");
  if (env.NODE_UNIQUE_ID) {
    loop.modules.load("node:cluster")._setupWorker();
    delete env.NODE_UNIQUE_ID;
  }
}

const helpers = load("internal/modules/helpers");
const log = (text) => loop.modules.load("node:console").log(text);

// runs code that has no file: `spark -e`, or a script on stdin
function runCode(name, code) {
  const type = getOptionValue("--input-type");
  const isTyped = getOptionValue("--strip-types");
  if (type === "module") return runModuleCode(code);
  if (isTyped && type === "module-typescript") return runModuleCode(withoutTypes(code));
  if (isTyped && type === "commonjs-typescript") return runScriptCode(name, withoutTypes(code));
  const isModule = (source) =>
    type === "" && getOptionValue("--experimental-detect-module") &&
    !native.isScript(source) && native.isModule(source);
  if (isModule(code)) return runModuleCode(code);
  if (!isTyped || type !== "" || native.isScript(code)) return runScriptCode(name, code);
  let stripped;
  try {
    stripped = withoutTypes(code);
  } catch (problem) {
    explain(problem, () => wraps.evaluate(code, name));
  }
  if (isModule(stripped)) return runModuleCode(stripped);
  return runScriptCode(name, stripped);
}

const withoutTypes = (code) =>
  load("internal/modules/typescript").stripTypeScriptModuleTypes(code, "[eval]");

// code that is neither javascript nor typescript gives the error of the first,
// with what is wrong for the second in its stack
function explain({ message }, run) {
  try {
    run();
  } catch (error) {
    const lines = error.stack.split("\n");
    lines.splice(3, 0, message);
    error.stack = lines.join("\n");
    throw error;
  }
}

function runModuleCode(code) {
  if (getOptionValue("--print")) throw new codes.ERR_EVAL_ESM_CANNOT_PRINT();
  const url = `${pathToFileURL(`${process.cwd()}/`)}[eval1]`;
  runEntryPointWithESMLoader((loader) => loader.eval(code, url, true));
}

function runScriptCode(name, code) {
  const cwd = process.cwd();
  const module = new Module(name);
  module.filename = path.join(cwd, name);
  module.paths = Module._nodeModulePaths(cwd);
  globalThis.__filename = name;
  globalThis.__dirname = ".";
  globalThis.module = module;
  globalThis.exports = module.exports;
  globalThis.require = helpers.makeRequireFunction(module);
  helpers.addBuiltinLibsToObject(globalThis, "<eval>");
  const result = wraps.evaluate(code, name);
  if (getOptionValue("--print")) process.on("exit", () => log(result));
}

// says why the options that node got won't do, and with which code it ends then
function badOptions() {
  for (const note of internal.options.notes) process._rawDebug(note);
  const { problems } = internal.options;
  const isMode = ["", "delete", "throw"].includes(getOptionValue("--disable-proto"));
  if (problems.length === 0 && !isMode) problems.push("invalid mode passed to --disable-proto");
  if (problems.length === 0 && getOptionValue("--experimental-loader").length > 0) {
    problems.push("--experimental-loader isn't supported");
  }
  if (problems.length === 0) return;
  for (const problem of problems) process._rawDebug(`${process.argv0}: ${problem}`);
  process.reallyExit(isMode ? 9 : 12);
}

// ends the program when the time is up that --process-timeout gives it. Code that
// keeps running without a pause isn't stopped
function limitTime() {
  const limit = getOptionValue("--process-timeout");
  if (limit === "") return;
  const [, amount, unit] = /^(\d+)(.*)$/.exec(limit);
  const time = amount * { ms: 1, s: 1000, m: 60_000, h: 3_600_000 }[unit];
  const end = () => {
    const counts = { __proto__: null };
    for (const name of process.getActiveResourcesInfo()) counts[name] = (counts[name] ?? 0) + 1;
    const resources = Object.entries(counts)
      .map(([name, count]) => `\n    ${name}${count > 1 ? ` x${count}` : ""}`);
    process._rawDebug(
      `(node:${process.pid}) Process timed out after ${time}ms (--process-timeout). ` +
        "Exiting with code 124.\nMain thread was not executing JavaScript.\n" +
        `Resources keeping the event loop alive:${resources.join("")}`,
    );
    process.reallyExit(124);
  };
  const { setTimeout } = loop.modules.load("node:timers");
  // a timer can't wait for longer than this
  setTimeout(end, Math.min(time, 2 ** 31 - 1)).unref();
}

// a collection runs once the program is between two calls, not at once
function addGc() {
  const gc = (options) => {
    internal.internalBinding("v8").collect();
    if (options?.execution === "async") return Promise.resolve();
  };
  Object.defineProperty(globalThis, "gc", { value: gc, writable: true, configurable: true });
}

// `entry` is the program's own file, if it has one
function setUpPermissions(entry) {
  const { permission } = internal;
  if (permission !== undefined) {
    permission.setUp(entry);
    return;
  }
  const { ERR_MISSING_OPTION } = codes;
  for (const name of allowingOptions) {
    const value = getOptionValue(name);
    if (value === true || value.length > 0) throw new ERR_MISSING_OPTION("--permission");
  }
}
const allowingOptions = [
  "--allow-fs-read", "--allow-fs-write", "--allow-addons", "--allow-child-process", "--allow-net",
  "--allow-inspector", "--allow-wasi", "--allow-worker", "--allow-openssl-store",
];

// runs what the command line asks for
loop.runMain = () => {
  badOptions();
  if (getOptionValue("--version")) return log(process.version);
  if (getOptionValue("--completion-bash")) return log(loop.modules.load("spark:modes").completion());
  if (getOptionValue("--help")) return loop.modules.load("spark:modes").printHelp();
  if (getOptionValue("[has_run]")) {
    const { runScript } = loop.modules.load("spark:modes");
    return process.reallyExit(runScript(getOptionValue("--run"), process.argv.slice(1)));
  }
  const { argv } = process;
  const code = getOptionValue("[has_eval_string]") ? getOptionValue("--eval") : undefined;
  const main = argv[1];
  const named = code === undefined && Boolean(main) && main !== "-";
  setUpPermissions(named ? main : undefined);
  limitTime();
  openChannel();
  if (internal.options.hasForEngine("--expose-gc")) addGc();
  if (getOptionValue("--test")) {
    loop.modules.load("node:test");
    return loop.runTests();
  }
  if (named) argv[1] = path.resolve(main);
  Module._preloadModules(getOptionValue("--require"));
  if (getOptionValue("--check")) return named ? check(argv[1]) : checkSource(fs.readFileSync(0, "utf8"));
  if (code !== undefined) return runCode("[eval]", code);
  if (!named) return runCode("[stdin]", fs.readFileSync(0, "utf8"));
  Module.runMain();
};

// only says whether code from stdin is valid
function checkSource(source) {
  if (getOptionValue("--input-type") === "module") new ModuleWrap("[stdin]", undefined, source, 0, 0);
  else wraps.compileFunction(source, "[stdin]", parameters);
}

// and the same for a file
function check(file) {
  const found = Module._findPath(file, null, true) || file;
  const source = fs.readFileSync(found, "utf8");
  const isModule = found.endsWith(".mjs")
    || (found.endsWith(".js") && nearestPackage(found)?.[2] === "module")
    || compiler.containsModuleSyntax(source);
  if (isModule) new ModuleWrap(pathToFileURL(found).href, undefined, source, 0, 0);
  else wraps.compileFunction(source, found, parameters);
}

const packages = load("internal/modules/package_json_reader");

class SourceMap {
  constructor(payload) {
    this.payload = payload;
  }
}

Module.findPackageJSON = packages.findPackageJSON;
Module.constants = {
  __proto__: null,
  compileCacheStatus: { __proto__: null, FAILED: 0, ENABLED: 1, ALREADY_ENABLED: 2, DISABLED: 3 },
};
Module.enableCompileCache = helpers.enableCompileCache;
Module.flushCompileCache = () => {};
Module.getCompileCacheDir = helpers.getCompileCacheDir;
Module.findSourceMap = () => undefined;
Module.SourceMap = SourceMap;
Module.getSourceMapsSupport = () => ({
  __proto__: null,
  enabled: false,
  nodeModules: false,
  generatedCode: false,
});
Module.setSourceMapsSupport = () => {};
Module.register = function register() {
  throw new codes.ERR_METHOD_NOT_IMPLEMENTED("module.register()");
};
Module.stripTypeScriptTypes = load("internal/modules/typescript").stripTypeScriptTypes;

module.exports = Module;
