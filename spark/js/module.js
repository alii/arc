"use strict";

// node's own commonjs loader, lib/internal/modules/cjs/loader.js, and the
// files it's made of. The bindings below read package.json files and compile
// source for it

const loop = require("spark:loop");
const internal = require("spark:internal");
const fs = require("node:fs");
const path = require("node:path");
const process = require("node:process");
const { fileURLToPath } = require("node:url");
const { codes } = internal.load("internal/errors");
const { getOptionValue } = internal.find("internal/options");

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
    return exports && { id, filename: `${id}.js`, exports, compileForPublicLoader: () => exports };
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
  syncExports() {}
  getESMFacade() {}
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
  "node:net": ["internal/net", "internal/blocklist", "internal/socketaddress"],
  "node:perf_hooks": ["internal/perf", "internal/histogram"],
  "node:querystring": ["internal/querystring"],
  "node:readline": ["internal/readline"],
  "node:stream": ["internal/streams"],
  "node:stream/web": ["internal/webstreams"],
  "node:timers": ["internal/timers", "internal/linkedlist", "internal/priority_queue"],
  "node:url": ["internal/url"],
  "node:util": [
    "internal/util", "internal/mime", "internal/encoding", "internal/error",
  ],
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
  for (;;) {
    if (path.basename(directory) !== "node_modules") {
      const found = readPackage(path.join(directory, "package.json"));
      if (found !== undefined) return found;
    }
    const parent = path.dirname(directory);
    if (parent === directory) return undefined;
    directory = parent;
  }
}

function packageScope(resolved) {
  let url = new URL("./package.json", resolved);
  for (;;) {
    if (url.pathname.endsWith("node_modules/package.json")) break;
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
}));

const defaultImport = Symbol("vm_dynamic_import_default_internal");

const compiler = {
  containsModuleSyntax(source) {
    return !native.isScript(wrapped(source)) && native.isModule(source);
  },
  compileFunctionForCJSLoader(source, filename, isSeaMain, detectModule) {
    let compiled;
    try {
      compiled = evaluate(wrapped(source));
    } catch (error) {
      if (detectModule && native.isModule(source)) {
        return { canParseAsESM: true, function: undefined, sourceMapURL: undefined };
      }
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

const evaluate = eval;

// the parameters share the first line with the source to keep its line numbers
// right
function wrapped(source) {
  if (source.startsWith("#!")) source = "//" + source;
  return `(function (exports, require, module, __filename, __dirname) {${source}\n})`;
}

internal.addBinding("contextify", () => compiler);
internal.addBinding("symbols", () => ({
  vm_dynamic_import_default_internal: defaultImport,
  vm_dynamic_import_main_context_default: Symbol("vm_dynamic_import_main_context_default"),
  vm_dynamic_import_missing_flag: Symbol("vm_dynamic_import_missing_flag"),
  vm_dynamic_import_no_callback: Symbol("vm_dynamic_import_no_callback"),
  vm_context_no_contextify: Symbol("vm_context_no_contextify"),
  source_text_module_default_hdo: Symbol("source_text_module_default_hdo"),
  messaging_clone_symbol: Symbol("messaging_clone_symbol"),
  messaging_deserialize_symbol: Symbol("messaging_deserialize_symbol"),
  messaging_transfer_symbol: Symbol("messaging_transfer_symbol"),
  messaging_transfer_list_symbol: Symbol("messaging_transfer_list_symbol"),
  entry_point_module_private_symbol: Symbol("entry_point_module"),
}));
internal.addBinding("credentials", () => ({
  safeGetenv: (name) => process.env[name],
  implementsPosixCredentials: true,
}));
internal.addBinding("url", () => ({
  canParse: (input, base) => URL.canParse(input, base),
}));
internal.addBinding("module_wrap", () => ({
  kInstantiated: 2,
  kEvaluated: 4,
  createRequiredModuleFacade: (wrap) => wrap,
  setImportModuleDynamicallyCallback() {},
  setInitializeImportMetaObjectCallback() {},
}));
internal.addBinding("wasm_web_api", () => ({}));

// set when the program's own file turns out to be an es module, which the
// embedder has to run itself
let mainIsModule = false;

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
    };

    function initializeExtensionFormatMap() {
      if (getOptionValue('--experimental-addon-modules')) {
        extensionFormatMap['.node'] = 'addon';
      }

      if (getOptionValue('--strip-types')) {
        extensionFormatMap['.ts'] = 'module-typescript';
        extensionFormatMap['.mts'] = 'module-typescript';
        extensionFormatMap['.cts'] = 'commonjs-typescript';
      }
    }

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
}, {
  "internal/bootstrap/realm": () => ({ BuiltinModule }),
  "internal/process/permission": () => ({ isEnabled: () => false, has: () => true }),
  "internal/fs/utils": internal.within(require, "node:fs"),
  "internal/source_map/source_map_cache": () => ({
    maybeCacheSourceMap() {},
    findSourceMap: () => undefined,
  }),
  "internal/vm": () => ({
    makeContextifyScript: (code, filename) => ({ code, filename }),
    runScriptInThisContext: (script) => evaluate(script.code),
  }),
  "internal/modules/run_main": () => ({
    executeUserEntryPoint(main = process.argv[1]) {
      load("internal/modules/cjs/loader").wrapModuleLoad(main, null, true);
    },
    runEntryPointWithESMLoader() {
      mainIsModule = true;
    },
  }),
  "internal/modules/esm/utils": () => ({
    getConditionsSet: (conditions) =>
      new Set(conditions ?? ["node", "import", "module-sync", "node-addons"]),
    getDefaultConditions: () => ["node", "import", "module-sync", "node-addons"],
  }),
  "internal/modules/esm/loader": () => ({
    getOrInitializeCascadedLoader: () => ({
      importSyncForRequire(module, filename) {
        throw new codes.ERR_REQUIRE_ESM(filename, true, module.parent?.filename);
      },
    }),
  }),
});

const loader = load("internal/modules/cjs/loader");
const { Module } = loader;
const { privateSymbols } = internal.internalBinding("util");
loader.initializeCJS();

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
  const cwd = process.cwd();
  if (type === "module" || (type === "" && !native.isScript(code) && native.isModule(code))) {
    return [path.join(cwd, "[eval1]"), code];
  }
  const module = new Module(name);
  module.filename = path.join(cwd, name);
  module.paths = Module._nodeModulePaths(cwd);
  globalThis.__filename = name;
  globalThis.__dirname = ".";
  globalThis.module = module;
  globalThis.exports = module.exports;
  globalThis.require = helpers.makeRequireFunction(module);
  helpers.addBuiltinLibsToObject(globalThis, "<eval>");
  const result = evaluate(code);
  if (getOptionValue("--print")) process.on("exit", () => log(result));
}

const rejectionModes = ["none", "strict", "throw", "warn", "warn-with-error-codes"];

// what node says when it can't go by the options it got
function badOption() {
  const mode = getOptionValue("--unhandled-rejections");
  if (mode !== "" && mode !== false && !rejectionModes.includes(mode)) {
    return "invalid value for --unhandled-rejections";
  }
  // a program that counts on it must not run without it
  if (getOptionValue("--permission")) return "--permission isn't supported";
  return undefined;
}

// runs what the command line asks for. An es module comes back as its path and
// its source
loop.runMain = () => {
  mainIsModule = false;
  openChannel();
  const problem = badOption();
  if (problem !== undefined) {
    process._rawDebug(`${process.argv0}: ${problem}`);
    process.reallyExit(9);
  }
  if (getOptionValue("--version")) return log(process.version);
  const { argv } = process;
  const code = getOptionValue("--eval");
  const main = argv[1];
  const named = code === false && main !== undefined && main !== "-";
  if (named) argv[1] = path.resolve(main);
  Module._preloadModules(getOptionValue("--require"));
  if (code !== false) return runCode("[eval]", code);
  if (!named) return runCode("[stdin]", fs.readFileSync(0, "utf8"));
  const found = Module._findPath(argv[1], null, true);
  const isModule = found && (found.endsWith(".mjs")
    || (found.endsWith(".js") && nearestPackage(found)?.[2] === "module"));
  if (!isModule && getOptionValue("--check")) {
    evaluate(wrapped(fs.readFileSync(found || argv[1], "utf8")));
    return;
  }
  if (!isModule) loader.wrapModuleLoad(argv[1], null, true);
  if (isModule || mainIsModule) return [found, fs.readFileSync(found, "utf8")];
};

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
Module.stripTypeScriptTypes = function stripTypeScriptTypes() {
  throw new codes.ERR_NO_TYPESCRIPT();
};

module.exports = Module;
