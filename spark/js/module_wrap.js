"use strict";

// node's native module wrap: one es module, or one whose exports javascript
// sets. Arc compiles and links them, and the order to run them in is worked
// out here, as in the spec's cyclic module records

const internal = require("spark:internal");
const { privateSymbols } = internal.internalBinding("util");
const symbols = internal.internalBinding("symbols");
const { codes } = internal.load("internal/errors");
const {
  arrow_message_private_symbol: arrow,
  decorated_private_symbol: decorated,
} = privateSymbols;

const UNINSTANTIATED = 0;
const INSTANTIATED = 2;
const EVALUATING = 3;
// it, or one it needs, waits at a top-level await. V8 calls that evaluated
const WAITING = 3.5;
const EVALUATED = 4;
const ERRORED = 5;

const kSourcePhase = 1;
const kDeferPhase = 2;
const kEvaluationPhase = 3;
const phases = { source: kSourcePhase, evaluation: kEvaluationPhase, defer: kDeferPhase };
// the modules that an import with `defer` has reached, by their keys
const deferred = new Map();

const known = new Map();
// what node keeps under a private symbol: who has to be asked when a module, a
// script, a function or a context imports something
const ids = new WeakMap();
const idOf = (object) => ids.get(object);
const setId = (object, id) => ids.set(object, id);
// the objects that node:vm made contexts of, with each one's realm
const contexts = new WeakMap();
// and who is asked when code in a realm imports something and has no origin
const contextIds = new WeakMap();
const main = { realm: native.realm(), ownJobs: false };
let importDynamically;
let fillMeta;
let makeResolve;
let awaited = 0;

const list = (items) => items.map((item) => `${item}\0`).join("");

function makeRequest([specifier, phase, ...pairs]) {
  const attributes = { __proto__: null };
  for (let i = 0; i < pairs.length; i += 2) attributes[pairs[i]] = pairs[i + 1];
  Object.freeze(attributes);
  return Object.freeze({ __proto__: null, specifier, attributes, phase: phases[phase] });
}

// the lines that go above an error to show where it is
function pointAt(name, source, line, column, first = 1) {
  const text = source.split("\n")[line];
  const long = /^[\w$]+/.exec(text.slice(column))?.[0].length ?? 1;
  return `${name}:${line + first}\n${text}\n${" ".repeat(column)}${"^".repeat(long)}\n`;
}

function setPlace(error, value) {
  const hidden = { configurable: true, writable: true };
  Object.defineProperties(error, { [arrow]: { ...hidden, value }, [decorated]: hidden });
}

// marks where a source is invalid on the error that says so. `goal` is what it was
// to be, and `first` the number of its first line
function placed(error, name, source, goal, first = 1, parameters = "") {
  const place = native.mistake(source, goal, parameters);
  if (place !== undefined) setPlace(error, pointAt(name, source, ...place, first));
  return error;
}

// node puts the place of an error above its stack
function decorate(error, place) {
  if (typeof error !== "object" || error === null || error[decorated]) return;
  if (place !== undefined) setPlace(error, place);
  const { stack, [arrow]: above } = error;
  if (typeof above !== "string" || typeof stack !== "string") return;
  error.stack = `${above}\n${stack}`;
  error[decorated] = true;
}

function evaluate(source, name) {
  try {
    return native.evaluate(source, name);
  } catch (error) {
    throw error instanceof SyntaxError ? placed(error, name, source, "script") : error;
  }
}

// makes a function out of the text of its body. The names of its parameters are
// joined, with a zero byte after each
function compileFunction(source, name, parameters) {
  try {
    return native.compileFunction(source, name, parameters);
  } catch (error) {
    throw error instanceof SyntaxError
      ? placed(error, name, source, "function", 1, parameters)
      : error;
  }
}

// nothing here can keep what a compiler made, so what stands for it only says
// which source it was for
function cacheOf(source) {
  let hash = 0;
  for (let i = 0; i < source.length; i++) {
    hash = (Math.imul(hash, 31) + source.charCodeAt(i)) >>> 0;
  }
  return require("node:buffer").Buffer.from(`spark ${process.version} ${source.length} ${hash}`);
}

function isCacheOf({ buffer, byteOffset, byteLength }, source) {
  return cacheOf(source).equals(require("node:buffer").Buffer.from(buffer, byteOffset, byteLength));
}

class ModuleWrap {
  #key;
  #status = UNINSTANTIATED;
  #error;
  // what arc compiled, or the names a synthetic module exports
  #code;
  #steps;
  #requests;
  #linked;
  #meta;
  #namespace;
  // what an import with `defer` gets, which evaluates the module when it's used
  #deferred;
  #source;
  // what an import of its source gets
  #sourceObject;
  #waiting;
  #context;
  // as in the spec
  #index = 0;
  #ancestor = 0;
  #cycleRoot;
  #order;
  #pending = 0;
  #parents = [];
  #capability;

  constructor(url, context, source, ...rest) {
    this.url = url;
    this.#key = `${known.size}:${url}`;
    this.#context = context === undefined ? main : contexts.get(context);
    let id;
    if (Array.isArray(source)) {
      this.synthetic = true;
      this.hasTopLevelAwait = false;
      this.#steps = rest[0];
      if (typeof rest[1] === "object") this[symbols.imported_cjs_symbol] = rest[1];
      this.#code = list([...new Set(source)]);
      this.#requests = [];
      this.#linked = [];
    } else {
      this.synthetic = false;
      if (typeof rest[2] === "symbol") id = rest[2];
      else if (rest[2] !== undefined && !isCacheOf(rest[2], source)) {
        const error = new Error("cachedData buffer was rejected");
        error.code = "ERR_VM_MODULE_CACHED_DATA_REJECTED";
        throw error;
      }
      const first = (rest[0] ?? 0) + 1;
      let compiled;
      try {
        compiled = native.compile(this.#key, url, first, source, this.#context.realm);
      } catch (error) {
        throw placed(error, url, source, "module", first);
      }
      const [code, awaits, meta, requests] = compiled;
      this.#code = code;
      this.#source = source;
      this.hasTopLevelAwait = awaits;
      if (meta) this.#meta = { __proto__: null };
      this.#requests = Object.freeze(requests.map(makeRequest));
      this.sourceMapURL = sourceMapOf(source);
      this.sourceURL = undefined;
    }
    setId(this, id ?? Symbol(url));
    known.set(this.#key, this);
  }

  createCachedData() {
    return cacheOf(this.#source);
  }

  getModuleRequests() {
    return this.#requests;
  }

  link(modules) {
    const first = new Map();
    for (const [at, { specifier, attributes, phase }] of this.#requests.entries()) {
      const key = JSON.stringify([specifier, attributes]);
      const before = first.get(key);
      if (before === undefined) first.set(key, at);
      else if (modules[before] !== modules[at]) {
        throw new codes.ERR_MODULE_LINK_MISMATCH(
          `Module request 'ModuleCacheKey("${specifier}")' at index ${at} must be linked ` +
            `to the same module requested at index ${before}`,
        );
      }
    }
    this.#linked = Array.from(modules);
  }

  instantiate() {
    if (this.#status !== UNINSTANTIATED) return;
    if (this.#linked === undefined) {
      throw new codes.ERR_VM_MODULE_LINK_FAILURE("module is not linked", undefined);
    }
    const graph = new Set();
    this.#gather(graph);
    const args = [this.#context.realm, evaluateDeferred];
    // for each module of which something imports the source, one whose default export
    // is that
    const sources = new Map();
    for (const wrap of graph) {
      const asked = wrap.#namespace !== undefined ? [] : (wrap.#linked ?? []).map((other, at) => {
        if (wrap.#requests[at].phase !== kSourcePhase) return other.#key;
        const key = `source:${other.#key}`;
        sources.set(key, other.getModuleSourceObject());
        return key;
      });
      args.push(wrap.#key, wrap.#namespace ?? wrap.#code, list(asked), wrap.#meta, wrap.#deferred);
    }
    for (const key of sources.keys()) args.push(key, list(["default"]), "", undefined, undefined);
    let linked;
    try {
      linked = native.link(...args);
    } catch (error) {
      throw markMissing(error, graph);
    }
    let at = 0;
    for (const wrap of graph) {
      if (wrap.#namespace === undefined) {
        wrap.#namespace = linked[at];
        wrap.#code = linked[at + 1];
        wrap.#status = INSTANTIATED;
      }
      if (wrap.#deferred === undefined && linked[at + 2] !== undefined) {
        wrap.#deferred = linked[at + 2];
        deferred.set(wrap.#key, wrap);
      }
      at += 3;
    }
    for (const source of sources.values()) {
      native.setExport(linked[at], "default", source);
      at += 3;
    }
  }

  // the modules that have to be there for this one, where it may want others only
  // for their source
  get #needed() {
    return (this.#linked ?? []).filter((_, at) => this.#requests[at].phase !== kSourcePhase);
  }

  // every module in reach that isn't linked yet, and the linked ones they need
  #gather(graph) {
    if (graph.has(this)) return;
    graph.add(this);
    if (this.#namespace !== undefined) return;
    if (this.#linked === undefined) {
      const [first] = this.#requests;
      if (first === undefined) {
        this.#linked = [];
        return;
      }
      throw new codes.ERR_VM_MODULE_LINK_FAILURE(
        `request for '${first.specifier}' can not be resolved on module '${this.url}' that is not linked`,
        undefined,
      );
    }
    for (const other of this.#needed) other.#gather(graph);
  }

  // points at the import of a name that the module it's from doesn't have
  #markMissing(error, asked, name) {
    const at = this.#requests.findIndex(
      ({ specifier, phase }) => specifier === asked && phase !== kSourcePhase,
    );
    if (at === -1 || this.#source === undefined || this.#linked[at].#has(name)) return false;
    const lines = this.#source.split("\n");
    const from = lines.findIndex((line) => line.includes(`'${asked}'`) || line.includes(`"${asked}"`));
    // a long list of names has a line for each
    let line = from;
    while (line > 0 && !lines[line].includes(name) && !lines[line].includes("import")) line--;
    if (!lines[line]?.includes(name)) line = Math.max(from, 0);
    const column = Math.max(lines[line].indexOf(name), 0);
    setPlace(error, pointAt(this.url, this.#source, line, column));
    return true;
  }

  static markMissing(error, graph) {
    const [, asked, name] =
      /^The requested module '(.*)' (?:does not provide an|provides an ambiguous) export named '(.*)'$/s
        .exec(error?.message) ?? [];
    if (asked === undefined) return error;
    for (const wrap of graph) if (wrap.#markMissing(error, asked, name)) break;
    return error;
  }

  #has(name) {
    return this.synthetic && this.#code !== undefined && this.#code.split("\0").includes(name);
  }

  // where each module that waits at a top-level await does
  static waiting(top) {
    const seen = new Set([top]);
    const found = [];
    for (const wrap of seen) {
      const line = wrap.#waiting && native.line(wrap.#waiting);
      if (line !== undefined) {
        const text = wrap.#source.split("\n")[line - 1];
        const column = Math.max(text.indexOf("await"), 0);
        found.push(`${wrap.url}:${line}\n${text}\n${" ".repeat(column)}^\n`);
      }
      for (const other of wrap.#needed) seen.add(other);
    }
    return found;
  }

  evaluate(_timeout, _breakOnSigint) {
    const top = this.#status === WAITING || this.#status === EVALUATED || this.#status === ERRORED
      ? this.#cycleRoot ?? this
      : this;
    if (top.#capability !== undefined) return top.#capability.promise;
    const capability = Promise.withResolvers();
    top.#capability = capability;
    const stack = [];
    try {
      top.#visit(stack, 0);
      if (top.#order === undefined) capability.resolve(undefined);
    } catch (error) {
      for (const wrap of stack) wrap.#fail(error);
      if (stack.length === 0) top.#fail(error);
      capability.reject(error);
    }
    return capability.promise;
  }

  evaluateSync() {
    if (this.#status !== ERRORED && this.hasAsyncGraph) {
      throw new codes.ERR_REQUIRE_ASYNC_MODULE();
    }
    this.evaluate().catch(() => {});
    if (this.#status === ERRORED) throw this.#error;
    return this.#namespace;
  }

  #fail(error) {
    this.#status = ERRORED;
    this.#error = error;
    this.#code = undefined;
  }

  // InnerModuleEvaluation
  #visit(stack, index) {
    if (this.#status === ERRORED) throw this.#error;
    if (this.#status !== INSTANTIATED) return index;
    this.#status = EVALUATING;
    this.#index = this.#ancestor = index++;
    stack.push(this);
    const needed = [];
    this.#linked.forEach((other, at) => {
      const { phase } = this.#requests[at];
      if (phase === kDeferPhase) other.#waitingIn(new Set(), needed);
      else if (phase === kEvaluationPhase && !needed.includes(other)) needed.push(other);
    });
    for (let other of needed) {
      index = other.#visit(stack, index);
      if (other.#status === EVALUATING) {
        this.#ancestor = Math.min(this.#ancestor, other.#ancestor);
      } else {
        other = other.#cycleRoot;
        if (other.#status === ERRORED) throw other.#error;
      }
      if (other.#order !== undefined && other.#status !== EVALUATED) {
        this.#pending++;
        other.#parents.push(this);
      }
    }
    if (this.#pending > 0 || this.hasTopLevelAwait) {
      this.#order = awaited++;
      if (this.#pending === 0) this.#runWaiting();
    } else {
      this.#run();
    }
    if (this.#ancestor === this.#index) {
      let wrap;
      do {
        wrap = stack.pop();
        wrap.#status = wrap.#order === undefined ? EVALUATED : WAITING;
        wrap.#cycleRoot = this;
      } while (wrap !== this);
    }
    return index;
  }

  // GatherAsynchronousTransitiveDependencies. What waits at a top-level await can't
  // be put off
  #waitingIn(seen, found) {
    if (seen.has(this) || this.#status === EVALUATING || this.#status === EVALUATED) return;
    seen.add(this);
    if (this.hasTopLevelAwait) {
      if (!found.includes(this)) found.push(this);
      return;
    }
    this.#needed.forEach((other) => other.#waitingIn(seen, found));
  }

  // ReadyForSyncExecution
  #isReady(seen) {
    if (seen.has(this) || this.#status === EVALUATED || this.#status === ERRORED) return true;
    seen.add(this);
    if (this.#status !== INSTANTIATED || this.hasTopLevelAwait) return false;
    return this.#needed.every((other) => other.#isReady(seen));
  }

  // EnsureDeferredNamespaceEvaluation
  static evaluateDeferred(key) {
    const wrap = deferred.get(key);
    if (!wrap.#isReady(new Set())) {
      throw new TypeError(`Cannot evaluate '${wrap.url}' now, as it or a module that it needs isn't done`);
    }
    wrap.evaluate().catch(() => {});
    if (wrap.#status === ERRORED) throw wrap.#error;
  }

  #run() {
    const code = this.#code;
    this.#code = undefined;
    // one that waits may have to show where
    if (!this.hasTopLevelAwait) this.#source = undefined;
    if (this.synthetic) return Reflect.apply(this.#steps, this, []);
    if (this.#meta !== undefined) this.#describe(this.#meta);
    const pending = native.run(code, this.#context.realm);
    if (pending === undefined) return undefined;
    this.#waiting = pending[1];
    return pending[0];
  }

  // node's own modules get the usual import.meta, and node:vm's what its user
  // says
  #describe(meta) {
    if (idOf(this) !== internal.internalBinding("symbols").source_text_module_default_hdo) {
      fillMeta?.(idOf(this), meta, this);
      return;
    }
    if (this.url.startsWith("file:")) {
      const filename = internal.load("internal/url").fileURLToPath(this.url);
      meta.dirname = require("node:path").dirname(filename);
      meta.filename = filename;
    }
    meta.main = this.isMain === true;
    meta.resolve = makeResolve(this.url);
    meta.url = this.url;
  }

  // ExecuteAsyncModule
  #runWaiting() {
    new Promise((resolve) => resolve(this.#run())).then(
      () => this.#fulfilled(),
      (error) => this.#rejected(error),
    );
  }

  // AsyncModuleExecutionFulfilled
  #fulfilled() {
    if (this.#status === ERRORED) return;
    this.#status = EVALUATED;
    this.#capability?.resolve(undefined);
    const ready = [];
    this.#release(ready);
    ready.sort((a, b) => a.#order - b.#order);
    for (const wrap of ready) {
      if (wrap.#status === ERRORED) continue;
      if (wrap.hasTopLevelAwait) {
        wrap.#runWaiting();
        continue;
      }
      try {
        wrap.#run();
      } catch (error) {
        wrap.#rejected(error);
        continue;
      }
      wrap.#status = EVALUATED;
      wrap.#capability?.resolve(undefined);
    }
  }

  // GatherAvailableAncestors
  #release(ready) {
    for (const parent of this.#parents) {
      if (ready.includes(parent) || parent.#cycleRoot.#status === ERRORED) continue;
      parent.#pending--;
      if (parent.#pending > 0) continue;
      ready.push(parent);
      if (!parent.hasTopLevelAwait) parent.#release(ready);
    }
  }

  // AsyncModuleExecutionRejected
  #rejected(error) {
    if (this.#status === ERRORED) return;
    this.#fail(error);
    for (const parent of this.#parents) parent.#rejected(error);
    this.#capability?.reject(error);
  }

  getNamespace() {
    if (this.#namespace === undefined) throw notInstantiated();
    return this.#namespace;
  }

  getStatus() {
    return this.#status === WAITING ? EVALUATED : this.#status;
  }

  getError() {
    return this.#error;
  }

  get hasAsyncGraph() {
    if (this.#namespace === undefined) throw notInstantiated();
    const seen = new Set([this]);
    for (const wrap of seen) {
      if (wrap.hasTopLevelAwait) return true;
      for (const other of wrap.#needed) seen.add(other);
    }
    return false;
  }

  isGraphAsync() {
    return this.hasAsyncGraph;
  }

  setExport(name, value) {
    const namespace = this.getNamespace();
    if (!Object.hasOwn(namespace, name)) {
      throw new ReferenceError(`Export '${name}' is not defined in module`);
    }
    native.setExport(namespace, name, value);
  }

  setModuleSourceObject(object) {
    this.#sourceObject = object;
  }

  getModuleSourceObject() {
    if (this.#sourceObject !== undefined) return this.#sourceObject;
    const error = new SyntaxError(
      `Source phase import object is not defined for module '${this.url}'`,
    );
    error.code = "ERR_SOURCE_PHASE_NOT_DEFINED";
    throw error;
  }
}

const { evaluateDeferred, markMissing, waiting } = ModuleWrap;
delete ModuleWrap.evaluateDeferred;
delete ModuleWrap.markMissing;
delete ModuleWrap.waiting;
Object.setPrototypeOf(ModuleWrap.prototype, null);

function notInstantiated() {
  const error = new Error("Module is not instantiated");
  error.code = "ERR_MODULE_NOT_INSTANTIATED";
  return error;
}

function sourceMapOf(source) {
  if (!source.includes("sourceMappingURL=")) return undefined;
  return /\/\/[#@] sourceMappingURL=(\S+)\s*$/.exec(source)?.[1];
}

// what import() in a module or a script calls. A module asks by its key and a
// script by its name
function importModule(realm, specifier, referrer, phase, _fulfill, _reject, ...pairs) {
  const wrap = known.get(referrer);
  const request = makeRequest([specifier, phase, ...pairs]);
  // nothing but spark's own code called an eval that a promise was given
  const none = referrer === undefined || /^(node|spark):/.test(referrer);
  const fallback = none ? contextIds.get(realm) : defaultId;
  const script = scripts.get(referrer);
  const id = wrap === undefined ? script?.id ?? fallback : idOf(wrap);
  const name = wrap?.url ?? script?.name ?? referrer;
  return importDynamically(id, specifier, request.phase, request.attributes, name);
}

// the scripts that say how they import, by what they ask as. Those that say so
// with one of node's own symbols and have the same name share an entry
const scripts = new Map();

function referrerFor(id, name) {
  const own = Object.values(symbols).includes(id) ? String(id) : scripts.size;
  const referrer = `script:${own}:${name}`;
  scripts.set(referrer, { id, name });
  return referrer;
}

let defaultId;

module.exports = {
  decorate,
  evaluate,
  compileFunction,
  placed,
  mistake: native.mistake,
  setPlace,
  sourceMapOf,
  referrerFor,
  idOf,
  setId,
  contexts,
  contextIds,
  cacheOf,
  isCacheOf,
  main,
  waiting,
  setDefaultId(id) {
    defaultId = id;
  },
  binding: {
    idOf,
    ModuleWrap,
    kUninstantiated: UNINSTANTIATED,
    kInstantiating: 1,
    kInstantiated: INSTANTIATED,
    kEvaluating: EVALUATING,
    kEvaluated: EVALUATED,
    kErrored: ERRORED,
    kSourcePhase,
    kDeferPhase,
    kEvaluationPhase,
    createRequiredModuleFacade(wrap) {
      const facade = new ModuleWrap("node:internal/require_module_default_facade", undefined,
        "export * from 'original'; export { default } from 'original'; export const __esModule = true;", 0, 0);
      facade.link(facade.getModuleRequests().map(() => wrap));
      facade.instantiate();
      facade.evaluateSync();
      return facade.getNamespace();
    },
    throwIfPromiseRejected(promise) {
      const [state, reason] = internal.internalBinding("util").getPromiseDetails(promise);
      if (state === 2) throw reason;
    },
    setImportModuleDynamicallyCallback(callback) {
      importDynamically = callback;
      native.onImport(importModule);
    },
    setInitializeImportMetaObjectCallback(callback) {
      fillMeta = callback;
    },
    setImportMetaResolveInitializer(initialize) {
      makeResolve = initialize;
    },
  },
};
