"use strict";

// node's native side of node:vm: scripts that are compiled once, and contexts.
// A context is a realm whose globals are the properties of an object outside it.
// Nothing here iterates over arrays, as the repl goes on when what was typed
// into it took Array.prototype[Symbol.iterator] away

const internal = require("spark:internal");
const wraps = require("spark:module_wrap");
const { codes } = internal.load("internal/errors");
const { contexts, main } = wraps;

const realmOf = (context) => (context == null ? main : contexts.get(context));

// a property of an object, or one that it inherits
function lookup(object, key) {
  for (let at = object; at !== null; at = Reflect.getPrototypeOf(at)) {
    const found = Reflect.getOwnPropertyDescriptor(at, key);
    if (found !== undefined) return found;
  }
  return undefined;
}

const readOnly = (found) => found?.writable === false;

// the global object of a context, as node's interceptors make it: the sandbox
// goes first, and `inner` has the builtins and a copy of what scripts set
function globalOver(sandbox, inner) {
  const { TypeError } = inner;
  // a proxy may only say that something can't be changed if its target has it
  const keep = (key, found) => {
    if (found?.configurable === false) Reflect.defineProperty(inner, key, found);
    return found;
  };
  const outer = new Proxy(inner, {
    has: (_, key) => Object.hasOwn(sandbox, key) || Reflect.has(inner, key),
    get(_, key) {
      const value = Reflect.has(sandbox, key) ? sandbox[key] : inner[key];
      return value === sandbox ? outer : value;
    },
    set(_, key, value) {
      const inside = lookup(inner, key);
      const outside = lookup(sandbox, key);
      const undeclared = inside === undefined && outside === undefined;
      if (readOnly(inside) || readOnly(outside) || (undeclared && typeof key === "symbol")) {
        return Reflect.set(inner, key, value);
      }
      Reflect.set(sandbox, key, value);
      if (outside !== undefined) {
        const own = Reflect.getOwnPropertyDescriptor(sandbox, key);
        if (own !== undefined && !("value" in own)) return true;
      }
      return Reflect.set(inner, key, value);
    },
    deleteProperty: (_, key) =>
      Reflect.deleteProperty(sandbox, key) && Reflect.deleteProperty(inner, key),
    defineProperty(_, key, change) {
      const inside = lookup(inner, key);
      if (readOnly(inside) && !inside.configurable && !Object.hasOwn(sandbox, key)) {
        return Reflect.defineProperty(inner, key, change);
      }
      if (Reflect.defineProperty(sandbox, key, change)) {
        keep(key, Reflect.getOwnPropertyDescriptor(sandbox, key));
        return true;
      }
      if (Object.hasOwn(sandbox, key)) {
        throw new TypeError(`Cannot redefine property: ${String(key)}`);
      }
      return Reflect.defineProperty(inner, key, change);
    },
    getOwnPropertyDescriptor: (_, key) =>
      keep(key, Reflect.getOwnPropertyDescriptor(sandbox, key)) ??
      Reflect.getOwnPropertyDescriptor(inner, key),
    ownKeys() {
      // in the order that an object of its own would have them
      const all = { __proto__: null };
      const add = (key) => {
        all[key] = undefined;
      };
      Reflect.ownKeys(inner).forEach(add);
      Reflect.ownKeys(sandbox).forEach(add);
      return Reflect.ownKeys(all);
    },
  });
  return outer;
}

const hidden = (value) => ({ value, configurable: true, enumerable: false, writable: true });

let made = 0;

// `sandbox` is a symbol for a context whose globals nothing outside stands for
function makeContext(sandbox, _name, _origin, _strings, _wasm, ownJobs, id) {
  const both = native.newRealm();
  const realm = both[0];
  const inner = both[1];
  made++;
  let known = inner;
  if (typeof sandbox === "object") {
    known = sandbox;
    const outer = globalOver(sandbox, inner);
    Object.defineProperty(inner, "globalThis", hidden(outer));
    const name = internal.internalBinding("util").getConstructorName(sandbox);
    if (name !== "Object") Object.defineProperty(inner, Symbol.toStringTag, hidden(name));
    native.setGlobal(realm, outer);
  }
  contexts.set(known, { realm, ownJobs });
  wraps.contextIds.set(realm, id);
  wraps.setId(known, id);
  return known;
}

function noteCache(target, source, cachedData, produce) {
  if (cachedData !== undefined) {
    target.cachedDataRejected = !wraps.isCacheOf(cachedData, source);
  }
  if (produce) {
    target.cachedData = wraps.cacheOf(source);
    target.cachedDataProduced = true;
  }
}

function sourceURLOf(source) {
  if (!source.includes("sourceURL=")) return undefined;
  return /\/\/[#@] sourceURL=(\S+)\s*$/.exec(source)?.[1];
}

class ContextifyScript {
  #script;
  #source;
  #name;
  #firstLine;

  constructor(source, name, lineOffset = 0, _column, cachedData, produce, context, id) {
    this.#source = source;
    this.#name = sourceURLOf(source) ?? name;
    this.#firstLine = lineOffset + 1;
    wraps.setId(this, id);
    const referrer = wraps.referrerFor(id, name);
    try {
      this.#script = native.compile(
        realmOf(context).realm, source, this.#name, this.#firstLine, referrer,
      );
    } catch (error) {
      wraps.decorate(wraps.placed(error, name, source, "script", this.#firstLine));
      throw error;
    }
    noteCache(this, source, cachedData, produce);
    this.sourceURL = sourceURLOf(source);
    this.sourceMapURL = wraps.sourceMapOf(source);
  }

  createCachedData() {
    return wraps.cacheOf(this.#source);
  }

  runInContext(context, _timeout, displayErrors, _breakOnSigint, _breakOnFirstLine) {
    if (!(#script in this)) {
      throw new codes.ERR_INVALID_THIS("Script");
    }
    const { realm, ownJobs } = realmOf(context);
    try {
      return native.run(realm, this.#script, ownJobs);
    } catch (error) {
      if (displayErrors) wraps.decorate(error, this.#place(error));
      throw error;
    }
  }

  // the line that made an error, if that was here
  #place(error) {
    if (typeof error?.stack !== "string") return undefined;
    const found = /\n {4}at (?:.* \()?(.*):(\d+)\)?/.exec(error.stack);
    const name = found?.[1];
    const line = found?.[2];
    if (name !== this.#name) return undefined;
    return `${name}:${line}\n${this.#source.split("\n")[line - this.#firstLine]}\n`;
  }
}

function compileFunction(
  code, name, lineOffset, _column, cachedData, produce, context, extensions = [], params = [], id,
) {
  const { realm } = realmOf(context);
  const opening = `function (${params.join(",")}) {\n`;
  const scopes = extensions.map((_, i) => `with (arguments[${i}]) `).join("");
  const source = `(function () { ${scopes}return ${opening}${code}\n}})`;
  const file = sourceURLOf(code) ?? name;
  let make;
  try {
    // code that ends the function early to start another is no function's body
    if (wraps.mistake(`[${opening}${code}\n}]`, "script", "") && !wraps.mistake(source, "script", "")) {
      native.compile(realm, "}", file, lineOffset, "");
    }
    make = native.run(
      realm, native.compile(realm, source, file, lineOffset, wraps.referrerFor(id, name)), false,
    );
  } catch (error) {
    wraps.decorate(wraps.placed(error, name, source, "script", lineOffset));
    throw error;
  }
  const compiled = Reflect.apply(make, undefined, extensions);
  wraps.setId(compiled, id);
  const result = {
    __proto__: null,
    function: compiled,
    sourceURL: sourceURLOf(code),
    sourceMapURL: wraps.sourceMapOf(code),
  };
  noteCache(result, code, cachedData, produce);
  return result;
}

const SUMMARY = 0;
const DETAILED = 1;

// how much of the heap is whose, nobody knows
function measureMemory(mode) {
  const { heapUsed } = require("node:process").memoryUsage();
  const upTo = (jsMemoryEstimate) => ({
    jsMemoryEstimate,
    jsMemoryRange: [jsMemoryEstimate, heapUsed],
  });
  const result = { total: upTo(heapUsed) };
  if (mode === DETAILED) {
    result.current = upTo(0);
    result.other = Array.from({ length: made }, () => upTo(0));
  }
  return Promise.resolve(result);
}

module.exports = {
  ContextifyScript,
  makeContext,
  compileFunction,
  isContext: (object) => contexts.has(object),
  measureMemory,
  constants: {
    measureMemory: {
      mode: { SUMMARY, DETAILED },
      execution: { DEFAULT: 0, EAGER: 1 },
    },
  },
  // there's no way to stop code that runs without a pause
  startSigintWatchdog: () => true,
  stopSigintWatchdog: () => false,
  watchdogHasPendingSigint: () => false,
};
