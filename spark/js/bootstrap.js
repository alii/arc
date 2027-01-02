(function (enqueueMicrotask, lazyGetter) {
  "use strict";

  const compile = Function;
  const registry = new Map();
  const sources = [];

  const ticks = [];
  let unfinished;

  let started = false;
  const starts = [];

  const loop = {
    // the program's start by the clock of `native.now`, and by the time of day.
    // Like all that `atStart` is for, it isn't known before then
    startedAt: undefined,
    addSource(source) {
      // the timers count what the others do, so that they get their turn too
      if (source.isTimers) sources.unshift(source);
      else sources.push(source);
    },
    // for what depends on the program. Modules can be loaded before there is one,
    // and nothing may be asked of the host until then, but what its machine is
    atStart(run) {
      if (started) run();
      else starts.push(run);
    },
    // runs before promise jobs, once the current js has returned. A tick is a
    // function, or an object for the `runTick` of node:process
    nextTick(tick) {
      ticks.push(tick);
    },
    // runs among the promise jobs. What it throws is an uncaught error
    enqueueMicrotask,
    // for a source that isn't done, but has to let ticks and promise jobs run
    // first. Nothing else in the loop runs before it
    goOn(run) {
      unfinished = run;
    },
    // node:process puts its answers to these here once it loads. Each has the
    // answer of a program that never loaded it
    uncaught: (error) => ({ taken: false, error }),
    rejected: (promise, reason) => ({ taken: false, error: reason }),
    handled() {},
    die() {},
    beforeExit() {},
    exit: () => 0,
    // what keeps the loop going, under node's names for it
    resources: () => sources.flatMap((source) => source.resources?.() ?? []),
    // the modules scripts can require, for node:module and process
    modules: {
      names: () => [...registry.keys()].filter((name) => !registry.get(name).hidden),
      find(specifier) {
        const name = lookup(specifier);
        return name === undefined || registry.get(name).hidden ? undefined : name;
      },
      load: (name) => load(name),
      has: (name) => registry.has(name),
    },
  };

  // after an error that something took, the ticks and promise jobs that are left
  // wait for the loop's next callback, as in node, unless `goesOn` says otherwise
  let held = false;
  let goesOn = false;

  // one tick per call, so a throwing tick leaves the rest queued
  function runTick() {
    if (held) return undefined;
    if (ticks.length === 0) return false;
    goesOn = false;
    const tick = ticks.shift();
    if (typeof tick === "function") tick();
    else loop.runTick(tick);
    return true;
  }

  registry.set("spark:loop", { hidden: true, module: { exports: loop } });

  // factory is the compiled source, if the embedder compiled it ahead of time.
  // Then there is no source
  function register(specifier, source, native, dependencies, hidden, factory) {
    registry.set(specifier, {
      source,
      factory,
      native,
      dependencies,
      hidden,
      module: undefined,
    });
  }

  function lookup(specifier) {
    if (registry.has(specifier)) return specifier;
    const prefixed = "node:" + specifier;
    if (registry.has(prefixed)) return prefixed;
    return undefined;
  }

  function notFound(specifier) {
    const error = new Error("Cannot find module '" + specifier + "'");
    error.code = "MODULE_NOT_FOUND";
    return error;
  }

  function load(name) {
    const entry = registry.get(name);
    if (entry.module !== undefined) return entry.module.exports;
    const module = { exports: {} };
    entry.module = module;
    try {
      const factory =
        entry.factory ??
        compile("exports", "require", "module", "native", entry.source);
      factory(
        module.exports,
        requireWithin(name, entry.dependencies),
        module,
        entry.native,
      );
    } catch (error) {
      entry.module = undefined;
      throw error;
    }
    return module.exports;
  }

  // the require that scripts get
  function require(specifier) {
    const name = lookup(String(specifier));
    if (name === undefined || registry.get(name).hidden) {
      throw notFound(specifier);
    }
    return load(name);
  }

  // the require a builtin gets, which only loads its declared dependencies
  function requireWithin(owner, dependencies) {
    require.reaches = (specifier) => dependencies.includes(lookup(specifier));
    return require;

    function require(specifier) {
      const name = lookup(String(specifier));
      if (name === undefined || !dependencies.includes(name)) {
        throw new Error(
          owner + " has no dependency on '" + specifier + "'",
        );
      }
      return load(name);
    }
  }

  function runCommonJs(filename, dirname, source) {
    if (registry.has("node:module")) {
      load("node:module");
      return loop.runSource(filename, source);
    }
    const module = { id: ".", filename, exports: {}, loaded: false };
    const factory = compile(
      "exports",
      "require",
      "module",
      "__filename",
      "__dirname",
      source,
    );
    factory.call(module.exports, module.exports, require, module, filename, dirname);
    module.loaded = true;
    return module.exports;
  }

  function runMain() {
    goesOn = true;
    load("node:module");
    return loop.runMain();
  }

  // like libuv, the loop doesn't start, or start again after 'beforeExit', when
  // nothing keeps it going, so timers that are due but unrefed don't run then
  let going = false;

  function step() {
    going ||= alive();
    if (!going) return false;
    if (unfinished !== undefined) {
      const run = unfinished;
      unfinished = undefined;
      run();
      return true;
    }
    for (let i = 0; i < sources.length; i++) {
      goesOn = sources[i].isTimers === true;
      if (sources[i].step()) {
        held = false;
        return true;
      }
    }
    going = alive();
    return false;
  }

  function wait() {
    let soonest = -1;
    for (let i = 0; i < sources.length; i++) {
      const ms = sources[i].wait();
      if (ms >= 0 && (soonest < 0 || ms < soonest)) soonest = ms;
    }
    return soonest;
  }

  function alive() {
    if (unfinished !== undefined) return true;
    for (let i = 0; i < sources.length; i++) {
      if (sources[i].alive()) return true;
    }
    return false;
  }

  // these are getters for good, and those of the web are named after themselves
  const web = { named: true, enumerable: true };
  const accessors = {
    __proto__: null,
    process: {},
    Buffer: {},
    localStorage: {},
    // node lists this one. Its tests take that for a leak in a build that, like
    // spark, has no sqlite
    sessionStorage: { named: true },
    navigator: { ...web, readOnly: true },
    performance: web,
    crypto: { ...web, readOnly: true, checksThis: true },
  };
  // and these are the whole of their module's exports
  const wholeModules = ["process", "console"];

  // and this function loads its module at the first call
  const lateFunctions = {
    fetch: (specifier) =>
      function fetch(input, init = undefined) {
        return load(specifier).fetch(input, init);
      },
  };

  const isClass = (name) => name[0] !== name[0].toLowerCase();

  const find = (specifier, name) =>
    wholeModules.includes(name) ? load(specifier) : load(specifier)[name];

  function installAccessor(specifier, name) {
    const { named, enumerable = false, readOnly, checksThis } = accessors[name];
    let value;
    let known = false;
    const accessor = {
      get() {
        if (checksThis && this !== globalThis && this != null) {
          const { ERR_INVALID_THIS } = load("spark:internal").load("internal/errors").codes;
          throw new ERR_INVALID_THIS("nullish or must be the global object");
        }
        if (!known) {
          value = find(specifier, name);
          known = true;
        }
        return value;
      },
      set(replacement) {
        value = replacement;
        known = true;
      },
      enumerable,
      configurable: true,
    };
    if (named) {
      Object.defineProperty(accessor.get, "name", { value: `get ${name}` });
      Object.defineProperty(accessor.set, "name", { value: `set ${name}` });
    }
    if (readOnly) accessor.set = undefined;
    Object.defineProperty(globalThis, name, accessor);
  }

  // scripts can't tell this from a plain property with the value
  function installLazily(specifier, name) {
    const settle = (value) => {
      Object.defineProperty(globalThis, name, {
        value,
        writable: true,
        enumerable: false,
        configurable: true,
      });
      return value;
    };
    Object.defineProperty(globalThis, name, {
      get: lazyGetter(() => settle(find(specifier, name))),
      set: settle,
      enumerable: false,
      configurable: true,
    });
  }

  Object.defineProperty(globalThis, Symbol.toStringTag, {
    value: "global",
    configurable: true,
  });

  function installGlobals(specifier, names) {
    const rest = [];
    for (const name of names) {
      if (name in accessors) installAccessor(specifier, name);
      else if (isClass(name) || wholeModules.includes(name)) installLazily(specifier, name);
      else rest.push(name);
    }
    for (const name of rest) {
      Object.defineProperty(globalThis, name, {
        value: lateFunctions[name]?.(specifier) ?? load(specifier)[name],
        writable: true,
        // like node, list functions and objects but not classes
        enumerable: true,
        configurable: true,
      });
    }
  }

  const left = ({ taken, error, code, reported = false }) =>
    taken ? undefined : [error, code, reported];

  // what to do about errors nobody caught is up to node:process. The embedder
  // reports whatever `error` says these left untaken, then calls `die`
  function withProcess(ask) {
    return function (...args) {
      if (registry.has("node:process")) load("node:process");
      return ask(...args);
    };
  }

  function start(clock, time) {
    started = true;
    loop.startedAt = { clock, time };
    for (const run of starts.splice(0)) run();
  }

  return {
    register,
    start,
    // for a builtin that most programs will want
    load,
    require,
    runCommonJs,
    runMain,
    runTick,
    step,
    wait,
    alive,
    installGlobals,
    uncaught: withProcess((error, fromPromise, holds) => {
      const answer = loop.uncaught(error, fromPromise);
      held = answer.taken && holds && !goesOn;
      return left(answer);
    }),
    rejected: withProcess((promise, reason) => {
      return left(loop.rejected(promise, reason) ?? { taken: true });
    }),
    handled: (promise) => loop.handled(promise),
    die: (code) => loop.die(code),
    beforeExit: () => loop.beforeExit(),
    exit: () => loop.exit(),
  };
})
