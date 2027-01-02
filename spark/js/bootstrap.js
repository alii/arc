(function (enqueueMicrotask, clock) {
  "use strict";

  const compile = Function;
  // when things happened by the host's clock, in nanoseconds
  const times = {
    clock,
    // what the others are counted from, and the time of day it was then
    origin: 0,
    startedAt: 0,
    nodeStart: 0,
    v8Start: 0,
    environment: 0,
    bootstrapComplete: -1,
    loopStart: -1,
    loopExit: -1,
    // how long the loop has waited for its host, and how often it asked
    idle: 0,
    turns: 0,
    answers: 0,
    now: () => (clock() - times.origin) / 1e6,
  };
  // told of each wait: `prepare` with its milliseconds ahead of it, and `check`
  // once it's over
  const watchers = new Set();
  const registry = new Map();
  const sources = [];

  const ticks = [];
  let unfinished;

  let started = false;
  const starts = [];

  const loop = {
    times,
    watchers,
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

  // the loop asks the host to wait, runs the ticks that there aren't after
  // that, and what runs next does so because the wait is over
  const awake = 0;
  const justAsked = 1;
  const asleep = 2;
  let waiting = awake;
  let askedAt = 0;

  function wake() {
    waiting = awake;
    if (askedAt !== 0) {
      times.idle += clock() - askedAt;
      askedAt = 0;
    }
    if (watchers.size > 0) for (const watcher of watchers) watcher.check();
  }

  // after an error that something took, the ticks and promise jobs that are left
  // wait for the loop's next callback, as in node, unless `goesOn` says otherwise
  let held = false;
  let goesOn = false;

  // one tick per call, so a throwing tick leaves the rest queued
  function runTick() {
    if (waiting !== awake) {
      if (waiting === justAsked) waiting = asleep;
      else {
        times.answers++;
        wake();
      }
    }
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
    times.bootstrapComplete = clock();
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
    times.bootstrapComplete = clock();
    goesOn = true;
    load("node:module");
    return loop.runMain();
  }

  // like libuv, the loop doesn't start, or start again after 'beforeExit', when
  // nothing keeps it going, so timers that are due but unrefed don't run then
  let going = false;

  function step() {
    if (waiting !== awake) wake();
    if (!going) {
      if (times.loopStart === -1) times.loopStart = clock();
      going = alive();
      if (!going) return false;
    }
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
    times.turns++;
    if (watchers.size > 0) for (const watcher of watchers) watcher.prepare(soonest);
    if (soonest !== 0) askedAt = clock();
    waiting = justAsked;
    return soonest;
  }

  function alive() {
    if (unfinished !== undefined) return true;
    for (let i = 0; i < sources.length; i++) {
      if (sources[i].alive()) return true;
    }
    return false;
  }

  // node has getters for these for good. Classes are getters too, up to when
  // something first reads them
  const accessors = ["process", "Buffer", "performance"];
  // scripts can list this one
  const listed = ["performance"];
  // and these are the whole of their module's exports
  const wholeModules = ["process", "console"];

  const isClass = (name) => name[0] !== name[0].toLowerCase();

  function installLazily(specifier, name) {
    let value;
    let known = false;
    const settle = () =>
      Object.defineProperty(globalThis, name, {
        value,
        writable: true,
        enumerable: false,
        configurable: true,
      });
    const lazy = {
      get() {
        if (!known) {
          value = load(specifier);
          if (!wholeModules.includes(name)) value = value[name];
          known = true;
          if (!accessors.includes(name)) settle();
        }
        return value;
      },
      set(replacement) {
        value = replacement;
        known = true;
        if (!accessors.includes(name)) settle();
      },
      enumerable: false,
      configurable: true,
    };
    if (listed.includes(name)) {
      lazy.enumerable = true;
      Object.defineProperty(lazy.get, "name", { value: `get ${name}` });
      Object.defineProperty(lazy.set, "name", { value: `set ${name}` });
    }
    Object.defineProperty(globalThis, name, lazy);
  }

  function installGlobals(specifier, names) {
    const isLazy = (name) =>
      isClass(name) || wholeModules.includes(name) || accessors.includes(name);
    for (const name of names) if (isLazy(name)) installLazily(specifier, name);
    names = names.filter((name) => !isLazy(name));
    if (names.length === 0) return;
    const exports = load(specifier);
    for (let i = 0; i < names.length; i++) {
      Object.defineProperty(globalThis, names[i], {
        value: exports[names[i]],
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

  function start() {
    started = true;
    times.origin = clock();
    times.startedAt = Date.now();
    times.nodeStart = clock();
    times.v8Start = clock();
    times.environment = clock();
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
    exit() {
      times.loopExit = clock();
      return loop.exit();
    },
  };
})
