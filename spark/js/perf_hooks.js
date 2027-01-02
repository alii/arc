"use strict";

// node's lib/perf_hooks.js. The histograms are ours, as are the clock and what
// the loop remembers of its times

const loop = require("spark:loop");
const internal = require("spark:internal");
const { setImmediate } = require("node:timers");

const { times } = loop;
const { codes } = internal.find("internal/errors");
const { histogram } = native;

const maxInt64 = 2n ** 63n - 1n;

// c++ doesn't say which argument it was either
function within(value, name) {
  if (typeof value !== "bigint" || (value >= 0n && value <= maxInt64)) return value;
  const error = new RangeError(`${name} is out of range`);
  error.code = "ERR_OUT_OF_RANGE";
  throw error;
}

function made(state, message = "Invalid histogram options") {
  if (state !== undefined) return state;
  const error = new TypeError(message);
  error.code = "ERR_INVALID_ARG_VALUE";
  throw error;
}

const differences = {
  "incompatible": () =>
    made(undefined, "other must have the same configuration as the histogram"),
  "reset"() {
    const error = new Error("Values were removed from the histogram after other was taken");
    error.code = "ERR_INVALID_STATE";
    throw error;
  },
  "not earlier": () =>
    made(undefined, "other contains values that are not in the histogram"),
};

function fill(map, pairs, convert) {
  for (let i = 0; i < pairs.length; i += 2) map.set(convert(pairs[i]), convert(pairs[i + 1]));
}

// what each of node's classes with a native side keeps is a value that never
// changes, so a copy costs nothing
class Histogram {
  state;
  // the last state that quantiles were asked of, with what was made for them
  #prepared;

  constructor(...options) {
    if (options.length > 0) this.state = made(histogram("new", ...options));
    internal.transferable.shared.add(this);
  }

  static of(state) {
    const handle = new Histogram();
    handle.state = state;
    return handle;
  }

  static import(data) {
    return Histogram.of(made(histogram("import", data), "Invalid histogram export data"));
  }

  #ask(what, ...rest) {
    return histogram(what, this.state, ...rest);
  }

  #compare(what, other, same, ...rest) {
    return other === this ? same : histogram(what, this.state, other.state, ...rest);
  }

  record(value) {
    this.state = this.#ask("record", within(value, "value"));
  }
  recordDelta() {
    this.state = this.#ask("recordDelta");
  }
  recordCorrected(value, interval) {
    within(value, "value");
    if (interval === 0n) interval = -1n;
    this.state = this.#ask("recordCorrected", value, within(interval, "expected_interval"));
  }
  reset() {
    this.state = this.#ask("reset");
  }
  // how many of the other's values didn't fit
  add(other) {
    const before = this.exceeds();
    const others = other.exceeds();
    this.state = histogram("add", this.state, other.state);
    return this.exceeds() - before - others;
  }
  // how many of the other's values weren't there
  subtract(other) {
    const before = this.count();
    const others = other.count();
    this.state = histogram("subtract", this.state, other.state);
    return this.count() - before + others;
  }

  count() {
    return Number(this.#ask("count"));
  }
  countBigInt() {
    return this.#ask("count");
  }
  exceeds() {
    return Number(this.#ask("exceeds"));
  }
  exceedsBigInt() {
    return this.#ask("exceeds");
  }
  resetCount() {
    return Number(this.#ask("resets"));
  }
  min() {
    return Number(this.#ask("min"));
  }
  minBigInt() {
    return this.#ask("min");
  }
  max() {
    return Number(this.#ask("max"));
  }
  maxBigInt() {
    return this.#ask("max");
  }
  mean() {
    return this.#ask("mean");
  }
  stddev() {
    return this.#ask("stddev");
  }
  skewness() {
    return this.#ask("skewness");
  }
  kurtosis() {
    return this.#ask("kurtosis");
  }
  ewmaMean() {
    return this.#ask("averages")[0];
  }
  ewmaStddev() {
    return this.#ask("averages")[1];
  }
  ewmaErrorRate() {
    return this.#ask("averages")[2];
  }
  countAt(value) {
    return Number(this.#ask("countAt", value));
  }
  cdf(value) {
    return this.#ask("cdf", value);
  }
  percentile(share) {
    return Number(this.#ask("percentile", share));
  }
  percentileBigInt(share) {
    return this.#ask("percentile", share);
  }
  percentiles(map) {
    fill(map, this.#ask("percentiles"), Number);
  }
  percentilesBigInt(map) {
    fill(map, this.#ask("percentiles"), (value) => value);
  }
  percentilesAt(map, shares) {
    const values = this.#ask("percentilesAt", shares);
    shares.forEach((share, i) => map.set(share, Number(values[i])));
  }
  linearBuckets(step, map) {
    fill(map, this.#ask("linearBuckets", step), Number);
  }
  logBuckets(first, base, map) {
    fill(map, this.#ask("logBuckets", first, base), Number);
  }
  meanCI(confidence) {
    return this.#ask("meanCI", confidence);
  }
  percentileCI(share, confidence) {
    return this.#ask("percentileCI", share, confidence).map(Number);
  }
  ksTest(other) {
    return this.#compare("ksTest", other, 0);
  }
  welchTest(other, confidence) {
    return this.#compare("welchTest", other, [0, 0, 1, 0, 0], confidence);
  }
  mannWhitneyTest(other) {
    return this.#compare("mannWhitneyTest", other, [0, 0, 1]);
  }
  cohensD(other) {
    return this.#compare("cohensD", other, 0);
  }
  cliffsD(other) {
    return this.#compare("cliffsD", other, 0);
  }

  export() {
    return new Uint8Array(this.#ask("export"));
  }
  snapshot() {
    return Histogram.of(this.state);
  }
  diff(other) {
    const state = histogram("diff", this.state, other.state);
    return Histogram.of(typeof state === "string" ? differences[state]() : state);
  }

  #prepare(keep) {
    if (this.#prepared?.state === this.state) return this.#prepared.parts;
    const parts = this.#ask("prepare");
    if (keep) this.#prepared = { state: this.state, parts };
    return parts;
  }

  // node does these on another thread. Here the loop goes on between them
  qrde(probabilities, mode, cache) {
    const [prepared, count, bucketCount] = this.#prepare(cache);
    const { promise, resolve } = Promise.withResolvers();
    const isEmpty = count === 0n;
    const quantiles = new Float64Array(isEmpty ? 0 : probabilities.length);
    const densities = new Float64Array(isEmpty ? 0 : probabilities.length - 1);
    let corrections = 0;
    let at = 0;
    const carryOn = () => {
      if (at < quantiles.length) {
        const some = histogram("quantiles", prepared, probabilities.slice(at, at + 16), mode);
        for (let value of some) {
          if (at > 0 && value < quantiles[at - 1]) {
            value = quantiles[at - 1];
            corrections++;
          }
          quantiles[at++] = value;
        }
        setImmediate(carryOn);
        return;
      }
      for (let i = 0; i < densities.length; i++) {
        densities[i] = (probabilities[i + 1] - probabilities[i]) / (quantiles[i + 1] - quantiles[i]);
      }
      resolve({
        __proto__: null,
        probabilities,
        quantiles,
        densities,
        count,
        bucketCount: Number(bucketCount),
        corrections,
        dequantize: ["none", "hdr", "all"][mode],
      });
    };
    setImmediate(carryOn);
    return promise;
  }
}

class SlidingWindowHistogram {
  #state;
  constructor(...options) {
    this.#state = made(histogram("window", ...options));
  }
  record(value) {
    this.#state = histogram("record", this.#state, within(value, "value"));
  }
  reset() {
    this.#state = histogram("reset", this.#state);
  }
  snapshot() {
    return Histogram.of(histogram("snapshot", this.#state));
  }
}

// a clone is another histogram, which later changes don't reach
internal.transferable.natives.push({
  is: (value) => value instanceof Histogram,
  parts: (handle) => handle.export(),
  from: (data) => Histogram.import(data),
});

// has the loop go round every so often, and notes how long that took
class IntervalHistogram extends Histogram {
  #interval;
  #next = -1;
  constructor(interval, lowest, highest, figures) {
    super(lowest, highest, figures, 0, 0);
    this.#interval = interval * 1e6;
    loop.addSource({
      step: () => {
        if (this.#next < 0 || times.clock() < this.#next) return false;
        this.#next = times.clock() + this.#interval;
        this.recordDelta();
        return true;
      },
      wait: () =>
        this.#next < 0
          ? -1
          : Math.min(Math.max((this.#next - times.clock()) / 1e6, 0), 2 ** 31 - 1),
      alive: () => false,
    });
  }
  start(reset) {
    if (this.#next >= 0) return;
    if (reset) this.reset();
    this.#next = times.clock() + this.#interval;
  }
  stop() {
    this.#next = -1;
  }
}

// notes how long each turn of the loop takes, apart from what it waits
class IterationHistogram extends Histogram {
  #checkedAt;
  #preparedAt;
  #timeout;
  prepare(ms) {
    this.#preparedAt = times.clock();
    this.#timeout = ms * 1e6;
  }
  check() {
    const now = times.clock();
    const late = this.#timeout >= 0 ? now - this.#preparedAt - this.#timeout : 0;
    const busy = this.#preparedAt - this.#checkedAt;
    this.record(Math.max(Math.round(busy + Math.max(late, 0)), 1));
    this.#checkedAt = now;
  }
  start(reset) {
    if (loop.watchers.has(this)) return;
    if (reset) this.reset();
    this.#checkedAt = this.#preparedAt = times.clock();
    this.#timeout = 0;
    loop.watchers.add(this);
  }
  stop() {
    loop.watchers.delete(this);
  }
}

const constants = {
  NODE_PERFORMANCE_GC_MAJOR: 4,
  NODE_PERFORMANCE_GC_MINOR: 1,
  NODE_PERFORMANCE_GC_MINOR_MARK_SWEEP: 2,
  NODE_PERFORMANCE_GC_INCREMENTAL: 8,
  NODE_PERFORMANCE_GC_WEAKCB: 16,
  NODE_PERFORMANCE_GC_FLAGS_NO: 0,
  NODE_PERFORMANCE_GC_FLAGS_CONSTRUCT_RETAINED: 2,
  NODE_PERFORMANCE_GC_FLAGS_FORCED: 4,
  NODE_PERFORMANCE_GC_FLAGS_SYNCHRONOUS_PHANTOM_PROCESSING: 8,
  NODE_PERFORMANCE_GC_FLAGS_ALL_AVAILABLE_GARBAGE: 16,
  NODE_PERFORMANCE_GC_FLAGS_ALL_EXTERNAL_MEMORY: 32,
  NODE_PERFORMANCE_GC_FLAGS_SCHEDULE_IDLE: 64,
};
for (const name of Object.keys(constants)) {
  Object.defineProperty(constants, name, { writable: false, configurable: false });
}
const entryTypes = ["GC", "HTTP", "HTTP2", "NET", "DNS", "QUIC"];
const milestoneNames = [
  "TIME_ORIGIN_TIMESTAMP", "TIME_ORIGIN", "ENVIRONMENT", "NODE_START", "V8_START", "LOOP_START",
  "LOOP_EXIT", "BOOTSTRAP_COMPLETE",
];
entryTypes.forEach((name, value) =>
  Object.defineProperty(constants, `NODE_PERFORMANCE_ENTRY_TYPE_${name}`, { value }));
milestoneNames.forEach((name, value) =>
  Object.defineProperty(constants, `NODE_PERFORMANCE_MILESTONE_${name}`, { value }));

const milestones = {
  get 0() {
    return times.startedAt * 1e3;
  },
  get 1() {
    return times.origin;
  },
  get 2() {
    return times.environment;
  },
  get 3() {
    return times.nodeStart;
  },
  get 4() {
    return times.v8Start;
  },
  get 5() {
    return times.loopStart;
  },
  get 6() {
    return times.loopExit;
  },
  get 7() {
    return times.bootstrapComplete;
  },
};

let notify = () => {};
const observerCounts = new Uint32Array(entryTypes.length);
const uvMetricsBuffer = new Float64Array(3);
const uvMetricsBigIntBuffer = new BigUint64Array(3);

internal.addBinding("performance", () => ({
  Histogram,
  SlidingWindowHistogram,
  createELDHistogram: (interval, isPerTurn, lowest, highest, figures) =>
    isPerTurn
      ? new IterationHistogram(lowest, highest, figures, 0, 0)
      : new IntervalHistogram(interval, lowest, highest, figures),
  constants,
  milestones,
  observerCounts,
  setupObservers(callback) {
    notify = callback;
  },
  updateGarbageCollectionTracking() {},
  now: times.now,
  loopIdleTime: () => times.idle / 1e6,
  uvMetricsBuffer,
  uvMetricsBigIntBuffer,
  uvMetricsInfo() {
    uvMetricsBuffer[0] = times.turns;
    uvMetricsBuffer[1] = times.answers;
    uvMetricsBigIntBuffer[0] = BigInt(times.turns);
    uvMetricsBigIntBuffer[1] = BigInt(times.answers);
  },
}));

const load = internal.port(require, {
  "perf_hooks": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ObjectDefineProperty,
    } = primordials;

    const {
      constants,
    } = internalBinding('performance');

    const { PerformanceEntry } = require('internal/perf/performance_entry');
    const { PerformanceResourceTiming } = require('internal/perf/resource_timing');
    const {
      PerformanceObserver,
      PerformanceObserverEntryList,
    } = require('internal/perf/observe');
    const {
      PerformanceMark,
      PerformanceMeasure,
    } = require('internal/perf/usertiming');
    const {
      Performance,
      performance,
    } = require('internal/perf/performance');

    const {
      createHistogram,
      createSlidingWindowHistogram,
      importHistogram,
    } = require('internal/histogram');

    const monitorEventLoopDelay = require('internal/perf/event_loop_delay');
    const { eventLoopUtilization } = require('internal/perf/event_loop_utilization');
    const timerify = require('internal/perf/timerify');

    module.exports = {
      Performance,
      PerformanceEntry,
      PerformanceMark,
      PerformanceMeasure,
      PerformanceObserver,
      PerformanceObserverEntryList,
      PerformanceResourceTiming,
      monitorEventLoopDelay,
      eventLoopUtilization,
      timerify,
      createHistogram,
      createSlidingWindowHistogram,
      importHistogram,
      performance,
    };

    ObjectDefineProperty(module.exports, 'constants', {
      __proto__: null,
      configurable: false,
      enumerable: true,
      value: constants,
    });
  },

  "internal/perf/performance": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ObjectDefineProperties,
      ReflectConstruct,
      Symbol,
      SymbolToStringTag,
    } = primordials;

    const {
      codes: {
        ERR_ILLEGAL_CONSTRUCTOR,
        ERR_MISSING_ARGS,
      },
    } = require('internal/errors');

    const {
      EventTarget,
      Event,
      kTrustEvent,
      initEventTarget,
      defineEventHandler,
    } = require('internal/event_target');

    const { now, getTimeOriginTimestamp } = require('internal/perf/utils');

    const { markResourceTiming } = require('internal/perf/resource_timing');

    const {
      mark,
      measure,
      clearMarkTimings,
    } = require('internal/perf/usertiming');
    const {
      clearEntriesFromBuffer,
      filterBufferMapByNameAndType,
      setResourceTimingBufferSize,
      setDispatchBufferFull,
    } = require('internal/perf/observe');

    const { eventLoopUtilization } = require('internal/perf/event_loop_utilization');
    const nodeTiming = require('internal/perf/nodetiming');
    const timerify = require('internal/perf/timerify');
    const { customInspectSymbol: kInspect, kEnumerableProperty, kEmptyObject } = require('internal/util');
    const { inspect } = require('util');
    const { validateThisInternalField } = require('internal/validators');
    const { converters } = require('internal/webidl');

    const kPerformanceBrand = Symbol('performance');

    class Performance extends EventTarget {
      constructor() {
        throw new ERR_ILLEGAL_CONSTRUCTOR();
      }

      [kInspect](depth, options) {
        if (depth < 0) return this;

        const opts = {
          ...options,
          depth: options.depth == null ? null : options.depth - 1,
        };

        return `Performance ${inspect({
          nodeTiming: this.nodeTiming,
          timeOrigin: this.timeOrigin,
        }, opts)}`;
      }

      clearMarks(name = undefined) {
        validateThisInternalField(this, kPerformanceBrand, 'Performance');
        if (name !== undefined) {
          name = `${name}`;
        }
        clearMarkTimings(name);
        clearEntriesFromBuffer('mark', name);
      }

      clearMeasures(name = undefined) {
        validateThisInternalField(this, kPerformanceBrand, 'Performance');
        if (name !== undefined) {
          name = `${name}`;
        }
        clearEntriesFromBuffer('measure', name);
      }

      clearResourceTimings(name = undefined) {
        validateThisInternalField(this, kPerformanceBrand, 'Performance');
        if (name !== undefined) {
          name = `${name}`;
        }
        clearEntriesFromBuffer('resource', name);
      }

      getEntries() {
        validateThisInternalField(this, kPerformanceBrand, 'Performance');
        return filterBufferMapByNameAndType();
      }

      getEntriesByName(name, type = undefined) {
        validateThisInternalField(this, kPerformanceBrand, 'Performance');
        if (arguments.length === 0) {
          throw new ERR_MISSING_ARGS('name');
        }
        name = `${name}`;
        if (type !== undefined) {
          type = `${type}`;
        }
        return filterBufferMapByNameAndType(name, type);
      }

      getEntriesByType(type) {
        validateThisInternalField(this, kPerformanceBrand, 'Performance');
        if (arguments.length === 0) {
          throw new ERR_MISSING_ARGS('type');
        }
        type = `${type}`;
        return filterBufferMapByNameAndType(undefined, type);
      }

      mark(name, options = kEmptyObject) {
        validateThisInternalField(this, kPerformanceBrand, 'Performance');
        if (arguments.length === 0) {
          throw new ERR_MISSING_ARGS('name');
        }
        return mark(name, options);
      }

      measure(name, startOrMeasureOptions = kEmptyObject, endMark = undefined) {
        validateThisInternalField(this, kPerformanceBrand, 'Performance');
        if (arguments.length === 0) {
          throw new ERR_MISSING_ARGS('name');
        }
        return measure(name, startOrMeasureOptions, endMark);
      }

      now() {
        validateThisInternalField(this, kPerformanceBrand, 'Performance');
        return now();
      }

      setResourceTimingBufferSize(maxSize) {
        validateThisInternalField(this, kPerformanceBrand, 'Performance');
        if (arguments.length === 0) {
          throw new ERR_MISSING_ARGS('maxSize');
        }
        maxSize = converters['unsigned long'](
          maxSize,
          { __proto__: null, context: 'maxSize' },
        );
        return setResourceTimingBufferSize(maxSize);
      }

      get timeOrigin() {
        validateThisInternalField(this, kPerformanceBrand, 'Performance');
        return getTimeOriginTimestamp();
      }

      toJSON() {
        validateThisInternalField(this, kPerformanceBrand, 'Performance');
        return {
          nodeTiming: this.nodeTiming,
          timeOrigin: this.timeOrigin,
          eventLoopUtilization: this.eventLoopUtilization(),
        };
      }
    }

    ObjectDefineProperties(Performance.prototype, {
      clearMarks: kEnumerableProperty,
      clearMeasures: kEnumerableProperty,
      clearResourceTimings: kEnumerableProperty,
      getEntries: kEnumerableProperty,
      getEntriesByName: kEnumerableProperty,
      getEntriesByType: kEnumerableProperty,
      mark: kEnumerableProperty,
      measure: kEnumerableProperty,
      now: kEnumerableProperty,
      timeOrigin: kEnumerableProperty,
      toJSON: kEnumerableProperty,
      setResourceTimingBufferSize: kEnumerableProperty,
      [SymbolToStringTag]: {
        __proto__: null,
        writable: false,
        enumerable: false,
        configurable: true,
        value: 'Performance',
      },

      eventLoopUtilization: {
        __proto__: null,
        configurable: true,

        enumerable: false,
        writable: true,
        value: eventLoopUtilization,
      },
      nodeTiming: {
        __proto__: null,
        configurable: true,

        enumerable: false,
        writable: true,
        value: nodeTiming,
      },

      markResourceTiming: {
        __proto__: null,
        configurable: true,

        enumerable: false,
        writable: true,
        value: markResourceTiming,
      },
      timerify: {
        __proto__: null,
        configurable: true,

        enumerable: false,
        writable: true,
        value: timerify,
      },
    });
    defineEventHandler(Performance.prototype, 'resourcetimingbufferfull');

    function createPerformance() {
      return ReflectConstruct(function Performance() {
        initEventTarget(this);
        this[kPerformanceBrand] = true;
      }, [], Performance);
    }

    const performance = createPerformance();

    function dispatchBufferFull(type) {
      const event = new Event(type, {
        [kTrustEvent]: true,
      });
      performance.dispatchEvent(event);
    }
    setDispatchBufferFull(dispatchBufferFull);

    module.exports = {
      Performance,
      performance,
    };
  },

  "internal/perf/nodetiming": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ObjectDefineProperties,
      ObjectSetPrototypeOf,
    } = primordials;

    const { PerformanceEntry } = require('internal/perf/performance_entry');

    const {
      now,
      getMilestoneTimestamp,
    } = require('internal/perf/utils');

    const {
      customInspectSymbol: kInspect,
    } = require('internal/util');

    const { inspect } = require('util');

    const {
      constants: {
        NODE_PERFORMANCE_MILESTONE_NODE_START,
        NODE_PERFORMANCE_MILESTONE_V8_START,
        NODE_PERFORMANCE_MILESTONE_LOOP_START,
        NODE_PERFORMANCE_MILESTONE_LOOP_EXIT,
        NODE_PERFORMANCE_MILESTONE_BOOTSTRAP_COMPLETE,
        NODE_PERFORMANCE_MILESTONE_ENVIRONMENT,
      },
      loopIdleTime,
      uvMetricsInfo,
      uvMetricsBuffer,
      uvMetricsBigIntBuffer,
    } = internalBinding('performance');

    class PerformanceNodeTiming {
      constructor() {
        ObjectDefineProperties(this, {
          name: {
            __proto__: null,
            enumerable: true,
            configurable: true,
            value: 'node',
          },

          entryType: {
            __proto__: null,
            enumerable: true,
            configurable: true,
            value: 'node',
          },

          startTime: {
            __proto__: null,
            enumerable: true,
            configurable: true,
            value: 0,
          },

          duration: {
            __proto__: null,
            enumerable: true,
            configurable: true,
            get: now,
          },

          nodeStart: {
            __proto__: null,
            enumerable: true,
            configurable: true,
            get() {
              return getMilestoneTimestamp(NODE_PERFORMANCE_MILESTONE_NODE_START);
            },
          },

          v8Start: {
            __proto__: null,
            enumerable: true,
            configurable: true,
            get() {
              return getMilestoneTimestamp(NODE_PERFORMANCE_MILESTONE_V8_START);
            },
          },

          environment: {
            __proto__: null,
            enumerable: true,
            configurable: true,
            get() {
              return getMilestoneTimestamp(NODE_PERFORMANCE_MILESTONE_ENVIRONMENT);
            },
          },

          loopStart: {
            __proto__: null,
            enumerable: true,
            configurable: true,
            get() {
              return getMilestoneTimestamp(NODE_PERFORMANCE_MILESTONE_LOOP_START);
            },
          },

          loopExit: {
            __proto__: null,
            enumerable: true,
            configurable: true,
            get() {
              return getMilestoneTimestamp(NODE_PERFORMANCE_MILESTONE_LOOP_EXIT);
            },
          },

          bootstrapComplete: {
            __proto__: null,
            enumerable: true,
            configurable: true,
            get() {
              return getMilestoneTimestamp(
                NODE_PERFORMANCE_MILESTONE_BOOTSTRAP_COMPLETE);
            },
          },

          idleTime: {
            __proto__: null,
            enumerable: true,
            configurable: true,
            get: loopIdleTime,
          },

          uvMetricsInfo: {
            __proto__: null,
            enumerable: true,
            configurable: true,
            get: () => {
              uvMetricsInfo();
              return {
                loopCount: uvMetricsBuffer[0],
                events: uvMetricsBuffer[1],
                eventsWaiting: uvMetricsBuffer[2],
              };
            },
          },

          uvMetricsInfoBigInt: {
            __proto__: null,
            enumerable: false,
            configurable: true,
            get: () => {
              uvMetricsInfo();
              return {
                loopCount: uvMetricsBigIntBuffer[0],
                events: uvMetricsBigIntBuffer[1],
                eventsWaiting: uvMetricsBigIntBuffer[2],
              };
            },
          },
        });
      }

      [kInspect](depth, options) {
        if (depth < 0) return this;

        const opts = {
          ...options,
          depth: options.depth == null ? null : options.depth - 1,
        };

        return `PerformanceNodeTiming ${inspect(this.toJSON(), opts)}`;
      }

      toJSON() {

        return {
          name: 'node',
          entryType: 'node',
          startTime: this.startTime,
          duration: this.duration,
          nodeStart: this.nodeStart,
          v8Start: this.v8Start,
          bootstrapComplete: this.bootstrapComplete,
          environment: this.environment,
          loopStart: this.loopStart,
          loopExit: this.loopExit,
          idleTime: this.idleTime,
        };
      }
    }

    ObjectSetPrototypeOf(
      PerformanceNodeTiming.prototype,
      PerformanceEntry.prototype);

    module.exports = new PerformanceNodeTiming();
  },

  "internal/perf/event_loop_utilization": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      constants: {
        NODE_PERFORMANCE_MILESTONE_LOOP_START,
      },
      loopIdleTime,
      milestones,
    } = internalBinding('performance');

    function eventLoopUtilization(util1, util2) {

      return internalEventLoopUtilization(
        milestones[NODE_PERFORMANCE_MILESTONE_LOOP_START] / 1e6,
        loopIdleTime(),
        util1,
        util2,
      );
    }

    function internalEventLoopUtilization(loopStart, loopIdleTime, util1, util2) {
      if (loopStart <= 0) {
        return { idle: 0, active: 0, utilization: 0 };
      }

      if (util2) {
        const idle = util1.idle - util2.idle;
        const active = util1.active - util2.active;
        return { idle, active, utilization: active / (idle + active) };
      }

      const now = process.hrtime();
      const active = now[0] * 1e3 + now[1] / 1e6 - loopStart - loopIdleTime;

      if (!util1) {
        return {
          idle: loopIdleTime,
          active,
          utilization: active / (loopIdleTime + active),
        };
      }

      const idleDelta = loopIdleTime - util1.idle;
      const activeDelta = active - util1.active;
      const utilization = activeDelta / (idleDelta + activeDelta);
      return {
        idle: idleDelta,
        active: activeDelta,
        utilization,
      };
    }

    module.exports = {
      internalEventLoopUtilization,
      eventLoopUtilization,
    };
  },

  "internal/perf/event_loop_delay": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';
    const {
      BigInt,
      Symbol,
      SymbolDispose,
    } = primordials;

    const {
      codes: {
        ERR_ILLEGAL_CONSTRUCTOR,
        ERR_INVALID_THIS,
      },
    } = require('internal/errors');

    const {
      createELDHistogram,
    } = internalBinding('performance');

    const {
      validateBoolean,
      validateInteger,
      validateObject,
    } = require('internal/validators');

    const {
      Histogram,
      kHandle,
      kMaxInt64,
      kSkipThrow,
      validateHistogramOptions,
    } = require('internal/histogram');

    const {
      kEmptyObject,
    } = require('internal/util');

    const {
      markTransferMode,
    } = require('internal/worker/js_transferable');

    const kEnabled = Symbol('kEnabled');

    const kDefaultIntervalLowest = 1000;
    const kDefaultIterationLowest = 1;
    const kDefaultFigures = 3;

    class ELDHistogram extends Histogram {
      constructor(skipThrowSymbol = undefined) {
        if (skipThrowSymbol !== kSkipThrow) {
          throw new ERR_ILLEGAL_CONSTRUCTOR();
        }
        super(skipThrowSymbol);
      }

      enable() {
        if (this[kEnabled] === undefined)
          throw new ERR_INVALID_THIS('ELDHistogram');
        if (this[kEnabled]) return false;
        this[kEnabled] = true;
        this[kHandle].start();
        return true;
      }

      disable() {
        if (this[kEnabled] === undefined)
          throw new ERR_INVALID_THIS('ELDHistogram');
        if (!this[kEnabled]) return false;
        this[kEnabled] = false;
        this[kHandle].stop();
        return true;
      }

      [SymbolDispose]() {
        this.disable();
      }
    }

    function monitorEventLoopDelay(options = kEmptyObject) {
      validateObject(options, 'options');

      const { samplePerIteration = false, resolution = 10 } = options;
      validateBoolean(samplePerIteration, 'options.samplePerIteration');
      validateInteger(resolution, 'options.resolution', 1);

      const {
        lowest = samplePerIteration ?
          kDefaultIterationLowest : kDefaultIntervalLowest,
        highest = kMaxInt64,
        figures = kDefaultFigures,
      } = options;
      validateHistogramOptions(lowest, highest, figures);

      const handle = createELDHistogram(
        resolution, samplePerIteration, BigInt(lowest), BigInt(highest), figures);

      const histogram = new ELDHistogram(kSkipThrow);
      markTransferMode(histogram, true, false);
      histogram[kEnabled] = false;
      histogram[kHandle] = handle;
      return histogram;
    }

    module.exports = monitorEventLoopDelay;
  },

  "internal/perf/utils": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      constants: {
        NODE_PERFORMANCE_MILESTONE_TIME_ORIGIN,
        NODE_PERFORMANCE_MILESTONE_TIME_ORIGIN_TIMESTAMP,
      },
      milestones,
      now,
    } = internalBinding('performance');

    function getTimeOrigin() {

      return milestones[NODE_PERFORMANCE_MILESTONE_TIME_ORIGIN] / 1e6;
    }

    function getMilestoneTimestamp(milestoneIdx) {
      const ns = milestones[milestoneIdx];
      if (ns === -1)
        return ns;
      return ns / 1e6 - getTimeOrigin();
    }

    function getTimeOriginTimestamp() {
      return milestones[NODE_PERFORMANCE_MILESTONE_TIME_ORIGIN_TIMESTAMP] / 1e3;
    }

    module.exports = {
      now,
      getMilestoneTimestamp,
      getTimeOriginTimestamp,
    };
  },

  "internal/perf/timerify": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      FunctionPrototypeBind,
      MathCeil,
      ObjectDefineProperties,
      ReflectApply,
      ReflectConstruct,
    } = primordials;

    const { createPerformanceNodeEntry } = require('internal/perf/performance_entry');
    const { now } = require('internal/perf/utils');

    const {
      validateFunction,
      validateObject,
    } = require('internal/validators');

    const {
      isHistogram,
    } = require('internal/histogram');

    const {
      codes: {
        ERR_INVALID_ARG_TYPE,
      },
    } = require('internal/errors');

    const {
      enqueue,
    } = require('internal/perf/observe');

    const {
      kEmptyObject,
    } = require('internal/util');

    function processComplete(name, start, args, histogram) {
      const duration = now() - start;
      if (histogram !== undefined)
        histogram.record(MathCeil(duration * 1e6));
      const entry =
        createPerformanceNodeEntry(
          name,
          'function',
          start,
          duration,
          args);

      for (let n = 0; n < args.length; n++)
        entry[n] = args[n];

      enqueue(entry);
    }

    function timerify(fn, options = kEmptyObject) {
      validateFunction(fn, 'fn');

      validateObject(options, 'options');
      const {
        histogram,
      } = options;

      if (histogram !== undefined &&
          (!isHistogram(histogram) || typeof histogram.record !== 'function')) {
        throw new ERR_INVALID_ARG_TYPE(
          'options.histogram',
          'RecordableHistogram',
          histogram);
      }

      function timerified(...args) {
        const isConstructorCall = new.target !== undefined;
        const start = now();
        const result = isConstructorCall ?
          ReflectConstruct(fn, args, fn) :
          ReflectApply(fn, this, args);
        if (!isConstructorCall && typeof result?.finally === 'function') {
          return result.finally(
            FunctionPrototypeBind(
              processComplete,
              result,
              fn.name,
              start,
              args,
              histogram));
        }
        processComplete(fn.name, start, args, histogram);
        return result;
      }

      ObjectDefineProperties(timerified, {
        length: {
          __proto__: null,
          configurable: false,
          enumerable: true,
          value: fn.length,
        },
        name: {
          __proto__: null,
          configurable: false,
          enumerable: true,
          value: `timerified ${fn.name}`,
        },
      });

      return timerified;
    }

    module.exports = timerify;
  },

  "internal/perf/observe": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayFrom,
      ArrayIsArray,
      ArrayPrototypeFilter,
      ArrayPrototypeIncludes,
      ArrayPrototypePush,
      ArrayPrototypeSlice,
      ArrayPrototypeSort,
      Error,
      MathMax,
      MathMin,
      ObjectDefineProperties,
      ObjectFreeze,
      SafeArrayPrototypePushApply,
      SafeMap,
      SafeSet,
      Symbol,
      SymbolToStringTag,
    } = primordials;

    const {
      constants: {
        NODE_PERFORMANCE_ENTRY_TYPE_GC,
        NODE_PERFORMANCE_ENTRY_TYPE_HTTP2,
        NODE_PERFORMANCE_ENTRY_TYPE_HTTP,
        NODE_PERFORMANCE_ENTRY_TYPE_NET,
        NODE_PERFORMANCE_ENTRY_TYPE_DNS,
        NODE_PERFORMANCE_ENTRY_TYPE_QUIC,
      },
      observerCounts,
      setupObservers,
      updateGarbageCollectionTracking,
    } = internalBinding('performance');

    const {
      isPerformanceEntry,
      createPerformanceNodeEntry,
    } = require('internal/perf/performance_entry');

    const {
      codes: {
        ERR_ILLEGAL_CONSTRUCTOR,
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_ARG_VALUE,
        ERR_MISSING_ARGS,
      },
    } = require('internal/errors');

    const {
      validateFunction,
      validateObject,
      validateThisInternalField,
    } = require('internal/validators');

    const {
      customInspectSymbol: kInspect,
      lazyDOMException,
      kEmptyObject,
      kEnumerableProperty,
    } = require('internal/util');

    const {
      setImmediate,
    } = require('timers');

    const { inspect } = require('util');

    const { now } = require('internal/perf/utils');

    const kBuffer = Symbol('kBuffer');
    const kDispatch = Symbol('kDispatch');
    const kMaybeBuffer = Symbol('kMaybeBuffer');

    const kTypeSingle = 0;
    const kTypeMultiple = 1;

    const kSupportedEntryTypes = ObjectFreeze([
      'dns',
      'function',
      'gc',
      'http',
      'http2',
      'mark',
      'measure',
      'net',
      'quic',
      'resource',
    ]);

    let markEntryBuffer = [];
    let measureEntryBuffer = [];
    let resourceTimingBuffer = [];
    let resourceTimingSecondaryBuffer = [];
    const kPerformanceEntryBufferWarnSize = 1e6;

    let resourceTimingBufferSizeLimit = 250;
    let dispatchBufferFull;
    let resourceTimingBufferFullPending = false;

    const kClearPerformanceEntryBuffers = ObjectFreeze({
      'mark': 'performance.clearMarks',
      'measure': 'performance.clearMeasures',
    });
    const kWarnedEntryTypes = new SafeMap();

    const kObservers = new SafeSet();
    const kPending = new SafeSet();
    let isPending = false;

    function queuePending() {
      if (isPending) return;
      isPending = true;
      setImmediate(() => {
        isPending = false;
        const pendings = ArrayFrom(kPending.values());
        kPending.clear();
        for (const pending of pendings)
          pending[kDispatch]();
      });
    }

    function getObserverType(type) {
      switch (type) {
        case 'gc': return NODE_PERFORMANCE_ENTRY_TYPE_GC;
        case 'http2': return NODE_PERFORMANCE_ENTRY_TYPE_HTTP2;
        case 'http': return NODE_PERFORMANCE_ENTRY_TYPE_HTTP;
        case 'net': return NODE_PERFORMANCE_ENTRY_TYPE_NET;
        case 'dns': return NODE_PERFORMANCE_ENTRY_TYPE_DNS;
        case 'quic': return NODE_PERFORMANCE_ENTRY_TYPE_QUIC;
      }
    }

    function maybeDecrementObserverCounts(entryTypes) {
      for (const type of entryTypes) {
        const observerType = getObserverType(type);

        if (observerType !== undefined) {
          observerCounts[observerType]--;

          if (observerType === NODE_PERFORMANCE_ENTRY_TYPE_GC) {
            updateGarbageCollectionTracking();
          }
        }
      }
    }

    let gcTrackingDeserializeCallbackAdded = false;

    function maybeRestoreGarbageCollectionTrackingOnDeserialize() {
      if (gcTrackingDeserializeCallbackAdded) return;
      const {
        namespace: {
          addDeserializeCallback,
          isBuildingSnapshot,
        },
      } = require('internal/v8/startup_snapshot');
      if (!isBuildingSnapshot()) return;
      gcTrackingDeserializeCallbackAdded = true;
      addDeserializeCallback(updateGarbageCollectionTracking);
    }

    function maybeIncrementObserverCount(type) {
      const observerType = getObserverType(type);

      if (observerType !== undefined) {
        observerCounts[observerType]++;

        if (observerType === NODE_PERFORMANCE_ENTRY_TYPE_GC) {
          updateGarbageCollectionTracking();
          maybeRestoreGarbageCollectionTrackingOnDeserialize();
        }
      }
    }

    const kSkipThrow = Symbol('kSkipThrow');
    const performanceObserverSorter = (first, second) => {
      return first.startTime - second.startTime;
    };

    class PerformanceObserverEntryList {
      constructor(skipThrowSymbol = undefined, entries = []) {
        if (skipThrowSymbol !== kSkipThrow) {
          throw new ERR_ILLEGAL_CONSTRUCTOR();
        }

        this[kBuffer] = ArrayPrototypeSort(entries, performanceObserverSorter);
      }

      getEntries() {
        validateThisInternalField(this, kBuffer, 'PerformanceObserverEntryList');
        return ArrayPrototypeSlice(this[kBuffer]);
      }

      getEntriesByType(type) {
        validateThisInternalField(this, kBuffer, 'PerformanceObserverEntryList');
        if (arguments.length === 0) {
          throw new ERR_MISSING_ARGS('type');
        }
        type = `${type}`;
        return ArrayPrototypeFilter(
          this[kBuffer],
          (entry) => entry.entryType === type);
      }

      getEntriesByName(name, type = undefined) {
        validateThisInternalField(this, kBuffer, 'PerformanceObserverEntryList');
        if (arguments.length === 0) {
          throw new ERR_MISSING_ARGS('name');
        }
        name = `${name}`;
        if (type != null ) {
          return ArrayPrototypeFilter(
            this[kBuffer],
            (entry) => entry.name === name && entry.entryType === type);
        }
        return ArrayPrototypeFilter(
          this[kBuffer],
          (entry) => entry.name === name);
      }

      [kInspect](depth, options) {
        if (depth < 0) return this;

        const opts = {
          ...options,
          depth: options.depth == null ? null : options.depth - 1,
        };

        return `PerformanceObserverEntryList ${inspect(this[kBuffer], opts)}`;
      }
    }
    ObjectDefineProperties(PerformanceObserverEntryList.prototype, {
      getEntries: kEnumerableProperty,
      getEntriesByType: kEnumerableProperty,
      getEntriesByName: kEnumerableProperty,
      [SymbolToStringTag]: {
        __proto__: null,
        writable: false,
        enumerable: false,
        configurable: true,
        value: 'PerformanceObserverEntryList',
      },
    });

    class PerformanceObserver {
      #buffer = [];
      #entryTypes = new SafeSet();
      #type;
      #callback;

      constructor(callback) {
        validateFunction(callback, 'callback');
        this.#callback = callback;
      }

      observe(options = kEmptyObject) {
        validateObject(options, 'options');
        const {
          entryTypes,
          type,
          buffered,
        } = { ...options };
        if (entryTypes === undefined && type === undefined)
          throw new ERR_MISSING_ARGS('options.entryTypes', 'options.type');
        if (entryTypes != null && type != null)
          throw new ERR_INVALID_ARG_VALUE('options.entryTypes',
                                          entryTypes,
                                          'options.entryTypes can not set with ' +
                                          'options.type together');

        switch (this.#type) {
          case undefined:
            if (entryTypes !== undefined) this.#type = kTypeMultiple;
            if (type !== undefined) this.#type = kTypeSingle;
            break;
          case kTypeSingle:
            if (entryTypes !== undefined)
              throw lazyDOMException(
                'PerformanceObserver can not change to multiple observations',
                'InvalidModificationError');
            break;
          case kTypeMultiple:
            if (type !== undefined)
              throw lazyDOMException(
                'PerformanceObserver can not change to single observation',
                'InvalidModificationError');
            break;
        }

        if (this.#type === kTypeMultiple) {
          if (!ArrayIsArray(entryTypes)) {
            throw new ERR_INVALID_ARG_TYPE(
              'options.entryTypes',
              'string[]',
              entryTypes);
          }
          maybeDecrementObserverCounts(this.#entryTypes);
          this.#entryTypes.clear();
          for (let n = 0; n < entryTypes.length; n++) {
            const entryType = entryTypes[n];

            if (ArrayPrototypeIncludes(kSupportedEntryTypes, entryType) &&
                !this.#entryTypes.has(entryType)) {
              this.#entryTypes.add(entryType);
              maybeIncrementObserverCount(entryType);
            }
          }
        } else {
          if (!ArrayPrototypeIncludes(kSupportedEntryTypes, type))
            return;

          if (!this.#entryTypes.has(type)) {
            this.#entryTypes.add(type);
            maybeIncrementObserverCount(type);
          }
          if (buffered) {
            const entries = filterBufferMapByNameAndType(undefined, type);
            SafeArrayPrototypePushApply(this.#buffer, entries);
            kPending.add(this);
            if (kPending.size)
              queuePending();
          }
        }

        if (this.#entryTypes.size)
          kObservers.add(this);
        else
          this.disconnect();
      }

      disconnect() {
        maybeDecrementObserverCounts(this.#entryTypes);
        kObservers.delete(this);
        kPending.delete(this);
        this.#buffer = [];
        this.#entryTypes.clear();
        this.#type = undefined;
      }

      takeRecords() {
        const list = this.#buffer;
        this.#buffer = [];
        return list;
      }

      static get supportedEntryTypes() {
        return kSupportedEntryTypes;
      }

      [kMaybeBuffer](entry) {
        if (!this.#entryTypes.has(entry.entryType))
          return;
        ArrayPrototypePush(this.#buffer, entry);
        kPending.add(this);
        if (kPending.size)
          queuePending();
      }

      [kDispatch]() {
        const entryList = new PerformanceObserverEntryList(kSkipThrow, this.takeRecords());

        this.#callback(entryList, this);
      }

      [kInspect](depth, options) {
        if (depth < 0) return this;

        const opts = {
          ...options,
          depth: options.depth == null ? null : options.depth - 1,
        };

        return `PerformanceObserver ${inspect({
          connected: kObservers.has(this),
          pending: kPending.has(this),
          entryTypes: ArrayFrom(this.#entryTypes),
          buffer: this.#buffer,
        }, opts)}`;
      }
    }
    ObjectDefineProperties(PerformanceObserver.prototype, {
      observe: kEnumerableProperty,
      disconnect: kEnumerableProperty,
      takeRecords: kEnumerableProperty,
      [SymbolToStringTag]: {
        __proto__: null,
        writable: false,
        enumerable: false,
        configurable: true,
        value: 'PerformanceObserver',
      },
    });

    function enqueue(entry) {
      if (!isPerformanceEntry(entry))
        throw new ERR_INVALID_ARG_TYPE('entry', 'PerformanceEntry', entry);

      for (const obs of kObservers) {
        obs[kMaybeBuffer](entry);
      }
    }

    function bufferUserTiming(entry) {
      const entryType = entry.entryType;
      let buffer;
      if (entryType === 'mark') {
        buffer = markEntryBuffer;
      } else if (entryType === 'measure') {
        buffer = measureEntryBuffer;
      } else {
        return;
      }

      ArrayPrototypePush(buffer, entry);
      const count = buffer.length;

      if (count > kPerformanceEntryBufferWarnSize &&
        !kWarnedEntryTypes.has(entryType)) {
        kWarnedEntryTypes.set(entryType, true);

        const w = new Error('Possible perf_hooks memory leak detected. ' +
                            `${count} ${entryType} entries added to the global ` +
                            'performance entry buffer. Use ' +
                            `${kClearPerformanceEntryBuffers[entryType]} to ` +
                            'clear the buffer.');
        w.name = 'MaxPerformanceEntryBufferExceededWarning';
        w.entryType = entryType;
        w.count = count;
        process.emitWarning(w);
      }
    }

    function bufferResourceTiming(entry) {
      if (resourceTimingBuffer.length < resourceTimingBufferSizeLimit && !resourceTimingBufferFullPending) {
        ArrayPrototypePush(resourceTimingBuffer, entry);
        return;
      }

      if (!resourceTimingBufferFullPending) {
        resourceTimingBufferFullPending = true;
        setImmediate(() => {
          while (resourceTimingSecondaryBuffer.length > 0) {
            const excessNumberBefore = resourceTimingSecondaryBuffer.length;
            dispatchBufferFull('resourcetimingbufferfull');

            const numbersToPreserve = MathMax(
              MathMin(resourceTimingBufferSizeLimit - resourceTimingBuffer.length, resourceTimingSecondaryBuffer.length),
              0,
            );
            const excessNumberAfter = resourceTimingSecondaryBuffer.length - numbersToPreserve;
            for (let idx = 0; idx < numbersToPreserve; idx++) {
              ArrayPrototypePush(resourceTimingBuffer, resourceTimingSecondaryBuffer[idx]);
            }

            if (excessNumberBefore <= excessNumberAfter) {
              resourceTimingSecondaryBuffer = [];
            }
          }
          resourceTimingBufferFullPending = false;
        });
      }

      ArrayPrototypePush(resourceTimingSecondaryBuffer, entry);
    }

    function setResourceTimingBufferSize(maxSize) {

      resourceTimingBufferSizeLimit = maxSize;
    }

    function setDispatchBufferFull(fn) {
      dispatchBufferFull = fn;
    }

    function clearEntriesFromBuffer(type, name) {
      if (type !== 'mark' && type !== 'measure' && type !== 'resource') {
        return;
      }

      if (type === 'mark') {
        markEntryBuffer = name === undefined ?
          [] : ArrayPrototypeFilter(markEntryBuffer, (entry) => entry.name !== name);
      } else if (type === 'measure') {
        measureEntryBuffer = name === undefined ?
          [] : ArrayPrototypeFilter(measureEntryBuffer, (entry) => entry.name !== name);
      } else {
        resourceTimingBuffer = name === undefined ?
          [] : ArrayPrototypeFilter(resourceTimingBuffer, (entry) => entry.name !== name);
      }
    }

    function filterBufferMapByNameAndType(name, type) {
      let bufferList;
      if (type === 'mark') {
        bufferList = markEntryBuffer;
      } else if (type === 'measure') {
        bufferList = measureEntryBuffer;
      } else if (type === 'resource') {
        bufferList = resourceTimingBuffer;
      } else if (type !== undefined) {

        return [];
      } else {
        bufferList = [];
        SafeArrayPrototypePushApply(bufferList, markEntryBuffer);
        SafeArrayPrototypePushApply(bufferList, measureEntryBuffer);
        SafeArrayPrototypePushApply(bufferList, resourceTimingBuffer);
      }
      if (name !== undefined) {
        bufferList = ArrayPrototypeFilter(bufferList, (buffer) => buffer.name === name);
      } else if (type !== undefined) {
        bufferList = ArrayPrototypeSlice(bufferList);
      }

      return ArrayPrototypeSort(bufferList, performanceObserverSorter);
    }

    function observerCallback(name, type, startTime, duration, details) {
      const entry =
        createPerformanceNodeEntry(
          name,
          type,
          startTime,
          duration,
          details);

      enqueue(entry);
    }

    setupObservers(observerCallback);

    function hasObserver(type) {
      const observerType = getObserverType(type);
      return observerCounts[observerType] > 0;
    }

    function startPerf(target, key, context = kEmptyObject) {
      target[key] = {
        ...context,
        startTime: now(),
      };
    }

    function stopPerf(target, key, context = kEmptyObject) {
      const ctx = target[key];
      if (!ctx) {
        return;
      }
      const startTime = ctx.startTime;
      const entry = createPerformanceNodeEntry(
        ctx.name,
        ctx.type,
        startTime,
        now() - startTime,
        { ...ctx.detail, ...context.detail },
      );
      enqueue(entry);
    }

    module.exports = {
      PerformanceObserver,
      PerformanceObserverEntryList,
      enqueue,
      hasObserver,
      clearEntriesFromBuffer,
      filterBufferMapByNameAndType,
      startPerf,
      stopPerf,

      bufferUserTiming,
      bufferResourceTiming,
      setResourceTimingBufferSize,
      setDispatchBufferFull,
    };
  },

  "internal/perf/performance_entry": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ObjectDefineProperties,
      Symbol,
    } = primordials;

    const {
      codes: {
        ERR_ILLEGAL_CONSTRUCTOR,
      },
    } = require('internal/errors');

    const {
      customInspectSymbol: kInspect,
      kEnumerableProperty,
    } = require('internal/util');
    const { validateThisInternalField } = require('internal/validators');

    const { inspect } = require('util');

    const kName = Symbol('PerformanceEntry.Name');
    const kEntryType = Symbol('PerformanceEntry.EntryType');
    const kStartTime = Symbol('PerformanceEntry.StartTime');
    const kDuration = Symbol('PerformanceEntry.Duration');
    const kDetail = Symbol('NodePerformanceEntry.Detail');
    const kSkipThrow = Symbol('kSkipThrow');

    function isPerformanceEntry(obj) {
      return obj?.[kName] !== undefined;
    }

    class PerformanceEntry {
      constructor(
        skipThrowSymbol = undefined,
        name = undefined,
        type = undefined,
        start = undefined,
        duration = undefined,
      ) {
        if (skipThrowSymbol !== kSkipThrow) {
          throw new ERR_ILLEGAL_CONSTRUCTOR();
        }

        this[kName] = name;
        this[kEntryType] = type;
        this[kStartTime] = start;
        this[kDuration] = duration;
      }

      get name() {
        validateThisInternalField(this, kName, 'PerformanceEntry');
        return this[kName];
      }

      get entryType() {
        validateThisInternalField(this, kEntryType, 'PerformanceEntry');
        return this[kEntryType];
      }

      get startTime() {
        validateThisInternalField(this, kStartTime, 'PerformanceEntry');
        return this[kStartTime];
      }

      get duration() {
        validateThisInternalField(this, kDuration, 'PerformanceEntry');
        return this[kDuration];
      }

      [kInspect](depth, options) {
        if (depth < 0) return this;

        const opts = {
          ...options,
          depth: options.depth == null ? null : options.depth - 1,
        };

        return `${this.constructor.name} ${inspect(this.toJSON(), opts)}`;
      }

      toJSON() {
        validateThisInternalField(this, kName, 'PerformanceEntry');
        return {
          name: this[kName],
          entryType: this[kEntryType],
          startTime: this[kStartTime],
          duration: this[kDuration],
        };
      }
    }
    ObjectDefineProperties(PerformanceEntry.prototype, {
      name: kEnumerableProperty,
      entryType: kEnumerableProperty,
      startTime: kEnumerableProperty,
      duration: kEnumerableProperty,
      toJSON: kEnumerableProperty,
    });

    function createPerformanceEntry(name, type, start, duration) {
      return new PerformanceEntry(kSkipThrow, name, type, start, duration);
    }

    class PerformanceNodeEntry extends PerformanceEntry {
      get detail() {
        validateThisInternalField(this, kDetail, 'NodePerformanceEntry');
        return this[kDetail];
      }

      toJSON() {
        validateThisInternalField(this, kName, 'PerformanceEntry');
        return {
          name: this[kName],
          entryType: this[kEntryType],
          startTime: this[kStartTime],
          duration: this[kDuration],
          detail: this[kDetail],
        };
      }
    }

    function createPerformanceNodeEntry(name, type, start, duration, detail) {
      const entry = new PerformanceNodeEntry(kSkipThrow, name, type, start, duration);

      entry[kDetail] = detail;

      return entry;
    }

    module.exports = {
      createPerformanceEntry,
      PerformanceEntry,
      isPerformanceEntry,
      PerformanceNodeEntry,
      createPerformanceNodeEntry,
      kSkipThrow,
    };
  },

  "internal/perf/resource_timing": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ObjectDefineProperties,
      Symbol,
      SymbolToStringTag,
    } = primordials;
    const {
      codes: {
        ERR_ILLEGAL_CONSTRUCTOR,
      },
    } = require('internal/errors');
    const { PerformanceEntry, kSkipThrow } = require('internal/perf/performance_entry');
    const assert = require('internal/assert');
    const { enqueue, bufferResourceTiming } = require('internal/perf/observe');
    const { validateThisInternalField } = require('internal/validators');
    const { kEnumerableProperty } = require('internal/util');

    const kBodyInfo = Symbol('kBodyInfo');
    const kCacheMode = Symbol('kCacheMode');
    const kRequestedUrl = Symbol('kRequestedUrl');
    const kTimingInfo = Symbol('kTimingInfo');
    const kInitiatorType = Symbol('kInitiatorType');
    const kDeliveryType = Symbol('kDeliveryType');
    const kResponseStatus = Symbol('kResponseStatus');

    class PerformanceResourceTiming extends PerformanceEntry {
      constructor(skipThrowSymbol = undefined, name = undefined, type = undefined) {
        if (skipThrowSymbol !== kSkipThrow) {
          throw new ERR_ILLEGAL_CONSTRUCTOR();
        }

        super(skipThrowSymbol, name, type);
      }

      get name() {
        validateThisInternalField(this, kRequestedUrl, 'PerformanceResourceTiming');
        return this[kRequestedUrl];
      }

      get startTime() {
        validateThisInternalField(this, kTimingInfo, 'PerformanceResourceTiming');
        return this[kTimingInfo].startTime;
      }

      get duration() {
        validateThisInternalField(this, kTimingInfo, 'PerformanceResourceTiming');
        return this[kTimingInfo].endTime - this[kTimingInfo].startTime;
      }

      get initiatorType() {
        validateThisInternalField(this, kInitiatorType, 'PerformanceResourceTiming');
        return this[kInitiatorType];
      }

      get workerStart() {
        validateThisInternalField(this, kTimingInfo, 'PerformanceResourceTiming');
        return this[kTimingInfo].finalServiceWorkerStartTime;
      }

      get redirectStart() {
        validateThisInternalField(this, kTimingInfo, 'PerformanceResourceTiming');
        return this[kTimingInfo].redirectStartTime;
      }

      get redirectEnd() {
        validateThisInternalField(this, kTimingInfo, 'PerformanceResourceTiming');
        return this[kTimingInfo].redirectEndTime;
      }

      get fetchStart() {
        validateThisInternalField(this, kTimingInfo, 'PerformanceResourceTiming');
        return this[kTimingInfo].postRedirectStartTime;
      }

      get domainLookupStart() {
        validateThisInternalField(this, kTimingInfo, 'PerformanceResourceTiming');
        return this[kTimingInfo].finalConnectionTimingInfo?.domainLookupStartTime;
      }

      get domainLookupEnd() {
        validateThisInternalField(this, kTimingInfo, 'PerformanceResourceTiming');
        return this[kTimingInfo].finalConnectionTimingInfo?.domainLookupEndTime;
      }

      get connectStart() {
        validateThisInternalField(this, kTimingInfo, 'PerformanceResourceTiming');
        return this[kTimingInfo].finalConnectionTimingInfo?.connectionStartTime;
      }

      get connectEnd() {
        validateThisInternalField(this, kTimingInfo, 'PerformanceResourceTiming');
        return this[kTimingInfo].finalConnectionTimingInfo?.connectionEndTime;
      }

      get secureConnectionStart() {
        validateThisInternalField(this, kTimingInfo, 'PerformanceResourceTiming');
        return this[kTimingInfo]
          .finalConnectionTimingInfo?.secureConnectionStartTime;
      }

      get nextHopProtocol() {
        validateThisInternalField(this, kTimingInfo, 'PerformanceResourceTiming');
        return this[kTimingInfo]
          .finalConnectionTimingInfo?.ALPNNegotiatedProtocol;
      }

      get requestStart() {
        validateThisInternalField(this, kTimingInfo, 'PerformanceResourceTiming');
        return this[kTimingInfo].finalNetworkRequestStartTime;
      }

      get finalResponseHeadersStart() {
        validateThisInternalField(this, kTimingInfo, 'PerformanceResourceTiming');
        return this[kTimingInfo].finalNetworkResponseStartTime;
      }

      get firstInterimResponseStart() {
        validateThisInternalField(this, kTimingInfo, 'PerformanceResourceTiming');
        return this[kTimingInfo].firstInterimNetworkResponseStartTime ?? 0;
      }

      get responseStart() {
        validateThisInternalField(this, kTimingInfo, 'PerformanceResourceTiming');
        return this[kTimingInfo].firstInterimNetworkResponseStartTime ||
          this[kTimingInfo].finalNetworkResponseStartTime;
      }

      get responseEnd() {
        validateThisInternalField(this, kTimingInfo, 'PerformanceResourceTiming');
        return this[kTimingInfo].endTime;
      }

      get encodedBodySize() {
        validateThisInternalField(this, kTimingInfo, 'PerformanceResourceTiming');
        return this[kTimingInfo].encodedBodySize;
      }

      get decodedBodySize() {
        validateThisInternalField(this, kTimingInfo, 'PerformanceResourceTiming');
        return this[kTimingInfo].decodedBodySize;
      }

      get transferSize() {
        validateThisInternalField(this, kTimingInfo, 'PerformanceResourceTiming');
        if (this[kCacheMode] === 'local') return 0;
        if (this[kCacheMode] === 'validated') return 300;

        return this[kTimingInfo].encodedBodySize + 300;
      }

      get deliveryType() {
        validateThisInternalField(this, kTimingInfo, 'PerformanceResourceTiming');
        return this[kDeliveryType];
      }

      get responseStatus() {
        validateThisInternalField(this, kTimingInfo, 'PerformanceResourceTiming');
        return this[kResponseStatus];
      }

      get renderBlockingStatus() {
        validateThisInternalField(this, kTimingInfo, 'PerformanceResourceTiming');
        return this[kTimingInfo].renderBlocking === true ?
          'blocking' : 'non-blocking';
      }

      get contentType() {
        validateThisInternalField(this, kTimingInfo, 'PerformanceResourceTiming');
        return this[kBodyInfo]?.contentType ?? '';
      }

      get contentEncoding() {
        validateThisInternalField(this, kTimingInfo, 'PerformanceResourceTiming');
        return this[kBodyInfo]?.contentEncoding ?? '';
      }

      toJSON() {
        validateThisInternalField(this, kInitiatorType, 'PerformanceResourceTiming');
        return {
          name: this.name,
          entryType: this.entryType,
          startTime: this.startTime,
          duration: this.duration,
          initiatorType: this[kInitiatorType],
          nextHopProtocol: this.nextHopProtocol,
          workerStart: this.workerStart,
          redirectStart: this.redirectStart,
          redirectEnd: this.redirectEnd,
          fetchStart: this.fetchStart,
          domainLookupStart: this.domainLookupStart,
          domainLookupEnd: this.domainLookupEnd,
          connectStart: this.connectStart,
          connectEnd: this.connectEnd,
          secureConnectionStart: this.secureConnectionStart,
          requestStart: this.requestStart,
          finalResponseHeadersStart: this.finalResponseHeadersStart,
          firstInterimResponseStart: this.firstInterimResponseStart,
          responseStart: this.responseStart,
          responseEnd: this.responseEnd,
          transferSize: this.transferSize,
          encodedBodySize: this.encodedBodySize,
          decodedBodySize: this.decodedBodySize,
          deliveryType: this.deliveryType,
          responseStatus: this.responseStatus,
          renderBlockingStatus: this.renderBlockingStatus,
          contentType: this.contentType,
          contentEncoding: this.contentEncoding,
        };
      }
    }

    ObjectDefineProperties(PerformanceResourceTiming.prototype, {
      initiatorType: kEnumerableProperty,
      nextHopProtocol: kEnumerableProperty,
      workerStart: kEnumerableProperty,
      redirectStart: kEnumerableProperty,
      redirectEnd: kEnumerableProperty,
      fetchStart: kEnumerableProperty,
      domainLookupStart: kEnumerableProperty,
      domainLookupEnd: kEnumerableProperty,
      connectStart: kEnumerableProperty,
      connectEnd: kEnumerableProperty,
      secureConnectionStart: kEnumerableProperty,
      requestStart: kEnumerableProperty,
      finalResponseHeadersStart: kEnumerableProperty,
      firstInterimResponseStart: kEnumerableProperty,
      responseStart: kEnumerableProperty,
      responseEnd: kEnumerableProperty,
      transferSize: kEnumerableProperty,
      encodedBodySize: kEnumerableProperty,
      decodedBodySize: kEnumerableProperty,
      deliveryType: kEnumerableProperty,
      responseStatus: kEnumerableProperty,
      renderBlockingStatus: kEnumerableProperty,
      contentType: kEnumerableProperty,
      contentEncoding: kEnumerableProperty,
      toJSON: kEnumerableProperty,
      [SymbolToStringTag]: {
        __proto__: null,
        configurable: true,
        value: 'PerformanceResourceTiming',
      },
    });

    function createPerformanceResourceTiming(
      requestedUrl,
      initiatorType,
      timingInfo,
      cacheMode = '',
      bodyInfo,
      responseStatus,
      deliveryType,
    ) {
      const resourceTiming = new PerformanceResourceTiming(kSkipThrow, requestedUrl, 'resource');

      resourceTiming[kInitiatorType] = initiatorType;
      resourceTiming[kRequestedUrl] = requestedUrl;

      resourceTiming[kTimingInfo] = timingInfo;
      resourceTiming[kCacheMode] = cacheMode;
      resourceTiming[kBodyInfo] = bodyInfo;
      resourceTiming[kDeliveryType] = deliveryType;
      resourceTiming[kResponseStatus] = responseStatus;

      return resourceTiming;
    }

    function markResourceTiming(
      timingInfo,
      requestedUrl,
      initiatorType,
      global,
      cacheMode,
      bodyInfo,
      responseStatus,
      deliveryType = '',
    ) {

      assert(
        cacheMode === '' || cacheMode === 'local',
        'cache must be an empty string or \'local\'',
      );
      const resource = createPerformanceResourceTiming(
        requestedUrl,
        initiatorType,
        timingInfo,
        cacheMode,
        bodyInfo,
        responseStatus,
        deliveryType,
      );

      enqueue(resource);
      bufferResourceTiming(resource);
      return resource;
    }

    module.exports = {
      PerformanceResourceTiming,
      markResourceTiming,
    };
  },

  "internal/perf/usertiming": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ObjectDefineProperties,
      SafeArrayIterator,
      SafeMap,
      SafeSet,
      Symbol,
      SymbolToStringTag,
    } = primordials;

    const { PerformanceEntry, kSkipThrow } = require('internal/perf/performance_entry');
    const { now } = require('internal/perf/utils');
    const { enqueue, bufferUserTiming } = require('internal/perf/observe');
    const nodeTiming = require('internal/perf/nodetiming');

    const {
      validateNumber,
      validateObject,
      validateString,
      validateThisInternalField,
    } = require('internal/validators');

    const {
      codes: {
        ERR_ILLEGAL_CONSTRUCTOR,
        ERR_INVALID_ARG_VALUE,
        ERR_MISSING_ARGS,
        ERR_PERFORMANCE_INVALID_TIMESTAMP,
        ERR_PERFORMANCE_MEASURE_INVALID_OPTIONS,
      },
    } = require('internal/errors');

    const { structuredClone } = require('internal/worker/js_transferable');
    const {
      lazyDOMException,
      kEnumerableProperty,
    } = require('internal/util');

    const kDetail = Symbol('kDetail');

    const markTimings = new SafeMap();

    const nodeTimingReadOnlyAttributes = new SafeSet(new SafeArrayIterator([
      'nodeStart',
      'v8Start',
      'environment',
      'loopStart',
      'loopExit',
      'bootstrapComplete',
    ]));

    function getMark(name) {
      if (name === undefined) return;
      if (typeof name === 'number') {
        if (name < 0)
          throw new ERR_PERFORMANCE_INVALID_TIMESTAMP(name);
        return name;
      }
      name = `${name}`;
      if (nodeTimingReadOnlyAttributes.has(name))
        return nodeTiming[name];
      const ts = markTimings.get(name);
      if (ts === undefined)
        throw lazyDOMException(`The "${name}" performance mark has not been set`, 'SyntaxError');
      return ts;
    }

    class PerformanceMark extends PerformanceEntry {
      constructor(name, options = undefined) {
        if (arguments.length === 0) {
          throw new ERR_MISSING_ARGS('name');
        }
        name = `${name}`;
        if (nodeTimingReadOnlyAttributes.has(name))
          throw new ERR_INVALID_ARG_VALUE('name', name);
        if (options != null) {
          validateObject(options, 'options');
        }
        const startTime = options?.startTime ?? now();
        validateNumber(startTime, 'startTime');
        if (startTime < 0)
          throw new ERR_PERFORMANCE_INVALID_TIMESTAMP(startTime);
        markTimings.set(name, startTime);

        let detail = options?.detail;
        detail = detail != null ?
          structuredClone(detail) :
          null;

        super(kSkipThrow, name, 'mark', startTime, 0);
        this[kDetail] = detail;
      }

      get detail() {
        validateThisInternalField(this, kDetail, 'PerformanceMark');
        return this[kDetail];
      }

      toJSON() {
        return {
          name: this.name,
          entryType: this.entryType,
          startTime: this.startTime,
          duration: this.duration,
          detail: this[kDetail],
        };
      }
    }

    ObjectDefineProperties(PerformanceMark.prototype, {
      detail: kEnumerableProperty,
      [SymbolToStringTag]: {
        __proto__: null,
        configurable: true,
        value: 'PerformanceMark',
      },
    });

    class PerformanceMeasure extends PerformanceEntry {
      constructor(
        skipThrowSymbol = undefined,
        name = undefined,
        type = undefined,
        start = undefined,
        duration = undefined,
      ) {
        if (skipThrowSymbol !== kSkipThrow) {
          throw new ERR_ILLEGAL_CONSTRUCTOR();
        }

        super(skipThrowSymbol, name, type, start, duration);
      }

      get detail() {
        validateThisInternalField(this, kDetail, 'PerformanceMeasure');
        return this[kDetail];
      }

      toJSON() {
        return {
          name: this.name,
          entryType: this.entryType,
          startTime: this.startTime,
          duration: this.duration,
          detail: this[kDetail],
        };
      }
    }
    ObjectDefineProperties(PerformanceMeasure.prototype, {
      detail: kEnumerableProperty,
      [SymbolToStringTag]: {
        __proto__: null,
        configurable: true,
        value: 'PerformanceMeasure',
      },
    });

    function createPerformanceMeasure(name, start, duration, detail) {
      const measure = new PerformanceMeasure(kSkipThrow, name, 'measure', start, duration);

      measure[kDetail] = detail;

      return measure;
    }

    function mark(name, options) {
      const mark = new PerformanceMark(name, options);
      enqueue(mark);
      bufferUserTiming(mark);
      return mark;
    }

    function calculateStartDuration(startOrMeasureOptions, endMark) {
      startOrMeasureOptions ??= 0;
      let start;
      let end;
      let duration;
      let optionsValid = false;
      if (typeof startOrMeasureOptions === 'object') {
        ({ start, end, duration } = startOrMeasureOptions);
        optionsValid = start !== undefined || end !== undefined;
      }
      if (optionsValid) {
        if (endMark !== undefined) {
          throw new ERR_PERFORMANCE_MEASURE_INVALID_OPTIONS(
            'endMark must not be specified');
        }

        if (start === undefined && end === undefined) {
          throw new ERR_PERFORMANCE_MEASURE_INVALID_OPTIONS(
            'One of options.start or options.end is required');
        }
        if (start !== undefined && end !== undefined && duration !== undefined) {
          throw new ERR_PERFORMANCE_MEASURE_INVALID_OPTIONS(
            'Must not have options.start, options.end, and ' +
            'options.duration specified');
        }
      }

      if (endMark !== undefined) {
        end = getMark(endMark);
      } else if (optionsValid && end !== undefined) {
        end = getMark(end);
      } else if (optionsValid && start !== undefined && duration !== undefined) {
        end = getMark(start) + getMark(duration);
      } else {
        end = now();
      }

      if (typeof startOrMeasureOptions === 'string') {
        start = getMark(startOrMeasureOptions);
      } else if (optionsValid && start !== undefined) {
        start = getMark(start);
      } else if (optionsValid && duration !== undefined && end !== undefined) {
        start = end - getMark(duration);
      } else {
        start = 0;
      }

      duration = end - start;
      return { start, duration };
    }

    function measure(name, startOrMeasureOptions, endMark) {
      validateString(name, 'name');
      const {
        start,
        duration,
      } = calculateStartDuration(startOrMeasureOptions, endMark);
      let detail = startOrMeasureOptions?.detail;
      detail = detail != null ? structuredClone(detail) : null;
      const measure = createPerformanceMeasure(name, start, duration, detail);
      enqueue(measure);
      bufferUserTiming(measure);
      return measure;
    }

    function clearMarkTimings(name) {
      if (name !== undefined) {
        name = `${name}`;
        if (nodeTimingReadOnlyAttributes.has(name))
          throw new ERR_INVALID_ARG_VALUE('name', name);
        markTimings.delete(name);
        return;
      }
      markTimings.clear();
    }

    module.exports = {
      PerformanceMark,
      PerformanceMeasure,
      clearMarkTimings,
      mark,
      measure,
    };
  },

  "internal/histogram": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      BigInt,
      Float64Array,
      Map,
      MapPrototypeEntries,
      NumberIsNaN,
      NumberMAX_SAFE_INTEGER,
      ObjectFromEntries,
      Symbol,
    } = primordials;

    const {
      Histogram: _Histogram,
      SlidingWindowHistogram: _SlidingWindowHistogram,
    } = internalBinding('performance');

    const {
      customInspectSymbol: kInspect,
      kEmptyObject,
    } = require('internal/util');

    const { inspect } = require('util');

    const {
      codes: {
        ERR_ILLEGAL_CONSTRUCTOR,
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_ARG_VALUE,
        ERR_INVALID_THIS,
        ERR_OUT_OF_RANGE,
      },
    } = require('internal/errors');

    const {
      validateArray,
      validateBoolean,
      validateInteger,
      validateNumber,
      validateObject,
      validateOneOf,
    } = require('internal/validators');

    const {
      isUint8Array,
    } = require('internal/util/types');

    const kDestroy = Symbol('kDestroy');
    const kHandle = Symbol('kHandle');
    const kRecordable = Symbol('kRecordable');
    const kSlidingWindowHandle = Symbol('kSlidingWindowHandle');
    const kQrdeDequantizationModes = ['none', 'hdr', 'all'];
    const kMaxSlidingWindowHistogramChunks = 1024;
    const kMaxChunkDuration = 18_446_744_073_709;
    const kMaxInt64 = 9_223_372_036_854_775_807n;

    const {
      kClone,
      kDeserialize,
      markTransferMode,
    } = require('internal/worker/js_transferable');

    function isHistogram(object) {
      return object?.[kHandle] !== undefined;
    }

    const kSkipThrow = Symbol('kSkipThrow');

    class Histogram {
      constructor(skipThrowSymbol = undefined) {
        if (skipThrowSymbol !== kSkipThrow) {
          throw new ERR_ILLEGAL_CONSTRUCTOR();
        }
      }

      [kInspect](depth, options) {
        if (depth < 0)
          return this;

        const opts = {
          ...options,
          depth: options.depth == null ? null : options.depth - 1,
        };

        return `Histogram ${inspect({
          min: this.min,
          max: this.max,
          mean: this.mean,
          exceeds: this.exceeds,
          stddev: this.stddev,
          skewness: this.skewness,
          kurtosis: this.kurtosis,
          count: this.count,
          percentiles: this.percentiles,
        }, opts)}`;
      }

      get count() {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        return this[kHandle]?.count();
      }

      get countBigInt() {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        return this[kHandle]?.countBigInt();
      }

      ccdf(value) {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        validateNumber(value, 'value');
        return 1 - this[kHandle]?.cdf(value);
      }

      cdf(value) {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        validateNumber(value, 'value');
        return this[kHandle]?.cdf(value);
      }

      countAt(value) {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        validateNumber(value, 'value');
        return this[kHandle]?.countAt(value);
      }

      get min() {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        return this[kHandle]?.min();
      }

      get minBigInt() {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        return this[kHandle]?.minBigInt();
      }

      get max() {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        return this[kHandle]?.max();
      }

      get maxBigInt() {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        return this[kHandle]?.maxBigInt();
      }

      get mean() {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        return this[kHandle]?.mean();
      }

      meanCI(options = kEmptyObject) {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        validateObject(options, 'options');
        const { confidence = 0.95 } = options;
        validateNumber(confidence, 'options.confidence');
        if (NumberIsNaN(confidence) || confidence <= 0 || confidence >= 1)
          throw new ERR_OUT_OF_RANGE('options.confidence',
                                     '> 0 && < 1', confidence);
        const result = this[kHandle]?.meanCI(confidence);
        if (result === undefined) return undefined;
        return {
          __proto__: null,
          mean: result[0],
          lower: result[1],
          upper: result[2],
        };
      }

      get exceeds() {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        return this[kHandle]?.exceeds();
      }

      get exceedsBigInt() {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        return this[kHandle]?.exceedsBigInt();
      }

      export() {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        return this[kHandle]?.export();
      }

      get ewmaMean() {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        return this[kHandle]?.ewmaMean();
      }

      get ewmaStddev() {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        return this[kHandle]?.ewmaStddev();
      }

      get ewmaErrorRate() {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        return this[kHandle]?.ewmaErrorRate();
      }

      burnRate(sloTarget) {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        validateNumber(sloTarget, 'sloTarget');
        if (NumberIsNaN(sloTarget) || sloTarget <= 0 || sloTarget >= 1)
          throw new ERR_OUT_OF_RANGE('sloTarget', '> 0 && < 1', sloTarget);
        const errorRate = this[kHandle]?.ewmaErrorRate();
        if (errorRate === undefined) return undefined;
        const errorBudget = 1 - sloTarget;
        return errorRate / errorBudget;
      }

      ksTest(other) {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        if (!isHistogram(other))
          throw new ERR_INVALID_ARG_TYPE('other', 'Histogram', other);
        return this[kHandle]?.ksTest(other[kHandle]);
      }

      welchTest(other, options = kEmptyObject) {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        if (!isHistogram(other))
          throw new ERR_INVALID_ARG_TYPE('other', 'Histogram', other);
        validateObject(options, 'options');
        const { confidence = 0.95 } = options;
        validateNumber(confidence, 'options.confidence');
        if (NumberIsNaN(confidence) || confidence <= 0 || confidence >= 1)
          throw new ERR_OUT_OF_RANGE('options.confidence',
                                     '> 0 && < 1', confidence);
        const result = this[kHandle]?.welchTest(other[kHandle], confidence);
        if (result === undefined) return undefined;
        return {
          __proto__: null,
          tStatistic: result[0],
          degreesOfFreedom: result[1],
          pValue: result[2],
          confidenceInterval: {
            __proto__: null,
            lower: result[3],
            upper: result[4],
          },
        };
      }

      mannWhitneyTest(other) {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        if (!isHistogram(other))
          throw new ERR_INVALID_ARG_TYPE('other', 'Histogram', other);
        const result = this[kHandle]?.mannWhitneyTest(other[kHandle]);
        if (result === undefined) return undefined;
        return {
          __proto__: null,
          uStatistic: result[0],
          zScore: result[1],
          pValue: result[2],
        };
      }

      cohensD(other) {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        if (!isHistogram(other))
          throw new ERR_INVALID_ARG_TYPE('other', 'Histogram', other);
        return this[kHandle]?.cohensD(other[kHandle]);
      }

      cliffsD(other) {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        if (!isHistogram(other))
          throw new ERR_INVALID_ARG_TYPE('other', 'Histogram', other);
        return this[kHandle]?.cliffsD(other[kHandle]);
      }

      get kurtosis() {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        return this[kHandle]?.kurtosis();
      }

      linearBuckets(stepSize) {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        validateInteger(stepSize, 'stepSize', 1);
        const map = new Map();
        this[kHandle]?.linearBuckets(stepSize, map);
        return map;
      }

      logBuckets(firstBucket, base) {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        validateInteger(firstBucket, 'firstBucket', 1);
        validateNumber(base, 'base');
        if (base <= 1)
          throw new ERR_OUT_OF_RANGE('base', '> 1', base);
        const map = new Map();
        this[kHandle]?.logBuckets(firstBucket, base, map);
        return map;
      }

      get skewness() {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        return this[kHandle]?.skewness();
      }

      get stddev() {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        return this[kHandle]?.stddev();
      }

      percentile(percentile) {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        validateNumber(percentile, 'percentile');
        if (NumberIsNaN(percentile) || percentile <= 0 || percentile > 100)
          throw new ERR_OUT_OF_RANGE('percentile', '> 0 && <= 100', percentile);

        return this[kHandle]?.percentile(percentile);
      }

      percentileBigInt(percentile) {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        validateNumber(percentile, 'percentile');
        if (NumberIsNaN(percentile) || percentile <= 0 || percentile > 100)
          throw new ERR_OUT_OF_RANGE('percentile', '> 0 && <= 100', percentile);

        return this[kHandle]?.percentileBigInt(percentile);
      }

      percentileCI(percentile, options = kEmptyObject) {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        validateNumber(percentile, 'percentile');
        if (NumberIsNaN(percentile) || percentile <= 0 || percentile > 100)
          throw new ERR_OUT_OF_RANGE('percentile', '> 0 && <= 100', percentile);
        validateObject(options, 'options');
        const { confidence = 0.95 } = options;
        validateNumber(confidence, 'options.confidence');
        if (NumberIsNaN(confidence) || confidence <= 0 || confidence >= 1)
          throw new ERR_OUT_OF_RANGE('options.confidence',
                                     '> 0 && < 1', confidence);
        const result = this[kHandle]?.percentileCI(percentile, confidence);
        if (result === undefined) return undefined;
        return {
          __proto__: null,
          value: result[0],
          lower: result[1],
          upper: result[2],
        };
      }

      get percentiles() {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        const map = new Map();
        this[kHandle]?.percentiles(map);
        return map;
      }

      get percentilesBigInt() {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        const map = new Map();
        this[kHandle]?.percentilesBigInt(map);
        return map;
      }

      percentilesAt(percentiles) {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        validateArray(percentiles, 'percentiles');
        for (let i = 0; i < percentiles.length; i++) {
          validateNumber(percentiles[i], `percentiles[${i}]`);
          if (NumberIsNaN(percentiles[i]) ||
              percentiles[i] <= 0 || percentiles[i] > 100)
            throw new ERR_OUT_OF_RANGE(
              `percentiles[${i}]`, '> 0 && <= 100', percentiles[i]);
        }
        const sorted = [...percentiles].sort((a, b) => a - b);
        const input = new Float64Array(sorted);
        const map = new Map();
        this[kHandle]?.percentilesAt(map, input);
        return map;
      }

      qrde(options = kEmptyObject) {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        validateObject(options, 'options');
        const { bins, probabilities, dequantize = 'hdr', cache = false } = options;
        if (bins !== undefined && probabilities !== undefined) {
          throw new ERR_INVALID_ARG_VALUE(
            'options', options, '"bins" and "probabilities" are mutually exclusive');
        }

        let boundaries;
        if (probabilities === undefined) {
          const binCount = bins ?? 100;
          validateInteger(binCount, 'options.bins', 1, 1000);
          boundaries = new Float64Array(binCount + 1);
          for (let i = 0; i <= binCount; i++) boundaries[i] = i / binCount;
        } else {
          validateArray(probabilities, 'options.probabilities', 2);
          const length = probabilities.length;
          if (length > 1001) {
            throw new ERR_OUT_OF_RANGE(
              'options.probabilities.length', '>= 2 && <= 1001', length);
          }

          boundaries = new Float64Array(length);
          let previous = -1;
          for (let i = 0; i < length; i++) {
            const probability = probabilities[i];
            validateNumber(probability, `options.probabilities[${i}]`, 0, 1);
            if (probability <= previous) {
              throw new ERR_INVALID_ARG_VALUE(
                'options.probabilities', probabilities, 'must be strictly increasing');
            }
            boundaries[i] = probability;
            previous = probability;
          }
          if (boundaries[0] !== 0 || boundaries[length - 1] !== 1) {
            throw new ERR_INVALID_ARG_VALUE(
              'options.probabilities', probabilities, 'must start with 0 and end with 1');
          }
        }

        validateOneOf(dequantize,
                      'options.dequantize', kQrdeDequantizationModes);
        validateBoolean(cache, 'options.cache');
        let mode = 0;
        if (dequantize === 'hdr') mode = 1;
        else if (dequantize === 'all') mode = 2;
        return this[kHandle]?.qrde(boundaries, mode, cache);
      }

      reset() {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        this[kHandle]?.reset();
      }

      get resetCount() {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        return this[kHandle]?.resetCount();
      }

      snapshot() {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        return new ClonedHistogram(this[kHandle].snapshot());
      }

      diff(other) {
        if (!isHistogram(this))
          throw new ERR_INVALID_THIS('Histogram');
        if (!isHistogram(other))
          throw new ERR_INVALID_ARG_TYPE('other', 'Histogram', other);
        return new ClonedHistogram(this[kHandle].diff(other[kHandle]));
      }

      [kClone]() {
        const handle = this[kHandle];
        return {
          data: { handle },
          deserializeInfo: 'internal/histogram:ClonedHistogram',
        };
      }

      [kDeserialize]({ handle }) {
        this[kHandle] = handle;
      }

      toJSON() {
        const json = {
          count: this.count,
          min: this.min,
          max: this.max,
          mean: this.mean,
          exceeds: this.exceeds,
          stddev: this.stddev,
          skewness: this.skewness,
          kurtosis: this.kurtosis,
          ewmaMean: this.ewmaMean,
          ewmaStddev: this.ewmaStddev,
          ewmaErrorRate: this.ewmaErrorRate,
          percentiles: ObjectFromEntries(MapPrototypeEntries(this.percentiles)),
        };
        return json;
      }
    }

    class RecordableHistogram extends Histogram {
      constructor(skipThrowSymbol = undefined) {
        if (skipThrowSymbol !== kSkipThrow) {
          throw new ERR_ILLEGAL_CONSTRUCTOR();
        }

        super(skipThrowSymbol);
      }

      record(val) {
        if (this[kRecordable] === undefined)
          throw new ERR_INVALID_THIS('RecordableHistogram');
        if (typeof val === 'bigint') {
          this[kHandle]?.record(val);
          return;
        }

        validateInteger(val, 'val', 0);

        this[kHandle]?.record(val);
      }

      recordDelta() {
        if (this[kRecordable] === undefined)
          throw new ERR_INVALID_THIS('RecordableHistogram');
        this[kHandle]?.recordDelta();
      }

      recordCorrected(val, expectedInterval) {
        if (this[kRecordable] === undefined)
          throw new ERR_INVALID_THIS('RecordableHistogram');
        if (typeof val === 'bigint') {
          if (typeof expectedInterval !== 'bigint')
            throw new ERR_INVALID_ARG_TYPE(
              'expectedInterval', 'bigint', expectedInterval);
          this[kHandle]?.recordCorrected(val, expectedInterval);
          return;
        }
        validateInteger(val, 'val', 0);
        validateInteger(expectedInterval, 'expectedInterval', 1);
        this[kHandle]?.recordCorrected(val, expectedInterval);
      }

      subtract(other) {
        if (this[kRecordable] === undefined)
          throw new ERR_INVALID_THIS('RecordableHistogram');
        if (other[kRecordable] === undefined)
          throw new ERR_INVALID_ARG_TYPE('other', 'RecordableHistogram', other);
        this[kHandle]?.subtract(other[kHandle]);
      }

      add(other) {
        if (this[kRecordable] === undefined)
          throw new ERR_INVALID_THIS('RecordableHistogram');
        if (other[kRecordable] === undefined)
          throw new ERR_INVALID_ARG_TYPE('other', 'RecordableHistogram', other);
        this[kHandle]?.add(other[kHandle]);
      }

      [kClone]() {
        const handle = this[kHandle];
        return {
          data: { handle },
          deserializeInfo: 'internal/histogram:ClonedRecordableHistogram',
        };
      }

      [kDeserialize]({ handle }) {
        this[kHandle] = handle;
      }
    }

    class SlidingWindowHistogram {
      constructor(skipThrowSymbol = undefined) {
        if (skipThrowSymbol !== kSkipThrow) {
          throw new ERR_ILLEGAL_CONSTRUCTOR();
        }
      }

      record(val) {
        if (this[kSlidingWindowHandle] === undefined)
          throw new ERR_INVALID_THIS('SlidingWindowHistogram');
        if (typeof val === 'bigint') {
          this[kSlidingWindowHandle].record(val);
          return;
        }

        validateInteger(val, 'val', 0);
        this[kSlidingWindowHandle].record(val);
      }

      snapshot() {
        if (this[kSlidingWindowHandle] === undefined)
          throw new ERR_INVALID_THIS('SlidingWindowHistogram');
        return new ClonedHistogram(this[kSlidingWindowHandle].snapshot());
      }

      reset() {
        if (this[kSlidingWindowHandle] === undefined)
          throw new ERR_INVALID_THIS('SlidingWindowHistogram');
        this[kSlidingWindowHandle].reset();
      }
    }

    function ClonedHistogram(handle) {
      const histogram = new Histogram(kSkipThrow);
      markTransferMode(histogram, true, false);
      histogram[kHandle] = handle;
      return histogram;
    }

    ClonedHistogram.prototype[kDeserialize] = () => { };

    function ClonedRecordableHistogram(handle) {
      const histogram = new RecordableHistogram(kSkipThrow);

      markTransferMode(histogram, true, false);
      histogram[kRecordable] = true;
      histogram[kHandle] = handle;
      histogram.constructor = RecordableHistogram;

      return histogram;
    }

    ClonedRecordableHistogram.prototype[kDeserialize] = () => { };

    function createRecordableHistogram(handle) {
      return new ClonedRecordableHistogram(handle);
    }

    function validateHistogramOptions(lowest, highest, figures) {
      if (typeof lowest !== 'bigint') {
        validateInteger(lowest, 'options.lowest', 1, NumberMAX_SAFE_INTEGER);
      } else if (lowest < 1n || lowest > kMaxInt64) {
        throw new ERR_OUT_OF_RANGE(
          'options.lowest', `>= 1n && <= ${kMaxInt64}n`, lowest);
      }

      if (typeof highest !== 'bigint') {
        validateInteger(highest, 'options.highest', 1, NumberMAX_SAFE_INTEGER);
      } else if (highest < 1n || highest > kMaxInt64) {
        throw new ERR_OUT_OF_RANGE(
          'options.highest', `>= 1n && <= ${kMaxInt64}n`, highest);
      }

      const minimumHighest = 2n *
        (typeof lowest === 'bigint' ? lowest : BigInt(lowest));
      const highestBigInt = typeof highest === 'bigint' ?
        highest : BigInt(highest);
      if (highestBigInt < minimumHighest) {
        throw new ERR_OUT_OF_RANGE(
          'options.highest', `>= 2 * options.lowest (${minimumHighest}n)`, highest);
      }
      validateInteger(figures, 'options.figures', 1, 5);
    }

    function createHistogram(options = kEmptyObject) {
      validateObject(options, 'options');
      const {
        lowest = 1,
        highest = NumberMAX_SAFE_INTEGER,
        figures = 3,
        halfLife = 0,
        threshold = 0,
      } = options;
      validateHistogramOptions(lowest, highest, figures);
      validateNumber(halfLife, 'options.halfLife');
      if (halfLife < 0)
        throw new ERR_OUT_OF_RANGE('options.halfLife', '>= 0', halfLife);
      validateNumber(threshold, 'options.threshold');
      if (threshold < 0)
        throw new ERR_OUT_OF_RANGE('options.threshold', '>= 0', threshold);
      return createRecordableHistogram(
        new _Histogram(lowest, highest, figures, halfLife, threshold));
    }

    function createSlidingWindowHistogram(options) {
      validateObject(options, 'options');
      const {
        chunks,
        chunkDuration,
        recordsPerChunk,
        lowest = 1,
        highest = NumberMAX_SAFE_INTEGER,
        figures = 3,
      } = options;

      validateInteger(
        chunks, 'options.chunks', 1, kMaxSlidingWindowHistogramChunks);
      validateHistogramOptions(lowest, highest, figures);

      const timeBased = chunkDuration !== undefined;
      if (timeBased === (recordsPerChunk !== undefined)) {
        throw new ERR_INVALID_ARG_VALUE(
          'options', options,
          'must specify exactly one of "chunkDuration" or "recordsPerChunk"');
      }

      let rotateAt;
      if (timeBased) {
        validateInteger(
          chunkDuration, 'options.chunkDuration', 1, kMaxChunkDuration);
        rotateAt = BigInt(chunkDuration) * 1_000_000n;
      } else {
        validateInteger(
          recordsPerChunk, 'options.recordsPerChunk', 1, NumberMAX_SAFE_INTEGER);
        rotateAt = BigInt(recordsPerChunk);
      }

      const histogram = new SlidingWindowHistogram(kSkipThrow);
      markTransferMode(histogram, false, false);
      histogram[kSlidingWindowHandle] = new _SlidingWindowHistogram(
        lowest, highest, figures, chunks, timeBased, rotateAt);
      return histogram;
    }

    function importHistogram(data) {
      if (!isUint8Array(data))
        throw new ERR_INVALID_ARG_TYPE('data', 'Uint8Array', data);
      return createRecordableHistogram(_Histogram.import(data));
    }

    module.exports = {
      Histogram,
      RecordableHistogram,
      SlidingWindowHistogram,
      ClonedHistogram,
      ClonedRecordableHistogram,
      isHistogram,
      kDestroy,
      kHandle,
      kMaxInt64,
      kSkipThrow,
      createHistogram,
      createSlidingWindowHistogram,
      importHistogram,
      validateHistogramOptions,
    };
  },
});

module.exports = load("perf_hooks");

const observe = load("internal/perf/observe");
const { markResourceTiming } = load("internal/perf/resource_timing");
for (const args of internal.fetches.splice(0)) markResourceTiming(...args);
// for the modules that loaded before this one
internal.observing = {
  ...observe,
  fetched: markResourceTiming,
  // what c++ tells of in node
  notify(name, type, start, duration, details) {
    if (observe.hasObserver(type)) notify(name, type, start, duration, details);
  },
};
