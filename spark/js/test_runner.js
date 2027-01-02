"use strict";

// node's test runner: lib/test.js, lib/test/reporters.js and lib/internal/test_runner

const internal = require("spark:internal");
const loop = require("spark:loop");
const { AsyncLocalStorage, AsyncResource } = require("node:async_hooks");
const process = require("node:process");
require("node:module");

const { codes } = internal.find("internal/errors");

// node finds the test that some code belongs to by following async hooks. Here
// the async context holds it
const running = new AsyncLocalStorage();

class TestResource extends AsyncResource {
  runInAsyncScope(fn, thisArg, ...args) {
    return super.runInAsyncScope(() =>
      running.run(this, () => Reflect.apply(fn, thisArg, args)));
  }
}

const load = internal.port(require, {
  "test": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ObjectAssign,
      ObjectDefineProperty,
    } = primordials;

    const { test, suite, before, after, beforeEach, afterEach, getTestContext } = require('internal/test_runner/harness');
    const { run } = require('internal/test_runner/runner');

    module.exports = test;
    ObjectAssign(module.exports, {
      after,
      afterEach,
      before,
      beforeEach,
      describe: suite,
      getTestContext,
      it: test,
      run,
      suite,
      test,
    });

    let lazyMock;

    ObjectDefineProperty(module.exports, 'mock', {
      __proto__: null,
      configurable: true,
      enumerable: true,
      get() {
        if (lazyMock === undefined) {
          const { MockTracker } = require('internal/test_runner/mock/mock');

          lazyMock = new MockTracker();
        }

        return lazyMock;
      },
    });

    let lazySnapshot;

    ObjectDefineProperty(module.exports, 'snapshot', {
      __proto__: null,
      configurable: true,
      enumerable: true,
      get() {
        if (lazySnapshot === undefined) {
          const {
            setDefaultSnapshotSerializers,
            setResolveSnapshotPath,
          } = require('internal/test_runner/snapshot');

          lazySnapshot = {
            __proto__: null,
            setDefaultSnapshotSerializers,
            setResolveSnapshotPath,
          };
        }

        return lazySnapshot;
      },
    });

    let lazyAssert;

    ObjectDefineProperty(module.exports, 'assert', {
      __proto__: null,
      configurable: true,
      enumerable: true,
      get() {
        if (lazyAssert === undefined) {
          const { register } = require('internal/test_runner/assert');
          lazyAssert = { __proto__: null, register };
        }

        return lazyAssert;
      },
    });
  },

  "test/reporters": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ObjectDefineProperties,
      ReflectConstruct,
    } = primordials;

    let dot;
    let junit;
    let specFn;
    let tap;
    let lcovFn;

    ObjectDefineProperties(module.exports, {
      __proto__: null,
      dot: {
        __proto__: null,
        configurable: true,
        enumerable: true,
        get() {
          dot ??= require('internal/test_runner/reporter/dot');
          return dot;
        },
      },
      junit: {
        __proto__: null,
        configurable: true,
        enumerable: true,
        get() {
          junit ??= require('internal/test_runner/reporter/junit');
          return junit;
        },
      },
      spec: {
        __proto__: null,
        configurable: true,
        enumerable: true,
        value: function spec() {
          specFn ??= require('internal/test_runner/reporter/spec');
          return ReflectConstruct(specFn, arguments);
        },
      },
      tap: {
        __proto__: null,
        configurable: true,
        enumerable: true,
        get() {
          tap ??= require('internal/test_runner/reporter/tap');
          return tap;
        },
      },
      lcov: {
        __proto__: null,
        configurable: true,
        enumerable: true,
        value: function lcov() {
          lcovFn ??= require('internal/test_runner/reporter/lcov');
          return ReflectConstruct(lcovFn, arguments);
        },
      },
    });
  },

  "internal/test_runner/assert": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';
    const {
      SafeMap,
    } = primordials;
    const {
      validateFunction,
      validateString,
    } = require('internal/validators');
    const assert = require('assert');
    const methodsToCopy = [
      'deepEqual',
      'deepStrictEqual',
      'doesNotMatch',
      'doesNotReject',
      'doesNotThrow',
      'equal',
      'fail',
      'ifError',
      'match',
      'notDeepEqual',
      'notDeepStrictEqual',
      'notEqual',
      'notStrictEqual',
      'partialDeepStrictEqual',
      'rejects',
      'strictEqual',
      'throws',
    ];
    let assertMap;

    function getAssertionMap() {
      if (assertMap === undefined) {
        assertMap = new SafeMap();

        for (let i = 0; i < methodsToCopy.length; i++) {
          assertMap.set(methodsToCopy[i], assert[methodsToCopy[i]]);
        }
      }

      return assertMap;
    }

    function register(name, fn) {
      validateString(name, 'name');
      validateFunction(fn, 'fn');
      const map = getAssertionMap();
      map.set(name, fn);
    }

    module.exports = { getAssertionMap, register };
  },

  "internal/test_runner/harness": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';
    const {
      ArrayPrototypeForEach,
      ArrayPrototypePush,
      FunctionPrototypeBind,
      Promise,
      PromiseResolve,
      PromiseWithResolvers,
      SafeMap,
      SafePromiseAllReturnVoid,
    } = primordials;
    const { getCallerLocation } = internalBinding('util');
    const { running } = require('internal/test_runner/running');
    const { relative } = require('path');
    const {
      codes: {
        ERR_TEST_FAILURE,
      },
    } = require('internal/errors');
    const { exitCodes: { kGenericUserError } } = internalBinding('errors');
    const { kCancelledByParent, Test, Suite } = require('internal/test_runner/test');
    const {
      parseCommandLine,
      reporterScope,
      shouldColorizeTestFiles,
      setupGlobalSetupTeardownFunctions,
      parsePreviousRuns,
    } = require('internal/test_runner/utils');
    const { PassThrough, compose } = require('stream');
    const { reportReruns } = require('internal/test_runner/reporter/rerun');
    const { queueMicrotask } = require('internal/process/task_queues');
    const { TIMEOUT_MAX } = require('internal/timers');
    const { clearInterval, setImmediate, setInterval } = require('timers');
    const { bigint: hrtime } = process.hrtime;
    let globalRoot;
    let globalSetupExecuted = false;

    function createTestTree(rootTestOptions, globalOptions) {
      const buildPhaseDeferred = PromiseWithResolvers();
      const isFilteringByName = globalOptions.testNamePatterns ||
        globalOptions.testSkipPatterns;
      const isFilteringByOnly = (globalOptions.isolation === 'process' || process.env.NODE_TEST_CONTEXT) ?
        globalOptions.only : true;
      const isFilteringByTags = globalOptions.testTagFilters != null;
      const harness = {
        __proto__: null,
        buildPromise: buildPhaseDeferred.promise,
        buildSuites: [],
        isWaitingForBuildPhase: false,
        watching: false,
        config: globalOptions,
        coverage: null,
        resetCounters() {
          harness.counters = {
            __proto__: null,
            tests: 0,
            failed: 0,
            passed: 0,
            cancelled: 0,
            skipped: 0,
            todo: 0,
            topLevel: 0,
            suites: 0,
          };
        },
        success: true,
        counters: null,
        shouldColorizeTestFiles: shouldColorizeTestFiles(globalOptions.destinations),
        teardown: null,
        snapshotManager: null,
        previousRuns: null,
        isFilteringByName,
        isFilteringByOnly,
        isFilteringByTags,
        async runBootstrap() {
          if (globalSetupExecuted) {
            return PromiseResolve();
          }
          globalSetupExecuted = true;
          const globalSetupFunctions = await setupGlobalSetupTeardownFunctions(
            globalOptions.globalSetupPath,
            globalOptions.cwd,
          );
          harness.globalTeardownFunction = globalSetupFunctions.globalTeardownFunction;
          if (typeof globalSetupFunctions.globalSetupFunction === 'function') {
            return globalSetupFunctions.globalSetupFunction();
          }
          return PromiseResolve();
        },
        async waitForBuildPhase() {
          if (harness.buildSuites.length > 0) {
            await SafePromiseAllReturnVoid(harness.buildSuites);
          }

          buildPhaseDeferred.resolve();
        },
      };

      harness.resetCounters();
      harness.bootstrapPromise = harness.runBootstrap();
      globalRoot = new Test({
        __proto__: null,
        ...rootTestOptions,
        harness,
        name: '<root>',
      });
      setupProcessState(globalRoot, globalOptions, harness);
      globalRoot.startTime = hrtime();
      return globalRoot;
    }

    function createProcessEventHandler(eventName, rootTest) {
      return (err) => {
        if (rootTest.harness.bootstrapPromise) {

          throw err;
        }

        const test = running.getStore();

        if (test === reporterScope) {
          throw err;
        }

        if (!test || test.finished || test.hookType) {

          let msg;

          if (test) {
            const name = test.hookType ? `Test hook "${test.hookType}"` : `Test "${test.name}"`;
            let locInfo = '';
            if (test.loc) {
              const relPath = relative(rootTest.config.cwd, test.loc.file);
              locInfo = ` at ${relPath}:${test.loc.line}:${test.loc.column}`;
            }

            msg = `Error: ${name}${locInfo} generated asynchronous ` +
              'activity after the test ended. This activity created the error ' +
              `"${err}" and would have caused the test to fail, but instead ` +
              `triggered an ${eventName} event.`;
          } else {
            msg = 'Error: A resource generated asynchronous activity after ' +
              `the test ended. This activity created the error "${err}" which ` +
              `triggered an ${eventName} event, caught by the test runner.`;
          }

          rootTest.diagnostic(msg);
          rootTest.harness.success = false;
          process.exitCode = kGenericUserError;
          return;
        }

        test.fail(new ERR_TEST_FAILURE(err, eventName));
        test.abortController.abort();
      };
    }

    function configureCoverage(rootTest, globalOptions) {
      if (!globalOptions.coverage) {
        return null;
      }

      const { setupCoverage } = require('internal/test_runner/coverage');

      try {
        return setupCoverage(globalOptions);
      } catch (err) {
        const msg = `Warning: Code coverage could not be enabled. ${err}`;

        rootTest.diagnostic(msg);
        rootTest.harness.success = false;
        process.exitCode = kGenericUserError;
      }
    }

    function collectCoverage(rootTest, coverage) {
      if (!coverage) {
        return null;
      }

      let summary = null;

      try {
        summary = coverage.summary();
      } catch (err) {
        rootTest.diagnostic(`Warning: Could not report code coverage. ${err}`);
        rootTest.harness.success = false;
        process.exitCode = kGenericUserError;
      }

      try {
        coverage.cleanup();
      } catch (err) {
        rootTest.diagnostic(`Warning: Could not clean up code coverage. ${err}`);
        rootTest.harness.success = false;
        process.exitCode = kGenericUserError;
      }

      return summary;
    }

    function setupFailureStateFile(rootTest, globalOptions) {
      if (!globalOptions.rerunFailuresFilePath) {
        return;
      }
      rootTest.harness.previousRuns = parsePreviousRuns(globalOptions.rerunFailuresFilePath);
      if (rootTest.harness.previousRuns === null) {
        rootTest.diagnostic(`Warning: The rerun failures file at ` +
          `${globalOptions.rerunFailuresFilePath} is not a valid rerun file. ` +
          'The test runner will not be able to rerun failed tests.');
        rootTest.harness.success = false;
        process.exitCode = kGenericUserError;
        return;
      }
      if (!process.env.NODE_TEST_CONTEXT) {
        const reporter = reportReruns(rootTest.harness.previousRuns, globalOptions);
        compose(rootTest.reporter, reporter).pipe(new PassThrough());
      }
    }

    function setupProcessState(root, globalOptions) {
      const exceptionHandler =
        createProcessEventHandler('uncaughtException', root);
      const rejectionHandler =
        createProcessEventHandler('unhandledRejection', root);
      const coverage = configureCoverage(root, globalOptions);

      setupFailureStateFile(root, globalOptions);

      const exitHandler = async (kill) => {
        if (root.subtests.length === 0 && (root.hooks.before.length > 0 || root.hooks.after.length > 0)) {

          await root.run();
        }

        if (kill !== true && root.subtestsPromise !== null) {

          const keepAlive = setInterval(() => {}, TIMEOUT_MAX);
          await root.subtestsPromise.promise;
          clearInterval(keepAlive);
        }

        root.postRun(new ERR_TEST_FAILURE(
          'Promise resolution is still pending but the event loop has already resolved',
          kCancelledByParent));

        if (root.harness.globalTeardownFunction) {
          await root.harness.globalTeardownFunction();
          root.harness.globalTeardownFunction = null;
        }

        process.removeListener('uncaughtException', exceptionHandler);
        process.removeListener('unhandledRejection', rejectionHandler);
        process.removeListener('beforeExit', exitHandler);
        if (globalOptions.isTestRunner) {
          process.removeListener('SIGINT', terminationHandler);
          process.removeListener('SIGTERM', terminationHandler);
        }
      };

      const findRunningTests = (test, running = []) => {
        if (test.startTime !== null && !test.finished) {
          for (let i = 0; i < test.subtests.length; i++) {
            findRunningTests(test.subtests[i], running);
          }

          if (test.activeSubtests === 0 && test.name !== '<root>') {
            ArrayPrototypePush(running, {
              __proto__: null,
              name: test.name,
              nesting: test.nesting,
              file: test.loc?.file,
              line: test.loc?.line,
              column: test.loc?.column,
            });
          }
        }
        return running;
      };

      const terminationHandler = async () => {
        const runningTests = findRunningTests(root);
        if (runningTests.length > 0) {
          root.reporter.interrupted(runningTests);

          await new Promise((resolve) => setImmediate(resolve));
        }
        await exitHandler(true);
        process.exit();
      };

      process.on('uncaughtException', exceptionHandler);
      process.on('unhandledRejection', rejectionHandler);
      process.on('beforeExit', exitHandler);

      if (globalOptions.isTestRunner) {
        process.on('SIGINT', terminationHandler);
        process.on('SIGTERM', terminationHandler);
      }

      root.harness.coverage = FunctionPrototypeBind(collectCoverage, null, root, coverage);
      root.harness.teardown = exitHandler;
    }

    function lazyBootstrapRoot() {
      if (!globalRoot) {

        const entryFile = process.argv?.[1];
        const rootTestOptions = {
          __proto__: null,
          entryFile,
          loc: entryFile ? [1, 1, entryFile] : undefined,
        };
        const globalOptions = parseCommandLine();
        globalOptions.cwd = process.cwd();
        createTestTree(rootTestOptions, globalOptions);
        globalRoot.reporter.on('test:summary', (data) => {
          if (!data.success) {
            process.exitCode = kGenericUserError;
          }
        });
        globalRoot.harness.bootstrapPromise = SafePromiseAllReturnVoid([
          globalRoot.harness.bootstrapPromise,
          globalOptions.setup(globalRoot.reporter),
        ]);
      }
      return globalRoot;
    }

    async function startSubtestAfterBootstrap(subtest) {
      if (subtest.root.harness.buildPromise) {
        if (subtest.root.harness.bootstrapPromise) {
          await subtest.root.harness.bootstrapPromise;
          subtest.root.harness.bootstrapPromise = null;
        }

        if (subtest.buildSuite) {
          ArrayPrototypePush(subtest.root.harness.buildSuites, subtest.buildSuite);
        }

        if (!subtest.root.harness.isWaitingForBuildPhase) {
          subtest.root.harness.isWaitingForBuildPhase = true;
          queueMicrotask(() => {
            subtest.root.harness.waitForBuildPhase();
          });
        }

        await subtest.root.harness.buildPromise;
        subtest.root.harness.buildPromise = null;
      }

      await subtest.start();
    }

    function runInParentContext(Factory) {
      function run(name, options, fn, overrides) {
        const parent = running.getStore() || lazyBootstrapRoot();
        const subtest = parent.createSubtest(Factory, name, options, fn, overrides);
        if (parent instanceof Suite) {
          return PromiseResolve();
        }

        return startSubtestAfterBootstrap(subtest);
      }

      const test = (name, options, fn) => {
        const overrides = {
          __proto__: null,
          loc: getCallerLocation(),
        };

        return run(name, options, fn, overrides);
      };
      ArrayPrototypeForEach(['expectFailure', 'skip', 'todo', 'only'], (keyword) => {
        test[keyword] = (name, options, fn) => {
          const overrides = {
            __proto__: null,
            [keyword]: true,
            loc: getCallerLocation(),
          };

          return run(name, options, fn, overrides);
        };
      });
      return test;
    }

    function hook(hook) {
      return (fn, options) => {
        const parent = running.getStore() || lazyBootstrapRoot();
        parent.createHook(hook, fn, {
          __proto__: null,
          ...options,
          parent,
          hookType: hook,
          loc: getCallerLocation(),
        });
      };
    }

    function getTestContext() {
      const test = running.getStore();

      if (test === undefined || test === reporterScope) {
        return undefined;
      }
      return test.getCtx();
    }

    module.exports = {
      createTestTree,
      getTestContext,
      test: runInParentContext(Test),
      suite: runInParentContext(Suite),
      before: hook('before'),
      after: hook('after'),
      beforeEach: hook('beforeEach'),
      afterEach: hook('afterEach'),
      startSubtestAfterBootstrap,
    };
  },

  "internal/test_runner/runner": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayIsArray,
      ArrayPrototypeEvery,
      ArrayPrototypeFilter,
      ArrayPrototypeFind,
      ArrayPrototypeForEach,
      ArrayPrototypeIncludes,
      ArrayPrototypeJoin,
      ArrayPrototypeMap,
      ArrayPrototypePush,
      ArrayPrototypePushApply,
      ArrayPrototypeShift,
      ArrayPrototypeSlice,
      ArrayPrototypeSome,
      ArrayPrototypeSort,
      ObjectAssign,
      PromisePrototypeThen,
      PromiseWithResolvers,
      RegExpPrototypeSymbolReplace,
      SafeMap,
      SafePromiseAll,
      SafePromiseAllReturnVoid,
      SafePromiseAllSettledReturnVoid,
      SafeSet,
      String,
      StringFromCharCode,
      StringPrototypeIndexOf,
      StringPrototypeSlice,
      StringPrototypeStartsWith,
      Symbol,
      TypedArrayPrototypeGetLength,
      TypedArrayPrototypeSubarray,
    } = primordials;

    const { spawn } = require('child_process');
    const { statSync } = require('fs');
    const { finished } = require('internal/streams/end-of-stream');
    const { resolve, sep, isAbsolute } = require('path');
    const { DefaultDeserializer, DefaultSerializer } = require('v8');
    const { getOptionValue, getOptionsAsFlagsFromBinding } = require('internal/options');
    const { Interface } = require('internal/readline/interface');
    const { deserializeError } = require('internal/error_serdes');
    const { Buffer } = require('buffer');
    const { FilesWatcher } = require('internal/watch_mode/files_watcher');
    const console = require('internal/console/global');
    const {
      codes: {
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_ARG_VALUE,
        ERR_TEST_FAILURE,
      },
    } = require('internal/errors');
    const esmLoader = require('internal/modules/esm/loader');
    const {
      validateArray,
      validateBoolean,
      validateFunction,
      validateObject,
      validateOneOf,
      validateInteger,
      validateUint32,
      validateString,
      validateStringArray,
    } = require('internal/validators');
    const { getInspectPort, isUsingInspector, isInspectorMessage } = require('internal/util/inspector');
    const { isRegExp } = require('internal/util/types');
    const { pathToFileURL } = require('internal/url');
    const {
      emitExperimentalWarning,
      kEmptyObject,
    } = require('internal/util');
    const { kEmitMessage } = require('internal/test_runner/tests_stream');
    const {
      createTestTree,
      startSubtestAfterBootstrap,
    } = require('internal/test_runner/harness');
    const {
      kAborted,
      kCancelledByParent,
      kSubtestsFailed,
      kTestCodeFailure,
      kTestTimeoutFailure,
      Test,
    } = require('internal/test_runner/test');
    const {
      createRandomSeed,
      convertStringToRegExp,
      countCompletedTest,
      kDefaultPattern,
      parseCommandLine,
    } = require('internal/test_runner/utils');
    const {
      parseTagFilterExpression,
    } = require('internal/test_runner/tag_filter');
    const { Glob } = require('internal/fs/glob');
    const { once } = require('events');
    const { validatePath } = require('internal/fs/utils');
    const { loadPreloadModules } = require('internal/process/pre_execution');
    const {
      triggerUncaughtException,
      exitCodes: { kGenericUserError },
    } = internalBinding('errors');
    let debug = require('internal/util/debuglog').debuglog('test_runner', (fn) => {
      debug = fn;
    });

    const kIsolatedProcessName = Symbol('kIsolatedProcessName');
    const kFilterArgs = [
      '--test',
      '--experimental-test-coverage',
      '--test-randomize',
      '--watch',
      '--experimental-default-config-file',
    ];
    const kFilterArgValues = [
      '--experimental-test-tag-filter',
      '--test-reporter',
      '--test-reporter-destination',
      '--test-random-seed',
      '--experimental-config-file',
    ];
    const kDiagnosticsFilterArgs = ['tests', 'suites', 'pass', 'fail', 'cancelled', 'skipped', 'todo', 'duration_ms'];

    const kCanceledTests = new SafeSet()
      .add(kCancelledByParent).add(kAborted).add(kTestTimeoutFailure);

    const kExecutionOrderedEvents = new SafeSet()
      .add('test:enqueue').add('test:dequeue').add('test:complete').add('test:log');

    let kResistStopPropagation;

    class WorkerIdPool {
      #acquiredIds = new SafeSet();

      acquire() {
        let id = 1;

        while (this.#acquiredIds.has(id)) {
          id++;
        }

        this.#acquiredIds.add(id);
        return id;
      }

      release(id) {
        this.#acquiredIds.delete(id);
      }
    }

    function createTestFileList(patterns, cwd) {
      const hasUserSuppliedPattern = patterns != null;
      if (!patterns || patterns.length === 0) {
        patterns = [kDefaultPattern];
      } else {
        patterns = ArrayPrototypeMap(patterns, (pattern) => {

          const resolved = isAbsolute(pattern) ? pattern : resolve(cwd, pattern);
          try {
            if (statSync(resolved).isDirectory()) {
              return `${RegExpPrototypeSymbolReplace(/[\\/]+$/, pattern, '')}/${kDefaultPattern}`;
            }
          } catch {

          }
          return pattern;
        });
      }
      const glob = new Glob(patterns, {
        __proto__: null,
        cwd,
        exclude: (name) => name === 'node_modules',
      });
      const results = glob.globSync();

      if (hasUserSuppliedPattern && results.length === 0 && ArrayPrototypeEvery(glob.matchers, (m) => !m.hasMagic())) {
        console.error(`Could not find '${ArrayPrototypeJoin(patterns, ', ')}'`);
        process.exit(kGenericUserError);
      }

      return ArrayPrototypeSort(results);
    }

    function filterExecArgv(arg, i, arr) {
      return !ArrayPrototypeIncludes(kFilterArgs, arg) &&
      !ArrayPrototypeSome(kFilterArgValues, (p) => {
        return arg === p ||
          StringPrototypeStartsWith(arg, `${p}=`) ||
          (p !== '--experimental-config-file' && i > 0 && arr[i - 1] === p);
      });
    }

    function getRunArgs(path, { forceExit,
                                inspectPort,
                                testNamePatterns,
                                testSkipPatterns,
                                testTagFilterExpressions,
                                only,
                                hasFiles,
                                testFiles,
                                globPatterns,
                                argv: suppliedArgs,
                                execArgv,
                                rerunFailuresFilePath,
                                randomize,
                                randomSeed,
                                root: { timeout },
                                cwd }) {
      const processNodeOptions = getOptionsAsFlagsFromBinding();
      const runArgs = ArrayPrototypeFilter(processNodeOptions, filterExecArgv);

      const nodeOptionsSet = new SafeSet(processNodeOptions);
      const unknownProcessExecArgv = ArrayPrototypeFilter(
        process.execArgv,
        (arg, i, arr) => !nodeOptionsSet.has(arg) && filterExecArgv(arg, i, arr),
      );
      ArrayPrototypePushApply(runArgs, unknownProcessExecArgv);

      if (forceExit === true) {
        ArrayPrototypePush(runArgs, '--test-force-exit');
      }
      if (isUsingInspector()) {
        ArrayPrototypePush(runArgs, `--inspect-port=${getInspectPort(inspectPort)}`);
      }
      if (testNamePatterns != null) {
        ArrayPrototypeForEach(testNamePatterns, (pattern) => ArrayPrototypePush(runArgs, `--test-name-pattern=${pattern}`));
      }
      if (testSkipPatterns != null) {
        ArrayPrototypeForEach(testSkipPatterns, (pattern) => ArrayPrototypePush(runArgs, `--test-skip-pattern=${pattern}`));
      }
      if (testTagFilterExpressions != null) {
        ArrayPrototypeForEach(testTagFilterExpressions, (expr) => ArrayPrototypePush(runArgs, `--experimental-test-tag-filter=${expr}`));
      }
      if (only === true) {
        ArrayPrototypePush(runArgs, '--test-only');
      }
      if (timeout != null) {
        ArrayPrototypePush(runArgs, `--test-timeout=${timeout}`);
      }
      if (rerunFailuresFilePath) {
        ArrayPrototypePush(runArgs, `--test-rerun-failures=${rerunFailuresFilePath}`);
      }
      if (randomize) {
        ArrayPrototypePush(runArgs, '--test-randomize');
      }
      if (randomSeed != null) {
        ArrayPrototypePush(runArgs, `--test-random-seed=${randomSeed}`);
      }

      ArrayPrototypePushApply(runArgs, execArgv);

      if (path === kIsolatedProcessName) {
        ArrayPrototypePush(runArgs, '--test');
        ArrayPrototypePush(runArgs, '--test-isolation=none');
        ArrayPrototypePushApply(runArgs, hasFiles ? testFiles : globPatterns ?? []);
      } else {
        ArrayPrototypePush(runArgs, path);
      }

      ArrayPrototypePushApply(runArgs, suppliedArgs);

      return runArgs;
    }

    const serializer = new DefaultSerializer();
    serializer.writeHeader();
    const v8Header = serializer.releaseBuffer();
    const kV8HeaderLength = TypedArrayPrototypeGetLength(v8Header);
    const kSerializedSizeHeader = 4 + kV8HeaderLength;

    class FileTest extends Test {

      #reportBuffer = [];
      #rawBuffer = [];
      #rawBufferSize = 0;
      #reportedChildren = 0;
      #pendingPartialV8Header = false;
      failedSubtests = false;

      constructor(options) {
        super(options);
        this.loc ??= {
          __proto__: null,
          line: 1,
          column: 1,
          file: resolve(this.name),
        };
        this.timeout = null;
      }

      willBeFilteredByTags() {

        return false;
      }

      #skipReporting() {
        return this.#reportedChildren > 0 && (!this.error || this.error.failureType === kSubtestsFailed);
      }
      #checkNestedComment(comment) {
        const firstSpaceIndex = StringPrototypeIndexOf(comment, ' ');
        if (firstSpaceIndex === -1) return false;
        const secondSpaceIndex = StringPrototypeIndexOf(comment, ' ', firstSpaceIndex + 1);
        return secondSpaceIndex === -1 &&
              ArrayPrototypeIncludes(kDiagnosticsFilterArgs, StringPrototypeSlice(comment, 0, firstSpaceIndex));
      }
      #handleReportItem(item) {

        if (this.name !== '') {
          item.data.entryFile = this.loc.file;
        }
        const isTopLevel = item.data.nesting === 0;
        if (isTopLevel) {
          if (item.type === 'test:plan' && this.#skipReporting()) {
            return;
          }
          if (item.type === 'test:diagnostic' && this.#checkNestedComment(item.data.message)) {
            return;
          }
        }
        if (item.data.details?.error) {
          item.data.details.error = deserializeError(item.data.details.error);
        }
        if (item.type === 'test:pass' || item.type === 'test:fail') {
          item.data.testNumber = isTopLevel ? (this.root.harness.counters.topLevel + 1) : item.data.testNumber;
          countCompletedTest({
            __proto__: null,
            name: item.data.name,
            finished: true,
            skipped: item.data.skip !== undefined,
            isTodo: item.data.todo !== undefined,
            passed: item.type === 'test:pass',
            cancelled: kCanceledTests.has(item.data.details?.error?.failureType),
            nesting: item.data.nesting,
            reportedType: item.data.details?.type,
          }, this.root.harness);
        }
        this.reporter[kEmitMessage](item.type, item.data);
      }
      #accumulateReportItem(item) {
        if (item.type !== 'test:pass' && item.type !== 'test:fail') {
          return;
        }
        this.#reportedChildren++;
        if (item.data.nesting === 0 && item.type === 'test:fail') {
          this.failedSubtests = true;
        }
      }
      #drainReportBuffer() {
        if (this.#reportBuffer.length > 0) {
          ArrayPrototypeForEach(this.#reportBuffer, (ast) => this.#handleReportItem(ast));
          this.#reportBuffer = [];
        }
      }
      addToReport(item) {
        if (kExecutionOrderedEvents.has(item.type)) {
          this.#handleReportItem(item);
          return;
        }
        this.#accumulateReportItem(item);
        if (!this.isClearToSend()) {
          ArrayPrototypePush(this.#reportBuffer, item);
          return;
        }
        this.#drainReportBuffer();
        this.#handleReportItem(item);
      }
      reportStarted() {}
      drain() {
        this.#drainRawBuffer();
        this.#drainReportBuffer();
      }
      report() {
        this.drain();
        const skipReporting = this.#skipReporting();
        if (!skipReporting) {
          super.reportStarted();
          super.report();
        }
      }
      parseMessage(readData) {
        let dataLength = TypedArrayPrototypeGetLength(readData);
        if (this.#pendingPartialV8Header) {
          readData = Buffer.concat([TypedArrayPrototypeSubarray(v8Header, 0, 1), readData]);
          dataLength = TypedArrayPrototypeGetLength(readData);
          this.#pendingPartialV8Header = false;
        }

        if (dataLength === 0) return;
        const partialV8Header = readData[dataLength - 1] === v8Header[0];

        if (partialV8Header) {

          readData = TypedArrayPrototypeSubarray(readData, 0, dataLength - 1);
          dataLength--;
        }

        if (dataLength > 0) {
          if (this.#rawBuffer[0] && TypedArrayPrototypeGetLength(this.#rawBuffer[0]) < kSerializedSizeHeader) {
            this.#rawBuffer[0] = Buffer.concat([this.#rawBuffer[0], readData]);
          } else {
            ArrayPrototypePush(this.#rawBuffer, readData);
          }
          this.#rawBufferSize += dataLength;
          this.#processRawBuffer();
        }

        if (partialV8Header) {
          this.#pendingPartialV8Header = true;
        }
      }
      #drainRawBuffer() {
        if (this.#pendingPartialV8Header) {
          ArrayPrototypePush(this.#rawBuffer, TypedArrayPrototypeSubarray(v8Header, 0, 1));
          this.#rawBufferSize++;
          this.#pendingPartialV8Header = false;
        }

        while (this.#rawBuffer.length > 0) {
          const prevBufferLength = this.#rawBuffer.length;
          const prevBufferSize = this.#rawBufferSize;
          this.#processRawBuffer();

          if (this.#rawBuffer.length === prevBufferLength &&
              this.#rawBufferSize === prevBufferSize) {
            const bufferHead = this.#rawBuffer[0];
            this.addToReport({
              __proto__: null,
              type: 'test:stdout',
              data: {
                __proto__: null,
                file: this.name,
                message: StringFromCharCode(bufferHead[0]),
              },
            });

            if (TypedArrayPrototypeGetLength(bufferHead) === 1) {
              ArrayPrototypeShift(this.#rawBuffer);
            } else {
              this.#rawBuffer[0] = TypedArrayPrototypeSubarray(bufferHead, 1);
            }
            this.#rawBufferSize--;
          }
        }
      }
      #processRawBuffer() {

        while (this.#rawBuffer.length > 0) {
          const bufferHead = this.#rawBuffer[0];
          const headerIndex = bufferHead.indexOf(v8Header);

          if (headerIndex !== 0) {
            const nonSerialized = headerIndex === -1 ?
              bufferHead : TypedArrayPrototypeSubarray(bufferHead, 0, headerIndex);
            this.addToReport({
              __proto__: null,
              type: 'test:stdout',
              data: { __proto__: null, file: this.name, message: nonSerialized.toString('utf-8') },
            });
            this.#rawBufferSize -= TypedArrayPrototypeGetLength(nonSerialized);
            if (headerIndex === -1) {
              ArrayPrototypeShift(this.#rawBuffer);
            } else {
              this.#rawBuffer[0] = TypedArrayPrototypeSubarray(bufferHead, headerIndex);
            }
            continue;
          }

          if (TypedArrayPrototypeGetLength(bufferHead) < kSerializedSizeHeader) {
            break;
          }

          const fullMessageSize = ((
            bufferHead[kV8HeaderLength] << 24 |
            bufferHead[kV8HeaderLength + 1] << 16 |
            bufferHead[kV8HeaderLength + 2] << 8 |
            bufferHead[kV8HeaderLength + 3]
          ) >>> 0) + kSerializedSizeHeader;
          if (this.#rawBufferSize < fullMessageSize) {
            break;
          }

          const concatenatedBuffer = this.#rawBuffer.length === 1 ?
            bufferHead : Buffer.concat(this.#rawBuffer, this.#rawBufferSize);

          if (fullMessageSize - kSerializedSizeHeader < kV8HeaderLength ||
              concatenatedBuffer.indexOf(v8Header, kSerializedSizeHeader) !== kSerializedSizeHeader) {
            this.addToReport({
              __proto__: null,
              type: 'test:stdout',
              data: { __proto__: null, file: this.name, message: StringFromCharCode(bufferHead[0]) },
            });
            if (TypedArrayPrototypeGetLength(bufferHead) === 1) {
              ArrayPrototypeShift(this.#rawBuffer);
            } else {
              this.#rawBuffer[0] = TypedArrayPrototypeSubarray(bufferHead, 1);
            }
            this.#rawBufferSize--;
            continue;
          }

          const deserializer = new DefaultDeserializer(
            TypedArrayPrototypeSubarray(concatenatedBuffer, kSerializedSizeHeader, fullMessageSize),
          );
          deserializer.readHeader();
          const item = deserializer.readValue();

          const remaining = TypedArrayPrototypeSubarray(concatenatedBuffer, fullMessageSize);
          this.#rawBufferSize = TypedArrayPrototypeGetLength(remaining);
          this.#rawBuffer = this.#rawBufferSize !== 0 ? [remaining] : [];

          this.addToReport(item);
        }
      }
    }

    function runTestFile(path, filesWatcher, opts) {
      const watchMode = filesWatcher != null;
      const testPath = path === kIsolatedProcessName ? '' : path;
      const testOpts = { __proto__: null, signal: opts.signal };
      const subtest = opts.root.createSubtest(FileTest, testPath, testOpts, async (t) => {
        const args = getRunArgs(path, opts);
        const stdio = ['pipe', 'pipe', 'pipe'];
        const env = { __proto__: null, NODE_TEST_CONTEXT: 'child-v8', ...(opts.env || process.env) };

        let workerId;
        if (opts.workerIdPool) {
          workerId = opts.workerIdPool.acquire();
          env.NODE_TEST_WORKER_ID = String(workerId);
          debug('Assigned worker ID %d to test file: %s', workerId, path);
        }

        try {
          if (watchMode) {
            stdio.push('ipc');
            env.WATCH_REPORT_DEPENDENCIES = '1';
          }
          if (opts.root.harness.shouldColorizeTestFiles) {
            env.FORCE_COLOR = '1';
          }

          const child = spawn(
            process.execPath, args,
            {
              __proto__: null,
              signal: t.signal,
              encoding: 'utf8',
              env,
              stdio,
              cwd: opts.cwd,
            },
          );
          if (watchMode) {
            filesWatcher.runningProcesses.set(path, child);
            filesWatcher.watcher.watchChildProcessModules(child, path);
          }

          let err;

          child.on('error', (error) => {
            err = error;
          });

          child.stdout.on('data', (data) => {
            subtest.parseMessage(data);
          });

          const rl = new Interface({ __proto__: null, input: child.stderr });
          rl.on('line', (line) => {
            if (isInspectorMessage(line)) {
              process.stderr.write(line + '\n');
              return;
            }

            subtest.addToReport({
              __proto__: null,
              type: 'test:stderr',
              data: { __proto__: null, file: path, message: line + '\n' },
            });
          });

          const { 0: { 0: code, 1: signal } } = await SafePromiseAll([
            once(child, 'exit', { __proto__: null, signal: t.signal }),
            finished(child.stdout, { __proto__: null, signal: t.signal }),
          ]);

          rl.close();

          if (watchMode) {
            filesWatcher.runningProcesses.delete(path);
            filesWatcher.runningSubtests.delete(path);
            (async () => {
              try {
                await subTestEnded;
              } finally {
                if (filesWatcher.runningSubtests.size === 0) {
                  opts.root.reporter[kEmitMessage]('test:watch:drained');
                  opts.root.postRun();
                }
              }
            })();
          }

          if (code !== 0 || signal !== null) {
            if (!err) {
              const failureType = subtest.failedSubtests ? kSubtestsFailed : kTestCodeFailure;
              err = ObjectAssign(new ERR_TEST_FAILURE('test failed', failureType), {
                __proto__: null,
                exitCode: code,
                signal: signal,

                stack: undefined,
              });
            }

            throw err;
          }
        } finally {

          if (opts.workerIdPool && workerId !== undefined) {
            opts.workerIdPool.release(workerId);
            debug('Released worker ID %d from test file: %s', workerId, path);
          }
        }
      });
      const subTestEnded = subtest.start();
      return subTestEnded;
    }

    function watchFiles(testFiles, opts) {
      const runningProcesses = new SafeMap();
      const runningSubtests = new SafeMap();
      const watcherMode = opts.hasFiles ? 'filter' : 'all';
      const watcher = new FilesWatcher({ __proto__: null, debounce: 200, mode: watcherMode, signal: opts.signal });
      if (!opts.hasFiles) {
        watcher.watchPath(opts.cwd);
      }
      const filesWatcher = { __proto__: null, watcher, runningProcesses, runningSubtests };
      opts.root.harness.watching = true;

      async function restartTestFile(file) {
        const runningProcess = runningProcesses.get(file);
        if (runningProcess) {
          runningProcess.kill();
          await once(runningProcess, 'exit');
        }
        if (!runningSubtests.size) {

          opts.root.harness.counters.topLevel = 0;
        }

        await runningSubtests.get(file);
        runningSubtests.set(file, runTestFile(file, filesWatcher, opts));
      }

      const onChanged = ({ owners, eventType }) => {
        if (!opts.hasFiles && (eventType === 'rename' || eventType === 'change')) {
          const updatedTestFiles = createTestFileList(opts.globPatterns, opts.cwd);
          const newFileName = ArrayPrototypeFind(updatedTestFiles, (x) => !ArrayPrototypeIncludes(testFiles, x));
          const previousFileName = ArrayPrototypeFind(testFiles, (x) => !ArrayPrototypeIncludes(updatedTestFiles, x));

          testFiles = updatedTestFiles;

          if (newFileName) {
            owners = new SafeSet().add(newFileName);
            const resolveFileName = isAbsolute(newFileName) ? newFileName : resolve(opts.cwd, newFileName);
            watcher.filterFile(resolveFileName, owners);
          }

          if (!newFileName && previousFileName) {
            return;
          }
        }

        opts.root.clearExecutionTime();
        opts.root.reporter[kEmitMessage]('test:watch:restarted');

        if (opts.isolation === 'none') {
          PromisePrototypeThen(restartTestFile(kIsolatedProcessName), undefined, (error) => {
            triggerUncaughtException(error, true );
          });
        } else {
          watcher.unfilterFilesOwnedBy(owners);
          PromisePrototypeThen(SafePromiseAllReturnVoid(testFiles, async (file) => {
            if (!owners.has(file)) {
              return;
            }

            await restartTestFile(file);
          }, undefined, (error) => {
            triggerUncaughtException(error, true );
          }));
        }
      };

      watcher.on('changed', onChanged);

      const cleanup = () => {
        watcher.removeListener('changed', onChanged);
        opts.root.harness.watching = false;
        opts.root.postRun();
      };

      if (opts.signal) {
        kResistStopPropagation ??= require('internal/event_target').kResistStopPropagation;
        opts.signal.addEventListener(
          'abort',
          cleanup,
          { __proto__: null, once: true, [kResistStopPropagation]: true },
        );
      }

      filesWatcher.cleanup = cleanup;

      return filesWatcher;
    }

    function run(options = kEmptyObject) {
      validateObject(options, 'options');

      let {
        testNamePatterns,
        testSkipPatterns,
        testTagFilters,
        shard,
        coverageExcludeGlobs,
        coverageIncludeGlobs,
      } = options;
      const {
        concurrency,
        timeout,
        signal,
        files,
        forceExit,
        inspectPort,
        isolation = 'process',
        watch,
        setup,
        globalSetupPath,
        only,
        globPatterns,
        coverage = false,
        coverageIncludeAll = false,
        lineCoverage = 0,
        branchCoverage = 0,
        functionCoverage = 0,
        randomize: suppliedRandomize,
        randomSeed: suppliedRandomSeed,
        execArgv = [],
        argv = [],
        cwd = process.cwd(),
        rerunFailuresFilePath,
        env,
      } = options;

      if (files != null) {
        validateArray(files, 'options.files');
      }
      if (watch != null) {
        validateBoolean(watch, 'options.watch');
      }
      if (forceExit != null) {
        validateBoolean(forceExit, 'options.forceExit');

        if (forceExit && watch) {
          throw new ERR_INVALID_ARG_VALUE(
            'options.forceExit', watch, 'is not supported with watch mode',
          );
        }
      }
      if (only != null) {
        validateBoolean(only, 'options.only');
      }
      if (globPatterns != null) {
        validateArray(globPatterns, 'options.globPatterns');
      }
      if (suppliedRandomize != null) {
        validateBoolean(suppliedRandomize, 'options.randomize');
      }
      if (suppliedRandomSeed != null) {
        validateUint32(suppliedRandomSeed, 'options.randomSeed');
      }
      let randomize = suppliedRandomize;
      let randomSeed = suppliedRandomSeed;

      if (randomSeed != null) {
        randomize = true;
      }
      if (watch) {
        if (randomSeed != null) {
          throw new ERR_INVALID_ARG_VALUE(
            'options.randomSeed',
            randomSeed,
            'is not supported with watch mode',
          );
        }
        if (randomize) {
          throw new ERR_INVALID_ARG_VALUE(
            'options.randomize',
            randomize,
            'is not supported with watch mode',
          );
        }
      }
      if (rerunFailuresFilePath) {
        validatePath(rerunFailuresFilePath, 'options.rerunFailuresFilePath');

        if (randomSeed != null) {
          throw new ERR_INVALID_ARG_VALUE(
            'options.randomSeed',
            randomSeed,
            'is not supported with rerun failures mode',
          );
        }
        if (randomize) {
          throw new ERR_INVALID_ARG_VALUE(
            'options.randomize',
            randomize,
            'is not supported with rerun failures mode',
          );
        }
      }
      if (randomize) {
        randomSeed ??= createRandomSeed();
      }

      validateString(cwd, 'options.cwd');

      if (globPatterns?.length > 0 && files?.length > 0) {
        throw new ERR_INVALID_ARG_VALUE(
          'options.globPatterns', globPatterns, 'is not supported when specifying \'options.files\'',
        );
      }

      if (shard != null) {
        validateObject(shard, 'options.shard');

        shard = { __proto__: null, index: shard.index, total: shard.total };

        validateInteger(shard.total, 'options.shard.total', 1);
        validateInteger(shard.index, 'options.shard.index', 1, shard.total);

        if (watch) {
          throw new ERR_INVALID_ARG_VALUE('options.shard', watch, 'shards not supported with watch mode');
        }
      }
      if (setup != null) {
        validateFunction(setup, 'options.setup');
      }
      if (testNamePatterns != null) {
        if (!ArrayIsArray(testNamePatterns)) {
          testNamePatterns = [testNamePatterns];
        }

        testNamePatterns = ArrayPrototypeMap(testNamePatterns, (value, i) => {
          if (isRegExp(value)) {
            return value;
          }
          const name = `options.testNamePatterns[${i}]`;
          if (typeof value === 'string') {
            return convertStringToRegExp(value, name);
          }
          throw new ERR_INVALID_ARG_TYPE(name, ['string', 'RegExp'], value);
        });
      }
      if (testSkipPatterns != null) {
        if (!ArrayIsArray(testSkipPatterns)) {
          testSkipPatterns = [testSkipPatterns];
        }

        testSkipPatterns = ArrayPrototypeMap(testSkipPatterns, (value, i) => {
          if (isRegExp(value)) {
            return value;
          }
          const name = `options.testSkipPatterns[${i}]`;
          if (typeof value === 'string') {
            return convertStringToRegExp(value, name);
          }
          throw new ERR_INVALID_ARG_TYPE(name, ['string', 'RegExp'], value);
        });
      }

      let testTagFilterExpressions = null;
      if (testTagFilters != null) {
        if (!ArrayIsArray(testTagFilters)) {
          testTagFilters = [testTagFilters];
        }
        if (testTagFilters.length === 0) {
          testTagFilters = null;
        } else if (options.testTagFilterExpressions != null &&
                   typeof testTagFilters[0] !== 'string') {

        } else {
          emitExperimentalWarning('Test tags');
          testTagFilterExpressions = ArrayPrototypeSlice(testTagFilters);
          testTagFilters = ArrayPrototypeMap(testTagFilters, (value, i) => {
            const name = `options.testTagFilters[${i}]`;
            if (typeof value !== 'string') {
              throw new ERR_INVALID_ARG_TYPE(name, 'string', value);
            }
            return parseTagFilterExpression(value, name);
          });
        }
      }
      testTagFilterExpressions ??= options.testTagFilterExpressions;

      validateOneOf(isolation, 'options.isolation', ['process', 'none']);
      validateBoolean(coverage, 'options.coverage');
      validateBoolean(coverageIncludeAll, 'options.coverageIncludeAll');
      if (coverageExcludeGlobs != null) {
        if (!ArrayIsArray(coverageExcludeGlobs)) {
          coverageExcludeGlobs = [coverageExcludeGlobs];
        }
        validateStringArray(coverageExcludeGlobs, 'options.coverageExcludeGlobs');
      } else if (coverage) {
        coverageExcludeGlobs = [kDefaultPattern];
      }
      if (coverageIncludeGlobs != null) {
        if (!ArrayIsArray(coverageIncludeGlobs)) {
          coverageIncludeGlobs = [coverageIncludeGlobs];
        }
        validateStringArray(coverageIncludeGlobs, 'options.coverageIncludeGlobs');
      }
      validateInteger(lineCoverage, 'options.lineCoverage', 0, 100);
      validateInteger(branchCoverage, 'options.branchCoverage', 0, 100);
      validateInteger(functionCoverage, 'options.functionCoverage', 0, 100);

      validateStringArray(argv, 'options.argv');
      validateStringArray(execArgv, 'options.execArgv');

      if (globalSetupPath != null) {
        validatePath(globalSetupPath, 'options.globalSetupPath');
      }

      if (env != null) {
        validateObject(env, 'options.env');

        if (isolation === 'none') {
          throw new ERR_INVALID_ARG_VALUE('options.env', env, 'is not supported with isolation=\'none\'');
        }
      }

      const rootTestOptions = { __proto__: null, concurrency, timeout, signal };
      const globalOptions = {
        __proto__: null,

        ...parseCommandLine(),
        setup,
        coverage,
        coverageIncludeAll,
        coverageExcludeGlobs,
        coverageIncludeGlobs,
        rerunFailuresFilePath,
        lineCoverage: lineCoverage,
        branchCoverage: branchCoverage,
        functionCoverage: functionCoverage,
        cwd,
        globalSetupPath,
        randomize,
        randomSeed,
        testTagFilters,
      };

      if (isolation === 'none') {
        if (testNamePatterns != null) {
          globalOptions.testNamePatterns = testNamePatterns;
        }
        if (testSkipPatterns != null) {
          globalOptions.testSkipPatterns = testSkipPatterns;
        }
        if (only != null) {
          globalOptions.only = only;
        }
      }

      const root = createTestTree(rootTestOptions, globalOptions);
      let testFiles = files ?? createTestFileList(globPatterns, cwd);
      const { isTestRunner } = globalOptions;

      if (randomize) {
        root.diagnostic(`Randomized test order seed: ${randomSeed}`);
      }

      if (shard) {
        testFiles = ArrayPrototypeFilter(testFiles, (_, index) => index % shard.total === shard.index - 1);
      }

      let teardown;
      let postRun;
      let filesWatcher;
      let runFiles;

      const workerIdPool = new WorkerIdPool();
      debug('Created worker ID pool, testFiles: %d', testFiles.length);

      const opts = {
        __proto__: null,
        root,
        signal,
        inspectPort,
        testNamePatterns,
        testSkipPatterns,
        testTagFilterExpressions,
        hasFiles: files != null,
        globPatterns,
        only,
        forceExit,
        cwd,
        isolation,
        argv,
        execArgv,
        rerunFailuresFilePath,
        env,
        workerIdPool: isolation === 'process' ? workerIdPool : null,
        randomize,
        randomSeed,
        testFiles,
      };

      if (isolation === 'process') {
        if (process.env.NODE_TEST_CONTEXT !== undefined) {
          process.emitWarning('node:test run() is being called recursively within a test file. skipping running files.');
          root.postRun();
          return root.reporter;
        }

        if (watch) {
          filesWatcher = watchFiles(testFiles, opts);
        } else {
          postRun = () => root.postRun();
          teardown = () => root.harness.teardown();
        }

        runFiles = () => {
          root.harness.bootstrapPromise = null;
          root.harness.buildPromise = null;
          return SafePromiseAllSettledReturnVoid(testFiles, (path) => {
            const subtest = runTestFile(path, filesWatcher, opts);
            filesWatcher?.runningSubtests.set(path, subtest);
            return subtest;
          });
        };
      } else if (isolation === 'none') {

        process.env.NODE_TEST_WORKER_ID = '1';
        debug('Set NODE_TEST_WORKER_ID=1 for isolation=none');

        if (watch) {
          const absoluteTestFiles = ArrayPrototypeMap(testFiles, (file) => (isAbsolute(file) ? file : resolve(cwd, file)));
          filesWatcher = watchFiles(absoluteTestFiles, opts);
          runFiles = async () => {
            root.harness.bootstrapPromise = null;
            root.harness.buildPromise = null;
            const subtest = runTestFile(kIsolatedProcessName, filesWatcher, opts);
            filesWatcher?.runningSubtests.set(kIsolatedProcessName, subtest);
            return subtest;
          };
        } else {
          runFiles = async () => {
            const { promise, resolve: finishBootstrap } = PromiseWithResolvers();

            await root.runInAsyncScope(async () => {
              const parentURL = pathToFileURL(cwd + sep).href;
              const cascadedLoader = esmLoader.getOrInitializeCascadedLoader();
              let topLevelTestCount = 0;

              root.harness.bootstrapPromise = root.harness.bootstrapPromise ?
                SafePromiseAllReturnVoid([root.harness.bootstrapPromise, promise]) :
                promise;

              if (isTestRunner) {

                loadPreloadModules();
              }
              const userImports = getOptionValue('--import');
              for (let i = 0; i < userImports.length; i++) {
                await cascadedLoader.import(userImports[i], parentURL, kEmptyObject);
              }

              for (let i = 0; i < testFiles.length; ++i) {
                const testFile = testFiles[i];
                const fileURL = pathToFileURL(resolve(cwd, testFile));
                const parent = i === 0 ? undefined : parentURL;
                let threw = false;
                let importError;

                root.entryFile = resolve(testFile);
                debug('loading test file:', fileURL.href);
                try {
                  await cascadedLoader.import(fileURL, parent, { __proto__: null });
                } catch (err) {
                  threw = true;
                  importError = err;
                }

                debug(
                  'loaded "%s": top level test count before = %d and after = %d',
                  testFile,
                  topLevelTestCount,
                  root.subtests.length,
                );
                if (topLevelTestCount === root.subtests.length) {

                  const subtest = root.createSubtest(Test, testFile, kEmptyObject, undefined, {
                    __proto__: null,
                    loc: [1, 1, resolve(testFile)],
                  });
                  if (threw) {
                    subtest.fail(importError);
                  }
                  startSubtestAfterBootstrap(subtest);
                }

                topLevelTestCount = root.subtests.length;
              }
            });

            debug('beginning test execution');
            root.entryFile = null;
            finishBootstrap();
            return root.processPendingSubtests();
          };
        }
      }

      const runChain = async () => {
        if (root.harness?.bootstrapPromise) {
          await root.harness.bootstrapPromise;
        }
        if (typeof setup === 'function') {
          await setup(root.reporter);
        }

        await runFiles();
        postRun?.();
        teardown?.();
      };

      runChain();
      return root.reporter;
    }

    module.exports = {
      FileTest,
      run,
    };
  },

  "internal/test_runner/snapshot": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';
    const {
      ArrayPrototypeJoin,
      ArrayPrototypeMap,
      ArrayPrototypeSlice,
      ArrayPrototypeSort,
      JSONStringify,
      ObjectKeys,
      SafeMap,
      String,
      StringPrototypeReplaceAll,
      StringPrototypeSlice,
    } = primordials;
    const {
      codes: {
        ERR_INVALID_STATE,
      },
    } = require('internal/errors');
    const { kEmptyObject } = require('internal/util');
    let debug = require('internal/util/debuglog').debuglog('test_runner', (fn) => {
      debug = fn;
    });
    const {
      validateArray,
      validateFunction,
      validateObject,
      validateString,
    } = require('internal/validators');
    const { strictEqual } = require('assert');
    const { mkdirSync, readFileSync, writeFileSync } = require('fs');
    const { dirname } = require('path');
    const kMissingSnapshotTip = 'Missing snapshots can be generated by rerunning ' +
      'the command with the --test-update-snapshots flag.';
    const defaultSerializers = [
      (value) => { return JSONStringify(value, null, 2); },
    ];

    function defaultResolveSnapshotPath(testPath) {
      if (typeof testPath !== 'string') {
        return testPath;
      }

      return `${testPath}.snapshot`;
    }

    let resolveSnapshotPathFn = defaultResolveSnapshotPath;
    let serializerFns = defaultSerializers;

    function setResolveSnapshotPath(fn) {
      validateFunction(fn, 'fn');
      resolveSnapshotPathFn = fn;
    }

    function setDefaultSnapshotSerializers(serializers) {
      validateFunctionArray(serializers, 'serializers');
      serializerFns = ArrayPrototypeSlice(serializers);
    }

    class SnapshotFile {
      constructor(snapshotFile) {
        this.snapshotFile = snapshotFile;
        this.snapshots = { __proto__: null };
        this.nameCounts = new SafeMap();
        this.loaded = false;
      }

      getSnapshot(id) {
        if (!(id in this.snapshots)) {
          const err = new ERR_INVALID_STATE(`Snapshot '${id}' not found in ` +
            `'${this.snapshotFile}.' ${kMissingSnapshotTip}`);
          err.snapshot = id;
          err.filename = this.snapshotFile;
          throw err;
        }

        return this.snapshots[id];
      }

      setSnapshot(id, value) {
        this.snapshots[escapeSnapshotKey(id)] = value;
      }

      nextId(name) {
        const count = this.nameCounts.get(name) ?? 1;
        this.nameCounts.set(name, count + 1);
        return `${name} ${count}`;
      }

      readFile() {
        if (this.loaded) {
          debug('skipping read of snapshot file');
          return;
        }

        try {
          const source = readFileSync(this.snapshotFile, 'utf8');
          const context = { __proto__: null, exports: { __proto__: null } };

          context.exports = new Function('exports', source + '\nreturn exports')(context.exports);

          if (context.exports === null || typeof context.exports !== 'object') {
            throw new ERR_INVALID_STATE(
              `Malformed snapshot file '${this.snapshotFile}'.`,
            );
          }

          for (const key in context.exports) {
            this.snapshots[key] = templateEscape(context.exports[key]);
          }
          this.loaded = true;
        } catch (err) {
          throwReadError(err, this.snapshotFile);
        }
      }

      writeFile() {
        try {
          const keys = ArrayPrototypeSort(ObjectKeys(this.snapshots));
          const snapshotStrings = ArrayPrototypeMap(keys, (key) => {
            return `exports[\`${key}\`] = \`${this.snapshots[key]}\`;\n`;
          });
          const output = ArrayPrototypeJoin(snapshotStrings, '\n');
          mkdirSync(dirname(this.snapshotFile), { __proto__: null, recursive: true });
          writeFileSync(this.snapshotFile, output, 'utf8');
        } catch (err) {
          throwWriteError(err, this.snapshotFile);
        }
      }
    }

    class SnapshotManager {
      constructor(updateSnapshots) {

        this.updateSnapshots = updateSnapshots;
        this.cache = new SafeMap();
      }

      resolveSnapshotFile(entryFile) {
        let snapshotFile = this.cache.get(entryFile);

        if (snapshotFile === undefined) {
          const resolved = resolveSnapshotPathFn(entryFile);

          if (typeof resolved !== 'string') {
            const err = new ERR_INVALID_STATE('Invalid snapshot filename.');
            err.filename = resolved;
            throw err;
          }

          snapshotFile = new SnapshotFile(resolved);
          snapshotFile.loaded = this.updateSnapshots;
          this.cache.set(entryFile, snapshotFile);
        }

        return snapshotFile;
      }

      serialize(input, serializers = serializerFns) {
        try {
          const value = serializeValue(input, serializers);
          return `\n${templateEscape(value)}\n`;
        } catch (err) {
          throwSerializationError(input, err);
        }
      }

      serializeWithoutEscape(input, serializers = serializerFns) {
        try {
          return serializeValue(input, serializers);
        } catch (err) {
          throwSerializationError(input, err);
        }
      }

      writeSnapshotFiles() {
        if (!this.updateSnapshots) {
          debug('skipping write of snapshot files');
          return;
        }

        this.cache.forEach((snapshotFile) => {
          snapshotFile.writeFile();
        });
      }

      createAssert() {
        const manager = this;

        return function snapshotAssertion(actual, options = kEmptyObject) {
          validateObject(options, 'options');
          const {
            serializers = serializerFns,
          } = options;
          validateFunctionArray(serializers, 'options.serializers');
          const { filePath, fullName } = this;
          const snapshotFile = manager.resolveSnapshotFile(filePath);
          const value = manager.serialize(actual, serializers);
          const id = snapshotFile.nextId(fullName);

          if (manager.updateSnapshots) {
            snapshotFile.setSnapshot(id, value);
          } else {
            snapshotFile.readFile();
            strictEqual(value, snapshotFile.getSnapshot(id));
          }
        };
      }

      createFileAssert() {
        const manager = this;

        return function fileSnapshotAssertion(actual, path, options = kEmptyObject) {
          validateString(path, 'path');
          validateObject(options, 'options');
          const {
            serializers = serializerFns,
          } = options;
          validateFunctionArray(serializers, 'options.serializers');
          const value = manager.serializeWithoutEscape(actual, serializers);

          if (manager.updateSnapshots) {
            try {
              mkdirSync(dirname(path), { __proto__: null, recursive: true });
              writeFileSync(path, value, 'utf8');
            } catch (err) {
              throwWriteError(err, path);
            }
          } else {
            let expected;

            try {
              expected = readFileSync(path, 'utf8');
            } catch (err) {
              throwReadError(err, path);
            }

            strictEqual(value, expected);
          }
        };
      }
    }

    function throwReadError(err, filename) {
      let msg = `Cannot read snapshot file '${filename}.'`;

      if (err?.code === 'ENOENT') {
        msg += ` ${kMissingSnapshotTip}`;
      }

      const error = new ERR_INVALID_STATE(msg);
      error.cause = err;
      error.filename = filename;
      throw error;
    }

    function throwWriteError(err, filename) {
      const msg = `Cannot write snapshot file '${filename}.'`;
      const error = new ERR_INVALID_STATE(msg);
      error.cause = err;
      error.filename = filename;
      throw error;
    }

    function throwSerializationError(input, err) {
      const error = new ERR_INVALID_STATE(
        'The provided serializers did not generate a string.',
      );
      error.input = input;
      error.cause = err;
      throw error;
    }

    function serializeValue(value, serializers) {
      let v = value;

      for (let i = 0; i < serializers.length; ++i) {
        const fn = serializers[i];
        v = fn(v);
      }

      return v;
    }

    function validateFunctionArray(fns, name) {
      validateArray(fns, name);
      for (let i = 0; i < fns.length; ++i) {
        validateFunction(fns[i], `${name}[${i}]`);
      }
    }

    function escapeSnapshotKey(str) {
      let result = StringPrototypeSlice(JSONStringify(str, null, 2), 1, -1);
      result = StringPrototypeReplaceAll(result, '`', '\\`');
      result = StringPrototypeReplaceAll(result, '${', '\\${');
      return result;
    }

    function templateEscape(str) {
      let result = String(str);
      result = StringPrototypeReplaceAll(result, '\\', '\\\\');
      result = StringPrototypeReplaceAll(result, '`', '\\`');
      result = StringPrototypeReplaceAll(result, '${', '\\${');
      return result;
    }

    module.exports = {
      SnapshotManager,
      defaultResolveSnapshotPath,
      defaultSerializers,
      setDefaultSnapshotSerializers,
      setResolveSnapshotPath,
    };
  },

  "internal/test_runner/tag_filter": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';
    const {
      ArrayPrototypePush,
      ObjectFreeze,
      RegExp,
      RegExpPrototypeExec,
      SafeSet,
      StringPrototypeCharCodeAt,
      StringPrototypeSlice,
      StringPrototypeSplit,
      StringPrototypeToLowerCase,
      StringPrototypeTrim,
    } = primordials;

    const {
      codes: {
        ERR_INVALID_ARG_VALUE,
      },
    } = require('internal/errors');
    const {
      emitExperimentalWarning,
    } = require('internal/util');
    const {
      validateArray,
      validateString,
    } = require('internal/validators');

    const kCharAmpersand = 0x26;
    const kCharBackslash = 0x5C;
    const kCharCarriageReturn = 0x0D;
    const kCharCaret = 0x5E;
    const kCharDollar = 0x24;
    const kCharDot = 0x2E;
    const kCharExclaim = 0x21;
    const kCharFormFeed = 0x0C;
    const kCharLBrace = 0x7B;
    const kCharLBracket = 0x5B;
    const kCharLineFeed = 0x0A;
    const kCharLParen = 0x28;
    const kCharPipe = 0x7C;
    const kCharPlus = 0x2B;
    const kCharQuestion = 0x3F;
    const kCharRBrace = 0x7D;
    const kCharRBracket = 0x5D;
    const kCharRParen = 0x29;
    const kCharSpace = 0x20;
    const kCharStar = 0x2A;
    const kCharTab = 0x09;
    const kCharVerticalTab = 0x0B;

    const kTagForbiddenChars = new SafeSet([
      kCharTab, kCharLineFeed, kCharVerticalTab, kCharFormFeed, kCharCarriageReturn, kCharSpace,
      kCharAmpersand, kCharExclaim, kCharLParen, kCharPipe, kCharRParen, kCharStar,
    ]);

    const kReservedWords = new SafeSet(['and', 'or', 'not']);

    const kEmptyTagArray = ObjectFreeze([]);

    function isWhitespace(ch) {
      return ch === kCharTab || ch === kCharLineFeed || ch === kCharVerticalTab ||
             ch === kCharFormFeed || ch === kCharCarriageReturn || ch === kCharSpace;
    }

    function isIdentBreak(ch) {
      return isWhitespace(ch) ||
             ch === kCharAmpersand || ch === kCharPipe ||
             ch === kCharExclaim || ch === kCharLParen || ch === kCharRParen;
    }

    function validateAndCanonicalizeTagValues(tags, optName) {
      validateArray(tags, optName);

      if (tags.length === 0) {
        return kEmptyTagArray;
      }

      emitExperimentalWarning('Test tags');

      const seen = new SafeSet();
      const result = [];

      for (let i = 0; i < tags.length; i++) {
        const tag = tags[i];
        const elemName = `${optName}[${i}]`;

        validateString(tag, elemName);

        if (tag.length === 0) {
          throw new ERR_INVALID_ARG_VALUE(elemName, tag, 'must not be empty');
        }

        for (let j = 0; j < tag.length; j++) {
          const ch = StringPrototypeCharCodeAt(tag, j);
          if (kTagForbiddenChars.has(ch)) {
            throw new ERR_INVALID_ARG_VALUE(
              elemName,
              tag,
              'contains a forbidden character. Tags must not contain whitespace, ' +
              'operator characters (&, |, !, (, ), *), or be the reserved words ' +
              '\'and\', \'or\', or \'not\'',
            );
          }
        }

        const lower = StringPrototypeToLowerCase(tag);

        if (kReservedWords.has(lower)) {
          throw new ERR_INVALID_ARG_VALUE(
            elemName,
            tag,
            'must not be the reserved word \'and\', \'or\', or \'not\'',
          );
        }

        if (!seen.has(lower)) {
          seen.add(lower);
          ArrayPrototypePush(result, lower);
        }
      }

      return ObjectFreeze(result);
    }

    const T_AND = 'AND';
    const T_OR = 'OR';
    const T_NOT = 'NOT';
    const T_LPAREN = 'LPAREN';
    const T_RPAREN = 'RPAREN';
    const T_IDENT = 'IDENT';
    const T_EOF = 'EOF';

    function lex(expr, name) {
      const tokens = [];
      let i = 0;
      const len = expr.length;

      while (i < len) {
        const ch = StringPrototypeCharCodeAt(expr, i);

        if (isWhitespace(ch)) {
          i++;
          continue;
        }

        if (ch === kCharAmpersand) {
          if (i + 1 < len && StringPrototypeCharCodeAt(expr, i + 1) === kCharAmpersand) {
            ArrayPrototypePush(tokens, { __proto__: null, type: T_AND, pos: i });
            i += 2;
          } else {
            throw new ERR_INVALID_ARG_VALUE(
              name, expr,
              `unexpected '&' at position ${i}; use '&&' or 'and'`,
            );
          }
          continue;
        }

        if (ch === kCharPipe) {
          if (i + 1 < len && StringPrototypeCharCodeAt(expr, i + 1) === kCharPipe) {
            ArrayPrototypePush(tokens, { __proto__: null, type: T_OR, pos: i });
            i += 2;
          } else {
            throw new ERR_INVALID_ARG_VALUE(
              name, expr,
              `unexpected '|' at position ${i}; use '||' or 'or'`,
            );
          }
          continue;
        }

        if (ch === kCharExclaim) {
          ArrayPrototypePush(tokens, { __proto__: null, type: T_NOT, pos: i });
          i++;
          continue;
        }

        if (ch === kCharLParen) {
          ArrayPrototypePush(tokens, { __proto__: null, type: T_LPAREN, pos: i });
          i++;
          continue;
        }

        if (ch === kCharRParen) {
          ArrayPrototypePush(tokens, { __proto__: null, type: T_RPAREN, pos: i });
          i++;
          continue;
        }

        const start = i;
        while (i < len && !isIdentBreak(StringPrototypeCharCodeAt(expr, i))) {
          i++;
        }
        const ident = StringPrototypeSlice(expr, start, i);
        const lower = StringPrototypeToLowerCase(ident);

        if (lower === 'and') {
          ArrayPrototypePush(tokens, { __proto__: null, type: T_AND, pos: start });
        } else if (lower === 'or') {
          ArrayPrototypePush(tokens, { __proto__: null, type: T_OR, pos: start });
        } else if (lower === 'not') {
          ArrayPrototypePush(tokens, { __proto__: null, type: T_NOT, pos: start });
        } else {
          ArrayPrototypePush(tokens, { __proto__: null, type: T_IDENT, value: ident, pos: start });
        }
      }

      ArrayPrototypePush(tokens, { __proto__: null, type: T_EOF, pos: len });
      return tokens;
    }

    function escapeForRegExp(str) {
      let result = '';
      for (let i = 0; i < str.length; i++) {
        const ch = StringPrototypeCharCodeAt(str, i);
        if (
          ch === kCharLBracket || ch === kCharRBracket ||
          ch === kCharLParen || ch === kCharRParen ||
          ch === kCharLBrace || ch === kCharRBrace ||
          ch === kCharCaret || ch === kCharDollar ||
          ch === kCharDot || ch === kCharPlus ||
          ch === kCharQuestion || ch === kCharBackslash ||
          ch === kCharPipe
        ) {
          result += '\\';
        }
        result += StringPrototypeSlice(str, i, i + 1);
      }
      return result;
    }

    function buildWildcardRegex(ident) {

      const parts = StringPrototypeSplit(StringPrototypeToLowerCase(ident), '*');
      let pattern = '^';
      for (let i = 0; i < parts.length; i++) {
        if (i > 0) {
          pattern += '.*';
        }
        pattern += escapeForRegExp(parts[i]);
      }
      pattern += '$';
      return new RegExp(pattern);
    }

    function makeTagNode(ident) {
      for (let i = 0; i < ident.length; i++) {
        if (StringPrototypeCharCodeAt(ident, i) === kCharStar) {
          return { __proto__: null, type: 'wildcard', re: buildWildcardRegex(ident) };
        }
      }
      return { __proto__: null, type: 'tag', value: StringPrototypeToLowerCase(ident) };
    }

    function parseTagFilterExpression(expr, name) {
      validateString(expr, name);

      if (StringPrototypeTrim(expr).length === 0) {
        throw new ERR_INVALID_ARG_VALUE(name, expr, 'must not be empty');
      }

      const tokens = lex(expr, name);
      let pos = 0;

      function peek() {
        return tokens[pos];
      }

      function consume() {
        return tokens[pos++];
      }

      function parseExpr() {
        return parseOr();
      }

      function parseOr() {
        let left = parseAnd();
        while (peek().type === T_OR) {
          consume();
          const right = parseAnd();
          left = { __proto__: null, type: 'or', left, right };
        }
        return left;
      }

      function parseAnd() {
        let left = parseNot();
        while (peek().type === T_AND) {
          consume();
          const right = parseNot();
          left = { __proto__: null, type: 'and', left, right };
        }
        return left;
      }

      function parseNot() {
        if (peek().type === T_NOT) {
          const { pos: notPos } = consume();
          if (peek().type === T_EOF) {
            throw new ERR_INVALID_ARG_VALUE(
              name, expr,
              `expected operand after 'not' at position ${notPos}`,
            );
          }
          const operand = parseNot();
          return { __proto__: null, type: 'not', operand };
        }

        if (peek().type === T_LPAREN) {
          const { pos: lPos } = consume();
          if (peek().type === T_EOF) {
            throw new ERR_INVALID_ARG_VALUE(
              name, expr,
              `unmatched '(' at position ${lPos}`,
            );
          }
          const inner = parseExpr();
          if (peek().type !== T_RPAREN) {
            throw new ERR_INVALID_ARG_VALUE(
              name, expr,
              `expected ')' at position ${peek().pos}`,
            );
          }
          consume();
          return inner;
        }

        if (peek().type === T_IDENT) {
          const { value } = consume();
          return makeTagNode(value);
        }

        const tok = peek();
        throw new ERR_INVALID_ARG_VALUE(
          name, expr,
          `unexpected token '${tok.type}' at position ${tok.pos}`,
        );
      }

      const ast = parseExpr();

      if (peek().type !== T_EOF) {
        const tok = peek();
        throw new ERR_INVALID_ARG_VALUE(
          name, expr,
          `unexpected token at position ${tok.pos}`,
        );
      }

      return ast;
    }

    function evaluateTagFilter(ast, tags) {
      const { type } = ast;

      if (type === 'or') {
        return evaluateTagFilter(ast.left, tags) || evaluateTagFilter(ast.right, tags);
      }

      if (type === 'and') {
        return evaluateTagFilter(ast.left, tags) && evaluateTagFilter(ast.right, tags);
      }

      if (type === 'not') {
        return !evaluateTagFilter(ast.operand, tags);
      }

      if (type === 'tag') {
        return tags.has(ast.value);
      }

      let matched = false;
      tags.forEach((tag) => {
        if (!matched && RegExpPrototypeExec(ast.re, tag) !== null) {
          matched = true;
        }
      });
      return matched;
    }

    function evaluateTagFilters(asts, tags) {
      for (let i = 0; i < asts.length; i++) {
        if (!evaluateTagFilter(asts[i], tags)) {
          return false;
        }
      }
      return true;
    }

    module.exports = {
      evaluateTagFilters,
      kEmptyTagArray,
      parseTagFilterExpression,
      validateAndCanonicalizeTagValues,
    };
  },

  "internal/test_runner/test": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';
    const {
      ArrayFrom,
      ArrayPrototypeEvery,
      ArrayPrototypeJoin,
      ArrayPrototypePush,
      ArrayPrototypePushApply,
      ArrayPrototypeShift,
      ArrayPrototypeSlice,
      ArrayPrototypeSome,
      ArrayPrototypeSplice,
      ArrayPrototypeUnshift,
      ArrayPrototypeUnshiftApply,
      BigInt,
      Error,
      FunctionPrototype,
      MathFloor,
      MathMax,
      MathRound,
      Number,
      NumberPrototypeToFixed,
      ObjectFreeze,
      ObjectKeys,
      ObjectSeal,
      Promise,
      PromisePrototypeThen,
      PromiseResolve,
      PromiseWithResolvers,
      ReflectApply,
      RegExpPrototypeExec,
      SafeMap,
      SafePromiseAll,
      SafePromiseAllReturnVoid,
      SafePromiseRace,
      SafeSet,
      SetPrototypeUnion,
      StringPrototypeStartsWith,
      StringPrototypeTrim,
      Symbol,
      SymbolDispose,
    } = primordials;
    const { getCallerLocation } = internalBinding('util');
    const { exitCodes: { kGenericUserError } } = internalBinding('errors');
    const { addAbortListener } = require('internal/events/abort_listener');
    const { queueMicrotask } = require('internal/process/task_queues');
    const { TestResource } = require('internal/test_runner/running');
    const { AbortController } = require('internal/abort_controller');
    const {
      AbortError,
      codes: {
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_ARG_VALUE,
        ERR_TEST_FAILURE,
      },
    } = require('internal/errors');
    const { MockTracker } = require('internal/test_runner/mock/mock');
    const {
      evaluateTagFilters,
      kEmptyTagArray,
      validateAndCanonicalizeTagValues,
    } = require('internal/test_runner/tag_filter');
    const { TestsStream } = require('internal/test_runner/tests_stream');
    const {
      createDeferredCallback,
      createSeededGenerator,
      countCompletedTest,
      isTestFailureError,
      reporterScope,
      testChannel,
    } = require('internal/test_runner/utils');
    const {
      kEmptyObject,
      once: runOnce,
      setOwnProperty,
    } = require('internal/util');
    const assert = require('assert');
    const { isPromise, isRegExp } = require('internal/util/types');
    const {
      validateAbortSignal,
      validateFunction,
      validateNumber,
      validateObject,
      validateOneOf,
      validateString,
      validateUint32,
    } = require('internal/validators');
    const {
      clearTimeout,
      setTimeout,
    } = require('timers');
    const { TIMEOUT_MAX } = require('internal/timers');
    const { fileURLToPath } = require('internal/url');
    const { relative } = require('path');
    const { availableParallelism } = require('os');
    const { innerOk } = require('internal/assert/utils');
    const { bigint: hrtime } = process.hrtime;
    const kCallbackAndPromisePresent = 'callbackAndPromisePresent';
    const kCancelledByParent = 'cancelledByParent';
    const kAborted = 'testAborted';
    const kParentAlreadyFinished = 'parentAlreadyFinished';
    const kSubtestsFailed = 'subtestsFailed';
    const kTestCodeFailure = 'testCodeFailure';
    const kTestTimeoutFailure = 'testTimeoutFailure';
    const kExpectedFailure = 'expectedFailure';
    const kHookFailure = 'hookFailed';
    const kDefaultTimeout = null;
    const noop = FunctionPrototype;
    const kShouldAbort = Symbol('kShouldAbort');
    const kHookNames = ObjectSeal(['before', 'after', 'beforeEach', 'afterEach']);
    const kUnwrapErrors = new SafeSet()
      .add(kTestCodeFailure).add(kHookFailure)
      .add('uncaughtException').add('unhandledRejection');
    let kResistStopPropagation;
    let assertObj;
    let findSourceMap;
    let noopTestStream;

    const kRunOnceOptions = { __proto__: null, preserveReturnValue: true };

    function lazyFindSourceMap(file) {
      if (findSourceMap === undefined) {
        ({ findSourceMap } = require('internal/source_map/source_map_cache'));
      }

      return findSourceMap(file);
    }

    function lazyAssertObject(harness) {
      if (assertObj === undefined) {
        const { getAssertionMap } = require('internal/test_runner/assert');
        const { SnapshotManager } = require('internal/test_runner/snapshot');

        assertObj = getAssertionMap();
        harness.snapshotManager = new SnapshotManager(harness.config.updateSnapshots);

        if (!assertObj.has('snapshot')) {
          assertObj.set('snapshot', harness.snapshotManager.createAssert());
        }

        if (!assertObj.has('fileSnapshot')) {
          assertObj.set('fileSnapshot', harness.snapshotManager.createFileAssert());
        }
      }
      return assertObj;
    }

    function stopTest(timeout, signal) {
      const deferred = PromiseWithResolvers();
      const abortListener = addAbortListener(signal, deferred.resolve);
      let timer;
      let disposeFunction;

      if (timeout === kDefaultTimeout) {
        disposeFunction = abortListener[SymbolDispose];
      } else {
        timer = setTimeout(deferred.resolve, timeout);
        timer.unref();
        setOwnProperty(deferred, 'promise', PromisePrototypeThen(deferred.promise, () => {
          throw new ERR_TEST_FAILURE(
            `test timed out after ${timeout}ms`,
            kTestTimeoutFailure,
          );
        }));

        disposeFunction = () => {
          abortListener[SymbolDispose]();
          clearTimeout(timer);
        };
      }

      setOwnProperty(deferred.promise, SymbolDispose, disposeFunction);
      return deferred.promise;
    }

    function testMatchesPattern(test, patterns) {
      const matchesByNameOrParent = ArrayPrototypeSome(patterns, (re) =>
        RegExpPrototypeExec(re, test.name) !== null,
      ) || (test.parent && testMatchesPattern(test.parent, patterns));
      if (matchesByNameOrParent) return true;

      const testNameWithAncestors = StringPrototypeTrim(test.getTestNameWithAncestors());

      return ArrayPrototypeSome(patterns, (re) =>
        RegExpPrototypeExec(re, testNameWithAncestors) !== null,
      );
    }

    class TestPlan {
      #waitIndefinitely = false;
      #planPromise = null;
      #timeoutId = null;

      constructor(count, options = kEmptyObject) {
        validateUint32(count, 'count');
        validateObject(options, 'options');
        this.expected = count;
        this.actual = 0;

        const { wait } = options;
        if (typeof wait === 'boolean') {
          this.wait = wait;
          this.#waitIndefinitely = wait;
        } else if (typeof wait === 'number') {
          validateNumber(wait, 'options.wait', 0, TIMEOUT_MAX);
          this.wait = wait;
        } else if (wait !== undefined) {
          throw new ERR_INVALID_ARG_TYPE('options.wait', ['boolean', 'number'], wait);
        }
      }

      #planMet() {
        return this.actual === this.expected;
      }

      #createTimeout(reject) {
        return setTimeout(() => {
          const err = new ERR_TEST_FAILURE(
            `plan timed out after ${this.wait}ms with ${this.actual} assertions when expecting ${this.expected}`,
            kTestTimeoutFailure,
          );
          reject(err);
        }, this.wait);
      }

      check() {
        if (this.#planMet()) {
          if (this.#timeoutId) {
            clearTimeout(this.#timeoutId);
            this.#timeoutId = null;
          }
          if (this.#planPromise) {
            const { resolve } = this.#planPromise;
            resolve();
            this.#planPromise = null;
          }
          return;
        }

        if (!this.#shouldWait()) {
          throw new ERR_TEST_FAILURE(
            `plan expected ${this.expected} assertions but received ${this.actual}`,
            kTestCodeFailure,
          );
        }

        if (!this.#planPromise) {
          const { promise, resolve, reject } = PromiseWithResolvers();
          this.#planPromise = { __proto__: null, promise, resolve, reject };

          if (!this.#waitIndefinitely) {
            this.#timeoutId = this.#createTimeout(reject);
          }
        }

        return this.#planPromise.promise;
      }

      count() {
        this.actual++;
        if (this.#planPromise) {
          this.check();
        }
      }

      #shouldWait() {
        return this.wait !== undefined && this.wait !== false;
      }
    }

    class TestContext {
      #assert;
      #test;

      constructor(test) {
        this.#test = test;
      }

      get signal() {
        return this.#test.signal;
      }

      get name() {
        return this.#test.name;
      }

      get filePath() {
        return this.#test.entryFile;
      }

      get fullName() {
        return getFullName(this.#test);
      }

      get error() {
        return this.#test.error;
      }

      get passed() {
        return this.#test.passed;
      }

      get attempt() {
        return this.#test.attempt ?? 0;
      }

      get tags() {
        return this.#test.tags;
      }

      get workerId() {
        const envWorkerId = process.env.NODE_TEST_WORKER_ID;
        return Number(envWorkerId) || undefined;
      }

      diagnostic(message) {
        this.#test.diagnostic(message);
      }

      log(message, data) {
        this.#test.log(message, data);
      }

      plan(count, options = kEmptyObject) {
        if (this.#test.plan !== null) {
          throw new ERR_TEST_FAILURE(
            'cannot set plan more than once',
            kTestCodeFailure,
          );
        }

        this.#test.plan = new TestPlan(count, options);
      }

      get assert() {
        if (this.#assert === undefined) {
          const { plan } = this.#test;
          const map = lazyAssertObject(this.#test.root.harness);
          const assert = { __proto__: null };

          this.#assert = assert;
          map.forEach((method, name) => {
            assert[name] = (...args) => {
              if (plan !== null) {
                plan.count();
              }
              return ReflectApply(method, this, args);
            };
          });

          if (!map.has('ok')) {

            function ok(...args) {
              if (plan !== null) {
                plan.count();
              }
              innerOk(ok, ...args);
            }

            assert.ok = ok;
          }
        }
        return this.#assert;
      }

      get mock() {
        this.#test.mock ??= new MockTracker();
        return this.#test.mock;
      }

      runOnly(value) {
        this.#test.runOnlySubtests = !!value;
      }

      skip(message) {
        this.#test.skip(message);
      }

      todo(message) {
        this.#test.todo(message);
      }

      test(name, options, fn) {
        const overrides = {
          __proto__: null,
          loc: getCallerLocation(),
        };

        const { plan } = this.#test;
        if (plan !== null) {
          plan.count();
        }

        const subtest = this.#test.createSubtest(

          Test, name, options, fn, overrides,
        );

        return subtest.start();
      }

      before(fn, options) {
        this.#test.createHook('before', fn, {
          __proto__: null,
          ...options,
          parent: this.#test,
          hookType: 'before',
          loc: getCallerLocation(),
        });
      }

      after(fn, options) {
        this.#test.createHook('after', fn, {
          __proto__: null,
          ...options,
          parent: this.#test,
          hookType: 'after',
          loc: getCallerLocation(),
        });
      }

      beforeEach(fn, options) {
        this.#test.createHook('beforeEach', fn, {
          __proto__: null,
          ...options,
          parent: this.#test,
          hookType: 'beforeEach',
          loc: getCallerLocation(),
        });
      }

      afterEach(fn, options) {
        this.#test.createHook('afterEach', fn, {
          __proto__: null,
          ...options,
          parent: this.#test,
          hookType: 'afterEach',
          loc: getCallerLocation(),
        });
      }

      waitFor(condition, options = kEmptyObject) {
        validateFunction(condition, 'condition');
        validateObject(options, 'options');

        const {
          interval = 50,
          timeout = 1000,
        } = options;

        validateNumber(interval, 'options.interval', 0, TIMEOUT_MAX);
        validateNumber(timeout, 'options.timeout', 0, TIMEOUT_MAX);

        const { promise, resolve, reject } = PromiseWithResolvers();
        const noError = Symbol();
        let cause = noError;
        let pollerId;
        let timeoutId;
        const done = (err, result) => {
          clearTimeout(pollerId);
          clearTimeout(timeoutId);

          if (err === noError) {
            resolve(result);
          } else {
            reject(err);
          }
        };

        timeoutId = setTimeout(() => {

          const err = new Error('waitFor() timed out');

          if (cause !== noError) {
            err.cause = cause;
          }

          done(err);
        }, timeout);

        const poller = async () => {
          try {
            const result = await condition();

            done(noError, result);
          } catch (err) {
            cause = err;
            pollerId = setTimeout(poller, interval);
          }
        };

        poller();
        return promise;
      }
    }

    class SuiteContext {
      #suite;

      constructor(suite) {
        this.#suite = suite;
      }

      get signal() {
        return this.#suite.signal;
      }

      get name() {
        return this.#suite.name;
      }

      get filePath() {
        return this.#suite.entryFile;
      }

      get fullName() {
        return getFullName(this.#suite);
      }

      get passed() {
        return this.#suite.passed;
      }

      get attempt() {
        return this.#suite.attempt ?? 0;
      }

      diagnostic(message) {
        this.#suite.diagnostic(message);
      }

      log(message, data) {
        this.#suite.log(message, data);
      }
    }

    function parseExpectFailure(expectFailure) {
      if (expectFailure === undefined || expectFailure === false) {
        return false;
      }

      if (typeof expectFailure === 'string') {
        return { __proto__: null, label: expectFailure, match: undefined };
      }

      if (typeof expectFailure === 'function' || isRegExp(expectFailure)) {
        return { __proto__: null, label: undefined, match: expectFailure };
      }

      if (typeof expectFailure !== 'object') {
        return { __proto__: null, label: undefined, match: undefined };
      }

      const keys = ObjectKeys(expectFailure);
      if (keys.length === 0) {
        throw new ERR_INVALID_ARG_VALUE('options.expectFailure', expectFailure, 'must not be an empty object');
      }

      if (ArrayPrototypeEvery(keys, (k) => k === 'match' || k === 'label')) {
        return {
          __proto__: null,
          label: expectFailure.label,
          match: expectFailure.match,
        };
      }

      return { __proto__: null, label: undefined, match: expectFailure };
    }

    class Test extends TestResource {
      reportedType = 'test';
      abortController;
      outerSignal;
      #reportedSubtest;
      #tagsArray = null;

      constructor(options) {
        super('Test');

        let { fn, name, parent } = options;
        const { concurrency, entryFile, expectFailure, loc, only, timeout, todo, skip, signal, plan } = options;
        const rawTags = options.tags;

        if (typeof fn !== 'function') {
          fn = noop;
        }

        if (typeof name !== 'string' || name === '') {
          name = fn.name || '<anonymous>';
        }

        if (!(parent instanceof Test)) {
          parent = null;
        }

        this.name = name;
        this.parent = parent;
        this.testNumber = 0;
        this.outputSubtestCount = 0;
        this.diagnostics = [];
        this.filtered = false;
        this.filteredByName = false;
        this.filteredByTag = false;
        this.hasOnlyTests = false;

        const ownTags = rawTags !== undefined ?
          validateAndCanonicalizeTagValues(rawTags, 'options.tags') :
          kEmptyTagArray;

        const ownTagSet = new SafeSet(ownTags);
        this.tagSet = parent !== null && parent.tagSet.size > 0 ?
          SetPrototypeUnion(parent.tagSet, ownTagSet) :
          ownTagSet;

        if (parent === null) {
          this.root = this;
          this.harness = options.harness;
          this.config = this.harness.config;
          this.concurrency = 1;
          this.nesting = 0;
          this.only = this.config.only;
          this.reporter = new TestsStream();
          this.runOnlySubtests = this.only;
          this.childNumber = 0;
          this.timeout = kDefaultTimeout;
          this.entryFile = entryFile;
          this.testDisambiguator = new SafeMap();
          this.nextTestId = 1;
          this.testId = 0;
        } else {
          const nesting = parent.parent === null ? parent.nesting :
            parent.nesting + 1;
          const { config, isFilteringByName, isFilteringByOnly, isFilteringByTags } = parent.root.harness;

          this.root = parent.root;
          this.harness = null;
          this.config = config;
          this.concurrency = parent.concurrency;
          this.nesting = nesting;
          this.only = only;
          this.reporter = parent.reporter;
          this.runOnlySubtests = false;
          this.childNumber = parent.subtests.length + 1;
          this.timeout = parent.timeout;
          this.entryFile = parent.entryFile;
          this.testId = this.root.nextTestId++;

          if (isFilteringByName) {
            this.filteredByName = this.willBeFilteredByName();
            if (!this.filteredByName) {
              for (let t = this.parent; t !== null && t.filteredByName; t = t.parent) {
                t.filteredByName = false;
              }
            }
          }

          if (isFilteringByTags) {
            this.filteredByTag = this.willBeFilteredByTags();
            if (!this.filteredByTag) {
              for (let t = this.parent; t !== null && t.filteredByTag; t = t.parent) {
                t.filteredByTag = false;
              }
            }
          }

          if (isFilteringByOnly) {
            if (this.only) {

              this.parent.runOnlySubtests = true;

              if (this.parent === this.root || this.parent.startTime === null) {
                for (let t = this.parent; t !== null && !t.hasOnlyTests; t = t.parent) {
                  t.hasOnlyTests = true;
                }
              }
            } else if (this.only === false) {
              fn = noop;
            }
          } else if (only || this.parent.runOnlySubtests) {
            const warning =
              "'only' and 'runOnly' require the --test-only command-line option.";
            this.diagnostic(warning);
          }
        }

        switch (typeof concurrency) {
          case 'number':
            validateUint32(concurrency, 'options.concurrency', true);
            this.concurrency = concurrency;
            break;

          case 'boolean':
            if (concurrency) {
              this.concurrency = parent === null ?
                MathMax(availableParallelism() - 1, 1) : Infinity;
            } else {
              this.concurrency = 1;
            }
            break;

          default:
            if (concurrency != null)
              throw new ERR_INVALID_ARG_TYPE('options.concurrency', ['boolean', 'number'], concurrency);
        }

        if (timeout != null && timeout !== Infinity) {
          validateNumber(timeout, 'options.timeout', 0, TIMEOUT_MAX);
          this.timeout = timeout;
        } else if (timeout == null) {
          const cliTimeout = this.config.timeout;
          if (cliTimeout != null && cliTimeout !== Infinity) {
            validateNumber(cliTimeout, 'this.config.timeout', 0, TIMEOUT_MAX);
            this.timeout = cliTimeout;
          }
        }

        if (skip) {
          fn = noop;
        }

        this.abortController = new AbortController();
        this.outerSignal = signal;
        this.signal = this.abortController.signal;

        validateAbortSignal(signal, 'options.signal');
        if (signal) {
          kResistStopPropagation ??= require('internal/event_target').kResistStopPropagation;
        }

        this.outerSignal?.addEventListener(
          'abort',
          this.#abortHandler,
          { __proto__: null, [kResistStopPropagation]: true },
        );

        this.fn = fn;
        this.mock = null;
        this.plan = null;
        this.expectedAssertions = plan;
        this.cancelled = false;
        this.expectFailure = parseExpectFailure(expectFailure) || this.parent?.expectFailure;
        this.skipped = skip !== undefined && skip !== false;
        this.isTodo = (todo !== undefined && todo !== false) || this.parent?.isTodo;
        this.startTime = null;
        this.endTime = null;
        this.passed = false;
        this.error = null;
        this.attempt = undefined;
        this.passedAttempt = undefined;
        this.message = typeof skip === 'string' ? skip :
          typeof todo === 'string' ? todo : null;
        this.activeSubtests = 0;
        this.subtestQueueRandom = this.config.randomize ?
          createSeededGenerator(this.config.randomSeed) :
          null;
        this.pendingSubtests = [];
        this.pendingSubtestsScheduled = false;
        this.readySubtests = new SafeMap();
        this.unfinishedSubtests = new SafeSet();
        this.subtestsPromise = null;
        this.subtests = [];
        this.nextReportOrder = 1;
        this.reportOrder = 0;
        this.waitingOn = 0;
        this.finished = false;
        this.hooks = {
          __proto__: null,
          before: [],
          after: [],
          beforeEach: [],
          afterEach: [],
          ownAfterEachCount: 0,
        };

        if (loc === undefined) {
          this.loc = undefined;
        } else {
          this.loc = {
            __proto__: null,
            line: loc[0],
            column: loc[1],
            file: loc[2],
          };

          if (this.config.sourceMaps === true) {
            const map = lazyFindSourceMap(this.loc.file);
            const entry = map?.findEntry(this.loc.line - 1, this.loc.column - 1);

            if (entry?.originalSource !== undefined) {
              this.loc.line = entry.originalLine + 1;
              this.loc.column = entry.originalColumn + 1;
              this.loc.file = entry.originalSource;
            }
          }

          if (StringPrototypeStartsWith(this.loc.file, 'file://')) {
            this.loc.file = fileURLToPath(this.loc.file);
          }
        }

        if (this.loc != null && this.root.harness.previousRuns != null) {
          const baseIdentifier = `${relative(this.config.cwd, this.loc.file)}:${this.loc.line}:${this.loc.column}`;
          let testIdentifier = baseIdentifier;
          const disambiguator = this.root.testDisambiguator.get(baseIdentifier);
          if (disambiguator !== undefined) {
            testIdentifier += `:(${disambiguator})`;
            this.root.testDisambiguator.set(baseIdentifier, disambiguator + 1);
          } else {
            this.root.testDisambiguator.set(baseIdentifier, 1);
          }
          this.attempt = this.root.harness.previousRuns.length;
          const previousAttempt = this.root.harness.previousRuns[this.attempt - 1]?.[testIdentifier];
          if (previousAttempt != null) {
            this.passedAttempt = previousAttempt.passed_on_attempt;
            if (previousAttempt.duration_ms !== undefined) {
              this.replayedDurationNs = BigInt(MathRound(previousAttempt.duration_ms * 1_000_000));
            }
            this.fn = () => {

              if (this.reportedType !== 'suite') {
                this.startTime = hrtime();
                this.endTime = this.startTime + (this.replayedDurationNs ?? 0n);
              }
              for (let i = 0; i < (previousAttempt.children?.length ?? 0); i++) {
                const child = previousAttempt.children[i];
                const t = this.createSubtest(Test, child.name, { __proto__: null }, noop, {
                  __proto__: null,
                  loc: [child.line, child.column, child.file],
                }, noop);
                t.startTime = hrtime();
                t.endTime = t.startTime + (t.replayedDurationNs ?? 0n);

                if (this.reportedType !== 'suite') {
                  t.start();
                }
              }
            };
          }
        }
      }

      get tags() {
        if (this.#tagsArray !== null) {
          return this.#tagsArray;
        }
        this.#tagsArray = this.tagSet.size === 0 ?
          kEmptyTagArray :
          ObjectFreeze(ArrayFrom(this.tagSet));
        return this.#tagsArray;
      }

      applyFilters() {
        if (this.error) {

          return;
        }

        if (this.filteredByName) {
          this.filtered = true;
          return;
        }

        if (this.root.harness.isFilteringByOnly && !this.only && !this.hasOnlyTests) {
          if (this.parent.runOnlySubtests ||
              this.parent.hasOnlyTests ||
              this.only === false) {
            this.filtered = true;
            return;
          }
        }

        if (this.filteredByTag) {
          this.filtered = true;
        }
      }

      willBeFilteredByName() {
        const { testNamePatterns, testSkipPatterns } = this.config;

        if (testNamePatterns && !testMatchesPattern(this, testNamePatterns)) {
          return true;
        }
        if (testSkipPatterns && testMatchesPattern(this, testSkipPatterns)) {
          return true;
        }
        return false;
      }

      willBeFilteredByTags() {
        return !evaluateTagFilters(this.config.testTagFilters, this.tagSet);
      }

      getTestNameWithAncestors() {
        if (!this.parent) return '';

        return `${this.parent.getTestNameWithAncestors()} ${this.name}`;
      }

      hasConcurrency() {
        return this.concurrency > this.activeSubtests;
      }

      addPendingSubtest(deferred) {
        ArrayPrototypePush(this.pendingSubtests, deferred);
      }

      schedulePendingSubtests() {
        if (this.pendingSubtestsScheduled) {
          return;
        }

        this.pendingSubtestsScheduled = true;
        queueMicrotask(() => {
          this.pendingSubtestsScheduled = false;
          this.processPendingSubtests();
        });
      }

      assignReportOrder(subtest) {
        if (subtest.reportOrder === 0) {
          subtest.reportOrder = this.nextReportOrder++;
        }
      }

      dequeuePendingSubtest() {
        if (!this.subtestQueueRandom || this.pendingSubtests.length < 2) {
          return ArrayPrototypeShift(this.pendingSubtests);
        }

        const index = MathFloor(this.subtestQueueRandom() * this.pendingSubtests.length);
        return ArrayPrototypeSplice(this.pendingSubtests, index, 1)[0];
      }

      async processPendingSubtests() {
        while (this.pendingSubtests.length > 0 && this.hasConcurrency()) {
          const deferred = this.dequeuePendingSubtest();
          const test = deferred.test;
          this.assignReportOrder(test);
          test.reporter.dequeue(test.nesting, test.loc, test.name, this.reportedType, test.testId, this.testId, test.tags);
          await test.run();
          deferred.resolve();
        }
      }

      addReadySubtest(subtest) {
        this.assignReportOrder(subtest);
        this.readySubtests.set(subtest.reportOrder, subtest);

        if (this.unfinishedSubtests.delete(subtest) &&
            this.unfinishedSubtests.size === 0) {
          this.subtestsPromise.resolve();
        }
      }

      processReadySubtestRange(canSend) {
        const start = this.waitingOn;
        const end = start + this.readySubtests.size;

        for (let i = start; i < end; i++) {
          const subtest = this.readySubtests.get(i);

          if (subtest === undefined) {
            return;
          }

          canSend ||= this.isClearToSend();

          if (!canSend) {
            return;
          }

          subtest.finalize();
          this.readySubtests.delete(i);
        }
      }

      createSubtest(Factory, name, options, fn, overrides) {
        if (typeof name === 'function') {
          fn = name;
        } else if (name !== null && typeof name === 'object') {
          fn = options;
          options = name;
        } else if (typeof options === 'function') {
          fn = options;
        }

        if (options === null || typeof options !== 'object') {
          options = kEmptyObject;
        }

        let parent = this;

        const preventAddingSubtests = this.finished || this.buildPhaseFinished;
        if (preventAddingSubtests) {
          while (parent.parent !== null) {
            parent = parent.parent;
          }
        }

        const test = new Factory({ __proto__: null, fn, name, parent, ...options, ...overrides });

        if (parent.waitingOn === 0) {
          parent.waitingOn = test.childNumber;
          parent.subtestsPromise = PromiseWithResolvers();
        }

        if (preventAddingSubtests) {
          test.fail(
            new ERR_TEST_FAILURE(
              'test could not be started because its parent finished',
              kParentAlreadyFinished,
            ),
          );
        }

        ArrayPrototypePush(parent.subtests, test);
        return test;
      }

      #abortHandler = () => {
        const error = this.outerSignal?.reason || new AbortError('The test was aborted');
        error.failureType = kAborted;
        this.#cancel(error);
      };

      #cancel(error) {
        if (this.endTime !== null || this.error !== null) {
          return;
        }

        this.fail(error ||
          new ERR_TEST_FAILURE(
            'test did not finish before its parent and was cancelled',
            kCancelledByParent,
          ),
        );
        this.cancelled = true;
        this.abortController.abort();
      }

      computeInheritedHooks() {
        if (this.parent.hooks.beforeEach.length > 0) {
          ArrayPrototypeUnshiftApply(
            this.hooks.beforeEach,
            ArrayPrototypeSlice(this.parent.hooks.beforeEach),
          );
        }

        if (this.parent.hooks.afterEach.length > 0) {
          ArrayPrototypePushApply(
            this.hooks.afterEach, ArrayPrototypeSlice(this.parent.hooks.afterEach),
          );
        }
      }

      createHook(name, fn, options) {
        validateOneOf(name, 'hook name', kHookNames);

        const hook = new TestHook(fn, options);
        if (name === 'before' || name === 'after') {
          hook.run = runOnce(hook.run, kRunOnceOptions);
        }
        if (name === 'before' && this.startTime !== null) {

          PromisePrototypeThen(hook.run(this.getRunArgs()), () => {
            if (hook.error != null) {
              this.fail(hook.error);
            }
          });
        }
        if (name === 'afterEach') {

          ArrayPrototypeSplice(this.hooks[name], this.hooks.ownAfterEachCount, 0, hook);
          this.hooks.ownAfterEachCount++;
        } else {
          ArrayPrototypePush(this.hooks[name], hook);
        }
      }

      fail(err) {
        if (this.error !== null) {
          return;
        }

        if (this.expectFailure) {
          if (typeof this.expectFailure === 'object' &&
              this.expectFailure.match !== undefined) {
            const { match: validation } = this.expectFailure;
            try {
              const errorToCheck = (
                err?.code === 'ERR_TEST_FAILURE' &&
                err?.failureType === kTestCodeFailure &&
                err.cause
              ) ?
                err.cause :
                err;

              assert.throws(() => { throw errorToCheck; }, validation);
            } catch (e) {
              this.passed = false;
              this.error = new ERR_TEST_FAILURE(
                'The test failed, but the error did not match the expected validation',
                kTestCodeFailure,
              );
              this.error.cause = e;
              return;
            }
          }
          this.passed = true;
        } else {
          this.passed = false;
        }

        this.error = err;
      }

      pass() {
        if (this.error == null && this.expectFailure && !this.skipped) {
          this.passed = false;
          this.error = new ERR_TEST_FAILURE(
            'test was expected to fail but passed',
            kExpectedFailure,
          );
          return;
        }
        if (this.error !== null) {
          return;
        }

        if (this.skipped || this.isTodo) {
          this.passed = true;
          return;
        }

        if (this.expectFailure) {
          this.passed = false;
          this.error = new ERR_TEST_FAILURE(
            'Test passed but was expected to fail',
            kTestCodeFailure,
          );
          return;
        }

        this.passed = true;
      }

      skip(message) {
        this.skipped = true;
        this.message = message;
      }

      todo(message) {
        this.isTodo = true;
        this.message = message;
      }

      diagnostic(message) {
        ArrayPrototypePush(this.diagnostics, message);
      }

      log(message, data) {
        validateString(message, 'message');
        this.reporter.log(this.nesting, this.loc, message, data,
                          this.name, this.testId, this.parent?.testId);
      }

      start() {
        this.applyFilters();

        if (this.filtered) {
          noopTestStream ??= new TestsStream();
          this.reporter = noopTestStream;
          this.run = this.filteredRun;
        } else {
          this.testNumber = ++this.parent.outputSubtestCount;
        }

        this.parent.unfinishedSubtests.add(this);
        this.reporter.enqueue(this.nesting, this.loc, this.name, this.reportedType,
                              this.testId, this.parent?.testId, this.tags);
        if (this.root.harness.buildPromise || !this.parent.hasConcurrency()) {
          const deferred = PromiseWithResolvers();

          setOwnProperty(deferred, 'test', this);
          this.parent.addPendingSubtest(deferred);
          return deferred.promise;
        }

        if (this.parent.subtestQueueRandom) {
          const deferred = PromiseWithResolvers();

          setOwnProperty(deferred, 'test', this);
          this.parent.addPendingSubtest(deferred);
          this.parent.schedulePendingSubtests();
          return deferred.promise;
        }

        this.parent.assignReportOrder(this);
        this.reporter.dequeue(this.nesting, this.loc, this.name, this.reportedType,
                              this.testId, this.parent?.testId, this.tags);
        return this.run();
      }

      [kShouldAbort]() {
        if (this.signal.aborted || this.outerSignal?.aborted) {
          this.#abortHandler();
          return true;
        }
      }

      #ctx;
      getCtx() {
        this.#ctx ??= new TestContext(this);
        return this.#ctx;
      }

      getRunArgs() {
        const ctx = this.getCtx();
        return { __proto__: null, ctx, args: [ctx] };
      }

      async runHook(hook, args) {
        validateOneOf(hook, 'hook name', kHookNames);
        try {
          const hooks = this.hooks[hook];
          for (let i = 0; i < hooks.length; ++i) {
            const hook = hooks[i];
            await hook.run(args);
            if (hook.error) {
              throw hook.error;
            }
          }
        } catch (err) {
          const error = new ERR_TEST_FAILURE(`failed running ${hook} hook`, kHookFailure);
          error.cause = isTestFailureError(err) ? err.cause : err;
          throw error;
        }
      }

      async filteredRun() {
        this.pass();
        this.subtests = [];
        this.report = noop;
        queueMicrotask(() => this.postRun());
      }

      async run() {
        if (this.parent !== null) {
          this.parent.activeSubtests++;
          this.computeInheritedHooks();
        }
        this.startTime ??= hrtime();

        const channelContext = this.hookType === undefined ? {
          __proto__: null,
          name: this.name,
          nesting: this.nesting,
          file: this.entryFile,
          type: this.reportedType,
        } : null;

        if (this[kShouldAbort]()) {
          this.postRun();
          return;
        }

        const hookArgs = this.getRunArgs();
        const { args, ctx } = hookArgs;

        if (this.plan === null && this.expectedAssertions) {
          ctx.plan(this.expectedAssertions);
        }

        const wasSkippedBeforeRun = this.skipped;

        const after = async () => {
          if (this.hooks.after.length > 0) {
            await this.runHook('after', hookArgs);
          }
        };
        const afterEach = runOnce(async () => {
          if (this.parent?.hooks.afterEach.length > 0 && !wasSkippedBeforeRun) {
            await this.parent.runHook('afterEach', hookArgs);
          }
        }, kRunOnceOptions);

        let stopPromise;

        let publishEnd = () => testChannel.end.publish(channelContext);
        let publishError = (err) => testChannel.error.publish({ __proto__: null, ...channelContext, error: err });

        try {
          if (this.parent?.hooks.before.length > 0) {

            await this.parent.runHook('before', this.parent.getRunArgs());
          }
          if (this.parent?.hooks.beforeEach.length > 0 && !this.skipped) {
            await this.parent.runHook('beforeEach', hookArgs);
          }
          stopPromise = stopTest(this.timeout, this.signal);
          const runArgs = ArrayPrototypeSlice(args);

          let testFn = this.fn;
          if (channelContext !== null && testChannel.start.hasSubscribers) {
            testFn = (...fnArgs) => testChannel.start.runStores(channelContext, () => {
              publishEnd = TestResource.bind(publishEnd);
              publishError = TestResource.bind(publishError);
              return ReflectApply(this.fn, this, fnArgs);
            });
          }

          ArrayPrototypeUnshift(runArgs, testFn, ctx);

          const promises = [];
          if (this.fn.length === runArgs.length - 1) {

            const { promise, cb } = createDeferredCallback();
            ArrayPrototypePush(runArgs, cb);

            const ret = ReflectApply(this.runInAsyncScope, this, runArgs);

            if (isPromise(ret)) {
              this.fail(new ERR_TEST_FAILURE(
                'passed a callback but also returned a Promise',
                kCallbackAndPromisePresent,
              ));
              ArrayPrototypePush(promises, ret);
            } else {
              ArrayPrototypePush(promises, PromiseResolve(promise));
            }
          } else {

            const promise = ReflectApply(this.runInAsyncScope, this, runArgs);
            ArrayPrototypePush(promises, PromiseResolve(promise));
          }

          ArrayPrototypePush(promises, stopPromise);

          await SafePromiseRace(promises);

          this[kShouldAbort]();

          if (this.subtestsPromise !== null) {
            await SafePromiseRace([this.subtestsPromise.promise, stopPromise]);
          }

          if (this.plan !== null) {
            const planPromise = this.plan?.check();

            if (planPromise) {
              await SafePromiseRace([planPromise, stopPromise]);
            }
          }

          this.pass();
          await afterEach();
          await after();
        } catch (err) {
          if (channelContext !== null && testChannel.error.hasSubscribers) {
            publishError(err);
          }
          if (isTestFailureError(err)) {
            if (err.failureType === kTestTimeoutFailure) {
              this.#cancel(err);
            } else {
              this.fail(err);
            }
          } else {
            this.fail(new ERR_TEST_FAILURE(err, kTestCodeFailure));
          }
          try { await afterEach(); } catch {  }
          try { await after(); } catch {  }
        } finally {
          stopPromise?.[SymbolDispose]();

          if (this.parent !== null) {
            this.abortController.abort();
          }

          if (channelContext !== null && testChannel.end.hasSubscribers) {
            publishEnd();
          }
        }

        if (this.parent !== null || typeof this.hookType === 'string') {

          this.postRun();
        } else if (this.config.forceExit) {

          const promises = [];

          for (let i = 0; i < reporterScope.reporters.length; i++) {
            const { destination } = reporterScope.reporters[i];

            ArrayPrototypePush(promises, new Promise((resolve) => {
              destination.on('unpipe', () => {
                if (!destination.closed && typeof destination.close === 'function') {
                  destination.close(resolve);
                } else {
                  resolve();
                }
              });
            }));
          }

          this.harness.teardown();
          await SafePromiseAllReturnVoid(promises);
          process.exit();
        }
      }

      postRun(pendingSubtestsError) {

        this.endTime ??= hrtime();
        this.startTime ??= this.endTime;

        this.pendingSubtests = [];
        let failed = 0;
        for (let i = 0; i < this.subtests.length; i++) {
          const subtest = this.subtests[i];

          if (!subtest.finished) {
            subtest.#cancel(pendingSubtestsError);
            subtest.postRun(pendingSubtestsError);
          }
          if (!subtest.passed && !subtest.isTodo) {
            failed++;
          }
        }

        if ((this.passed || this.parent === null) && failed > 0) {
          const subtestString = `subtest${failed > 1 ? 's' : ''}`;
          const msg = `${failed} ${subtestString} failed`;

          this.fail(new ERR_TEST_FAILURE(msg, kSubtestsFailed));
        }

        this.outerSignal?.removeEventListener('abort', this.#abortHandler);
        this.mock?.reset();

        if (this.parent !== null) {
          if (!this.filtered) {
            const report = this.getReportDetails();
            report.details.passed = this.passed;
            this.testNumber ||= ++this.parent.outputSubtestCount;
            this.reporter.complete(
              this.nesting, this.loc, this.testNumber, this.name,
              report.details, report.directive, this.testId, this.parent?.testId, this.tags,
            );
            this.parent.activeSubtests--;
          }

          this.parent.addReadySubtest(this);
          this.parent.processReadySubtestRange(false);
          this.parent.processPendingSubtests();
        } else if (!this.reported) {
          const {
            diagnostics,
            harness,
            loc,
            nesting,
            reporter,
          } = this;

          this.reported = true;
          reporter.plan(nesting, loc, harness.counters.topLevel);

          const coverage = harness.coverage();
          harness.snapshotManager?.writeSnapshotFiles();
          for (let i = 0; i < diagnostics.length; i++) {
            reporter.diagnostic(nesting, loc, diagnostics[i]);
          }

          const duration = this.duration();
          reporter.diagnostic(nesting, loc, `tests ${harness.counters.tests}`);
          reporter.diagnostic(nesting, loc, `suites ${harness.counters.suites}`);
          reporter.diagnostic(nesting, loc, `pass ${harness.counters.passed}`);
          reporter.diagnostic(nesting, loc, `fail ${harness.counters.failed}`);
          reporter.diagnostic(nesting, loc, `cancelled ${harness.counters.cancelled}`);
          reporter.diagnostic(nesting, loc, `skipped ${harness.counters.skipped}`);
          reporter.diagnostic(nesting, loc, `todo ${harness.counters.todo}`);
          reporter.diagnostic(nesting, loc, `duration_ms ${duration}`);

          if (coverage) {
            const coverages = [
              { __proto__: null, actual: coverage.totals.coveredLinePercent,
                threshold: this.config.lineCoverage, name: 'line' },

              { __proto__: null, actual: coverage.totals.coveredBranchPercent,
                threshold: this.config.branchCoverage, name: 'branch' },

              { __proto__: null, actual: coverage.totals.coveredFunctionPercent,
                threshold: this.config.functionCoverage, name: 'function' },
            ];

            for (let i = 0; i < coverages.length; i++) {
              const { threshold, actual, name } = coverages[i];
              if (actual < threshold) {
                harness.success = false;
                process.exitCode = kGenericUserError;
                reporter.diagnostic(nesting, loc, `Error: ${NumberPrototypeToFixed(actual, 2)}% ${name} coverage does not meet threshold of ${threshold}%.`, 'error');
              }
            }

            reporter.coverage(nesting, loc, coverage);
          }

          reporter.summary(
            nesting, loc?.file, harness.success, harness.counters, duration,
          );

          if (harness.watching) {
            this.reported = false;
            harness.resetCounters();
            assertObj = undefined;
          } else {
            reporter.end();
          }
        }
      }

      isClearToSend() {
        return this.parent === null ||
          (
            this.parent.waitingOn === this.reportOrder && this.parent.isClearToSend()
          );
      }

      finalize() {

        this.processReadySubtestRange(true);

        this.report();
        this.parent.waitingOn++;
        this.finished = true;

        if (this.parent === this.root &&
            this.root.waitingOn > this.root.subtests.length) {

          this.root.run();
        }
      }

      duration() {

        return Number(this.endTime - this.startTime) / 1_000_000;
      }

      getReportDetails() {
        let directive;
        const details = { __proto__: null, duration_ms: this.duration() };

        if (this.skipped) {
          directive = this.reporter.getSkip(this.message);
        } else if (this.isTodo) {
          directive = this.reporter.getTodo(this.message);
        } else if (this.expectFailure) {
          const message = typeof this.expectFailure === 'object' ?
            this.expectFailure.label :
            this.expectFailure;
          directive = this.reporter.getXFail(message);
        }

        if (this.reportedType) {
          details.type = this.reportedType;
        }
        if (!this.passed) {
          details.error = this.error;
        }
        if (this.attempt !== undefined) {
          details.attempt = this.attempt;
        }
        if (this.passedAttempt !== undefined) {
          details.passed_on_attempt = this.passedAttempt;
        }

        if (this.parent && this.parent !== this.root) {
          const parts = [];
          for (let t = this.parent; t !== t.root; t = t.parent) {
            ArrayPrototypeUnshift(parts, t.name);
          }
          if (parts.length > 0) {
            details.classname = ArrayPrototypeJoin(parts, '.');
          }
        }

        return { __proto__: null, details, directive };
      }

      report() {
        countCompletedTest(this);
        if (this.outputSubtestCount > 0) {
          this.reporter.plan(this.subtests[0].nesting, this.loc, this.outputSubtestCount);
        } else {
          this.reportStarted();
        }
        const report = this.getReportDetails();

        if (this.passed) {
          this.reporter.ok(
            this.nesting, this.loc, this.testNumber, this.name,
            report.details, report.directive, this.testId, this.parent?.testId, this.tags,
          );
        } else {
          this.reporter.fail(
            this.nesting, this.loc, this.testNumber, this.name,
            report.details, report.directive, this.testId, this.parent?.testId, this.tags,
          );
        }

        for (let i = 0; i < this.diagnostics.length; i++) {
          this.reporter.diagnostic(this.nesting, this.loc, this.diagnostics[i]);
        }
      }

      reportStarted() {
        if (this.#reportedSubtest || this.parent === null) {
          return;
        }
        this.#reportedSubtest = true;
        this.parent.reportStarted();
        this.reporter.start(this.nesting, this.loc, this.name, this.testId, this.parent?.testId, this.tags);
      }

      clearExecutionTime() {
        this.startTime = hrtime();
        this.endTime = null;
      }
    }

    class TestHook extends Test {
      reportedType = 'hook';
      #args;
      constructor(fn, options) {
        const { hookType, loc, parent, timeout, signal } = options;
        super({
          __proto__: null,
          fn,
          loc,
          timeout,
          signal,
          harness: parent.root.harness,
        });
        this.parentTest = parent;
        this.hookType = hookType;
      }
      run(args) {
        if (this.error && !this.outerSignal?.aborted) {
          this.passed = false;
          this.error = null;
          this.abortController.abort();
          this.abortController = new AbortController();
          this.signal = this.abortController.signal;
        }

        this.#args = args;
        return super.run();
      }

      getCtx() {
        return this.parentTest.getCtx();
      }

      getRunArgs() {
        return this.#args;
      }
      willBeFilteredByName() {
        return false;
      }
      postRun() {
        const { error, loc, parentTest: parent } = this;

        if (error && parent === parent.root && this.hookType === 'after') {
          if (isTestFailureError(error)) {
            error.failureType = kHookFailure;
          }

          this.endTime ??= hrtime();
          parent.reporter.fail(0, loc, parent.subtests.length + 1, loc.file, {
            __proto__: null,
            duration_ms: this.duration(),
            error,
          }, undefined, undefined, undefined, parent.tags);
        }
      }
    }

    class Suite extends Test {
      reportedType = 'suite';
      constructor(options) {
        super(options);
        if (options.timeout == null) {
          this.timeout = null;
        }

        if (this.config.testNamePatterns !== null &&
            this.config.testSkipPatterns !== null &&
            !options.skip) {
          this.fn = options.fn || this.fn;
          this.skipped = false;
        }

        this.buildSuite = this.createBuild();
        this.fn = noop;
      }

      async createBuild() {
        const channelContext = {
          __proto__: null,
          name: this.name,
          nesting: this.nesting,
          file: this.entryFile,
          type: this.reportedType,
        };
        let publishEnd = () => testChannel.end.publish(channelContext);
        let publishError = (err) => testChannel.error.publish({ __proto__: null, ...channelContext, error: err });

        try {
          const { ctx, args } = this.getRunArgs();

          let suiteFn = this.fn;
          if (testChannel.start.hasSubscribers) {
            const baseFn = this.fn;
            suiteFn = (...fnArgs) => testChannel.start.runStores(channelContext, () => {
              publishEnd = TestResource.bind(publishEnd);
              publishError = TestResource.bind(publishError);
              return ReflectApply(baseFn, this, fnArgs);
            });
          }

          const runArgs = [suiteFn, ctx];
          ArrayPrototypePushApply(runArgs, args);

          await ReflectApply(this.runInAsyncScope, this, runArgs);
        } catch (err) {
          if (testChannel.error.hasSubscribers) {
            publishError(err);
          }
          this.fail(new ERR_TEST_FAILURE(err, kTestCodeFailure));
        }

        this.#publishEnd = publishEnd;
        this.buildPhaseFinished = true;
      }

      #publishEnd = null;

      #publishSuiteEnd() {
        const publishEnd = this.#publishEnd;
        this.#publishEnd = null;
        if (publishEnd !== null && testChannel.end.hasSubscribers) {
          publishEnd();
        }
      }

      #ctx;
      getCtx() {
        this.#ctx ??= new TestContext(this);
        return this.#ctx;
      }

      getRunArgs() {
        const ctx = new SuiteContext(this);
        return { __proto__: null, ctx, args: [ctx] };
      }

      async filteredRun() {
        await this.buildSuite;
        return super.filteredRun();
      }

      async run() {
        this.computeInheritedHooks();
        const hookArgs = this.getRunArgs();

        let stopPromise;
        const after = runOnce(() => this.runHook('after', hookArgs), kRunOnceOptions);
        try {
          this.parent.activeSubtests++;
          await this.buildSuite;
          this.startTime = hrtime();

          if (this[kShouldAbort]()) {
            this.subtests = [];
            this.postRun();
            return;
          }

          if (this.parent.hooks.before.length > 0) {
            await this.parent.runHook('before', this.parent.getRunArgs());
          }

          await this.runHook('before', hookArgs);

          stopPromise = stopTest(this.timeout, this.signal);
          const subtests = this.skipped || this.error ? [] : this.subtests;
          const promise = SafePromiseAll(subtests, (subtests) => subtests.start());

          await SafePromiseRace([promise, stopPromise]);
          await after();

          this.pass();
        } catch (err) {
          try { await after(); } catch {  }
          if (isTestFailureError(err)) {
            this.fail(err);
          } else {
            this.fail(new ERR_TEST_FAILURE(err, kTestCodeFailure));
          }
        } finally {
          stopPromise?.[SymbolDispose]();
          this.#publishSuiteEnd();
        }

        this.postRun();
      }
    }

    function getFullName(test) {
      if (test === test.root) return test.name;

      let fullName = test.name;

      for (let t = test.parent; t !== t.root; t = t.parent) {
        fullName = `${t.name} > ${fullName}`;
      }

      return fullName;
    }

    module.exports = {
      kCancelledByParent,
      kSubtestsFailed,
      kTestCodeFailure,
      kTestTimeoutFailure,
      kAborted,
      kUnwrapErrors,
      Suite,
      Test,
    };
  },

  "internal/test_runner/tests_stream": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';
    const {
      ArrayPrototypePush,
      ArrayPrototypeShift,
      ArrayPrototypeSlice,
      NumberMAX_SAFE_INTEGER,
      Symbol,
    } = primordials;
    const Readable = require('internal/streams/readable');

    const kEmitMessage = Symbol('kEmitMessage');
    class TestsStream extends Readable {
      #buffer;
      #canPush;

      constructor() {
        super({
          __proto__: null,
          objectMode: true,
          highWaterMark: NumberMAX_SAFE_INTEGER,
        });
        this.#buffer = [];
        this.#canPush = true;
      }

      _read() {
        this.#canPush = true;

        while (this.#buffer.length > 0) {
          const obj = ArrayPrototypeShift(this.#buffer);

          if (!this.#tryPush(obj)) {
            return;
          }
        }
      }

      fail(nesting, loc, testNumber, name, details, directive, testId, parentId, tags) {
        this[kEmitMessage]('test:fail', {
          __proto__: null,
          name,
          nesting,
          testNumber,
          testId,
          parentId,
          details,
          tags: ArrayPrototypeSlice(tags),
          ...(details.classname && { __proto__: null, classname: details.classname }),
          ...loc,
          ...directive,
        });
      }

      ok(nesting, loc, testNumber, name, details, directive, testId, parentId, tags) {
        this[kEmitMessage]('test:pass', {
          __proto__: null,
          name,
          nesting,
          testNumber,
          testId,
          parentId,
          details,
          tags: ArrayPrototypeSlice(tags),
          ...(details.classname && { __proto__: null, classname: details.classname }),
          ...loc,
          ...directive,
        });
      }

      complete(nesting, loc, testNumber, name, details, directive, testId, parentId, tags) {
        this[kEmitMessage]('test:complete', {
          __proto__: null,
          name,
          nesting,
          testNumber,
          testId,
          parentId,
          details,
          tags: ArrayPrototypeSlice(tags),
          ...loc,
          ...directive,
        });
      }

      plan(nesting, loc, count) {
        this[kEmitMessage]('test:plan', {
          __proto__: null,
          nesting,
          count,
          ...loc,
        });
      }

      getSkip(reason = undefined) {
        return { __proto__: null, skip: reason ?? true };
      }

      getTodo(reason = undefined) {
        return { __proto__: null, todo: reason ?? true };
      }

      getXFail(expectation = undefined) {
        return { __proto__: null, expectFailure: expectation ?? true };
      }

      enqueue(nesting, loc, name, type, testId, parentId, tags) {
        this[kEmitMessage]('test:enqueue', {
          __proto__: null,
          nesting,
          name,
          type,
          testId,
          parentId,
          tags: ArrayPrototypeSlice(tags),
          ...loc,
        });
      }

      dequeue(nesting, loc, name, type, testId, parentId, tags) {
        this[kEmitMessage]('test:dequeue', {
          __proto__: null,
          nesting,
          name,
          type,
          testId,
          parentId,
          tags: ArrayPrototypeSlice(tags),
          ...loc,
        });
      }

      start(nesting, loc, name, testId, parentId, tags) {
        this[kEmitMessage]('test:start', {
          __proto__: null,
          nesting,
          name,
          testId,
          parentId,
          tags: ArrayPrototypeSlice(tags),
          ...loc,
        });
      }

      log(nesting, loc, message, data, name, testId, parentId) {
        this[kEmitMessage]('test:log', {
          __proto__: null,
          name,
          nesting,
          testId,
          parentId,
          message,
          data,
          ...loc,
        });
      }

      diagnostic(nesting, loc, message, level = 'info') {
        this[kEmitMessage]('test:diagnostic', {
          __proto__: null,
          nesting,
          message,
          level,
          ...loc,
        });
      }

      coverage(nesting, loc, summary) {
        this[kEmitMessage]('test:coverage', {
          __proto__: null,
          nesting,
          summary,
          ...loc,
        });
      }

      summary(nesting, file, success, counts, duration_ms) {
        this[kEmitMessage]('test:summary', {
          __proto__: null,
          success,
          counts,
          duration_ms,
          file,
        });
      }

      interrupted(tests) {
        this[kEmitMessage]('test:interrupted', {
          __proto__: null,
          tests,
        });
      }

      end() {
        this.#tryPush(null);
      }

      [kEmitMessage](type, data) {
        this.emit(type, data);

        this.#tryPush({ type, data });
      }

      #tryPush(message) {
        if (this.#canPush) {
          this.#canPush = this.push(message);
        } else {
          ArrayPrototypePush(this.#buffer, message);
        }

        return this.#canPush;
      }
    }

    module.exports = { TestsStream, kEmitMessage };
  },

  "internal/test_runner/utils": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';
    const {
      ArrayPrototypeFlatMap,
      ArrayPrototypeForEach,
      ArrayPrototypeJoin,
      ArrayPrototypeMap,
      ArrayPrototypePop,
      ArrayPrototypePush,
      ArrayPrototypeReduce,
      ArrayPrototypeSome,
      JSONParse,
      MathFloor,
      MathImul,
      MathMax,
      MathMin,
      MathRandom,
      NumberParseInt,
      NumberPrototypeToFixed,
      ObjectGetOwnPropertyDescriptor,
      PromiseWithResolvers,
      RegExp,
      RegExpPrototypeExec,
      SafeMap,
      SafePromiseAllReturnArrayLike,
      StringPrototypePadEnd,
      StringPrototypePadStart,
      StringPrototypeRepeat,
      StringPrototypeSlice,
      StringPrototypeSplit,
    } = primordials;

    const {
      parseTagFilterExpression,
    } = require('internal/test_runner/tag_filter');

    const { TestResource } = require('internal/test_runner/running');
    const { tracingChannel } = require('diagnostics_channel');
    const { relative, sep, resolve } = require('path');
    const { createWriteStream, readFileSync } = require('fs');
    const { pathToFileURL } = require('internal/url');
    const { getOptionValue } = require('internal/options');
    const { green, yellow, red, white, shouldColorize } = require('internal/util/colors');

    const {
      codes: {
        ERR_INVALID_ARG_VALUE,
        ERR_TEST_FAILURE,
      },
      kIsNodeError,
    } = require('internal/errors');
    const { compose } = require('stream');
    const {
      validateInteger,
      validateFunction,
      validateUint32,
    } = require('internal/validators');
    const { validatePath } = require('internal/fs/utils');
    const { emitExperimentalWarning, kEmptyObject } = require('internal/util');

    const coverageColors = {
      __proto__: null,
      high: green,
      medium: yellow,
      low: red,
    };

    const kMultipleCallbackInvocations = 'multipleCallbackInvocations';
    const kRegExpPattern = /^\/(.*)\/([a-z]*)$/;
    const kMaxRandomSeed = 0xFFFF_FFFF;

    const kPatterns = ['test', 'test/**/*', 'test-*', '*[._-]test'];
    const kFileExtensions = ['js', 'mjs', 'cjs'];
    if (getOptionValue('--strip-types')) {
      ArrayPrototypePush(kFileExtensions, 'ts', 'mts', 'cts');
    }
    const kDefaultPattern = `**/{${ArrayPrototypeJoin(kPatterns, ',')}}.{${ArrayPrototypeJoin(kFileExtensions, ',')}}`;

    function createDeferredCallback() {
      let calledCount = 0;
      const { promise, resolve, reject } = PromiseWithResolvers();
      const cb = (err) => {
        calledCount++;

        if (calledCount > 1) {
          if (calledCount === 2) {
            throw new ERR_TEST_FAILURE(
              'callback invoked multiple times',
              kMultipleCallbackInvocations,
            );
          }

          return;
        }

        if (err) {
          return reject(err);
        }

        resolve();
      };

      return { __proto__: null, promise, cb };
    }

    function isTestFailureError(err) {
      return err?.code === 'ERR_TEST_FAILURE' && kIsNodeError in err;
    }

    function convertStringToRegExp(str, name) {
      const match = RegExpPrototypeExec(kRegExpPattern, str);
      const pattern = match?.[1] ?? str;
      const flags = match?.[2] || '';

      try {
        return new RegExp(pattern, flags);
      } catch (err) {
        const msg = err?.message;

        throw new ERR_INVALID_ARG_VALUE(
          name,
          str,
          `is an invalid regular expression.${msg ? ` ${msg}` : ''}`,
        );
      }
    }

    const kBuiltinDestinations = new SafeMap([
      ['stdout', process.stdout],
      ['stderr', process.stderr],
    ]);

    const kBuiltinReporters = new SafeMap([
      ['spec', 'internal/test_runner/reporter/spec'],
      ['dot', 'internal/test_runner/reporter/dot'],
      ['tap', 'internal/test_runner/reporter/tap'],
      ['junit', 'internal/test_runner/reporter/junit'],
      ['lcov', 'internal/test_runner/reporter/lcov'],
    ]);

    const kDefaultReporter = 'spec';
    const kDefaultDestination = 'stdout';

    function createRandomSeed() {
      return MathFloor(MathRandom() * (kMaxRandomSeed + 1));
    }

    function createSeededGenerator(seed) {
      let state = seed >>> 0;
      return () => {
        state = (state + 0x6D2B79F5) | 0;
        let value = MathImul(state ^ state >>> 15, 1 | state);
        value ^= value + MathImul(value ^ value >>> 7, 61 | value);
        return ((value ^ value >>> 14) >>> 0) / 4_294_967_296;
      };
    }

    function tryBuiltinReporter(name) {
      const builtinPath = kBuiltinReporters.get(name);

      if (builtinPath === undefined) {
        return;
      }

      return require(builtinPath);
    }

    function shouldColorizeTestFiles(destinations) {

      return ArrayPrototypeSome(destinations, (_, index) => {
        const destination = kBuiltinDestinations.get(destinations[index]);
        return destination && shouldColorize(destination);
      });
    }

    function parsePreviousRuns(rerunFailuresFilePath) {
      let data;
      try {
        data = readFileSync(rerunFailuresFilePath, 'utf8');
      } catch (err) {
        if (err.code === 'ENOENT') {
          data = '[]';
        } else {
          throw err;
        }
      }
      return JSONParse(data);
    }

    async function getReportersMap(reporters, destinations) {
      return SafePromiseAllReturnArrayLike(reporters, async (name, i) => {
        const destination = kBuiltinDestinations.get(destinations[i]) ??
          createWriteStream(destinations[i], { __proto__: null, flush: true });

        let reporter = tryBuiltinReporter(name);

        if (reporter === undefined) {
          let parentURL;

          try {
            parentURL = pathToFileURL(process.cwd() + '/').href;
          } catch {
            parentURL = 'file:///';
          }

          const cascadedLoader = require('internal/modules/esm/loader').getOrInitializeCascadedLoader();
          reporter = await cascadedLoader.import(name, parentURL, { __proto__: null });
        }

        if (reporter?.default) {
          reporter = reporter.default;
        }

        if (reporter?.prototype && ObjectGetOwnPropertyDescriptor(reporter.prototype, 'constructor')) {
          reporter = new reporter();
        }

        if (!reporter) {
          throw new ERR_INVALID_ARG_VALUE('Reporter', name, 'is not a valid reporter');
        }

        return { __proto__: null, reporter, destination };
      });
    }

    const reporterScope = new TestResource('TestReporterScope');
    const testChannel = tracingChannel('node.test');
    let globalTestOptions;

    function parseCommandLine() {
      if (globalTestOptions) {
        return globalTestOptions;
      }

      const isTestRunner = getOptionValue('--test');
      const coverage = getOptionValue('--experimental-test-coverage');
      const coverageIncludeAll = getOptionValue('--test-coverage-include-all');
      const forceExit = getOptionValue('--test-force-exit');
      const sourceMaps = getOptionValue('--enable-source-maps');
      const updateSnapshots = getOptionValue('--test-update-snapshots');
      const watch = getOptionValue('--watch');
      const timeout = getOptionValue('--test-timeout') || Infinity;
      let randomize = getOptionValue('--test-randomize');
      const hasRandomSeedOption = getOptionValue('[has_test_random_seed]');
      const randomSeedOption = getOptionValue('--test-random-seed');
      let randomSeed;
      const rerunFailuresFilePath = getOptionValue('--test-rerun-failures');
      const isChildProcess = process.env.NODE_TEST_CONTEXT === 'child';
      const isChildProcessV8 = process.env.NODE_TEST_CONTEXT === 'child-v8';
      let globalSetupPath;
      let concurrency;
      let coverageExcludeGlobs;
      let coverageIncludeGlobs;
      let lineCoverage;
      let branchCoverage;
      let functionCoverage;
      let destinations;
      let isolation;
      let only = getOptionValue('--test-only');
      let reporters;
      let shard;
      let testNamePatterns = mapPatternFlagToRegExArray('--test-name-pattern');
      let testSkipPatterns = mapPatternFlagToRegExArray('--test-skip-pattern');
      let testTagFilters = null;
      let testTagFilterExpressions = null;

      if (isChildProcessV8) {
        kBuiltinReporters.set('v8-serializer', 'internal/test_runner/reporter/v8-serializer');
        reporters = ['v8-serializer'];
        destinations = [kDefaultDestination];
      } else if (isChildProcess) {
        reporters = ['tap'];
        destinations = [kDefaultDestination];
      } else {
        destinations = getOptionValue('--test-reporter-destination');
        reporters = getOptionValue('--test-reporter');
        globalSetupPath = getOptionValue('--test-global-setup');
        if (reporters.length === 0 && destinations.length === 0) {
          ArrayPrototypePush(reporters, kDefaultReporter);
        }

        if (reporters.length === 1 && destinations.length === 0) {
          ArrayPrototypePush(destinations, kDefaultDestination);
        }

        if (destinations.length !== reporters.length) {
          throw new ERR_INVALID_ARG_VALUE(
            '--test-reporter',
            reporters,
            'must match the number of specified \'--test-reporter-destination\'',
          );
        }
      }

      if (isTestRunner) {
        isolation = getOptionValue('--test-isolation');

        const tagFilterFlag = getOptionValue('--experimental-test-tag-filter');
        if (tagFilterFlag?.length > 0) {
          emitExperimentalWarning('Test tags');

          testTagFilterExpressions = tagFilterFlag;
          testTagFilters = ArrayPrototypeMap(
            tagFilterFlag,
            (expr, i) => parseTagFilterExpression(expr, `--experimental-test-tag-filter[${i}]`),
          );
        }

        if (isolation === 'none') {
          concurrency = 1;
        } else {
          concurrency = getOptionValue('--test-concurrency') || true;
          only = false;
          testNamePatterns = null;
          testSkipPatterns = null;
        }

        const shardOption = getOptionValue('--test-shard');
        if (shardOption) {
          if (!RegExpPrototypeExec(/^\d+\/\d+$/, shardOption)) {
            throw new ERR_INVALID_ARG_VALUE(
              '--test-shard',
              shardOption,
              'must be in the form of <index>/<total>',
            );
          }

          const indexAndTotal = StringPrototypeSplit(shardOption, '/', 2);
          shard = {
            __proto__: null,
            index: NumberParseInt(indexAndTotal[0], 10),
            total: NumberParseInt(indexAndTotal[1], 10),
          };
        }
      } else {
        concurrency = 1;
        const testNamePatternFlag = getOptionValue('--test-name-pattern');
        only = getOptionValue('--test-only');
        testNamePatterns = testNamePatternFlag?.length > 0 ?
          ArrayPrototypeMap(
            testNamePatternFlag,
            (re) => convertStringToRegExp(re, '--test-name-pattern'),
          ) : null;
        const testSkipPatternFlag = getOptionValue('--test-skip-pattern');
        testSkipPatterns = testSkipPatternFlag?.length > 0 ?
          ArrayPrototypeMap(testSkipPatternFlag, (re) => convertStringToRegExp(re, '--test-skip-pattern')) : null;
        const tagFilterFlag = getOptionValue('--experimental-test-tag-filter');
        if (tagFilterFlag?.length > 0) {
          emitExperimentalWarning('Test tags');
          testTagFilterExpressions = tagFilterFlag;
          testTagFilters = ArrayPrototypeMap(
            tagFilterFlag,
            (expr, i) => parseTagFilterExpression(expr, `--experimental-test-tag-filter[${i}]`),
          );
        }
      }

      if (coverage) {
        coverageExcludeGlobs = getOptionValue('--test-coverage-exclude');
        if (!coverageExcludeGlobs || coverageExcludeGlobs.length === 0) {

          coverageExcludeGlobs = [kDefaultPattern];
        }
        coverageIncludeGlobs = getOptionValue('--test-coverage-include');

        branchCoverage = getOptionValue('--test-coverage-branches');
        lineCoverage = getOptionValue('--test-coverage-lines');
        functionCoverage = getOptionValue('--test-coverage-functions');

        validateInteger(branchCoverage, '--test-coverage-branches', 0, 100);
        validateInteger(lineCoverage, '--test-coverage-lines', 0, 100);
        validateInteger(functionCoverage, '--test-coverage-functions', 0, 100);
      }

      if (rerunFailuresFilePath) {
        validatePath(rerunFailuresFilePath, '--test-rerun-failures');
      }

      if (hasRandomSeedOption) {
        validateUint32(randomSeedOption, '--test-random-seed');
        randomSeed = randomSeedOption;
        randomize = true;
      }

      const setup = reporterScope.bind(async (rootReporter) => {
        const reportersMap = await getReportersMap(reporters, destinations);
        for (let i = 0; i < reportersMap.length; i++) {
          const { reporter, destination } = reportersMap[i];
          compose(rootReporter, reporter).pipe(destination);
        }

        reporterScope.reporters = reportersMap;
      });

      globalTestOptions = {
        __proto__: null,
        isTestRunner,
        concurrency,
        coverage,
        coverageIncludeAll,
        coverageExcludeGlobs,
        coverageIncludeGlobs,
        destinations,
        forceExit,
        isolation,
        branchCoverage,
        functionCoverage,
        lineCoverage,
        only,
        reporters,
        setup,
        globalSetupPath,
        shard,
        sourceMaps,
        testNamePatterns,
        testSkipPatterns,
        testTagFilterExpressions,
        testTagFilters,
        timeout,
        updateSnapshots,
        watch,
        randomize,
        randomSeed,
        rerunFailuresFilePath,
      };

      return globalTestOptions;
    }

    function mapPatternFlagToRegExArray(flagName) {
      const patterns = getOptionValue(flagName);

      if (patterns?.length > 0) {
        return ArrayPrototypeMap(patterns, (re) => convertStringToRegExp(re, flagName));
      }

      return null;
    }

    function countCompletedTest(test, harness = test.root.harness) {
      if (test.nesting === 0) {
        harness.counters.topLevel++;
      }
      if (test.reportedType === 'suite') {
        harness.counters.suites++;
        if (!test.passed && !test.isTodo) {
          harness.success = false;
        }
        return;
      }

      if (test.skipped) {
        harness.counters.skipped++;
      } else if (test.isTodo) {
        harness.counters.todo++;
      } else if (test.cancelled) {
        harness.counters.cancelled++;
        harness.success = false;
      } else if (!test.passed) {
        harness.counters.failed++;
        harness.success = false;
      } else {
        harness.counters.passed++;
      }
      harness.counters.tests++;
    }

    const memo = new SafeMap();
    function addTableLine(prefix, width) {
      const key = `${prefix}-${width}`;
      let value = memo.get(key);
      if (value === undefined) {
        value = `${prefix}${StringPrototypeRepeat('-', width)}\n`;
        memo.set(key, value);
      }

      return value;
    }

    const kHorizontalEllipsis = '\u2026';
    function truncateStart(string, width) {
      return string.length > width ? `${kHorizontalEllipsis}${StringPrototypeSlice(string, string.length - width + 1)}` : string;
    }

    function truncateEnd(string, width) {
      return string.length > width ? `${StringPrototypeSlice(string, 0, width - 1)}${kHorizontalEllipsis}` : string;
    }

    function formatLinesToRanges(values) {
      return ArrayPrototypeMap(ArrayPrototypeReduce(values, (prev, current, index, array) => {
        if ((index > 0) && ((current - array[index - 1]) === 1)) {
          prev[prev.length - 1][1] = current;
        } else {
          prev.push([current]);
        }
        return prev;
      }, []), (range) => ArrayPrototypeJoin(range, '-'));
    }

    function getUncoveredLines(lines) {
      return ArrayPrototypeFlatMap(lines, (line) => (line.count === 0 ? line.line : []));
    }

    function formatUncoveredLines(lines, table) {
      if (table) return ArrayPrototypeJoin(formatLinesToRanges(lines), ' ');
      return ArrayPrototypeJoin(lines, ', ');
    }

    const kColumns = ['line %', 'branch %', 'funcs %'];
    const kColumnsKeys = ['coveredLinePercent', 'coveredBranchPercent', 'coveredFunctionPercent'];
    const kSeparator = ' | ';

    function buildFileTree(summary) {
      const tree = { __proto__: null };
      let treeDepth = 1;
      let longestFile = 0;

      ArrayPrototypeForEach(summary.files, (file) => {
        let longestPart = 0;
        const parts = StringPrototypeSplit(relative(summary.workingDirectory, file.path), sep);
        let current = tree;

        ArrayPrototypeForEach(parts, (part, index) => {
          current[part] ||= { __proto__: null };
          current = current[part];

          if (index === parts.length - 1) {
            current.file = file;
          }

          longestPart = MathMax(longestPart, part.length);
        });

        treeDepth = MathMax(treeDepth, parts.length);
        longestFile = MathMax(longestPart, longestFile);
      });

      return { __proto__: null, tree, treeDepth, longestFile };
    }

    function getCoverageReport(pad, summary, symbol, color, table) {
      const prefix = `${pad}${symbol}`;
      let report = `${color}${prefix}start of coverage report\n`;

      let filePadLength;
      let columnPadLengths = [];
      let uncoveredLinesPadLength;
      let tableWidth;

      const { tree, treeDepth, longestFile } = buildFileTree(summary);
      if (table) {

        filePadLength = table && longestFile;
        filePadLength += (treeDepth - 1);
        if (color) {
          filePadLength += 2;
        }
        filePadLength = MathMax(filePadLength, 'all files'.length);
        if (filePadLength > (process.stdout.columns / 2)) {
          filePadLength = MathFloor(process.stdout.columns / 2);
        }
        const fileWidth = filePadLength + 2;

        columnPadLengths = ArrayPrototypeMap(kColumns, (column) => (table ? MathMax(column.length, 6) : 0));
        const columnsWidth = ArrayPrototypeReduce(columnPadLengths, (acc, columnPadLength) => acc + columnPadLength + 3, 0);

        uncoveredLinesPadLength = table && ArrayPrototypeReduce(summary.files, (acc, file) =>
          MathMax(acc, formatUncoveredLines(getUncoveredLines(file.lines), table).length), 0);
        uncoveredLinesPadLength = MathMax(uncoveredLinesPadLength, 'uncovered lines'.length);
        const uncoveredLinesWidth = uncoveredLinesPadLength + 2;

        tableWidth = fileWidth + columnsWidth + uncoveredLinesWidth;

        const availableWidth = (process.stdout.columns || Infinity) - prefix.length;
        const columnsExtras = tableWidth - availableWidth;
        if (table && columnsExtras > 0) {
          filePadLength = MathMin(availableWidth * 0.5, filePadLength);
          uncoveredLinesPadLength = MathMax(availableWidth - columnsWidth - (filePadLength + 2) - 2, 1);
          tableWidth = availableWidth;
        } else {
          uncoveredLinesPadLength = Infinity;
        }
      }

      function getCell(string, width, pad, truncate, coverage) {
        if (!table) return string;

        let result = string;
        if (pad) result = pad(result, width);
        if (truncate) result = truncate(result, width);
        if (color && coverage !== undefined) {
          if (coverage > 90) return `${coverageColors.high}${result}${color}`;
          if (coverage > 50) return `${coverageColors.medium}${result}${color}`;
          return `${coverageColors.low}${result}${color}`;
        }
        return result;
      }

      function writeReportLine({ file, depth = 0, coveragesColumns, fileCoverage, uncoveredLines }) {
        const fileColumn = `${prefix}${StringPrototypeRepeat(' ', depth)}${getCell(file, filePadLength - depth, StringPrototypePadEnd, truncateStart, fileCoverage)}`;
        const coverageColumns = ArrayPrototypeJoin(ArrayPrototypeMap(coveragesColumns, (coverage, j) => {
          const coverageText = typeof coverage === 'number' ? NumberPrototypeToFixed(coverage, 2) : coverage;
          return getCell(coverageText, columnPadLengths[j], StringPrototypePadStart, false, coverage);
        }), kSeparator);

        const uncoveredLinesColumn = getCell(uncoveredLines, uncoveredLinesPadLength, false, truncateEnd);

        return `${fileColumn}${kSeparator}${coverageColumns}${kSeparator}${uncoveredLinesColumn}\n`;
      }

      function printCoverageBodyTree(tree, depth = 0) {
        for (const key in tree) {
          if (tree[key].file?.path) {
            const file = tree[key].file;
            const fileName = ArrayPrototypePop(StringPrototypeSplit(file.path, sep));

            let fileCoverage = 0;
            const coverages = ArrayPrototypeMap(kColumnsKeys, (columnKey) => {
              const percent = file[columnKey];
              fileCoverage += percent;
              return percent;
            });
            fileCoverage /= kColumnsKeys.length;

            const uncoveredLines = formatUncoveredLines(getUncoveredLines(file.lines), table);

            report += writeReportLine({
              __proto__: null,
              file: fileName,
              depth: depth,
              coveragesColumns: coverages,
              fileCoverage: fileCoverage,
              uncoveredLines: uncoveredLines,
            });
          } else {
            report += writeReportLine({
              __proto__: null,
              file: key,
              depth: depth,
              coveragesColumns: ArrayPrototypeMap(columnPadLengths, () => ''),
              fileCoverage: undefined,
              uncoveredLines: '',
            });
            printCoverageBodyTree(tree[key], depth + 1);
          }
        }
      }

      if (table) report += addTableLine(prefix, tableWidth);

      report += writeReportLine({
        __proto__: null,
        file: 'file',
        coveragesColumns: kColumns,
        fileCoverage: undefined,
        uncoveredLines: 'uncovered lines',
      });

      if (table) report += addTableLine(prefix, tableWidth);

      printCoverageBodyTree(tree);

      if (table) report += addTableLine(prefix, tableWidth);

      const allFilesCoverages = ArrayPrototypeMap(kColumnsKeys, (columnKey) => summary.totals[columnKey]);
      report += writeReportLine({
        __proto__: null,
        file: 'all files',
        coveragesColumns: allFilesCoverages,
        fileCoverage: undefined,
        uncoveredLines: '',
      });

      if (table) report += addTableLine(prefix, tableWidth);

      report += `${prefix}end of coverage report\n`;
      if (color) {
        report += white;
      }
      return report;
    }

    async function setupGlobalSetupTeardownFunctions(globalSetupPath, cwd) {
      let globalSetupFunction;
      let globalTeardownFunction;
      if (globalSetupPath) {
        validatePath(globalSetupPath, 'options.globalSetupPath');
        const fileURL = pathToFileURL(resolve(cwd, globalSetupPath));
        const cascadedLoader = require('internal/modules/esm/loader').getOrInitializeCascadedLoader();
        const globalSetupModule = await cascadedLoader
          .import(fileURL, pathToFileURL(cwd + sep).href, kEmptyObject);
        if (globalSetupModule.globalSetup) {
          validateFunction(globalSetupModule.globalSetup, 'globalSetupModule.globalSetup');
          globalSetupFunction = globalSetupModule.globalSetup;
        }
        if (globalSetupModule.globalTeardown) {
          validateFunction(globalSetupModule.globalTeardown, 'globalSetupModule.globalTeardown');
          globalTeardownFunction = globalSetupModule.globalTeardown;
        }
      }
      return { __proto__: null, globalSetupFunction, globalTeardownFunction };
    }

    module.exports = {
      convertStringToRegExp,
      countCompletedTest,
      createRandomSeed,
      createSeededGenerator,
      createDeferredCallback,
      isTestFailureError,
      kDefaultPattern,
      kMaxRandomSeed,
      parseCommandLine,
      reporterScope,
      shouldColorizeTestFiles,
      getCoverageReport,
      setupGlobalSetupTeardownFunctions,
      parsePreviousRuns,
      testChannel,
    };
  },

  "internal/test_runner/mock/loader": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';
    const {
      JSONStringify,
      SafeMap,
    } = primordials;

    const kMockSearchParam = 'node-test-mock';
    const kBadExportsMessage = 'Cannot create mock because named exports ' +
      'cannot be applied to the provided default export.';

    const { URL, URLParse } = require('internal/url');
    let debug = require('internal/util/debuglog').debuglog('test_runner', (fn) => {
      debug = fn;
    });

    const mocks = new SafeMap();

    function resolve(specifier, context, nextResolve) {
      debug('resolve hook entry, specifier = "%s", context = %o', specifier, context);

      const nextResolveResult = nextResolve(specifier, context);
      const mockSpecifier = nextResolveResult.url;

      const mock = mocks.get(mockSpecifier);
      debug('resolve hook, specifier = "%s", mock = %o', specifier, mock);

      if (mock?.active !== true) {
        return nextResolveResult;
      }

      const url = new URL(mockSpecifier);
      url.searchParams.set(kMockSearchParam, mock.localVersion);

      if (!mock.cache) {

        mock.localVersion++;
      }

      const { href } = url;
      debug('resolve hook finished, url = "%s"', href);
      return { __proto__: null, url: href, format: nextResolveResult.format };
    }

    function load(url, context, nextLoad) {
      debug('load hook entry, url = "%s", context = %o', url, context);
      const parsedURL = URLParse(url);
      if (parsedURL) {
        parsedURL.searchParams.delete(kMockSearchParam);
      }

      const baseURL = parsedURL ? parsedURL.href : url;
      const mock = mocks.get(baseURL);

      const original = nextLoad(url, context);
      debug('load hook, mock = %o', mock);
      if (mock?.active !== true) {
        return original;
      }

      let format = original.format;
      switch (original.format) {
        case 'builtin':
        case 'commonjs-sync':
        case 'require-commonjs':
          format = 'commonjs';
          break;
        case 'json':
          format = 'module';
          break;
      }

      const result = {
        __proto__: null,
        format,
        shortCircuit: true,
        source: createSourceFromMock(mock, format),
      };

      debug('load hook finished, result = %o', result);
      return result;
    }

    function createSourceFromMock(mock, format) {

      const { exportNames, hasDefaultExport, url } = mock;
      const useESM = format === 'module' || format === 'module-typescript';
      const source = `${testImportSource(useESM)}
if (!$__test.mock._mockExports.has(${JSONStringify(url)})) {
  throw new Error(${JSONStringify(`mock exports not found for "${url}"`)});
}

const $__exports = $__test.mock._mockExports.get(${JSONStringify(url)});
${defaultExportSource(useESM, hasDefaultExport)}
${namedExportsSource(useESM, exportNames)}
`;

      return source;
    }

    function testImportSource(useESM) {
      if (useESM) {
        return "import $__test from 'node:test';";
      }

      return "const $__test = require('node:test');";
    }

    function defaultExportSource(useESM, hasDefaultExport) {
      if (!hasDefaultExport) {
        return '';
      } else if (useESM) {
        return 'export default $__exports.moduleExports.default;';
      }

      return 'module.exports = $__exports.moduleExports.default;';
    }

    function namedExportsSource(useESM, exportNames) {
      let source = '';

      if (!useESM && exportNames.length > 0) {
        source += `
if (module.exports === null || typeof module.exports !== 'object') {
  throw new Error('${JSONStringify(kBadExportsMessage)}');
}
`;
      }

      for (let i = 0; i < exportNames.length; ++i) {
        const name = exportNames[i];

        if (useESM) {
          source += `export let ${name} = $__exports.moduleExports[${JSONStringify(name)}];\n`;
        } else {
          source += `module.exports[${JSONStringify(name)}] = $__exports.moduleExports[${JSONStringify(name)}];\n`;
        }
      }

      return source;
    }

    module.exports = {
      hooks: { __proto__: null, load, resolve },
      mocks,
      constants: {
        __proto__: null,
        kBadExportsMessage,
        kMockSearchParam,
      },
    };
  },

  "internal/test_runner/mock/mock": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';
    const {
      ArrayPrototypeFilter,
      ArrayPrototypePush,
      ArrayPrototypeSlice,
      Error,
      FunctionPrototypeBind,
      FunctionPrototypeCall,
      ObjectAssign,
      ObjectDefineProperties,
      ObjectDefineProperty,
      ObjectGetOwnPropertyDescriptor,
      ObjectGetOwnPropertyDescriptors,
      ObjectGetPrototypeOf,
      ObjectKeys,
      ObjectSetPrototypeOf,
      ObjectValues,
      Proxy,
      ReflectApply,
      ReflectConstruct,
      ReflectGet,
      SafeMap,
      StringPrototypeIncludes,
      StringPrototypeSlice,
      StringPrototypeStartsWith,
    } = primordials;
    const {
      codes: {
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_ARG_VALUE,
        ERR_INVALID_STATE,
      },
    } = require('internal/errors');
    const esmLoader = require('internal/modules/esm/loader');
    const { getOptionValue } = require('internal/options');
    const {
      fileURLToPath,
      isURL,
      pathToFileURL,
      URLParse,
    } = require('internal/url');
    const {
      deprecateProperty,
      emitExperimentalWarning,
      getStructuredStack,
      kEmptyObject,
    } = require('internal/util');
    let debug = require('internal/util/debuglog').debuglog('test_runner', (fn) => {
      debug = fn;
    });
    const {
      validateBoolean,
      validateFunction,
      validateInteger,
      validateObject,
      validateOneOf,
    } = require('internal/validators');
    const { MockTimers } = require('internal/test_runner/mock/mock_timers');
    const {
      Module,
    } = require('internal/modules/cjs/loader');
    const {
      _load,
      _nodeModulePaths,
      _resolveFilename,
      isBuiltin,
    } = Module;
    function kDefaultFunction() {}
    const enableModuleMocking = getOptionValue('--experimental-test-module-mocks');
    const kSupportedFormats = [
      'builtin',
      'commonjs-typescript',
      'commonjs',
      'json',
      'module-typescript',
      'module',
    ];
    let sharedModuleState;
    const deprecateNamedExports = deprecateProperty(
      'namedExports',
      'mock.module(): options.namedExports is deprecated. Use options.exports instead.',
    );
    const deprecateDefaultExport = deprecateProperty(
      'defaultExport',
      'mock.module(): options.defaultExport is deprecated. Use options.exports.default instead.',
    );
    const {
      hooks: mockHooks,
      mocks,
      constants: { kBadExportsMessage, kMockSearchParam },
    } = require('internal/test_runner/mock/loader');

    class MockFunctionContext {
      #calls;
      #mocks;
      #implementation;
      #restore;
      #times;

      constructor(implementation, restore, times) {
        this.#calls = [];
        this.#mocks = new SafeMap();
        this.#implementation = implementation;
        this.#restore = restore;
        this.#times = times;
      }

      get calls() {
        return ArrayPrototypeSlice(this.#calls, 0);
      }

      callCount() {
        return this.#calls.length;
      }

      mockImplementation(implementation) {
        validateFunction(implementation, 'implementation');
        this.#implementation = implementation;
      }

      mockImplementationOnce(implementation, onCall) {
        validateFunction(implementation, 'implementation');
        const nextCall = this.#calls.length;
        const call = onCall ?? nextCall;
        validateInteger(call, 'onCall', nextCall);
        this.#mocks.set(call, implementation);
      }

      restore() {
        const { descriptor, object, original, methodName } = this.#restore;

        if (typeof methodName === 'string') {

          ObjectDefineProperty(object, methodName, { __proto__: null, ...descriptor });
        } else {

          this.#implementation = original;
        }
      }

      resetCalls() {
        this.#calls = [];
      }

      trackCall(call) {
        ArrayPrototypePush(this.#calls, call);
      }

      nextImpl() {
        const nextCall = this.#calls.length;
        const mock = this.#mocks.get(nextCall);
        const impl = mock ?? this.#implementation;

        if (nextCall + 1 === this.#times) {
          this.restore();
        }

        this.#mocks.delete(nextCall);
        return impl;
      }
    }

    const {
      nextImpl,
      restore: restoreFn,
      trackCall,
    } = MockFunctionContext.prototype;
    delete MockFunctionContext.prototype.trackCall;
    delete MockFunctionContext.prototype.nextImpl;

    class MockModuleContext {
      #restore;
      #sharedState;

      constructor({
        baseURL,
        cache,
        caller,
        cjsPath,
        format,
        fullPath,
        moduleExports,
        sharedState,
        specifier,
      }) {
        const config = {
          __proto__: null,
          cache,
          moduleExports,
          caller,
        };

        sharedState.mockMap.set(baseURL, config);
        sharedState.mockMap.set(fullPath, config);

        if (cjsPath !== null && cjsPath !== fullPath) {
          sharedState.mockMap.set(cjsPath, config);
        }

        this.#sharedState = sharedState;
        this.#restore = {
          __proto__: null,
          baseURL,
          cached: fullPath in Module._cache,
          cjsPath,
          cjsCached: cjsPath !== null && cjsPath !== fullPath &&
            cjsPath in Module._cache,
          cjsValue: cjsPath !== null && cjsPath !== fullPath ?
            Module._cache[cjsPath] : undefined,
          format,
          fullPath,
          value: Module._cache[fullPath],
        };

        const mock = mocks.get(baseURL);

        if (mock?.active) {
          debug('already mocking "%s"', baseURL);
          throw new ERR_INVALID_STATE(
            `Cannot mock '${specifier}'. The module is already mocked.`,
          );
        } else {
          const localVersion = mock?.localVersion ?? 0;

          debug('new mock version %d for "%s"', localVersion, baseURL);
          mocks.set(baseURL, {
            __proto__: null,
            url: baseURL,
            cache,
            exportNames: ArrayPrototypeFilter(ObjectKeys(moduleExports), (k) => k !== 'default'),
            hasDefaultExport: 'default' in moduleExports,
            format,
            localVersion,
            active: true,
          });
        }

        delete Module._cache[fullPath];
        if (cjsPath !== null && cjsPath !== fullPath) {
          delete Module._cache[cjsPath];
        }
        sharedState.mockExports.set(baseURL, {
          __proto__: null,
          moduleExports,
        });
      }

      restore() {
        if (this.#restore === undefined) {
          return;
        }

        delete Module._cache[this.#restore.fullPath];

        if (this.#restore.cached) {
          Module._cache[this.#restore.fullPath] = this.#restore.value;
        }

        if (this.#restore.cjsPath !== null &&
            this.#restore.cjsPath !== this.#restore.fullPath) {
          delete Module._cache[this.#restore.cjsPath];
          if (this.#restore.cjsCached) {
            Module._cache[this.#restore.cjsPath] = this.#restore.cjsValue;
          }
        }

        const mock = mocks.get(this.#restore.baseURL);

        if (mock !== undefined) {
          mock.active = false;
          mock.localVersion++;
        }

        this.#sharedState.mockMap.delete(this.#restore.baseURL);
        this.#sharedState.mockMap.delete(this.#restore.fullPath);
        if (this.#restore.cjsPath !== null &&
            this.#restore.cjsPath !== this.#restore.fullPath) {
          this.#sharedState.mockMap.delete(this.#restore.cjsPath);
        }
        this.#restore = undefined;
      }
    }

    const { restore: restoreModule } = MockModuleContext.prototype;

    class MockPropertyContext {
      #object;
      #propertyName;
      #value;
      #originalValue;
      #descriptor;
      #accesses;
      #onceValues;

      constructor(object, propertyName, value) {
        this.#onceValues = new SafeMap();
        this.#accesses = [];
        this.#object = object;
        this.#propertyName = propertyName;
        this.#originalValue = object[propertyName];
        this.#value = arguments.length > 2 ? value : this.#originalValue;
        this.#descriptor = ObjectGetOwnPropertyDescriptor(object, propertyName);
        if (!this.#descriptor) {
          throw new ERR_INVALID_ARG_VALUE(
            'propertyName', propertyName, 'is not a property of the object',
          );
        }

        const { configurable, enumerable } = this.#descriptor;
        ObjectDefineProperty(object, propertyName, {
          __proto__: null,
          configurable,
          enumerable,
          get: () => {
            const nextValue = this.#getAccessValue(this.#value);
            const access = {
              __proto__: null,
              type: 'get',
              value: nextValue,

              stack: new Error(),
            };
            ArrayPrototypePush(this.#accesses, access);
            return nextValue;
          },
          set: this.mockImplementation.bind(this),
        });
      }

      get accesses() {
        return ArrayPrototypeSlice(this.#accesses, 0);
      }

      accessCount() {
        return this.#accesses.length;
      }

      mockImplementation(value) {
        if (!this.#descriptor.writable) {
          throw new ERR_INVALID_ARG_VALUE(
            'propertyName', this.#propertyName, 'cannot be set',
          );
        }
        const nextValue = this.#getAccessValue(value);
        const access = {
          __proto__: null,
          type: 'set',
          value: nextValue,

          stack: new Error(),
        };
        ArrayPrototypePush(this.#accesses, access);
        this.#value = nextValue;
      }

      #getAccessValue(value) {
        const accessIndex = this.#accesses.length;
        let accessValue;
        if (this.#onceValues.has(accessIndex)) {
          accessValue = this.#onceValues.get(accessIndex);
          this.#onceValues.delete(accessIndex);
        } else {
          accessValue = value;
        }
        return accessValue;
      }

      mockImplementationOnce(value, onAccess) {
        const nextAccess = this.#accesses.length;
        const accessIndex = onAccess ?? nextAccess;
        validateInteger(accessIndex, 'onAccess', nextAccess);
        this.#onceValues.set(accessIndex, value);
      }

      resetAccesses() {
        this.#accesses = [];
      }

      restore() {
        ObjectDefineProperty(this.#object, this.#propertyName, {
          __proto__: null,
          ...this.#descriptor,
          value: this.#originalValue,
        });
      }
    }

    const { restore: restoreProperty } = MockPropertyContext.prototype;

    class MockTracker {
      #mocks = [];
      #timers;

      get timers() {
        this.#timers ??= new MockTimers();
        return this.#timers;
      }

      fn(
        original = function() {},
        implementation = original,
        options = kEmptyObject,
      ) {
        if (original !== null && typeof original === 'object') {
          options = original;
          original = function() {};
          implementation = original;
        } else if (implementation !== null && typeof implementation === 'object') {
          options = implementation;
          implementation = original;
        }

        validateFunction(original, 'original');
        validateFunction(implementation, 'implementation');
        validateObject(options, 'options');
        const { times = Infinity } = options;
        validateTimes(times, 'options.times');
        const ctx = new MockFunctionContext(implementation, { __proto__: null, original }, times);
        return this.#setupMock(ctx, original);
      }

      method(
        objectOrFunction,
        methodName,
        implementation = kDefaultFunction,
        options = kEmptyObject,
      ) {
        validateStringOrSymbol(methodName, 'methodName');
        if (typeof objectOrFunction !== 'function') {
          validateObject(objectOrFunction, 'object');
        }

        if (implementation !== null && typeof implementation === 'object') {
          options = implementation;
          implementation = kDefaultFunction;
        }

        validateFunction(implementation, 'implementation');
        validateObject(options, 'options');

        const {
          getter = false,
          setter = false,
          times = Infinity,
        } = options;

        validateBoolean(getter, 'options.getter');
        validateBoolean(setter, 'options.setter');
        validateTimes(times, 'options.times');

        if (setter && getter) {
          throw new ERR_INVALID_ARG_VALUE(
            'options.setter', setter, "cannot be used with 'options.getter'",
          );
        }
        const descriptor = findMethodOnPrototypeChain(objectOrFunction, methodName);

        let original;

        if (getter) {
          original = descriptor?.get;
        } else if (setter) {
          original = descriptor?.set;
        } else {
          original = descriptor?.value;
        }

        if (typeof original !== 'function') {
          throw new ERR_INVALID_ARG_VALUE(
            'methodName', original, 'must be a method',
          );
        }

        const restore = { __proto__: null, descriptor, object: objectOrFunction, methodName };
        const impl = implementation === kDefaultFunction ?
          original : implementation;
        const ctx = new MockFunctionContext(impl, restore, times);
        const mock = this.#setupMock(ctx, original);
        const mockDescriptor = {
          __proto__: null,
          configurable: descriptor.configurable,
          enumerable: descriptor.enumerable,
        };

        if (getter) {
          mockDescriptor.get = mock;
          mockDescriptor.set = descriptor.set;
        } else if (setter) {
          mockDescriptor.get = descriptor.get;
          mockDescriptor.set = mock;
        } else {
          mockDescriptor.writable = descriptor.writable;
          mockDescriptor.value = mock;
        }

        ObjectDefineProperty(objectOrFunction, methodName, mockDescriptor);

        return mock;
      }

      getter(
        object,
        methodName,
        implementation = kDefaultFunction,
        options = kEmptyObject,
      ) {
        if (implementation !== null && typeof implementation === 'object') {
          options = implementation;
          implementation = kDefaultFunction;
        } else {
          validateObject(options, 'options');
        }

        const { getter = true } = options;

        if (getter === false) {
          throw new ERR_INVALID_ARG_VALUE(
            'options.getter', getter, 'cannot be false',
          );
        }

        return this.method(object, methodName, implementation, {
          __proto__: null,
          ...options,
          getter,
        });
      }

      setter(
        object,
        methodName,
        implementation = kDefaultFunction,
        options = kEmptyObject,
      ) {
        if (implementation !== null && typeof implementation === 'object') {
          options = implementation;
          implementation = kDefaultFunction;
        } else {
          validateObject(options, 'options');
        }

        const { setter = true } = options;

        if (setter === false) {
          throw new ERR_INVALID_ARG_VALUE(
            'options.setter', setter, 'cannot be false',
          );
        }

        return this.method(object, methodName, implementation, {
          __proto__: null,
          ...options,
          setter,
        });
      }

      module(specifier, options = kEmptyObject) {
        emitExperimentalWarning('Module mocking');
        if (typeof specifier !== 'string') {
          if (!isURL(specifier))
            throw new ERR_INVALID_ARG_TYPE('specifier', ['string', 'URL'], specifier);
          specifier = `${specifier}`;
        }
        validateObject(options, 'options');
        debug('module mock entry, specifier = "%s", options = %o', specifier, options);

        const {
          cache,
          moduleExports,
        } = normalizeModuleMockOptions(options);

        const sharedState = setupSharedModuleState();
        const mockSpecifier = StringPrototypeStartsWith(specifier, 'node:') ?
          StringPrototypeSlice(specifier, 5) : specifier;

        const filename = getStructuredStack()[3]?.getFileName();

        const hasFileProtocol = StringPrototypeStartsWith(filename, 'file://');
        const caller = hasFileProtocol ? filename : pathToFileURL(filename).href;
        const request = { __proto__: null, specifier: mockSpecifier, attributes: kEmptyObject };
        const { format, url } = sharedState.moduleLoader.resolveSync(caller, request);
        debug('module mock, url = "%s", format = "%s", caller = "%s"', url, format, caller);
        if (format) {
          validateOneOf(format, 'format', kSupportedFormats);
        }
        const baseURL = URLParse(url);

        if (!baseURL) {
          throw new ERR_INVALID_ARG_VALUE(
            'specifier', specifier, 'cannot compute URL',
          );
        }

        if (baseURL.searchParams.has(kMockSearchParam)) {
          throw new ERR_INVALID_STATE(
            `Cannot mock '${specifier}'. The module is already mocked.`,
          );
        }

        const fullPath = StringPrototypeStartsWith(url, 'file://') ?
          fileURLToPath(url) : null;

        const cjsPath = resolveAsCJS(mockSpecifier, caller, fullPath);
        const ctx = new MockModuleContext({
          __proto__: null,
          baseURL: baseURL.href,
          cache,
          caller,
          cjsPath,
          format,
          fullPath,
          moduleExports,
          sharedState,
          specifier: mockSpecifier,
        });

        ArrayPrototypePush(this.#mocks, {
          __proto__: null,
          ctx,
          restore: restoreModule,
        });
        return ctx;
      }

      property(
        object,
        propertyName,
        value,
      ) {
        validateObject(object, 'object');
        validateStringOrSymbol(propertyName, 'propertyName');

        const ctx = arguments.length > 2 ?
          new MockPropertyContext(object, propertyName, value) :
          new MockPropertyContext(object, propertyName);
        ArrayPrototypePush(this.#mocks, {
          __proto__: null,
          ctx,
          restore: restoreProperty,
        });

        return new Proxy(object, {
          __proto__: null,
          get(target, property, receiver) {
            if (property === 'mock') {
              return ctx;
            }
            return ReflectGet(target, property, receiver);
          },
        });
      }

      reset() {
        this.restoreAll();
        this.#timers?.reset();
        this.#mocks = [];
      }

      restoreAll() {
        for (let i = 0; i < this.#mocks.length; i++) {
          const { ctx, restore } = this.#mocks[i];

          FunctionPrototypeCall(restore, ctx);
        }
      }

      #setupMock(ctx, fnToMatch) {
        const mock = new Proxy(fnToMatch, {
          __proto__: null,
          apply(_fn, thisArg, argList) {
            const fn = FunctionPrototypeCall(nextImpl, ctx);
            let result;
            let error;

            try {
              result = ReflectApply(fn, thisArg, argList);
            } catch (err) {
              error = err;
              throw err;
            } finally {
              FunctionPrototypeCall(trackCall, ctx, {
                __proto__: null,
                arguments: argList,
                error,
                result,

                stack: new Error(),
                target: undefined,
                this: thisArg,
              });
            }

            return result;
          },
          construct(target, argList, newTarget) {
            const realTarget = FunctionPrototypeCall(nextImpl, ctx);
            let result;
            let error;

            try {
              result = ReflectConstruct(realTarget, argList, newTarget);
            } catch (err) {
              error = err;
              throw err;
            } finally {
              FunctionPrototypeCall(trackCall, ctx, {
                __proto__: null,
                arguments: argList,
                error,
                result,

                stack: new Error(),
                target,
                this: result,
              });
            }

            return result;
          },
          get(target, property, receiver) {
            if (property === 'mock') {
              return ctx;
            }

            return ReflectGet(target, property, receiver);
          },
        });

        ArrayPrototypePush(this.#mocks, {
          __proto__: null,
          ctx,
          restore: restoreFn,
        });
        return mock;
      }
    }

    function normalizeModuleMockOptions(options) {
      const { cache = false } = options;
      validateBoolean(cache, 'options.cache');

      const hasExports = 'exports' in options;
      const hasNamedExports = 'namedExports' in options;
      const hasDefaultExport = 'defaultExport' in options;

      deprecateNamedExports(options);
      deprecateDefaultExport(options);

      const moduleExports = { __proto__: null };

      if (hasExports) {
        validateObject(options.exports, 'options.exports');
      }

      if (hasNamedExports) {
        validateObject(options.namedExports, 'options.namedExports');
      }

      if (hasExports && (hasNamedExports || hasDefaultExport)) {
        let reason = "cannot be used with 'options.namedExports'";

        if (hasDefaultExport) {
          reason = hasNamedExports ?
            "cannot be used with 'options.namedExports' or 'options.defaultExport'" :
            "cannot be used with 'options.defaultExport'";
        }

        throw new ERR_INVALID_ARG_VALUE('options.exports', options.exports, reason);
      }

      if (hasExports) {
        copyOwnProperties(options.exports, moduleExports);
      }

      if (hasNamedExports) {
        copyOwnProperties(options.namedExports, moduleExports);
      }

      if (hasDefaultExport) {
        ObjectDefineProperty(
          moduleExports,
          'default',
          ObjectAssign({ __proto__: null }, ObjectGetOwnPropertyDescriptor(options, 'defaultExport')),
        );
      }

      return {
        __proto__: null,
        cache,
        moduleExports,
      };
    }

    function copyOwnProperties(from, to) {
      const descriptors = ObjectGetOwnPropertyDescriptors(from);

      const descValues = ObjectValues(descriptors);
      for (let i = 0; i < descValues.length; ++i) {
        ObjectSetPrototypeOf(descValues[i], null);
      }

      ObjectDefineProperties(to, descriptors);
    }

    function setupSharedModuleState() {
      if (sharedModuleState === undefined) {
        const { mock } = require('test');
        const mockExports = new SafeMap();
        const { registerHooks } = require('internal/modules/customization_hooks');
        const moduleLoader = esmLoader.getOrInitializeCascadedLoader();

        registerHooks(mockHooks);

        sharedModuleState = {
          __proto__: null,
          mockExports,
          mockMap: new SafeMap(),
          moduleLoader,
        };
        mock._mockExports = mockExports;
        Module._load = FunctionPrototypeBind(cjsMockModuleLoad, sharedModuleState);
      }

      return sharedModuleState;
    }

    function cjsMockModuleLoad(request, parent, isMain) {

      try {
        const parsedRequest = URLParse(request);
        if (parsedRequest?.searchParams.has(kMockSearchParam)) {
          parsedRequest.searchParams.delete(kMockSearchParam);
          request = parsedRequest.href;
        }
      } catch {

      }

      let resolved;

      if (isBuiltin(request)) {
        resolved = ensureNodeScheme(request);
      } else {
        resolved = _resolveFilename(request, parent, isMain);
      }

      const config = this.mockMap.get(resolved);
      if (config === undefined) {
        return _load(request, parent, isMain);
      }

      const {
        cache,
        caller,
        moduleExports,
      } = config;

      if (cache && Module._cache[resolved]) {

        return Module._cache[resolved].exports;
      }

      const hasDefaultExport = 'default' in moduleExports;

      const modExports = hasDefaultExport ? moduleExports.default : {};
      const exportNames = ArrayPrototypeFilter(ObjectKeys(moduleExports), (k) => k !== 'default');

      if ((typeof modExports !== 'object' || modExports === null) &&
          exportNames.length > 0) {

        throw new Error(kBadExportsMessage);
      }

      for (let i = 0; i < exportNames.length; ++i) {
        const name = exportNames[i];
        const descriptor = ObjectGetOwnPropertyDescriptor(moduleExports, name);
        ObjectDefineProperty(modExports, name, descriptor);
      }

      if (cache) {
        const entry = new Module(resolved, caller);

        entry.exports = modExports;
        entry.filename = resolved;
        entry.loaded = true;
        entry.paths = _nodeModulePaths(entry.path);
        Module._cache[resolved] = entry;
      }

      return modExports;
    }

    function resolveAsCJS(specifier, callerURL, esmFullPath) {
      if (isBuiltin(specifier) ||
          StringPrototypeStartsWith(specifier, 'node:') ||
          StringPrototypeStartsWith(specifier, 'data:')) {
        return null;
      }

      let parentPath;
      if (StringPrototypeStartsWith(callerURL, 'file://')) {
        try {
          parentPath = fileURLToPath(callerURL);
        } catch {
          return null;
        }
      } else {
        return null;
      }

      try {
        const tmpModule = new Module(parentPath, null);
        tmpModule.paths = _nodeModulePaths(parentPath);
        const resolved = _resolveFilename(specifier, tmpModule, false);
        if (typeof resolved !== 'string') {
          return null;
        }

        if (resolved === esmFullPath) {
          return esmFullPath;
        }

        if (!StringPrototypeIncludes(resolved, '/') &&
            !StringPrototypeIncludes(resolved, '\\')) {
          return null;
        }
        return resolved;
      } catch {
        return null;
      }
    }

    function validateStringOrSymbol(value, name) {
      if (typeof value !== 'string' && typeof value !== 'symbol') {
        throw new ERR_INVALID_ARG_TYPE(name, ['string', 'symbol'], value);
      }
    }

    function validateTimes(value, name) {
      if (value === Infinity) {
        return;
      }

      validateInteger(value, name, 1);
    }

    function findMethodOnPrototypeChain(instance, methodName) {
      let host = instance;
      let descriptor;

      while (host !== null) {
        descriptor = ObjectGetOwnPropertyDescriptor(host, methodName);

        if (descriptor) {
          break;
        }

        host = ObjectGetPrototypeOf(host);
      }

      return descriptor;
    }

    function ensureNodeScheme(specifier) {
      if (!StringPrototypeStartsWith(specifier, 'node:')) {
        return `node:${specifier}`;
      }

      return specifier;
    }

    if (!enableModuleMocking) {
      delete MockTracker.prototype.module;
    }

    module.exports = {
      ensureNodeScheme,
      MockTracker,
    };
  },

  "internal/test_runner/mock/mock_timers": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeForEach,
      ArrayPrototypeIncludes,
      DatePrototypeGetTime,
      DatePrototypeToString,
      FunctionPrototypeBind,
      FunctionPrototypeToString,
      NumberIsNaN,
      ObjectDefineProperties,
      ObjectDefineProperty,
      ObjectGetOwnPropertyDescriptor,
      ObjectGetOwnPropertyDescriptors,
      ObjectSetPrototypeOf,
      PromiseWithResolvers,
      ReflectApply,
      Symbol,
      SymbolDispose,
      globalThis,
    } = primordials;

    const {
      validateAbortSignal,
      validateNumber,
      validateStringArray,
      validateUint32,
    } = require('internal/validators');

    const {
      AbortError,
      codes: {
        ERR_INVALID_ARG_VALUE,
        ERR_INVALID_STATE,
      },
    } = require('internal/errors');

    const { addAbortListener } = require('internal/events/abort_listener');
    const { AbortController, AbortSignal } = require('internal/abort_controller');

    const { TIMEOUT_MAX } = require('internal/timers');

    const PriorityQueue = require('internal/priority_queue');
    const nodeTimers = require('timers');
    const nodeTimersPromises = require('timers/promises');
    const EventEmitter = require('events');

    let kMock;

    const kInitialEpoch = 0;

    function compareTimersLists(a, b) {
      return (a.runAt - b.runAt) || (a.id - b.id);
    }

    function setPosition(node, pos) {
      node.priorityQueuePosition = pos;
    }

    function abortIt(signal) {
      return new AbortError(undefined, { __proto__: null, cause: signal.reason });
    }

    const SUPPORTED_APIS = [
      'setTimeout',
      'setInterval',
      'setImmediate',
      'Date',
      'scheduler.wait',
      'AbortSignal.timeout',
    ];
    const TIMERS_DEFAULT_INTERVAL = {
      __proto__: null,
      setImmediate: -1,
    };

    class Timeout {
      #clear;

      constructor(opts) {
        this.id = opts.id;
        this.callback = opts.callback;
        this.runAt = opts.runAt;
        this.interval = opts.interval;
        this.args = opts.args;
        this.#clear = opts.clear;
      }

      hasRef() {
        return true;
      }

      ref() {
        return this;
      }

      unref() {
        return this;
      }

      refresh() {
        return this;
      }

      close() {
        this.#clear(this);
        return this;
      }

      [SymbolDispose]() {
        this.#clear(this);
      }
    }

    class MockTimers {
      #realSetTimeout;
      #realClearTimeout;
      #realSetInterval;
      #realClearInterval;
      #realSetImmediate;
      #realClearImmediate;

      #realPromisifiedSetTimeout;
      #realPromisifiedSetInterval;
      #realTimersPromisifiedSchedulerWait;

      #realTimersSetTimeout;
      #realTimersClearTimeout;
      #realTimersSetInterval;
      #realTimersClearInterval;
      #realTimersSetImmediate;
      #realTimersClearImmediate;
      #realPromisifiedSetImmediate;

      #nativeDateDescriptor;
      #realAbortSignalTimeout;

      #timersInContext = [];
      #isEnabled = false;
      #currentTimer = 1;
      #now = kInitialEpoch;

      #executionQueue = new PriorityQueue(compareTimersLists, setPosition);

      #setTimeout = FunctionPrototypeBind(this.#createTimer, this, false);
      #clearTimeout = FunctionPrototypeBind(this.#clearTimer, this);
      #setInterval = FunctionPrototypeBind(this.#createTimer, this, true);
      #clearInterval = FunctionPrototypeBind(this.#clearTimer, this);
      #clearImmediate = FunctionPrototypeBind(this.#clearTimer, this);

      #restoreSetImmediate() {
        ObjectDefineProperty(
          globalThis,
          'setImmediate',
          this.#realSetImmediate,
        );
        ObjectDefineProperty(
          globalThis,
          'clearImmediate',
          this.#realClearImmediate,
        );
        ObjectDefineProperty(
          nodeTimers,
          'setImmediate',
          this.#realTimersSetImmediate,
        );
        ObjectDefineProperty(
          nodeTimers,
          'clearImmediate',
          this.#realTimersClearImmediate,
        );
        ObjectDefineProperty(
          nodeTimersPromises,
          'setImmediate',
          this.#realPromisifiedSetImmediate,
        );
      }

      #restoreOriginalSetInterval() {
        ObjectDefineProperty(
          globalThis,
          'setInterval',
          this.#realSetInterval,
        );
        ObjectDefineProperty(
          globalThis,
          'clearInterval',
          this.#realClearInterval,
        );
        ObjectDefineProperty(
          nodeTimers,
          'setInterval',
          this.#realTimersSetInterval,
        );
        ObjectDefineProperty(
          nodeTimers,
          'clearInterval',
          this.#realTimersClearInterval,
        );
        ObjectDefineProperty(
          nodeTimersPromises,
          'setInterval',
          this.#realPromisifiedSetInterval,
        );
      }

      #restoreOriginalSchedulerWait() {
        nodeTimersPromises.scheduler.wait = FunctionPrototypeBind(
          this.#realTimersPromisifiedSchedulerWait,
          this,
        );
      }

      #restoreOriginalSetTimeout() {
        ObjectDefineProperty(
          globalThis,
          'setTimeout',
          this.#realSetTimeout,
        );
        ObjectDefineProperty(
          globalThis,
          'clearTimeout',
          this.#realClearTimeout,
        );
        ObjectDefineProperty(
          nodeTimers,
          'setTimeout',
          this.#realTimersSetTimeout,
        );
        ObjectDefineProperty(
          nodeTimers,
          'clearTimeout',
          this.#realTimersClearTimeout,
        );
        ObjectDefineProperty(
          nodeTimersPromises,
          'setTimeout',
          this.#realPromisifiedSetTimeout,
        );
      }

      #storeOriginalSetImmediate() {
        this.#realSetImmediate = ObjectGetOwnPropertyDescriptor(
          globalThis,
          'setImmediate',
        );
        this.#realClearImmediate = ObjectGetOwnPropertyDescriptor(
          globalThis,
          'clearImmediate',
        );
        this.#realTimersSetImmediate = ObjectGetOwnPropertyDescriptor(
          nodeTimers,
          'setImmediate',
        );
        this.#realTimersClearImmediate = ObjectGetOwnPropertyDescriptor(
          nodeTimers,
          'clearImmediate',
        );
        this.#realPromisifiedSetImmediate = ObjectGetOwnPropertyDescriptor(
          nodeTimersPromises,
          'setImmediate',
        );
      }

      #storeOriginalSetInterval() {
        this.#realSetInterval = ObjectGetOwnPropertyDescriptor(
          globalThis,
          'setInterval',
        );
        this.#realClearInterval = ObjectGetOwnPropertyDescriptor(
          globalThis,
          'clearInterval',
        );
        this.#realTimersSetInterval = ObjectGetOwnPropertyDescriptor(
          nodeTimers,
          'setInterval',
        );
        this.#realTimersClearInterval = ObjectGetOwnPropertyDescriptor(
          nodeTimers,
          'clearInterval',
        );
        this.#realPromisifiedSetInterval = ObjectGetOwnPropertyDescriptor(
          nodeTimersPromises,
          'setInterval',
        );
      }

      #storeOriginalSchedulerWait() {

        this.#realTimersPromisifiedSchedulerWait = FunctionPrototypeBind(
          nodeTimersPromises.scheduler.wait,
          this,
        );
      }

      #storeOriginalSetTimeout() {
        this.#realSetTimeout = ObjectGetOwnPropertyDescriptor(
          globalThis,
          'setTimeout',
        );
        this.#realClearTimeout = ObjectGetOwnPropertyDescriptor(
          globalThis,
          'clearTimeout',
        );
        this.#realTimersSetTimeout = ObjectGetOwnPropertyDescriptor(
          nodeTimers,
          'setTimeout',
        );
        this.#realTimersClearTimeout = ObjectGetOwnPropertyDescriptor(
          nodeTimers,
          'clearTimeout',
        );
        this.#realPromisifiedSetTimeout = ObjectGetOwnPropertyDescriptor(
          nodeTimersPromises,
          'setTimeout',
        );
      }

      #storeOriginalAbortSignalTimeout() {
        this.#realAbortSignalTimeout = ObjectGetOwnPropertyDescriptor(AbortSignal, 'timeout');
      }

      #restoreOriginalAbortSignalTimeout() {
        ObjectDefineProperty(AbortSignal, 'timeout', ObjectSetPrototypeOf(this.#realAbortSignalTimeout, null));
      }

      #createTimer(isInterval, callback, delay, ...args) {
        if (delay > TIMEOUT_MAX) {
          delay = 1;
        }

        const timerId = this.#currentTimer++;
        const opts = {
          __proto__: null,
          id: timerId,
          callback,
          runAt: this.#now + delay,
          interval: isInterval ? delay : undefined,
          args,
          clear: this.#clearTimeout,
        };

        const timer = new Timeout(opts);
        this.#executionQueue.insert(timer);
        return timer;
      }

      #clearTimer(timer) {
        if (timer?.priorityQueuePosition !== undefined) {
          this.#executionQueue.removeAt(timer.priorityQueuePosition);
          timer.priorityQueuePosition = undefined;
          timer.interval = undefined;
        }
      }

      #createDate() {
        kMock ??= Symbol('MockTimers');
        const NativeDateConstructor = this.#nativeDateDescriptor.value;
        if (NativeDateConstructor.isMock) {
          throw new ERR_INVALID_STATE('Date is already being mocked!');
        }

        function MockDate(year, month, date, hours, minutes, seconds, ms) {
          const mockTimersSource = MockDate[kMock];
          const nativeDate = mockTimersSource.#nativeDateDescriptor.value;

          if (!new.target) {
            return DatePrototypeToString(new nativeDate(mockTimersSource.#now));
          }

          switch (arguments.length) {
            case 0:
              return new nativeDate(MockDate[kMock].#now);
            case 1:
              return new nativeDate(year);
            case 2:
              return new nativeDate(year, month);
            case 3:
              return new nativeDate(year, month, date);
            case 4:
              return new nativeDate(year, month, date, hours);
            case 5:
              return new nativeDate(year, month, date, hours, minutes);
            case 6:
              return new nativeDate(year, month, date, hours, minutes, seconds);
            default:
              return new nativeDate(year, month, date, hours, minutes, seconds, ms);
          }
        }

        const { prototype, ...dateProps } = ObjectGetOwnPropertyDescriptors(NativeDateConstructor);

        ObjectDefineProperties(
          MockDate,
          dateProps,
        );

        MockDate.now = function now() {
          return MockDate[kMock].#now;
        };

        MockDate.toString = function toString() {
          return FunctionPrototypeToString(MockDate[kMock].#nativeDateDescriptor.value);
        };

        ObjectDefineProperties(MockDate, {
          __proto__: null,
          [kMock]: {
            __proto__: null,
            enumerable: false,
            configurable: false,
            writable: false,
            value: this,
          },

          isMock: {
            __proto__: null,
            enumerable: true,
            configurable: false,
            writable: false,
            value: true,
          },
        });

        MockDate.prototype = NativeDateConstructor.prototype;
        MockDate.parse = NativeDateConstructor.parse;
        MockDate.UTC = NativeDateConstructor.UTC;
        MockDate.prototype.toUTCString = NativeDateConstructor.prototype.toUTCString;
        return MockDate;
      }

      async * #setIntervalPromisified(interval, result, options) {
        const emitter = new EventEmitter();

        let abortListener;
        if (options?.signal) {
          validateAbortSignal(options.signal, 'options.signal');

          if (options.signal.aborted) {
            throw abortIt(options.signal);
          }

          abortListener = addAbortListener(options.signal, () => {
            emitter.emit('error', abortIt(options.signal));
          });
        }

        const eventIt = EventEmitter.on(emitter, 'data');
        const timer = this.#createTimer(true,
                                        () => emitter.emit('data'),
                                        interval,
                                        options);

        try {

          for await (const event of eventIt) {
            yield result;
          }
        } finally {
          abortListener?.[SymbolDispose]();
          this.#clearInterval(timer);
        }
      }

      #setImmediate(callback, ...args) {
        return this.#createTimer(
          false,
          callback,
          TIMERS_DEFAULT_INTERVAL.setImmediate,
          ...args,
        );
      }

      async #promisifyTimer({ timerFn, clearFn, ms, result, options }) {
        const { promise, resolve, reject } = PromiseWithResolvers();

        let abortListener;
        if (options?.signal) {
          validateAbortSignal(options.signal, 'options.signal');

          if (options.signal.aborted) {
            throw abortIt(options.signal);
          }

          abortListener = addAbortListener(options.signal, () => {
            reject(abortIt(options.signal));
          });
        }

        const timer = timerFn(resolve, ms);

        try {
          await promise;
          return result;
        } finally {
          abortListener?.[SymbolDispose]();
          clearFn(timer);
        }
      }

      #setImmediatePromisified(result, options) {
        return this.#promisifyTimer({
          __proto__: null,
          timerFn: FunctionPrototypeBind(this.#setImmediate, this),
          clearFn: FunctionPrototypeBind(this.#clearImmediate, this),
          ms: TIMERS_DEFAULT_INTERVAL.setImmediate,
          result,
          options,
        });
      }

      #setTimeoutPromisified(ms, result, options) {
        return this.#promisifyTimer({
          __proto__: null,
          timerFn: FunctionPrototypeBind(this.#setTimeout, this),
          clearFn: FunctionPrototypeBind(this.#clearTimeout, this),
          ms,
          result,
          options,
        });
      }

      #assertTimersAreEnabled() {
        if (!this.#isEnabled) {
          throw new ERR_INVALID_STATE(
            'You should enable MockTimers first by calling the .enable function',
          );
        }
      }

      #assertTimeArg(time) {
        if (time < 0) {
          throw new ERR_INVALID_ARG_VALUE('time', 'positive integer', time);
        }
      }

      #isValidDateWithGetTime(maybeDate) {

        try {
          DatePrototypeGetTime(maybeDate);
          return true;
        } catch {
          return false;
        }
      }

      #toggleEnableTimers(activate) {
        const options = {
          __proto__: null,
          toFake: {
            '__proto__': null,
            'scheduler.wait': () => {
              this.#storeOriginalSchedulerWait();

              nodeTimersPromises.scheduler.wait = (delay, options) =>
                this.#setTimeoutPromisified(delay, undefined, options);
            },
            'setTimeout': () => {
              this.#storeOriginalSetTimeout();

              globalThis.setTimeout = this.#setTimeout;
              globalThis.clearTimeout = this.#clearTimeout;

              nodeTimers.setTimeout = this.#setTimeout;
              nodeTimers.clearTimeout = this.#clearTimeout;

              nodeTimersPromises.setTimeout = FunctionPrototypeBind(
                this.#setTimeoutPromisified,
                this,
              );
            },
            'setInterval': () => {
              this.#storeOriginalSetInterval();

              globalThis.setInterval = this.#setInterval;
              globalThis.clearInterval = this.#clearInterval;

              nodeTimers.setInterval = this.#setInterval;
              nodeTimers.clearInterval = this.#clearInterval;

              nodeTimersPromises.setInterval = FunctionPrototypeBind(
                this.#setIntervalPromisified,
                this,
              );
            },
            'setImmediate': () => {
              this.#storeOriginalSetImmediate();

              globalThis.setImmediate = FunctionPrototypeBind(
                this.#setImmediate,
                this,
              );
              globalThis.clearImmediate = this.#clearImmediate;

              nodeTimers.setImmediate = FunctionPrototypeBind(
                this.#setImmediate,
                this,
              );
              nodeTimers.clearImmediate = this.#clearImmediate;
              nodeTimersPromises.setImmediate = FunctionPrototypeBind(
                this.#setImmediatePromisified,
                this,
              );
            },
            'Date': () => {
              this.#nativeDateDescriptor = ObjectSetPrototypeOf(ObjectGetOwnPropertyDescriptor(globalThis, 'Date'), null);
              globalThis.Date = this.#createDate();
            },
            'AbortSignal.timeout': () => {
              this.#storeOriginalAbortSignalTimeout();
              const mock = this;
              ObjectDefineProperty(AbortSignal, 'timeout', {
                __proto__: null,
                configurable: true,
                writable: true,
                value: function timeout(delay) {
                  validateUint32(delay, 'delay', false);
                  const controller = new AbortController();

                  mock.#setTimeout(
                    () => {
                      controller.abort();
                    },
                    delay,
                  );
                  return controller.signal;
                },
              });
            },
          },
          toReal: {
            '__proto__': null,
            'scheduler.wait': () => {
              this.#restoreOriginalSchedulerWait();
            },
            'setTimeout': () => {
              this.#restoreOriginalSetTimeout();
            },
            'setInterval': () => {
              this.#restoreOriginalSetInterval();
            },
            'setImmediate': () => {
              this.#restoreSetImmediate();
            },
            'Date': () => {
              ObjectDefineProperty(globalThis, 'Date', this.#nativeDateDescriptor);
            },
            'AbortSignal.timeout': () => {
              this.#restoreOriginalAbortSignalTimeout();
            },
          },
        };

        const target = activate ? options.toFake : options.toReal;
        ArrayPrototypeForEach(this.#timersInContext, (timer) => target[timer]());
        this.#isEnabled = activate;
      }

      tick(time = 1) {
        this.#assertTimersAreEnabled();
        this.#assertTimeArg(time);

        this.#now += time;
        let timer = this.#executionQueue.peek();
        while (timer) {
          if (timer.runAt > this.#now) break;
          ReflectApply(timer.callback, undefined, timer.args);

          const afterCallback = this.#executionQueue.peek();
          if (afterCallback?.id === timer.id) {
            this.#executionQueue.shift();
            timer.priorityQueuePosition = undefined;
          }

          if (timer.interval !== undefined) {
            timer.runAt += timer.interval;
            this.#executionQueue.insert(timer);
          }

          timer = this.#executionQueue.peek();
        }
      }

      enable(options = { __proto__: null, apis: SUPPORTED_APIS, now: 0 }) {
        const internalOptions = { __proto__: null, ...options };
        if (this.#isEnabled) {
          throw new ERR_INVALID_STATE('MockTimers is already enabled!');
        }

        if (NumberIsNaN(internalOptions.now)) {
          throw new ERR_INVALID_ARG_VALUE('now', internalOptions.now, `epoch must be a positive integer received ${internalOptions.now}`);
        }

        internalOptions.now ||= 0;

        internalOptions.apis ||= SUPPORTED_APIS;

        validateStringArray(internalOptions.apis, 'options.apis');
        ArrayPrototypeForEach(internalOptions.apis, (timer) => {
          if (!ArrayPrototypeIncludes(SUPPORTED_APIS, timer)) {
            throw new ERR_INVALID_ARG_VALUE(
              'options.apis',
              timer,
              `option ${timer} is not supported`,
            );
          }
        });
        this.#timersInContext = internalOptions.apis;

        if (this.#isValidDateWithGetTime(internalOptions.now)) {
          this.#now = DatePrototypeGetTime(internalOptions.now);
        } else if (validateNumber(internalOptions.now, 'initialTime') === undefined) {
          this.#assertTimeArg(internalOptions.now);
          this.#now = internalOptions.now;
        }

        this.#toggleEnableTimers(true);
      }

      setTime(time = kInitialEpoch) {
        validateNumber(time, 'time');
        this.#assertTimeArg(time);
        this.#assertTimersAreEnabled();

        this.#now = time;
      }

      [SymbolDispose]() {
        this.reset();
      }

      reset() {

        if (!this.#isEnabled) return;

        this.#toggleEnableTimers(false);
        this.#timersInContext = [];
        this.#now = kInitialEpoch;

        let timer = this.#executionQueue.peek();
        while (timer) {
          this.#executionQueue.shift();
          timer = this.#executionQueue.peek();
        }
      }

      runAll() {
        this.#assertTimersAreEnabled();
        const longestTimer = this.#executionQueue.peekBottom();
        if (!longestTimer) return;
        this.tick(longestTimer.runAt - this.#now);
      }
    }

    module.exports = { MockTimers };
  },

  "internal/test_runner/reporter/dot": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';
    const {
      ArrayPrototypePush,
      MathMax,
    } = primordials;
    const colors = require('internal/util/colors');
    const { getCoverageReport } = require('internal/test_runner/utils');
    const {
      formatTestReport,
      reporterColorMap,
      reporterUnicodeSymbolMap,
    } = require('internal/test_runner/reporter/utils');

    module.exports = async function* dot(source) {
      let count = 0;
      let columns = getLineLength();
      const failedTests = [];
      const diagnostics = [];
      let coverage;
      for await (const { type, data } of source) {
        if (type === 'test:pass') {
          yield `${colors.green}.${colors.reset}`;
        }
        if (type === 'test:fail') {
          yield `${colors.red}X${colors.reset}`;
          ArrayPrototypePush(failedTests, data);
        }
        if ((type === 'test:fail' || type === 'test:pass') && ++count === columns) {
          yield '\n';

          columns = getLineLength();
          count = 0;
        }
        if (type === 'test:diagnostic' && data.level === 'error') {
          ArrayPrototypePush(diagnostics, data);
        }
        if (type === 'test:coverage') {
          coverage = data;
        }
      }
      yield '\n';
      if (diagnostics.length > 0) {
        for (const diagnostic of diagnostics) {
          const color = reporterColorMap[diagnostic.level] || reporterColorMap['test:diagnostic'];
          yield `${color}${reporterUnicodeSymbolMap['test:diagnostic']}${diagnostic.message}${colors.white}\n`;
        }
        if (coverage) {
          yield getCoverageReport('', coverage.summary,
                                  reporterUnicodeSymbolMap['test:coverage'], colors.blue, true);
        }
      }
      if (failedTests.length > 0) {
        yield `\n${colors.red}Failed tests:${colors.white}\n\n`;
        for (const test of failedTests) {
          yield formatTestReport('test:fail', test);
        }
      }
    };

    function getLineLength() {
      return MathMax(process.stdout.columns ?? 20, 20);
    }
  },

  "internal/test_runner/reporter/junit": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';
    const {
      ArrayPrototypeFilter,
      ArrayPrototypeJoin,
      ArrayPrototypeMap,
      ArrayPrototypePush,
      ArrayPrototypeSome,
      Date,
      DateNow,
      DatePrototypeToISOString,
      NumberPrototypeToFixed,
      ObjectEntries,
      RegExpPrototypeSymbolReplace,
      String,
      StringPrototypeRepeat,
    } = primordials;

    const { inspectWithNoCustomRetry } = require('internal/errors');
    const { hostname } = require('os');

    const inspectOptions = { __proto__: null, colors: false, breakLength: Infinity };
    const HOSTNAME = hostname();

    function escapeAttribute(s = '') {
      return RegExpPrototypeSymbolReplace(/"/g, RegExpPrototypeSymbolReplace(/\n/g, escapeContent(s), '&#10;'), '&quot;');
    }

    function escapeContent(s = '') {
      return RegExpPrototypeSymbolReplace(/</g, RegExpPrototypeSymbolReplace(/(&)(?!#\d{1,7};)/g, s, '&amp;'), '&lt;');
    }

    function escapeComment(s = '') {
      return RegExpPrototypeSymbolReplace(/--/g, s, '&#45;&#45;');
    }

    function treeToXML(tree) {
      if (typeof tree === 'string') {
        return `${escapeContent(tree)}\n`;
      }
      const {
        tag, attrs, nesting, children, comment,
      } = tree;
      const indent = StringPrototypeRepeat('\t', nesting + 1);
      if (comment != null) {
        return `${indent}<!-- ${escapeComment(comment)} -->\n`;
      }
      const attrsString = ArrayPrototypeJoin(
        ArrayPrototypeMap(
          ObjectEntries(attrs),
          ({ 0: key, 1: value }) => `${key}="${escapeAttribute(String(value))}"`),
        ' ');
      if (!children?.length) {
        return `${indent}<${tag} ${attrsString}/>\n`;
      }
      const childrenString = ArrayPrototypeJoin(ArrayPrototypeMap(children ?? [], treeToXML), '');
      return `${indent}<${tag} ${attrsString}>\n${childrenString}${indent}</${tag}>\n`;
    }

    function isFailure(node) {
      return (node?.children && ArrayPrototypeSome(node.children, (c) => c.tag === 'failure')) || node?.attrs?.failures;
    }

    function isSkipped(node) {
      return (node?.children && ArrayPrototypeSome(node.children, (c) => c.tag === 'skipped')) || node?.attrs?.skipped;
    }

    module.exports = async function* junitReporter(source) {
      yield '<?xml version="1.0" encoding="utf-8"?>\n';
      yield '<testsuites>\n';
      let currentSuite = null;
      const roots = [];

      function startTest(event) {
        const originalSuite = currentSuite;
        currentSuite = {
          __proto__: null,
          attrs: { __proto__: null, name: event.data.name },
          nesting: event.data.nesting,
          parent: currentSuite,
          children: [],
        };
        if (originalSuite?.children) {
          ArrayPrototypePush(originalSuite.children, currentSuite);
        }
        if (!currentSuite.parent) {
          ArrayPrototypePush(roots, currentSuite);
        }
      }

      for await (const event of source) {
        switch (event.type) {
          case 'test:start': {
            startTest(event);
            break;
          }
          case 'test:pass':
          case 'test:fail': {
            if (!currentSuite) {
              startTest({ __proto__: null, data: { __proto__: null, name: 'root', nesting: 0 } });
            }
            if (currentSuite.attrs.name !== event.data.name ||
              currentSuite.nesting !== event.data.nesting) {
              startTest(event);
            }
            const currentTest = currentSuite;
            if (currentSuite?.nesting === event.data.nesting) {
              currentSuite = currentSuite.parent;
            }
            currentTest.attrs.time = NumberPrototypeToFixed(event.data.details.duration_ms / 1000, 6);
            const nonCommentChildren = ArrayPrototypeFilter(currentTest.children, (c) => c.comment == null);
            if (nonCommentChildren.length > 0) {
              currentTest.tag = 'testsuite';
              currentTest.attrs.disabled = 0;
              currentTest.attrs.errors = 0;
              currentTest.attrs.tests = nonCommentChildren.length;
              currentTest.attrs.failures = ArrayPrototypeFilter(currentTest.children, isFailure).length;
              currentTest.attrs.skipped = ArrayPrototypeFilter(currentTest.children, isSkipped).length;

              currentTest.attrs.timestamp =
                DatePrototypeToISOString(new Date(DateNow() - event.data.details.duration_ms));
              currentTest.attrs.hostname = HOSTNAME;
            } else {
              currentTest.tag = 'testcase';
              currentTest.attrs.classname = event.data.classname ?? 'test';
              if (event.data.file) {
                currentTest.attrs.file = event.data.file;
              }
              if (event.data.skip) {
                ArrayPrototypePush(currentTest.children, {
                  __proto__: null, nesting: event.data.nesting + 1, tag: 'skipped',
                  attrs: { __proto__: null, type: 'skipped', message: event.data.skip },
                });
              }
              if (event.data.todo) {
                ArrayPrototypePush(currentTest.children, {
                  __proto__: null, nesting: event.data.nesting + 1, tag: 'skipped',
                  attrs: { __proto__: null, type: 'todo', message: event.data.todo },
                });
              }
              if (event.type === 'test:fail') {
                const error = event.data.details?.error;
                currentTest.children.push({
                  __proto__: null,
                  nesting: event.data.nesting + 1,
                  tag: 'failure',
                  attrs: { __proto__: null, type: error?.failureType || error?.code, message: error?.message.trim() ?? '' },
                  children: [inspectWithNoCustomRetry(error, inspectOptions)],
                });
                currentTest.failures = 1;
                currentTest.attrs.failure = error?.message ?? '';
              }
            }
            break;
          }
          case 'test:diagnostic':
          case 'test:log': {
            const parent = currentSuite?.children ?? roots;
            ArrayPrototypePush(parent, {
              __proto__: null, nesting: event.data.nesting, comment: event.data.message,
            });
            break;
          } default:
            break;
        }
      }
      for (const suite of roots) {
        yield treeToXML(suite);
      }
      yield '</testsuites>\n';
    };
  },

  "internal/test_runner/reporter/lcov": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const { relative } = require('path');
    const Transform = require('internal/streams/transform');

    class LcovReporter extends Transform {
      constructor(options) {
        super({ ...options, writableObjectMode: true, __proto__: null });
      }

      _transform(event, _encoding, callback) {
        if (event.type !== 'test:coverage') {
          return callback(null);
        }
        let lcov = '';

        lcov += 'TN:\n';
        const {
          data: {
            summary: { workingDirectory },
          },
        } = event;
        try {
          for (let i = 0; i < event.data.summary.files.length; i++) {
            const file = event.data.summary.files[i];

            lcov += `SF:${relative(workingDirectory, file.path)}\n`;

            let fnda = '';
            for (let j = 0; j < file.functions.length; j++) {
              const func = file.functions[j];
              const name = func.name || `anonymous_${j}`;
              lcov += `FN:${func.line},${name}\n`;
              fnda += `FNDA:${func.count},${name}\n`;
            }
            lcov += fnda;

            lcov += `FNF:${file.totalFunctionCount}\n`;
            lcov += `FNH:${file.coveredFunctionCount}\n`;

            for (let j = 0; j < file.branches.length; j++) {
              lcov += `BRDA:${file.branches[j].line},${j},0,${file.branches[j].count}\n`;
            }

            lcov += `BRF:${file.totalBranchCount}\n`;
            lcov += `BRH:${file.coveredBranchCount}\n`;

            const sortedLines = file.lines.toSorted((a, b) => a.line - b.line);
            for (let j = 0; j < sortedLines.length; j++) {
              lcov += `DA:${sortedLines[j].line},${sortedLines[j].count}\n`;
            }

            lcov += `LH:${file.coveredLineCount}\n`;
            lcov += `LF:${file.totalLineCount}\n`;

            lcov += 'end_of_record\n';
          }
        } catch (error) {
          return callback(error);
        }
        return callback(null, lcov);
      }
    }

    module.exports = LcovReporter;
  },

  "internal/test_runner/reporter/rerun": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeMap,
      ArrayPrototypePush,
      JSONStringify,
    } = primordials;
    const { relative } = require('path');
    const { writeFileSync } = require('fs');

    function reportReruns(previousRuns, globalOptions) {
      return async function reporter(source) {
        const obj = { __proto__: null };
        const disambiguator = { __proto__: null };
        let currentSuite = null;
        const roots = [];

        function getTestId(data) {
          return `${relative(globalOptions.cwd, data.file)}:${data.line}:${data.column}`;
        }

        function startTest(data) {
          const originalSuite = currentSuite;
          currentSuite = { __proto__: null, data, parent: currentSuite, children: [] };
          if (originalSuite?.children) {
            ArrayPrototypePush(originalSuite.children, currentSuite);
          }
          if (!currentSuite.parent) {
            ArrayPrototypePush(roots, currentSuite);
          }
        }

        for await (const { type, data } of source) {
          let currentTest;
          if (type === 'test:start') {
            startTest(data);
          } else if (type === 'test:fail' || type === 'test:pass') {
            if (!currentSuite) {
              startTest({ __proto__: null, name: 'root', nesting: 0 });
            }
            if (currentSuite.data.name !== data.name || currentSuite.data.nesting !== data.nesting) {
              startTest(data);
            }
            currentTest = currentSuite;
            if (currentSuite?.data.nesting === data.nesting) {
              currentSuite = currentSuite.parent;
            }
          }

          if (type === 'test:pass' || type === 'test:fail') {
            const baseIdentifier = getTestId(data);
            let identifier = baseIdentifier;
            if (disambiguator[baseIdentifier] !== undefined) {
              identifier += `:(${disambiguator[baseIdentifier]})`;
              disambiguator[baseIdentifier] += 1;
            } else {
              disambiguator[baseIdentifier] = 1;
            }
            if (type === 'test:pass') {
              const children = ArrayPrototypeMap(currentTest.children, (child) => child.data);
              obj[identifier] = {
                __proto__: null,
                name: data.name,
                children,
                passed_on_attempt: data.details.passed_on_attempt ?? data.details.attempt,
                duration_ms: data.details.duration_ms,
              };
            }
          }
        }

        ArrayPrototypePush(previousRuns, obj);
        writeFileSync(globalOptions.rerunFailuresFilePath, JSONStringify(previousRuns, null, 2), 'utf8');
      };
    };

    module.exports = {
      __proto__: null,
      reportReruns,
    };
  },

  "internal/test_runner/reporter/spec": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';
    const {
      ArrayPrototypeJoin,
      ArrayPrototypePop,
      ArrayPrototypePush,
      ArrayPrototypeShift,
      ArrayPrototypeUnshift,
      Date,
      DatePrototypeToLocaleString,
    } = primordials;
    const assert = require('assert');
    const Transform = require('internal/streams/transform');
    const colors = require('internal/util/colors');
    const { kSubtestsFailed } = require('internal/test_runner/test');
    const { getCoverageReport } = require('internal/test_runner/utils');
    const { relative } = require('path');
    const {
      formatTestReport,
      indent,
      reporterColorMap,
      reporterUnicodeSymbolMap,
    } = require('internal/test_runner/reporter/utils');

    class SpecReporter extends Transform {
      #stack = [];
      #reported = [];
      #failedTests = [];
      #cwd = process.cwd();

      constructor() {
        super({ __proto__: null, writableObjectMode: true });
        colors.refresh();
      }

      #formatFailedTestResults() {
        if (this.#failedTests.length === 0) {
          return '';
        }

        const results = [
          `\n${reporterColorMap['test:fail']}${reporterUnicodeSymbolMap['test:fail']}failing tests:${colors.white}\n`,
        ];

        for (let i = 0; i < this.#failedTests.length; i++) {
          const test = this.#failedTests[i];
          const formattedErr = formatTestReport('test:fail', test);

          if (test.file) {
            const relPath = relative(this.#cwd, test.file);
            const location = `test at ${relPath}:${test.line}:${test.column}`;
            ArrayPrototypePush(results, location);
          }

          ArrayPrototypePush(results, formattedErr);
        }

        this.#failedTests = [];
        return ArrayPrototypeJoin(results, '\n');
      }
      #handleTestReportEvent(type, data) {
        const subtest = ArrayPrototypeShift(this.#stack);
        if (subtest) {
          assert(subtest.type === 'test:start');
          assert(subtest.data.nesting === data.nesting);
          assert(subtest.data.name === data.name);
        }
        let prefix = '';
        while (this.#stack.length) {

          const parent = ArrayPrototypePop(this.#stack);
          assert(parent.type === 'test:start');
          const msg = parent.data;
          ArrayPrototypeUnshift(this.#reported, msg);
          prefix += `${indent(msg.nesting)}${reporterUnicodeSymbolMap['arrow:right']}${msg.name}\n`;
        }
        const indentation = indent(data.nesting);
        return `${formatTestReport(type, data, false, prefix, indentation)}\n`;
      }
      #handleEvent({ type, data }) {
        switch (type) {
          case 'test:fail':
            if (data.details?.error?.failureType !== kSubtestsFailed) {
              ArrayPrototypePush(this.#failedTests, data);
            }
            return this.#handleTestReportEvent(type, data);
          case 'test:pass':
            return this.#handleTestReportEvent(type, data);
          case 'test:start':
            ArrayPrototypeUnshift(this.#stack, { __proto__: null, data, type });
            break;
          case 'test:stderr':
          case 'test:stdout':
            return data.message;
          case 'test:diagnostic':
          case 'test:log': {
            const diagnosticColor = reporterColorMap[data.level] || reporterColorMap[type];
            return `${diagnosticColor}${indent(data.nesting)}${reporterUnicodeSymbolMap[type]}${data.message}${colors.white}\n`;
          }
          case 'test:coverage':
            return getCoverageReport(indent(data.nesting), data.summary,
                                     reporterUnicodeSymbolMap['test:coverage'], colors.blue, true);
          case 'test:summary':

            if (data.file === undefined) {
              return this.#formatFailedTestResults();
            }
            break;
          case 'test:watch:restarted':
            return `\nRestarted at ${DatePrototypeToLocaleString(new Date())}\n`;
          case 'test:interrupted':
            return this.#formatInterruptedTests(data.tests);
        }
      }
      #formatInterruptedTests(tests) {
        if (tests.length === 0) {
          return '';
        }

        const results = [
          `\n${colors.yellow}Interrupted while running:${colors.white}\n`,
        ];

        for (let i = 0; i < tests.length; i++) {
          const test = tests[i];
          let msg = `${indent(test.nesting)}${reporterUnicodeSymbolMap['warning:alert']}${test.name}`;
          if (test.file) {
            const relPath = relative(this.#cwd, test.file);
            msg += ` ${colors.gray}(${relPath}:${test.line}:${test.column})${colors.white}`;
          }
          ArrayPrototypePush(results, msg);
        }

        return ArrayPrototypeJoin(results, '\n') + '\n';
      }
      _transform({ type, data }, encoding, callback) {
        callback(null, this.#handleEvent({ __proto__: null, type, data }));
      }
      _flush(callback) {
        callback(null, this.#formatFailedTestResults());
      }
    }

    module.exports = SpecReporter;
  },

  "internal/test_runner/reporter/tap": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';
    const {
      ArrayPrototypeForEach,
      ArrayPrototypeJoin,
      ArrayPrototypePush,
      DatePrototypeToISOString,
      ObjectEntries,
      RegExpPrototypeSymbolReplace,
      RegExpPrototypeSymbolSplit,
      SafeMap,
      SafeSet,
      StringPrototypeRepeat,
      StringPrototypeReplaceAll,
    } = primordials;
    const { inspectWithNoCustomRetry } = require('internal/errors');
    const { isError, kEmptyObject } = require('internal/util');
    const { getCoverageReport } = require('internal/test_runner/utils');
    const kDefaultIndent = '    ';
    const kFrameStartRegExp = /^ {4}at /;
    const kLineBreakRegExp = /\n|\r\n/;
    const kDefaultTAPVersion = 13;
    const inspectOptions = { __proto__: null, colors: false, breakLength: Infinity };
    let testModule;

    function lazyLoadTest() {
      testModule ??= require('internal/test_runner/test');
      return testModule;
    }

    async function * tapReporter(source) {
      yield `TAP version ${kDefaultTAPVersion}\n`;
      for await (const { type, data } of source) {
        switch (type) {
          case 'test:fail': {
            yield reportTest(data.nesting, data.testNumber, 'not ok', data.name, data.skip, data.todo, data.expectFailure);
            const location = data.file ? `${data.file}:${data.line}:${data.column}` : null;
            yield reportDetails(data.nesting, data.details, location);
            break;
          } case 'test:pass':
            yield reportTest(data.nesting, data.testNumber, 'ok', data.name, data.skip, data.todo, data.expectFailure);
            yield reportDetails(data.nesting, data.details, null);
            break;
          case 'test:plan':
            yield `${indent(data.nesting)}1..${data.count}\n`;
            break;
          case 'test:start':
            yield `${indent(data.nesting)}# Subtest: ${tapEscape(data.name)}\n`;
            break;
          case 'test:stderr':
          case 'test:stdout': {
            const lines = RegExpPrototypeSymbolSplit(kLineBreakRegExp, data.message);
            for (let i = 0; i < lines.length; i++) {
              if (lines[i].length === 0) continue;
              yield `# ${tapEscape(lines[i])}\n`;
            }
            break;
          } case 'test:diagnostic':
          case 'test:log':
            yield `${indent(data.nesting)}# ${tapEscape(data.message)}\n`;
            break;
          case 'test:coverage':
            yield getCoverageReport(indent(data.nesting), data.summary, '# ', '', true);
            break;
          case 'test:interrupted':
            for (let i = 0; i < data.tests.length; i++) {
              const test = data.tests[i];
              let msg = `Interrupted while running: ${test.name}`;
              if (test.file) {
                msg += ` at ${test.file}:${test.line}:${test.column}`;
              }
              yield `# ${tapEscape(msg)}\n`;
            }
            break;
        }
      }
    }

    function reportTest(nesting, testNumber, status, name, skip, todo, expectFailure) {
      let line = `${indent(nesting)}${status} ${testNumber}`;

      if (name) {
        line += ` ${tapEscape(`- ${name}`)}`;
      }

      if (skip !== undefined) {
        line += ` # SKIP${typeof skip === 'string' && skip.length ? ` ${tapEscape(skip)}` : ''}`;
      } else if (todo !== undefined) {
        line += ` # TODO${typeof todo === 'string' && todo.length ? ` ${tapEscape(todo)}` : ''}`;
      } else if (expectFailure !== undefined) {
        line += ` # EXPECTED FAILURE${typeof expectFailure === 'string' ? ` ${tapEscape(expectFailure)}` : ''}`;
      }

      line += '\n';

      return line;
    }

    function reportDetails(nesting, data = kEmptyObject, location) {
      const { error, duration_ms } = data;
      const _indent = indent(nesting);
      let details = `${_indent}  ---\n`;

      details += jsToYaml(_indent, 'duration_ms', duration_ms);
      details += jsToYaml(_indent, 'type', data.type);

      if (location) {
        details += jsToYaml(_indent, 'location', location);
      }

      details += jsToYaml(_indent, null, error, new SafeSet());
      details += `${_indent}  ...\n`;
      return details;
    }

    const memo = new SafeMap();
    function indent(nesting) {
      let value = memo.get(nesting);
      if (value === undefined) {
        value = StringPrototypeRepeat(kDefaultIndent, nesting);
        memo.set(nesting, value);
      }

      return value;
    }

    function tapEscape(input) {
      let result = StringPrototypeReplaceAll(input, '\b', '\\b');
      result = StringPrototypeReplaceAll(result, '\f', '\\f');
      result = StringPrototypeReplaceAll(result, '\t', '\\t');
      result = StringPrototypeReplaceAll(result, '\n', '\\n');
      result = StringPrototypeReplaceAll(result, '\r', '\\r');
      result = StringPrototypeReplaceAll(result, '\v', '\\v');
      result = StringPrototypeReplaceAll(result, '\\', '\\\\');
      result = StringPrototypeReplaceAll(result, '#', '\\#');
      return result;
    }

    function jsToYaml(indent, name, value, seen) {
      if (value === undefined) {
        return '';
      }

      const prefix = `${indent}  ${name}:`;

      if (value === null) {
        return `${prefix} ~\n`;
      }

      if (typeof value !== 'object') {
        if (typeof value !== 'string') {
          return `${prefix} ${inspectWithNoCustomRetry(value, inspectOptions)}\n`;
        }

        const lines = RegExpPrototypeSymbolSplit(kLineBreakRegExp, value);

        if (lines.length === 1) {
          return `${prefix} ${inspectWithNoCustomRetry(value, inspectOptions)}\n`;
        }

        let str = `${prefix} |-\n`;

        for (let i = 0; i < lines.length; i++) {
          str += `${indent}    ${lines[i]}\n`;
        }

        return str;
      }

      seen.add(value);
      const entries = ObjectEntries(value);
      const isErrorObj = isError(value);
      let propsIndent = indent;
      let result = '';

      if (name != null) {
        result += prefix;
        if (internalBinding('types').isDate(value)) {

          result += ' ' + DatePrototypeToISOString(value);
        }
        result += '\n';
        propsIndent += '  ';
      }

      for (let i = 0; i < entries.length; i++) {
        const { 0: key, 1: value } = entries[i];

        if (isErrorObj && (key === 'cause' || key === 'code')) {
          continue;
        }
        if (seen.has(value)) {
          result += `${propsIndent}  ${key}: <Circular>\n`;
          continue;
        }

        result += jsToYaml(propsIndent, key, value, seen);
      }

      if (isErrorObj) {
        const { kUnwrapErrors } = lazyLoadTest();
        const {
          cause,
          code,
          failureType,
          message,
          expected,
          actual,
          operator,
          stack,
          name,
        } = value;
        let errMsg = message ?? '<unknown error>';
        let errName = name;
        let errStack = stack;
        let errCode = code;
        let errExpected = expected;
        let errActual = actual;
        let errOperator = operator;
        let errIsAssertion = isAssertionLike(value);

        if (code === 'ERR_TEST_FAILURE' && kUnwrapErrors.has(failureType)) {
          errStack = cause?.stack ?? errStack;
          errCode = cause?.code ?? errCode;
          errName = cause?.name ?? errName;
          errMsg = cause?.message ?? errMsg;

          if (isAssertionLike(cause)) {
            errExpected = cause.expected;
            errActual = cause.actual;
            errOperator = cause.operator ?? errOperator;
            errIsAssertion = true;
          }
        }

        result += jsToYaml(indent, 'error', errMsg, seen);

        if (errCode) {
          result += jsToYaml(indent, 'code', errCode, seen);
        }
        if (errName && errName !== 'Error') {
          result += jsToYaml(indent, 'name', errName, seen);
        }

        if (errIsAssertion) {

          result += jsToYaml(indent, 'expected', errExpected, new SafeSet(seen));
          result += jsToYaml(indent, 'actual', errActual, new SafeSet(seen));
          if (errOperator) {
            result += jsToYaml(indent, 'operator', errOperator, seen);
          }
        }

        if (typeof errStack === 'string') {
          const frames = [];

          ArrayPrototypeForEach(
            RegExpPrototypeSymbolSplit(kLineBreakRegExp, errStack),
            (frame) => {
              const processed = RegExpPrototypeSymbolReplace(
                kFrameStartRegExp,
                frame,
                '',
              );

              if (processed.length > 0 && processed.length !== frame.length) {
                ArrayPrototypePush(frames, processed);
              }
            },
          );

          if (frames.length > 0) {
            const frameDelimiter = `\n${indent}    `;

            result += `${indent}  stack: |-${frameDelimiter}`;
            result += `${ArrayPrototypeJoin(frames, frameDelimiter)}\n`;
          }
        }
      }

      return result;
    }

    function isAssertionLike(value) {
      return value && typeof value === 'object' && 'expected' in value && 'actual' in value;
    }

    module.exports = tapReporter;
  },

  "internal/test_runner/reporter/utils": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';
    const {
      ArrayPrototypeJoin,
      RegExpPrototypeSymbolSplit,
      SafeMap,
      StringPrototypeRepeat,
      hardenRegExp,
    } = primordials;
    const colors = require('internal/util/colors');
    const { inspectWithNoCustomRetry } = require('internal/errors');
    const indentMemo = new SafeMap();

    const inspectOptions = {
      __proto__: null,
      colors: colors.shouldColorize(process.stdout),
      breakLength: Infinity,
    };

    const reporterUnicodeSymbolMap = {
      '__proto__': null,
      'test:fail': '\u2716 ',
      'test:pass': '\u2714 ',
      'test:diagnostic': '\u2139 ',
      'test:log': '\u2139 ',
      'test:coverage': '\u2139 ',
      'arrow:right': '\u25B6 ',
      'hyphen:minus': '\uFE63 ',
      'warning:alert': '\u26A0 ',
    };

    const reporterColorMap = {
      '__proto__': null,
      get 'test:fail'() {
        return colors.red;
      },
      get 'test:pass'() {
        return colors.green;
      },
      get 'test:diagnostic'() {
        return colors.blue;
      },
      get 'test:log'() {
        return colors.blue;
      },
      get 'info'() {
        return colors.blue;
      },
      get 'warn'() {
        return colors.yellow;
      },
      get 'error'() {
        return colors.red;
      },
    };

    function indent(nesting) {
      let value = indentMemo.get(nesting);
      if (value === undefined) {
        value = StringPrototypeRepeat('  ', nesting);
        indentMemo.set(nesting, value);
      }
      return value;
    }

    function formatError(error, indent) {
      const err = error.code === 'ERR_TEST_FAILURE' ? error.cause : error;
      const message = ArrayPrototypeJoin(
        RegExpPrototypeSymbolSplit(
          hardenRegExp(/\r?\n/),
          inspectWithNoCustomRetry(err, inspectOptions),
        ), `\n${indent}  `);
      return `\n${indent}  ${message}\n`;
    }

    function formatTestReport(type, data, showErrorDetails = true, prefix = '', indent = '') {
      let color = reporterColorMap[type] ?? colors.white;
      let symbol = reporterUnicodeSymbolMap[type] ?? ' ';
      const { skip, todo, expectFailure } = data;
      const duration_ms = data.details?.duration_ms ? ` ${colors.gray}(${data.details.duration_ms}ms)${colors.white}` : '';
      const replayed = data.details?.passed_on_attempt !== undefined ?
        ` ${colors.gray}(passed on attempt ${data.details.passed_on_attempt})${colors.white}` :
        '';
      let title = `${data.name}${duration_ms}${replayed}`;

      if (skip !== undefined) {
        title += ` # ${typeof skip === 'string' && skip.length ? skip : 'SKIP'}`;
        color = colors.gray;
        symbol = reporterUnicodeSymbolMap['hyphen:minus'];
      } else if (todo !== undefined) {
        title += ` # ${typeof todo === 'string' && todo.length ? todo : 'TODO'}`;
        if (type === 'test:fail') {
          color = colors.yellow;
          symbol = reporterUnicodeSymbolMap['warning:alert'];
        }
      } else if (expectFailure !== undefined) {
        title += ` # EXPECTED FAILURE`;
      }

      const err = showErrorDetails && data.details?.error ? formatError(data.details.error, indent) : '';

      return `${prefix}${indent}${color}${symbol}${title}${colors.white}${err}`;
    }

    module.exports = {
      __proto__: null,
      reporterUnicodeSymbolMap,
      reporterColorMap,
      formatTestReport,
      indent,
    };
  },

  "internal/test_runner/reporter/v8-serializer": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      TypedArrayPrototypeGetLength,
    } = primordials;
    const { DefaultSerializer } = require('v8');
    const { Buffer } = require('buffer');
    const { serializeError } = require('internal/error_serdes');

    module.exports = async function* v8Reporter(source) {
      const headerSerializer = new DefaultSerializer();
      headerSerializer.writeHeader();
      const headerLength = TypedArrayPrototypeGetLength(headerSerializer.releaseBuffer());

      for await (const item of source) {
        const serializer = new DefaultSerializer();
        const originalError = item.data.details?.error;
        if (originalError) {

          item.data.details.error = serializeError(originalError);
        }
        serializer.writeHeader();

        serializer.writeRawBytes(Buffer.allocUnsafe(4));
        serializer.writeHeader();
        serializer.writeValue(item);

        if (originalError) {
          item.data.details.error = originalError;
        }

        const serializedMessage = serializer.releaseBuffer();
        const serializedMessageLength = serializedMessage.length - (4 + headerLength);

        serializedMessage.set([
          serializedMessageLength >> 24 & 0xFF,
          serializedMessageLength >> 16 & 0xFF,
          serializedMessageLength >> 8 & 0xFF,
          serializedMessageLength & 0xFF,
        ], headerLength);
        yield serializedMessage;
      }
    };
  },

  "internal/error_serdes": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      AggregateError,
      ArrayPrototypeForEach,
      Error,
      EvalError,
      FunctionPrototypeCall,
      ObjectAssign,
      ObjectCreate,
      ObjectDefineProperty,
      ObjectGetOwnPropertyDescriptor,
      ObjectGetOwnPropertyNames,
      ObjectGetPrototypeOf,
      ObjectKeys,
      ObjectPrototypeToString,
      RangeError,
      ReferenceError,
      SafeSet,
      StringFromCharCode,
      StringPrototypeSubstring,
      SymbolFor,
      SymbolToStringTag,
      SyntaxError,
      TypeError,
      TypedArrayPrototypeGetBuffer,
      TypedArrayPrototypeGetByteLength,
      TypedArrayPrototypeGetByteOffset,
      URIError,
    } = primordials;

    const { Buffer } = require('buffer');
    const { inspect: { custom: customInspectSymbol } } = require('util');

    const kSerializedError = 0;
    const kSerializedObject = 1;
    const kInspectedError = 2;
    const kInspectedSymbol = 3;
    const kCustomInspectedObject = 4;
    const kCircularReference = 5;

    const kSymbolStringLength = 'Symbol('.length;

    const errors = {
      AggregateError,
      Error,
      EvalError,
      RangeError,
      ReferenceError,
      SyntaxError,
      TypeError,
      URIError,
    };
    const errorConstructorNames = new SafeSet(ObjectKeys(errors));

    function TryGetAllProperties(object, target = object, rememberSet) {
      const all = { __proto__: null };
      if (object === null)
        return all;
      ObjectAssign(all,
                   TryGetAllProperties(ObjectGetPrototypeOf(object), target, rememberSet));
      const keys = ObjectGetOwnPropertyNames(object);
      ArrayPrototypeForEach(keys, (key) => {
        let descriptor;
        try {

          descriptor = ObjectGetOwnPropertyDescriptor(object, key);
        } catch { return; }
        const getter = descriptor.get;
        if (getter && key !== '__proto__') {
          try {
            descriptor.value = FunctionPrototypeCall(getter, target);
            delete descriptor.get;
            delete descriptor.set;
          } catch {

          }
        }
        if (key === 'cause') {
          descriptor.value = serializeError(descriptor.value, rememberSet);
          all[key] = descriptor;
        } else if ('value' in descriptor &&
                typeof descriptor.value !== 'function' && typeof descriptor.value !== 'symbol') {
          all[key] = descriptor;
        }
      });
      return all;
    }

    function GetConstructors(object) {
      const constructors = [];

      for (let current = object;
        current !== null;
        current = ObjectGetPrototypeOf(current)) {
        const desc = ObjectGetOwnPropertyDescriptor(current, 'constructor');
        if (desc?.value) {
          ObjectDefineProperty(constructors, constructors.length, {
            __proto__: null,
            value: desc.value, enumerable: true,
          });
        }
      }

      return constructors;
    }

    function GetName(object) {
      const desc = ObjectGetOwnPropertyDescriptor(object, 'name');
      return desc?.value;
    }

    let internalUtilInspect;
    function inspect(...args) {
      internalUtilInspect ??= require('internal/util/inspect');
      return internalUtilInspect.inspect(...args);
    }

    let serialize;
    function serializeError(error, rememberSet = new SafeSet()) {
      serialize ??= require('v8').serialize;
      if (typeof error === 'symbol') {
        return Buffer.from(StringFromCharCode(kInspectedSymbol) + inspect(error), 'utf8');
      }

      try {
        if (typeof error === 'object' &&
            ObjectPrototypeToString(error) === '[object Error]') {
          if (rememberSet.has(error)) {
            return Buffer.from([kCircularReference]);
          }
          rememberSet.add(error);

          const constructors = GetConstructors(error);
          for (let i = 0; i < constructors.length; i++) {
            const name = GetName(constructors[i]);
            if (errorConstructorNames.has(name)) {
              const serialized = serialize({
                constructor: name,
                properties: TryGetAllProperties(error, error, rememberSet),
              });
              return Buffer.concat([Buffer.from([kSerializedError]), serialized]);
            }
          }
        }
      } catch {

      }
      try {
        if (error != null && customInspectSymbol in error) {
          return Buffer.from(StringFromCharCode(kCustomInspectedObject) + inspect(error), 'utf8');
        }
      } catch {

      }
      try {
        const serialized = serialize(error);
        return Buffer.concat([Buffer.from([kSerializedObject]), serialized]);
      } catch {

      }
      return Buffer.from(StringFromCharCode(kInspectedError) + inspect(error), 'utf8');
    }

    function fromBuffer(error) {
      return Buffer.from(TypedArrayPrototypeGetBuffer(error),
                         TypedArrayPrototypeGetByteOffset(error) + 1,
                         TypedArrayPrototypeGetByteLength(error) - 1);
    }

    let deserialize;
    function deserializeError(error) {
      deserialize ??= require('v8').deserialize;
      switch (error[0]) {
        case kSerializedError: {
          const { constructor, properties } = deserialize(error.subarray(1));
          const ctor = errors[constructor];
          ObjectDefineProperty(properties, SymbolToStringTag, {
            __proto__: null,
            value: { __proto__: null, value: 'Error', configurable: true },
            enumerable: true,
          });
          if ('cause' in properties && 'value' in properties.cause) {
            properties.cause.value = deserializeError(properties.cause.value);
          }
          return ObjectCreate(ctor.prototype, properties);
        }
        case kSerializedObject:
          return deserialize(error.subarray(1));
        case kInspectedError:
          return fromBuffer(error).toString('utf8');
        case kInspectedSymbol: {
          const buf = fromBuffer(error);
          return SymbolFor(StringPrototypeSubstring(buf.toString('utf8'), kSymbolStringLength, buf.length - 1));
        }
        case kCustomInspectedObject:
          return {
            __proto__: null,
            [customInspectSymbol]: () => fromBuffer(error).toString('utf8'),
          };
        case kCircularReference:
          return {
            __proto__: null,
            [customInspectSymbol]: () => '[Circular object]',
          };
      }
      require('assert').fail('This should not happen');
    }

    module.exports = { serializeError, deserializeError };
  },

  "internal/watch_mode/files_watcher": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayIsArray,
      ArrayPrototypeForEach,
      Boolean,
      SafeMap,
      SafeSet,
      SafeWeakMap,
      StringPrototypeEndsWith,
      StringPrototypeStartsWith,
    } = primordials;

    const { validateNumber, validateOneOf } = require('internal/validators');
    const { kEmptyObject } = require('internal/util');
    const { TIMEOUT_MAX } = require('internal/timers');

    const EventEmitter = require('events');
    const { addAbortListener } = require('internal/events/abort_listener');
    const { watch } = require('fs');
    const { fileURLToPath } = require('internal/url');
    const { resolve, dirname, sep } = require('path');
    const { setTimeout, clearTimeout } = require('timers');

    const supportsRecursiveWatching = process.platform === 'win32' ||
      process.platform === 'darwin';

    const supportsDirectoryWatching = supportsRecursiveWatching ||
      process.platform === 'linux';

    const isParentPath = (parentCandidate, childCandidate) => {
      const parent = resolve(parentCandidate);
      const child = resolve(childCandidate);
      const normalizedParent = StringPrototypeEndsWith(parent, sep) ? parent : parent + sep;
      return StringPrototypeStartsWith(child, normalizedParent);
    };

    class FilesWatcher extends EventEmitter {
      #watchers = new SafeMap();
      #filteredFiles = new SafeSet();
      #dependencyOwners = new SafeMap();
      #ownerDependencies = new SafeMap();
      #debounceOwners = new SafeSet();
      #debounceTimer;
      #debounceTrigger;
      #debounce;
      #mode;
      #signal;
      #passthroughIPC = false;
      #ipcHandlers = new SafeWeakMap();

      constructor({ debounce = 200, mode = 'filter', signal } = kEmptyObject) {
        super({ __proto__: null, captureRejections: true });

        validateNumber(debounce, 'options.debounce', 0, TIMEOUT_MAX);
        validateOneOf(mode, 'options.mode', ['filter', 'all']);
        this.#debounce = debounce;
        this.#mode = mode;
        this.#signal = signal;
        this.#passthroughIPC = Boolean(process.send);

        if (signal) {
          addAbortListener(signal, () => this.clear());
        }
      }

      #isPathWatched(path) {
        if (this.#watchers.has(path)) {
          return true;
        }

        for (const { 0: watchedPath, 1: watcher } of this.#watchers.entries()) {
          if (watcher.recursive && isParentPath(watchedPath, path)) {
            return true;
          }
        }

        return false;
      }

      #removeWatchedChildren(path) {
        for (const { 0: watchedPath, 1: watcher } of this.#watchers.entries()) {
          if (path !== watchedPath && isParentPath(path, watchedPath)) {
            this.#unwatch(watcher);
            this.#watchers.delete(watchedPath);
          }
        }
      }

      #unwatch(watcher) {
        watcher.handle.removeAllListeners();
        watcher.handle.close();
      }

      #onChange(trigger, eventType) {
        if (this.#mode === 'filter' && !this.#filteredFiles.has(trigger)) {
          return;
        }
        const owners = this.#dependencyOwners.get(trigger);
        if (owners) {
          for (const owner of owners) {
            this.#debounceOwners.add(owner);
          }
        }
        this.#debounceTrigger = trigger;
        clearTimeout(this.#debounceTimer);
        this.#debounceTimer = setTimeout(() => {
          this.#debounceTimer = null;
          this.emit('changed', { owners: this.#debounceOwners, eventType, trigger: this.#debounceTrigger });
          this.#debounceOwners.clear();
          this.#debounceTrigger = undefined;
        }, this.#debounce).unref();
      }

      get watchedPaths() {
        return [...this.#watchers.keys()];
      }

      watchPath(path, recursive = true, options = kEmptyObject) {
        if (this.#isPathWatched(path)) {
          return;
        }

        const { allowMissing = false, watchEntries = recursive } = options;

        const watcher = watch(path, { recursive, signal: this.#signal, throwIfNoEntry: !allowMissing });
        watcher.on('change', (eventType, fileName) => {

          this.#onChange(watchEntries ? resolve(path, fileName ?? '') : path, eventType);
        });
        this.#watchers.set(path, { handle: watcher, recursive });
        if (recursive) {
          this.#removeWatchedChildren(path);
        }
      }

      filterFile(file, owner, options = kEmptyObject) {
        if (!file) return;
        if (supportsRecursiveWatching) {
          this.watchPath(dirname(file), true, options);
        } else if (supportsDirectoryWatching) {

          this.watchPath(dirname(file), false, { __proto__: null, ...options, watchEntries: true });
        } else {
          this.watchPath(file, false, options);
        }
        this.#filteredFiles.add(file);
        if (owner) {
          const owners = this.#dependencyOwners.get(file) ?? new SafeSet();
          const dependencies = this.#ownerDependencies.get(file) ?? new SafeSet();
          owners.add(owner);
          dependencies.add(file);
          this.#dependencyOwners.set(file, owners);
          this.#ownerDependencies.set(owner, dependencies);
        }
      }

      #setupIPC(child) {
        const handlers = {
          __proto__: null,
          parentToChild: (message) => child.send(message),
          childToParent: (message) => process.send(message),
        };
        this.#ipcHandlers.set(child, handlers);
        process.on('message', handlers.parentToChild);
        child.on('message', handlers.childToParent);
      }

      destroyIPC(child) {
        const handlers = this.#ipcHandlers.get(child);
        if (this.#passthroughIPC && handlers !== undefined) {
          process.off('message', handlers.parentToChild);
          child.off('message', handlers.childToParent);
        }
      }

      watchChildProcessModules(child, key = null) {
        if (this.#passthroughIPC) {
          this.#setupIPC(child);
        }

        child.on('message', (message) => {
          try {
            if (ArrayIsArray(message['watch:require'])) {
              ArrayPrototypeForEach(message['watch:require'], (file) => this.filterFile(file, key));
            }
            if (ArrayIsArray(message['watch:import'])) {
              ArrayPrototypeForEach(message['watch:import'], (file) => this.filterFile(fileURLToPath(file), key));
            }
          } catch {

          }
        });
      }
      unfilterFilesOwnedBy(owners) {
        owners.forEach((owner) => {
          this.#ownerDependencies.get(owner)?.forEach((dependency) => {
            this.#filteredFiles.delete(dependency);
            this.#dependencyOwners.get(dependency)?.delete(owner);
            if (this.#dependencyOwners.get(dependency)?.size === 0) {
              this.#dependencyOwners.delete(dependency);
            }
          });
          this.#filteredFiles.delete(owner);
          this.#dependencyOwners.delete(owner);
          this.#ownerDependencies.delete(owner);
        });
      }
      clearFileFilters() {
        this.#filteredFiles.clear();
      }
      clear() {
        clearTimeout(this.#debounceTimer);
        this.#debounceTimer = null;
        this.#debounceOwners.clear();
        this.#debounceTrigger = undefined;
        this.#watchers.forEach(this.#unwatch);
        this.#watchers.clear();
        this.#filteredFiles.clear();
        this.#dependencyOwners.clear();
        this.#ownerDependencies.clear();
      }
    }

    module.exports = { FilesWatcher };
  },
}, {
  "internal/test_runner/running": () => ({ TestResource, running }),
  "internal/test_runner/coverage": () => ({
    setupCoverage() {
      throw new codes.ERR_INSPECTOR_NOT_AVAILABLE();
    },
  }),
  "internal/util/inspector": () => ({
    getInspectPort: () => 0,
    isUsingInspector: () => false,
    isInspectorMessage: () => false,
  }),
  "internal/process/pre_execution": () => ({
    loadPreloadModules() {
      const { getOptionValue } = internal.find("internal/options");
      require("node:module")._preloadModules(getOptionValue("--require"));
    },
  }),
});

module.exports = load("test");

// node's lib/internal/main/test_runner.js, for `spark --test`
loop.runTests = () => {
  const options = load("internal/test_runner/utils").parseCommandLine();
  if (options.isolation !== "none") {
    load("internal/process/pre_execution").loadPreloadModules();
  }
  options.globPatterns = process.argv.slice(1);
  const debug = internal.find("internal/util/debuglog").debuglog("test_runner", () => {});
  debug("test runner configuration:", options);
  load("internal/test_runner/runner").run(options).on("test:summary", (data) => {
    if (!data.success) process.exitCode = 1;
  });
};
