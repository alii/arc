"use strict";

// node's lib/assert.js and the files only it uses

const internal = require("spark:internal");

const load = internal.port(require, {
  "assert": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeForEach,
      ArrayPrototypeIndexOf,
      ArrayPrototypeJoin,
      ArrayPrototypePush,
      ArrayPrototypeSlice,
      Error,
      FunctionPrototypeCall,
      NumberIsNaN,
      ObjectAssign,
      ObjectDefineProperty,
      ObjectIs,
      ObjectKeys,
      ObjectPrototypeIsPrototypeOf,
      RegExpPrototypeExec,
      String,
      StringPrototypeIndexOf,
      StringPrototypeSlice,
      StringPrototypeSplit,
      Symbol,
    } = primordials;

    const {
      codes: {
        ERR_AMBIGUOUS_ARGUMENT,
        ERR_CONSTRUCT_CALL_REQUIRED,
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_ARG_VALUE,
        ERR_INVALID_RETURN_VALUE,
        ERR_MISSING_ARGS,
      },
    } = require('internal/errors');
    const AssertionError = require('internal/assert/assertion_error');
    const { inspect } = require('internal/util/inspect');
    const {
      isPromise,
      isRegExp,
    } = require('internal/util/types');
    const { isError, setOwnProperty } = require('internal/util');
    const { innerOk, innerFail } = require('internal/assert/utils');

    const {
      validateFunction,
      validateOneOf,
    } = require('internal/validators');

    const kOptions = Symbol('options');

    let isDeepEqual;
    let isDeepStrictEqual;
    let isPartialStrictEqual;

    function lazyLoadComparison() {
      const comparison = require('internal/util/comparisons');
      isDeepEqual = comparison.isDeepEqual;
      isDeepStrictEqual = comparison.isDeepStrictEqual;
      isPartialStrictEqual = comparison.isPartialStrictEqual;
    }

    module.exports = assert;

    const NO_EXCEPTION_SENTINEL = {};

    function Assert(options) {
      if (!new.target) {
        throw new ERR_CONSTRUCT_CALL_REQUIRED('Assert');
      }

      options = ObjectAssign({ __proto__: null, strict: true, skipPrototype: false }, options);

      const allowedDiffs = ['simple', 'full'];
      if (options.diff !== undefined) {
        validateOneOf(options.diff, 'options.diff', allowedDiffs);
      }

      this.AssertionError = AssertionError;
      ObjectDefineProperty(this, kOptions, {
        __proto__: null,
        value: options,
        enumerable: false,
        configurable: false,
        writable: false,
      });

      if (options.strict) {
        this.equal = this.strictEqual;
        this.deepEqual = this.deepStrictEqual;
        this.notEqual = this.notStrictEqual;
        this.notDeepEqual = this.notDeepStrictEqual;
      }
    }

    Assert.prototype.fail = function fail(message) {
      if (isError(message)) throw message;

      let internalMessage = false;
      if (message === undefined) {
        message = 'Failed';
        internalMessage = true;
      }

      const errArgs = {
        operator: 'fail',
        stackStartFn: fail,
        message,
        diff: this?.[kOptions]?.diff,
      };
      const err = new AssertionError(errArgs);
      if (internalMessage) {
        err.generatedMessage = true;
      }
      throw err;
    };

    assert.AssertionError = AssertionError;

    function assert(...args) {
      innerOk(assert, ...args);
    }

    Assert.prototype.ok = function ok(...args) {
      innerOk(ok, ...args);
    };

    Assert.prototype.equal = function equal(actual, expected, ...message) {
      if (arguments.length < 2) {
        throw new ERR_MISSING_ARGS('actual', 'expected');
      }

      if (actual != expected && (!NumberIsNaN(actual) || !NumberIsNaN(expected))) {
        innerFail({
          actual,
          expected,
          message,
          operator: '==',
          stackStartFn: equal,
          diff: this?.[kOptions]?.diff,
        });
      }
    };

    Assert.prototype.notEqual = function notEqual(actual, expected, ...message) {
      if (arguments.length < 2) {
        throw new ERR_MISSING_ARGS('actual', 'expected');
      }

      if (actual == expected || (NumberIsNaN(actual) && NumberIsNaN(expected))) {
        innerFail({
          actual,
          expected,
          message,
          operator: '!=',
          stackStartFn: notEqual,
          diff: this?.[kOptions]?.diff,
        });
      }
    };

    Assert.prototype.deepEqual = function deepEqual(actual, expected, ...message) {
      if (arguments.length < 2) {
        throw new ERR_MISSING_ARGS('actual', 'expected');
      }
      if (isDeepEqual === undefined) lazyLoadComparison();
      if (!isDeepEqual(actual, expected)) {
        innerFail({
          actual,
          expected,
          message,
          operator: 'deepEqual',
          stackStartFn: deepEqual,
          diff: this?.[kOptions]?.diff,
        });
      }
    };

    Assert.prototype.notDeepEqual = function notDeepEqual(actual, expected, ...message) {
      if (arguments.length < 2) {
        throw new ERR_MISSING_ARGS('actual', 'expected');
      }
      if (isDeepEqual === undefined) lazyLoadComparison();
      if (isDeepEqual(actual, expected)) {
        innerFail({
          actual,
          expected,
          message,
          operator: 'notDeepEqual',
          stackStartFn: notDeepEqual,
          diff: this?.[kOptions]?.diff,
        });
      }
    };

    Assert.prototype.deepStrictEqual = function deepStrictEqual(actual, expected, ...message) {
      if (arguments.length < 2) {
        throw new ERR_MISSING_ARGS('actual', 'expected');
      }
      if (isDeepEqual === undefined) lazyLoadComparison();
      if (!isDeepStrictEqual(actual, expected, this?.[kOptions]?.skipPrototype)) {
        innerFail({
          actual,
          expected,
          message,
          operator: 'deepStrictEqual',
          stackStartFn: deepStrictEqual,
          diff: this?.[kOptions]?.diff,
        });
      }
    };

    Assert.prototype.notDeepStrictEqual = notDeepStrictEqual;
    function notDeepStrictEqual(actual, expected, ...message) {
      if (arguments.length < 2) {
        throw new ERR_MISSING_ARGS('actual', 'expected');
      }
      if (isDeepEqual === undefined) lazyLoadComparison();
      if (isDeepStrictEqual(actual, expected, this?.[kOptions]?.skipPrototype)) {
        innerFail({
          actual,
          expected,
          message,
          operator: 'notDeepStrictEqual',
          stackStartFn: notDeepStrictEqual,
          diff: this?.[kOptions]?.diff,
        });
      }
    }

    Assert.prototype.strictEqual = function strictEqual(actual, expected, ...message) {
      if (arguments.length < 2) {
        throw new ERR_MISSING_ARGS('actual', 'expected');
      }
      if (!ObjectIs(actual, expected)) {
        innerFail({
          actual,
          expected,
          message,
          operator: 'strictEqual',
          stackStartFn: strictEqual,
          diff: this?.[kOptions]?.diff,
        });
      }
    };

    Assert.prototype.notStrictEqual = function notStrictEqual(actual, expected, ...message) {
      if (arguments.length < 2) {
        throw new ERR_MISSING_ARGS('actual', 'expected');
      }
      if (ObjectIs(actual, expected)) {
        innerFail({
          actual,
          expected,
          message,
          operator: 'notStrictEqual',
          stackStartFn: notStrictEqual,
          diff: this?.[kOptions]?.diff,
        });
      }
    };

    Assert.prototype.partialDeepStrictEqual = function partialDeepStrictEqual(
      actual,
      expected,
      ...message
    ) {
      if (arguments.length < 2) {
        throw new ERR_MISSING_ARGS('actual', 'expected');
      }
      if (isDeepEqual === undefined) lazyLoadComparison();
      if (!isPartialStrictEqual(actual, expected)) {
        innerFail({
          actual,
          expected,
          message,
          operator: 'partialDeepStrictEqual',
          stackStartFn: partialDeepStrictEqual,
          diff: this?.[kOptions]?.diff,
        });
      }
    };

    class Comparison {
      constructor(obj, keys, actual) {
        for (const key of keys) {
          if (key in obj) {
            if (actual !== undefined &&
                typeof actual[key] === 'string' &&
                isRegExp(obj[key]) &&
                RegExpPrototypeExec(obj[key], actual[key]) !== null) {
              this[key] = actual[key];
            } else {
              this[key] = obj[key];
            }
          }
        }
      }
    }

    function compareExceptionKey(actual, expected, key, message, keys, fn) {
      if (!(key in actual) || !isDeepStrictEqual(actual[key], expected[key])) {
        if (!message) {

          const a = new Comparison(actual, keys);
          const b = new Comparison(expected, keys, actual);

          const err = new AssertionError({
            actual: a,
            expected: b,
            operator: 'deepStrictEqual',
            stackStartFn: fn,
            diff: this?.[kOptions]?.diff,
          });
          err.actual = actual;
          err.expected = expected;
          err.operator = fn.name;
          throw err;
        }
        innerFail({
          actual,
          expected,
          message: [message],
          operator: fn.name,
          stackStartFn: fn,
          diff: this?.[kOptions]?.diff,
        });
      }
    }

    function expectedException(actual, expected, message, fn) {
      let generatedMessage = false;
      let throwError = false;

      if (typeof expected !== 'function') {

        if (isRegExp(expected)) {
          const str = String(actual);
          if (RegExpPrototypeExec(expected, str) !== null)
            return;

          if (!message) {
            generatedMessage = true;
            message = 'The input did not match the regular expression ' +
                      `${inspect(expected)}. Input:\n\n${inspect(str)}\n`;
          }
          throwError = true;

        } else if (typeof actual !== 'object' || actual === null) {
          const err = new AssertionError({
            actual,
            expected,
            message,
            operator: 'deepStrictEqual',
            stackStartFn: fn,
            diff: this?.[kOptions]?.diff,
          });
          err.operator = fn.name;
          throw err;
        } else {

          const keys = ObjectKeys(expected);

          if (expected instanceof Error) {
            ArrayPrototypePush(keys, 'name', 'message');
          } else if (keys.length === 0) {
            throw new ERR_INVALID_ARG_VALUE('error',
                                            expected, 'may not be an empty object');
          }
          if (isDeepEqual === undefined) lazyLoadComparison();
          for (const key of keys) {
            if (typeof actual[key] === 'string' &&
                isRegExp(expected[key]) &&
                RegExpPrototypeExec(expected[key], actual[key]) !== null) {
              continue;
            }
            compareExceptionKey(actual, expected, key, message, keys, fn);
          }
          return;
        }

      } else if (expected.prototype !== undefined && actual instanceof expected) {
        return;
      } else if (ObjectPrototypeIsPrototypeOf(Error, expected)) {
        if (!message) {
          generatedMessage = true;
          message = 'The error is expected to be an instance of ' +
            `"${expected.name}". Received `;
          if (isError(actual)) {
            const name = (actual.constructor?.name) ||
                         actual.name;
            if (expected.name === name) {
              message += 'an error with identical name but a different prototype.';
            } else {
              message += `"${name}"`;
            }
            if (actual.message) {
              message += `\n\nError message:\n\n${actual.message}`;
            }
          } else {
            message += `"${inspect(actual, { depth: -1 })}"`;
          }
        }
        throwError = true;
      } else {

        const res = FunctionPrototypeCall(expected, {}, actual);
        if (res !== true) {
          if (!message) {
            generatedMessage = true;
            const name = expected.name ? `"${expected.name}" ` : '';
            message = `The ${name}validation function is expected to return` +
              ` "true". Received ${inspect(res)}`;

            if (isError(actual)) {
              message += `\n\nCaught error:\n\n${actual}`;
            }
          }
          throwError = true;
        }
      }

      if (throwError) {
        const err = new AssertionError({
          actual,
          expected,
          message,
          operator: fn.name,
          stackStartFn: fn,
          diff: this?.[kOptions]?.diff,
        });
        err.generatedMessage = generatedMessage;
        throw err;
      }
    }

    function getActual(fn) {
      validateFunction(fn, 'fn');
      try {
        fn();
      } catch (e) {
        return e;
      }
      return NO_EXCEPTION_SENTINEL;
    }

    function checkIsPromise(obj) {

      return isPromise(obj) ||
        (obj !== null && typeof obj === 'object' &&
        typeof obj.then === 'function' &&
        typeof obj.catch === 'function');
    }

    async function waitForActual(promiseFn) {
      let resultPromise;
      if (typeof promiseFn === 'function') {

        resultPromise = promiseFn();

        if (!checkIsPromise(resultPromise)) {
          throw new ERR_INVALID_RETURN_VALUE('instance of Promise',
                                             'promiseFn', resultPromise);
        }
      } else if (checkIsPromise(promiseFn)) {
        resultPromise = promiseFn;
      } else {
        throw new ERR_INVALID_ARG_TYPE(
          'promiseFn', ['Function', 'Promise'], promiseFn);
      }

      try {
        await resultPromise;
      } catch (e) {
        return e;
      }
      return NO_EXCEPTION_SENTINEL;
    }

    function expectsError(stackStartFn, actual, error, message) {
      if (typeof error === 'string') {
        if (arguments.length === 4) {
          throw new ERR_INVALID_ARG_TYPE('error',
                                         ['Object', 'Error', 'Function', 'RegExp'],
                                         error);
        }
        if (typeof actual === 'object' && actual !== null) {
          if (actual.message === error) {
            throw new ERR_AMBIGUOUS_ARGUMENT(
              'error/message',
              `The error message "${actual.message}" is identical to the message.`,
            );
          }
        } else if (actual === error) {
          throw new ERR_AMBIGUOUS_ARGUMENT(
            'error/message',
            `The error "${actual}" is identical to the message.`,
          );
        }
        message = error;
        error = undefined;
      } else if (error != null &&
                 typeof error !== 'object' &&
                 typeof error !== 'function') {
        throw new ERR_INVALID_ARG_TYPE('error',
                                       ['Object', 'Error', 'Function', 'RegExp'],
                                       error);
      }

      if (actual === NO_EXCEPTION_SENTINEL) {
        let details = '';
        if (error?.name) {
          details += ` (${error.name})`;
        }
        details += message ? `: ${message}` : '.';
        const fnType = stackStartFn === Assert.prototype.rejects ? 'rejection' : 'exception';
        innerFail({
          actual: undefined,
          expected: error,
          operator: stackStartFn.name,
          message: [`Missing expected ${fnType}${details}`],
          stackStartFn,
          diff: this?.[kOptions]?.diff,
        });
      }

      if (!error)
        return;

      expectedException.call(this, actual, error, message, stackStartFn);
    }

    function hasMatchingError(actual, expected) {
      if (typeof expected !== 'function') {
        if (isRegExp(expected)) {
          const str = String(actual);
          return RegExpPrototypeExec(expected, str) !== null;
        }
        throw new ERR_INVALID_ARG_TYPE(
          'expected', ['Function', 'RegExp'], expected,
        );
      }

      if (expected.prototype !== undefined && actual instanceof expected) {
        return true;
      }
      if (ObjectPrototypeIsPrototypeOf(Error, expected)) {
        return false;
      }
      return FunctionPrototypeCall(expected, {}, actual) === true;
    }

    function expectsNoError(stackStartFn, actual, error, message) {
      if (actual === NO_EXCEPTION_SENTINEL)
        return;

      if (typeof error === 'string') {
        message = error;
        error = undefined;
      }

      if (!error || hasMatchingError(actual, error)) {
        const details = message ? `: ${message}` : '.';
        const fnType = stackStartFn === Assert.prototype.doesNotReject ?
          'rejection' : 'exception';
        innerFail({
          actual,
          expected: error,
          operator: stackStartFn.name,
          message: [`Got unwanted ${fnType}${details}\n` +
                   `Actual message: "${actual?.message}"`],
          stackStartFn,
          diff: this?.[kOptions]?.diff,
        });
      }
      throw actual;
    }

    Assert.prototype.throws = function throws(promiseFn, ...args) {
      expectsError(throws, getActual(promiseFn), ...args);
    };

    Assert.prototype.rejects = async function rejects(promiseFn, ...args) {
      expectsError(rejects, await waitForActual(promiseFn), ...args);
    };

    Assert.prototype.doesNotThrow = function doesNotThrow(fn, ...args) {
      expectsNoError(doesNotThrow, getActual(fn), ...args);
    };

    Assert.prototype.doesNotReject = async function doesNotReject(fn, ...args) {
      expectsNoError(doesNotReject, await waitForActual(fn), ...args);
    };

    Assert.prototype.ifError = function ifError(err) {
      if (err !== null && err !== undefined) {
        let message = 'ifError got unwanted exception: ';
        if (typeof err === 'object' && typeof err.message === 'string') {
          if (err.message.length === 0 && err.constructor) {
            message += err.constructor.name;
          } else {
            message += err.message;
          }
        } else {
          message += inspect(err);
        }

        const newErr = new AssertionError({
          actual: err,
          expected: null,
          operator: 'ifError',
          message,
          stackStartFn: ifError,
          diff: this?.[kOptions]?.diff,
        });

        const origStack = err.stack;

        if (typeof origStack === 'string') {

          const origStackStart = StringPrototypeIndexOf(origStack, '\n    at');
          if (origStackStart !== -1) {
            const originalFrames = StringPrototypeSplit(
              StringPrototypeSlice(origStack, origStackStart + 1),
              '\n',
            );

            let newFrames = StringPrototypeSplit(newErr.stack, '\n');
            for (const errFrame of originalFrames) {

              const pos = ArrayPrototypeIndexOf(newFrames, errFrame);
              if (pos !== -1) {

                newFrames = ArrayPrototypeSlice(newFrames, 0, pos);
                break;
              }
            }
            const stackStart = ArrayPrototypeJoin(newFrames, '\n');
            const stackEnd = ArrayPrototypeJoin(originalFrames, '\n');
            newErr.stack = `${stackStart}\n${stackEnd}`;
          }
        }

        throw newErr;
      }
    };

    function internalMatch(string, regexp, message, fn) {
      if (!isRegExp(regexp)) {
        throw new ERR_INVALID_ARG_TYPE(
          'regexp', 'RegExp', regexp,
        );
      }
      const match = fn === Assert.prototype.match;
      if (typeof string !== 'string' ||
          RegExpPrototypeExec(regexp, string) !== null !== match) {

        const generatedMessage = message.length === 0;

        message[0] ||= (typeof string !== 'string' ?
          'The "string" argument must be of type string. Received type ' +
            `${typeof string} (${inspect(string)})` :
          (match ?
            'The input did not match the regular expression ' :
            'The input was expected to not match the regular expression ') +
              `${inspect(regexp)}. Input:\n\n${inspect(string)}\n`);
        innerFail({
          actual: string,
          expected: regexp,
          message,
          operator: fn.name,
          stackStartFn: fn,
          diff: this?.[kOptions]?.diff,
          generatedMessage: generatedMessage,
        });
      }
    }

    Assert.prototype.match = function match(string, regexp, ...message) {
      internalMatch(string, regexp, message, match);
    };

    Assert.prototype.doesNotMatch = function doesNotMatch(string, regexp, ...message) {
      internalMatch(string, regexp, message, doesNotMatch);
    };

    function strict(...args) {
      innerOk(strict, ...args);
    }

    ArrayPrototypeForEach([
      'ok', 'fail', 'equal', 'notEqual', 'deepEqual', 'notDeepEqual',
      'deepStrictEqual', 'notDeepStrictEqual', 'strictEqual',
      'notStrictEqual', 'partialDeepStrictEqual', 'match', 'doesNotMatch',
      'throws', 'rejects', 'doesNotThrow', 'doesNotReject', 'ifError',
    ], (name) => {
      setOwnProperty(assert, name, Assert.prototype[name]);
    });

    assert.strict = ObjectAssign(strict, assert, {
      equal: assert.strictEqual,
      deepEqual: assert.deepStrictEqual,
      notEqual: assert.notStrictEqual,
      notDeepEqual: assert.notDeepStrictEqual,
    });

    assert.strict.Assert = Assert;
    assert.strict.strict = assert.strict;

    assert.Assert = Assert;
  },

  "internal/assert/assertion_error": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeJoin,
      ArrayPrototypePop,
      ArrayPrototypeSlice,
      Error,
      ErrorCaptureStackTrace,
      ObjectAssign,
      ObjectDefineProperty,
      ObjectGetPrototypeOf,
      ObjectPrototypeHasOwnProperty,
      SafeSet,
      String,
      StringPrototypeRepeat,
      StringPrototypeSlice,
      StringPrototypeSplit,
    } = primordials;

    const { isError } = require('internal/util');

    const { inspect } = require('internal/util/inspect');
    const colors = require('internal/util/colors');
    const { validateObject } = require('internal/validators');
    const { isErrorStackTraceLimitWritable } = require('internal/errors');
    const { myersDiff, printMyersDiff, printSimpleMyersDiff } = require('internal/assert/myers_diff');

    const kReadableOperator = {
      deepStrictEqual: 'Expected values to be strictly deep-equal:',
      partialDeepStrictEqual: 'Expected values to be partially and strictly deep-equal:',
      strictEqual: 'Expected values to be strictly equal:',
      strictEqualObject: 'Expected "actual" to be reference-equal to "expected":',
      deepEqual: 'Expected values to be loosely deep-equal:',
      notDeepStrictEqual: 'Expected "actual" not to be strictly deep-equal to:',
      notStrictEqual: 'Expected "actual" to be strictly unequal to:',
      notStrictEqualObject:
        'Expected "actual" not to be reference-equal to "expected":',
      notDeepEqual: 'Expected "actual" not to be loosely deep-equal to:',
      notIdentical: 'Values have same structure but are not reference-equal:',
      notDeepEqualUnequal: 'Expected values not to be loosely deep-equal:',
    };

    const kMaxShortStringLength = 12;
    const kMaxLongStringLength = 512;

    const kMethodsWithCustomMessageDiff = new SafeSet()
      .add('deepStrictEqual')
      .add('strictEqual')
      .add('partialDeepStrictEqual');

    function copyError(source) {
      const target = ObjectAssign(
        { __proto__: ObjectGetPrototypeOf(source) },
        source,
      );
      ObjectDefineProperty(target, 'message', {
        __proto__: null,
        value: source.message,
      });
      if (ObjectPrototypeHasOwnProperty(source, 'cause')) {
        let { cause } = source;

        if (isError(cause)) {
          cause = copyError(cause);
        }

        ObjectDefineProperty(target, 'cause', { __proto__: null, value: cause });
      }
      return target;
    }

    function inspectValue(val) {

      return inspect(val, {
        compact: false,
        customInspect: false,
        depth: 1000,
        maxArrayLength: Infinity,

        showHidden: false,

        showProxy: false,
        sorted: true,

        getters: true,
      });
    }

    function getErrorMessage(operator, message) {
      return message || kReadableOperator[operator];
    }

    function checkOperator(actual, expected, operator) {

      if (
        operator === 'strictEqual' &&
        ((typeof actual === 'object' &&
          actual !== null &&
          typeof expected === 'object' &&
          expected !== null) ||
          (typeof actual === 'function' && typeof expected === 'function'))
      ) {
        operator = 'strictEqualObject';
      }

      return operator;
    }

    function getColoredMyersDiff(actual, expected) {
      const header = `${colors.green}actual${colors.white} ${colors.red}expected${colors.white}`;
      const skipped = false;

      const diff = myersDiff(StringPrototypeSplit(actual, ''), StringPrototypeSplit(expected, ''));
      let message = printSimpleMyersDiff(diff);

      if (skipped) {
        message += '...';
      }

      return { message, header, skipped };
    }

    function getStackedDiff(actual, expected) {
      const isStringComparison = typeof actual === 'string' && typeof expected === 'string';

      let message = `\n${colors.green}+${colors.white} ${actual}\n${colors.red}- ${colors.white}${expected}`;
      const stringsLen = actual.length + expected.length;
      const maxTerminalLength = process.stderr.isTTY ? process.stderr.columns : 80;
      const showIndicator = isStringComparison && (stringsLen <= maxTerminalLength);

      if (showIndicator) {
        let indicatorIdx = -1;

        for (let i = 0; i < actual.length; i++) {
          if (actual[i] !== expected[i]) {

            if (i >= 3) {
              indicatorIdx = i;
            }
            break;
          }
        }

        if (indicatorIdx !== -1) {
          message += `\n${StringPrototypeRepeat(' ', indicatorIdx + 2)}^`;
        }
      }

      return { message };
    }

    function getSimpleDiff(originalActual, actual, originalExpected, expected) {
      let stringsLen = actual.length + expected.length;

      if (typeof originalActual === 'string') {
        stringsLen -= 2;
      }
      if (typeof originalExpected === 'string') {
        stringsLen -= 2;
      }
      if (stringsLen <= kMaxShortStringLength && (originalActual !== 0 || originalExpected !== 0)) {
        return { message: `${actual} !== ${expected}`, header: '' };
      }

      const isStringComparison = typeof originalActual === 'string' && typeof originalExpected === 'string';

      if (isStringComparison && colors.hasColors) {
        return getColoredMyersDiff(actual, expected);
      }

      return getStackedDiff(actual, expected);
    }

    function isSimpleDiff(actual, inspectedActual, expected, inspectedExpected) {
      if (inspectedActual.length > 1 || inspectedExpected.length > 1) {
        return false;
      }

      return typeof actual !== 'object' || actual === null || typeof expected !== 'object' || expected === null;
    }

    function createErrDiff(actual, expected, operator, customMessage, diffType = 'simple') {
      operator = checkOperator(actual, expected, operator);

      let skipped = false;
      let message = '';
      const inspectedActual = inspectValue(actual);
      const inspectedExpected = inspectValue(expected);
      const inspectedSplitActual = StringPrototypeSplit(inspectedActual, '\n');
      const inspectedSplitExpected = StringPrototypeSplit(inspectedExpected, '\n');
      const showSimpleDiff = isSimpleDiff(actual, inspectedSplitActual, expected, inspectedSplitExpected);
      let header = `${colors.green}+ actual${colors.white} ${colors.red}- expected${colors.white}`;

      if (showSimpleDiff) {
        const simpleDiff = getSimpleDiff(actual, inspectedSplitActual[0], expected, inspectedSplitExpected[0]);
        message = simpleDiff.message;
        if (typeof simpleDiff.header !== 'undefined') {
          header = simpleDiff.header;
        }
        if (simpleDiff.skipped) {
          skipped = true;
        }
      } else if (inspectedActual === inspectedExpected) {

        operator = 'notIdentical';
        if (inspectedSplitActual.length > 50 && diffType !== 'full') {
          message = `${ArrayPrototypeJoin(ArrayPrototypeSlice(inspectedSplitActual, 0, 50), '\n')}\n...}`;
          skipped = true;
        } else {
          message = ArrayPrototypeJoin(inspectedSplitActual, '\n');
        }
        header = '';
      } else {
        const checkCommaDisparity = actual != null && typeof actual === 'object';
        const diff = myersDiff(inspectedSplitActual, inspectedSplitExpected, checkCommaDisparity);

        const myersDiffMessage = printMyersDiff(diff, operator);
        message = myersDiffMessage.message;

        if (operator === 'partialDeepStrictEqual') {
          header = `${colors.gray}${colors.hasColors ? '' : '+ '}actual${colors.white} ${colors.red}- expected${colors.white}`;
        }

        if (myersDiffMessage.skipped) {
          skipped = true;
        }
      }

      const headerMessage = `${getErrorMessage(operator, customMessage)}\n${header}`;
      const skippedMessage = skipped ? '\n... Skipped lines' : '';

      return `${headerMessage}${skippedMessage}\n${message}\n`;
    }

    function addEllipsis(string) {
      const lines = StringPrototypeSplit(string, '\n', 11);
      if (lines.length > 10) {
        lines.length = 10;
        return `${ArrayPrototypeJoin(lines, '\n')}\n...`;
      } else if (string.length > kMaxLongStringLength) {
        return `${StringPrototypeSlice(string, kMaxLongStringLength)}...`;
      }
      return string;
    }

    class AssertionError extends Error {
      constructor(options) {
        validateObject(options, 'options');
        const {
          message,
          operator,
          stackStartFn,
          details,

          stackStartFunction,
          diff = 'simple',
        } = options;
        let {
          actual,
          expected,
        } = options;

        const limit = Error.stackTraceLimit;
        if (isErrorStackTraceLimitWritable()) Error.stackTraceLimit = 0;

        if (message != null) {
          if (kMethodsWithCustomMessageDiff.has(operator)) {
            super(createErrDiff(actual, expected, operator, message, diff));
          } else {
            super(String(message));
          }
        } else {

          colors.refresh();

          if (typeof actual === 'object' && actual !== null &&
              typeof expected === 'object' && expected !== null &&
              'stack' in actual && actual instanceof Error &&
              'stack' in expected && expected instanceof Error) {
            actual = copyError(actual);
            expected = copyError(expected);
          }

          if (kMethodsWithCustomMessageDiff.has(operator)) {
            super(createErrDiff(actual, expected, operator, message, diff));
          } else if (operator === 'notDeepStrictEqual' ||
            operator === 'notStrictEqual') {

            let base = kReadableOperator[operator];
            const res = StringPrototypeSplit(inspectValue(actual), '\n');

            if (operator === 'notStrictEqual' &&
                ((typeof actual === 'object' && actual !== null) ||
                 typeof actual === 'function')) {
              base = kReadableOperator.notStrictEqualObject;
            }

            if (res.length > 50 && diff !== 'full') {
              res[46] = `${colors.blue}...${colors.white}`;
              while (res.length > 47) {
                ArrayPrototypePop(res);
              }
            }

            if (res.length === 1) {
              super(`${base}${res[0].length > 5 ? '\n\n' : ' '}${res[0]}`);
            } else {
              super(`${base}\n\n${ArrayPrototypeJoin(res, '\n')}\n`);
            }
          } else {
            let res = inspectValue(actual);
            let other = inspectValue(expected);
            const knownOperator = kReadableOperator[operator];
            if (operator === 'notDeepEqual' && res === other) {
              res = `${knownOperator}\n\n${res}`;
              if (res.length > 1024 && diff !== 'full') {
                res = `${StringPrototypeSlice(res, 0, 1021)}...`;
              }
              super(res);
            } else {
              if (res.length > kMaxLongStringLength && diff !== 'full') {
                res = `${StringPrototypeSlice(res, 0, 509)}...`;
              }
              if (other.length > kMaxLongStringLength && diff !== 'full') {
                other = `${StringPrototypeSlice(other, 0, 509)}...`;
              }
              if (operator === 'deepEqual') {
                res = `${knownOperator}\n\n${res}\n\nshould loosely deep-equal\n\n`;
              } else {
                const newOp = kReadableOperator[`${operator}Unequal`];
                if (newOp) {
                  res = `${newOp}\n\n${res}\n\nshould not loosely deep-equal\n\n`;
                } else {
                  other = ` ${operator} ${other}`;
                }
              }
              super(`${res}${other}`);
            }
          }
        }

        if (isErrorStackTraceLimitWritable()) Error.stackTraceLimit = limit;

        this.generatedMessage = !message;
        ObjectDefineProperty(this, 'name', {
          __proto__: null,
          value: 'AssertionError [ERR_ASSERTION]',
          enumerable: false,
          writable: true,
          configurable: true,
        });
        this.code = 'ERR_ASSERTION';
        if (details) {
          this.actual = undefined;
          this.expected = undefined;
          this.operator = undefined;
          for (let i = 0; i < details.length; i++) {
            this['message ' + i] = details[i].message;
            this['actual ' + i] = details[i].actual;
            this['expected ' + i] = details[i].expected;
            this['operator ' + i] = details[i].operator;
            this['stack trace ' + i] = details[i].stack;
          }
        } else {
          this.actual = actual;
          this.expected = expected;
          this.operator = operator;
        }
        ErrorCaptureStackTrace(this, stackStartFn || stackStartFunction);

        this.stack;

        this.name = 'AssertionError';
        this.diff = diff;
      }

      toString() {
        return `${this.name} [${this.code}]: ${this.message}`;
      }

      [inspect.custom](recurseTimes, ctx) {

        const tmpActual = this.actual;
        const tmpExpected = this.expected;

        if (typeof this.actual === 'string') {
          this.actual = addEllipsis(this.actual);
        }
        if (typeof this.expected === 'string') {
          this.expected = addEllipsis(this.expected);
        }

        const result = inspect(this, {
          ...ctx,
          customInspect: false,
          depth: 0,
        });

        this.actual = tmpActual;
        this.expected = tmpExpected;

        return result;
      }
    }

    module.exports = AssertionError;
  },

  "internal/assert/utils": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      Error,
      ErrorCaptureStackTrace,
      ErrorPrototypeToString,
      StringPrototypeCharCodeAt,
      StringPrototypeReplace,
    } = primordials;

    const {
      codes: {
        ERR_AMBIGUOUS_ARGUMENT,
        ERR_INVALID_ARG_TYPE,
      },
      isErrorStackTraceLimitWritable,
    } = require('internal/errors');
    const AssertionError = require('internal/assert/assertion_error');
    const { isError } = require('internal/util');
    const { format } = require('internal/util/inspect');

    const {
      getErrorSourceExpression,
    } = require('internal/errors/error_source');

    const escapeSequencesRegExp = /[\x00-\x08\x0b\x0c\x0e-\x1f]/g;
    const meta = [
      '\\u0000', '\\u0001', '\\u0002', '\\u0003', '\\u0004',
      '\\u0005', '\\u0006', '\\u0007', '\\b', '',
      '', '\\u000b', '\\f', '', '\\u000e',
      '\\u000f', '\\u0010', '\\u0011', '\\u0012', '\\u0013',
      '\\u0014', '\\u0015', '\\u0016', '\\u0017', '\\u0018',
      '\\u0019', '\\u001a', '\\u001b', '\\u001c', '\\u001d',
      '\\u001e', '\\u001f',
    ];

    const escapeFn = (str) => meta[StringPrototypeCharCodeAt(str, 0)];

    function getErrMessage(fn) {
      const tmpLimit = Error.stackTraceLimit;
      const errorStackTraceLimitIsWritable = isErrorStackTraceLimitWritable();

      if (errorStackTraceLimitIsWritable) Error.stackTraceLimit = 1;

      const err = {};
      ErrorCaptureStackTrace(err, fn);
      if (errorStackTraceLimitIsWritable) Error.stackTraceLimit = tmpLimit;

      let source = getErrorSourceExpression(err);
      if (source) {
        source = StringPrototypeReplace(source, escapeSequencesRegExp, escapeFn);
        return `The expression evaluated to a falsy value:\n\n  ${source}\n`;
      }
    }

    function innerFail(obj) {
      if (obj.message.length === 0) {
        obj.message = undefined;
      } else if (typeof obj.message[0] === 'string') {
        if (obj.message.length > 1) {
          obj.message = format(...obj.message);
        } else {
          obj.message = obj.message[0];
        }
      } else if (isError(obj.message[0])) {
        if (obj.message.length > 1) {
          throw new ERR_AMBIGUOUS_ARGUMENT(
            'message',
            `The error message was passed as error object "${ErrorPrototypeToString(obj.message[0])}" has trailing arguments that would be ignored.`,
          );
        }
        throw obj.message[0];
      } else if (typeof obj.message[0] === 'function') {
        if (obj.message.length > 1) {
          throw new ERR_AMBIGUOUS_ARGUMENT(
            'message',
            `The error message with function "${obj.message[0].name || 'anonymous'}" has trailing arguments that would be ignored.`,
          );
        }
        try {
          obj.message = obj.message[0](obj.actual, obj.expected);
          if (typeof obj.message !== 'string') {
            obj.message = undefined;
          }
        } catch {

          obj.message = undefined;
        }
      } else {
        throw new ERR_INVALID_ARG_TYPE(
          'message',
          ['string', 'function'],
          obj.message[0],
        );
      }

      const error = new AssertionError(obj);
      if (obj.generatedMessage !== undefined) {
        error.generatedMessage = obj.generatedMessage;
      }
      throw error;
    }

    function innerOk(fn, ...args) {
      if (!args[0]) {
        let generatedMessage = false;
        let messageArgs;

        if (args.length === 0) {
          generatedMessage = true;
          messageArgs = ['No value argument passed to `assert.ok()`'];
        } else if (args.length === 1 || args[1] == null) {
          generatedMessage = true;
          messageArgs = [getErrMessage(fn)];
        } else {
          messageArgs = args.slice(1);
        }

        innerFail({
          actual: args[0],
          expected: true,
          message: messageArgs,
          operator: '==',
          stackStartFn: fn,
          generatedMessage,
        });
      }
    }

    module.exports = {
      innerOk,
      innerFail,
    };
  },
}, {
  "internal/util/comparisons": internal.within(require, "node:util"),
  "internal/assert/myers_diff": internal.within(require, "node:util"),
  // arc doesn't keep source text to quote from
  "internal/errors/error_source": () => ({
    getErrorSourceExpression: () => "assert(...)",
  }),
});

module.exports = load("assert");
