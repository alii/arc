"use strict";

// node's lib/console.js and the files it's made of

const internal = require("spark:internal");

// v8 has a console too, which a debugger shows. Node makes one of the two: what
// both have gets v8's name and length, and these are only in v8's. They do
// nothing here, where there's no debugger
const consoleOfV8 = {
  profile() {},
  profileEnd() {},
  timeStamp() {},
  context(_name) {
    const methods = [
      "dir", "dirXml", "table", "groupEnd", "clear", "count", "countReset",
      "profile", "profileEnd", "debug", "error", "info", "log", "warn", "trace",
      "group", "groupCollapsed", "assert", "time", "timeLog", "timeEnd",
      "timeStamp",
    ];
    const made = { __proto__: {} };
    for (const name of methods) {
      made[name] = Object.defineProperty(() => {}, "name", { value: name });
    }
    return made;
  },
  createTask(...[name]) {
    if (typeof name !== "string" || name === "") {
      throw new Error("First argument must be a non-empty string.");
    }
    const task = {
      run(...[work]) {
        if (this !== task) throw new Error("'run' called with illegal receiver.");
        if (typeof work !== "function") {
          throw new Error("First argument must be a function.");
        }
        return work();
      },
    };
    return task;
  },
};

const load = internal.port(require, {
  "console": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    module.exports = require('internal/console/global');
  },

  "internal/console/constructor": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayFrom,
      ArrayIsArray,
      ArrayPrototypeForEach,
      ArrayPrototypePush,
      ArrayPrototypeUnshift,
      Boolean,
      ErrorCaptureStackTrace,
      FunctionPrototypeBind,
      MapPrototypeGet,
      MapPrototypeValues,
      ObjectDefineProperties,
      ObjectDefineProperty,
      ObjectKeys,
      ObjectPrototypeHasOwnProperty,
      ObjectValues,
      ReflectApply,
      ReflectConstruct,
      ReflectOwnKeys,
      RegExpPrototypeSymbolReplace,
      SafeArrayIterator,
      SafeMap,
      SafeSet,
      SafeWeakMap,
      StringPrototypeIncludes,
      StringPrototypeRepeat,
      StringPrototypeSlice,
      Symbol,
      SymbolHasInstance,
      SymbolToStringTag,
    } = primordials;

    const { trace, nodeTraceEventCategory, kTraceCount } = require('internal/trace_events');
    const {
      codes: {
        ERR_CONSOLE_WRITABLE_STREAM,
        ERR_INCOMPATIBLE_OPTION_PAIR,
      },
      isStackOverflowError,
    } = require('internal/errors');
    const {
      validateArray,
      validateInteger,
      validateObject,
      validateOneOf,
    } = require('internal/validators');
    const { previewEntries } = internalBinding('util');
    const { Buffer: { isBuffer } } = require('buffer');
    const { assignFunctionName } = require('internal/util');
    const {
      inspect,
      formatWithOptions,
    } = require('internal/util/inspect');
    const {
      isTypedArray, isSet, isMap, isSetIterator, isMapIterator,
    } = require('internal/util/types');
    const kCounts = Symbol('counts');
    const { time, timeLog, timeEnd, kNone } = require('internal/util/debuglog');
    const { channel } = require('diagnostics_channel');

    const onLog = channel('console.log');
    const onWarn = channel('console.warn');
    const onError = channel('console.error');
    const onInfo = channel('console.info');
    const onDebug = channel('console.debug');

    const kTraceConsoleCategory = nodeTraceEventCategory('node.console');

    const kMaxGroupIndentation = 1000;

    let cliTable;

    let utilColors;
    function lazyUtilColors() {
      utilColors ??= require('internal/util/colors');
      return utilColors;
    }

    const kGroupIndentationWidth = Symbol('kGroupIndentWidth');
    const kFormatForStderr = Symbol('kFormatForStderr');
    const kFormatForStdout = Symbol('kFormatForStdout');
    const kGetInspectOptions = Symbol('kGetInspectOptions');
    const kColorMode = Symbol('kColorMode');
    const kIsConsole = Symbol('kIsConsole');
    const kWriteToConsole = Symbol('kWriteToConsole');
    const kBindProperties = Symbol('kBindProperties');
    const kBindStreamsEager = Symbol('kBindStreamsEager');
    const kBindStreamsLazy = Symbol('kBindStreamsLazy');
    const kUseStdout = Symbol('kUseStdout');
    const kUseStderr = Symbol('kUseStderr');

    const optionsMap = new SafeWeakMap();
    function Console(options ) {

      if (new.target === undefined) {
        return ReflectConstruct(Console, arguments);
      }

      if (!options || typeof options.write === 'function') {
        options = {
          stdout: options,
          stderr: arguments[1],
          ignoreErrors: arguments[2],
        };
      }

      const {
        stdout,
        stderr = stdout,
        ignoreErrors = true,
        colorMode = 'auto',
        inspectOptions,
        groupIndentation,
      } = options;

      if (!stdout || typeof stdout.write !== 'function') {
        throw new ERR_CONSOLE_WRITABLE_STREAM('stdout');
      }
      if (!stderr || typeof stderr.write !== 'function') {
        throw new ERR_CONSOLE_WRITABLE_STREAM('stderr');
      }

      validateOneOf(colorMode, 'colorMode', ['auto', true, false]);

      if (groupIndentation !== undefined) {
        validateInteger(groupIndentation, 'groupIndentation',
                        0, kMaxGroupIndentation);
      }

      if (inspectOptions !== undefined) {
        validateObject(inspectOptions, 'options.inspectOptions');

        const inspectOptionsMap = isMap(inspectOptions) ?
          inspectOptions : new SafeMap([
            [stdout, inspectOptions],
            [stderr, inspectOptions],
          ]);

        for (const inspectOptions of MapPrototypeValues(inspectOptionsMap)) {
          if (inspectOptions.colors !== undefined &&
              options.colorMode !== undefined) {
            throw new ERR_INCOMPATIBLE_OPTION_PAIR(
              'options.inspectOptions.color', 'colorMode');
          }
        }
        optionsMap.set(this, inspectOptionsMap);
      }

      ArrayPrototypeForEach(ObjectKeys(Console.prototype), (key) => {

        this[key] = FunctionPrototypeBind(this[key], this);
        ObjectDefineProperty(this[key], 'name', {
          __proto__: null,
          value: key,
        });
      });

      this[kBindStreamsEager](stdout, stderr);
      this[kBindProperties](ignoreErrors, colorMode, groupIndentation);
    }

    const consolePropAttributes = {
      writable: true,
      enumerable: false,
      configurable: true,
    };

    ObjectDefineProperty(Console, SymbolHasInstance, {
      __proto__: null,
      value: assignFunctionName(SymbolHasInstance, function(instance) {
        return instance[kIsConsole];
      }),
    });

    const kColorInspectOptions = { colors: true };
    const kNoColorInspectOptions = {};

    const kGroupIndentationString = Symbol('kGroupIndentationString');

    ObjectDefineProperties(Console.prototype, {
      [kBindStreamsEager]: {
        __proto__: null,
        ...consolePropAttributes,

        value: assignFunctionName(kBindStreamsEager, function(stdout, stderr) {
          ObjectDefineProperties(this, {
            '_stdout': { __proto__: null, ...consolePropAttributes, value: stdout },
            '_stderr': { __proto__: null, ...consolePropAttributes, value: stderr },
          });
        }),
      },
      [kBindStreamsLazy]: {
        __proto__: null,
        ...consolePropAttributes,

        value: assignFunctionName(kBindStreamsLazy, function(object) {
          let stdout;
          let stderr;
          ObjectDefineProperties(this, {
            '_stdout': {
              __proto__: null,
              enumerable: false,
              configurable: true,
              get() {
                return stdout ||= object.stdout;
              },
              set(value) { stdout = value; },
            },
            '_stderr': {
              __proto__: null,
              enumerable: false,
              configurable: true,
              get() {
                return stderr ||= object.stderr;
              },
              set(value) { stderr = value; },
            },
          });
        }),
      },
      [kBindProperties]: {
        __proto__: null,
        ...consolePropAttributes,
        value: assignFunctionName(kBindProperties, function(ignoreErrors, colorMode, groupIndentation = 2) {
          ObjectDefineProperties(this, {
            '_stdoutErrorHandler': {
              __proto__: null,
              ...consolePropAttributes,
              value: createWriteErrorHandler(this, kUseStdout),
            },
            '_stderrErrorHandler': {
              ...consolePropAttributes,
              __proto__: null,
              value: createWriteErrorHandler(this, kUseStderr),
            },
            '_ignoreErrors': {
              __proto__: null,
              ...consolePropAttributes,
              value: Boolean(ignoreErrors),
            },
            '_times': { __proto__: null, ...consolePropAttributes, value: new SafeMap() },

            [kCounts]: { __proto__: null, ...consolePropAttributes, value: new SafeMap() },
            [kColorMode]: { __proto__: null, ...consolePropAttributes, value: colorMode },
            [kIsConsole]: { __proto__: null, ...consolePropAttributes, value: true },
            [kGroupIndentationWidth]: {
              __proto__: null,
              ...consolePropAttributes,
              value: groupIndentation,
            },
            [kGroupIndentationString]: {
              __proto__: null,
              ...consolePropAttributes,
              value: '',
            },
            [SymbolToStringTag]: {
              __proto__: null,
              writable: false,
              enumerable: false,
              configurable: true,
              value: 'console',
            },
          });
        }),
      },
      [kWriteToConsole]: {
        __proto__: null,
        ...consolePropAttributes,
        value: assignFunctionName(kWriteToConsole, function(streamSymbol, string) {
          const ignoreErrors = this._ignoreErrors;
          const groupIndent = this[kGroupIndentationString];

          const useStdout = streamSymbol === kUseStdout;
          const stream = useStdout ? this._stdout : this._stderr;
          const errorHandler = useStdout ?
            this._stdoutErrorHandler : this._stderrErrorHandler;

          if (groupIndent.length !== 0) {
            if (StringPrototypeIncludes(string, '\n')) {
              string = RegExpPrototypeSymbolReplace(/\n/g, string, `\n${groupIndent}`);
            }
            string = groupIndent + string;
          }
          string += '\n';

          if (ignoreErrors === false) return stream.write(string);

          try {

            if (stream.listenerCount('error') === 0)
              stream.once('error', noop);

            stream.write(string, errorHandler);
          } catch (e) {

            if (isStackOverflowError(e))
              throw e;

          } finally {
            stream.removeListener('error', noop);
          }
        }),
      },
      [kGetInspectOptions]: {
        __proto__: null,
        ...consolePropAttributes,
        value: assignFunctionName(kGetInspectOptions, function(stream) {
          let color = this[kColorMode];
          if (color === 'auto') {
            color = lazyUtilColors().shouldColorize(stream);
          }

          const inspectOptionsMap = optionsMap.get(this);
          const options = inspectOptionsMap ? MapPrototypeGet(inspectOptionsMap, stream) : undefined;
          if (options) {
            if (options.colors === undefined) {
              options.colors = color;
            }
            return options;
          }

          return color ? kColorInspectOptions : kNoColorInspectOptions;
        }),
      },
      [kFormatForStdout]: {
        __proto__: null,
        ...consolePropAttributes,
        value: assignFunctionName(kFormatForStdout, function(args) {
          if (args.length === 1) {

            const a0 = args[0];
            if (typeof a0 === 'string') {
              return a0;
            }
          }
          const opts = this[kGetInspectOptions](this._stdout);
          ArrayPrototypeUnshift(args, opts);
          return ReflectApply(formatWithOptions, null, args);
        }),
      },
      [kFormatForStderr]: {
        __proto__: null,
        ...consolePropAttributes,
        value: assignFunctionName(kFormatForStderr, function(args) {
          if (args.length === 1) {

            const a0 = args[0];
            if (typeof a0 === 'string') {
              return a0;
            }
          }
          const opts = this[kGetInspectOptions](this._stderr);
          ArrayPrototypeUnshift(args, opts);
          return ReflectApply(formatWithOptions, null, args);
        }),
      },
    });

    function createWriteErrorHandler(instance, streamSymbol) {
      return (err) => {

        const stream = streamSymbol === kUseStdout ?
          instance._stdout : instance._stderr;
        if (err !== null && !stream._writableState.errorEmitted) {

          if (stream.listenerCount('error') === 0) {
            stream.once('error', noop);
          }
        }
      };
    }

    function timeLogImpl(consoleRef, label, formatted, args) {
      if (args === undefined) {
        consoleRef.log('%s: %s', label, formatted);
      } else {
        consoleRef.log('%s: %s', label, formatted, ...new SafeArrayIterator(args));
      }
    }

    const consoleMethods = {
      log(...args) {
        if (onLog.hasSubscribers) {
          onLog.publish(args);
        }
        this[kWriteToConsole](kUseStdout, this[kFormatForStdout](args));
      },

      info(...args) {
        if (onInfo.hasSubscribers) {
          onInfo.publish(args);
        }
        this[kWriteToConsole](kUseStdout, this[kFormatForStdout](args));
      },

      debug(...args) {
        if (onDebug.hasSubscribers) {
          onDebug.publish(args);
        }
        this[kWriteToConsole](kUseStdout, this[kFormatForStdout](args));
      },

      warn(...args) {
        if (onWarn.hasSubscribers) {
          onWarn.publish(args);
        }
        this[kWriteToConsole](kUseStderr, this[kFormatForStderr](args));
      },

      error(...args) {
        if (onError.hasSubscribers) {
          onError.publish(args);
        }
        this[kWriteToConsole](kUseStderr, this[kFormatForStderr](args));
      },

      dir(object, options) {
        this[kWriteToConsole](kUseStdout, inspect(object, {
          customInspect: false,
          ...this[kGetInspectOptions](this._stdout),
          ...options,
        }));
      },

      time(label = 'default') {
        time(this._times, kTraceConsoleCategory, 'console.time()', kNone, label, `time::${label}`);
      },

      timeEnd(label = 'default') {
        timeEnd(this._times, kTraceConsoleCategory, 'console.timeEnd()', kNone, (label, formatted, args) => timeLogImpl(this, label, formatted, args), label, `time::${label}`);
      },

      timeLog(label = 'default', ...data) {
        timeLog(this._times, kTraceConsoleCategory, 'console.timeLog()', kNone, (label, formatted, args) => timeLogImpl(this, label, formatted, args), label, `time::${label}`, data);
      },

      trace: function trace(...args) {
        const err = {
          name: 'Trace',
          message: this[kFormatForStderr](args),
        };
        ErrorCaptureStackTrace(err, trace);
        this.error(err.stack);
      },

      assert(expression, ...args) {
        if (!expression) {
          if (args.length && typeof args[0] === 'string') {
            args[0] = `Assertion failed: ${args[0]}`;
          } else {
            ArrayPrototypeUnshift(args, 'Assertion failed');
          }

          ReflectApply(this.warn, this, args);
        }
      },

      clear() {

        if (this._stdout.isTTY && process.env.TERM !== 'dumb') {

          const {
            cursorTo,
            clearScreenDown,
          } = require('internal/readline/callbacks');
          cursorTo(this._stdout, 0, 0);
          clearScreenDown(this._stdout);
        }
      },

      count(label = 'default') {

        label = `${label}`;
        const counts = this[kCounts];
        let count = counts.get(label);
        if (count === undefined)
          count = 1;
        else
          count++;
        counts.set(label, count);
        trace(kTraceCount, kTraceConsoleCategory, `count::${label}`, 0, count);
        this.log(`${label}: ${count}`);
      },

      countReset(label = 'default') {
        const counts = this[kCounts];
        if (!counts.has(label)) {
          process.emitWarning(`Count for '${label}' does not exist`);
          return;
        }
        trace(kTraceCount, kTraceConsoleCategory, `count::${label}`, 0, 0);
        counts.delete(`${label}`);
      },

      group(...data) {
        if (data.length > 0) {
          ReflectApply(this.log, this, data);
        }

        let currentIndentation = this[kGroupIndentationString];
        currentIndentation += StringPrototypeRepeat(' ', this[kGroupIndentationWidth]);
        this[kGroupIndentationString] = currentIndentation;
      },

      groupEnd() {
        const currentIndentation = this[kGroupIndentationString];
        const newIndentation = StringPrototypeSlice(
          currentIndentation,
          0,
          currentIndentation.length - this[kGroupIndentationWidth],
        );

        this[kGroupIndentationString] = newIndentation;
      },

      table(tabularData, properties) {
        if (properties !== undefined)
          validateArray(properties, 'properties');

        if (tabularData === null || typeof tabularData !== 'object')
          return this.log(tabularData);

        cliTable ??= require('internal/cli_table');
        const final = (k, v) => this.log(cliTable(k, v));

        const _inspect = (v) => {
          const depth = v !== null &&
                        typeof v === 'object' &&
                        !isArray(v) &&
                        ObjectKeys(v).length > 2 ? -1 : 0;
          const opt = {
            depth,
            maxArrayLength: 3,
            breakLength: Infinity,
            ...this[kGetInspectOptions](this._stdout),
          };
          return inspect(v, opt);
        };
        const getIndexArray = (length) => ArrayFrom(
          { length }, (_, i) => _inspect(i));

        const mapIter = isMapIterator(tabularData);
        let isKeyValue = false;
        let i = 0;
        if (mapIter) {
          const res = previewEntries(tabularData, true);
          tabularData = res[0];
          isKeyValue = res[1];
        }

        if (isKeyValue || isMap(tabularData)) {
          const keys = [];
          const values = [];
          let length = 0;
          if (mapIter) {
            for (; i < tabularData.length / 2; ++i) {
              ArrayPrototypePush(keys, _inspect(tabularData[i * 2]));
              ArrayPrototypePush(values, _inspect(tabularData[i * 2 + 1]));
              length++;
            }
          } else {
            for (const { 0: k, 1: v } of tabularData) {
              ArrayPrototypePush(keys, _inspect(k));
              ArrayPrototypePush(values, _inspect(v));
              length++;
            }
          }
          return final([
            iterKey, keyKey, valuesKey,
          ], [
            getIndexArray(length),
            keys,
            values,
          ]);
        }

        const setIter = isSetIterator(tabularData);
        if (setIter)
          tabularData = previewEntries(tabularData);

        const setlike = setIter || mapIter || isSet(tabularData);
        if (setlike) {
          const values = [];
          let length = 0;
          for (const v of tabularData) {
            ArrayPrototypePush(values, _inspect(v));
            length++;
          }
          return final([iterKey, valuesKey], [getIndexArray(length), values]);
        }

        const map = { __proto__: null };
        let hasPrimitives = false;
        const valuesKeyArray = [];
        const indexKeyArray = ObjectKeys(tabularData);

        for (; i < indexKeyArray.length; i++) {
          const item = tabularData[indexKeyArray[i]];
          const primitive = item === null ||
              (typeof item !== 'function' && typeof item !== 'object');
          if (properties === undefined && primitive) {
            hasPrimitives = true;
            valuesKeyArray[i] = _inspect(item);
          } else {
            const keys = properties || ObjectKeys(item);
            for (const key of keys) {
              map[key] ??= [];
              if ((primitive && properties) ||
                   !ObjectPrototypeHasOwnProperty(item, key))
                map[key][i] = '';
              else
                map[key][i] = _inspect(item[key]);
            }
          }
        }

        const keys = ObjectKeys(map);
        const values = ObjectValues(map);
        if (hasPrimitives) {
          ArrayPrototypePush(keys, valuesKey);
          ArrayPrototypePush(values, valuesKeyArray);
        }
        ArrayPrototypeUnshift(keys, indexKey);
        ArrayPrototypeUnshift(values, indexKeyArray);

        return final(keys, values);
      },
    };

    const keyKey = 'Key';
    const valuesKey = 'Values';
    const indexKey = '(index)';
    const iterKey = '(iteration index)';

    const isArray = (v) => ArrayIsArray(v) || isTypedArray(v) || isBuffer(v);

    function noop() {}

    for (const method of ReflectOwnKeys(consoleMethods))
      Console.prototype[method] = consoleMethods[method];

    Console.prototype.dirxml = Console.prototype.log;
    Console.prototype.groupCollapsed = Console.prototype.group;

    function initializeGlobalConsole(globalConsole) {
      globalConsole[kBindStreamsLazy](process);
      const {
        namespace: {
          addSerializeCallback,
          isBuildingSnapshot,
        },
      } = require('internal/v8/startup_snapshot');

      if (!internalBinding('config').hasInspector || !isBuildingSnapshot()) {
        return;
      }
      const { console: consoleFromVM } = internalBinding('inspector');
      const nodeConsoleKeys = ObjectKeys(Console.prototype);
      const vmConsoleKeys = ObjectKeys(consoleFromVM);
      const originalKeys = new SafeSet(vmConsoleKeys.concat(nodeConsoleKeys));
      const inspectorConsoleKeys = new SafeSet();
      for (const key of ObjectKeys(globalConsole)) {
        if (!originalKeys.has(key)) {
          inspectorConsoleKeys.add(key);
        }
      }

      addSerializeCallback(() => {
        for (const key of inspectorConsoleKeys) {
          globalConsole[key] = undefined;
        }
      });
    }

    module.exports = {
      Console,
      kBindStreamsLazy,
      kBindProperties,
      initializeGlobalConsole,
    };
  },

  "internal/console/global": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      FunctionPrototypeBind,
      ObjectAssign,
      ReflectDefineProperty,
      ReflectGetOwnPropertyDescriptor,
      ReflectOwnKeys,
    } = primordials;

    const {
      Console,
      kBindProperties,
    } = require('internal/console/constructor');

    const globalConsole = { __proto__: {} };

    for (const prop of ReflectOwnKeys(Console.prototype)) {
      if (prop === 'constructor') { continue; }
      const desc = ReflectGetOwnPropertyDescriptor(Console.prototype, prop);
      if (typeof desc.value === 'function') {
        const ofV8 = typeof prop === 'string';
        const name = ofV8 ? prop : desc.value.name;
        desc.value = FunctionPrototypeBind(desc.value, globalConsole);
        ReflectDefineProperty(desc.value, 'name', { __proto__: null, value: name });
        if (ofV8) ReflectDefineProperty(desc.value, 'length', { __proto__: null, value: 0 });
      }
      ReflectDefineProperty(globalConsole, prop, desc);
    }

    globalConsole[kBindProperties](true, 'auto');

    globalConsole.Console = Console;
    ObjectAssign(globalConsole, consoleOfV8);

    module.exports = globalConsole;
  },

  "internal/cli_table": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeJoin,
      ArrayPrototypeMap,
      MathCeil,
      MathMax,
      MathMaxApply,
      ObjectPrototypeHasOwnProperty,
      StringPrototypeRepeat,
    } = primordials;

    const { getStringWidth } = require('internal/util/inspect');

    const tableChars = {

      middleMiddle: '─',
      rowMiddle: '┼',
      topRight: '┐',
      topLeft: '┌',
      leftMiddle: '├',
      topMiddle: '┬',
      bottomRight: '┘',
      bottomLeft: '└',
      bottomMiddle: '┴',
      rightMiddle: '┤',
      left: '│ ',
      right: ' │',
      middle: ' │ ',

    };

    const renderRow = (row, columnWidths) => {
      let out = tableChars.left;
      for (let i = 0; i < row.length; i++) {
        const cell = row[i];
        const len = getStringWidth(cell);
        const needed = (columnWidths[i] - len);

        out += cell + StringPrototypeRepeat(' ', MathCeil(needed));
        if (i !== row.length - 1)
          out += tableChars.middle;
      }
      out += tableChars.right;
      return out;
    };

    const table = (head, columns) => {
      const rows = [];
      const columnWidths = ArrayPrototypeMap(head, (h) => getStringWidth(h));
      const longestColumn = MathMaxApply(ArrayPrototypeMap(columns, (a) =>
        a.length));

      for (let i = 0; i < head.length; i++) {
        const column = columns[i];
        for (let j = 0; j < longestColumn; j++) {
          if (rows[j] === undefined)
            rows[j] = [];
          const value = rows[j][i] =
            ObjectPrototypeHasOwnProperty(column, j) ? column[j] : '';
          const width = columnWidths[i] || 0;
          const counted = getStringWidth(value);
          columnWidths[i] = MathMax(width, counted);
        }
      }

      const divider = ArrayPrototypeMap(columnWidths, (i) =>
        StringPrototypeRepeat(tableChars.middleMiddle, i + 2));

      let result = tableChars.topLeft +
                   ArrayPrototypeJoin(divider, tableChars.topMiddle) +
                   tableChars.topRight + '\n' +
                   renderRow(head, columnWidths) + '\n' +
                   tableChars.leftMiddle +
                   ArrayPrototypeJoin(divider, tableChars.rowMiddle) +
                   tableChars.rightMiddle + '\n';

      for (let i = 0; i < rows.length; i++) {
        const row = rows[i];
        result += `${renderRow(row, columnWidths)}\n`;
      }

      result += tableChars.bottomLeft +
                ArrayPrototypeJoin(divider, tableChars.bottomMiddle) +
                tableChars.bottomRight;

      return result;
    };

    module.exports = table;
  },
}, {
  "internal/readline/callbacks": () => ({
    clearScreenDown(stream) {
      stream.write("\x1b[0J");
    },
    cursorTo(stream, x, y) {
      stream.write(y === undefined ? `\x1b[${x + 1}G` : `\x1b[${y + 1};${x + 1}H`);
    },
  }),
});

module.exports = load("console");
load("internal/console/constructor").initializeGlobalConsole(module.exports);
