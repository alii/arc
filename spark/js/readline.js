"use strict";

// node's lib/readline.js and lib/internal/readline

const internal = require("spark:internal");

const load = internal.port(require, {
  "readline": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      DateNow,
      FunctionPrototypeBind,
      FunctionPrototypeCall,
      ObjectDefineProperties,
      ObjectSetPrototypeOf,
      Promise,
      PromiseReject,
      StringPrototypeSlice,
      SymbolDispose,
    } = primordials;

    const {
      clearLine,
      clearScreenDown,
      cursorTo,
      moveCursor,
    } = require('internal/readline/callbacks');
    const emitKeypressEvents = require('internal/readline/emitKeypressEvents');
    const promises = require('readline/promises');

    const {
      AbortError,
    } = require('internal/errors');
    const {
      inspect,
    } = require('internal/util/inspect');
    const {
      kEmptyObject,
      promisify,
    } = require('internal/util');
    const { validateAbortSignal } = require('internal/validators');

    const {
      Interface: _Interface,
      InterfaceConstructor,
      kAddHistory,
      kDecoder,
      kDeleteLeft,
      kDeleteLineLeft,
      kDeleteLineRight,
      kDeleteRight,
      kDeleteWordLeft,
      kDeleteWordRight,
      kGetDisplayPos,
      kHistoryNext,
      kHistoryPrev,
      kInsertString,
      kLine,
      kLine_buffer,
      kMoveCursor,
      kNormalWrite,
      kOldPrompt,
      kOnLine,
      kPreviousKey,
      kPrompt,
      kQuestion,
      kQuestionCallback,
      kQuestionCancel,
      kRefreshLine,
      kSawKeyPress,
      kSawReturnAt,
      kSetRawMode,
      kTabComplete,
      kTabCompleter,
      kTtyWrite,
      kWordLeft,
      kWordRight,
      kWriteToOutput,
    } = require('internal/readline/interface');
    let addAbortListener;

    function Interface(input, output, completer, terminal) {
      if (!(this instanceof Interface)) {
        return new Interface(input, output, completer, terminal);
      }

      if (input?.input &&
          typeof input.completer === 'function' && input.completer.length !== 2) {
        const { completer } = input;
        input.completer = (v, cb) => cb(null, completer(v));
      } else if (typeof completer === 'function' && completer.length !== 2) {
        const realCompleter = completer;
        completer = (v, cb) => cb(null, realCompleter(v));
      }

      FunctionPrototypeCall(InterfaceConstructor, this,
                            input, output, completer, terminal);

      if (this.terminal && process.env.TERM === 'dumb') {
        this._ttyWrite = FunctionPrototypeBind(_ttyWriteDumb, this);
      }
    }

    ObjectSetPrototypeOf(Interface.prototype, _Interface.prototype);
    ObjectSetPrototypeOf(Interface, _Interface);

    Interface.prototype.question = function question(query, options, cb) {
      cb = typeof options === 'function' ? options : cb;
      if (options === null || typeof options !== 'object') {
        options = kEmptyObject;
      }

      if (options.signal) {
        validateAbortSignal(options.signal, 'options.signal');
        if (options.signal.aborted) {
          return;
        }

        const onAbort = () => {
          this[kQuestionCancel]();
        };
        addAbortListener ??= require('internal/events/abort_listener').addAbortListener;
        const disposable = addAbortListener(options.signal, onAbort);
        const originalCb = cb;
        cb = typeof cb === 'function' ? (answer) => {
          disposable[SymbolDispose]();
          return originalCb(answer);
        } : disposable[SymbolDispose];
      }

      if (typeof cb === 'function') {
        this[kQuestion](query, cb);
      }
    };
    Interface.prototype.question[promisify.custom] = function question(query, options) {
      if (options === null || typeof options !== 'object') {
        options = kEmptyObject;
      }

      if (options.signal?.aborted) {
        return PromiseReject(
          new AbortError(undefined, { cause: options.signal.reason }));
      }

      return new Promise((resolve, reject) => {
        let cb = resolve;

        if (options.signal) {
          const onAbort = () => {
            reject(new AbortError(undefined, { cause: options.signal.reason }));
          };
          addAbortListener ??= require('internal/events/abort_listener').addAbortListener;
          const disposable = addAbortListener(options.signal, onAbort);
          cb = (answer) => {
            disposable[SymbolDispose]();
            resolve(answer);
          };
        }

        this.question(query, options, cb);
      });
    };

    function createInterface(input, output, completer, terminal) {
      return new Interface(input, output, completer, terminal);
    }

    ObjectDefineProperties(Interface.prototype, {

      [kSetRawMode]: {
        __proto__: null,
        get() {
          return this._setRawMode;
        },
      },
      [kOnLine]: {
        __proto__: null,
        get() {
          return this._onLine;
        },
      },
      [kWriteToOutput]: {
        __proto__: null,
        get() {
          return this._writeToOutput;
        },
      },
      [kAddHistory]: {
        __proto__: null,
        get() {
          return this._addHistory;
        },
      },
      [kRefreshLine]: {
        __proto__: null,
        get() {
          return this._refreshLine;
        },
      },
      [kNormalWrite]: {
        __proto__: null,
        get() {
          return this._normalWrite;
        },
      },
      [kInsertString]: {
        __proto__: null,
        get() {
          return this._insertString;
        },
      },
      [kTabComplete]: {
        __proto__: null,
        get() {
          return this._tabComplete;
        },
      },
      [kWordLeft]: {
        __proto__: null,
        get() {
          return this._wordLeft;
        },
      },
      [kWordRight]: {
        __proto__: null,
        get() {
          return this._wordRight;
        },
      },
      [kDeleteLeft]: {
        __proto__: null,
        get() {
          return this._deleteLeft;
        },
      },
      [kDeleteRight]: {
        __proto__: null,
        get() {
          return this._deleteRight;
        },
      },
      [kDeleteWordLeft]: {
        __proto__: null,
        get() {
          return this._deleteWordLeft;
        },
      },
      [kDeleteWordRight]: {
        __proto__: null,
        get() {
          return this._deleteWordRight;
        },
      },
      [kDeleteLineLeft]: {
        __proto__: null,
        get() {
          return this._deleteLineLeft;
        },
      },
      [kDeleteLineRight]: {
        __proto__: null,
        get() {
          return this._deleteLineRight;
        },
      },
      [kLine]: {
        __proto__: null,
        get() {
          return this._line;
        },
      },
      [kHistoryNext]: {
        __proto__: null,
        get() {
          return this._historyNext;
        },
      },
      [kHistoryPrev]: {
        __proto__: null,
        get() {
          return this._historyPrev;
        },
      },
      [kGetDisplayPos]: {
        __proto__: null,
        get() {
          return this._getDisplayPos;
        },
      },
      [kMoveCursor]: {
        __proto__: null,
        get() {
          return this._moveCursor;
        },
      },
      [kTtyWrite]: {
        __proto__: null,
        get() {
          return this._ttyWrite;
        },
      },

      _decoder: {
        __proto__: null,
        get() {
          return this[kDecoder];
        },
        set(value) {
          this[kDecoder] = value;
        },
      },
      _line_buffer: {
        __proto__: null,
        get() {
          return this[kLine_buffer];
        },
        set(value) {
          this[kLine_buffer] = value;
        },
      },
      _oldPrompt: {
        __proto__: null,
        get() {
          return this[kOldPrompt];
        },
        set(value) {
          this[kOldPrompt] = value;
        },
      },
      _previousKey: {
        __proto__: null,
        get() {
          return this[kPreviousKey];
        },
        set(value) {
          this[kPreviousKey] = value;
        },
      },
      _prompt: {
        __proto__: null,
        get() {
          return this[kPrompt];
        },
        set(value) {
          this[kPrompt] = value;
        },
      },
      _questionCallback: {
        __proto__: null,
        get() {
          return this[kQuestionCallback];
        },
        set(value) {
          this[kQuestionCallback] = value;
        },
      },
      _sawKeyPress: {
        __proto__: null,
        get() {
          return this[kSawKeyPress];
        },
        set(value) {
          this[kSawKeyPress] = value;
        },
      },
      _sawReturnAt: {
        __proto__: null,
        get() {
          return this[kSawReturnAt];
        },
        set(value) {
          this[kSawReturnAt] = value;
        },
      },
    });

    Interface.prototype._setRawMode = _Interface.prototype[kSetRawMode];
    Interface.prototype._onLine = _Interface.prototype[kOnLine];
    Interface.prototype._writeToOutput = _Interface.prototype[kWriteToOutput];
    Interface.prototype._addHistory = _Interface.prototype[kAddHistory];
    Interface.prototype._refreshLine = _Interface.prototype[kRefreshLine];
    Interface.prototype._normalWrite = _Interface.prototype[kNormalWrite];
    Interface.prototype._insertString = _Interface.prototype[kInsertString];
    Interface.prototype._tabComplete = function(lastKeypressWasTab) {

      this.pause();
      const string = StringPrototypeSlice(this.line, 0, this.cursor);
      this.completer(string, (err, value) => {
        this.resume();

        if (err) {
          this._writeToOutput(`Tab completion error: ${inspect(err)}`);
          return;
        }

        this[kTabCompleter](lastKeypressWasTab, value);
      });
    };
    Interface.prototype._wordLeft = _Interface.prototype[kWordLeft];
    Interface.prototype._wordRight = _Interface.prototype[kWordRight];
    Interface.prototype._deleteLeft = _Interface.prototype[kDeleteLeft];
    Interface.prototype._deleteRight = _Interface.prototype[kDeleteRight];
    Interface.prototype._deleteWordLeft = _Interface.prototype[kDeleteWordLeft];
    Interface.prototype._deleteWordRight = _Interface.prototype[kDeleteWordRight];
    Interface.prototype._deleteLineLeft = _Interface.prototype[kDeleteLineLeft];
    Interface.prototype._deleteLineRight = _Interface.prototype[kDeleteLineRight];
    Interface.prototype._line = _Interface.prototype[kLine];
    Interface.prototype._historyNext = _Interface.prototype[kHistoryNext];
    Interface.prototype._historyPrev = _Interface.prototype[kHistoryPrev];
    Interface.prototype._getDisplayPos = _Interface.prototype[kGetDisplayPos];
    Interface.prototype._getCursorPos = _Interface.prototype.getCursorPos;
    Interface.prototype._moveCursor = _Interface.prototype[kMoveCursor];
    Interface.prototype._ttyWrite = _Interface.prototype[kTtyWrite];

    function _ttyWriteDumb(s, key) {
      key ||= kEmptyObject;
      if (key.name === 'escape') return;

      if (this[kSawReturnAt] && key.name !== 'enter')
        this[kSawReturnAt] = 0;

      if (key.ctrl) {
        if (key.name === 'c') {
          if (this.listenerCount('SIGINT') > 0) {
            this.emit('SIGINT');
          } else {

            this.close();
          }

          return;
        } else if (key.name === 'd') {
          this.close();
          return;
        }
      }

      switch (key.name) {
        case 'return':
          this[kSawReturnAt] = DateNow();
          this._line();
          break;

        case 'enter':

          if (this[kSawReturnAt] === 0 ||
              DateNow() - this[kSawReturnAt] > this.crlfDelay) {
            this._line();
          }
          this[kSawReturnAt] = 0;
          break;

        default:
          if (typeof s === 'string' && s) {
            this.line += s;
            this.cursor += s.length;
            this._writeToOutput(s);
          }
      }
    }

    module.exports = {
      Interface,
      clearLine,
      clearScreenDown,
      createInterface,
      cursorTo,
      emitKeypressEvents,
      moveCursor,
      promises,
    };
  },

  "readline/promises": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      Promise,
      SymbolDispose,
    } = primordials;

    const {
      Readline,
    } = require('internal/readline/promises');

    const {
      Interface: _Interface,
      kQuestion,
      kQuestionCancel,
      kQuestionReject,
    } = require('internal/readline/interface');

    const {
      AbortError,
    } = require('internal/errors');
    const { validateAbortSignal } = require('internal/validators');

    const {
      kEmptyObject,
    } = require('internal/util');
    let addAbortListener;

    class Interface extends _Interface {
      question(query, options = kEmptyObject) {
        return new Promise((resolve, reject) => {
          let cb = resolve;

          if (options?.signal) {
            validateAbortSignal(options.signal, 'options.signal');
            if (options.signal.aborted) {
              return reject(
                new AbortError(undefined, { cause: options.signal.reason }));
            }

            const onAbort = () => {
              this[kQuestionCancel]();
              reject(new AbortError(undefined, { cause: options.signal.reason }));
            };
            addAbortListener ??= require('internal/events/abort_listener').addAbortListener;
            const disposable = addAbortListener(options.signal, onAbort);

            cb = (answer) => {
              disposable[SymbolDispose]();
              resolve(answer);
            };
          }

          this[kQuestionReject] = reject;

          this[kQuestion](query, cb);
        });
      }
    }

    function createInterface(input, output, completer, terminal) {
      return new Interface(input, output, completer, terminal);
    }

    module.exports = {
      Interface,
      Readline,
      createInterface,
    };
  },

  "internal/readline/callbacks": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      NumberIsNaN,
    } = primordials;

    const {
      codes: {
        ERR_INVALID_ARG_VALUE,
        ERR_INVALID_CURSOR_POS,
      },
    } = require('internal/errors');

    const {
      validateFunction,
    } = require('internal/validators');
    const {
      CSI,
    } = require('internal/readline/utils');

    const {
      kClearLine,
      kClearScreenDown,
      kClearToLineBeginning,
      kClearToLineEnd,
    } = CSI;

    function cursorTo(stream, x, y, callback) {
      if (callback !== undefined) {
        validateFunction(callback, 'callback');
      }

      if (typeof y === 'function') {
        callback = y;
        y = undefined;
      }

      if (NumberIsNaN(x)) throw new ERR_INVALID_ARG_VALUE('x', x);
      if (NumberIsNaN(y)) throw new ERR_INVALID_ARG_VALUE('y', y);

      if (stream == null || (typeof x !== 'number' && typeof y !== 'number')) {
        if (typeof callback === 'function') process.nextTick(callback, null);
        return true;
      }

      if (typeof x !== 'number') throw new ERR_INVALID_CURSOR_POS();

      const data = typeof y !== 'number' ? CSI`${x + 1}G` : CSI`${y + 1};${x + 1}H`;
      return stream.write(data, callback);
    }

    function moveCursor(stream, dx, dy, callback) {
      if (callback !== undefined) {
        validateFunction(callback, 'callback');
      }

      if (stream == null || !(dx || dy)) {
        if (typeof callback === 'function') process.nextTick(callback, null);
        return true;
      }

      let data = '';

      if (dx < 0) {
        data += CSI`${-dx}D`;
      } else if (dx > 0) {
        data += CSI`${dx}C`;
      }

      if (dy < 0) {
        data += CSI`${-dy}A`;
      } else if (dy > 0) {
        data += CSI`${dy}B`;
      }

      return stream.write(data, callback);
    }

    function clearLine(stream, dir, callback) {
      if (callback !== undefined) {
        validateFunction(callback, 'callback');
      }

      if (stream === null || stream === undefined) {
        if (typeof callback === 'function') process.nextTick(callback, null);
        return true;
      }

      const type =
        dir < 0 ? kClearToLineBeginning : dir > 0 ? kClearToLineEnd : kClearLine;
      return stream.write(type, callback);
    }

    function clearScreenDown(stream, callback) {
      if (callback !== undefined) {
        validateFunction(callback, 'callback');
      }

      if (stream === null || stream === undefined) {
        if (typeof callback === 'function') process.nextTick(callback, null);
        return true;
      }

      return stream.write(kClearScreenDown, callback);
    }

    module.exports = {
      clearLine,
      clearScreenDown,
      cursorTo,
      moveCursor,
    };
  },

  "internal/readline/emitKeypressEvents": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      SafeStringIterator,
      Symbol,
    } = primordials;

    const {
      charLengthAt,
      CSI,
      emitKeys,
    } = require('internal/readline/utils');
    const {
      kSawKeyPress,
    } = require('internal/readline/interface');

    const { clearTimeout, setTimeout } = require('timers');
    const {
      kEscape,
    } = CSI;

    const { StringDecoder } = require('string_decoder');

    const KEYPRESS_DECODER = Symbol('keypress-decoder');
    const ESCAPE_DECODER = Symbol('escape-decoder');

    const ESCAPE_CODE_TIMEOUT = 500;

    function emitKeypressEvents(stream, iface = { __proto__: null }) {
      if (stream[KEYPRESS_DECODER]) return;

      stream[KEYPRESS_DECODER] = new StringDecoder('utf8');

      stream[ESCAPE_DECODER] = emitKeys(stream);
      stream[ESCAPE_DECODER].next();

      const triggerEscape = () => stream[ESCAPE_DECODER].next('');
      const { escapeCodeTimeout = ESCAPE_CODE_TIMEOUT } = iface;
      let timeoutId;

      function onData(input) {
        if (stream.listenerCount('keypress') > 0) {
          const string = stream[KEYPRESS_DECODER].write(input);
          if (string) {
            clearTimeout(timeoutId);

            iface[kSawKeyPress] = charLengthAt(string, 0) === string.length;
            iface.isCompletionEnabled = false;

            let length = 0;
            for (const character of new SafeStringIterator(string)) {
              length += character.length;
              if (length === string.length) {
                iface.isCompletionEnabled = true;
              }

              try {
                stream[ESCAPE_DECODER].next(character);

                if (length === string.length && character === kEscape) {
                  timeoutId = setTimeout(triggerEscape, escapeCodeTimeout);
                }
              } catch (err) {

                stream[ESCAPE_DECODER] = emitKeys(stream);
                stream[ESCAPE_DECODER].next();
                throw err;
              }
            }
          }
        } else {

          stream.removeListener('data', onData);
          stream.on('newListener', onNewListener);
        }
      }

      function onNewListener(event) {
        if (event === 'keypress') {
          stream.on('data', onData);
          stream.removeListener('newListener', onNewListener);
        }
      }

      if (stream.listenerCount('keypress') > 0) {
        stream.on('data', onData);
      } else {
        stream.on('newListener', onNewListener);
      }
    }

    module.exports = emitKeypressEvents;
  },

  "internal/readline/interface": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayFrom,
      ArrayPrototypeFilter,
      ArrayPrototypeJoin,
      ArrayPrototypeMap,
      ArrayPrototypePop,
      ArrayPrototypePush,
      ArrayPrototypeReverse,
      ArrayPrototypeShift,
      ArrayPrototypeUnshift,
      DateNow,
      FunctionPrototypeCall,
      MathCeil,
      MathFloor,
      MathMax,
      MathMaxApply,
      NumberIsFinite,
      ObjectDefineProperties,
      ObjectSetPrototypeOf,
      RegExpPrototypeExec,
      RegExpPrototypeSymbolSplit,
      SafeStringIterator,
      StringPrototypeCodePointAt,
      StringPrototypeEndsWith,
      StringPrototypeIncludes,
      StringPrototypeRepeat,
      StringPrototypeReplaceAll,
      StringPrototypeSlice,
      StringPrototypeSplit,
      StringPrototypeStartsWith,
      Symbol,
      SymbolAsyncIterator,
      SymbolDispose,
    } = primordials;

    const {
      AbortError,
      codes: {
        ERR_INVALID_ARG_VALUE,
        ERR_USE_AFTER_CLOSE,
      },
    } = require('internal/errors');

    const {
      validateAbortSignal,
      validateString,
      validateUint32,
    } = require('internal/validators');
    const {
      assignFunctionName,
      kEmptyObject,
    } = require('internal/util');
    const {
      inspect,
      getStringWidth,
      stripVTControlCharacters,
    } = require('internal/util/inspect');
    const EventEmitter = require('events');
    const { addAbortListener } = require('internal/events/abort_listener');
    const {
      charLengthAt,
      charLengthLeft,
      commonPrefix,
      kSubstringSearch,
    } = require('internal/readline/utils');
    let emitKeypressEvents;
    let kFirstEventParam;
    const {
      clearScreenDown,
      cursorTo,
      moveCursor,
    } = require('internal/readline/callbacks');

    const { StringDecoder } = require('string_decoder');
    const { ReplHistory } = require('internal/repl/history');

    const kMaxUndoRedoStackSize = 2048;
    const kMincrlfDelay = 100;

    const lineEnding = /\r?\n|\r(?!\n)|\u2028|\u2029/g;

    const kLineObjectStream = Symbol('line object stream');
    const kQuestionCancel = Symbol('kQuestionCancel');
    const kQuestion = Symbol('kQuestion');

    const ESCAPE_CODE_TIMEOUT = 500;

    const kMaxLengthOfKillRing = 32;

    const kMultilinePrompt = Symbol('| ');

    const kAddHistory = Symbol('_addHistory');
    const kBeforeEdit = Symbol('_beforeEdit');
    const kDecoder = Symbol('_decoder');
    const kDeleteLeft = Symbol('_deleteLeft');
    const kDeleteLineLeft = Symbol('_deleteLineLeft');
    const kDeleteLineRight = Symbol('_deleteLineRight');
    const kDeleteRight = Symbol('_deleteRight');
    const kDeleteWordLeft = Symbol('_deleteWordLeft');
    const kDeleteWordRight = Symbol('_deleteWordRight');
    const kGetDisplayPos = Symbol('_getDisplayPos');
    const kHistoryNext = Symbol('_historyNext');
    const kMoveDownOrHistoryNext = Symbol('_moveDownOrHistoryNext');
    const kHistoryPrev = Symbol('_historyPrev');
    const kMoveUpOrHistoryPrev = Symbol('_moveUpOrHistoryPrev');
    const kInsertString = Symbol('_insertString');
    const kLine = Symbol('_line');
    const kLine_buffer = Symbol('_line_buffer');
    const kKillRing = Symbol('_killRing');
    const kKillRingCursor = Symbol('_killRingCursor');
    const kMoveCursor = Symbol('_moveCursor');
    const kNormalWrite = Symbol('_normalWrite');
    const kOldPrompt = Symbol('_oldPrompt');
    const kOnLine = Symbol('_onLine');
    const kSetLine = Symbol('_setLine');
    const kPreviousKey = Symbol('_previousKey');
    const kPrompt = Symbol('_prompt');
    const kPushToKillRing = Symbol('_pushToKillRing');
    const kPushToUndoStack = Symbol('_pushToUndoStack');
    const kQuestionCallback = Symbol('_questionCallback');
    const kLastCommandErrored = Symbol('_lastCommandErrored');
    const kQuestionReject = Symbol('_questionReject');
    const kRedo = Symbol('_redo');
    const kRedoStack = Symbol('_redoStack');
    const kRefreshLine = Symbol('_refreshLine');
    const kSawKeyPress = Symbol('_sawKeyPress');
    const kSawReturnAt = Symbol('_sawReturnAt');
    const kSetRawMode = Symbol('_setRawMode');
    const kTabComplete = Symbol('_tabComplete');
    const kTabCompleter = Symbol('_tabCompleter');
    const kTtyWrite = Symbol('_ttyWrite');
    const kUndo = Symbol('_undo');
    const kUndoStack = Symbol('_undoStack');
    const kIsMultiline = Symbol('_isMultiline');
    const kWordLeft = Symbol('_wordLeft');
    const kWordRight = Symbol('_wordRight');
    const kWriteToOutput = Symbol('_writeToOutput');
    const kYank = Symbol('_yank');
    const kYanking = Symbol('_yanking');
    const kYankPop = Symbol('_yankPop');
    const kSavePreviousState = Symbol('_savePreviousState');
    const kRestorePreviousState = Symbol('_restorePreviousState');
    const kPreviousLine = Symbol('_previousLine');
    const kPreviousCursor = Symbol('_previousCursor');
    const kPreviousCursorCols = Symbol('_previousCursorCols');
    const kMultilineMove = Symbol('_multilineMove');
    const kPreviousPrevRows = Symbol('_previousPrevRows');
    const kAddNewLineOnTTY = Symbol('_addNewLineOnTTY');
    const kColorize = Symbol('_colorize');

    function InterfaceConstructor(input, output, completer, terminal) {
      this[kSawReturnAt] = 0;

      this.isCompletionEnabled = true;
      this[kSawKeyPress] = false;
      this[kColorize] = undefined;
      this[kPreviousKey] = null;
      this.escapeCodeTimeout = ESCAPE_CODE_TIMEOUT;
      this.tabSize = 8;

      FunctionPrototypeCall(EventEmitter, this);

      let crlfDelay;
      let prompt = '> ';
      let signal;
      let historyOptions;

      if (input?.input) {

        output = input.output;
        completer = input.completer;
        terminal = input.terminal;
        signal = input.signal;

        const historySize = input.historySize;
        const history = input.history;
        const removeHistoryDuplicates = input.removeHistoryDuplicates;
        this[kColorize] = input.colorize;

        if (input.tabSize !== undefined) {
          validateUint32(input.tabSize, 'tabSize', true);
          this.tabSize = input.tabSize;
        }
        if (input.prompt !== undefined) {
          prompt = input.prompt;
        }
        if (input.escapeCodeTimeout !== undefined) {
          if (NumberIsFinite(input.escapeCodeTimeout)) {
            this.escapeCodeTimeout = input.escapeCodeTimeout;
          } else {
            throw new ERR_INVALID_ARG_VALUE(
              'input.escapeCodeTimeout',
              this.escapeCodeTimeout,
            );
          }
        }

        if (signal) {
          validateAbortSignal(signal, 'options.signal');
        }

        crlfDelay = input.crlfDelay;
        input = input.input;

        historyOptions = {
          __proto__: null,
          size: historySize,
          history,
          removeHistoryDuplicates,
        };
      }

      this.setupHistoryManager(historyOptions ?? input);

      if (completer !== undefined && typeof completer !== 'function') {
        throw new ERR_INVALID_ARG_VALUE('completer', completer);
      }

      if (terminal === undefined && !(output === null || output === undefined)) {
        terminal = !!output.isTTY;
      }

      const self = this;

      this.line = '';
      this[kIsMultiline] = false;
      this[kSubstringSearch] = null;
      this.output = output;
      this.input = input;
      this[kUndoStack] = [];
      this[kRedoStack] = [];
      this[kPreviousCursorCols] = -1;

      this[kKillRing] = [];
      this[kKillRingCursor] = 0;

      this.crlfDelay = crlfDelay ?
        MathMax(kMincrlfDelay, crlfDelay) :
        kMincrlfDelay;
      this.completer = completer;

      this.setPrompt(prompt);

      this.terminal = !!terminal;

      function onerror(err) {
        self.emit('error', err);
      }

      function ondata(data) {
        self[kNormalWrite](data);
      }

      function onend() {
        if (
          typeof self[kLine_buffer] === 'string' &&
            self[kLine_buffer].length > 0
        ) {
          self.emit('line', self[kLine_buffer]);
        }
        self.close();
      }

      function ontermend() {
        if (typeof self.line === 'string' && self.line.length > 0) {
          self.emit('line', self.line);
        }
        self.close();
      }

      function onkeypress(s, key) {
        self[kTtyWrite](s, key);
        if (key?.sequence) {

          const ch = StringPrototypeCodePointAt(key.sequence, 0);
          if (ch >= 0xd800 && ch <= 0xdfff) self[kRefreshLine]();
        }
      }

      function onresize() {
        self[kRefreshLine]();
      }

      this[kLineObjectStream] = undefined;

      input.on('error', onerror);

      if (!this.terminal) {
        function onSelfCloseWithoutTerminal() {
          input.removeListener('data', ondata);
          input.removeListener('error', onerror);
          input.removeListener('end', onend);
        }

        input.on('data', ondata);
        input.on('end', onend);
        self.once('close', onSelfCloseWithoutTerminal);
        this[kDecoder] = new StringDecoder('utf8');
      } else {
        function onSelfCloseWithTerminal() {
          input.removeListener('keypress', onkeypress);
          input.removeListener('error', onerror);
          input.removeListener('end', ontermend);
          if (output !== null && output !== undefined) {
            output.removeListener('resize', onresize);
          }
        }

        emitKeypressEvents ??= require('internal/readline/emitKeypressEvents');
        emitKeypressEvents(input, this);

        input.on('keypress', onkeypress);
        input.on('end', ontermend);

        this[kSetRawMode](true);
        this.terminal = true;

        this.cursor = 0;

        if (output !== null && output !== undefined)
          output.on('resize', onresize);

        self.once('close', onSelfCloseWithTerminal);
      }

      if (signal) {
        const onAborted = () => self.close();
        if (signal.aborted) {
          process.nextTick(onAborted);
        } else {
          const disposable = addAbortListener(signal, onAborted);
          self.once('close', disposable[SymbolDispose]);
        }
      }

      this[kSetLine]('');

      input.resume();
    }

    ObjectSetPrototypeOf(InterfaceConstructor.prototype, EventEmitter.prototype);
    ObjectSetPrototypeOf(InterfaceConstructor, EventEmitter);

    const kHistoryAccessorDescriptors = {
      __proto__: null,
      history: {
        __proto__: null, configurable: true, enumerable: true,
        get() { return this.historyManager.history; },
        set(newHistory) { return this.historyManager.history = newHistory; },
      },
      historyIndex: {
        __proto__: null, configurable: true, enumerable: true,
        get() { return this.historyManager.index; },
        set(historyIndex) { return this.historyManager.index = historyIndex; },
      },
      historySize: {
        __proto__: null, configurable: true, enumerable: true,
        get() { return this.historyManager.size; },
      },
      isFlushing: {
        __proto__: null, configurable: true, enumerable: true,
        get() { return this.historyManager.isFlushing; },
      },
    };

    class Interface extends InterfaceConstructor {
      get columns() {
        if (this.output?.columns) return this.output.columns;
        return Infinity;
      }

      setPrompt(prompt) {
        this[kPrompt] = prompt;
      }

      getPrompt() {
        return this[kPrompt];
      }

      setupHistoryManager(options) {
        this.historyManager = new ReplHistory(this, options);

        if (options.onHistoryFileLoaded) {
          this.historyManager.initialize(options.onHistoryFileLoaded);
        }

        ObjectDefineProperties(this, kHistoryAccessorDescriptors);
      }

      [kSetRawMode](mode) {
        const wasInRawMode = this.input.isRaw;

        if (typeof this.input.setRawMode === 'function') {
          this.input.setRawMode(mode);
        }

        return wasInRawMode;
      }

      prompt(preserveCursor) {
        if (this.paused) this.resume();
        if (this.terminal && process.env.TERM !== 'dumb') {
          if (!preserveCursor) this.cursor = 0;
          this[kRefreshLine]();
        } else {
          this[kWriteToOutput](this[kPrompt]);
        }
      }

      [kQuestion](query, cb) {
        if (this.closed) {
          throw new ERR_USE_AFTER_CLOSE('readline');
        }
        if (this[kQuestionCallback]) {
          this.prompt();
        } else {
          this[kOldPrompt] = this[kPrompt];
          this.setPrompt(query);
          this[kQuestionCallback] = cb;
          this.prompt();
        }
      }

      [kSetLine](line = '') {
        this.line = line;
        this[kIsMultiline] = StringPrototypeIncludes(line, '\n');
      }

      [kOnLine](line) {
        if (this[kQuestionCallback]) {
          const cb = this[kQuestionCallback];
          this[kQuestionCallback] = null;
          this.setPrompt(this[kOldPrompt]);
          cb(line);
        } else {
          this.emit('line', line);
        }
      }

      [kBeforeEdit](oldText, oldCursor) {
        this[kPushToUndoStack](oldText, oldCursor);
      }

      [kQuestionCancel]() {
        if (this[kQuestionCallback]) {
          this[kQuestionCallback] = null;
          this.setPrompt(this[kOldPrompt]);
          this.clearLine();
        }
      }

      [kWriteToOutput](stringToWrite) {
        validateString(stringToWrite, 'stringToWrite');

        if (this.output !== null && this.output !== undefined) {
          this.output.write(stringToWrite);
        }
      }

      [kAddHistory]() {
        return this.historyManager.addHistory(this[kIsMultiline], this[kLastCommandErrored]);
      }

      [kRefreshLine]() {

        const line = this[kPrompt] + this.line;
        const dispPos = this[kGetDisplayPos](line);
        const lineCols = dispPos.cols;
        const lineRows = dispPos.rows;

        const cursorPos = this.getCursorPos();

        const prevRows = this.prevRows || 0;
        if (prevRows > 0) {
          moveCursor(this.output, 0, -prevRows);
        }

        cursorTo(this.output, 0);

        clearScreenDown(this.output);

        if (this[kIsMultiline]) {
          const lines = StringPrototypeSplit(this.line, '\n');

          this[kWriteToOutput](this[kPrompt] +
                               (this[kColorize]?.(lines[0]) ?? lines[0]));

          for (let i = 1; i < lines.length; i++) {
            this[kWriteToOutput](`\n${kMultilinePrompt.description}` +
                                 (this[kColorize]?.(lines[i]) ?? lines[i]));
          }
        } else {

          this[kWriteToOutput](this[kPrompt] +
                               (this[kColorize]?.(this.line) ?? this.line));
        }

        if (lineCols === 0) {
          this[kWriteToOutput](' ');
        }

        cursorTo(this.output, cursorPos.cols);

        const diff = lineRows - cursorPos.rows;
        if (diff > 0) {
          moveCursor(this.output, 0, -diff);
        }

        this.prevRows = cursorPos.rows;
      }

      close() {
        if (this.closed) return;
        this.pause();
        if (this.terminal) {
          this[kSetRawMode](false);
        }
        this.closed = true;
        this.emit('close');
      }

      pause() {
        if (this.closed) {
          throw new ERR_USE_AFTER_CLOSE('readline');
        }
        if (this.paused) return;
        this.input.pause();
        this.paused = true;
        this.emit('pause');
        return this;
      }

      resume() {
        if (this.closed) {
          throw new ERR_USE_AFTER_CLOSE('readline');
        }
        if (!this.paused) return;
        this.input.resume();
        this.paused = false;
        this.emit('resume');
        return this;
      }

      write(d, key) {
        if (this.closed) {
          throw new ERR_USE_AFTER_CLOSE('readline');
        }
        if (this.paused) this.resume();
        if (this.terminal) {
          this[kTtyWrite](d, key);
        } else {
          this[kNormalWrite](d);
        }
      }

      [kNormalWrite](b) {
        if (b === undefined) {
          return;
        }
        let string = this[kDecoder].write(b);
        if (
          this[kSawReturnAt] &&
          DateNow() - this[kSawReturnAt] <= this.crlfDelay
        ) {
          if (StringPrototypeCodePointAt(string) === 10) string = StringPrototypeSlice(string, 1);
          this[kSawReturnAt] = 0;
        }

        if (!string) {
          return;
        }

        const lines =
          StringPrototypeIncludes(string, '\r') ||
          StringPrototypeIncludes(string, '\u2028') ||
          StringPrototypeIncludes(string, '\u2029') ?
            RegExpPrototypeSymbolSplit(lineEnding, string) :
            StringPrototypeSplit(string, '\n');
        const lastIndex = lines.length - 1;
        if (lastIndex === 0) {

          if (this[kLine_buffer]) {
            this[kLine_buffer] += string;
          } else {
            this[kLine_buffer] = string;
          }
          return;
        }

        this[kSawReturnAt] = StringPrototypeEndsWith(string, '\r') ?
          DateNow() :
          0;

        let first = lines[0];
        if (this[kLine_buffer]) {
          first = this[kLine_buffer] + first;
        }

        this[kLine_buffer] = lines[lastIndex];
        this[kOnLine](first);
        for (let i = 1; i < lastIndex; i++) {
          this[kOnLine](lines[i]);
        }
      }

      [kInsertString](c) {
        this[kBeforeEdit](this.line, this.cursor);
        if (!this.isCompletionEnabled) {
          if (this.cursor < this.line.length) {
            const beg = StringPrototypeSlice(this.line, 0, this.cursor);
            const end = StringPrototypeSlice(
              this.line,
              this.cursor,
              this.line.length,
            );
            this.line = beg + c + end;
          } else {
            this.line += c;
          }
          this.cursor += c.length;
          if (this[kColorize] === undefined) {
            this[kWriteToOutput](c);
          } else {
            this[kRefreshLine]();
          }
          return;
        }
        if (this.cursor < this.line.length) {
          const beg = StringPrototypeSlice(this.line, 0, this.cursor);
          const end = StringPrototypeSlice(
            this.line,
            this.cursor,
            this.line.length,
          );
          this[kSetLine](beg + c + end);
          this.cursor += c.length;
          this[kRefreshLine]();
        } else {
          const oldPos = this.getCursorPos();
          this.line += c;
          this.cursor += c.length;
          const newPos = this.getCursorPos();

          if (oldPos.rows < newPos.rows || this[kColorize] !== undefined) {
            this[kRefreshLine]();
          } else {
            this[kWriteToOutput](c);
          }
        }
      }

      async [kTabComplete](lastKeypressWasTab) {
        this.pause();
        const string = StringPrototypeSlice(this.line, 0, this.cursor);
        let value;
        try {
          value = await this.completer(string);
        } catch (err) {
          this[kWriteToOutput](`Tab completion error: ${inspect(err)}`);
          return;
        } finally {
          this.resume();
        }
        this[kTabCompleter](lastKeypressWasTab, value);
      }

      [kTabCompleter](lastKeypressWasTab, { 0: completions, 1: completeOn }) {

        if (!completions || completions.length === 0) {
          return;
        }

        const prefix = commonPrefix(
          ArrayPrototypeFilter(completions, (e) => e !== ''),
        );
        if (StringPrototypeStartsWith(prefix, completeOn) &&
            prefix.length > completeOn.length) {
          this[kInsertString](StringPrototypeSlice(prefix, completeOn.length));
          return;
        } else if (!StringPrototypeStartsWith(completeOn, prefix)) {
          this[kSetLine](StringPrototypeSlice(this.line,
                                              0,
                                              this.cursor - completeOn.length) +
                      prefix +
                      StringPrototypeSlice(this.line,
                                           this.cursor,
                                           this.line.length));
          this.cursor = this.cursor - completeOn.length + prefix.length;
          this[kRefreshLine]();
          return;
        }

        if (!lastKeypressWasTab) {
          return;
        }

        this[kBeforeEdit](this.line, this.cursor);

        const completionsWidth = ArrayPrototypeMap(completions, (e) =>
          getStringWidth(e),
        );
        const width = MathMaxApply(completionsWidth) + 2;
        let maxColumns = MathFloor(this.columns / width) || 1;
        if (maxColumns === Infinity) {
          maxColumns = 1;
        }
        let output = '\r\n';
        let lineIndex = 0;
        let whitespace = 0;
        for (let i = 0; i < completions.length; i++) {
          const completion = completions[i];
          if (completion === '' || lineIndex === maxColumns) {
            output += '\r\n';
            lineIndex = 0;
            whitespace = 0;
          } else {
            output += StringPrototypeRepeat(' ', whitespace);
          }
          if (completion !== '') {
            output += completion;
            whitespace = width - completionsWidth[i];
            lineIndex++;
          } else {
            output += '\r\n';
          }
        }
        if (lineIndex !== 0) {
          output += '\r\n\r\n';
        }
        this[kWriteToOutput](output);
        this[kRefreshLine]();
      }

      [kWordLeft]() {
        if (this.cursor > 0) {

          const leading = StringPrototypeSlice(this.line, 0, this.cursor);
          const reversed = ArrayPrototypeJoin(
            ArrayPrototypeReverse(ArrayFrom(leading)),
            '',
          );
          const match = RegExpPrototypeExec(/^\s*(?:[^\w\s]+|\w+)?/, reversed);
          this[kMoveCursor](-match[0].length);
        }
      }

      [kWordRight]() {
        if (this.cursor < this.line.length) {
          const trailing = StringPrototypeSlice(this.line, this.cursor);
          const match = RegExpPrototypeExec(/^(?:\s+|[^\w\s]+|\w+)\s*/, trailing);
          this[kMoveCursor](match[0].length);
        }
      }

      [kDeleteLeft]() {
        if (this.cursor > 0 && this.line.length > 0) {
          this[kBeforeEdit](this.line, this.cursor);

          const charSize = charLengthLeft(this.line, this.cursor);
          this.line =
            StringPrototypeSlice(this.line, 0, this.cursor - charSize) +
            StringPrototypeSlice(this.line, this.cursor, this.line.length);

          this.cursor -= charSize;
          this[kRefreshLine]();
        }
      }

      [kDeleteRight]() {
        if (this.cursor < this.line.length) {
          this[kBeforeEdit](this.line, this.cursor);

          const charSize = charLengthAt(this.line, this.cursor);
          this.line =
            StringPrototypeSlice(this.line, 0, this.cursor) +
            StringPrototypeSlice(
              this.line,
              this.cursor + charSize,
              this.line.length,
            );
          this[kRefreshLine]();
        }
      }

      [kDeleteWordLeft]() {
        if (this.cursor > 0) {
          this[kBeforeEdit](this.line, this.cursor);

          let leading = StringPrototypeSlice(this.line, 0, this.cursor);
          const reversed = ArrayPrototypeJoin(
            ArrayPrototypeReverse(ArrayFrom(leading)),
            '',
          );
          const match = RegExpPrototypeExec(/^\s*(?:[^\w\s]+|\w+)?/, reversed);
          leading = StringPrototypeSlice(
            leading,
            0,
            leading.length - match[0].length,
          );
          this.line =
            leading +
            StringPrototypeSlice(this.line, this.cursor, this.line.length);
          this.cursor = leading.length;
          this[kRefreshLine]();
        }
      }

      [kDeleteWordRight]() {
        if (this.cursor < this.line.length) {
          this[kBeforeEdit](this.line, this.cursor);
          const trailing = StringPrototypeSlice(this.line, this.cursor);
          const match = RegExpPrototypeExec(/^(?:\s+|\W+|\w+)\s*/, trailing);
          this.line =
            StringPrototypeSlice(this.line, 0, this.cursor) +
            StringPrototypeSlice(trailing, match[0].length);
          this[kRefreshLine]();
        }
      }

      [kDeleteLineLeft]() {
        this[kBeforeEdit](this.line, this.cursor);
        const del = StringPrototypeSlice(this.line, 0, this.cursor);
        this[kSetLine](StringPrototypeSlice(this.line, this.cursor));
        this.cursor = 0;
        this[kPushToKillRing](del);
        this[kRefreshLine]();
      }

      [kDeleteLineRight]() {
        this[kBeforeEdit](this.line, this.cursor);
        const del = StringPrototypeSlice(this.line, this.cursor);
        this[kSetLine](StringPrototypeSlice(this.line, 0, this.cursor));
        this[kPushToKillRing](del);
        this[kRefreshLine]();
      }

      [kPushToKillRing](del) {
        if (!del || del === this[kKillRing][0]) return;
        ArrayPrototypeUnshift(this[kKillRing], del);
        this[kKillRingCursor] = 0;
        while (this[kKillRing].length > kMaxLengthOfKillRing)
          ArrayPrototypePop(this[kKillRing]);
      }

      [kYank]() {
        if (this[kKillRing].length > 0) {
          this[kYanking] = true;
          this[kInsertString](this[kKillRing][this[kKillRingCursor]]);
        }
      }

      [kYankPop]() {
        if (!this[kYanking]) {
          return;
        }
        if (this[kKillRing].length > 1) {
          const lastYank = this[kKillRing][this[kKillRingCursor]];
          this[kKillRingCursor]++;
          if (this[kKillRingCursor] >= this[kKillRing].length) {
            this[kKillRingCursor] = 0;
          }
          const currentYank = this[kKillRing][this[kKillRingCursor]];
          const head =
                StringPrototypeSlice(this.line, 0, this.cursor - lastYank.length);
          const tail =
                StringPrototypeSlice(this.line, this.cursor);
          this[kSetLine](head + currentYank + tail);
          this.cursor = head.length + currentYank.length;
          this[kRefreshLine]();
        }
      }

      [kSavePreviousState]() {
        this[kPreviousLine] = this.line;
        this[kPreviousCursor] = this.cursor;
        this[kPreviousPrevRows] = this.prevRows;
      }

      [kRestorePreviousState]() {
        this[kSetLine](this[kPreviousLine]);
        this.cursor = this[kPreviousCursor];
        this.prevRows = this[kPreviousPrevRows];
      }

      clearLine() {
        this[kMoveCursor](+Infinity);
        this[kWriteToOutput]('\r\n');
        this[kSetLine]('');
        this.cursor = 0;
        this.prevRows = 0;
      }

      [kLine]() {
        this[kSavePreviousState]();
        const line = this[kAddHistory]();
        this[kUndoStack] = [];
        this[kRedoStack] = [];
        this.clearLine();
        this[kOnLine](line);
      }

      [kAddNewLineOnTTY]() {

        this[kRestorePreviousState]();
        const originalLine = this.line;

        const beforeCursor = StringPrototypeSlice(this.line, 0, this.cursor);
        let afterCursor = StringPrototypeSlice(this.line, this.cursor, this.line.length);

        this[kSetLine](`${beforeCursor}\n${afterCursor}`);

        this.cursor += 1;

        const hasContentAfterCursor = afterCursor.length > 0;
        const cursorIsNotOnFirstLine = this.prevRows > 0;
        let needsRewriteFirstLine = false;

        if (hasContentAfterCursor) {
          const splitBeg = StringPrototypeSplit(beforeCursor, '\n');

          needsRewriteFirstLine = splitBeg.length < 2;

          if (cursorIsNotOnFirstLine) {
            const splitEnd = StringPrototypeSplit(afterCursor, '\n');

            const dy = splitEnd.length + 1;

            const dxEndOfLineAbove = (splitBeg[splitBeg.length - 2] || '').length + kMultilinePrompt.description.length;
            moveCursor(this.output, dxEndOfLineAbove, -dy);

            afterCursor = `${splitBeg[splitBeg.length - 1]}\n${afterCursor}`;
          } else {

            const dy = StringPrototypeSplit(originalLine, '\n').length;
            moveCursor(this.output, 0, -dy);
          }

          clearScreenDown(this.output);

          if (cursorIsNotOnFirstLine) {
            this[kWriteToOutput]('\n');
          }
        }

        if (needsRewriteFirstLine) {
          this[kWriteToOutput](`${this[kPrompt]}${beforeCursor}\n${kMultilinePrompt.description}`);
        } else {
          this[kWriteToOutput](kMultilinePrompt.description);
        }

        if (hasContentAfterCursor) {

          const oldCursor = this.getCursorPos();

          const formattedEndContent = StringPrototypeReplaceAll(
            afterCursor,
            '\n',
            `\n${kMultilinePrompt.description}`,
          );

          this[kWriteToOutput](formattedEndContent);

          const newCursor = this[kGetDisplayPos](this.line);

          moveCursor(this.output, oldCursor.cols - newCursor.cols, oldCursor.rows - newCursor.rows);

          this.prevRows = oldCursor.rows;
        } else {

          this.prevRows = StringPrototypeSplit(this.line, '\n').length - 1;
        }
      }

      [kPushToUndoStack](text, cursor) {
        if (ArrayPrototypePush(this[kUndoStack], { text, cursor }) >
            kMaxUndoRedoStackSize) {
          ArrayPrototypeShift(this[kUndoStack]);
        }
      }

      [kUndo]() {
        if (this[kUndoStack].length <= 0) return;

        ArrayPrototypePush(
          this[kRedoStack],
          { text: this.line, cursor: this.cursor },
        );

        const entry = ArrayPrototypePop(this[kUndoStack]);
        this[kSetLine](entry.text);
        this.cursor = entry.cursor;

        this[kRefreshLine]();
      }

      [kRedo]() {
        if (this[kRedoStack].length <= 0) return;

        ArrayPrototypePush(
          this[kUndoStack],
          { text: this.line, cursor: this.cursor },
        );

        const entry = ArrayPrototypePop(this[kRedoStack]);
        this[kSetLine](entry.text);
        this.cursor = entry.cursor;

        this[kRefreshLine]();
      }

      [kMultilineMove](direction, splitLines, { rows, cols }) {
        const curr = splitLines[rows];
        const down = direction === 1;
        const adj = splitLines[rows + direction];
        const promptLen = kMultilinePrompt.description.length;
        let amountToMove;

        const clamp = down ?
          curr.length - cols + promptLen + adj.length + 1 :
          -cols + 1;
        const shouldClamp = cols > adj.length + 1;

        if (shouldClamp) {
          if (this[kPreviousCursorCols] === -1) {
            this[kPreviousCursorCols] = cols;
          }
          amountToMove = clamp;
        } else {
          if (down) {
            amountToMove = curr.length + 1;
          } else {
            amountToMove = -adj.length - 1;
          }
          if (this[kPreviousCursorCols] !== -1) {
            if (this[kPreviousCursorCols] <= adj.length) {
              amountToMove += this[kPreviousCursorCols] - cols;
              this[kPreviousCursorCols] = -1;
            } else {
              amountToMove = clamp;
            }
          }
        }

        this[kMoveCursor](amountToMove);
      }

      [kMoveDownOrHistoryNext]() {
        const cursorPos = this.getCursorPos();
        const splitLines = StringPrototypeSplit(this.line, '\n');
        if (this[kIsMultiline] && cursorPos.rows < splitLines.length - 1) {
          this[kMultilineMove](1, splitLines, cursorPos);
          return;
        }
        this[kPreviousCursorCols] = -1;
        this[kHistoryNext]();
      }

      [kHistoryNext]() {
        if (!this.historyManager.canNavigateToNext()) { return; }

        this[kBeforeEdit](this.line, this.cursor);
        this[kSetLine](this.historyManager.navigateToNext(this[kSubstringSearch]));
        this.cursor = this.line.length;
        this[kRefreshLine]();
      }

      [kMoveUpOrHistoryPrev]() {
        const cursorPos = this.getCursorPos();
        if (this[kIsMultiline] && cursorPos.rows > 0) {
          const splitLines = StringPrototypeSplit(this.line, '\n');
          this[kMultilineMove](-1, splitLines, cursorPos);
          return;
        }
        this[kPreviousCursorCols] = -1;
        this[kHistoryPrev]();
      }

      [kHistoryPrev]() {
        if (!this.historyManager.canNavigateToPrevious()) { return; }

        this[kBeforeEdit](this.line, this.cursor);
        this[kSetLine](this.historyManager.navigateToPrevious(this[kSubstringSearch]));
        this.cursor = this.line.length;
        this[kRefreshLine]();
      }

      [kGetDisplayPos](str) {
        let offset = 0;
        const col = this.columns;
        let rows = 0;
        str = stripVTControlCharacters(str);

        for (const char of new SafeStringIterator(str)) {
          if (char === '\n') {

            rows += MathCeil(offset / col) || 1;

            offset = this[kIsMultiline] ? kMultilinePrompt.description.length : 0;
            continue;
          }

          if (char === '\t') {
            offset += this.tabSize - (offset % this.tabSize);
            continue;
          }
          const width = char >= ' ' && char <= '~' ? 1 : getStringWidth(char, false);
          if (width === 0 || width === 1) {
            offset += width;
          } else {

            if ((offset + 1) % col === 0) {
              offset++;
            }
            offset += 2;
          }
        }

        const cols = offset % col;
        rows += (offset - cols) / col;

        return { cols, rows };
      }

      getCursorPos() {
        const strBeforeCursor = this[kPrompt] + StringPrototypeSlice(this.line, 0, this.cursor);

        return this[kGetDisplayPos](strBeforeCursor);
      }

      [kMoveCursor](dx) {
        if (dx === 0) {
          return;
        }
        const oldPos = this.getCursorPos();
        this.cursor += dx;

        if (this.cursor < 0) {
          this.cursor = 0;
        } else if (this.cursor > this.line.length) {
          this.cursor = this.line.length;
        }

        const newPos = this.getCursorPos();

        if (oldPos.rows === newPos.rows) {
          const diffWidth = newPos.cols - oldPos.cols;
          moveCursor(this.output, diffWidth, 0);
        } else {
          this[kRefreshLine]();
        }
      }

      [kTtyWrite](s, key) {
        const previousKey = this[kPreviousKey];
        key ||= kEmptyObject;
        this[kPreviousKey] = key;
        let shouldResetPreviousCursorCols = true;

        if (!key.meta || key.name !== 'y') {

          this[kYanking] = false;
        }

        if (
          (key.name === 'up' || key.name === 'down') &&
          !key.ctrl &&
          !key.meta &&
          !key.shift
        ) {
          if (this[kSubstringSearch] === null && !this[kIsMultiline]) {
            this[kSubstringSearch] = StringPrototypeSlice(
              this.line,
              0,
              this.cursor,
            );
          }
        } else if (this[kSubstringSearch] !== null) {
          this[kSubstringSearch] = null;

          if (this.history.length === this.historyIndex) {
            this.historyIndex = -1;
          }
        }

        if (typeof key.sequence === 'string') {
          switch (StringPrototypeCodePointAt(key.sequence, 0)) {
            case 0x1f:
              this[kUndo]();
              return;
            case 0x1e:
              this[kRedo]();
              return;
            default:
              break;
          }
        }

        if (key.name === 'escape') return;

        if (key.ctrl && key.shift) {

          switch (key.name) {

            case 'backspace':
              this[kDeleteLineLeft]();
              break;

            case 'delete':
              this[kDeleteLineRight]();
              break;
          }
        } else if (key.ctrl) {

          switch (key.name) {
            case 'c':
              if (this.listenerCount('SIGINT') > 0) {
                this.emit('SIGINT');
              } else {

                this.close();
                this[kQuestionReject]?.(new AbortError('Aborted with Ctrl+C'));
              }
              break;

            case 'h':
              this[kDeleteLeft]();
              break;

            case 'd':
              if (this.cursor === 0 && this.line.length === 0) {

                this.close();
                this[kQuestionReject]?.(new AbortError('Aborted with Ctrl+D'));
              } else if (this.cursor < this.line.length) {
                this[kDeleteRight]();
              }
              break;

            case 'u':
              this[kDeleteLineLeft]();
              break;

            case 'k':
              this[kDeleteLineRight]();
              break;

            case 'a':
              this[kMoveCursor](-Infinity);
              break;

            case 'e':
              this[kMoveCursor](+Infinity);
              break;

            case 'b':
              this[kMoveCursor](-charLengthLeft(this.line, this.cursor));
              break;

            case 'f':
              this[kMoveCursor](+charLengthAt(this.line, this.cursor));
              break;

            case 'l':
              cursorTo(this.output, 0, 0);
              clearScreenDown(this.output);
              this[kRefreshLine]();
              break;

            case 'n':
              this[kHistoryNext]();
              break;

            case 'p':
              this[kHistoryPrev]();
              break;

            case 'y':
              this[kYank]();
              break;

            case 'z':
              if (process.platform === 'win32') break;
              if (this.listenerCount('SIGTSTP') > 0) {
                this.emit('SIGTSTP');
              } else {
                process.once('SIGCONT', () => {

                  if (!this.paused) {

                    this.pause();
                    this.emit('SIGCONT');
                  }

                  this[kSetRawMode](true);
                  this[kRefreshLine]();
                });
                this[kSetRawMode](false);
                process.kill(process.pid, 'SIGTSTP');
              }
              break;

            case 'w':

            case 'backspace':
              this[kDeleteWordLeft]();
              break;

            case 'delete':
              this[kDeleteWordRight]();
              break;

            case 'left':
              this[kWordLeft]();
              break;

            case 'right':
              this[kWordRight]();
              break;
          }
        } else if (key.meta) {

          switch (key.name) {
            case 'b':
              this[kWordLeft]();
              break;

            case 'f':
              this[kWordRight]();
              break;

            case 'd':
            case 'delete':
              this[kDeleteWordRight]();
              break;

            case 'backspace':
              this[kDeleteWordLeft]();
              break;

            case 'y':
              this[kYankPop]();
              break;
          }
        } else {

          if (this[kSawReturnAt] && key.name !== 'enter') this[kSawReturnAt] = 0;

          switch (key.name) {
            case 'return':
              this[kSawReturnAt] = DateNow();
              this[kLine]();
              break;

            case 'enter':

              if (
                this[kSawReturnAt] === 0 ||
                DateNow() - this[kSawReturnAt] > this.crlfDelay
              ) {
                this[kLine]();
              }
              this[kSawReturnAt] = 0;
              break;

            case 'backspace':
              this[kDeleteLeft]();
              break;

            case 'delete':
              this[kDeleteRight]();
              break;

            case 'left':

              this[kMoveCursor](-charLengthLeft(this.line, this.cursor));
              break;

            case 'right':
              this[kMoveCursor](+charLengthAt(this.line, this.cursor));
              break;

            case 'home':
              this[kMoveCursor](-Infinity);
              break;

            case 'end':
              this[kMoveCursor](+Infinity);
              break;

            case 'up':
              shouldResetPreviousCursorCols = false;
              this[kMoveUpOrHistoryPrev]();
              break;

            case 'down':
              shouldResetPreviousCursorCols = false;
              this[kMoveDownOrHistoryNext]();
              break;

            case 'tab':

              if (
                typeof this.completer === 'function' &&
                this.isCompletionEnabled
              ) {
                const lastKeypressWasTab =
                  previousKey && previousKey.name === 'tab';
                this[kTabComplete](lastKeypressWasTab);
                break;
              }

            default:
              if (typeof s === 'string' && s) {

                lineEnding.lastIndex = 0;
                let nextMatch;

                let lastIndex = 0;
                while ((nextMatch = RegExpPrototypeExec(lineEnding, s)) !== null) {
                  this[kInsertString](StringPrototypeSlice(s, lastIndex, nextMatch.index));
                  ({ lastIndex } = lineEnding);
                  this[kLine]();

                  lineEnding.lastIndex = lastIndex;
                }

                this[kInsertString](StringPrototypeSlice(s, lastIndex));
              }
          }
        }
        if (shouldResetPreviousCursorCols) {
          this[kPreviousCursorCols] = -1;
        }
      }

      [SymbolAsyncIterator]() {
        if (this[kLineObjectStream] === undefined) {
          kFirstEventParam ??= require('internal/events/symbols').kFirstEventParam;
          this[kLineObjectStream] = EventEmitter.on(
            this, 'line', {
              close: ['close'],
              highWaterMark: 1024,
              [kFirstEventParam]: true,
            });
        }
        return this[kLineObjectStream];
      }
    }
    Interface.prototype[SymbolDispose] = assignFunctionName(SymbolDispose, function() {
      this.close();
    });

    module.exports = {
      Interface,
      InterfaceConstructor,
      kAddHistory,
      kDecoder,
      kDeleteLeft,
      kDeleteLineLeft,
      kDeleteLineRight,
      kDeleteRight,
      kDeleteWordLeft,
      kDeleteWordRight,
      kGetDisplayPos,
      kHistoryNext,
      kHistoryPrev,
      kInsertString,
      kIsMultiline,
      kLine,
      kLine_buffer,
      kMoveCursor,
      kNormalWrite,
      kOldPrompt,
      kOnLine,
      kSetLine,
      kPreviousKey,
      kPrompt,
      kQuestion,
      kQuestionCallback,
      kQuestionCancel,
      kQuestionReject,
      kRefreshLine,
      kSawKeyPress,
      kSawReturnAt,
      kSetRawMode,
      kTabComplete,
      kTabCompleter,
      kTtyWrite,
      kWordLeft,
      kWordRight,
      kWriteToOutput,
      kMultilinePrompt,
      kRestorePreviousState,
      kAddNewLineOnTTY,
      kLastCommandErrored,
    };
  },

  "internal/readline/promises": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeJoin,
      ArrayPrototypePush,
      Promise,
    } = primordials;

    const { CSI } = require('internal/readline/utils');
    const { validateBoolean, validateInteger } = require('internal/validators');
    const { isWritable } = require('internal/streams/utils');
    const { codes: {
      ERR_INVALID_ARG_TYPE,
    } } = require('internal/errors');

    const {
      kClearToLineBeginning,
      kClearToLineEnd,
      kClearLine,
      kClearScreenDown,
    } = CSI;

    class Readline {
      #autoCommit = false;
      #stream;
      #todo = [];

      constructor(stream, options = undefined) {
        if (!isWritable(stream))
          throw new ERR_INVALID_ARG_TYPE('stream', 'Writable', stream);
        this.#stream = stream;
        if (options?.autoCommit != null) {
          validateBoolean(options.autoCommit, 'options.autoCommit');
          this.#autoCommit = options.autoCommit;
        }
      }

      cursorTo(x, y = undefined) {
        validateInteger(x, 'x');
        if (y != null) validateInteger(y, 'y');

        const data = y == null ? CSI`${x + 1}G` : CSI`${y + 1};${x + 1}H`;
        if (this.#autoCommit) process.nextTick(() => this.#stream.write(data));
        else ArrayPrototypePush(this.#todo, data);

        return this;
      }

      moveCursor(dx, dy) {
        if (dx || dy) {
          validateInteger(dx, 'dx');
          validateInteger(dy, 'dy');

          let data = '';

          if (dx < 0) {
            data += CSI`${-dx}D`;
          } else if (dx > 0) {
            data += CSI`${dx}C`;
          }

          if (dy < 0) {
            data += CSI`${-dy}A`;
          } else if (dy > 0) {
            data += CSI`${dy}B`;
          }
          if (this.#autoCommit) process.nextTick(() => this.#stream.write(data));
          else ArrayPrototypePush(this.#todo, data);
        }
        return this;
      }

      clearLine(dir) {
        validateInteger(dir, 'dir', -1, 1);

        const data =
          dir < 0 ? kClearToLineBeginning :
            dir > 0 ? kClearToLineEnd :
              kClearLine;
        if (this.#autoCommit) process.nextTick(() => this.#stream.write(data));
        else ArrayPrototypePush(this.#todo, data);
        return this;
      }

      clearScreenDown() {
        if (this.#autoCommit) {
          process.nextTick(() => this.#stream.write(kClearScreenDown));
        } else {
          ArrayPrototypePush(this.#todo, kClearScreenDown);
        }
        return this;
      }

      commit() {
        return new Promise((resolve) => {
          this.#stream.write(ArrayPrototypeJoin(this.#todo, ''), resolve);
          this.#todo = [];
        });
      }

      rollback() {
        this.#todo = [];
        return this;
      }
    }

    module.exports = {
      Readline,
    };
  },

  "internal/readline/utils": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeToSorted,
      RegExpPrototypeExec,
      StringFromCharCode,
      StringPrototypeCharCodeAt,
      StringPrototypeCodePointAt,
      StringPrototypeSlice,
      StringPrototypeSplit,
      StringPrototypeToLowerCase,
      Symbol,
    } = primordials;

    const kUTF16SurrogateThreshold = Infinity;
    const kEscape = '\x1b';
    const kSubstringSearch = Symbol('kSubstringSearch');

    function CSI(strings, ...args) {
      let ret = `${kEscape}[`;
      for (let n = 0; n < strings.length; n++) {
        ret += strings[n];
        if (n < args.length)
          ret += args[n];
      }
      return ret;
    }

    CSI.kEscape = kEscape;
    CSI.kClearToLineBeginning = CSI`1K`;
    CSI.kClearToLineEnd = CSI`0K`;
    CSI.kClearLine = CSI`2K`;
    CSI.kClearScreenDown = CSI`0J`;

    function charLengthLeft(str, i) {
      if (i <= 0)
        return 0;
      if ((i > 1 &&
          StringPrototypeCodePointAt(str, i - 2) >= kUTF16SurrogateThreshold) ||
          StringPrototypeCodePointAt(str, i - 1) >= kUTF16SurrogateThreshold) {
        return 2;
      }
      return 1;
    }

    function charLengthAt(str, i) {
      if (str.length <= i) {

        return 1;
      }
      return StringPrototypeCodePointAt(str, i) >= kUTF16SurrogateThreshold ? 2 : 1;
    }

    function* emitKeys(stream) {
      while (true) {
        let ch = yield;
        let s = ch;
        let escaped = false;
        const key = {
          sequence: null,
          name: undefined,
          ctrl: false,
          meta: false,
          shift: false,
        };

        if (ch === kEscape) {
          escaped = true;
          s += (ch = yield);

          if (ch === kEscape) {
            s += (ch = yield);
          }
        }

        if (escaped && (ch === 'O' || ch === '[')) {

          let code = ch;
          let modifier = 0;

          if (ch === 'O') {

            s += (ch = yield);

            if (ch >= '0' && ch <= '9') {
              modifier = (ch >> 0) - 1;
              s += (ch = yield);
            }

            code += ch;
          } else if (ch === '[') {

            s += (ch = yield);

            if (ch === '[') {

              code += ch;
              s += (ch = yield);
            }

            const cmdStart = s.length - 1;

            if (ch >= '0' && ch <= '9') {
              s += (ch = yield);

              if (ch >= '0' && ch <= '9') {
                s += (ch = yield);

                if (ch >= '0' && ch <= '9') {
                  s += (ch = yield);
                }
              }
            }

            if (ch === ';') {
              s += (ch = yield);

              if (ch >= '0' && ch <= '9') {
                s += yield;
              }
            }

            const cmd = StringPrototypeSlice(s, cmdStart);
            let match;

            if ((match = RegExpPrototypeExec(/^(?:(\d\d?)(?:;(\d))?([~^$])|(\d{3}~))$/, cmd))) {
              if (match[4]) {
                code += match[4];
              } else {
                code += match[1] + match[3];
                modifier = (match[2] || 1) - 1;
              }
            } else if (
              (match = RegExpPrototypeExec(/^((\d;)?(\d))?([A-Za-z])$/, cmd))
            ) {
              code += match[4];
              modifier = (match[3] || 1) - 1;
            } else {
              code += cmd;
            }
          }

          key.ctrl = !!(modifier & 4);
          key.meta = !!(modifier & 10);
          key.shift = !!(modifier & 1);
          key.code = code;

          switch (code) {

            case '[P': key.name = 'f1'; break;
            case '[Q': key.name = 'f2'; break;
            case '[R': key.name = 'f3'; break;
            case '[S': key.name = 'f4'; break;

            case 'OP': key.name = 'f1'; break;
            case 'OQ': key.name = 'f2'; break;
            case 'OR': key.name = 'f3'; break;
            case 'OS': key.name = 'f4'; break;

            case '[11~': key.name = 'f1'; break;
            case '[12~': key.name = 'f2'; break;
            case '[13~': key.name = 'f3'; break;
            case '[14~': key.name = 'f4'; break;

            case '[200~': key.name = 'paste-start'; break;
            case '[201~': key.name = 'paste-end'; break;

            case '[[A': key.name = 'f1'; break;
            case '[[B': key.name = 'f2'; break;
            case '[[C': key.name = 'f3'; break;
            case '[[D': key.name = 'f4'; break;
            case '[[E': key.name = 'f5'; break;

            case '[15~': key.name = 'f5'; break;
            case '[17~': key.name = 'f6'; break;
            case '[18~': key.name = 'f7'; break;
            case '[19~': key.name = 'f8'; break;
            case '[20~': key.name = 'f9'; break;
            case '[21~': key.name = 'f10'; break;
            case '[23~': key.name = 'f11'; break;
            case '[24~': key.name = 'f12'; break;

            case '[A': key.name = 'up'; break;
            case '[B': key.name = 'down'; break;
            case '[C': key.name = 'right'; break;
            case '[D': key.name = 'left'; break;
            case '[E': key.name = 'clear'; break;
            case '[F': key.name = 'end'; break;
            case '[H': key.name = 'home'; break;

            case 'OA': key.name = 'up'; break;
            case 'OB': key.name = 'down'; break;
            case 'OC': key.name = 'right'; break;
            case 'OD': key.name = 'left'; break;
            case 'OE': key.name = 'clear'; break;
            case 'OF': key.name = 'end'; break;
            case 'OH': key.name = 'home'; break;

            case '[1~': key.name = 'home'; break;
            case '[2~': key.name = 'insert'; break;
            case '[3~': key.name = 'delete'; break;
            case '[4~': key.name = 'end'; break;
            case '[5~': key.name = 'pageup'; break;
            case '[6~': key.name = 'pagedown'; break;

            case '[[5~': key.name = 'pageup'; break;
            case '[[6~': key.name = 'pagedown'; break;

            case '[7~': key.name = 'home'; break;
            case '[8~': key.name = 'end'; break;

            case '[a': key.name = 'up'; key.shift = true; break;
            case '[b': key.name = 'down'; key.shift = true; break;
            case '[c': key.name = 'right'; key.shift = true; break;
            case '[d': key.name = 'left'; key.shift = true; break;
            case '[e': key.name = 'clear'; key.shift = true; break;

            case '[2$': key.name = 'insert'; key.shift = true; break;
            case '[3$': key.name = 'delete'; key.shift = true; break;
            case '[5$': key.name = 'pageup'; key.shift = true; break;
            case '[6$': key.name = 'pagedown'; key.shift = true; break;
            case '[7$': key.name = 'home'; key.shift = true; break;
            case '[8$': key.name = 'end'; key.shift = true; break;

            case 'Oa': key.name = 'up'; key.ctrl = true; break;
            case 'Ob': key.name = 'down'; key.ctrl = true; break;
            case 'Oc': key.name = 'right'; key.ctrl = true; break;
            case 'Od': key.name = 'left'; key.ctrl = true; break;
            case 'Oe': key.name = 'clear'; key.ctrl = true; break;

            case '[2^': key.name = 'insert'; key.ctrl = true; break;
            case '[3^': key.name = 'delete'; key.ctrl = true; break;
            case '[5^': key.name = 'pageup'; key.ctrl = true; break;
            case '[6^': key.name = 'pagedown'; key.ctrl = true; break;
            case '[7^': key.name = 'home'; key.ctrl = true; break;
            case '[8^': key.name = 'end'; key.ctrl = true; break;

            case '[Z': key.name = 'tab'; key.shift = true; break;
            default: key.name = 'undefined'; break;
          }
        } else if (ch === '\r') {

          key.name = 'return';
          key.meta = escaped;
        } else if (ch === '\n') {

          key.name = 'enter';
          key.meta = escaped;
        } else if (ch === '\t') {

          key.name = 'tab';
          key.meta = escaped;
        } else if (ch === '\b' || ch === '\x7f') {

          key.name = 'backspace';
          key.meta = escaped;
        } else if (ch === kEscape) {

          key.name = 'escape';
          key.meta = escaped;
        } else if (ch === ' ') {
          key.name = 'space';
          key.meta = escaped;
        } else if (!escaped && ch <= '\x1a') {

          key.name = StringFromCharCode(
            StringPrototypeCharCodeAt(ch) + StringPrototypeCharCodeAt('a') - 1,
          );
          key.ctrl = true;
        } else if (RegExpPrototypeExec(/^[0-9A-Za-z]$/, ch) !== null) {

          key.name = StringPrototypeToLowerCase(ch);
          key.shift = RegExpPrototypeExec(/^[A-Z]$/, ch) !== null;
          key.meta = escaped;
        } else if (escaped) {

          key.name = ch.length ? undefined : 'escape';
          key.meta = true;
        }

        key.sequence = s;

        if (s.length !== 0 && (key.name !== undefined || escaped)) {

          stream.emit('keypress', escaped ? undefined : s, key);
        } else if (charLengthAt(s, 0) === s.length) {

          stream.emit('keypress', s, key);
        }

      }
    }

    function commonPrefix(strings) {
      if (strings.length === 0) {
        return '';
      }
      if (strings.length === 1) {
        return strings[0];
      }
      const sorted = ArrayPrototypeToSorted(strings);
      const min = sorted[0];
      const max = sorted[sorted.length - 1];
      for (let i = 0; i < min.length; i++) {
        if (min[i] !== max[i]) {
          return StringPrototypeSlice(min, 0, i);
        }
      }
      return min;
    }

    function reverseString(line, from = '\r', to = '\r') {
      const parts = StringPrototypeSplit(line, from);

      let result = '';
      for (let i = parts.length - 1; i > 0; i--) {
        result += parts[i] + to;
      }
      result += parts[0];

      return result;
    }

    module.exports = {
      charLengthAt,
      charLengthLeft,
      commonPrefix,
      emitKeys,
      reverseString,
      kSubstringSearch,
      CSI,
    };
  },

  "internal/repl/history": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeIndexOf,
      ArrayPrototypeJoin,
      ArrayPrototypePop,
      ArrayPrototypePushApply,
      ArrayPrototypeShift,
      ArrayPrototypeSplice,
      ArrayPrototypeUnshift,
      Boolean,
      RegExpPrototypeSymbolSplit,
      StringPrototypeStartsWith,
      StringPrototypeTrim,
      Symbol,
    } = primordials;

    const { validateNumber, validateArray } = require('internal/validators');

    const path = require('path');
    const fs = require('fs');
    const os = require('os');
    let debug = require('internal/util/debuglog').debuglog('repl', (fn) => {
      debug = fn;
    });
    const permission = require('internal/process/permission');
    const { clearTimeout, setTimeout } = require('timers');
    const {
      reverseString,
    } = require('internal/readline/utils');

    const kDebounceHistoryMS = 15;
    const kHistorySize = 30;

    const kTimer = Symbol('_kTimer');
    const kWriting = Symbol('_kWriting');
    const kPending = Symbol('_kPending');
    const kRemoveHistoryDuplicates = Symbol('_kRemoveHistoryDuplicates');
    const kHistoryHandle = Symbol('_kHistoryHandle');
    const kHistoryPath = Symbol('_kHistoryPath');
    const kContext = Symbol('_kContext');
    const kIsFlushing = Symbol('_kIsFlushing');
    const kHistory = Symbol('_kHistory');
    const kSize = Symbol('_kSize');
    const kIndex = Symbol('_kIndex');

    const kNormalizeLineEndings = Symbol('_kNormalizeLineEndings');
    const kWriteToOutput = Symbol('_kWriteToOutput');
    const kOnLine = Symbol('_kOnLine');
    const kOnExit = Symbol('_kOnExit');
    const kInitializeHistory = Symbol('_kInitializeHistory');
    const kHandleHistoryInitError = Symbol('_kHandleHistoryInitError');
    const kHasWritePermission = Symbol('_kHasWritePermission');
    const kValidateOptions = Symbol('_kValidateOptions');
    const kResolveHistoryPath = Symbol('_kResolveHistoryPath');
    const kReplHistoryMessage = Symbol('_kReplHistoryMessage');
    const kFlushHistory = Symbol('_kFlushHistory');
    const kGetHistoryPath = Symbol('_kGetHistoryPath');
    const kCloseHandle = Symbol('_kCloseHandle');

    class ReplHistory {
      constructor(context, options) {
        this[kValidateOptions](options);

        this[kHistoryPath] = ReplHistory[kGetHistoryPath](options);
        this[kContext] = context;
        this[kTimer] = null;
        this[kWriting] = false;
        this[kPending] = false;
        this[kRemoveHistoryDuplicates] = options.removeHistoryDuplicates || false;
        this[kHistoryHandle] = null;
        this[kIsFlushing] = false;
        this[kSize] = options.size ?? context.historySize ?? kHistorySize;
        this[kHistory] = options.history ?? [];
        this[kIndex] = -1;
      }

      initialize(onReadyCallback) {

        if (this[kHistoryPath] === '') {

          this.historyPrev = this[kContext]._historyPrev;
          this[kContext]._historyPrev = this[kReplHistoryMessage].bind(this);
          return onReadyCallback(null, this[kContext]);
        }

        const resolvedPath = this[kResolveHistoryPath]();
        if (!resolvedPath) {
          ReplHistory[kWriteToOutput](
            this[kContext],
            '\nError: Could not get the home directory.\n' +
            'REPL session history will not be persisted.\n',
          );

          this.historyPrev = this[kContext]._historyPrev;
          this[kContext]._historyPrev = this[kReplHistoryMessage].bind(this);
          return onReadyCallback(null, this[kContext]);
        }

        if (!this[kHasWritePermission]()) {
          ReplHistory[kWriteToOutput](
            this[kContext],
            '\nAccess to FileSystemWrite is restricted.\n' +
            'REPL session history will not be persisted.\n',
          );
          return onReadyCallback(null, this[kContext]);
        }

        this[kContext].pause();

        this[kInitializeHistory](onReadyCallback).catch((err) => {
          this[kHandleHistoryInitError](err, onReadyCallback);
        });
      }

      addHistory(isMultiline, lastCommandErrored) {
        const line = this[kContext].line;

        if (line.length === 0) return '';

        if (this[kSize] === 0) return line;

        if (StringPrototypeTrim(line).length === 0) return line;

        if (isMultiline && this[kIndex] === -1) {
          ArrayPrototypeShift(this[kHistory]);
        } else if (lastCommandErrored) {

          ArrayPrototypeShift(this[kHistory]);
        }

        const normalizedLine = ReplHistory[kNormalizeLineEndings](line, '\n', '\r');

        if (this[kHistory].length === 0 || this[kHistory][0] !== normalizedLine) {
          if (this[kRemoveHistoryDuplicates]) {

            const dupIndex = ArrayPrototypeIndexOf(this[kHistory], normalizedLine);
            if (dupIndex !== -1) ArrayPrototypeSplice(this[kHistory], dupIndex, 1);
          }

          ArrayPrototypeUnshift(this[kHistory], normalizedLine);

          if (this[kHistory].length > this[kSize])
            ArrayPrototypePop(this[kHistory]);
        }

        this[kIndex] = -1;

        const finalLine = isMultiline ? reverseString(this[kHistory][0]) : this[kHistory][0];

        this[kContext].emit('history', this[kHistory]);

        return finalLine;
      }

      canNavigateToNext() {
        return this[kIndex] > -1 && this[kHistory].length > 0;
      }

      navigateToNext(substringSearch) {
        if (!this.canNavigateToNext()) {
          return null;
        }
        const search = substringSearch || '';
        let index = this[kIndex] - 1;

        while (
          index >= 0 &&
          (!StringPrototypeStartsWith(this[kHistory][index], search) ||
            this[kContext].line === this[kHistory][index])
        ) {
          index--;
        }

        this[kIndex] = index;

        if (index === -1) {
          return search;
        }

        return ReplHistory[kNormalizeLineEndings](this[kHistory][index], '\r', '\n');
      }

      canNavigateToPrevious() {
        return this[kHistory].length !== this[kIndex] && this[kHistory].length > 0;
      }

      navigateToPrevious(substringSearch = '') {
        if (!this.canNavigateToPrevious()) {
          return null;
        }
        const search = substringSearch || '';
        let index = this[kIndex] + 1;

        while (
          index < this[kHistory].length &&
          (!StringPrototypeStartsWith(this[kHistory][index], search) ||
            this[kContext].line === this[kHistory][index])
        ) {
          index++;
        }

        this[kIndex] = index;

        if (index === this[kHistory].length) {
          return search;
        }

        return ReplHistory[kNormalizeLineEndings](this[kHistory][index], '\r', '\n');
      }

      get size() { return this[kSize]; }
      get isFlushing() { return this[kIsFlushing]; }
      get history() { return this[kHistory]; }
      set history(value) { this[kHistory] = value; }
      get index() { return this[kIndex]; }
      set index(value) { this[kIndex] = value; }

      static [kGetHistoryPath](options) {
        let historyPath = options.filePath;
        if (typeof historyPath === 'string') {
          historyPath = StringPrototypeTrim(historyPath);
        }
        return historyPath;
      }

      static [kNormalizeLineEndings](line, from, to) {

        return reverseString(line, from, to);
      }

      static [kWriteToOutput](context, message) {
        if (typeof context._writeToOutput === 'function') {
          context._writeToOutput(message);
          if (typeof context._refreshLine === 'function') {
            context._refreshLine();
          }
        }
      }

      [kResolveHistoryPath]() {
        if (!this[kHistoryPath]) {
          try {
            this[kHistoryPath] = path.join(os.homedir(), '.node_repl_history');
            return this[kHistoryPath];
          } catch (err) {
            debug(err.stack);
            return null;
          }
        }
        return this[kHistoryPath];
      }

      [kHasWritePermission]() {
        return !(permission.isEnabled() &&
                 permission.has('fs.write', this[kHistoryPath]) === false);
      }

      [kValidateOptions](options) {
        if (typeof options.history !== 'undefined') {
          validateArray(options.history, 'history');
        }
        if (typeof options.size !== 'undefined') {
          validateNumber(options.size, 'size', 0);
        }
      }

      async [kInitializeHistory](onReadyCallback) {
        try {

          const hnd = await fs.promises.open(this[kHistoryPath], 'a+', 0o0600);
          await hnd.close();

          let data;
          try {
            data = await fs.promises.readFile(this[kHistoryPath], 'utf8');
          } catch (err) {
            return this[kHandleHistoryInitError](err, onReadyCallback);
          }

          const loadedHistory = data ?
            RegExpPrototypeSymbolSplit(/\r?\n+/, data, this[kSize]) :
            [];

          if (this[kHistory].length > 0) {
            ArrayPrototypePushApply(this[kHistory], loadedHistory);
            if (this[kHistory].length > this[kSize]) {
              ArrayPrototypeSplice(this[kHistory], this[kSize]);
            }
          } else {
            this[kHistory] = loadedHistory;
          }

          validateArray(this[kHistory], 'history');

          const handle = await fs.promises.open(this[kHistoryPath], 'r+');
          this[kHistoryHandle] = handle;

          await handle.truncate(0);

          this[kContext].on('line', this[kOnLine].bind(this));
          this[kContext].once('exit', this[kOnExit].bind(this));

          this[kContext].once('flushHistory', () => {
            if (!this[kContext].closed) {
              this[kContext].resume();
              onReadyCallback(null, this[kContext]);
            }
          });

          await this[kFlushHistory]();
        } catch (err) {
          await this[kCloseHandle]();
          return this[kHandleHistoryInitError](err, onReadyCallback);
        }
      }

      [kHandleHistoryInitError](err, onReadyCallback) {

        ReplHistory[kWriteToOutput](
          this[kContext],
          '\nError: Could not open history file.\n' +
          'REPL session history will not be persisted.\n',
        );
        debug(err.stack);

        this.historyPrev = this[kContext]._historyPrev;
        this[kContext]._historyPrev = this[kReplHistoryMessage].bind(this);
        this[kContext].resume();
        return onReadyCallback(null, this[kContext]);
      }

      [kOnLine]() {
        this[kIsFlushing] = true;

        if (this[kTimer]) {
          clearTimeout(this[kTimer]);
        }

        this[kTimer] = setTimeout(() => this[kFlushHistory](), kDebounceHistoryMS);
      }

      async [kFlushHistory]() {
        this[kTimer] = null;
        if (this[kWriting]) {
          this[kPending] = true;
          return;
        }

        this[kWriting] = true;
        const historyData = ArrayPrototypeJoin(this[kHistory], '\n');

        try {
          await this[kHistoryHandle].write(historyData, 0, 'utf8');
          this[kWriting] = false;

          if (this[kPending]) {
            this[kPending] = false;
            this[kOnLine]();
          } else {
            this[kIsFlushing] = Boolean(this[kTimer]);
            if (!this[kIsFlushing]) {
              this[kContext].emit('flushHistory');
            }
          }
        } catch (err) {
          this[kWriting] = false;
          debug('Error writing history file:', err);
        }
      }

      async [kOnExit]() {
        if (this[kIsFlushing]) {
          this[kContext].once('flushHistory', this[kOnExit].bind(this));
          return;
        }
        this[kContext].off('line', this[kOnLine].bind(this));

        await this[kCloseHandle]();
      }

      async [kCloseHandle]() {
        if (this[kHistoryHandle] !== null) {
          const handle = this[kHistoryHandle];
          this[kHistoryHandle] = null;
          try {
            await handle.close();
          } catch (err) {
            debug('Error closing history file:', err);
          }
        }
      }

      closeHandle() {
        return this[kCloseHandle]();
      }

      [kReplHistoryMessage]() {
        if (this[kHistory].length === 0) {
          ReplHistory[kWriteToOutput](
            this[kContext],
            '\nPersistent history support disabled. ' +
            'Set the NODE_REPL_HISTORY environment\nvariable to ' +
            'a valid, user-writable path to enable.\n',
          );
        }

        this[kContext]._historyPrev = this.historyPrev;

        return this[kContext]._historyPrev();
      }
    }

    module.exports = {
      ReplHistory,
    };
  },
}, {
  "internal/process/permission": () => ({ isEnabled: () => false }),
});

module.exports = load("readline");
