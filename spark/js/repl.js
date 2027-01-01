"use strict";

// node's lib/repl.js and lib/internal/repl

const internal = require("spark:internal");

const load = internal.port(require, {
  "repl": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeAt,
      ArrayPrototypeFilter,
      ArrayPrototypeFindLastIndex,
      ArrayPrototypeForEach,
      ArrayPrototypeJoin,
      ArrayPrototypeMap,
      ArrayPrototypePop,
      ArrayPrototypePush,
      ArrayPrototypeShift,
      ArrayPrototypeSlice,
      ArrayPrototypeSort,
      Boolean,
      Error: MainContextError,
      FunctionPrototypeBind,
      FunctionPrototypeCall,
      JSONStringify,
      MathMaxApply,
      NumberIsNaN,
      NumberParseFloat,
      ObjectAssign,
      ObjectDefineProperty,
      ObjectGetOwnPropertyDescriptor,
      ObjectGetOwnPropertyNames,
      ObjectKeys,
      Promise,
      ReflectApply,
      RegExp,
      RegExpPrototypeExec,
      SafePromiseRace,
      SafeSet,
      StringPrototypeCharAt,
      StringPrototypeEndsWith,
      StringPrototypeIncludes,
      StringPrototypeRepeat,
      StringPrototypeSlice,
      StringPrototypeStartsWith,
      StringPrototypeTrim,
      Symbol,
      SyntaxError,
      globalThis,
    } = primordials;

    const {
      makeRequireFunction,
      addBuiltinLibsToObject,
    } = require('internal/modules/helpers');
    const {
      decorateErrorStack,
      isError,
      deprecate,
      SideEffectFreeRegExpPrototypeSymbolReplace,
      SideEffectFreeRegExpPrototypeSymbolSplit,
    } = require('internal/util');
    const { inspect } = require('internal/util/inspect');
    const vm = require('vm');

    const { runInThisContext, runInContext } = vm.Script.prototype;

    const path = require('path');
    const fs = require('fs');
    const { Interface } = require('readline');
    const {
      commonPrefix,
    } = require('internal/readline/utils');
    const { Console } = require('console');
    const { shouldColorize } = require('internal/util/colors');
    const { highlight } = require('internal/repl/highlight');
    const CJSModule = require('internal/modules/cjs/loader').Module;
    const { AsyncLocalStorage } = require('async_hooks');
    let debug = require('internal/util/debuglog').debuglog('repl', (fn) => {
      debug = fn;
    });
    const {
      ErrorPrepareStackTrace,
      codes: {
        ERR_CANNOT_WATCH_SIGINT,
        ERR_INVALID_ARG_VALUE,
        ERR_INVALID_REPL_EVAL_CONFIG,
        ERR_INVALID_REPL_INPUT,
        ERR_INVALID_STATE,
        ERR_MISSING_ARGS,
        ERR_SCRIPT_EXECUTION_INTERRUPTED,
      },
      isErrorStackTraceLimitWritable,
      overrideStackTrace,
    } = require('internal/errors');
    const { sendInspectorCommand } = require('internal/util/inspector');
    const { getOptionValue } = require('internal/options');
    const {
      validateFunction,
      validateObject,
    } = require('internal/validators');
    const experimentalREPLAwait = getOptionValue(
      '--experimental-repl-await',
    );
    const pendingDeprecation = getOptionValue('--pending-deprecation');
    const {
      REPL_MODE_SLOPPY,
      REPL_MODE_STRICT,
      isRecoverableError,
      kStandaloneREPL,
      setupPreview,
      setupReverseSearch,
      isObjectLiteral,
      isValidSyntax,
      kContextId,
      getREPLResourceName,
      getGlobalBuiltins,
      getReplBuiltinLibs,
      setReplBuiltinLibs,
      fixReplRequire,
    } = require('internal/repl/utils');
    const {
      complete,
    } = require('internal/repl/completion');
    const {
      startSigintWatchdog,
      stopSigintWatchdog,
    } = internalBinding('contextify');

    const {
      makeContextifyScript,
    } = require('internal/vm');
    const {
      kMultilinePrompt,
      kAddNewLineOnTTY,
      kLastCommandErrored,
    } = require('internal/readline/interface');

    let processTopLevelAwait;

    const parentModule = module;

    const replContext = new AsyncLocalStorage();
    let exceptionCaptureSetup = false;

    function setupExceptionCapture() {
      if (exceptionCaptureSetup) return;

      process.addUncaughtExceptionCaptureCallback((err) => {
        const store = replContext.getStore();
        if (store?.replServer) {
          const result = store.replServer._handleError(err);
          return result !== 'unhandled';
        }

      });

      exceptionCaptureSetup = true;
    }

    const kBufferedCommandSymbol = Symbol('bufferedCommand');
    const kLoadingSymbol = Symbol('loading');

    function processNewListener(event, listener) {
      if (event === 'uncaughtException') {
        const store = replContext.getStore();
        if (store?.replServer) {

          throw new ERR_INVALID_REPL_INPUT(
            'Listeners for `uncaughtException` cannot be used in the REPL');
        }
      }
    }

    let processNewListenerUseCount = 0;
    function addProcessNewListener() {
      if (processNewListenerUseCount++ === 0) {

        process.prependListener('newListener', processNewListener);
      }
    }

    function removeProcessNewListener() {
      if (--processNewListenerUseCount === 0) {
        process.removeListener('newListener', processNewListener);
      }
    }

    fixReplRequire(module);

    const writer = (obj) => inspect(obj, writer.options);
    writer.options = { ...inspect.defaultOptions, showProxy: true };

    const toDynamicImport = (codeLine) => {
      const { parse: acornParse } = require('internal/deps/acorn/acorn/dist/acorn');
      const acornWalk = require('internal/deps/acorn/acorn-walk/dist/walk');
      let dynamicImportStatement = '';
      const ast = acornParse(codeLine, { __proto__: null, sourceType: 'module', ecmaVersion: 'latest' });
      acornWalk.ancestor(ast, {
        ImportDeclaration(node) {
          const awaitDynamicImport = `await import(${JSONStringify(node.source.value)});`;
          if (node.specifiers.length === 0) {
            dynamicImportStatement += awaitDynamicImport;
          } else if (node.specifiers.length === 1 && node.specifiers[0].type === 'ImportNamespaceSpecifier') {
            dynamicImportStatement += `const ${node.specifiers[0].local.name} = ${awaitDynamicImport}`;
          } else {
            const importNames = ArrayPrototypeJoin(ArrayPrototypeMap(node.specifiers, ({ local, imported }) =>
              (local.name === imported?.name ? local.name : `${imported?.name ?? 'default'}: ${local.name}`),
            ), ', ');
            dynamicImportStatement += `const { ${importNames} } = ${awaitDynamicImport}`;
          }
        },
      });
      return dynamicImportStatement;
    };

    class Recoverable extends SyntaxError {
      constructor(err) {
        super();
        this.err = err;
      }
    }

    class REPLServer extends Interface {
      constructor(prompt,
                  stream,
                  eval_,
                  useGlobal,
                  ignoreUndefined,
                  replMode) {
        let options;
        if (prompt !== null && typeof prompt === 'object') {

          options = { ...prompt };
          stream = options.stream || options.socket;
          eval_ = options.eval;
          useGlobal = options.useGlobal;
          ignoreUndefined = options.ignoreUndefined;
          prompt = options.prompt;
          replMode = options.replMode;
        } else {
          options = {};
        }

        if (!options.input && !options.output) {

          stream ||= process;

          options.input = stream.stdin || stream;
          options.output = stream.stdout || stream;
        }

        if (options.terminal === undefined) {
          options.terminal = options.output.isTTY;
        }
        options.terminal = !!options.terminal;

        if (options.terminal && options.useColors === undefined) {

          options.useColors = shouldColorize(options.output);
        }

        const preview = options.terminal &&
          (options.preview !== undefined ? !!options.preview : !eval_);

        super({
          input: options.input,
          output: options.output,
          completer: options.completer || completer,
          terminal: options.terminal,
          historySize: options.historySize,
          prompt,
          colorize: options.useColors ? highlight : undefined,
        });

        ObjectDefineProperty(this, 'inputStream', {
          __proto__: null,
          get: pendingDeprecation ?
            deprecate(() => this.input,
                      'repl.inputStream and repl.outputStream are deprecated. ' +
                      'Use repl.input and repl.output instead',
                      'DEP0141') :
            () => this.input,
          set: pendingDeprecation ?
            deprecate((val) => this.input = val,
                      'repl.inputStream and repl.outputStream are deprecated. ' +
                      'Use repl.input and repl.output instead',
                      'DEP0141') :
            (val) => this.input = val,
          enumerable: false,
          configurable: true,
        });
        ObjectDefineProperty(this, 'outputStream', {
          __proto__: null,
          get: pendingDeprecation ?
            deprecate(() => this.output,
                      'repl.inputStream and repl.outputStream are deprecated. ' +
                      'Use repl.input and repl.output instead',
                      'DEP0141') :
            () => this.output,
          set: pendingDeprecation ?
            deprecate((val) => this.output = val,
                      'repl.inputStream and repl.outputStream are deprecated. ' +
                      'Use repl.input and repl.output instead',
                      'DEP0141') :
            (val) => this.output = val,
          enumerable: false,
          configurable: true,
        });

        this.allowBlockingCompletions = !!options.allowBlockingCompletions;
        this.useColors = !!options.useColors;
        this._isStandalone = !!options[kStandaloneREPL];

        if (options.domain !== undefined) {
          throw new ERR_INVALID_ARG_VALUE('options.domain', options.domain,
                                          'is no longer supported');
        }

        this.useGlobal = !!useGlobal;
        this.ignoreUndefined = !!ignoreUndefined;
        this.replMode = replMode || module.exports.REPL_MODE_SLOPPY;
        this.underscoreAssigned = false;
        this.last = undefined;
        this.underscoreErrAssigned = false;
        this.lastError = undefined;
        this.breakEvalOnSigint = !!options.breakEvalOnSigint;
        this.editorMode = false;
        this._userErrorHandler = options.handleError;

        this[kContextId] = undefined;
        this[kLastCommandErrored] = false;

        if (this.breakEvalOnSigint && eval_) {

          throw new ERR_INVALID_REPL_EVAL_CONFIG();
        }

        if (options[kStandaloneREPL]) {

          module.exports.repl = this;
        } else {
          addProcessNewListener();
          this.once('exit', removeProcessNewListener);
        }

        setupExceptionCapture();

        const savedRegExMatches = ['', '', '', '', '', '', '', '', '', ''];
        const sep = '\u0000\u0000\u0000';
        const regExMatcher = new RegExp(`^${sep}(.*)${sep}(.*)${sep}(.*)${sep}(.*)` +
                                        `${sep}(.*)${sep}(.*)${sep}(.*)${sep}(.*)` +
                                        `${sep}(.*)$`);

        eval_ ||= defaultEval;

        const self = this;

        const pausedBuffer = [];
        let paused = false;
        function pause() {
          paused = true;
        }

        function unpause() {
          if (!paused) return;
          paused = false;
          let entry;
          const tmpCompletionEnabled = self.isCompletionEnabled;
          while ((entry = ArrayPrototypeShift(pausedBuffer)) !== undefined) {
            const { 0: type, 1: payload, 2: isCompletionEnabled } = entry;
            switch (type) {
              case 'key': {
                const { 0: d, 1: key } = payload;
                self.isCompletionEnabled = isCompletionEnabled;
                self._ttyWrite(d, key);
                break;
              }
              case 'close':
                self.emit('exit');
                break;
            }
            if (paused) {
              break;
            }
          }
          self.isCompletionEnabled = tmpCompletionEnabled;
        }

        function defaultEval(code, context, file, cb) {
          let result, script, wrappedErr;
          let err = null;
          let wrappedCmd = false;
          let awaitPromise = false;
          const input = code;

          if (isObjectLiteral(code) && isValidSyntax(code)) {

            code = `(${StringPrototypeTrim(code)})\n`;
            wrappedCmd = true;
          }

          const hostDefinedOptionId = Symbol(`eval:${file}`);
          let parentURL;
          try {
            const { pathToFileURL } = require('internal/url');

            parentURL = pathToFileURL(path.join(process.cwd(), 'repl')).href;
          } catch {

          }
          async function importModuleDynamically(specifier, _, importAttributes, phase) {
            const cascadedLoader = require('internal/modules/esm/loader').getOrInitializeCascadedLoader();
            return cascadedLoader.import(specifier, parentURL, importAttributes,
                                         phase === 'evaluation' ? cascadedLoader.kEvaluationPhase :
                                           cascadedLoader.kSourcePhase);
          }

          if (experimentalREPLAwait && StringPrototypeIncludes(code, 'await')) {
            if (processTopLevelAwait === undefined) {
              ({ processTopLevelAwait } = require('internal/repl/await'));
            }

            try {
              const potentialWrappedCode = processTopLevelAwait(code);
              if (potentialWrappedCode !== null) {
                code = potentialWrappedCode;
                wrappedCmd = true;
                awaitPromise = true;
              }
            } catch (e) {
              let recoverableError = false;
              if (e.name === 'SyntaxError') {

                const fallbackCode = SideEffectFreeRegExpPrototypeSymbolReplace(/\bawait\b/g, code, '');
                try {
                  makeContextifyScript(
                    fallbackCode,
                    file,
                    0,
                    0,
                    undefined,
                    false,
                    undefined,
                    hostDefinedOptionId,
                    importModuleDynamically,
                  );
                } catch (fallbackError) {
                  if (isRecoverableError(fallbackError, fallbackCode)) {
                    recoverableError = true;
                    err = new Recoverable(e);
                  }
                }
              }
              if (!recoverableError) {
                decorateErrorStack(e);
                err = e;
              }
            }
          }

          if (code === '\n')
            return cb(null);

          if (err === null) {
            while (true) {
              try {
                if (self.replMode === module.exports.REPL_MODE_STRICT &&
                  RegExpPrototypeExec(/^\s*$/, code) === null) {

                  code = `'use strict'; void 0;\n${code}`;
                }
                script = makeContextifyScript(
                  code,
                  file,
                  0,
                  0,
                  undefined,
                  false,
                  undefined,
                  hostDefinedOptionId,
                  importModuleDynamically,
                );
              } catch (e) {
                debug('parse error %j', code, e);
                if (wrappedCmd) {

                  wrappedCmd = false;
                  awaitPromise = false;
                  code = input;
                  wrappedErr = e;
                  continue;
                }

                const error = wrappedErr || e;
                if (isRecoverableError(error, code))
                  err = new Recoverable(error);

                else
                  err = error;
              }
              break;
            }
          }

          RegExpPrototypeExec(regExMatcher,
                              ArrayPrototypeJoin(savedRegExMatches, sep));

          let finished = false;
          function finishExecution(err, result) {
            if (finished) return;
            finished = true;

            for (let idx = 1; idx < savedRegExMatches.length; idx += 1) {
              savedRegExMatches[idx] = RegExp[`$${idx}`];
            }

            cb(err, result);
          }

          if (!err) {

            let previouslyInRawMode;
            if (self.breakEvalOnSigint) {

              if (!startSigintWatchdog())
                throw new ERR_CANNOT_WATCH_SIGINT();
              previouslyInRawMode = self._setRawMode(false);
            }

            try {
              try {
                const scriptOptions = {
                  displayErrors: false,
                  breakOnSigint: self.breakEvalOnSigint,
                };

                if (self.useGlobal) {
                  result = FunctionPrototypeCall(runInThisContext, script, scriptOptions);
                } else {
                  result = FunctionPrototypeCall(runInContext, script, context, scriptOptions);
                }
              } finally {
                if (self.breakEvalOnSigint) {

                  self._setRawMode(previouslyInRawMode);

                  if (stopSigintWatchdog()) {
                    self.emit('SIGINT');
                  }
                }
              }
            } catch (e) {
              err = e;

              if (process.domain?.listenerCount('error') > 0) {
                debug('domain handling error');
                process.domain.emit('error', err);
                return;
              }

              debug('not recoverable, handle error');
              self._handleError(err);
              return;
            }

            if (awaitPromise && !err) {
              let sigintListener;
              pause();
              let promise = result;
              if (self.breakEvalOnSigint) {
                const interrupt = new Promise((resolve, reject) => {
                  sigintListener = () => {
                    const tmp = MainContextError.stackTraceLimit;
                    if (isErrorStackTraceLimitWritable()) MainContextError.stackTraceLimit = 0;
                    const err = new ERR_SCRIPT_EXECUTION_INTERRUPTED();
                    if (isErrorStackTraceLimitWritable()) MainContextError.stackTraceLimit = tmp;
                    reject(err);
                  };
                  prioritizedSigintQueue.add(sigintListener);
                });
                promise = SafePromiseRace([promise, interrupt]);
              }

              (async () => {
                try {
                  const result = (await promise)?.value;
                  finishExecution(null, result);
                } catch (err) {

                  if (process.domain?.listenerCount('error') > 0) {
                    debug('domain handling async error');
                    process.domain.emit('error', err);
                  } else {

                    debug('not recoverable, handle error');
                    self._handleError(err);
                  }
                } finally {

                  prioritizedSigintQueue.delete(sigintListener);
                  unpause();
                }
              })();
            }
          }

          if (!awaitPromise || err) {
            finishExecution(err, result);
          }
        }

        const originalEval = eval_;

        self.eval = function REPLEval(code, context, file, cb) {
          replContext.run({ replServer: self }, function REPLEvalInContext() {
            originalEval(code, context, file, cb);
          });
        };

        self.clearBufferedCommand();

        function completer(text, cb) {
          FunctionPrototypeCall(complete, self, text, self.editorMode ? self.completeOnEditorMode(cb) : cb);
        }

        self.resetContext();

        this.commands = { __proto__: null };
        defineDefaultCommands(this);

        self.writer = options.writer || module.exports.writer;

        if (self.writer === writer) {

          writer.options.colors = self.useColors;

          if (options[kStandaloneREPL]) {
            ObjectDefineProperty(inspect, 'replDefaults', {
              __proto__: null,
              get() {
                return writer.options;
              },
              set(options) {
                validateObject(options, 'options');
                return ObjectAssign(writer.options, options);
              },
              enumerable: true,
              configurable: true,
            });
          }
        }

        function _parseREPLKeyword(keyword, rest) {
          const cmd = this.commands[keyword];
          if (cmd) {
            FunctionPrototypeCall(cmd.action, this, rest);
            return true;
          }
          return false;
        }

        self.on('close', function emitExit() {
          if (paused) {
            ArrayPrototypePush(pausedBuffer, ['close']);
            return;
          }
          self.emit('exit');
        });

        let sawSIGINT = false;
        let sawCtrlD = false;
        const prioritizedSigintQueue = new SafeSet();
        self.on('SIGINT', function onSigInt() {
          if (prioritizedSigintQueue.size > 0) {
            for (const task of prioritizedSigintQueue) {
              task();
            }
            return;
          }

          const empty = self.line.length === 0;
          self.clearLine();
          _turnOffEditorMode(self);

          const cmd = self[kBufferedCommandSymbol];
          if (!(cmd && cmd.length > 0) && empty) {
            if (sawSIGINT) {
              self.close();
              sawSIGINT = false;
              return;
            }
            self.output.write(
              '(To exit, press Ctrl+C again or Ctrl+D or type .exit)\n',
            );
            sawSIGINT = true;
          } else {
            sawSIGINT = false;
          }

          self.clearBufferedCommand();
          self.lines.level = [];
          self.displayPrompt();
        });

        self.on('line', function onLine(cmd) {
          debug('line %j', cmd);
          cmd ||= '';
          sawSIGINT = false;

          if (self.editorMode) {
            self[kBufferedCommandSymbol] += cmd + '\n';

            const matches = self._sawKeyPress && !self[kLoadingSymbol] ?
              RegExpPrototypeExec(/^\s+/, cmd) : null;
            if (matches) {
              const prefix = matches[0];
              self.write(prefix);
              self.line = prefix;
              self.cursor = prefix.length;
            }
            FunctionPrototypeCall(_memory, self, cmd);
            return;
          }

          const trimmedCmd = StringPrototypeTrim(cmd);

          if (trimmedCmd) {
            if (StringPrototypeCharAt(trimmedCmd, 0) === '.' &&
              StringPrototypeCharAt(trimmedCmd, 1) !== '.' &&
              NumberIsNaN(NumberParseFloat(trimmedCmd))) {
              const matches = RegExpPrototypeExec(/^\.([^\s]+)\s*(.*)$/, trimmedCmd);
              const keyword = matches?.[1];
              const rest = matches?.[2];
              if (FunctionPrototypeCall(_parseREPLKeyword, self, keyword, rest) === true) {
                return;
              }
              if (!self[kBufferedCommandSymbol]) {
                self.output.write('Invalid REPL keyword\n');
                finish(null);
                return;
              }
            }
          }

          const evalCmd = self[kBufferedCommandSymbol] + cmd + '\n';

          debug('eval %j', evalCmd);
          self.eval(evalCmd, self.context, getREPLResourceName(), finish);

          function finish(e, ret) {
            debug('finish', e, ret);
            FunctionPrototypeCall(_memory, self, cmd);

            if (e && !self[kBufferedCommandSymbol] &&
              StringPrototypeStartsWith(StringPrototypeTrim(cmd), 'npm ') &&
              !(e instanceof Recoverable)) {
              self.output.write('npm should be run outside of the ' +
                                'Node.js REPL, in your normal shell.\n' +
                                '(Press Ctrl+D to exit.)\n');
              self.displayPrompt();
              return;
            }

            if (e instanceof Recoverable && !sawCtrlD) {
              if (self.terminal) {
                self[kAddNewLineOnTTY]();
              } else {
                self[kBufferedCommandSymbol] += cmd + '\n';
                self.displayPrompt();
              }
              return;
            }

            if (e) {
              self._handleError(e.err || e);
              self[kLastCommandErrored] = true;
            }

            self.clearBufferedCommand();
            sawCtrlD = false;

            if (!e &&

              arguments.length === 2 &&
              (!self.ignoreUndefined || ret !== undefined)) {
              if (!self.underscoreAssigned) {
                self.last = ret;
              }
              self.output.write(self.writer(ret) + '\n');
            }

            if (!self.closed && !e) {
              self[kLastCommandErrored] = false;
              self.displayPrompt();
            }
          }
        });

        self.on('SIGCONT', function onSigCont() {
          if (self.editorMode) {
            self.output.write(`${self._initialPrompt}.editor\n`);
            self.output.write(
              '// Entering editor mode (Ctrl+D to finish, Ctrl+C to cancel)\n');
            self.output.write(`${self[kBufferedCommandSymbol]}\n`);
            self.prompt(true);
          } else {
            self.displayPrompt(true);
          }
        });

        const { reverseSearch } = setupReverseSearch(this);

        const {
          clearPreview, showPreview,
        } = setupPreview(
          this,
          kContextId,
          kBufferedCommandSymbol,
          preview,
        );

        const ttyWrite = FunctionPrototypeBind(self._ttyWrite, self);
        self._ttyWrite = (d, key) => {
          key ||= {};
          if (paused && !(self.breakEvalOnSigint && key.ctrl && key.name === 'c')) {
            ArrayPrototypePush(pausedBuffer,
                               ['key', [d, key], self.isCompletionEnabled]);
            return;
          }
          if (!self.editorMode || !self.terminal) {

            if (key.ctrl && key.name === 'd' &&
              self.cursor === 0 && self.line.length === 0) {
              self.clearLine();
            }
            clearPreview(key);
            if (!reverseSearch(d, key)) {
              ttyWrite(d, key);
              const showCompletionPreview = key.name !== 'escape';
              showPreview(showCompletionPreview);
            }
            return;
          }

          if (key.ctrl && !key.shift) {
            switch (key.name) {

              case 'd':
                _turnOffEditorMode(self);
                sawCtrlD = true;
                ttyWrite(d, { name: 'return' });
                break;
              case 'n':
              case 'p':
                break;
              default:
                ttyWrite(d, key);
            }
          } else {
            switch (key.name) {
              case 'up':
              case 'down':
                break;
              case 'tab':

                self._previousKey = null;
                ttyWrite(d, key);
                break;
              default:
                ttyWrite(d, key);
            }
          }
        };

        self.displayPrompt();
      }
      setupHistory(historyConfig = { __proto__: null }, cb) {

        const options = typeof historyConfig === 'string' ?
          { filePath: historyConfig } :
          historyConfig;

        if (typeof cb === 'function') {
          options.onHistoryFileLoaded = cb;
        }

        this.setupHistoryManager(options);
      }
      clearBufferedCommand() {
        this[kBufferedCommandSymbol] = '';
      }
      _handleError(e) {
        debug('handle error');
        if (this._userErrorHandler) {
          const state = this._userErrorHandler(e);
          if (state !== 'ignore' && state !== 'print' && state !== 'unhandled') {
            throw new ERR_INVALID_STATE(
              'External REPL error handler must return either "ignore", "print"' +
              `, or "unhandled", but received: ${state}`);
          }
          if (state === 'ignore') {
            return;
          }
          if (state === 'unhandled') {
            return 'unhandled';
          }
        }
        let errStack = '';

        if (typeof e === 'object' && e !== null) {
          overrideStackTrace.set(e, (error, stackFrames) => {
            let frames;
            if (typeof stackFrames === 'object') {

              const idx = ArrayPrototypeFindLastIndex(
                stackFrames,
                (frame) => frame.getFunctionName() === null,
              );

              frames = ArrayPrototypeSlice(stackFrames, 0, idx);
            } else {
              frames = stackFrames;
            }

            if (typeof MainContextError.prepareStackTrace === 'function') {
              return MainContextError.prepareStackTrace(error, frames);
            }
            return ErrorPrepareStackTrace(error, frames);
          });
          decorateErrorStack(e);

          if (isError(e)) {
            if (e.stack) {
              if (e.name === 'SyntaxError') {

                e.stack = SideEffectFreeRegExpPrototypeSymbolReplace(
                  /^\s+at\s.*\n?/gm,
                  SideEffectFreeRegExpPrototypeSymbolReplace(/^REPL\d+:\d+\r?\n/, e.stack, ''),
                  '');
                const importErrorStr = 'Cannot use import statement outside a ' +
                  'module';
                if (StringPrototypeIncludes(e.message, importErrorStr)) {
                  e.message = 'Cannot use import statement inside the Node.js ' +
                    'REPL, alternatively use dynamic import: ' + toDynamicImport(ArrayPrototypeAt(this.lines, -1));
                  e.stack = SideEffectFreeRegExpPrototypeSymbolReplace(
                    /SyntaxError:.*\n/,
                    e.stack,
                    `SyntaxError: ${e.message}\n`);
                }
              } else if (this.replMode === module.exports.REPL_MODE_STRICT) {
                e.stack = SideEffectFreeRegExpPrototypeSymbolReplace(
                  /(\s+at\s+REPL\d+:)(\d+)/,
                  e.stack,
                  (_, pre, line) => pre + (line - 1),
                );
              }
            }
            errStack = this.writer(e);

            if (errStack[0] === '[' && errStack[errStack.length - 1] === ']') {
              errStack = StringPrototypeSlice(errStack, 1, -1);
            }
          }
        }

        if (!this.underscoreErrAssigned) {
          this.lastError = e;
        }

        if (this._isStandalone &&
          process.listenerCount('uncaughtException') !== 0) {
          process.nextTick(() => {
            process.emit('uncaughtException', e);
            this.clearBufferedCommand();
            this.lines.level = [];
            if (!this.closed) {
              this.displayPrompt();
            }
          });
        } else {
          if (errStack === '') {
            errStack = this.writer(e);
          }
          const lines = SideEffectFreeRegExpPrototypeSymbolSplit(/(?<=\n)/, errStack);
          let matched = false;

          errStack = '';
          ArrayPrototypeForEach(lines, (line) => {
            if (!matched &&
              RegExpPrototypeExec(/^\[?([A-Z][a-z0-9_]*)*Error/, line) !== null) {
              errStack += writer.options.breakLength >= line.length ?
                `Uncaught ${line}` :
                `Uncaught:\n${line}`;
              matched = true;
            } else {
              errStack += line;
            }
          });
          if (!matched) {
            const ln = lines.length === 1 ? ' ' : ':\n';
            errStack = `Uncaught${ln}${errStack}`;
          }

          errStack += StringPrototypeEndsWith(errStack, '\n') ? '' : '\n';
          this.output.write(errStack);
          this.clearBufferedCommand();
          this.lines.level = [];
          if (!this.closed) {
            this.displayPrompt();
          }
        }
      }
      close() {
        if (this.terminal && this.historyManager?.isFlushing && !this._closingOnFlush) {
          this._closingOnFlush = true;
          this.once('flushHistory', () => this.close());

          return;
        }

        if (this.terminal && this.historyManager?.closeHandle && !this._historyHandleClosed) {
          this._historyHandleClosed = true;
          this.historyManager.closeHandle().then(() => super.close());
          return;
        }
        process.nextTick(() => super.close());
      }
      createContext() {
        let context;
        if (this.useGlobal) {
          context = globalThis;
        } else {
          sendInspectorCommand((session) => {
            session.post('Runtime.enable');
            session.once('Runtime.executionContextCreated', ({ params }) => {
              this[kContextId] = params.context.id;
            });
            context = vm.createContext(vm.constants.DONT_CONTEXTIFY);
            session.post('Runtime.disable');
          }, () => {
            context = vm.createContext(vm.constants.DONT_CONTEXTIFY);
          });
          ArrayPrototypeForEach(ObjectGetOwnPropertyNames(globalThis), (name) => {

            if (!getGlobalBuiltins().has(name)) {
              ObjectDefineProperty(context, name,
                                   {
                                     __proto__: null,
                                     ...ObjectGetOwnPropertyDescriptor(globalThis, name),
                                   });
            }
          });
          context.global = context;
          const _console = new Console(this.output);
          ObjectDefineProperty(context, 'console', {
            __proto__: null,
            configurable: true,
            writable: true,
            value: _console,
          });
        }

        const replModule = new CJSModule('<repl>');
        replModule.paths = CJSModule._resolveLookupPaths('<repl>', parentModule);

        ObjectDefineProperty(context, 'module', {
          __proto__: null,
          configurable: true,
          writable: true,
          value: replModule,
        });
        ObjectDefineProperty(context, 'require', {
          __proto__: null,
          configurable: true,
          writable: true,
          value: makeRequireFunction(replModule),
        });

        addBuiltinLibsToObject(context, '<REPL>');

        return context;
      }
      resetContext() {
        this.context = this.createContext();
        this.underscoreAssigned = false;
        this.underscoreErrAssigned = false;

        this.lines = [];
        this.lines.level = [];

        ObjectDefineProperty(this.context, '_', {
          __proto__: null,
          configurable: true,
          get: () => this.last,
          set: (value) => {
            this.last = value;
            if (!this.underscoreAssigned) {
              this.underscoreAssigned = true;
              this.output.write('Expression assignment to _ now disabled.\n');
            }
          },
        });

        ObjectDefineProperty(this.context, '_error', {
          __proto__: null,
          configurable: true,
          get: () => this.lastError,
          set: (value) => {
            this.lastError = value;
            if (!this.underscoreErrAssigned) {
              this.underscoreErrAssigned = true;
              this.output.write(
                'Expression assignment to _error now disabled.\n');
            }
          },
        });

        this.emit('reset', this.context);
      }
      displayPrompt(preserveCursor) {
        let prompt = this._initialPrompt;
        if (this[kBufferedCommandSymbol].length) {
          prompt = kMultilinePrompt.description;
        }

        super.setPrompt(prompt);
        this.prompt(preserveCursor);
      }

      setPrompt(prompt) {
        this._initialPrompt = prompt;
        super.setPrompt(prompt);
      }
      complete() {
        ReflectApply(this.completer, this, arguments);
      }
      completeOnEditorMode(callback) {
        return (err, results) => {
          if (err) return callback(err);

          const { 0: completions, 1: completeOn = '' } = results;
          let result = ArrayPrototypeFilter(completions, Boolean);

          if (completeOn && result.length !== 0) {
            result = [commonPrefix(result)];
          }

          callback(null, [result, completeOn]);
        };
      }
      defineCommand(keyword, cmd) {
        if (typeof cmd === 'function') {
          cmd = { action: cmd };
        } else {
          validateFunction(cmd.action, 'cmd.action');
        }
        this.commands[keyword] = cmd;
      }
    }

    function start(prompt, source, eval_, useGlobal, ignoreUndefined, replMode) {
      return new REPLServer(
        prompt, source, eval_, useGlobal, ignoreUndefined, replMode);
    }

    function _memory(cmd) {
      const self = this;
      self.lines ||= [];
      self.lines.level ||= [];

      if (cmd) {
        const len = self.lines.level.length ? self.lines.level.length - 1 : 0;
        ArrayPrototypePush(self.lines, StringPrototypeRepeat('  ', len) + cmd);
      } else {

        ArrayPrototypePush(self.lines, '');
      }

      if (!cmd) {
        self.lines.level = [];
        return;
      }

      const countMatches = (regex, str) => {
        let count = 0;
        while (RegExpPrototypeExec(regex, str) !== null) count++;
        return count;
      };

      const dw = countMatches(/[{(]/g, cmd);
      const up = countMatches(/[})]/g, cmd);
      let depth = dw.length - up.length;

      if (depth) {
        (function workIt() {
          if (depth > 0) {

            ArrayPrototypePush(self.lines.level, {
              line: self.lines.length - 1,
              depth: depth,
            });
          } else if (depth < 0) {

            const curr = ArrayPrototypePop(self.lines.level);
            if (curr) {
              const tmp = curr.depth + depth;
              if (tmp < 0) {

                depth += curr.depth;
                workIt();
              } else if (tmp > 0) {

                curr.depth += depth;
                ArrayPrototypePush(self.lines.level, curr);
              }
            }
          }
        }());
      }
    }

    function _turnOnEditorMode(repl) {
      repl.editorMode = true;
      FunctionPrototypeCall(Interface.prototype.setPrompt, repl, '');
    }

    function _turnOffEditorMode(repl) {
      repl.editorMode = false;
      repl.setPrompt(repl._initialPrompt);
    }

    function defineDefaultCommands(repl) {
      repl.defineCommand('break', {
        help: 'Sometimes you get stuck, this gets you out',
        action: function() {
          this.clearBufferedCommand();
          this.displayPrompt();
        },
      });

      let clearMessage;
      if (repl.useGlobal) {
        clearMessage = 'Alias for .break';
      } else {
        clearMessage = 'Break, and also clear the local context';
      }
      repl.defineCommand('clear', {
        help: clearMessage,
        action: function() {
          this.clearBufferedCommand();
          if (!this.useGlobal) {
            this.output.write('Clearing context...\n');
            this.resetContext();
          }
          this.displayPrompt();
        },
      });

      repl.defineCommand('exit', {
        help: 'Exit the REPL',
        action: function() {
          this.close();
        },
      });

      repl.defineCommand('help', {
        help: 'Print this help message',
        action: function() {
          const names = ArrayPrototypeSort(ObjectKeys(this.commands));
          const longestNameLength = MathMaxApply(
            ArrayPrototypeMap(names, (name) => name.length),
          );
          ArrayPrototypeForEach(names, (name) => {
            const cmd = this.commands[name];
            const spaces =
              StringPrototypeRepeat(' ', longestNameLength - name.length + 3);
            const line = `.${name}${cmd.help ? spaces + cmd.help : ''}\n`;
            this.output.write(line);
          });
          this.output.write('\nPress Ctrl+C to abort current expression, ' +
            'Ctrl+D to exit the REPL\n');
          this.displayPrompt();
        },
      });

      repl.defineCommand('save', {
        help: 'Save all evaluated commands in this REPL session to a file',
        action: function(file) {
          try {
            if (file === '') {
              throw new ERR_MISSING_ARGS('file');
            }
            fs.writeFileSync(file, ArrayPrototypeJoin(this.lines, '\n'));
            this.output.write(`Session saved to: ${file}\n`);
          } catch (error) {
            if (error instanceof ERR_MISSING_ARGS) {
              this.output.write(`${error.message}\n`);
            } else {
              this.output.write(`Failed to save: ${file}\n`);
            }
          }
          this.displayPrompt();
        },
      });

      repl.defineCommand('load', {
        help: 'Load JS from a file into the REPL session',
        action: function(file) {
          try {
            if (file === '') {
              throw new ERR_MISSING_ARGS('file');
            }
            const stats = fs.statSync(file);
            if (stats && stats.isFile()) {
              _turnOnEditorMode(this);
              this[kLoadingSymbol] = true;
              const data = fs.readFileSync(file, 'utf8');
              this.write(data);
              this[kLoadingSymbol] = false;
              _turnOffEditorMode(this);
              this.write('\n');
            } else {
              this.output.write(
                `Failed to load: ${file} is not a valid file\n`,
              );
            }
          } catch (error) {
            if (error instanceof ERR_MISSING_ARGS) {
              this.output.write(`${error.message}\n`);
            } else {
              this.output.write(`Failed to load: ${file}\n`);
            }
          }
          this.displayPrompt();
        },
      });
      if (repl.terminal) {
        repl.defineCommand('editor', {
          help: 'Enter editor mode',
          action() {
            _turnOnEditorMode(this);
            this.output.write(
              '// Entering editor mode (Ctrl+D to finish, Ctrl+C to cancel)\n');
          },
        });
      }
    }

    module.exports = {
      start,
      writer,
      REPLServer,
      REPL_MODE_SLOPPY,
      REPL_MODE_STRICT,
      Recoverable,
      isValidSyntax,
    };

    ObjectDefineProperty(module.exports, 'builtinModules', {
      __proto__: null,
      get: pendingDeprecation ? deprecate(
        () => getReplBuiltinLibs(),
        'repl.builtinModules is deprecated. Check module.builtinModules instead',
        'DEP0191',
      ) : () => getReplBuiltinLibs(),
      set: pendingDeprecation ? deprecate(
        (val) => setReplBuiltinLibs(val),
        'repl.builtinModules is deprecated. Check module.builtinModules instead',
        'DEP0191',
      ) : (val) => setReplBuiltinLibs(val),
      enumerable: false,
      configurable: true,
    });

    ObjectDefineProperty(module.exports, '_builtinLibs', {
      __proto__: null,
      get: pendingDeprecation ? deprecate(
        () => getReplBuiltinLibs(),
        'repl._builtinLibs is deprecated. Check module.builtinModules instead',
        'DEP0142',
      ) : () => getReplBuiltinLibs(),
      set: pendingDeprecation ? deprecate(
        (val) => setReplBuiltinLibs(val),
        'repl._builtinLibs is deprecated. Check module.builtinModules instead',
        'DEP0142',
      ) : (val) => setReplBuiltinLibs(val),
      enumerable: false,
      configurable: true,
    });
  },

  "internal/repl": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      Number,
      NumberIsNaN,
      NumberParseInt,
    } = primordials;

    const REPL = require('repl');
    const { kStandaloneREPL } = require('internal/repl/utils');

    module.exports = { __proto__: REPL };
    module.exports.createInternalRepl = createRepl;

    function createRepl(env, opts, cb) {
      if (typeof opts === 'function') {
        cb = opts;
        opts = null;
      }
      opts = {
        [kStandaloneREPL]: true,
        ignoreUndefined: false,
        useGlobal: true,
        breakEvalOnSigint: true,
        ...opts,
      };

      if (NumberParseInt(env.NODE_NO_READLINE)) {
        opts.terminal = false;
      }

      if (env.NODE_REPL_MODE) {
        opts.replMode = {
          'strict': REPL.REPL_MODE_STRICT,
          'sloppy': REPL.REPL_MODE_SLOPPY,
        }[env.NODE_REPL_MODE.toLowerCase().trim()];
      }

      if (opts.replMode === undefined) {
        opts.replMode = REPL.REPL_MODE_SLOPPY;
      }

      const size = Number(env.NODE_REPL_HISTORY_SIZE);
      if (!NumberIsNaN(size) && size > 0) {
        opts.size = size;
      } else {
        opts.size = 1000;
      }

      const term = 'terminal' in opts ? opts.terminal : process.stdout.isTTY;
      opts.filePath = term ? env.NODE_REPL_HISTORY : '';

      const repl = REPL.start(opts);

      repl.setupHistory({
        filePath: opts.filePath,
        size: opts.size,
        onHistoryFileLoaded: cb,
      });
    }
  },

  "internal/repl/await": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeForEach,
      ArrayPrototypeIncludes,
      ArrayPrototypeJoin,
      ArrayPrototypePop,
      ArrayPrototypePush,
      FunctionPrototype,
      ObjectKeys,
      RegExpPrototypeSymbolReplace,
      StringPrototypeEndsWith,
      StringPrototypeIncludes,
      StringPrototypeIndexOf,
      StringPrototypeRepeat,
      StringPrototypeSplit,
      StringPrototypeStartsWith,
      SyntaxError,
    } = primordials;

    const parser = require('internal/deps/acorn/acorn/dist/acorn').Parser;
    const walk = require('internal/deps/acorn/acorn-walk/dist/walk');
    const { Recoverable } = require('internal/repl');

    function isTopLevelDeclaration(state) {
      return state.ancestors[state.ancestors.length - 2] === state.body;
    }

    const noop = FunctionPrototype;
    const visitorsWithoutAncestors = {
      ClassDeclaration(node, state, c) {
        if (isTopLevelDeclaration(state)) {
          state.prepend(node, `${node.id.name}=`);
          ArrayPrototypePush(
            state.hoistedDeclarationStatements,
            `let ${node.id.name}; `,
          );
        }

        walk.base.ClassDeclaration(node, state, c);
      },
      ForOfStatement(node, state, c) {
        if (node.await === true) {
          state.containsAwait = true;
        }
        walk.base.ForOfStatement(node, state, c);
      },
      FunctionDeclaration(node, state, c) {
        state.prepend(node, `this.${node.id.name} = ${node.id.name}; `);
        ArrayPrototypePush(
          state.hoistedDeclarationStatements,
          `var ${node.id.name}; `,
        );
      },
      FunctionExpression: noop,
      ArrowFunctionExpression: noop,
      MethodDefinition: noop,
      AwaitExpression(node, state, c) {
        state.containsAwait = true;
        walk.base.AwaitExpression(node, state, c);
      },
      ReturnStatement(node, state, c) {
        state.containsReturn = true;
        walk.base.ReturnStatement(node, state, c);
      },
      VariableDeclaration(node, state, c) {
        const variableKind = node.kind;
        const isIterableForDeclaration = ArrayPrototypeIncludes(
          ['ForOfStatement', 'ForInStatement'],
          state.ancestors[state.ancestors.length - 2].type,
        );

        if (variableKind === 'var' || isTopLevelDeclaration(state)) {
          state.replace(
            node.start,
            node.start + variableKind.length + (isIterableForDeclaration ? 1 : 0),
            variableKind === 'var' && isIterableForDeclaration ?
              '' :
              'void' + (node.declarations.length === 1 ? '' : ' ('),
          );

          if (!isIterableForDeclaration) {
            ArrayPrototypeForEach(node.declarations, (decl) => {
              state.prepend(decl, '(');
              state.append(decl, decl.init ? ')' : '=undefined)');
            });

            if (node.declarations.length !== 1) {
              state.append(node.declarations[node.declarations.length - 1], ')');
            }
          }

          const variableIdentifiersToHoist = [
            ['var', []],
            ['let', []],
          ];
          function registerVariableDeclarationIdentifiers(node) {
            switch (node.type) {
              case 'Identifier':
                ArrayPrototypePush(
                  variableIdentifiersToHoist[variableKind === 'var' ? 0 : 1][1],
                  node.name,
                );
                break;
              case 'ObjectPattern':
                ArrayPrototypeForEach(node.properties, (property) => {
                  registerVariableDeclarationIdentifiers(property.value || property.argument);
                });
                break;
              case 'ArrayPattern':
                ArrayPrototypeForEach(node.elements, (element) => {
                  registerVariableDeclarationIdentifiers(element);
                });
                break;
            }
          }

          ArrayPrototypeForEach(node.declarations, (decl) => {
            registerVariableDeclarationIdentifiers(decl.id);
          });

          ArrayPrototypeForEach(
            variableIdentifiersToHoist,
            ({ 0: kind, 1: identifiers }) => {
              if (identifiers.length > 0) {
                ArrayPrototypePush(
                  state.hoistedDeclarationStatements,
                  `${kind} ${ArrayPrototypeJoin(identifiers, ', ')}; `,
                );
              }
            },
          );
        }

        walk.base.VariableDeclaration(node, state, c);
      },
    };

    const visitors = {};
    for (const nodeType of ObjectKeys(walk.base)) {
      const callback = visitorsWithoutAncestors[nodeType] || walk.base[nodeType];
      visitors[nodeType] = (node, state, c) => {
        const isNew = node !== state.ancestors[state.ancestors.length - 1];
        if (isNew) {
          ArrayPrototypePush(state.ancestors, node);
        }
        callback(node, state, c);
        if (isNew) {
          ArrayPrototypePop(state.ancestors);
        }
      };
    }

    function processTopLevelAwait(src) {
      const wrapPrefix = '(async () => { ';
      const wrapped = `${wrapPrefix}${src} })()`;
      const wrappedArray = StringPrototypeSplit(wrapped, '');
      let root;
      try {
        root = parser.parse(wrapped, { ecmaVersion: 'latest' });
      } catch (e) {
        if (StringPrototypeStartsWith(e.message, 'Unterminated '))
          throw new Recoverable(e);

        const awaitPos = StringPrototypeIndexOf(src, 'await');
        const errPos = e.pos - wrapPrefix.length;
        if (awaitPos > errPos)
          return null;

        if (errPos === awaitPos + 6 &&
            StringPrototypeIncludes(e.message, 'Expecting Unicode escape sequence'))
          return null;
        if (errPos === awaitPos + 7 &&
            StringPrototypeIncludes(e.message, 'Unexpected token'))
          return null;
        const line = e.loc.line;
        const column = line === 1 ? e.loc.column - wrapPrefix.length : e.loc.column;
        let message = '\n' + StringPrototypeSplit(src, '\n', line)[line - 1] + '\n' +
            StringPrototypeRepeat(' ', column) +
            '^\n\n' + RegExpPrototypeSymbolReplace(/ \([^)]+\)/, e.message, '');

        if (StringPrototypeEndsWith(message, 'Unexpected token'))
          message += " '" +

            (src[e.pos - wrapPrefix.length] ?? src[src.length - 1]) +
            "'";

        throw new SyntaxError(message);
      }
      const body = root.body[0].expression.callee.body;
      const state = {
        body,
        ancestors: [],
        hoistedDeclarationStatements: [],
        replace(from, to, str) {
          for (let i = from; i < to; i++) {
            wrappedArray[i] = '';
          }
          if (from === to) str += wrappedArray[from];
          wrappedArray[from] = str;
        },
        prepend(node, str) {
          wrappedArray[node.start] = str + wrappedArray[node.start];
        },
        append(node, str) {
          wrappedArray[node.end - 1] += str;
        },
        containsAwait: false,
        containsReturn: false,
      };

      walk.recursive(body, state, visitors);

      if (!state.containsAwait || state.containsReturn) {
        return null;
      }

      for (let i = body.body.length - 1; i >= 0; i--) {
        const node = body.body[i];
        if (node.type === 'EmptyStatement') continue;
        if (node.type === 'ExpressionStatement') {

          state.prepend(node.expression, '{ value: (');
          state.prepend(node, 'return ');
          state.append(node.expression, ') }');
        }
        break;
      }

      return (
        ArrayPrototypeJoin(state.hoistedDeclarationStatements, '') +
        ArrayPrototypeJoin(wrappedArray, '')
      );
    }

    module.exports = {
      processTopLevelAwait,
    };
  },

  "internal/repl/completion": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeFilter,
      ArrayPrototypeForEach,
      ArrayPrototypeIncludes,
      ArrayPrototypeJoin,
      ArrayPrototypeMap,
      ArrayPrototypePop,
      ArrayPrototypePush,
      ArrayPrototypePushApply,
      ArrayPrototypeShift,
      ArrayPrototypeSlice,
      ArrayPrototypeSome,
      ArrayPrototypeSort,
      ArrayPrototypeUnshift,
      ObjectGetOwnPropertyDescriptor,
      ObjectGetPrototypeOf,
      ObjectKeys,
      ReflectApply,
      RegExpPrototypeExec,
      SafeSet,
      StringPrototypeCodePointAt,
      StringPrototypeEndsWith,
      StringPrototypeIncludes,
      StringPrototypeSlice,
      StringPrototypeSplit,
      StringPrototypeStartsWith,
      StringPrototypeToLocaleLowerCase,
      StringPrototypeTrimStart,
    } = primordials;

    const {
      kContextId,
      getREPLResourceName,
      getGlobalBuiltins,
      getReplBuiltinLibs,
      fixReplRequire,
    } = require('internal/repl/utils');

    const { sendInspectorCommand } = require('internal/util/inspector');

    const {
      isProxy,
    } = require('internal/util/types');

    const CJSModule = require('internal/modules/cjs/loader').Module;

    const {
      extensionFormatMap,
    } = require('internal/modules/esm/get_format');

    const path = require('path');
    const fs = require('fs');

    const {
      constants: {
        ALL_PROPERTIES,
        SKIP_SYMBOLS,
      },
      getOwnNonIndexProperties,
    } = internalBinding('util');

    const importRE = /\bimport\s*\(\s*['"`](([\w@./:-]+\/)?(?:[\w@./:-]*))(?![^'"`])$/;
    const requireRE = /\brequire\s*\(\s*['"`](([\w@./:-]+\/)?(?:[\w@./:-]*))(?![^'"`])$/;
    const fsAutoCompleteRE = /fs(?:\.promises)?\.\s*[a-z][a-zA-Z]+\(\s*["'](.*)/;
    const versionedFileNamesRe = /-\d+\.\d+/;

    fixReplRequire(module);

    const { BuiltinModule } = require('internal/bootstrap/realm');

    const nodeSchemeBuiltinLibs = ArrayPrototypeMap(getReplBuiltinLibs(), (lib) => `node:${lib}`);
    ArrayPrototypeForEach(
      BuiltinModule.getSchemeOnlyModuleNames(),
      (lib) => ArrayPrototypePush(nodeSchemeBuiltinLibs, `node:${lib}`),
    );

    function isIdentifier(str) {
      if (str === '') {
        return false;
      }
      const { isIdentifierStart, isIdentifierChar } =
        require('internal/deps/acorn/acorn/dist/acorn');
      const first = StringPrototypeCodePointAt(str, 0);
      if (!isIdentifierStart(first)) {
        return false;
      }
      const firstLen = first > 0xffff ? 2 : 1;
      for (let i = firstLen; i < str.length; i += 1) {
        const cp = StringPrototypeCodePointAt(str, i);
        if (!isIdentifierChar(cp)) {
          return false;
        }
        if (cp > 0xffff) {
          i += 1;
        }
      }
      return true;
    }

    function isNotLegacyObjectPrototypeMethod(str) {
      return isIdentifier(str) &&
        str !== '__defineGetter__' &&
        str !== '__defineSetter__' &&
        str !== '__lookupGetter__' &&
        str !== '__lookupSetter__';
    }

    function getGlobalLexicalScopeNames(contextId) {
      return sendInspectorCommand((session) => {
        let names = [];
        session.post('Runtime.globalLexicalScopeNames', {
          executionContextId: contextId,
        }, (error, result) => {
          if (!error) names = result.names;
        });
        return names;
      }, () => []);
    }

    function filteredOwnPropertyNames(obj) {
      if (!obj) return [];

      let isObjectPrototype = false;
      if (ObjectGetPrototypeOf(obj) === null) {
        const ctorDescriptor = ObjectGetOwnPropertyDescriptor(obj, 'constructor');
        if (ctorDescriptor?.value) {
          const ctorProto = ObjectGetPrototypeOf(ctorDescriptor.value);
          isObjectPrototype = ctorProto && ObjectGetPrototypeOf(ctorProto) === obj;
        }
      }
      const filter = ALL_PROPERTIES | SKIP_SYMBOLS;
      return ArrayPrototypeFilter(
        getOwnNonIndexProperties(obj, filter),
        isObjectPrototype ? isNotLegacyObjectPrototypeMethod : isIdentifier);
    }

    function addCommonWords(completionGroups) {

      ArrayPrototypePush(completionGroups, [
        'async', 'await', 'break', 'case', 'catch', 'const', 'continue',
        'debugger', 'default', 'delete', 'do', 'else', 'export', 'false',
        'finally', 'for', 'function', 'if', 'import', 'in', 'instanceof', 'let',
        'new', 'null', 'return', 'switch', 'this', 'throw', 'true', 'try',
        'typeof', 'var', 'void', 'while', 'with', 'yield',
      ]);
    }

    function gracefulReaddir(...args) {
      try {
        return ReflectApply(fs.readdirSync, null, args);
      } catch {

      }
    }

    function completeFSFunctions(match) {
      let baseName = '';
      let filePath = match[1];
      let fileList = gracefulReaddir(filePath, { withFileTypes: true });

      if (!fileList) {
        baseName = path.basename(filePath);
        filePath = path.dirname(filePath);
        fileList = gracefulReaddir(filePath, { withFileTypes: true }) || [];
      }

      const completions = ArrayPrototypeMap(
        ArrayPrototypeFilter(
          fileList,
          (dirent) => StringPrototypeStartsWith(dirent.name, baseName),
        ),
        (d) => d.name,
      );

      return [[completions], baseName];
    }

    function complete(line, callback) {

      let completionGroups = [];
      let completeOn, group;

      line = StringPrototypeTrimStart(line);

      let filter = '';

      let match;

      if ((match = RegExpPrototypeExec(/^\s*\.(\w*)$/, line)) !== null) {
        ArrayPrototypePush(completionGroups, ObjectKeys(this.commands));
        completeOn = match[1];
        if (completeOn.length) {
          filter = completeOn;
        }
      } else if ((match = RegExpPrototypeExec(requireRE, line)) !== null) {

        completeOn = match[1];
        filter = completeOn;
        if (this.allowBlockingCompletions) {
          const subdir = match[2] || '';
          const extensions = ObjectKeys(CJSModule._extensions);
          const indexes = ArrayPrototypeMap(extensions,
                                            (extension) => `index${extension}`);
          ArrayPrototypePush(indexes, 'package.json', 'index');

          group = [];
          let paths = [];

          if (completeOn === '.') {
            group = ['./', '../'];
          } else if (completeOn === '..') {
            group = ['../'];
          } else if (RegExpPrototypeExec(/^\.\.?\//, completeOn) !== null) {
            paths = [process.cwd()];
          } else {
            paths = [];
            ArrayPrototypePushApply(paths, module.paths);
            ArrayPrototypePushApply(paths, CJSModule.globalPaths);
          }

          ArrayPrototypeForEach(paths, (dir) => {
            dir = path.resolve(dir, subdir);
            const dirents = gracefulReaddir(dir, { withFileTypes: true }) || [];
            ArrayPrototypeForEach(dirents, (dirent) => {
              if (RegExpPrototypeExec(versionedFileNamesRe, dirent.name) !== null ||
                  dirent.name === '.npm') {

                return;
              }
              const extension = path.extname(dirent.name);
              const base = StringPrototypeSlice(dirent.name, 0, -extension.length);
              if (!dirent.isDirectory()) {
                if (StringPrototypeIncludes(extensions, extension) &&
                    (!subdir || base !== 'index')) {
                  ArrayPrototypePush(group, `${subdir}${base}`);
                }
                return;
              }
              ArrayPrototypePush(group, `${subdir}${dirent.name}/`);
              const absolute = path.resolve(dir, dirent.name);
              if (ArrayPrototypeSome(
                gracefulReaddir(absolute) || [],
                (subfile) => ArrayPrototypeIncludes(indexes, subfile),
              )) {
                ArrayPrototypePush(group, `${subdir}${dirent.name}`);
              }
            });
          });
          if (group.length) {
            ArrayPrototypePush(completionGroups, group);
          }
        }

        ArrayPrototypePush(completionGroups, getReplBuiltinLibs(), nodeSchemeBuiltinLibs);
      } else if ((match = RegExpPrototypeExec(importRE, line)) !== null) {

        completeOn = match[1];
        filter = completeOn;
        if (this.allowBlockingCompletions) {
          const subdir = match[2] || '';

          const extensions = ObjectKeys(extensionFormatMap);

          const indexes = ArrayPrototypeMap(extensions, (ext) => `index${ext}`);
          ArrayPrototypePush(indexes, 'package.json');

          group = [];
          let paths = [];
          if (completeOn === '.') {
            group = ['./', '../'];
          } else if (completeOn === '..') {
            group = ['../'];
          } else if (RegExpPrototypeExec(/^\.\.?\//, completeOn) !== null) {
            paths = [process.cwd()];
          } else {
            paths = ArrayPrototypeSlice(module.paths);
          }

          ArrayPrototypeForEach(paths, (dir) => {
            dir = path.resolve(dir, subdir);
            const isInNodeModules = path.basename(dir) === 'node_modules';
            const dirents = gracefulReaddir(dir, { withFileTypes: true }) || [];
            ArrayPrototypeForEach(dirents, (dirent) => {
              const { name } = dirent;
              if (RegExpPrototypeExec(versionedFileNamesRe, name) !== null ||
                  name === '.npm') {

                return;
              }

              if (!dirent.isDirectory()) {
                const extension = path.extname(name);
                if (StringPrototypeIncludes(extensions, extension)) {
                  ArrayPrototypePush(group, `${subdir}${name}`);
                }
                return;
              }

              ArrayPrototypePush(group, `${subdir}${name}/`);
              if (!subdir && isInNodeModules) {
                const absolute = path.resolve(dir, name);
                const subfiles = gracefulReaddir(absolute) || [];
                if (ArrayPrototypeSome(subfiles, (subfile) => {
                  return ArrayPrototypeIncludes(indexes, subfile);
                })) {
                  ArrayPrototypePush(group, `${subdir}${name}`);
                }
              }
            });
          });

          if (group.length) {
            ArrayPrototypePush(completionGroups, group);
          }
        }

        ArrayPrototypePush(completionGroups, getReplBuiltinLibs(), nodeSchemeBuiltinLibs);
      } else if ((match = RegExpPrototypeExec(fsAutoCompleteRE, line)) !== null &&
                 this.allowBlockingCompletions) {
        ({ 0: completionGroups, 1: completeOn } = completeFSFunctions(match));
      } else if (line.length === 0 ||
                 RegExpPrototypeExec(/\w|\.|\$/, line[line.length - 1]) !== null) {
        const completeTarget = line.length === 0 ? line : findExpressionCompleteTarget(line);

        if (line.length !== 0 && !completeTarget) {
          completionGroupsLoaded();
          return;
        }
        let expr = '';
        completeOn = completeTarget;
        if (StringPrototypeEndsWith(line, '.')) {
          expr = StringPrototypeSlice(completeTarget, 0, -1);
        } else if (line.length !== 0) {
          const bits = StringPrototypeSplit(completeTarget, '.');
          filter = ArrayPrototypePop(bits);
          expr = ArrayPrototypeJoin(bits, '.');
        }

        if (!expr) {

          ArrayPrototypePush(completionGroups,
                             getGlobalLexicalScopeNames(this[kContextId]));
          let contextProto = this.context;
          while ((contextProto = ObjectGetPrototypeOf(contextProto)) !== null) {
            ArrayPrototypePush(completionGroups,
                               filteredOwnPropertyNames(contextProto));
          }
          const contextOwnNames = filteredOwnPropertyNames(this.context);
          if (!this.useGlobal) {

            ArrayPrototypePush(contextOwnNames, ...getGlobalBuiltins());
          }
          ArrayPrototypePush(completionGroups, contextOwnNames);
          if (filter !== '') addCommonWords(completionGroups);
          completionGroupsLoaded();
          return;
        }

        const parsableCompleteTarget = completeTarget.endsWith('.') ? `${completeTarget}x` : completeTarget;

        const { parse: acornParse } = require('internal/deps/acorn/acorn/dist/acorn');
        let completeTargetAst;
        try {
          completeTargetAst = acornParse(
            parsableCompleteTarget, { __proto__: null, sourceType: 'module', ecmaVersion: 'latest' },
          );
        } catch {  }

        if (!completeTargetAst) {
          return completionGroupsLoaded();
        }

        return includesProxiesOrGetters(
          completeTargetAst.body[0].expression,
          parsableCompleteTarget,
          this.eval,
          this.context,
          (includes) => {
            if (includes) {

              return completionGroupsLoaded();
            }

            let chaining = '.';
            if (StringPrototypeEndsWith(expr, '?')) {
              expr = StringPrototypeSlice(expr, 0, -1);
              chaining = '?.';
            }

            const memberGroups = [];
            const evalExpr = `try { ${expr} } catch {}`;
            this.eval(evalExpr, this.context, getREPLResourceName(), (e, obj) => {
              try {
                let p;
                if ((typeof obj === 'object' && obj !== null) ||
                  typeof obj === 'function') {
                  ArrayPrototypePush(memberGroups, filteredOwnPropertyNames(obj));
                  p = ObjectGetPrototypeOf(obj);
                } else {
                  p = obj.constructor ? obj.constructor.prototype : null;
                }

                let sentinel = 5;
                while (p !== null && sentinel-- !== 0) {
                  ArrayPrototypePush(memberGroups, filteredOwnPropertyNames(p));
                  p = ObjectGetPrototypeOf(p);
                }
              } catch {

              }

              if (memberGroups.length) {
                expr += chaining;
                ArrayPrototypeForEach(memberGroups, (group) => {
                  ArrayPrototypePush(completionGroups,
                                     ArrayPrototypeMap(group,
                                                       (member) => `${expr}${member}`));
                });
                filter &&= `${expr}${filter}`;
              }

              completionGroupsLoaded();
            });
          });
      }

      return completionGroupsLoaded();

      function completionGroupsLoaded() {

        if (completionGroups.length && filter) {
          const newCompletionGroups = [];
          const lowerCaseFilter = StringPrototypeToLocaleLowerCase(filter);
          ArrayPrototypeForEach(completionGroups, (group) => {
            const filteredGroup = ArrayPrototypeFilter(group, (str) => {

              return StringPrototypeStartsWith(
                StringPrototypeToLocaleLowerCase(str),
                lowerCaseFilter,
              );
            });
            if (filteredGroup.length) {
              ArrayPrototypePush(newCompletionGroups, filteredGroup);
            }
          });
          completionGroups = newCompletionGroups;
        }

        const completions = [];

        const uniqueSet = new SafeSet();
        uniqueSet.add('');

        ArrayPrototypeForEach(completionGroups, (group) => {
          ArrayPrototypeSort(group, (a, b) => (b > a ? 1 : -1));
          const setSize = uniqueSet.size;
          ArrayPrototypeForEach(group, (entry) => {
            if (!uniqueSet.has(entry)) {
              ArrayPrototypeUnshift(completions, entry);
              uniqueSet.add(entry);
            }
          });

          if (uniqueSet.size !== setSize) {
            ArrayPrototypeUnshift(completions, '');
          }
        });

        if (completions[0] === '') {
          ArrayPrototypeShift(completions);
        }

        callback(null, [completions, completeOn]);
      }
    }

    function findExpressionCompleteTarget(code) {
      if (!code) {
        return null;
      }

      if (code.at(-1) === '.') {
        if (code.at(-2) === '?') {

          const result = findExpressionCompleteTarget(code.slice(0, -2));
          return !result ? result : `${result}?.`;
        }

        const result = findExpressionCompleteTarget(code.slice(0, -1));
        return !result ? result : `${result}.`;
      }

      const { parse: acornParse } = require('internal/deps/acorn/acorn/dist/acorn');
      let ast;
      try {
        ast = acornParse(code, { __proto__: null, sourceType: 'module', ecmaVersion: 'latest' });
      } catch {
        const keywords = code.split(' ');

        if (keywords.length > 1) {

          return findExpressionCompleteTarget(keywords.at(-1));
        }

        return null;
      }

      const lastBodyStatement = ast.body[ast.body.length - 1];

      if (!lastBodyStatement) {
        return null;
      }

      if (lastBodyStatement.type === 'BlockStatement') {
        return null;
      }

      if (lastBodyStatement.type === 'ExpressionStatement' && lastBodyStatement.expression.right) {
        const exprRight = lastBodyStatement.expression.right;
        const exprRightCode = code.slice(exprRight.start, exprRight.end);
        return findExpressionCompleteTarget(exprRightCode);
      }

      if (lastBodyStatement.type === 'VariableDeclaration') {
        const lastDeclarationInit = lastBodyStatement.declarations.at(-1).init;
        if (!lastDeclarationInit) {

          return null;
        }
        const lastDeclarationInitCode = code.slice(lastDeclarationInit.start, lastDeclarationInit.end);
        return findExpressionCompleteTarget(lastDeclarationInitCode);
      }

      if (lastBodyStatement.type === 'ExpressionStatement' &&
          lastBodyStatement.expression.type === 'UnaryExpression' &&
          lastBodyStatement.expression.argument) {
        const argument = lastBodyStatement.expression.argument;
        const argumentCode = code.slice(argument.start, argument.end);
        return findExpressionCompleteTarget(argumentCode);
      }

      if (lastBodyStatement.type === 'ExpressionStatement' &&
          lastBodyStatement.expression.type === 'NewExpression' &&
          lastBodyStatement.expression.callee) {
        const callee = lastBodyStatement.expression.callee;
        const calleeCode = code.slice(callee.start, callee.end);
        return findExpressionCompleteTarget(calleeCode);
      }

      const acornWalk = require('internal/deps/acorn/acorn-walk/dist/walk');
      let isAllowed = true;
      const disallow = () => isAllowed = false;
      acornWalk.simple(lastBodyStatement, {
        ForInStatement: disallow,
        ForOfStatement: disallow,
        CallExpression: disallow,
        AssignmentExpression: disallow,
        UpdateExpression: disallow,
      });
      if (!isAllowed) {
        return null;
      }

      return code.slice(lastBodyStatement.start, lastBodyStatement.end);
    }

    function includesProxiesOrGetters(expr, exprStr, evalFn, ctx, callback) {
      if (expr?.type !== 'MemberExpression') {

        return callback(false);
      }

      if (expr.object.type === 'MemberExpression') {

        return includesProxiesOrGetters(
          expr.object,
          exprStr.slice(0, expr.object.end),
          evalFn,
          ctx,
          (includes, lastEvaledObj) => {
            if (includes) {

              return callback(includes);
            }

            if (isProxy(lastEvaledObj)) {
              return callback(true);
            }

            return hasGetterOrIsProxy(lastEvaledObj, expr.property, (doesHaveGetterOrIsProxy) => {
              return callback(doesHaveGetterOrIsProxy);
            });
          },
        );
      }

      if (expr.object.type === 'Identifier') {
        return evalFn(`try { ${expr.object.name} } catch {}`, ctx, getREPLResourceName(), (err, obj) => {
          if (err) {
            return callback(false);
          }

          if (isProxy(obj)) {
            return callback(true);
          }

          return hasGetterOrIsProxy(obj, expr.property, (doesHaveGetterOrIsProxy) => {
            if (doesHaveGetterOrIsProxy) {
              return callback(true);
            }

            return evalFn(
              `try { ${exprStr} } catch {} `, ctx, getREPLResourceName(), (err, obj) => {
                if (err) {
                  return callback(false);
                }
                return callback(false, obj);
              });
          });
        });
      }

      function hasGetterOrIsProxy(obj, astProp, cb) {
        if (!obj || !astProp) {
          return cb(false);
        }

        if (astProp.type === 'Literal') {

          return propHasGetterOrIsProxy(obj, astProp.value, cb);
        }

        if (
          astProp.type === 'Identifier' &&
          exprStr.at(astProp.start - 1) === '.'
        ) {

          return propHasGetterOrIsProxy(obj, astProp.name, cb);
        }

        return evalFn(

          `try { ${exprStr.slice(astProp.start, astProp.end)} } catch {} `,
          ctx,
          getREPLResourceName(),
          (err, evaledProp) => {
            if (err) {
              return cb(false);
            }

            if (typeof evaledProp === 'string') {
              return propHasGetterOrIsProxy(obj, evaledProp, cb);
            }

            return cb(false);
          },
        );
      }

      return callback(false);
    }

    function propHasGetterOrIsProxy(obj, prop, cb) {
      const propDescriptor = ObjectGetOwnPropertyDescriptor(
        obj,
        prop,
      );
      const propHasGetter = typeof propDescriptor?.get === 'function';
      if (propHasGetter) {
        return cb(true);
      }

      if (isProxy(obj[prop])) {
        return cb(true);
      }

      return cb(false);
    }

    module.exports = {
      complete,
    };
  },

  "internal/repl/highlight": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      FunctionPrototypeBind,
      StringPrototypeSlice,
    } = primordials;

    const { stylizeWithColor } = require('internal/util/inspect');
    const { Parser } = require('internal/deps/acorn/acorn/dist/acorn');

    const tokenizer = FunctionPrototypeBind(Parser.tokenizer, Parser);

    function tokenStyle(token) {
      const { label, keyword } = token.type;

      if (keyword !== undefined) {
        if (label === 'true' || label === 'false') return 'boolean';
        if (label === 'null') return 'null';
        if (label === 'import' || label === 'export') return 'module';
        return 'special';
      }

      switch (label) {
        case 'name':
          switch (token.value) {
            case 'undefined':
              return 'undefined';
            case 'NaN':
            case 'Infinity':
              return 'number';
            case 'Symbol':
              return 'symbol';
            case 'Date':
              return 'date';
            default:
              return undefined;
          }
        case 'num':
          return 'number';
        case 'bigint':
          return 'bigint';
        case 'string':
        case 'template':
        case '`':
          return 'string';
        case 'regexp':
          return 'regexp';
        default:
          return undefined;
      }
    }

    function highlight(code) {
      if (code.length === 0) return code;

      let result = '';
      let offset = 0;
      function write(start, end, style) {
        result +=
          StringPrototypeSlice(code, offset, start) +
          stylizeWithColor(StringPrototypeSlice(code, start, end), style);
        offset = end;
      }

      try {
        const iterator = tokenizer(code, {
          __proto__: null,
          allowHashBang: true,
          ecmaVersion: 'latest',
          onComment(_block, _text, start, end) {
            write(start, end, 'undefined');
          },
        });

        for (const token of iterator) {
          const style = tokenStyle(token);
          if (style !== undefined) {
            write(token.start, token.end, style);
          }
        }
      } catch {

      }

      return result + StringPrototypeSlice(code, offset);
    }

    module.exports = { highlight };
  },

  "internal/repl/utils": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeFilter,
      ArrayPrototypeIncludes,
      ArrayPrototypeMap,
      Boolean,
      FunctionPrototypeBind,
      MathMin,
      RegExpPrototypeExec,
      SafeSet,
      SafeStringIterator,
      StringPrototypeIndexOf,
      StringPrototypeLastIndexOf,
      StringPrototypeReplaceAll,
      StringPrototypeSlice,
      StringPrototypeStartsWith,
      StringPrototypeToLowerCase,
      StringPrototypeTrim,
      Symbol,
    } = primordials;

    const { sendInspectorCommand } = require('internal/util/inspector');
    const { getLazy } = require('internal/util');

    const {
      ERR_INSPECTOR_NOT_AVAILABLE,
    } = require('internal/errors').codes;

    const {
      clearLine,
      clearScreenDown,
      cursorTo,
      moveCursor,
    } = require('internal/readline/callbacks');

    const {
      kIsMultiline,
      kSetLine,
    } = require('internal/readline/interface');

    const {
      commonPrefix,
      kSubstringSearch,
    } = require('internal/readline/utils');

    const {
      getStringWidth,
      inspect,
    } = require('internal/util/inspect');

    const CJSModule = require('internal/modules/cjs/loader').Module;

    const vm = require('vm');

    let debug = require('internal/util/debuglog').debuglog('repl', (fn) => {
      debug = fn;
    });

    const previewOptions = {
      colors: false,
      depth: 1,
      showHidden: false,
    };

    const REPL_MODE_STRICT = Symbol('repl-strict');

    function isRecoverableError(e, code) {

      if (RegExpPrototypeExec(/^\s*\{/, code) !== null &&
          isRecoverableError(e, `(${code}`))
        return true;

      const { tokTypes: tt, Parser: AcornParser } =
        require('internal/deps/acorn/acorn/dist/acorn');

      let recoverable = false;

      const RecoverableParser = AcornParser
        .extend(
          (Parser) => {
            return class extends Parser {
              nextToken() {
                super.nextToken();
                if (this.type === tt.eof)
                  recoverable = true;
              }
              raise(pos, message) {
                switch (message) {
                  case 'Unterminated template':
                  case 'Unterminated comment':
                    recoverable = true;
                    break;

                  case 'Unterminated string constant': {
                    const token = StringPrototypeSlice(this.input,
                                                       this.lastTokStart, this.pos);

                    if (RegExpPrototypeExec(/\\(?:\r\n?|\n|\u2028|\u2029)$/,
                                            token) !== null) {
                      recoverable = true;
                    }
                  }
                }
                super.raise(pos, message);
              }
            };
          },
        );

      try {
        RecoverableParser.parse(code, { ecmaVersion: 'latest' });

        return false;
      } catch {
        return recoverable;
      }
    }

    function setupPreview(repl, contextSymbol, bufferSymbol, active) {

      if (process.env.TERM === 'dumb' || !active) {
        return { showPreview() {}, clearPreview() {} };
      }

      let inputPreview = null;

      let previewCompletionCounter = 0;
      let completionPreview = null;

      let hasCompletions = false;

      let wrapped = false;

      let escaped = null;

      function getPreviewPos() {
        const displayPos = repl._getDisplayPos(`${repl.getPrompt()}${repl.line}`);
        const cursorPos = repl.line.length !== repl.cursor ?
          repl.getCursorPos() :
          displayPos;
        return { displayPos, cursorPos };
      }

      function isCursorAtInputEnd() {
        const { cursorPos, displayPos } = getPreviewPos();
        return cursorPos.rows === displayPos.rows &&
               cursorPos.cols === displayPos.cols;
      }

      const clearPreview = (key) => {
        if (inputPreview !== null) {
          const { displayPos, cursorPos } = getPreviewPos();
          const rows = displayPos.rows - cursorPos.rows + 1;
          moveCursor(repl.output, 0, rows);
          clearLine(repl.output);
          moveCursor(repl.output, 0, -rows);
          inputPreview = null;
        }
        if (completionPreview !== null) {

          const move = repl.line.length !== repl.cursor;
          let pos, rows;
          if (move) {
            pos = getPreviewPos();
            cursorTo(repl.output, pos.displayPos.cols);
            rows = pos.displayPos.rows - pos.cursorPos.rows;
            moveCursor(repl.output, 0, rows);
          }
          const totalLine = `${repl.getPrompt()}${repl.line}${completionPreview}`;
          const newPos = repl._getDisplayPos(totalLine);

          if (newPos.rows === 0 || (pos && pos.displayPos.rows === newPos.rows)) {
            clearLine(repl.output, 1);
          } else {
            clearScreenDown(repl.output);
          }
          if (move) {
            cursorTo(repl.output, pos.cursorPos.cols);
            moveCursor(repl.output, 0, -rows);
          }
          if (!key.ctrl && !key.shift) {
            if (key.name === 'escape') {
              if (escaped === null && key.meta) {
                escaped = repl.line;
              }
            } else if ((key.name === 'return' || key.name === 'enter') &&
                       !key.meta &&
                       escaped !== repl.line &&
                       isCursorAtInputEnd()) {
              repl._insertString(completionPreview);
            }
          }
          completionPreview = null;
        }
        if (escaped !== repl.line) {
          escaped = null;
        }
      };

      function showCompletionPreview(line, insertPreview) {
        previewCompletionCounter++;

        const count = previewCompletionCounter;

        repl.completer(line, (error, data) => {

          if (count !== previewCompletionCounter) {
            return;
          }

          if (error) {
            debug('Error while generating completion preview', error);
            return;
          }

          const { 0: rawCompletions, 1: completeOn } = data;

          if (!rawCompletions || rawCompletions.length === 0) {
            return;
          }

          hasCompletions = true;

          const completions = ArrayPrototypeFilter(rawCompletions, Boolean);
          const prefix = commonPrefix(completions);

          if (prefix.length <= completeOn.length) {
            return;
          }

          const suffix = StringPrototypeSlice(prefix, completeOn.length);

          if (insertPreview) {
            repl._insertString(suffix);
            return;
          }

          completionPreview = suffix;

          const result = repl.useColors ?
            `\u001b[90m${suffix}\u001b[39m` :
            ` // ${suffix}`;

          const { cursorPos, displayPos } = getPreviewPos();
          if (repl.line.length !== repl.cursor) {
            cursorTo(repl.output, displayPos.cols);
            moveCursor(repl.output, 0, displayPos.rows - cursorPos.rows);
          }
          repl.output.write(result);
          cursorTo(repl.output, cursorPos.cols);
          const totalLine = `${repl.getPrompt()}${repl.line}${suffix}`;
          const newPos = repl._getDisplayPos(totalLine);
          const rows = newPos.rows - cursorPos.rows - (newPos.cols === 0 ? 1 : 0);
          moveCursor(repl.output, 0, -rows);
        });
      }

      function isInStrictMode(repl) {
        return repl.replMode === REPL_MODE_STRICT || ArrayPrototypeIncludes(
          ArrayPrototypeMap(process.execArgv,
                            (e) => StringPrototypeReplaceAll(
                              StringPrototypeToLowerCase(e),
                              '_',
                              '-',
                            )),
          '--use-strict');
      }

      function getInputPreview(input, callback) {

        if (!wrapped && input[0] === '{' && input[input.length - 1] !== ';' && isValidSyntax(input)) {
          input = `(${input})`;
          wrapped = true;
        }
        sendInspectorCommand((session) => {
          session.post('Runtime.evaluate', {
            expression: input,
            throwOnSideEffect: true,
            timeout: 333,
            contextId: repl[contextSymbol],
          }, (error, preview) => {
            if (error) {
              callback(error);
              return;
            }
            const { result } = preview;
            if (result.value !== undefined) {
              callback(null, inspect(result.value, previewOptions));

            } else if (preview.exceptionDetails &&
                       (result.className === 'EvalError' ||
                        result.className === 'SyntaxError' ||

                        (result.className === 'ReferenceError' &&
                         (hasCompletions || !isInStrictMode(repl))))) {
              callback(null, null);
            } else if (result.objectId) {

              const inspectOptions = inspect({
                ...repl.writer.options,
                colors: false,
                depth: 1,
                compact: true,
                breakLength: Infinity,
              }, previewOptions);
              session.post('Runtime.callFunctionOn', {
                functionDeclaration:
                  `(v) =>
                    Reflect
                    .getOwnPropertyDescriptor(globalThis, 'util')
                    .get().inspect(v, ${inspectOptions})`,
                objectId: result.objectId,
                arguments: [result],
              }, (error, preview) => {
                if (error) {
                  callback(error);
                } else {
                  callback(null, preview.result.value);
                }
              });
            } else {

              callback(null, result.unserializableValue || result.type);
            }
          });
        }, () => callback(new ERR_INSPECTOR_NOT_AVAILABLE()));
      }

      const showPreview = (showCompletion = true) => {

        if (inputPreview !== null ||
            repl[kIsMultiline] ||
            !repl.isCompletionEnabled ||
            !process.features.inspector) {
          return;
        }

        const line = StringPrototypeTrim(repl.line);

        if (line === '') {
          return;
        }

        hasCompletions = false;

        if (showCompletion) {
          const insertPreview = false;
          showCompletionPreview(repl.line, insertPreview);
        }

        if (repl[bufferSymbol]) {
          return;
        }

        const inputPreviewCallback = (error, inspected) => {
          if (inspected == null) {
            return;
          }

          wrapped = false;

          if (line === inspected) {
            return;
          }

          if (error) {
            debug('Error while generating preview', error);
            return;
          }

          if (inspected === 'undefined' &&
              (!repl.useColors || repl.ignoreUndefined)) {
            return;
          }

          inputPreview = inspected;

          let maxColumns = MathMin(repl.columns, 250);

          if (inspected.length * 2 >= maxColumns &&
              getStringWidth(inspected) > maxColumns) {
            maxColumns -= 4 + (repl.useColors ? 0 : 3);
            let res = '';
            for (const char of new SafeStringIterator(inspected)) {
              maxColumns -= getStringWidth(char);
              if (maxColumns < 0)
                break;
              res += char;
            }
            inspected = `${res}...`;
          }

          const lineBreakMatch = RegExpPrototypeExec(/[\r\n\v]/, inspected);
          if (lineBreakMatch !== null) {
            inspected = `${StringPrototypeSlice(inspected, 0, lineBreakMatch.index)}`;
          }

          const result = repl.useColors ?
            `\u001b[90m${inspected}\u001b[39m` :
            `// ${inspected}`;

          const { cursorPos, displayPos } = getPreviewPos();
          const rows = displayPos.rows - cursorPos.rows;

          moveCursor(repl.output, 0, rows);

          repl.output.write(`\n${result}`);

          cursorTo(repl.output, cursorPos.cols);

          moveCursor(repl.output, 0, -rows - 1);
        };

        let previewLine = line;

        if (completionPreview !== null &&
            isCursorAtInputEnd() &&
            escaped !== repl.line) {
          previewLine += completionPreview;
        }

        getInputPreview(previewLine, inputPreviewCallback);
        if (wrapped) {
          getInputPreview(previewLine, inputPreviewCallback);
        }
        wrapped = false;
      };

      const originalRefresh = FunctionPrototypeBind(repl._refreshLine, repl);
      repl._refreshLine = () => {
        inputPreview = null;
        originalRefresh();
        showPreview();
      };

      let insertCompletionPreview = true;

      const originalMoveCursor = FunctionPrototypeBind(repl._moveCursor, repl);
      repl._moveCursor = (dx) => {
        const currentCursor = repl.cursor;
        originalMoveCursor(dx);
        if (currentCursor + dx > repl.line.length &&
            typeof repl.completer === 'function' &&
            insertCompletionPreview) {
          const insertPreview = true;
          showCompletionPreview(repl.line, insertPreview);
        }
      };

      const originalClearLine = FunctionPrototypeBind(repl.clearLine, repl);
      repl.clearLine = () => {
        insertCompletionPreview = false;
        originalClearLine();
        insertCompletionPreview = true;
      };

      return { showPreview, clearPreview };
    }

    function setupReverseSearch(repl) {

      if (process.env.TERM === 'dumb') {
        return { reverseSearch() { return false; } };
      }

      const alreadyMatched = new SafeSet();
      const labels = {
        r: 'bck-i-search: ',
        s: 'fwd-i-search: ',
      };
      let isInReverseSearch = false;
      let historyIndex = -1;
      let input = '';
      let cursor = -1;
      let dir = 'r';
      let lastMatch = -1;
      let lastCursor = -1;
      let promptPos;

      function checkAndSetDirectionKey(keyName) {
        if (!labels[keyName]) {
          return false;
        }
        if (dir !== keyName) {

          alreadyMatched.clear();
          dir = keyName;
        }
        return true;
      }

      function goToNextHistoryIndex() {

        alreadyMatched.add(repl.history[historyIndex]);
        historyIndex += dir === 'r' ? 1 : -1;
        cursor = -1;
      }

      function search() {

        if (input === '') {
          print(repl.line, `${labels[dir]}_`);
          return;
        }

        if (dir === 'r') {
          if (historyIndex < 0) {
            historyIndex = 0;
          }
        } else if (historyIndex >= repl.history.length) {
          historyIndex = repl.history.length - 1;
        }

        while (historyIndex >= 0 && historyIndex < repl.history.length) {
          let entry = repl.history[historyIndex];

          if (alreadyMatched.has(entry)) {
            historyIndex += dir === 'r' ? 1 : -1;
            continue;
          }

          if (dir === 'r') {

            if (cursor === -1) {
              cursor = entry.length;
            }
            cursor = StringPrototypeLastIndexOf(entry, input, cursor - 1);
          } else {
            cursor = StringPrototypeIndexOf(entry, input, cursor + 1);
          }

          if (cursor === -1) {
            goToNextHistoryIndex();

          } else {
            if (repl.useColors) {
              const start = StringPrototypeSlice(entry, 0, cursor);
              const end = StringPrototypeSlice(entry, cursor + input.length);
              entry = `${start}\x1B[4m${input}\x1B[24m${end}`;
            }
            print(entry, `${labels[dir]}${input}_`, cursor);
            lastMatch = historyIndex;
            lastCursor = cursor;

            if ((dir === 'r' && cursor === 0) ||
                (dir === 's' && entry.length === cursor + input.length)) {
              goToNextHistoryIndex();
            }
            return;
          }
        }
        print(repl.line, `failed-${labels[dir]}${input}_`);
      }

      function print(outputLine, inputLine, cursor = repl.cursor) {

        let rows = 0;
        if (lastMatch !== -1) {
          const line = StringPrototypeSlice(repl.history[lastMatch], 0, lastCursor);
          rows = repl._getDisplayPos(`${repl.getPrompt()}${line}`).rows;
          cursorTo(repl.output, promptPos.cols);
        } else if (isInReverseSearch && repl.line !== '') {
          rows = repl.getCursorPos().rows;
          cursorTo(repl.output, promptPos.cols);
        }
        if (rows !== 0)
          moveCursor(repl.output, 0, -rows);

        if (isInReverseSearch) {
          clearScreenDown(repl.output);
          repl.output.write(`${outputLine}\n${inputLine}`);
        } else {
          repl.output.write(`\n${inputLine}`);
        }

        lastMatch = -1;

        const prompt = repl.getPrompt();
        const cursorLine = prompt + StringPrototypeSlice(outputLine, 0, cursor);
        const cursorPos = repl._getDisplayPos(cursorLine);
        const outputPos = repl._getDisplayPos(`${prompt}${outputLine}`);
        const inputPos = repl._getDisplayPos(inputLine);
        const inputRows = inputPos.rows - (inputPos.cols === 0 ? 1 : 0);

        rows = -1 - inputRows - (outputPos.rows - cursorPos.rows);

        moveCursor(repl.output, 0, rows);
        cursorTo(repl.output, cursorPos.cols);
      }

      function reset(string) {
        isInReverseSearch = string !== undefined;

        if (!isInReverseSearch) {
          if (lastMatch !== -1) {
            repl[kSetLine](repl.history[lastMatch]);
            repl.cursor = lastCursor;
            repl.historyIndex = lastMatch;
          }

          lastMatch = -1;

          cursorTo(repl.output, promptPos.cols);
          moveCursor(repl.output, 0, promptPos.rows);
          clearScreenDown(repl.output);
          if (repl.line !== '') {
            repl.output.write(repl.line);
            if (repl.line.length !== repl.cursor) {
              const { cols, rows } = repl.getCursorPos();
              cursorTo(repl.output, cols);
              moveCursor(repl.output, 0, rows);
            }
          }
        }

        input = string || '';
        cursor = -1;
        historyIndex = repl.historyIndex;
        alreadyMatched.clear();
      }

      function reverseSearch(string, key) {
        if (!isInReverseSearch) {
          if (key.ctrl && checkAndSetDirectionKey(key.name)) {
            historyIndex = repl.historyIndex;
            promptPos = repl._getDisplayPos(`${repl.getPrompt()}`);
            print(repl.line, `${labels[dir]}_`);
            isInReverseSearch = true;
          }
        } else if (key.ctrl && checkAndSetDirectionKey(key.name)) {
          search();
        } else if (key.name === 'backspace' ||
            (key.ctrl && (key.name === 'h' || key.name === 'w'))) {
          reset(StringPrototypeSlice(input, 0, input.length - 1));
          search();

        } else if ((key.ctrl && key.name === 'c') || key.name === 'escape') {
          lastMatch = -1;
          reset();
          return true;

        } else if (key.ctrl ||
                   key.meta ||
                   key.name === 'return' ||
                   key.name === 'enter' ||
                   typeof string !== 'string' ||
                   string === '') {
          reset();
          repl[kSubstringSearch] = '';
        } else {
          reset(`${input}${string}`);
          search();
        }
        return isInReverseSearch;
      }

      return { reverseSearch };
    }

    const startsWithBraceRegExp = /^\s*{/;
    const endsWithSemicolonRegExp = /;\s*$/;
    function isValidSyntax(input) {
      const { Parser: AcornParser } =
        require('internal/deps/acorn/acorn/dist/acorn');
      try {
        AcornParser.parse(input, {
          ecmaVersion: 'latest',
          allowAwaitOutsideFunction: true,
        });
        return true;
      } catch {
        try {
          AcornParser.parse(`_=${input}`, {
            ecmaVersion: 'latest',
            allowAwaitOutsideFunction: true,
          });
          return true;
        } catch {
          return false;
        }
      }
    }

    function isObjectLiteral(code) {
      return RegExpPrototypeExec(startsWithBraceRegExp, code) !== null &&
        RegExpPrototypeExec(endsWithSemicolonRegExp, code) === null;
    }

    const kContextId = Symbol('contextId');

    const path = require('path');

    function fixReplRequire(replModule) {
      try {

        replModule.filename = path.resolve('repl');
      } catch {

        const dirname = path.dirname(process.execPath);
        replModule.filename = path.resolve(dirname, 'repl');
      }

      replModule.paths = CJSModule._nodeModulePaths(replModule.filename);
    }

    let nextREPLResourceNumber = 1;

    function getREPLResourceName() {
      return `REPL${nextREPLResourceNumber++}`;
    }

    const getGlobalBuiltins = getLazy(() =>
      new SafeSet(vm.runInNewContext('Object.getOwnPropertyNames(globalThis)')));

    let _builtinLibs = ArrayPrototypeFilter(
      CJSModule.builtinModules,
      (e) => e[0] !== '_' && !StringPrototypeStartsWith(e, 'node:'),
    );

    function getReplBuiltinLibs() {
      return _builtinLibs;
    }

    function setReplBuiltinLibs(value) {
      _builtinLibs = value;
    }

    module.exports = {
      REPL_MODE_SLOPPY: Symbol('repl-sloppy'),
      REPL_MODE_STRICT,
      isRecoverableError,
      kStandaloneREPL: Symbol('kStandaloneREPL'),
      setupPreview,
      setupReverseSearch,
      isObjectLiteral,
      isValidSyntax,
      kContextId,
      getREPLResourceName,
      getGlobalBuiltins,
      getReplBuiltinLibs,
      setReplBuiltinLibs,
      fixReplRequire,
    };
  },

  "internal/util/inspector": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypePushApply,
      ArrayPrototypeSome,
      FunctionPrototypeBind,
      ObjectKeys,
      ObjectPrototypeHasOwnProperty,
      RegExpPrototypeExec,
      SafeWeakMap,
    } = primordials;

    const { validatePort } = require('internal/validators');
    const permission = require('internal/process/permission');
    const { assignFunctionName } = require('internal/util');

    const kMinPort = 1024;
    const kMaxPort = 65535;
    const kInspectArgRegex = /--inspect(?:-brk|-port)?|--debug-port/;
    const kInspectMsgRegex = /Debugger listening on ws:\/\/\[?(.+?)\]?:(\d+)\/|For help, see: https:\/\/nodejs\.org\/en\/docs\/inspector|Debugger attached|Waiting for the debugger to disconnect\.\.\./;

    const _isUsingInspector = new SafeWeakMap();
    function isUsingInspector(execArgv = process.execArgv) {
      if (!_isUsingInspector.has(execArgv)) {
        _isUsingInspector.set(execArgv,
                              ArrayPrototypeSome(execArgv, (arg) => RegExpPrototypeExec(kInspectArgRegex, arg) !== null) ||
          RegExpPrototypeExec(kInspectArgRegex, process.env.NODE_OPTIONS) !== null);
      }
      return _isUsingInspector.get(execArgv);
    }

    let debugPortOffset = 1;
    function getInspectPort(inspectPort) {
      if (typeof inspectPort === 'function') {
        inspectPort = inspectPort();
      } else if (inspectPort == null) {
        inspectPort = process.debugPort + debugPortOffset;
        if (inspectPort > kMaxPort)
          inspectPort = inspectPort - kMaxPort + kMinPort - 1;
        debugPortOffset++;
      }
      validatePort(inspectPort);

      return inspectPort;
    }

    let session;
    function sendInspectorCommand(cb, onError) {
      const { hasInspector } = internalBinding('config');
      if (!hasInspector) return onError();

      if (permission.isEnabled()) return onError();
      const inspector = require('inspector');
      if (session === undefined) session = new inspector.Session();
      session.connect();
      try {
        return cb(session);
      } finally {
        session.disconnect();
      }
    }

    function isInspectorMessage(string) {
      return isUsingInspector() && RegExpPrototypeExec(kInspectMsgRegex, string) !== null;
    }

    function installConsoleExtensions(commandLineApi) {
      if (commandLineApi.require) { return; }
      const { tryGetCwd } = require('internal/process/execution');
      const CJSModule = require('internal/modules/cjs/loader').Module;
      const { makeRequireFunction } = require('internal/modules/helpers');
      const consoleAPIModule = new CJSModule('<inspector console>');
      const cwd = tryGetCwd();
      consoleAPIModule.paths = [];
      ArrayPrototypePushApply(consoleAPIModule.paths, CJSModule._nodeModulePaths(cwd));
      ArrayPrototypePushApply(consoleAPIModule.paths, CJSModule.globalPaths);
      commandLineApi.require = makeRequireFunction(consoleAPIModule);
    }

    function wrapConsole(consoleFromNode) {
      const { consoleCall, console: consoleFromVM } = internalBinding('inspector');
      for (const key of ObjectKeys(consoleFromVM)) {

        if (ObjectPrototypeHasOwnProperty(consoleFromNode, key)) {
          consoleFromNode[key] = assignFunctionName(key, FunctionPrototypeBind(
            consoleCall,
            consoleFromNode,
            consoleFromVM[key],
            consoleFromNode[key],
          ));
        } else {

          consoleFromNode[key] = consoleFromVM[key];
        }
      }
    }

    module.exports = {
      getInspectPort,
      installConsoleExtensions,
      isInspectorMessage,
      isUsingInspector,
      sendInspectorCommand,
      wrapConsole,
    };
  },
}, {
  "internal/process/permission": () => ({ isEnabled: () => false, has: () => true }),
});

module.exports = load("repl");
