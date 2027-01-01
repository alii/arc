"use strict";

// node's child_process, over the processes and pipes of spark:handles

const internal = require("spark:internal");
const handles = require("spark:handles");
require("node:net");
require("node:dgram");

const load = internal.port(require, {
  "child_process": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayIsArray,
      ArrayPrototypeFilter,
      ArrayPrototypeIncludes,
      ArrayPrototypeJoin,
      ArrayPrototypeLastIndexOf,
      ArrayPrototypePush,
      ArrayPrototypePushApply,
      ArrayPrototypeSlice,
      ArrayPrototypeSort,
      ArrayPrototypeSplice,
      ArrayPrototypeUnshift,
      ObjectAssign,
      ObjectDefineProperty,
      ObjectPrototypeHasOwnProperty,
      PromiseWithResolvers,
      RegExpPrototypeExec,
      SafeSet,
      StringPrototypeIncludes,
      StringPrototypeIndexOf,
      StringPrototypeSlice,
      StringPrototypeToUpperCase,
      SymbolDispose,
    } = primordials;

    const {
      assignFunctionName,
      convertToValidSignal,
      getSystemErrorName,
      kEmptyObject,
      promisify,
    } = require('internal/util');
    const { isArrayBufferView } = require('internal/util/types');
    let debug = require('internal/util/debuglog').debuglog(
      'child_process',
      (fn) => {
        debug = fn;
      },
    );
    const { Buffer } = require('buffer');
    const { Pipe, constants: PipeConstants } = internalBinding('pipe_wrap');

    const {
      AbortError,
      codes: {
        ERR_CHILD_PROCESS_IPC_REQUIRED,
        ERR_CHILD_PROCESS_STDIO_MAXBUFFER,
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_ARG_VALUE,
      },
      genericNodeError,
    } = require('internal/errors');
    const { clearTimeout, setTimeout } = require('timers');
    const { getValidatedPath } = require('internal/fs/utils');
    const {
      validateAbortSignal,
      validateArray,
      validateBoolean,
      validateFunction,
      validateInteger,
      validateInt32,
      validateNumber,
      validateObject,
      validateString,
    } = require('internal/validators');
    const child_process = require('internal/child_process');
    const {
      getValidStdio,
      setupChannel,
      ChildProcess,
      stdioStringToArray,
    } = child_process;

    const { getEnvPairs } = internalBinding('process_wrap');

    const MAX_BUFFER = 1024 * 1024;

    const permission = require('internal/process/permission');

    const isZOS = process.platform === 'os390';
    let addAbortListener;

    function fork(modulePath, args = [], options) {
      modulePath = getValidatedPath(modulePath, 'modulePath');

      let execArgv;

      if (args == null) {
        args = [];
      } else if (typeof args === 'object' && !ArrayIsArray(args)) {
        options = args;
        args = [];
      } else {
        validateArray(args, 'args');
      }

      if (options != null) {
        validateObject(options, 'options');
      }
      options = { __proto__: null, ...options, shell: false };
      options.execPath ||= process.execPath;
      validateArgumentNullCheck(options.execPath, 'options.execPath');

      execArgv = options.execArgv || process.execArgv;
      validateArgumentsNullCheck(execArgv, 'options.execArgv');

      if (execArgv === process.execArgv && process._eval != null) {
        const index = ArrayPrototypeLastIndexOf(execArgv, process._eval);
        if (index > 0) {

          execArgv = ArrayPrototypeSlice(execArgv);
          ArrayPrototypeSplice(execArgv, index - 1, 2);
        }
      }

      args = [...execArgv, modulePath, ...args];

      if (typeof options.stdio === 'string') {
        options.stdio = stdioStringToArray(options.stdio, 'ipc');
      } else if (!ArrayIsArray(options.stdio)) {

        options.stdio = stdioStringToArray(
          options.silent ? 'pipe' : 'inherit',
          'ipc');
      } else if (!ArrayPrototypeIncludes(options.stdio, 'ipc')) {
        throw new ERR_CHILD_PROCESS_IPC_REQUIRED('options.stdio');
      }

      return spawn(options.execPath, args, options);
    }

    function _forkChild(fd, serializationMode) {

      const p = new Pipe(PipeConstants.IPC);
      p.open(fd);
      p.unref();
      const control = setupChannel(process, p, serializationMode);
      process.on('newListener', function onNewListener(name) {
        if (name === 'message' || name === 'disconnect') control.refCounted();
      });
      process.on('removeListener', function onRemoveListener(name) {
        if (name === 'message' || name === 'disconnect') control.unrefCounted();
      });
    }

    function normalizeExecArgs(command, options, callback) {
      validateString(command, 'command');
      validateArgumentNullCheck(command, 'command');

      if (typeof options === 'function') {
        callback = options;
        options = undefined;
      }

      options = { __proto__: null, ...options };
      options.shell = typeof options.shell === 'string' ? options.shell : true;

      return {
        file: command,
        options: options,
        callback: callback,
      };
    }

    function exec(command, options, callback) {
      const opts = normalizeExecArgs(command, options, callback);
      return module.exports.execFile(opts.file,
                                     opts.options,
                                     opts.callback);
    }

    const customPromiseExecFunction = (orig) => {
      return assignFunctionName(orig.name, function(...args) {
        const { promise, resolve, reject } = PromiseWithResolvers();

        promise.child = orig(...args, (err, stdout, stderr) => {
          if (err !== null) {
            err.stdout = stdout;
            err.stderr = stderr;
            reject(err);
          } else {
            resolve({ stdout, stderr });
          }
        });

        return promise;
      });
    };

    ObjectDefineProperty(exec, promisify.custom, {
      __proto__: null,
      enumerable: false,
      value: customPromiseExecFunction(exec),
    });

    function normalizeExecFileArgs(file, args, options, callback) {
      if (ArrayIsArray(args)) {
        args = ArrayPrototypeSlice(args);
      } else if (args != null && typeof args === 'object') {
        callback = options;
        options = args;
        args = null;
      } else if (typeof args === 'function') {
        callback = args;
        options = null;
        args = null;
      }

      args ??= [];

      if (typeof options === 'function') {
        callback = options;
      } else if (options != null) {
        validateObject(options, 'options');
      }

      options ??= kEmptyObject;

      if (callback != null) {
        validateFunction(callback, 'callback');
      }

      if (options.argv0 != null) {
        validateString(options.argv0, 'options.argv0');
        validateArgumentNullCheck(options.argv0, 'options.argv0');
      }

      return { file, args, options, callback };
    }

    function execFile(file, args, options, callback) {
      ({ file, args, options, callback } = normalizeExecFileArgs(file, args, options, callback));

      options = {
        __proto__: null,
        encoding: 'utf8',
        timeout: 0,
        maxBuffer: MAX_BUFFER,
        killSignal: 'SIGTERM',
        cwd: null,
        env: null,
        shell: false,
        ...options,
      };

      validateTimeout(options.timeout);

      validateMaxBuffer(options.maxBuffer);

      options.killSignal = sanitizeKillSignal(options.killSignal);

      const child = spawn(file, args, {
        cwd: options.cwd,
        env: options.env,
        gid: options.gid,
        shell: options.shell,
        signal: options.signal,
        uid: options.uid,
        windowsHide: !!options.windowsHide,
        windowsVerbatimArguments: !!options.windowsVerbatimArguments,
      });

      let encoding;
      const _stdout = [];
      const _stderr = [];
      if (options.encoding !== 'buffer' && Buffer.isEncoding(options.encoding)) {
        encoding = options.encoding;
      } else {
        encoding = null;
      }
      let stdoutLen = 0;
      let stderrLen = 0;
      let killed = false;
      let exited = false;
      let timeoutId;

      let ex = null;

      let cmd = file;

      function exithandler(code, signal) {
        if (exited) return;
        exited = true;

        if (timeoutId) {
          clearTimeout(timeoutId);
          timeoutId = null;
        }

        if (!callback) return;

        let stdout;
        let stderr;
        if (encoding ||
          (
            child.stdout?.readableEncoding
          )) {
          stdout = ArrayPrototypeJoin(_stdout, '');
        } else {
          stdout = Buffer.concat(_stdout);
        }
        if (encoding ||
          (
            child.stderr?.readableEncoding
          )) {
          stderr = ArrayPrototypeJoin(_stderr, '');
        } else {
          stderr = Buffer.concat(_stderr);
        }

        if (!ex && code === 0 && signal === null) {
          callback(null, stdout, stderr);
          return;
        }

        if (args?.length)
          cmd += ` ${ArrayPrototypeJoin(args, ' ')}`;

        ex ||= genericNodeError(`Command failed: ${cmd}\n${stderr}`, {
          code: code < 0 ? getSystemErrorName(code) : code,
          killed: child.killed || killed,
          signal: signal,
        });

        ex.cmd = cmd;
        callback(ex, stdout, stderr);
      }

      function errorhandler(e) {
        ex = e;

        if (child.stdout)
          child.stdout.destroy();

        if (child.stderr)
          child.stderr.destroy();

        exithandler();
      }

      function kill() {
        if (child.stdout)
          child.stdout.destroy();

        if (child.stderr)
          child.stderr.destroy();

        killed = true;
        try {
          child.kill(options.killSignal);
        } catch (e) {
          ex = e;
          exithandler();
        }
      }

      if (options.timeout > 0) {
        timeoutId = setTimeout(function delayedKill() {
          kill();
          timeoutId = null;
        }, options.timeout);
      }

      if (child.stdout) {
        if (encoding)
          child.stdout.setEncoding(encoding);

        child.stdout.on('data', function onChildStdout(chunk) {

          if (options.maxBuffer === Infinity) {
            ArrayPrototypePush(_stdout, chunk);
            return;
          }
          const encoding = child.stdout.readableEncoding;
          const length = encoding ?
            Buffer.byteLength(chunk, encoding) :
            chunk.length;
          const slice = encoding ? StringPrototypeSlice :
            (buf, ...args) => buf.slice(...args);
          stdoutLen += length;

          if (stdoutLen > options.maxBuffer) {
            const truncatedLen = options.maxBuffer - (stdoutLen - length);
            ArrayPrototypePush(_stdout, slice(chunk, 0, truncatedLen));

            ex = new ERR_CHILD_PROCESS_STDIO_MAXBUFFER('stdout');
            kill();
          } else {
            ArrayPrototypePush(_stdout, chunk);
          }
        });
      }

      if (child.stderr) {
        if (encoding)
          child.stderr.setEncoding(encoding);

        child.stderr.on('data', function onChildStderr(chunk) {

          if (options.maxBuffer === Infinity) {
            ArrayPrototypePush(_stderr, chunk);
            return;
          }
          const encoding = child.stderr.readableEncoding;
          const length = encoding ?
            Buffer.byteLength(chunk, encoding) :
            chunk.length;
          stderrLen += length;

          if (stderrLen > options.maxBuffer) {
            const truncatedLen = options.maxBuffer - (stderrLen - length);
            ArrayPrototypePush(_stderr,
                               chunk.slice(0, truncatedLen));

            ex = new ERR_CHILD_PROCESS_STDIO_MAXBUFFER('stderr');
            kill();
          } else {
            ArrayPrototypePush(_stderr, chunk);
          }
        });
      }

      child.addListener('close', exithandler);
      child.addListener('error', errorhandler);

      return child;
    }

    ObjectDefineProperty(execFile, promisify.custom, {
      __proto__: null,
      enumerable: false,
      value: customPromiseExecFunction(execFile),
    });

    function copyProcessEnvToEnv(env, name, optionEnv) {
      if (process.env[name] &&
          (!optionEnv ||
           !ObjectPrototypeHasOwnProperty(optionEnv, name))) {
        env[name] = process.env[name];
      }
    }

    let permissionModelFlagsToCopy;

    function getPermissionModelFlagsToCopy() {
      if (permissionModelFlagsToCopy === undefined) {
        permissionModelFlagsToCopy = [...permission.availableFlags(), '--permission'];
      }
      return permissionModelFlagsToCopy;
    }

    function hasPermissionFlagInEnv(nodeOptions) {

      if (!nodeOptions) return false;
      const tokens = nodeOptions.split(/\s+/);
      return tokens.some((token) =>
        token === '--permission' ||
        token.startsWith('--permission=') ||
        token === '--permission-audit' ||
        token.startsWith('--permission-audit='),
      );
    }

    function copyPermissionModelFlagsToEnv(env, key, args) {

      if (args.includes('--permission') || args.includes('--permission-audit') ||
          hasPermissionFlagInEnv(env[key])) {
        return;
      }

      const flagsToCopy = getPermissionModelFlagsToCopy();
      for (const arg of process.execArgv) {
        for (const flag of flagsToCopy) {
          if (arg.startsWith(flag)) {
            env[key] = `${env[key] ? env[key] + ' ' + arg : arg}`;
          }
        }
      }
    }

    let emittedDEP0190Already = false;
    function normalizeSpawnArguments(file, args, options) {
      validateString(file, 'file');
      validateArgumentNullCheck(file, 'file');

      if (file.length === 0)
        throw new ERR_INVALID_ARG_VALUE('file', file, 'cannot be empty');

      if (ArrayIsArray(args)) {
        args = ArrayPrototypeSlice(args);
      } else if (args == null) {
        args = [];
      } else if (typeof args !== 'object') {
        throw new ERR_INVALID_ARG_TYPE('args', 'object', args);
      } else {
        options = args;
        args = [];
      }

      validateArgumentsNullCheck(args, 'args');

      if (options === undefined)
        options = kEmptyObject;
      else
        validateObject(options, 'options');

      options = { __proto__: null, ...options };
      let cwd = options.cwd;

      if (cwd != null) {
        cwd = getValidatedPath(cwd, 'options.cwd');
      }

      if (options.detached != null) {
        validateBoolean(options.detached, 'options.detached');
      }

      if (options.uid != null) {
        validateInt32(options.uid, 'options.uid');
      }

      if (options.gid != null) {
        validateInt32(options.gid, 'options.gid');
      }

      if (options.shell != null &&
          typeof options.shell !== 'boolean' &&
          typeof options.shell !== 'string') {
        throw new ERR_INVALID_ARG_TYPE('options.shell',
                                       ['boolean', 'string'], options.shell);
      }

      if (options.argv0 != null) {
        validateString(options.argv0, 'options.argv0');
        validateArgumentNullCheck(options.argv0, 'options.argv0');
      }

      if (options.windowsHide != null) {
        validateBoolean(options.windowsHide, 'options.windowsHide');
      }

      let { windowsVerbatimArguments } = options;
      if (windowsVerbatimArguments != null) {
        validateBoolean(windowsVerbatimArguments,
                        'options.windowsVerbatimArguments');
      }

      if (options.shell) {
        validateArgumentNullCheck(options.shell, 'options.shell');
        if (args.length > 0 && !emittedDEP0190Already) {
          process.emitWarning(
            'Passing args to a child process with shell option true can lead to security ' +
            'vulnerabilities, as the arguments are not escaped, only concatenated.',
            'DeprecationWarning',
            'DEP0190');
          emittedDEP0190Already = true;
        }

        const command = args.length > 0 ? `${file} ${ArrayPrototypeJoin(args, ' ')}` : file;

        if (process.platform === 'win32') {
          if (typeof options.shell === 'string')
            file = options.shell;
          else
            file = process.env.comspec || 'cmd.exe';

          if (RegExpPrototypeExec(/^(?:.*\\)?cmd(?:\.exe)?$/i, file) !== null) {
            args = ['/d', '/s', '/c', `"${command}"`];
            windowsVerbatimArguments = true;
          } else {
            args = ['-c', command];
          }
        } else {
          if (typeof options.shell === 'string')
            file = options.shell;
          else if (process.platform === 'android')
            file = '/system/bin/sh';
          else
            file = '/bin/sh';
          args = ['-c', command];
        }
      }

      if (typeof options.argv0 === 'string') {
        ArrayPrototypeUnshift(args, options.argv0);
      } else {
        ArrayPrototypeUnshift(args, file);
      }

      let envPairs;
      if (!options.env && !permission.isEnabled()) {

        envPairs = getEnvPairs();
        if (process.platform === 'win32') {
          envPairs = dedupeWindowsEnvPairs(envPairs);
        }
      } else {

        const env = options.env || { ...process.env };
        envPairs = [];

        copyProcessEnvToEnv(env, 'NODE_V8_COVERAGE', options.env);

        if (isZOS) {

          copyProcessEnvToEnv(env, '_BPXK_AUTOCVT', options.env);
          copyProcessEnvToEnv(env, '_CEE_RUNOPTS', options.env);
          copyProcessEnvToEnv(env, '_TAG_REDIR_ERR', options.env);
          copyProcessEnvToEnv(env, '_TAG_REDIR_IN', options.env);
          copyProcessEnvToEnv(env, '_TAG_REDIR_OUT', options.env);
          copyProcessEnvToEnv(env, 'STEPLIB', options.env);
          copyProcessEnvToEnv(env, 'LIBPATH', options.env);
          copyProcessEnvToEnv(env, '_EDC_SIG_DFLT', options.env);
          copyProcessEnvToEnv(env, '_EDC_SUSV3', options.env);
        }

        if (permission.isEnabled()) {
          copyPermissionModelFlagsToEnv(env, 'NODE_OPTIONS', args);
        }

        let envKeys = [];

        for (const key in env) {
          ArrayPrototypePush(envKeys, key);
        }

        if (process.platform === 'win32') {

          const sawKey = new SafeSet();
          envKeys = ArrayPrototypeFilter(
            ArrayPrototypeSort(envKeys),
            (key) => {
              const uppercaseKey = StringPrototypeToUpperCase(key);
              if (sawKey.has(uppercaseKey)) {
                return false;
              }
              sawKey.add(uppercaseKey);
              return true;
            },
          );
        }

        for (const key of envKeys) {
          const value = env[key];
          if (value !== undefined) {
            validateArgumentNullCheck(key, `options.env['${key}']`);
            validateArgumentNullCheck(value, `options.env['${key}']`);
            ArrayPrototypePush(envPairs, `${key}=${value}`);
          }
        }
      }

      return {

        __proto__: null,
        ...options,
        args,
        cwd,
        detached: !!options.detached,
        envPairs,
        file,
        windowsHide: !!options.windowsHide,
        windowsVerbatimArguments: !!windowsVerbatimArguments,
      };
    }

    function dedupeWindowsEnvPairs(envPairs) {
      const keyed = [];
      for (let i = 0; i < envPairs.length; i++) {
        const pair = envPairs[i];

        const eq = StringPrototypeIndexOf(pair, '=');
        ArrayPrototypePush(keyed, { key: eq === -1 ? pair : StringPrototypeSlice(pair, 0, eq), pair });
      }
      ArrayPrototypeSort(keyed, (a, b) => (a.key < b.key ? -1 : a.key > b.key ? 1 : 0));
      const sawKey = new SafeSet();
      const result = [];
      for (let i = 0; i < keyed.length; i++) {
        const uppercaseKey = StringPrototypeToUpperCase(keyed[i].key);
        if (sawKey.has(uppercaseKey)) continue;
        sawKey.add(uppercaseKey);
        ArrayPrototypePush(result, keyed[i].pair);
      }
      return result;
    }

    function abortChildProcess(child, killSignal, reason) {
      if (!child)
        return;
      try {
        if (child.kill(killSignal)) {
          child.emit('error', new AbortError(undefined, { cause: reason }));
        }
      } catch (err) {
        child.emit('error', err);
      }
    }

    function spawn(file, args, options) {
      options = normalizeSpawnArguments(file, args, options);
      validateTimeout(options.timeout);
      validateAbortSignal(options.signal, 'options.signal');
      const killSignal = sanitizeKillSignal(options.killSignal);
      const child = new ChildProcess();

      debug('spawn', options);
      child.spawn(options);

      if (options.timeout > 0) {
        let timeoutId = setTimeout(() => {
          if (timeoutId) {
            try {
              child.kill(killSignal);
            } catch (err) {
              child.emit('error', err);
            }
            timeoutId = null;
          }
        }, options.timeout);

        child.once('close', () => {
          if (timeoutId) {
            clearTimeout(timeoutId);
            timeoutId = null;
          }
        });
      }

      if (options.signal) {
        const signal = options.signal;
        if (signal.aborted) {
          process.nextTick(onAbortListener);
        } else {
          addAbortListener ??= require('internal/events/abort_listener').addAbortListener;
          const disposable = addAbortListener(signal, onAbortListener);
          child.once('exit', disposable[SymbolDispose]);
        }

        function onAbortListener() {
          abortChildProcess(child, killSignal, options.signal.reason);
        }
      }

      return child;
    }

    function spawnSync(file, args, options) {
      options = {
        __proto__: null,
        maxBuffer: MAX_BUFFER,
        ...normalizeSpawnArguments(file, args, options),
      };

      debug('spawnSync', options);

      validateTimeout(options.timeout);

      validateMaxBuffer(options.maxBuffer);

      options.killSignal = sanitizeKillSignal(options.killSignal);

      options.stdio = getValidStdio(options.stdio || 'pipe', true).stdio;

      if (options.input) {
        const stdin = options.stdio[0] = { ...options.stdio[0] };
        stdin.input = options.input;
      }

      for (let i = 0; i < options.stdio.length; i++) {
        const input = options.stdio[i]?.input;
        if (input != null) {
          const pipe = options.stdio[i] = { ...options.stdio[i] };
          if (isArrayBufferView(input)) {
            pipe.input = input;
          } else if (typeof input === 'string') {
            pipe.input = Buffer.from(input, options.encoding);
          } else {
            throw new ERR_INVALID_ARG_TYPE(`options.stdio[${i}]`,
                                           ['Buffer',
                                            'TypedArray',
                                            'DataView',
                                            'string'],
                                           input);
          }
        }
      }

      return child_process.spawnSync(options);
    }

    function checkExecSyncError(ret, args, cmd) {
      let err;
      if (ret.error) {
        err = ret.error;
        ObjectAssign(err, ret);
      } else if (ret.status !== 0) {
        let msg = 'Command failed: ';
        msg += cmd || ArrayPrototypeJoin(args, ' ');
        if (ret.stderr && ret.stderr.length > 0)
          msg += `\n${ret.stderr.toString()}`;
        err = genericNodeError(msg, ret);
      }
      return err;
    }

    function execFileSync(file, args, options) {
      ({ file, args, options } = normalizeExecFileArgs(file, args, options));

      const inheritStderr = !options.stdio;
      const ret = spawnSync(file, args, options);

      if (inheritStderr && ret.stderr)
        process.stderr.write(ret.stderr);

      const errArgs = [options.argv0 || file];
      ArrayPrototypePushApply(errArgs, args);
      const err = checkExecSyncError(ret, errArgs);

      if (err)
        throw err;

      return ret.stdout;
    }

    function execSync(command, options) {
      const opts = normalizeExecArgs(command, options, null);
      const inheritStderr = !opts.options.stdio;

      const ret = spawnSync(opts.file, opts.options);

      if (inheritStderr && ret.stderr)
        process.stderr.write(ret.stderr);

      const err = checkExecSyncError(ret, undefined, command);

      if (err)
        throw err;

      return ret.stdout;
    }

    function validateArgumentNullCheck(arg, propName) {
      if (typeof arg === 'string' && StringPrototypeIncludes(arg, '\u0000')) {
        throw new ERR_INVALID_ARG_VALUE(propName, arg, 'must be a string without null bytes');
      }
    }

    function validateArgumentsNullCheck(args, propName) {
      for (let i = 0; i < args.length; ++i) {
        validateArgumentNullCheck(args[i], `${propName}[${i}]`);
      }
    }

    function validateTimeout(timeout) {
      if (timeout != null) {
        validateInteger(timeout, 'timeout', 0);
      }
    }

    function validateMaxBuffer(maxBuffer) {
      if (maxBuffer != null) {
        validateNumber(maxBuffer, 'options.maxBuffer', 0);
      }
    }

    function sanitizeKillSignal(killSignal) {
      if (typeof killSignal === 'string' || typeof killSignal === 'number') {
        return convertToValidSignal(killSignal);
      } else if (killSignal != null) {
        throw new ERR_INVALID_ARG_TYPE('options.killSignal',
                                       ['string', 'number'],
                                       killSignal);
      }
    }

    module.exports = {
      _forkChild,
      ChildProcess,
      exec,
      execFile,
      execFileSync,
      execSync,
      fork,
      spawn,
      spawnSync,
    };
  },

  "internal/child_process": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayIsArray,
      ArrayPrototypePush,
      ArrayPrototypeReduce,
      ArrayPrototypeSlice,
      FunctionPrototype,
      FunctionPrototypeCall,
      ObjectSetPrototypeOf,
      ReflectApply,
      StringPrototypeSlice,
      Symbol,
      SymbolDispose,
      Uint8Array,
    } = primordials;

    const {
      ErrnoException,
      codes: {
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_ARG_VALUE,
        ERR_INVALID_HANDLE_TYPE,
        ERR_INVALID_SYNC_FORK_INPUT,
        ERR_IPC_CHANNEL_CLOSED,
        ERR_IPC_DISCONNECTED,
        ERR_IPC_ONE_PIPE,
        ERR_IPC_SYNC_FORK,
        ERR_MISSING_ARGS,
      },
    } = require('internal/errors');
    const {
      validateArray,
      validateObject,
      validateOneOf,
      validateString,
    } = require('internal/validators');
    const EventEmitter = require('events');
    const net = require('net');
    const dgram = require('dgram');
    const inspect = require('internal/util/inspect').inspect;
    const assert = require('internal/assert');

    const { Process, constants: processConstants } = internalBinding('process_wrap');
    const {
      WriteWrap,
      kReadBytesOrError,
      kArrayBufferOffset,
      kLastWriteWasAsync,
      streamBaseState,
    } = internalBinding('stream_wrap');
    const { Pipe, constants: PipeConstants } = internalBinding('pipe_wrap');
    const { TCP } = internalBinding('tcp_wrap');
    const { TTY } = internalBinding('tty_wrap');
    const { UDP } = internalBinding('udp_wrap');
    const SocketList = require('internal/socket_list');
    const {
      kDeserialize,
      kTransfer,
    } = require('internal/worker/js_transferable');
    const { owner_symbol } = require('internal/async_hooks').symbols;
    const { convertToValidSignal } = require('internal/util');
    const { isArrayBufferView } = require('internal/util/types');
    const spawn_sync = internalBinding('spawn_sync');
    const { kStateSymbol } = require('internal/dgram');
    const dc = require('diagnostics_channel');
    const childProcessChannel = dc.channel('child_process');
    const childProcessSpawn = dc.tracingChannel('child_process.spawn');

    const {
      UV_EACCES,
      UV_EAGAIN,
      UV_EINVAL,
      UV_EMFILE,
      UV_ENFILE,
      UV_ENOENT,
      UV_ENOSYS,
      UV_ESRCH,
    } = internalBinding('uv');

    const { SocketListSend, SocketListReceive } = SocketList;

    let freeParser;
    let HTTPParser;

    const MAX_HANDLE_RETRANSMISSIONS = 3;
    const kChannelHandle = Symbol('kChannelHandle');
    const kIsUsedAsStdio = Symbol('kIsUsedAsStdio');
    const kPendingMessages = Symbol('kPendingMessages');

    function closeHandleAfterAck(message, handle, options, callback, target) {
      if (handle && !options.keepOpen) {
        if (target) {

          assert(!target._pendingMessage);
          target._pendingMessage =
              { callback, message, handle, options, retransmissions: 0 };
        } else {
          handle.close();
        }
      }
    }

    const handleConversion = {
      'net.Native': {
        simultaneousAccepts: true,

        send(message, handle, options) {
          return handle;
        },

        got(message, handle, emit) {
          emit(handle);
        },
      },

      'net.Server': {
        simultaneousAccepts: true,

        send(message, server, options) {
          return server._handle;
        },

        got(message, handle, emit) {
          const server = new net.Server();
          server.listen(handle, () => {
            emit(server);
          });
        },
      },

      'net.BoundSocket': {
        simultaneousAccepts: true,

        send(message, boundSocket, options) {

          if (boundSocket.isPipe)
            throw new ERR_INVALID_HANDLE_TYPE();

          return boundSocket[kTransfer]().data.handle;
        },

        postSend: closeHandleAfterAck,

        got(message, handle, emit) {
          const boundSocket = new net._TransferredBoundSocket();
          boundSocket[kDeserialize]({ handle });
          emit(boundSocket);
        },
      },

      'net.Socket': {
        send(message, socket, options) {
          if (!socket._handle)
            return;

          if (socket.server) {

            message.key = socket.server._connectionKey;

            const firstTime = !this[kChannelHandle].sockets.send[message.key];
            const socketList = getSocketList('send', this, message.key);

            if (firstTime) socket.server._setupWorker(socketList);

            if (!options.keepOpen)
              socket.server._connections--;
          }

          const handle = socket._handle;

          if (!options.keepOpen) {
            handle.onread = nop;
            socket._handle = null;
            socket.setTimeout(0);

            if (freeParser === undefined)
              freeParser = require('_http_common').freeParser;
            if (HTTPParser === undefined)
              HTTPParser = require('_http_common').HTTPParser;

            if (socket.parser && socket.parser instanceof HTTPParser) {
              freeParser(socket.parser, null, socket);
              if (socket._httpMessage)
                socket._httpMessage.detachSocket(socket);
            }
          }

          return handle;
        },

        postSend: closeHandleAfterAck,

        got(message, handle, emit) {
          const socket = new net.Socket({
            handle: handle,
            readable: true,
            writable: true,
          });

          if (message.key) {

            const socketList = getSocketList('got', this, message.key);
            socketList.add({
              socket: socket,
            });
          }

          emit(socket);
        },
      },

      'dgram.Native': {
        simultaneousAccepts: false,

        send(message, handle, options) {
          return handle;
        },

        got(message, handle, emit) {
          emit(handle);
        },
      },

      'dgram.Socket': {
        simultaneousAccepts: false,

        send(message, socket, options) {
          message.dgramType = socket.type;

          return socket[kStateSymbol].handle;
        },

        got(message, handle, emit) {
          const socket = new dgram.Socket(message.dgramType);

          socket.bind(handle, () => {
            emit(socket);
          });
        },
      },
    };

    function stdioStringToArray(stdio, channel) {
      const options = [];

      switch (stdio) {
        case 'ignore':
        case 'overlapped':
        case 'pipe': ArrayPrototypePush(options, stdio, stdio, stdio); break;
        case 'inherit': ArrayPrototypePush(options, 0, 1, 2); break;
        default:
          throw new ERR_INVALID_ARG_VALUE('stdio', stdio);
      }

      if (channel) ArrayPrototypePush(options, channel);

      return options;
    }

    function ChildProcess() {
      FunctionPrototypeCall(EventEmitter, this);

      this._closesNeeded = 1;
      this._closesGot = 0;
      this.connected = false;

      this.signalCode = null;
      this.exitCode = null;
      this.killed = false;
      this.spawnfile = null;

      this._handle = new Process();
      this._handle[owner_symbol] = this;

      this._handle.onexit = (exitCode, signalCode) => {
        if (signalCode) {
          this.signalCode = signalCode;
        } else {
          this.exitCode = exitCode;
        }

        if (this.stdin) {
          this.stdin.destroy();
        }

        this._handle.close();
        this._handle = null;

        if (exitCode < 0) {
          const syscall = this.spawnfile ? 'spawn ' + this.spawnfile : 'spawn';
          const err = new ErrnoException(exitCode, syscall);

          if (this.spawnfile)
            err.path = this.spawnfile;

          err.spawnargs = ArrayPrototypeSlice(this.spawnargs, 1);
          this.emit('error', err);
        } else {
          this.emit('exit', this.exitCode, this.signalCode);
        }

        process.nextTick(flushStdio, this);

        maybeClose(this);
      };
      if (childProcessChannel.hasSubscribers) {
        childProcessChannel.publish({
          process: this,
        });
      }
    }
    ObjectSetPrototypeOf(ChildProcess.prototype, EventEmitter.prototype);
    ObjectSetPrototypeOf(ChildProcess, EventEmitter);

    function flushStdio(subprocess) {
      const stdio = subprocess.stdio;

      if (stdio == null) return;

      for (let i = 0; i < stdio.length; i++) {
        const stream = stdio[i];

        if (!stream || !stream.readable || stream[kIsUsedAsStdio]) {
          continue;
        }
        stream.resume();
      }
    }

    function createSocket(pipe, readable) {
      return net.Socket({ handle: pipe, readable });
    }

    function getHandleWrapType(stream) {
      if (stream instanceof Pipe) return 'pipe';
      if (stream instanceof TTY) return 'tty';
      if (stream instanceof TCP) return 'tcp';
      if (stream instanceof UDP) return 'udp';

      return false;
    }

    function closePendingHandle(target) {
      target._pendingMessage.handle.close();
      target._pendingMessage = null;
    }

    ChildProcess.prototype.spawn = function spawn(options) {
      let i = 0;

      validateObject(options, 'options');

      let stdio = options.stdio || 'pipe';

      stdio = getValidStdio(stdio, false);

      const ipc = stdio.ipc;
      const ipcFd = stdio.ipcFd;
      stdio = options.stdio = stdio.stdio;

      validateOneOf(options.serialization, 'options.serialization',
                    [undefined, 'json', 'advanced']);
      const serialization = options.serialization || 'json';

      if (ipc !== undefined) {

        if (options.envPairs === undefined)
          options.envPairs = [];
        else
          validateArray(options.envPairs, 'options.envPairs');

        ArrayPrototypePush(options.envPairs, `NODE_CHANNEL_FD=${ipcFd}`);
        ArrayPrototypePush(options.envPairs,
                           `NODE_CHANNEL_SERIALIZATION_MODE=${serialization}`);
      }

      validateString(options.file, 'options.file');
      this.spawnfile = options.file;

      if (options.args === undefined) {
        this.spawnargs = [];
      } else {
        validateArray(options.args, 'options.args');
        this.spawnargs = options.args;
      }

      if (childProcessSpawn.hasSubscribers) {
        childProcessSpawn.start.publish({ process: this, options });
      }

      let spawnFlags = 0;
      if (options.detached)
        spawnFlags |= processConstants.kProcessFlagDetached;
      if (options.windowsHide)
        spawnFlags |= processConstants.kProcessFlagWindowsHide;
      if (options.windowsVerbatimArguments)
        spawnFlags |= processConstants.kProcessFlagWindowsVerbatimArguments;

      const err = this._handle.spawn(
        options.file,
        options.args,
        options.cwd,
        options.envPairs,
        options.stdio,
        spawnFlags,
        options.uid,
        options.gid,
      );

      if (err === UV_EACCES ||
          err === UV_EAGAIN ||
          err === UV_EMFILE ||
          err === UV_ENFILE ||
          err === UV_ENOENT) {
        if (childProcessSpawn.hasSubscribers) {
          childProcessSpawn.error.publish({
            process: this,
            error: new ErrnoException(err, 'spawn'),
          });
        }

        process.nextTick(onErrorNT, this, err);

        if (err === UV_EMFILE || err === UV_ENFILE)
          return err;
      } else if (err) {

        for (i = 0; i < stdio.length; i++) {
          const stream = stdio[i];
          if (stream.type === 'pipe') {
            stream.handle.close();
          }
        }

        this._handle.close();
        this._handle = null;

        if (childProcessSpawn.hasSubscribers) {
          childProcessSpawn.error.publish({
            process: this,
            error: new ErrnoException(err, 'spawn'),
          });
        }

        throw new ErrnoException(err, 'spawn');
      } else {
        if (childProcessSpawn.hasSubscribers) {
          childProcessSpawn.end.publish({ process: this });
        }

        process.nextTick(onSpawnNT, this);
      }

      this.pid = this._handle.pid;

      for (i = 0; i < stdio.length; i++) {
        const stream = stdio[i];
        if (stream.type === 'ignore') continue;

        if (stream.ipc) {
          this._closesNeeded++;
          continue;
        }

        if (stream.type === 'wrap') {
          stream.handle.reading = false;
          stream.handle.readStop();
          stream._stdio.pause();
          stream._stdio.readableFlowing = false;
          stream._stdio._readableState.reading = false;
          stream._stdio[kIsUsedAsStdio] = true;
          continue;
        }

        if (stream.handle) {
          stream.socket = createSocket(this.pid !== 0 ?
            stream.handle : null, i > 0);

          if (i > 0 && this.pid !== 0) {
            this._closesNeeded++;
            stream.socket.on('close', () => {
              maybeClose(this);
            });
          }
        }
      }

      this.stdin = stdio.length >= 1 && stdio[0].socket !== undefined ?
        stdio[0].socket : null;
      this.stdout = stdio.length >= 2 && stdio[1].socket !== undefined ?
        stdio[1].socket : null;
      this.stderr = stdio.length >= 3 && stdio[2].socket !== undefined ?
        stdio[2].socket : null;

      this.stdio = [];

      for (i = 0; i < stdio.length; i++)
        ArrayPrototypePush(this.stdio,
                           stdio[i].socket === undefined ? null : stdio[i].socket);

      if (ipc !== undefined) setupChannel(this, ipc, serialization);

      return err;
    };

    function onErrorNT(self, err) {
      self._handle.onexit(err);
    }

    function onSpawnNT(self) {
      self.emit('spawn');
    }

    ChildProcess.prototype.kill = function kill(sig) {

      const signal = sig === 0 ? sig :
        convertToValidSignal(sig === undefined ? 'SIGTERM' : sig);

      if (this._handle) {
        const err = this._handle.kill(signal);
        if (err === 0) {

          this.killed = true;
          return true;
        }
        if (err === UV_ESRCH) {

        } else if (err === UV_EINVAL || err === UV_ENOSYS) {

          throw new ErrnoException(err, 'kill');
        } else {

          this.emit('error', new ErrnoException(err, 'kill'));
        }
      }

      return false;
    };

    ChildProcess.prototype[SymbolDispose] = function() {
      if (!this.killed) {
        this.kill();
      }
    };

    ChildProcess.prototype.ref = function ref() {
      if (this._handle) this._handle.ref();
    };

    ChildProcess.prototype.unref = function unref() {
      if (this._handle) this._handle.unref();
    };

    class Control extends EventEmitter {
      #channel = null;
      #refs = 0;
      #refExplicitlySet = false;

      constructor(channel) {
        super();
        this.#channel = channel;
        this[kPendingMessages] = [];
      }

      refCounted() {
        if (++this.#refs === 1 && !this.#refExplicitlySet) {
          this.#channel.ref();
        }
      }

      unrefCounted() {
        if (--this.#refs === 0 && !this.#refExplicitlySet) {
          this.#channel.unref();
        }
      }

      ref() {
        this.#refExplicitlySet = true;
        this.#channel.ref();
      }

      unref() {
        this.#refExplicitlySet = true;
        this.#channel.unref();
      }

      get fd() {
        return this.#channel ? this.#channel.fd : undefined;
      }
    }

    let serialization;
    function setupChannel(target, channel, serializationMode) {
      const control = new Control(channel);
      target.channel = control;
      target[kChannelHandle] = channel;

      target._handleQueue = null;
      target._pendingMessage = null;

      if (serialization === undefined)
        serialization = require('internal/child_process/serialization');
      const {
        initMessageChannel,
        parseChannelMessages,
        writeChannelMessage,
      } = serialization[serializationMode];

      let pendingHandle = null;
      initMessageChannel(channel);
      channel.pendingHandle = null;
      channel.onread = function(arrayBuffer) {
        const recvHandle = channel.pendingHandle;
        channel.pendingHandle = null;
        if (arrayBuffer) {
          const nread = streamBaseState[kReadBytesOrError];
          const offset = streamBaseState[kArrayBufferOffset];
          const pool = new Uint8Array(arrayBuffer, offset, nread);
          if (recvHandle)
            pendingHandle = recvHandle;

          for (const message of parseChannelMessages(channel, pool)) {

            if (isInternal(message)) {
              if (message.cmd === 'NODE_HANDLE') {
                handleMessage(message, pendingHandle, true);
                pendingHandle = null;
              } else {
                handleMessage(message, undefined, true);
              }
            } else {
              handleMessage(message, undefined, false);
            }
          }
        } else {
          this.buffering = false;
          target.disconnect();
          channel.onread = nop;
          channel.close();
          target.channel = null;
          maybeClose(target);
        }
      };

      channel.sockets = { got: {}, send: {} };

      target.on('internalMessage', function(message, handle) {

        if (message.cmd === 'NODE_HANDLE_ACK' ||
            message.cmd === 'NODE_HANDLE_NACK') {

          if (target._pendingMessage) {
            if (message.cmd === 'NODE_HANDLE_ACK') {
              closePendingHandle(target);
            } else if (target._pendingMessage.retransmissions++ ===
                       MAX_HANDLE_RETRANSMISSIONS) {
              closePendingHandle(target);
              process.emitWarning('Handle did not reach the receiving process ' +
                                  'correctly', 'SentHandleNotReceivedWarning');
            }
          }

          assert(ArrayIsArray(target._handleQueue));
          const queue = target._handleQueue;
          target._handleQueue = null;

          if (target._pendingMessage) {
            target._send(target._pendingMessage.message,
                         target._pendingMessage.handle,
                         target._pendingMessage.options,
                         target._pendingMessage.callback);
          }

          for (let i = 0; i < queue.length; i++) {
            const args = queue[i];
            target._send(args.message, args.handle, args.options, args.callback);
          }

          if (!target.connected && target.channel && !target._handleQueue)
            target._disconnect();

          return;
        }

        if (message.cmd !== 'NODE_HANDLE') return;

        if (!handle)
          return target._send({ cmd: 'NODE_HANDLE_NACK' }, null, true);

        target._send({ cmd: 'NODE_HANDLE_ACK' }, null, true);

        const obj = handleConversion[message.type];

        if (process.platform === 'win32') {
          handle.setSimultaneousAccepts(false);
        }

        obj.got.call(this, message, handle, (handle) => {
          handleMessage(message.msg, handle, isInternal(message.msg));
        });
      });

      target.on('newListener', function() {

        process.nextTick(() => {
          if (!target.channel || !target.listenerCount('message'))
            return;

          const messages = target.channel[kPendingMessages];
          const { length } = messages;
          if (!length) return;

          for (let i = 0; i < length; i++) {
            ReflectApply(target.emit, target, messages[i]);
          }

          target.channel[kPendingMessages] = [];
        });
      });

      target.send = function(message, handle, options, callback) {
        if (typeof handle === 'function') {
          callback = handle;
          handle = undefined;
          options = undefined;
        } else if (typeof options === 'function') {
          callback = options;
          options = undefined;
        } else if (options !== undefined) {
          validateObject(options, 'options');
        }

        options = { swallowErrors: false, ...options };

        if (this.connected) {
          return this._send(message, handle, options, callback);
        }
        const ex = new ERR_IPC_CHANNEL_CLOSED();
        if (typeof callback === 'function') {
          process.nextTick(callback, ex);
        } else {
          process.nextTick(() => this.emit('error', ex));
        }
        return false;
      };

      target._send = function(message, handle, options, callback) {
        assert(this.connected || this.channel);

        if (message === undefined)
          throw new ERR_MISSING_ARGS('message');

        if (typeof message !== 'string' &&
            typeof message !== 'object' &&
            typeof message !== 'number' &&
            typeof message !== 'boolean') {
          throw new ERR_INVALID_ARG_TYPE(
            'message', ['string', 'object', 'number', 'boolean'], message);
        }

        if (typeof options === 'boolean') {
          options = { swallowErrors: options };
        }

        let obj;

        if (handle) {

          message = {
            cmd: 'NODE_HANDLE',
            type: null,
            msg: message,
          };

          if (handle instanceof net.Socket) {
            message.type = 'net.Socket';
          } else if (handle instanceof net.Server) {
            message.type = 'net.Server';
          } else if (handle instanceof net.BoundSocket) {
            message.type = 'net.BoundSocket';
          } else if (handle instanceof TCP || handle instanceof Pipe) {
            message.type = 'net.Native';
          } else if (handle instanceof dgram.Socket) {
            message.type = 'dgram.Socket';
          } else if (handle instanceof UDP) {
            message.type = 'dgram.Native';
          } else {
            throw new ERR_INVALID_HANDLE_TYPE();
          }

          if (this._handleQueue) {
            ArrayPrototypePush(this._handleQueue, {
              callback: callback,
              handle: handle,
              options: options,
              message: message.msg,
            });
            return this._handleQueue.length === 1;
          }

          obj = handleConversion[message.type];

          handle = FunctionPrototypeCall(handleConversion[message.type].send, target, message, handle, options);

          if (!handle)
            message = message.msg;

          if (obj.simultaneousAccepts && process.platform === 'win32') {
            handle.setSimultaneousAccepts(true);
          }
        } else if (this._handleQueue &&
                   !(message && (message.cmd === 'NODE_HANDLE_ACK' ||
                                 message.cmd === 'NODE_HANDLE_NACK'))) {

          ArrayPrototypePush(this._handleQueue, {
            callback: callback,
            handle: null,
            options: options,
            message: message,
          });
          return this._handleQueue.length === 1;
        }

        const req = new WriteWrap();

        const err = writeChannelMessage(channel, req, message, handle);
        const wasAsyncWrite = streamBaseState[kLastWriteWasAsync];

        if (err === 0) {
          if (handle) {
            this._handleQueue ||= [];
            if (obj?.postSend)
              obj.postSend(message, handle, options, callback, target);
          }

          if (wasAsyncWrite) {
            req.oncomplete = () => {
              control.unrefCounted();
              if (typeof callback === 'function')
                callback(null);
            };
            control.refCounted();
          } else if (typeof callback === 'function') {
            process.nextTick(callback, null);
          }
        } else {

          if (obj?.postSend)
            obj.postSend(message, handle, options, callback);

          if (!options.swallowErrors) {
            const ex = new ErrnoException(err, 'write');
            if (typeof callback === 'function') {
              process.nextTick(callback, ex);
            } else {
              process.nextTick(() => this.emit('error', ex));
            }
          }
        }

        return channel.writeQueueSize < (65536 * 2);
      };

      target.connected = true;

      target.disconnect = function() {
        if (!this.connected) {
          this.emit('error', new ERR_IPC_DISCONNECTED());
          return;
        }

        this.connected = false;

        if (!this._handleQueue)
          this._disconnect();
      };

      target._disconnect = function() {
        assert(this.channel);

        this.channel = null;
        this[kChannelHandle] = null;

        if (this._pendingMessage)
          closePendingHandle(this);

        let fired = false;
        function finish() {
          if (fired) return;
          fired = true;

          channel.close();
          target.emit('disconnect');
        }

        if (channel.buffering) {
          this.once('message', finish);
          this.once('internalMessage', finish);

          return;
        }

        process.nextTick(finish);
      };

      function emit(event, message, handle) {
        if ('internalMessage' === event || target.listenerCount('message')) {
          target.emit(event, message, handle);
          return;
        }

        ArrayPrototypePush(
          target.channel[kPendingMessages],
          [event, message, handle],
        );
      }

      function handleMessage(message, handle, internal) {
        if (!target.channel)
          return;

        const eventName = (internal ? 'internalMessage' : 'message');

        process.nextTick(emit, eventName, message, handle);
      }

      channel.readStart();
      return control;
    }

    const INTERNAL_PREFIX = 'NODE_';
    function isInternal(message) {
      return (message !== null &&
              typeof message === 'object' &&
              typeof message.cmd === 'string' &&
              message.cmd.length > INTERNAL_PREFIX.length &&
              StringPrototypeSlice(message.cmd, 0, INTERNAL_PREFIX.length) ===
                INTERNAL_PREFIX);
    }

    const nop = FunctionPrototype;

    function getValidStdio(stdio, sync) {
      let ipc;
      let ipcFd;

      if (typeof stdio === 'string') {
        stdio = stdioStringToArray(stdio);
      } else if (!ArrayIsArray(stdio)) {
        throw new ERR_INVALID_ARG_VALUE('stdio', stdio);
      }

      while (stdio.length < 3) ArrayPrototypePush(stdio, undefined);

      stdio = ArrayPrototypeReduce(stdio, (acc, stdio, i) => {
        function cleanup() {
          for (let i = 0; i < acc.length; i++) {
            if ((acc[i].type === 'pipe' || acc[i].type === 'ipc') && acc[i].handle)
              acc[i].handle.close();
          }
        }

        stdio ??= i < 3 ? 'pipe' : 'ignore';

        if (stdio === 'ignore') {
          ArrayPrototypePush(acc, { type: 'ignore' });
        } else if (stdio === 'pipe' || stdio === 'overlapped' ||
                   (typeof stdio === 'number' && stdio < 0)) {
          const a = {
            type: stdio === 'overlapped' ? 'overlapped' : 'pipe',
            readable: i === 0,
            writable: i !== 0,
          };

          if (!sync)
            a.handle = new Pipe(PipeConstants.SOCKET);

          ArrayPrototypePush(acc, a);
        } else if (stdio === 'ipc') {
          if (sync || ipc !== undefined) {

            cleanup();
            if (!sync)
              throw new ERR_IPC_ONE_PIPE();
            else
              throw new ERR_IPC_SYNC_FORK();
          }

          ipc = new Pipe(PipeConstants.IPC);
          ipcFd = i;

          ArrayPrototypePush(acc, {
            type: 'pipe',
            handle: ipc,
            ipc: true,
          });
        } else if (stdio === 'inherit') {
          ArrayPrototypePush(acc, {
            type: 'inherit',
            fd: i,
          });
        } else if (typeof stdio === 'number' || typeof stdio.fd === 'number') {
          ArrayPrototypePush(acc, {
            type: 'fd',
            fd: typeof stdio === 'number' ? stdio : stdio.fd,
          });
        } else if (getHandleWrapType(stdio) || getHandleWrapType(stdio.handle) ||
                   getHandleWrapType(stdio._handle)) {
          const handle = getHandleWrapType(stdio) ?
            stdio :
            getHandleWrapType(stdio.handle) ? stdio.handle : stdio._handle;

          ArrayPrototypePush(acc, {
            type: 'wrap',
            wrapType: getHandleWrapType(handle),
            handle: handle,
            _stdio: stdio,
          });
        } else if (isArrayBufferView(stdio) || typeof stdio === 'string') {
          if (!sync) {
            cleanup();
            throw new ERR_INVALID_SYNC_FORK_INPUT(inspect(stdio));
          }
        } else {

          cleanup();
          throw new ERR_INVALID_ARG_VALUE('stdio', stdio);
        }

        return acc;
      }, []);

      return { stdio, ipc, ipcFd };
    }

    function getSocketList(type, worker, key) {
      const sockets = worker[kChannelHandle].sockets[type];
      let socketList = sockets[key];
      if (!socketList) {
        const Construct = type === 'send' ? SocketListSend : SocketListReceive;
        socketList = sockets[key] = new Construct(worker, key);
      }
      return socketList;
    }

    function maybeClose(subprocess) {
      subprocess._closesGot++;

      if (subprocess._closesGot === subprocess._closesNeeded) {
        subprocess.emit('close', subprocess.exitCode, subprocess.signalCode);
      }
    }

    function spawnSync(options) {
      const result = spawn_sync.spawn(options);

      if (result.output && options.encoding && options.encoding !== 'buffer') {
        for (let i = 0; i < result.output.length; i++) {
          if (!result.output[i])
            continue;
          result.output[i] = result.output[i].toString(options.encoding);
        }
      }

      result.stdout = result.output?.[1];
      result.stderr = result.output?.[2];

      if (result.error) {
        result.error = new ErrnoException(result.error, 'spawnSync ' + options.file);
        result.error.path = options.file;
        result.error.spawnargs = ArrayPrototypeSlice(options.args, 1);
      }

      return result;
    }

    module.exports = {
      ChildProcess,
      kChannelHandle,
      setupChannel,
      getValidStdio,
      stdioStringToArray,
      spawnSync,
    };
  },

  "internal/child_process/serialization": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypePush,
      JSONParse,
      JSONStringify,
      StringPrototypeSplit,
      Symbol,
      TypedArrayPrototypeSubarray,
    } = primordials;
    const { Buffer } = require('buffer');
    const { StringDecoder } = require('string_decoder');
    const { serialize, deserialize } = internalBinding('ipc_serdes');
    const { streamBaseState, kLastWriteWasAsync } = internalBinding('stream_wrap');

    const kMessageBuffer = Symbol('kMessageBuffer');
    const kMessageBufferSize = Symbol('kMessageBufferSize');
    const kJSONBuffer = Symbol('kJSONBuffer');
    const kStringDecoder = Symbol('kStringDecoder');

    const advanced = {
      initMessageChannel(channel) {
        channel[kMessageBuffer] = [];
        channel[kMessageBufferSize] = 0;
        channel.buffering = false;
      },

      *parseChannelMessages(channel, readData) {
        if (readData.length === 0) return;

        if (channel[kMessageBufferSize] && channel[kMessageBuffer][0].length < 4) {

          channel[kMessageBuffer][0] = Buffer.concat([channel[kMessageBuffer][0], readData]);
        } else {
          ArrayPrototypePush(channel[kMessageBuffer], readData);
        }
        channel[kMessageBufferSize] += readData.length;

        let messageBufferHead = channel[kMessageBuffer][0];
        while (messageBufferHead.length >= 4) {

          const fullMessageSize = ((
            messageBufferHead[0] << 24 |
            messageBufferHead[1] << 16 |
            messageBufferHead[2] << 8 |
            messageBufferHead[3]
          ) >>> 0) + 4;

          if (channel[kMessageBufferSize] < fullMessageSize) break;

          const concatenatedBuffer = channel[kMessageBuffer].length === 1 ?
            channel[kMessageBuffer][0] :
            Buffer.concat(
              channel[kMessageBuffer],
              channel[kMessageBufferSize],
            );

          const serializedMessage =
            TypedArrayPrototypeSubarray(concatenatedBuffer, 4, fullMessageSize);

          messageBufferHead = TypedArrayPrototypeSubarray(concatenatedBuffer, fullMessageSize);
          channel[kMessageBufferSize] = messageBufferHead.length;
          channel[kMessageBuffer] =
            channel[kMessageBufferSize] !== 0 ? [messageBufferHead] : [];

          yield deserialize(serializedMessage);
        }

        channel.buffering = channel[kMessageBufferSize] > 0;
      },

      writeChannelMessage(channel, req, message, handle) {

        const serializedMessage = serialize(message, Buffer);

        const result = channel.writeBuffer(req, serializedMessage, handle);

        if (streamBaseState[kLastWriteWasAsync])
          req.buffer = serializedMessage;

        return result;
      },
    };

    const json = {
      initMessageChannel(channel) {
        channel[kJSONBuffer] = '';
        channel[kStringDecoder] = undefined;
      },

      *parseChannelMessages(channel, readData) {
        if (readData.length === 0) return;

        if (channel[kStringDecoder] === undefined)
          channel[kStringDecoder] = new StringDecoder('utf8');
        const chunks =
          StringPrototypeSplit(channel[kStringDecoder].write(readData), '\n');
        const numCompleteChunks = chunks.length - 1;

        const incompleteChunk = chunks[numCompleteChunks];
        if (numCompleteChunks === 0) {
          channel[kJSONBuffer] += incompleteChunk;
        } else {
          chunks[0] = channel[kJSONBuffer] + chunks[0];
          for (let i = 0; i < numCompleteChunks; i++)
            yield JSONParse(chunks[i]);
          channel[kJSONBuffer] = incompleteChunk;
        }
        channel.buffering = channel[kJSONBuffer].length !== 0;
      },

      writeChannelMessage(channel, req, message, handle) {
        const string = JSONStringify(message) + '\n';
        return channel.writeUtf8String(req, string, handle);
      },
    };

    module.exports = { advanced, json };
  },

  "internal/socket_list": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const { ERR_CHILD_CLOSED_BEFORE_REPLY } = require('internal/errors').codes;

    const EventEmitter = require('events');

    class SocketListSend extends EventEmitter {
      constructor(child, key) {
        super();
        this.key = key;
        this.child = child;
        child.once('exit', () => this.emit('exit', this));
      }

      _request(msg, cmd, swallowErrors, callback) {
        const self = this;

        if (!this.child.connected) return onclose();
        this.child._send(msg, undefined, swallowErrors);

        function onclose() {
          self.child.removeListener('internalMessage', onreply);
          callback(new ERR_CHILD_CLOSED_BEFORE_REPLY());
        }

        function onreply(msg) {
          if (!(msg.cmd === cmd && msg.key === self.key)) return;
          self.child.removeListener('disconnect', onclose);
          self.child.removeListener('internalMessage', onreply);

          callback(null, msg);
        }

        this.child.once('disconnect', onclose);
        this.child.on('internalMessage', onreply);
      }

      close(callback) {
        this._request({
          cmd: 'NODE_SOCKET_NOTIFY_CLOSE',
          key: this.key,
        }, 'NODE_SOCKET_ALL_CLOSED', true, callback);
      }

      getConnections(callback) {
        this._request({
          cmd: 'NODE_SOCKET_GET_COUNT',
          key: this.key,
        }, 'NODE_SOCKET_COUNT', false, (err, msg) => {
          if (err) return callback(err);
          callback(null, msg.count);
        });
      }
    }

    class SocketListReceive extends EventEmitter {
      constructor(child, key) {
        super();

        this.connections = 0;
        this.key = key;
        this.child = child;

        function onempty(self) {
          if (!self.child.connected) return;

          self.child._send({
            cmd: 'NODE_SOCKET_ALL_CLOSED',
            key: self.key,
          }, undefined, true);
        }

        this.child.on('internalMessage', (msg) => {
          if (msg.key !== this.key) return;

          if (msg.cmd === 'NODE_SOCKET_NOTIFY_CLOSE') {

            if (this.connections === 0) return onempty(this);

            this.once('empty', onempty);
          } else if (msg.cmd === 'NODE_SOCKET_GET_COUNT') {
            if (!this.child.connected) return;
            this.child._send({
              cmd: 'NODE_SOCKET_COUNT',
              key: this.key,
              count: this.connections,
            });
          }
        });
      }

      add(obj) {
        this.connections++;

        obj.socket.once('close', () => {
          this.connections--;

          if (this.connections === 0) this.emit('empty', this);
        });
      }
    }

    module.exports = { SocketListSend, SocketListReceive };
  },
}, {
  "_http_common": () => ({ freeParser() {}, HTTPParser: class HTTPParser {} }),
  "internal/process/permission": () => ({ isEnabled: () => false, has: () => true }),
});

module.exports = load("child_process");

const { _forkChild } = module.exports;
