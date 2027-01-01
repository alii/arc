"use strict";

// node's lib/vm.js and the files that only it uses

const internal = require("spark:internal");
const contextify = require("spark:contextify");

Object.assign(internal.internalBinding("contextify"), contextify);

const load = internal.port(require, {
  "vm": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeForEach,
      ObjectFreeze,
      ObjectPrototype,
      PromiseReject,
      ReflectApply,
      Symbol,
    } = primordials;

    const {
      ContextifyScript,
      makeContext,
      constants,
      measureMemory: _measureMemory,
    } = internalBinding('contextify');
    const {
      ERR_CONTEXT_NOT_INITIALIZED,
      ERR_INVALID_ARG_TYPE,
    } = require('internal/errors').codes;
    const {
      validateArray,
      validateBoolean,
      validateBuffer,
      validateInt32,
      validateOneOf,
      validateObject,
      validateString,
      validateStringArray,
      validateUint32,
      kValidateObjectAllowArray,
      kValidateObjectAllowNullable,
    } = require('internal/validators');
    const {
      emitExperimentalWarning,
      kEmptyObject,
      kVmBreakFirstLineSymbol,
    } = require('internal/util');
    const {
      getHostDefinedOptionId,
      internalCompileFunction,
      isContext: _isContext,
      registerImportModuleDynamically,
    } = require('internal/vm');
    const {
      vm_dynamic_import_main_context_default,
      vm_context_no_contextify,
    } = internalBinding('symbols');
    const kParsingContext = Symbol('script parsing context');

    function isContext(object) {
      validateObject(object, 'object', kValidateObjectAllowArray);

      return _isContext(object);
    }

    class Script extends ContextifyScript {
      constructor(code, options = kEmptyObject) {
        code = `${code}`;
        if (typeof options === 'string') {
          options = { filename: options };
        } else {
          validateObject(options, 'options');
        }

        const {
          filename = 'evalmachine.<anonymous>',
          lineOffset = 0,
          columnOffset = 0,
          cachedData,
          produceCachedData = false,
          importModuleDynamically,
          [kParsingContext]: parsingContext,
        } = options;

        validateString(filename, 'options.filename');
        validateInt32(lineOffset, 'options.lineOffset');
        validateInt32(columnOffset, 'options.columnOffset');
        if (cachedData !== undefined) {
          validateBuffer(cachedData, 'options.cachedData');
        }
        validateBoolean(produceCachedData, 'options.produceCachedData');

        const hostDefinedOptionId =
            getHostDefinedOptionId(importModuleDynamically, filename);

        try {
          super(code,
                filename,
                lineOffset,
                columnOffset,
                cachedData,
                produceCachedData,
                parsingContext,
                hostDefinedOptionId);
        } catch (e) {
          throw e;
        }

        registerImportModuleDynamically(this, importModuleDynamically);
      }

      runInThisContext(options) {
        const { breakOnSigint, args } = getRunInContextArgs(null, options);
        if (breakOnSigint && process.listenerCount('SIGINT') > 0) {
          return sigintHandlersWrap(super.runInContext, this, args);
        }
        return ReflectApply(super.runInContext, this, args);
      }

      runInContext(contextifiedObject, options) {
        validateContext(contextifiedObject);
        const { breakOnSigint, args } = getRunInContextArgs(
          contextifiedObject,
          options,
        );
        if (breakOnSigint && process.listenerCount('SIGINT') > 0) {
          return sigintHandlersWrap(super.runInContext, this, args);
        }
        return ReflectApply(super.runInContext, this, args);
      }

      runInNewContext(contextObject, options) {
        const context = createContext(contextObject, getContextOptions(options));
        return this.runInContext(context, options);
      }
    }

    function validateContext(contextifiedObject) {
      if (!isContext(contextifiedObject)) {
        throw new ERR_INVALID_ARG_TYPE('contextifiedObject', 'vm.Context',
                                       contextifiedObject);
      }
    }

    function getRunInContextArgs(contextifiedObject, options = kEmptyObject) {
      validateObject(options, 'options');

      let timeout = options.timeout;
      if (timeout === undefined) {
        timeout = -1;
      } else {
        validateUint32(timeout, 'options.timeout', true);
      }

      const {
        displayErrors = true,
        breakOnSigint = false,
        [kVmBreakFirstLineSymbol]: breakFirstLine = false,
      } = options;

      validateBoolean(displayErrors, 'options.displayErrors');
      validateBoolean(breakOnSigint, 'options.breakOnSigint');

      return {
        breakOnSigint,
        args: [
          contextifiedObject,
          timeout,
          displayErrors,
          breakOnSigint,
          breakFirstLine,
        ],
      };
    }

    function getContextOptions(options) {
      if (!options)
        return {};
      const contextOptions = {
        name: options.contextName,
        origin: options.contextOrigin,
        codeGeneration: undefined,
        microtaskMode: options.microtaskMode,
      };
      if (contextOptions.name !== undefined)
        validateString(contextOptions.name, 'options.contextName');
      if (contextOptions.origin !== undefined)
        validateString(contextOptions.origin, 'options.contextOrigin');
      if (options.contextCodeGeneration !== undefined) {
        validateObject(options.contextCodeGeneration,
                       'options.contextCodeGeneration');
        const { strings, wasm } = options.contextCodeGeneration;
        if (strings !== undefined)
          validateBoolean(strings, 'options.contextCodeGeneration.strings');
        if (wasm !== undefined)
          validateBoolean(wasm, 'options.contextCodeGeneration.wasm');
        contextOptions.codeGeneration = { strings, wasm };
      }
      if (options.microtaskMode !== undefined)
        validateString(options.microtaskMode, 'options.microtaskMode');
      return contextOptions;
    }

    let defaultContextNameIndex = 1;
    function createContext(contextObject = { __proto__: ObjectPrototype }, options = kEmptyObject) {
      if (contextObject !== vm_context_no_contextify && isContext(contextObject)) {
        return contextObject;
      }

      validateObject(options, 'options');

      const {
        name = `VM Context ${defaultContextNameIndex++}`,
        origin,
        codeGeneration,
        microtaskMode,
        importModuleDynamically,
      } = options;

      validateString(name, 'options.name');
      if (origin !== undefined)
        validateString(origin, 'options.origin');
      if (codeGeneration !== undefined)
        validateObject(codeGeneration, 'options.codeGeneration');

      let strings = true;
      let wasm = true;
      if (codeGeneration !== undefined) {
        ({ strings = true, wasm = true } = codeGeneration);
        validateBoolean(strings, 'options.codeGeneration.strings');
        validateBoolean(wasm, 'options.codeGeneration.wasm');
      }

      validateOneOf(microtaskMode,
                    'options.microtaskMode',
                    ['afterEvaluate', undefined]);
      const microtaskQueue = (microtaskMode === 'afterEvaluate');

      const hostDefinedOptionId =
        getHostDefinedOptionId(importModuleDynamically, name);

      const result = makeContext(contextObject, name, origin, strings, wasm, microtaskQueue, hostDefinedOptionId);

      registerImportModuleDynamically(result, importModuleDynamically);
      return result;
    }

    function createScript(code, options) {
      return new Script(code, options);
    }

    function sigintHandlersWrap(fn, thisArg, argsArray) {
      const sigintListeners = process.rawListeners('SIGINT');

      process.removeAllListeners('SIGINT');

      try {
        return ReflectApply(fn, thisArg, argsArray);
      } finally {

        ArrayPrototypeForEach(sigintListeners, (listener) => {
          process.addListener('SIGINT', listener);
        });
      }
    }

    function runInContext(code, contextifiedObject, options) {
      validateContext(contextifiedObject);
      if (typeof options === 'string') {
        options = {
          filename: options,
          [kParsingContext]: contextifiedObject,
        };
      } else {
        options = { ...options, [kParsingContext]: contextifiedObject };
      }
      return createScript(code, options)
        .runInContext(contextifiedObject, options);
    }

    function runInNewContext(code, contextObject, options) {
      if (typeof options === 'string') {
        options = { filename: options };
      }
      contextObject = createContext(contextObject, getContextOptions(options));
      options = { ...options, [kParsingContext]: contextObject };
      return createScript(code, options).runInNewContext(contextObject, options);
    }

    function runInThisContext(code, options) {
      if (typeof options === 'string') {
        options = { filename: options };
      }
      return createScript(code, options).runInThisContext(options);
    }

    function compileFunction(code, params, options = kEmptyObject) {
      validateString(code, 'code');
      validateObject(options, 'options');
      if (params !== undefined) {
        validateStringArray(params, 'params');
      }
      const {
        filename = '',
        columnOffset = 0,
        lineOffset = 0,
        cachedData = undefined,
        produceCachedData = false,
        parsingContext = undefined,
        contextExtensions = [],
        importModuleDynamically,
      } = options;

      validateString(filename, 'options.filename');
      validateInt32(columnOffset, 'options.columnOffset');
      validateInt32(lineOffset, 'options.lineOffset');
      if (cachedData !== undefined)
        validateBuffer(cachedData, 'options.cachedData');
      validateBoolean(produceCachedData, 'options.produceCachedData');
      if (parsingContext !== undefined) {
        if (
          typeof parsingContext !== 'object' ||
          parsingContext === null ||
          !isContext(parsingContext)
        ) {
          throw new ERR_INVALID_ARG_TYPE(
            'options.parsingContext',
            'Context',
            parsingContext,
          );
        }
      }
      validateArray(contextExtensions, 'options.contextExtensions');
      ArrayPrototypeForEach(contextExtensions, (extension, i) => {
        const name = `options.contextExtensions[${i}]`;
        validateObject(extension, name, kValidateObjectAllowNullable);
      });

      const hostDefinedOptionId =
          getHostDefinedOptionId(importModuleDynamically, filename);

      return internalCompileFunction(
        code, filename, lineOffset, columnOffset,
        cachedData, produceCachedData, parsingContext, contextExtensions,
        params, hostDefinedOptionId, importModuleDynamically,
      ).function;
    }

    const measureMemoryModes = {
      summary: constants.measureMemory.mode.SUMMARY,
      detailed: constants.measureMemory.mode.DETAILED,
    };

    const measureMemoryExecutions = {
      default: constants.measureMemory.execution.DEFAULT,
      eager: constants.measureMemory.execution.EAGER,
    };

    function measureMemory(options = kEmptyObject) {
      emitExperimentalWarning('vm.measureMemory');
      validateObject(options, 'options');
      const { mode = 'summary', execution = 'default' } = options;
      validateOneOf(mode, 'options.mode', ['summary', 'detailed']);
      validateOneOf(execution, 'options.execution', ['default', 'eager']);
      const result = _measureMemory(measureMemoryModes[mode],
                                    measureMemoryExecutions[execution]);
      if (result === undefined) {
        return PromiseReject(new ERR_CONTEXT_NOT_INITIALIZED());
      }
      return result;
    }

    const vmConstants = {
      __proto__: null,
      USE_MAIN_CONTEXT_DEFAULT_LOADER: vm_dynamic_import_main_context_default,
      DONT_CONTEXTIFY: vm_context_no_contextify,
    };

    ObjectFreeze(vmConstants);

    module.exports = {
      Script,
      createContext,
      createScript,
      runInContext,
      runInNewContext,
      runInThisContext,
      isContext,
      compileFunction,
      measureMemory,
      constants: vmConstants,
    };
  },

  "internal/vm": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      FunctionPrototypeCall,
      Symbol,
    } = primordials;

    const {
      ContextifyScript,
      compileFunction,
    } = internalBinding('contextify');
    const {
      runInContext,
    } = ContextifyScript.prototype;
    const {
      vm_dynamic_import_default_internal,
      vm_dynamic_import_main_context_default,
      vm_dynamic_import_no_callback,
      vm_dynamic_import_missing_flag,
    } = internalBinding('symbols');
    const {
      validateFunction,
    } = require('internal/validators');

    const {
      getOptionValue,
    } = require('internal/options');

    function isContext(object) {
      return internalBinding('contextify').isContext(object);
    }

    function getHostDefinedOptionId(importModuleDynamically, hint) {
      if (importModuleDynamically === vm_dynamic_import_main_context_default ||
          importModuleDynamically === vm_dynamic_import_default_internal) {
        return importModuleDynamically;
      }

      if (importModuleDynamically !== undefined) {

        validateFunction(importModuleDynamically,
                         'options.importModuleDynamically');
      }
      if (importModuleDynamically === undefined) {

        return vm_dynamic_import_no_callback;
      }

      if (!getOptionValue('--experimental-vm-modules')) {
        return vm_dynamic_import_missing_flag;
      }

      return Symbol(hint);
    }

    function registerImportModuleDynamically(referrer, importModuleDynamically) {

      if (importModuleDynamically === undefined ||
          importModuleDynamically === vm_dynamic_import_main_context_default ||
          importModuleDynamically === vm_dynamic_import_default_internal) {
        return;
      }
      const { importModuleDynamicallyWrap } = require('internal/vm/module');
      const { registerModule } = require('internal/modules/esm/utils');
      registerModule(referrer, {
        __proto__: null,
        importModuleDynamically:
          importModuleDynamicallyWrap(importModuleDynamically),
      });
    }

    function internalCompileFunction(
      code, filename, lineOffset, columnOffset,
      cachedData, produceCachedData, parsingContext, contextExtensions,
      params, hostDefinedOptionId, importModuleDynamically) {
      const result = compileFunction(
        code,
        filename,
        lineOffset,
        columnOffset,
        cachedData,
        produceCachedData,
        parsingContext,
        contextExtensions,
        params,
        hostDefinedOptionId,
      );

      if (produceCachedData) {
        result.function.cachedDataProduced = result.cachedDataProduced;
      }

      if (result.cachedData) {
        result.function.cachedData = result.cachedData;
      }

      if (typeof result.cachedDataRejected === 'boolean') {
        result.function.cachedDataRejected = result.cachedDataRejected;
      }

      registerImportModuleDynamically(result.function, importModuleDynamically);

      return result;
    }

    function makeContextifyScript(code,
                                  filename,
                                  lineOffset,
                                  columnOffset,
                                  cachedData,
                                  produceCachedData,
                                  parsingContext,
                                  hostDefinedOptionId,
                                  importModuleDynamically) {
      let script;

      try {
        script = new ContextifyScript(code,
                                      filename,
                                      lineOffset,
                                      columnOffset,
                                      cachedData,
                                      produceCachedData,
                                      parsingContext,
                                      hostDefinedOptionId);
      } catch (e) {
        throw e;
      }

      registerImportModuleDynamically(script, importModuleDynamically);
      return script;
    }

    function runScriptInThisContext(script, displayErrors, breakOnFirstLine) {
      return FunctionPrototypeCall(
        runInContext,
        script,
        null,
        -1,
        displayErrors,
        false,
        breakOnFirstLine,
      );
    }

    module.exports = {
      getHostDefinedOptionId,
      internalCompileFunction,
      isContext,
      makeContextifyScript,
      registerImportModuleDynamically,
      runScriptInThisContext,
    };
  },

  "internal/vm/module": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      Array,
      ArrayIsArray,
      ArrayPrototypeForEach,
      ArrayPrototypeIndexOf,
      ArrayPrototypeMap,
      ArrayPrototypeSome,
      FunctionPrototypeCall,
      ObjectDefineProperty,
      ObjectFreeze,
      ObjectGetPrototypeOf,
      ObjectPrototypeHasOwnProperty,
      ObjectSetPrototypeOf,
      PromisePrototypeThen,
      PromiseReject,
      PromiseResolve,
      SafePromiseAllReturnArrayLike,
      Symbol,
      SymbolToStringTag,
      TypeError,
    } = primordials;

    const assert = require('internal/assert');
    const {
      isModuleNamespaceObject,
    } = require('internal/util/types');
    const {
      customInspectSymbol,
      emitExperimentalWarning,
      getConstructorOf,
      kEmptyObject,
    } = require('internal/util');
    const {
      ERR_INVALID_ARG_TYPE,
      ERR_INVALID_ARG_VALUE,
      ERR_VM_MODULE_ALREADY_LINKED,
      ERR_VM_MODULE_DIFFERENT_CONTEXT,
      ERR_VM_MODULE_CANNOT_CREATE_CACHED_DATA,
      ERR_VM_MODULE_LINK_FAILURE,
      ERR_MODULE_LINK_MISMATCH,
      ERR_VM_MODULE_NOT_MODULE,
      ERR_VM_MODULE_STATUS,
    } = require('internal/errors').codes;
    const {
      validateBoolean,
      validateBuffer,
      validateFunction,
      validateInt32,
      validateObject,
      validateUint32,
      validateString,
      validateThisInternalField,
      validateArray,
    } = require('internal/validators');

    const binding = internalBinding('module_wrap');
    const {
      ModuleWrap,
      kUninstantiated,
      kInstantiating,
      kInstantiated,
      kEvaluating,
      kEvaluated,
      kErrored,
      kSourcePhase,
      kEvaluationPhase,
    } = binding;

    const STATUS_MAP = {
      __proto__: null,
      [kUninstantiated]: 'unlinked',
      [kInstantiating]: 'linking',
      [kInstantiated]: 'linked',
      [kEvaluating]: 'evaluating',
      [kEvaluated]: 'evaluated',
      [kErrored]: 'errored',
    };

    const PHASE_MAP = {
      __proto__: null,
      [kSourcePhase]: 'source',
      [kEvaluationPhase]: 'evaluation',
    };

    let globalModuleId = 0;
    const defaultModuleName = 'vm:module';

    const kWrap = Symbol('kWrap');
    const kContext = Symbol('kContext');
    const kPerContextModuleId = Symbol('kPerContextModuleId');
    const kLink = Symbol('kLink');

    const { isContext } = require('internal/vm');

    function isModule(object) {
      if (typeof object !== 'object' || object === null || !ObjectPrototypeHasOwnProperty(object, kWrap)) {
        return false;
      }
      return true;
    }

    function phaseEnumToPhaseName(phase) {
      const phaseName = PHASE_MAP[phase];
      assert(phaseName !== undefined, `Invalid phase value: ${phase}`);
      return phaseName;
    }

    class Module {
      constructor(options) {
        emitExperimentalWarning('VM Modules');

        if (new.target === Module) {

          throw new TypeError('Module is not a constructor');
        }

        const {
          context,
          sourceText,
          syntheticExportNames,
          syntheticEvaluationSteps,
        } = options;

        if (context !== undefined) {
          validateObject(context, 'context');
          if (!isContext(context)) {
            throw new ERR_INVALID_ARG_TYPE('options.context', 'vm.Context',
                                           context);
          }
        }

        let { identifier } = options;
        if (identifier !== undefined) {
          validateString(identifier, 'options.identifier');
        } else if (context === undefined) {
          identifier = `${defaultModuleName}(${globalModuleId++})`;
        } else if (context[kPerContextModuleId] !== undefined) {
          const curId = context[kPerContextModuleId];
          identifier = `${defaultModuleName}(${curId})`;
          context[kPerContextModuleId] += 1;
        } else {
          identifier = `${defaultModuleName}(0)`;
          ObjectDefineProperty(context, kPerContextModuleId, {
            __proto__: null,
            value: 1,
            writable: true,
            enumerable: false,
            configurable: true,
          });
        }

        if (sourceText !== undefined) {
          this[kWrap] = new ModuleWrap(identifier, context, sourceText,
                                       options.lineOffset, options.columnOffset,
                                       options.cachedData);
        } else {
          assert(syntheticEvaluationSteps);
          this[kWrap] = new ModuleWrap(identifier, context,
                                       syntheticExportNames,
                                       syntheticEvaluationSteps);
        }

        this[kContext] = context;
      }

      get identifier() {
        validateThisInternalField(this, kWrap, 'Module');
        return this[kWrap].url;
      }

      get context() {
        validateThisInternalField(this, kWrap, 'Module');
        return this[kContext];
      }

      get namespace() {
        validateThisInternalField(this, kWrap, 'Module');
        if (this[kWrap].getStatus() < kInstantiated) {
          throw new ERR_VM_MODULE_STATUS('must not be unlinked or linking');
        }
        return this[kWrap].getNamespace();
      }

      get status() {
        validateThisInternalField(this, kWrap, 'Module');
        return STATUS_MAP[this[kWrap].getStatus()];
      }

      get error() {
        validateThisInternalField(this, kWrap, 'Module');
        if (this[kWrap].getStatus() !== kErrored) {
          throw new ERR_VM_MODULE_STATUS('must be errored');
        }
        return this[kWrap].getError();
      }

      async link(linker) {
        validateThisInternalField(this, kWrap, 'Module');
        validateFunction(linker, 'linker');
        if (this.status === 'linked') {
          throw new ERR_VM_MODULE_ALREADY_LINKED();
        }
        if (this.status !== 'unlinked') {
          throw new ERR_VM_MODULE_STATUS('must be unlinked');
        }
        await this[kLink](linker);
        this[kWrap].instantiate();
      }

      evaluate(options = kEmptyObject) {
        try {
          validateThisInternalField(this, kWrap, 'Module');
          validateObject(options, 'options');

          let timeout = options.timeout;
          if (timeout === undefined) {
            timeout = -1;
          } else {
            validateUint32(timeout, 'options.timeout', true);
          }
          const { breakOnSigint = false } = options;
          validateBoolean(breakOnSigint, 'options.breakOnSigint');
          const status = this[kWrap].getStatus();
          if (status !== kInstantiated &&
              status !== kEvaluated &&
              status !== kErrored) {
            throw new ERR_VM_MODULE_STATUS(
              'must be one of linked, evaluated, or errored',
            );
          }
          return this[kWrap].evaluate(timeout, breakOnSigint);
        } catch (e) {
          return PromiseReject(e);
        }
      }

      [customInspectSymbol](depth, options) {
        validateThisInternalField(this, kWrap, 'Module');
        if (typeof depth === 'number' && depth < 0)
          return this;

        const constructor = getConstructorOf(this) || Module;
        const o = { __proto__: { constructor } };
        o.status = this.status;
        o.identifier = this.identifier;
        o.context = this.context;

        ObjectSetPrototypeOf(o, ObjectGetPrototypeOf(this));
        ObjectDefineProperty(o, SymbolToStringTag, {
          __proto__: null,
          value: constructor.name,
          configurable: true,
        });

        const { inspect } = require('internal/util/inspect');
        return inspect(o, { ...options, customInspect: false });
      }
    }

    const kNoError = Symbol('kNoError');

    class SourceTextModule extends Module {
      #error = kNoError;
      #statusOverride;

      #moduleRequests;
      #dependencySpecifiers;

      constructor(sourceText, options = kEmptyObject) {
        validateString(sourceText, 'sourceText');
        validateObject(options, 'options');

        const {
          lineOffset = 0,
          columnOffset = 0,
          initializeImportMeta,
          importModuleDynamically,
          context,
          identifier,
          cachedData,
        } = options;

        validateInt32(lineOffset, 'options.lineOffset');
        validateInt32(columnOffset, 'options.columnOffset');

        if (initializeImportMeta !== undefined) {
          validateFunction(initializeImportMeta, 'options.initializeImportMeta');
        }

        if (importModuleDynamically !== undefined) {
          validateFunction(importModuleDynamically, 'options.importModuleDynamically');
        }

        if (cachedData !== undefined) {
          validateBuffer(cachedData, 'options.cachedData');
        }

        super({
          sourceText,
          context,
          identifier,
          lineOffset,
          columnOffset,
          cachedData,
          initializeImportMeta,
          importModuleDynamically,
        });

        const registry = {
          __proto__: null,
          initializeImportMeta: options.initializeImportMeta,
          importModuleDynamically: options.importModuleDynamically ?
            importModuleDynamicallyWrap(options.importModuleDynamically) :
            undefined,
        };

        registry.callbackReferrer = this;
        const { registerModule } = require('internal/modules/esm/utils');
        registerModule(this[kWrap], registry);

        this.#moduleRequests = ObjectFreeze(ArrayPrototypeMap(this[kWrap].getModuleRequests(), (request) => {
          return ObjectFreeze({
            __proto__: null,
            specifier: request.specifier,
            attributes: request.attributes,
            phase: phaseEnumToPhaseName(request.phase),
          });
        }));
      }

      async [kLink](linker) {
        this.#statusOverride = 'linking';

        const modulePromises = Array(this.#moduleRequests.length);

        for (let idx = 0; idx < this.#moduleRequests.length; idx++) {
          const { specifier, attributes } = this.#moduleRequests[idx];

          const linkerResult = linker(specifier, this, {
            attributes,
            assert: attributes,
          });
          const modulePromise = PromisePrototypeThen(
            PromiseResolve(linkerResult), async (module) => {
              if (!isModule(module)) {
                throw new ERR_VM_MODULE_NOT_MODULE();
              }
              if (module.context !== this.context) {
                throw new ERR_VM_MODULE_DIFFERENT_CONTEXT();
              }
              if (module.status === 'errored') {
                throw new ERR_VM_MODULE_LINK_FAILURE(`request for '${specifier}' resolved to an errored module`, module.error);
              }
              if (module.status === 'unlinked') {
                await module[kLink](linker);
              }
              return module[kWrap];
            });
          modulePromises[idx] = modulePromise;
        }

        try {
          const modules = await SafePromiseAllReturnArrayLike(modulePromises);
          this[kWrap].link(modules);
        } catch (e) {
          this.#error = e;
          throw e;
        } finally {
          this.#statusOverride = undefined;
        }
      }

      linkRequests(modules) {
        validateThisInternalField(this, kWrap, 'SourceTextModule');
        if (this.status !== 'unlinked') {
          throw new ERR_VM_MODULE_STATUS('must be unlinked');
        }
        validateArray(modules, 'modules');
        if (modules.length !== this.#moduleRequests.length) {
          throw new ERR_MODULE_LINK_MISMATCH(
            `Expected ${this.#moduleRequests.length} modules, got ${modules.length}`,
          );
        }
        const moduleWraps = ArrayPrototypeMap(modules, (module) => {
          if (!isModule(module)) {
            throw new ERR_VM_MODULE_NOT_MODULE();
          }
          if (module.context !== this.context) {
            throw new ERR_VM_MODULE_DIFFERENT_CONTEXT();
          }
          return module[kWrap];
        });
        this[kWrap].link(moduleWraps);
      }

      instantiate() {
        validateThisInternalField(this, kWrap, 'SourceTextModule');
        if (this.status !== 'unlinked') {
          throw new ERR_VM_MODULE_STATUS('must be unlinked');
        }
        this[kWrap].instantiate();
      }

      get dependencySpecifiers() {
        this.#dependencySpecifiers ??= ObjectFreeze(
          ArrayPrototypeMap(this.#moduleRequests, (request) => request.specifier));
        return this.#dependencySpecifiers;
      }

      get moduleRequests() {
        return this.#moduleRequests;
      }

      get status() {
        if (this.#error !== kNoError) {
          return 'errored';
        }
        if (this.#statusOverride) {
          return this.#statusOverride;
        }
        return super.status;
      }

      get error() {
        if (this.#error !== kNoError) {
          return this.#error;
        }
        return super.error;
      }

      hasAsyncGraph() {
        validateThisInternalField(this, kWrap, 'SourceTextModule');
        if (this[kWrap].getStatus() < kInstantiated) {
          throw new ERR_VM_MODULE_STATUS('must be instantiated');
        }
        return this[kWrap].hasAsyncGraph;
      }

      hasTopLevelAwait() {
        validateThisInternalField(this, kWrap, 'SourceTextModule');
        return this[kWrap].hasTopLevelAwait;
      }

      createCachedData() {
        const { status } = this;
        if (status === 'evaluating' ||
            status === 'evaluated' ||
            status === 'errored') {
          throw new ERR_VM_MODULE_CANNOT_CREATE_CACHED_DATA();
        }
        return this[kWrap].createCachedData();
      }
    }

    class SyntheticModule extends Module {
      constructor(exportNames, evaluateCallback, options = kEmptyObject) {
        if (!ArrayIsArray(exportNames) ||
          ArrayPrototypeSome(exportNames, (e) => typeof e !== 'string')) {
          throw new ERR_INVALID_ARG_TYPE('exportNames',
                                         'Array of unique strings',
                                         exportNames);
        } else {
          ArrayPrototypeForEach(exportNames, (name, i) => {
            if (ArrayPrototypeIndexOf(exportNames, name, i + 1) !== -1) {
              throw new ERR_INVALID_ARG_VALUE(`exportNames.${name}`,
                                              name,
                                              'is duplicated');
            }
          });
        }
        validateFunction(evaluateCallback, 'evaluateCallback');

        validateObject(options, 'options');

        const { context, identifier } = options;

        super({
          syntheticExportNames: exportNames,
          syntheticEvaluationSteps: evaluateCallback,
          context,
          identifier,
        });

        this[kWrap].instantiate();
      }

      link() {
        validateThisInternalField(this, kWrap, 'SyntheticModule');

      }

      setExport(name, value) {
        validateThisInternalField(this, kWrap, 'SyntheticModule');
        validateString(name, 'name');
        if (this[kWrap].getStatus() < kInstantiated) {
          throw new ERR_VM_MODULE_STATUS('must be linked');
        }
        this[kWrap].setExport(name, value);
      }
    }

    function importModuleDynamicallyWrap(importModuleDynamically) {
      const importModuleDynamicallyWrapper = async (specifier, referrer, attributes, phase) => {
        const phaseName = phaseEnumToPhaseName(phase);
        const m = await FunctionPrototypeCall(importModuleDynamically, this, specifier, referrer, attributes, phaseName);
        if (isModuleNamespaceObject(m)) {
          if (phase === kSourcePhase) throw new ERR_VM_MODULE_NOT_MODULE();
          return m;
        }
        if (!isModule(m)) {
          throw new ERR_VM_MODULE_NOT_MODULE();
        }
        if (m.status === 'errored') {
          throw m.error;
        }
        if (phase === kSourcePhase)
          return m[kWrap].getModuleSourceObject();
        return m.namespace;
      };
      return importModuleDynamicallyWrapper;
    }

    module.exports = {
      Module,
      SourceTextModule,
      SyntheticModule,
      importModuleDynamicallyWrap,
    };
  },
}, {
  "internal/modules/esm/utils": internal.within(require, "node:module"),
});

// this only has vm.Module when that was asked for
const { getOptionValue } = internal.load("internal/options");
if (getOptionValue("--experimental-vm-modules")) {
  const { Module, SourceTextModule, SyntheticModule } = load("internal/vm/module");
  Object.assign(load("vm"), { Module, SourceTextModule, SyntheticModule });
}

module.exports = load("vm");
