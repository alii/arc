"use strict";

// the `WebAssembly` object. What its objects hold is the runtime's: each has an item
// that stands for the module, memory and so on, and here are only its properties and
// the checks of what programs pass. The messages are those of V8

const internal = require("spark:internal");
const { primordials } = internal;
const { codes } = internal.load("internal/errors");
const { isArrayBuffer, isNativeError: isError, isSharedArrayBuffer } = internal.internalBinding("types");
const {
  ArrayBufferIsView,
  ArrayIsArray,
  ArrayPrototypeFilter,
  ArrayPrototypeIncludes,
  ArrayPrototypeMap,
  ArrayPrototypePush,
  BigInt,
  Error,
  ErrorCaptureStackTrace,
  JSONStringify,
  Number,
  NumberIsFinite,
  ObjectDefineProperties,
  ObjectDefineProperty,
  ObjectFreeze,
  ObjectGetOwnPropertyDescriptor,
  ObjectGetOwnPropertyDescriptors,
  ObjectKeys,
  ObjectSetPrototypeOf,
  Promise,
  PromisePrototypeThen,
  PromiseResolve,
  RangeError,
  SafeArrayIterator,
  SafeWeakMap,
  SafeWeakSet,
  StringFromCharCode,
  StringFromCodePoint,
  StringPrototypeCharCodeAt,
  StringPrototypeCodePointAt,
  StringPrototypeSlice,
  StringPrototypeSubstring,
  SymbolIterator,
  SymbolToStringTag,
  TypeError,
  TypedArrayPrototypeSet,
  Uint8Array,
} = primordials;

// the item of each object, and the object of each item. So both are there as long as
// either is
const items = new SafeWeakMap();
const objects = new SafeWeakMap();
// and the class that each object is of, which its item doesn't say
const kinds = new SafeWeakMap();

function hold(object, kind, item) {
  kinds.set(object, kind);
  items.set(object, item);
  objects.set(item, object);
  // it can't be cloned
  internal.transferable.markTransferMode(object);
  return object;
}

const isObject = (value) =>
  (typeof value === "object" && value !== null) || typeof value === "function";

// --- how V8 describes the properties of it all

const constant = (value) => ({
  __proto__: null, value, writable: true, enumerable: false, configurable: true,
});

// the method of an object literal, as those can't be called with new
const method = (holder, name = ObjectKeys(holder)[0]) => ({
  __proto__: null, value: holder[name], writable: true, enumerable: true, configurable: true,
});

function prototype(made, members) {
  ObjectDefineProperties(made.prototype, ObjectGetOwnPropertyDescriptors(members));
}

function finished(made, length) {
  ObjectDefineProperty(made, "prototype", { __proto__: null, writable: false });
  ObjectDefineProperty(made, "length", { __proto__: null, value: length, configurable: true });
  ObjectDefineProperty(made.prototype, SymbolToStringTag, {
    __proto__: null, value: `WebAssembly.${made.name}`, configurable: true,
  });
  return made;
}

const nameOf = (kind) => kind.name;

// --- errors

function errorClass(name) {
  function made(message, options) {
    const error = new Error(message, options);
    ObjectSetPrototypeOf(error, (new.target ?? made).prototype);
    return error;
  }
  ObjectSetPrototypeOf(made, Error);
  ObjectDefineProperties(made, {
    name: { __proto__: null, value: name, configurable: true },
    length: { __proto__: null, value: 1, configurable: true },
    prototype: {
      __proto__: null,
      value: { __proto__: Error.prototype },
      writable: false,
    },
  });
  for (const [key, value] of [["constructor", made], ["name", name], ["message", ""]])
    hidden(made.prototype, key, value);
  return made;
}

function hidden(object, key, value) {
  ObjectDefineProperty(object, key, {
    __proto__: null, value, writable: true, enumerable: false, configurable: true,
  });
}

const CompileError = errorClass("CompileError");
const LinkError = errorClass("LinkError");
const RuntimeError = errorClass("RuntimeError");
const SuspendError = errorClass("SuspendError");

const traps = {
  __proto__: null,
  unreachable: "unreachable",
  memory_out_of_bounds: "memory access out of bounds",
  divide_by_zero: "divide by zero",
  divide_unrepresentable: "divide result unrepresentable",
  remainder_by_zero: "remainder by zero",
  float_unrepresentable: "float unrepresentable in integer range",
  table_out_of_bounds: "table index is out of bounds",
  elements_out_of_bounds: "element segment out of bounds",
  data_out_of_bounds: "data segment out of bounds",
  array_out_of_bounds: "array element access out of bounds",
  array_too_large: "requested new array is too large",
  signature_mismatch: "function signature mismatch",
  null_reference: "dereferencing a null pointer",
  rethrow_null: "rethrowing null value",
  illegal_cast: "illegal cast",
};

// how many calls through WebAssembly.promising are running
let promising = 0;
// what makes an instance, for the errors of that
let making;

// no code can catch the error of a trap, also when js throws it again
const final = new SafeWeakSet();

function isFinal(thrown) {
  if (!isObject(thrown)) return false;
  return final.has(thrown) ||
    (isError(thrown) && thrown.name === "RangeError" && thrown.message === tooDeep);
}

const tooDeep = "Maximum call stack size exceeded";

function trapped(name) {
  if (name === "stack_overflow") return new RangeError(tooDeep);
  if (name === "cannot_suspend") {
    const why = promising > 0 ? "JS frames" : "without WebAssembly.promising";
    return new SuspendError(`trying to suspend ${why}`);
  }
  if (name[0] === "@") return new RuntimeError(`${making}: ${StringPrototypeSlice(name, 1)}`);
  return new RuntimeError(traps[name] ?? name);
}

function errorOf(name) {
  const error = trapped(name);
  if (name !== "cannot_suspend") final.add(error);
  return error;
}

// --- the functions of instances

const functions = new SafeWeakMap();

// an arrow function has no prototype, and can't be called with new
function makeFunction(item, name, length) {
  return described((...args) => native.call(hooks, item, ...new SafeArrayIterator(args)), item, name, length);
}

function described(made, item, name, length) {
  ObjectDefineProperties(made, {
    length: { __proto__: null, value: length, configurable: true },
    name: { __proto__: null, value: name, configurable: true },
  });
  functions.set(made, item);
  return made;
}

// what the runtime asks about values
const { 0: hooks, 1: jsTagItem } = native.start(
  makeFunction,
  (value) => (isObject(value) ? functions.get(value) : undefined),
  (item) => hold(ObjectSetPrototypeOf({}, Exception.prototype), Exception, item),
  (thrown) => (isOne(Exception, thrown) ? items.get(thrown) : isFinal(thrown)),
  errorOf,
);

// --- checks

const isOne = (kind, value) => isObject(value) && kinds.get(value) === kind;

function own(what, kind, object) {
  if (isOne(kind, object)) return items.get(object);
  throw new TypeError(`${what}: Receiver is not a WebAssembly.${nameOf(kind)}`);
}

// the argument that has to be one
function given(what, kind, value, words) {
  if (isOne(kind, value)) return items.get(value);
  throw new TypeError(`${what}: Argument 0 must be a WebAssembly${words}`);
}

function needsNew(name, target) {
  if (target === undefined)
    throw new TypeError(`WebAssembly.${name}(): WebAssembly.${name} must be invoked with 'new'`);
}

function bytesOf(what, source) {
  let bytes;
  if (ArrayBufferIsView(source)) {
    if (!isShared(source.buffer))
      bytes = new Uint8Array(source.buffer, source.byteOffset, source.byteLength);
  } else if (isArrayBuffer(source)) {
    bytes = new Uint8Array(source);
  }
  if (bytes === undefined)
    throw new TypeError(`${what}: Argument 0 must be a buffer source`);
  return bytes;
}

const isShared = (buffer) => isSharedArrayBuffer(buffer);

const longest = 4294967295;

// a whole number from 0 up
function count(what, value) {
  const number = +value;
  if (!NumberIsFinite(number))
    throw new TypeError(`${what} must be convertible to a valid number`);
  if (number <= -1) throw new TypeError(`${what} must be non-negative`);
  if (number > longest) throw new TypeError(`${what} must be in the unsigned long range`);
  return number < 0 ? 0 : number - (number % 1);
}

// the same, but a bigint for what has 64 bits
function address(what, value, is64) {
  if (!is64) return count(what, value);
  const number = typeof value === "bigint" ? value : BigInt(value);
  if (number < 0n) throw new TypeError(`${what} must be non-negative`);
  if (number >= 18446744073709551616n)
    throw new TypeError(`${what} must be in the unsigned long long range`);
  return number > 9007199254740991n ? Infinity : Number(number);
}

function limit(what, descriptor, name, low, high, is64) {
  const value = descriptor[name];
  if (value === undefined) return undefined;
  const number = address(`${what}: Property '${name}'`, value, is64);
  const words = `${what}: Property '${name}': value ${value}`;
  if (number < low) throw new RangeError(`${words} is below the lower bound ${low}`);
  if (number > high) throw new RangeError(`${words} is above the upper bound ${high}`);
  return number;
}

function initialOf(what, descriptor, most, is64) {
  const initial = limit(what, descriptor, "initial", 0, most, is64);
  if (initial === undefined) throw new TypeError(`${what}: Property 'initial' is required`);
  return initial;
}

function is64Of(what, descriptor) {
  const type = descriptor.address;
  if (type === undefined) return false;
  const name = `${type}`;
  if (name !== "i32" && name !== "i64")
    throw new TypeError(`${what}: Unknown address type '${name}'; pass 'i32' or 'i64'`);
  return name === "i64";
}

// what there is for a reference where none is given
const nothing = (type) => (type === "externref" ? undefined : null);

// the value that a table or global of this type gets, if one was given. Programs can't
// hold references to exceptions, not even null
function valueOr(type, isGiven, value, what) {
  if (!isGiven) return nothing(type);
  if (type === "exnref" && value === null)
    throw new TypeError(`${what}: invalid type (ref null exn)`);
  return value;
}

// --- modules

// importing a module with `import source` gives one of these
function AbstractModuleSource() {
  throw new TypeError("Abstract class AbstractModuleSource not directly constructable");
}
ObjectDefineProperty(AbstractModuleSource, "prototype", { __proto__: null, writable: false });
ObjectDefineProperty(AbstractModuleSource.prototype, SymbolToStringTag, {
  __proto__: null,
  get: ObjectGetOwnPropertyDescriptor(
    {
      get [SymbolToStringTag]() {
        return isOne(Module, this) ? "WebAssembly.Module" : undefined;
      },
    },
    SymbolToStringTag,
  ).get,
  configurable: true,
});

// what a module gets without asking the program: its item, which imports those are,
// and their values
const provided = new SafeWeakMap();

function Module(source, _options) {
  needsNew("Module", new.target);
  moduleOf("WebAssembly.Module()", source, arguments[1], this);
}

function moduleOf(what, source, options, object) {
  const bytes = bytesOf(what, source);
  const asked = askedFor(options);
  const item = native.compile(hooks, bytes);
  const problem = typeof item === "string" ? item : provide(item, asked, object);
  if (problem !== undefined) throw new CompileError(`${what}: ${problem}`);
  return hold(object, Module, item);
}

const newModule = (what, source, options) =>
  moduleOf(what, source, options, ObjectSetPrototypeOf({}, Module.prototype));

// which builtins the module's imports can be, and the module name that stands for
// strings
function askedFor(options) {
  if (!isObject(options)) return undefined;
  const { builtins, importedStringConstants: constants } = options;
  let hasStrings = false;
  if (isObject(builtins)) {
    const { length } = builtins;
    for (let i = 0; i < length; i++) if (builtins[i] === "js-string") hasStrings = true;
  }
  const named = typeof constants === "string" ? constants : undefined;
  return hasStrings || named !== undefined ? { hasStrings, constants: named } : undefined;
}

function provide(item, asked, object) {
  if (asked === undefined) return undefined;
  const values = [];
  const imports = native.imports(item);
  for (let i = 0; i < imports.length; i++) {
    const { 0: module, 1: name, 2: kind, 3: type, 4: isMutable, 5: offset } = imports[i];
    let value;
    if (asked.constants !== undefined && module === asked.constants) {
      if (kind !== "global" || type !== "externref" || isMutable)
        return `String constant import #${i} "${name}" must be an immutable global subtyping externref @+${offset}`;
      value = name;
    } else if (asked.hasStrings && module === "wasm:js-string" && name in strings) {
      if (kind !== "function" || type !== strings[name].type)
        return `Imported builtin function "${module}" "${name}" has incorrect signature @+${offset}`;
      value = strings[name].call;
    }
    values[i] = value;
  }
  provided.set(object, values);
  return undefined;
}

const importKinds = ({ 0: module, 1: name, 2: kind }) => ({ module, name, kind });

ObjectDefineProperties(Module, {
  imports: method({
    imports(module) {
      const item = given("WebAssembly.Module.imports()", Module, module, ".Module");
      const values = provided.get(module);
      const asked = ArrayPrototypeFilter(native.imports(item), (_, i) => values?.[i] === undefined);
      return ArrayPrototypeMap(asked, importKinds);
    },
  }),
  exports: method({
    exports(module) {
      const flat = native.exports(
        given("WebAssembly.Module.exports()", Module, module, ".Module"),
      );
      const exports = [];
      for (let i = 0; i < flat.length; i += 2)
        ArrayPrototypePush(exports, { name: flat[i], kind: flat[i + 1] });
      return exports;
    },
  }),
  customSections: method({
    customSections(module, name) {
      const what = "WebAssembly.Module.customSections()";
      const item = given(what, Module, module, ".Module");
      if (name === undefined) throw new TypeError(`${what}: Argument 1 is required`);
      return native.customs(item, `${name}`);
    },
  }),
});
ObjectSetPrototypeOf(Module, AbstractModuleSource);
ObjectSetPrototypeOf(Module.prototype, AbstractModuleSource.prototype);

// the imports that `builtins: ["js-string"]` is for

function string(value) {
  if (typeof value !== "string") throw errorOf("illegal_cast");
  return value;
}

function codeUnit(text, at, read) {
  const unit = read(string(text), at >>> 0);
  if (unit === undefined || unit !== unit) throw errorOf("string offset out of bounds");
  return unit;
}

const orNull = (value) => (value === null ? null : string(value));

const strings = {
  __proto__: null,
  cast: { type: "externref->(ref extern)", call: string },
  test: { type: "externref->i32", call: (value) => (typeof value === "string" ? 1 : 0) },
  fromCharCode: { type: "i32->(ref extern)", call: (unit) => StringFromCharCode(unit) },
  fromCodePoint: {
    type: "i32->(ref extern)",
    call(point) {
      point >>>= 0;
      if (point > 0x10ffff) throw errorOf(`Invalid code point ${point}`);
      return StringFromCodePoint(point);
    },
  },
  fromCharCodeArray: {
    type: "(ref null chars),i32,i32->(ref extern)",
    call: (array, start, end) => native.arrayText(hooks, array, start >>> 0, end >>> 0),
  },
  intoCharCodeArray: {
    type: "externref,(ref null chars),i32->i32",
    call: (text, array, start) =>
      native.textToArray(hooks, array, start >>> 0, string(text)),
  },
  charCodeAt: {
    type: "externref,i32->i32",
    call: (text, at) => codeUnit(text, at, StringPrototypeCharCodeAt),
  },
  codePointAt: {
    type: "externref,i32->i32",
    call: (text, at) => codeUnit(text, at, StringPrototypeCodePointAt),
  },
  length: { type: "externref->i32", call: (text) => string(text).length },
  concat: {
    type: "externref,externref->(ref extern)",
    call: (one, other) => string(one) + string(other),
  },
  substring: {
    type: "externref,i32,i32->(ref extern)",
    call(text, start, end) {
      string(text);
      start >>>= 0;
      end >>>= 0;
      return start > end ? "" : StringPrototypeSubstring(text, start, end);
    },
  },
  equals: {
    type: "externref,externref->i32",
    call: (one, other) => (orNull(one) === orNull(other) ? 1 : 0),
  },
  compare: {
    type: "externref,externref->i32",
    call(one, other) {
      string(one);
      string(other);
      if (one === other) return 0;
      return one < other ? -1 : 1;
    },
  },
};

// --- instances

const namespaces = new SafeWeakMap();

function Instance(module, _imports) {
  needsNew("Instance", new.target);
  const what = "WebAssembly.Instance()";
  given(what, Module, module, ".Module");
  const imports = arguments[1];
  if (imports !== undefined && !isObject(imports))
    throw new TypeError(`${what}: Argument 1 must be an object`);
  instanceOf(what, module, imports, this);
}

function instanceOf(what, module, imports, object) {
  const item = items.get(module);
  const values = provided.get(module);
  const wanted = native.imports(item);
  const args = [];
  for (let i = 0; i < wanted.length; i++) {
    const value = values?.[i];
    if (value !== undefined) {
      ArrayPrototypePush(args, value, false);
      continue;
    }
    if (imports === undefined)
      throw new TypeError(`${what}: Imports argument must be present and must be an object`);
    importOne(what, args, imports, i, wanted[i]);
  }
  making = what;
  const made = native.instantiate(hooks, item, ...new SafeArrayIterator(args));
  if (ArrayIsArray(made)) {
    const { 0: index, 1: message } = made;
    throw new LinkError(
      index === undefined
        ? `${what}: ${message}`
        : `${what}: ${importName(index, wanted[index])}: ${message}`,
    );
  }
  hold(object, Instance, made);
  namespaces.set(object, exportsOf(made));
  return object;
}

const importName = (index, { 0: module, 1: name }) =>
  `Import #${index} ${JSONStringify(module)} ${JSONStringify(name)}`;

function importOne(what, args, imports, index, wanted) {
  const { 0: module, 1: name, 2: kind, 4: isMutable } = wanted;
  const object = imports[module];
  if (!isObject(object))
    throw new TypeError(
      `${what}: Import #${index} ${JSONStringify(module)}: module is not an object or function`,
    );
  const value = object[name];
  const fail = (message) => {
    throw new LinkError(`${what}: ${importName(index, wanted)}: ${message}`);
  };
  let item = value;
  let isSuspending = false;
  if (kind === "function") {
    if (isOne(Suspending, value)) {
      item = items.get(value);
      isSuspending = true;
    } else if (typeof value !== "function") {
      fail("function import requires a callable");
    } else {
      item = functions.get(value) ?? value;
    }
  } else if (kind === "global") {
    if (isOne(Global, value)) item = items.get(value);
    else if (isMutable) fail("imported mutable global must be a WebAssembly.Global object");
  } else {
    const kinds = {
      memory: [Memory, "memory import must be a WebAssembly.Memory object"],
      table: [Table, "table import requires a WebAssembly.Table"],
      tag: [Tag, "tag import requires a WebAssembly.Tag"],
    };
    const { 0: wantedKind, 1: message } = kinds[kind];
    if (!isOne(wantedKind, value)) fail(message);
    item = items.get(value);
  }
  ArrayPrototypePush(args, item, isSuspending);
}

function exportsOf(item) {
  const flat = native.exported(hooks, item);
  const exports = { __proto__: null };
  for (let i = 0; i < flat.length; i += 3) {
    const kind = flat[i + 1];
    ObjectDefineProperty(exports, flat[i], {
      __proto__: null,
      value: kind === "function" ? flat[i + 2] : objectOf(kind, flat[i + 2]),
      enumerable: true,
      configurable: true,
      writable: true,
    });
  }
  return ObjectFreeze(exports);
}

// always the same one for an item
function objectOf(kind, item) {
  const known = objects.get(item);
  if (known !== undefined) return known;
  const made = { memory: Memory, table: Table, global: Global, tag: Tag }[kind];
  return hold(ObjectSetPrototypeOf({}, made.prototype), made, item);
}

prototype(Instance, {
  get exports() {
    own("WebAssembly.Instance.exports()", Instance, this);
    return namespaces.get(this);
  },
});

// --- memories

const mostPages = 65536;

function Memory(descriptor) {
  needsNew("Memory", new.target);
  const what = "WebAssembly.Memory()";
  if (!isObject(descriptor))
    throw new TypeError(`${what}: Argument 0 must be a memory descriptor`);
  const is64 = is64Of(what, descriptor);
  const initial = initialOf(what, descriptor, mostPages, is64);
  const maximum = limit(what, descriptor, "maximum", initial, mostPages, is64);
  const isShared = !!descriptor.shared;
  if (isShared && maximum === undefined)
    throw new TypeError(`${what}: If shared is true, maximum property should be defined.`);
  hold(this, Memory, native.newMemory(initial, maximum, isShared, is64));
}

const canGrow = (buffer) => (isShared(buffer) ? buffer.growable : buffer.resizable);

function bufferOf(item) {
  const buffer = native.memoryBuffer(item);
  internal.transferable.pinned.add(buffer);
  if (isShared(buffer)) ObjectFreeze(buffer);
  return buffer;
}

prototype(Memory, {
  grow(delta) {
    const what = "WebAssembly.Memory.grow()";
    const item = own(what, Memory, this);
    const { 1: is64 } = native.memoryLimits(item);
    const pages = address(`${what}: Argument 0`, delta, is64);
    const before = pages > mostPages ? undefined : native.growMemory(item, pages);
    if (before === undefined) throw new RangeError(`${what}: Maximum memory size exceeded`);
    return is64 ? BigInt(before) : before;
  },
  get buffer() {
    return bufferOf(own("WebAssembly.Memory.buffer", Memory, this));
  },
  toFixedLengthBuffer() {
    const item = own("WebAssembly.Memory.toFixedLengthBuffer()", Memory, this);
    if (canGrow(native.memoryBuffer(item))) native.bufferAgain(item, false);
    return bufferOf(item);
  },
  toResizableBuffer() {
    const what = "WebAssembly.Memory.toResizableBuffer()";
    const item = own(what, Memory, this);
    if (native.memoryLimits(item)[0] === undefined)
      throw new TypeError(`${what}: Memory must have a maximum`);
    if (!canGrow(native.memoryBuffer(item))) native.bufferAgain(item, true);
    return bufferOf(item);
  },
});

// --- tables

const mostEntries = 10000000;

// the types of references that programs can ask for besides those of functions
const referenceTypes = ["externref", "anyref", "eqref", "i31ref", "structref", "arrayref"];

function Table(descriptor, _value) {
  needsNew("Table", new.target);
  const what = "WebAssembly.Table()";
  if (!isObject(descriptor))
    throw new TypeError(`${what}: Argument 0 must be a table descriptor`);
  const { element } = descriptor;
  const type = `${element}`;
  if (type !== "anyfunc" && !ArrayPrototypeIncludes(referenceTypes, type))
    throw new TypeError(
      `${what}: Descriptor property 'element' must be a WebAssembly reference type`,
    );
  const is64 = is64Of(what, descriptor);
  const initial = initialOf(what, descriptor, mostEntries, is64);
  const maximum = limit(what, descriptor, "maximum", initial, longest, is64);
  const value = arguments[1] === undefined ? nothing(type) : arguments[1];
  const item = native.newTable(hooks, type, initial, maximum, false, is64, value);
  if (typeof item === "string")
    throw new TypeError(
      `${what}: Argument 2 must be undefined or a value of type compatible with the type of the new table: ${item}.`,
    );
  hold(this, Table, item);
}

function place(what, item, index) {
  const { 0: type, 1: is64 } = native.tableType(item);
  const at = address(`${what}: Argument 0`, index, is64);
  const size = native.tableSize(item);
  if (at >= size)
    throw new RangeError(`${what}: invalid address ${at} in ${type} table of size ${size}`);
  return at;
}

prototype(Table, {
  get length() {
    const item = own("WebAssembly.Table.length()", Table, this);
    const size = native.tableSize(item);
    return native.tableType(item)[1] ? BigInt(size) : size;
  },
  // the value that may come last isn't counted, as in V8
  grow(delta) {
    const what = "WebAssembly.Table.grow()";
    const item = own(what, Table, this);
    const { 0: type, 1: is64, 2: needsValue } = native.tableType(item);
    const by = address(`${what}: Argument 0`, delta, is64);
    if (needsValue && arguments.length < 2)
      throw new TypeError(`${what}: Argument 1 must be specified for non-nullable element type`);
    const problem = `${what}: Argument 1 is invalid`;
    const value = valueOr(type, arguments.length > 1, arguments[1], problem);
    const before = native.tableSize(item);
    const made = native.tableGrow(hooks, item, by > mostEntries ? mostEntries + 1 : by, value);
    if (typeof made === "string") throw new TypeError(`${problem}: ${made}`);
    if (!made) throw new RangeError(`${what}: failed to grow table by ${by}`);
    return is64 ? BigInt(before) : before;
  },
  set(index) {
    const what = "WebAssembly.Table.set()";
    const item = own(what, Table, this);
    const at = place(what, item, index);
    const { 0: type, 2: needsValue } = native.tableType(item);
    if (needsValue && arguments.length < 2)
      throw new TypeError(`${what}: Table of non-defaultable type ${type} needs explicit element`);
    const problem = `${what}: Argument 1 is invalid for table`;
    const value = valueOr(type, arguments.length > 1, arguments[1], problem);
    const misfit = native.tableSet(hooks, item, at, value);
    if (misfit !== undefined) throw new TypeError(`${problem}: ${misfit}`);
  },
  get(index) {
    const what = "WebAssembly.Table.get()";
    const item = own(what, Table, this);
    const at = place(what, item, index);
    if (native.tableType(item)[0] === "exnref")
      throw new TypeError(`${what}: invalid type exnref`);
    return native.tableGet(hooks, item, at);
  },
});

// --- globals

const numberTypes = ["i32", "i64", "f32", "f64"];
const valueTypes = [...numberTypes, ...referenceTypes, "anyfunc", "exnref"];

function Global(descriptor, _value) {
  needsNew("Global", new.target);
  const what = "WebAssembly.Global()";
  if (!isObject(descriptor))
    throw new TypeError(`${what}: Argument 0 must be a global descriptor`);
  const isMutable = !!descriptor.mutable;
  const type = `${descriptor.value}`;
  let value = arguments[1];
  if (type === "v128")
    throw new TypeError(`${what}: A global of type 'v128' cannot be created in JavaScript`);
  if (ArrayPrototypeIncludes(numberTypes, type)) {
    value ??= value === undefined ? (type === "i64" ? 0n : 0) : value;
  } else if (ArrayPrototypeIncludes(valueTypes, type)) {
    value = valueOr(type, arguments.length > 1, value, what);
  } else {
    throw new TypeError(`${what}: Descriptor property 'value' must be a WebAssembly type`);
  }
  const item = native.newGlobal(hooks, type, isMutable, value);
  if (typeof item === "string") throw new TypeError(`${what}: ${item}`);
  hold(this, Global, item);
}

function valueOf(what, item) {
  if (native.globalType(item)[0] === "exnref")
    throw new TypeError(`${what}: invalid type exnref`);
  return native.globalGet(hooks, item);
}

prototype(Global, {
  valueOf() {
    const what = "WebAssembly.Global.valueOf()";
    return valueOf(what, own(what, Global, this));
  },
  get value() {
    const what = "get WebAssembly.Global.value)";
    return valueOf(what, own(what, Global, this));
  },
  set value(value) {
    const what = "set WebAssembly.Global.value)";
    const item = own(what, Global, this);
    const { 0: type, 1: isMutable } = native.globalType(item);
    if (!isMutable)
      throw new TypeError(`${what}: Can't set the value of an immutable global.`);
    if (arguments.length === 0) throw new TypeError(`${what}: Argument 0 is required`);
    const problem = native.globalSet(hooks, item, valueOr(type, true, value, what));
    if (problem !== undefined) throw new TypeError(`${what}: ${problem}`);
  },
});

// --- tags and exceptions

function Tag(type) {
  needsNew("Tag", new.target);
  const what = "WebAssembly.Tag()";
  if (!isObject(type)) throw new TypeError(`${what}: Argument 0 must be a tag type`);
  const { parameters } = type;
  if (!isObject(parameters))
    throw new TypeError(`${what}: Argument 0 must be a tag type with 'parameters'`);
  let names = "";
  const { length } = parameters;
  for (let i = 0; i < length; i++) {
    const name = `${parameters[i]}`;
    if (!ArrayPrototypeIncludes(valueTypes, name))
      throw new TypeError(
        `${what}: Argument 0 parameter type at index #${i} must be a value type`,
      );
    names += `${name}\0`;
  }
  hold(this, Tag, native.newTag(hooks, names));
}

const jsTag = hold(ObjectSetPrototypeOf({}, Tag.prototype), Tag, jsTagItem);

const traces = new SafeWeakMap();

function Exception(tag, values) {
  needsNew("Exception", new.target);
  const what = "WebAssembly.Exception()";
  const item = given(what, Tag, tag, " tag");
  if (item === jsTagItem)
    throw new TypeError(`${what}: Argument 0 cannot be WebAssembly.JSTag`);
  if (!isObject(values) || typeof values[SymbolIterator] !== "function")
    throw new TypeError(`${what}: Exception values must be an iterable object`);
  const list = [...values];
  if (list.length !== native.tagSize(item))
    throw new TypeError(
      `${what}: Number of exception values does not match signature length`,
    );
  const made = native.newException(hooks, item, ...new SafeArrayIterator(list));
  if (typeof made === "string") throw new TypeError(`${what}: ${made}`);
  hold(this, Exception, made);
  const options = arguments[2];
  if (isObject(options) && options.traceStack) {
    const trace = {};
    ErrorCaptureStackTrace(trace, Exception);
    traces.set(this, trace.stack);
  }
}

const tagOf = (what, tag) => {
  if (isOne(Tag, tag)) return items.get(tag);
  throw new TypeError(`${what}: Argument 0 must be a WebAssembly.Tag`);
};

prototype(Exception, {
  getArg(tag, index) {
    const what = "WebAssembly.Exception.getArg()";
    const item = own(what, Exception, this);
    const tagItem = tagOf(what, tag);
    const at = count(`${what}: Index`, index);
    if (!native.isOfTag(item, tagItem))
      throw new TypeError(`${what}: First argument does not match the exception tag`);
    if (at >= native.tagSize(tagItem)) throw new RangeError(`${what}: Index out of range`);
    return native.exceptionValue(hooks, item, at);
  },
  is(tag) {
    const what = "WebAssembly.Exception.is()";
    const item = own(what, Exception, this);
    return native.isOfTag(item, tagOf(what, tag));
  },
  get stack() {
    own("WebAssembly.Exception.stack()", Exception, this);
    return traces.get(this);
  },
});

// --- functions that wait for promises

function Suspending(wrapped) {
  needsNew("Suspending", new.target);
  if (typeof wrapped !== "function")
    throw new TypeError("WebAssembly.Suspending(): Argument 0 must be a function");
  kinds.set(this, Suspending);
  items.set(this, wrapped);
}

prototype(Suspending, {});

function runPromising(run, resolve, reject) {
  let answer;
  promising++;
  try {
    answer = run();
  } catch (error) {
    reject(error);
    return;
  } finally {
    promising--;
  }
  if (answer.length === 1) {
    resolve(answer[0]);
    return;
  }
  const { 0: waited, 1: stack } = answer;
  const goOn = (failed) => (value) =>
    runPromising(() => native.resume(hooks, stack, value, failed), resolve, reject);
  PromisePrototypeThen(PromiseResolve(waited), goOn(false), goOn(true));
}

// --- the object itself

const results = (module, instance) => ({ module, instance });

async function compiled(what, source, options) {
  return newModule(what, source, options);
}

async function instantiated(what, module, imports) {
  return instanceOf(what, module, imports, ObjectSetPrototypeOf({}, Instance.prototype));
}

const needsImports = (what, imports) => {
  if (imports !== undefined && !isObject(imports))
    throw new TypeError(`${what}: Argument 1 must be an object`);
};

// the bytes of a Response, or of a promise of one, with the checks that node makes
async function streamed(source) {
  const { Response } = require("spark:fetch");
  const response = await source;
  if (!(response instanceof Response))
    throw new codes.ERR_INVALID_ARG_TYPE(
      "source", ["Response", "Promise resolving to Response"], response,
    );
  const fail = (message) => {
    throw new codes.ERR_WEBASSEMBLY_RESPONSE(message);
  };
  const type = response.headers.get("Content-Type");
  if (type !== "application/wasm") fail(`has unsupported MIME type '${type}'`);
  if (!response.ok) fail(`has status code ${response.status}`);
  if (response.bodyUsed !== false) fail("body has already been used");
  return new Uint8Array(await response.arrayBuffer());
}

const functionsOfIt = {
  compile(source) {
    return compiled("WebAssembly.compile()", source, arguments[1]);
  },
  validate(source) {
    const bytes = bytesOf("WebAssembly.validate()", source);
    const asked = askedFor(arguments[1]);
    if (asked === undefined) return native.isValid(hooks, bytes);
    const item = native.compile(hooks, bytes);
    return typeof item !== "string" && provide(item, asked, {}) === undefined;
  },
  instantiate(source) {
    const what = "WebAssembly.instantiate()";
    const imports = arguments[1];
    const options = arguments[2];
    return (async () => {
      if (isOne(Module, source)) {
        needsImports(what, imports);
        return instantiated(what, source, imports);
      }
      if (!isObject(source))
        throw new TypeError(
          `${what}: Argument 0 must be a buffer source or a WebAssembly.Module object`,
        );
      needsImports(what, imports);
      const module = await compiled(what, source, options);
      return results(module, await instantiated(what, module, imports));
    })();
  },
  compileStreaming(source) {
    const options = arguments[1];
    return (async () =>
      compiled("WebAssembly.compileStreaming()", await streamed(source), options))();
  },
  instantiateStreaming(source) {
    const what = "WebAssembly.instantiateStreaming()";
    const imports = arguments[1];
    const options = arguments[2];
    return (async () => {
      needsImports(what, imports);
      const module = await compiled(what, await streamed(source), options);
      return results(module, await instantiated(what, module, imports));
    })();
  },
  promising(wrapped) {
    const what = "WebAssembly.promising()";
    if (typeof wrapped !== "function")
      throw new TypeError(`${what}: Argument 0 must be a function`);
    const item = functions.get(wrapped);
    if (item === undefined)
      throw new TypeError(`${what}: Argument 0 must be a WebAssembly exported function`);
    const made = (...args) =>
      new Promise((resolve, reject) => {
        const run = () => native.callPromising(hooks, item, ...new SafeArrayIterator(args));
        runPromising(run, resolve, reject);
      });
    return described(made, item, wrapped.name, wrapped.length);
  },
};

const WebAssembly = ObjectDefineProperties(
  {},
  {
    compile: method(functionsOfIt, "compile"),
    validate: method(functionsOfIt, "validate"),
    instantiate: method(functionsOfIt, "instantiate"),
    Module: constant(finished(Module, 1)),
    Instance: constant(finished(Instance, 1)),
    Table: constant(finished(Table, 1)),
    Memory: constant(finished(Memory, 1)),
    Global: constant(finished(Global, 1)),
    Tag: constant(finished(Tag, 1)),
    JSTag: { __proto__: null, value: jsTag, configurable: true },
    Exception: constant(finished(Exception, 2)),
    CompileError: constant(CompileError),
    LinkError: constant(LinkError),
    RuntimeError: constant(RuntimeError),
    compileStreaming: method(functionsOfIt, "compileStreaming"),
    instantiateStreaming: method(functionsOfIt, "instantiateStreaming"),
    Suspending: constant(finished(Suspending, 1)),
    promising: method(functionsOfIt, "promising"),
    SuspendError: constant(SuspendError),
    [SymbolToStringTag]: { __proto__: null, value: "WebAssembly", configurable: true },
  },
);

module.exports = { WebAssembly };
