"use strict";

// the html structured clone algorithm, behaving as node's global
// structuredClone does. It makes a deep copy that keeps shared and circular
// references, and throws a DataCloneError for anything it can't copy

const { kind, tracksLength, cloneData } = native;
const { typeError } = require("spark:errors");
const { DOMException } = require("spark:domexception");

const TypedArray = Object.getPrototypeOf(Uint8Array);
const typedArrayName = Object.getOwnPropertyDescriptor(
  TypedArray.prototype,
  Symbol.toStringTag,
).get;
const typedArrays = {
  __proto__: null,
  Int8Array,
  Uint8Array,
  Uint8ClampedArray,
  Int16Array,
  Uint16Array,
  Int32Array,
  Uint32Array,
  Float16Array: globalThis.Float16Array,
  Float32Array,
  Float64Array,
  BigInt64Array,
  BigUint64Array,
};
// the only error names a clone keeps. Any other becomes a plain Error
const errors = {
  __proto__: null,
  Error,
  EvalError,
  RangeError,
  ReferenceError,
  SyntaxError,
  TypeError,
  URIError,
};
const getter = (prototype, key) =>
  Object.getOwnPropertyDescriptor(prototype, key).get;
const bufferOf = getter(TypedArray.prototype, "buffer");
const offsetOf = getter(TypedArray.prototype, "byteOffset");
const lengthOf = getter(TypedArray.prototype, "length");
const viewBufferOf = getter(DataView.prototype, "buffer");
const viewOffsetOf = getter(DataView.prototype, "byteOffset");
const viewLengthOf = getter(DataView.prototype, "byteLength");
const keysOf = TypedArray.prototype.keys;
const byteOf = DataView.prototype.getInt8;
const objectToString = Object.prototype.toString;

// node's own classes say how they are cloned and transferred through methods
// that spark:internal names, so it's only needed once one of those shows up
let transferable;
function modes() {
  transferable ??= require("spark:internal").transferable;
  return transferable.modes;
}
const modeOf = (value) => modes().get(value);

// the native-like things that can move to a clone, such as a MessagePort. Each
// has `is` and `move`, which gives the object that takes the old one's place
const movers = [];
const moverOf = (value) => movers.find((mover) => mover.is(value));

const unsupported = "Cannot clone object of unsupported type.";
const needsTransfer =
  "Object that needs transfer was found in message but not listed in transferList";

function refused(message) {
  return new DOMException(message, "DataCloneError");
}

// a property's value, if it can be had without running a getter
function dataOf(value, key) {
  for (let at = value; at !== null; at = Object.getPrototypeOf(at)) {
    const own = Object.getOwnPropertyDescriptor(at, key);
    if (own !== undefined) return own.value;
  }
  return undefined;
}

// describes a value we won't clone, in the words v8 uses
function described(value) {
  if (typeof value === "symbol") return String(value);
  if (typeof value === "function") {
    return Function.prototype.toString.call(value);
  }
  try {
    if (dataOf(value, "toString") === objectToString) {
      const made = dataOf(value, "constructor");
      const name = typeof made === "function" ? dataOf(made, "name") : undefined;
      if (typeof name === "string" && name !== "") return `#<${name}>`;
    }
    const tag = dataOf(value, Symbol.toStringTag);
    return `[object ${typeof tag === "string" ? tag : "Object"}]`;
  } catch {
    // a proxy that throws
    return "#<Object>";
  }
}

// whether a typed array or data view still fits in its buffer, which may have
// shrunk. Only reading it tells, and one with no bytes has a range error
function inBounds(view) {
  try {
    (kind(view) === "data_view" ? byteOf : keysOf).call(view);
    return true;
  } catch (error) {
    return error instanceof RangeError;
  }
}

function clonedBuffer(buffer) {
  if (buffer.detached) {
    throw refused("An ArrayBuffer is detached and could not be cloned.");
  }
  if (!buffer.resizable) return buffer.slice(0);
  const copy = new ArrayBuffer(buffer.byteLength, {
    maxByteLength: buffer.maxByteLength,
  });
  new Uint8Array(copy).set(new Uint8Array(buffer));
  return copy;
}

function clonedError(value, memory) {
  const stack = value.stack;
  let copy;
  if (value instanceof DOMException) {
    copy = new DOMException(value.message, value.name);
    memory.set(value, copy);
  } else {
    const name = value.name;
    const Kind = (typeof name === "string" && errors[name]) || Error;
    const message = Object.getOwnPropertyDescriptor(value, "message");
    copy =
      message !== undefined && "value" in message
        ? new Kind(`${message.value}`)
        : new Kind();
    memory.set(value, copy);
    if (Object.hasOwn(value, "cause")) {
      Object.defineProperty(copy, "cause", {
        value: cloned(value.cause, memory),
        writable: true,
        enumerable: false,
        configurable: true,
      });
    }
  }
  if (typeof stack === "string") {
    Object.defineProperty(copy, "stack", {
      value: stack,
      writable: true,
      enumerable: false,
      configurable: true,
    });
  }
  return copy;
}

// reads each own enumerable string key once and copies it as a plain data
// property
function copyProperties(from, to, memory) {
  for (const key of Object.keys(from)) {
    if (!Object.hasOwn(from, key)) continue;
    const value = cloned(from[key], memory);
    if (key === "__proto__") {
      Object.defineProperty(to, key, {
        value,
        writable: true,
        enumerable: true,
        configurable: true,
      });
    } else {
      to[key] = value;
    }
  }
}

function cloned(value, memory) {
  switch (typeof value) {
    case "object":
      if (value === null) return null;
      break;
    case "symbol":
    case "function":
      throw refused(`${described(value)} could not be cloned.`);
    default:
      return value;
  }
  const before = memory.get(value);
  if (before !== undefined) return before;

  const mode = modeOf(value);
  if (mode !== undefined) return clonedHost(value, mode, memory);

  const itsKind = kind(value);
  let copy;
  switch (itsKind) {
    case "boolean_object":
      copy = new Boolean(Boolean.prototype.valueOf.call(value));
      break;
    case "number_object":
      copy = new Number(Number.prototype.valueOf.call(value));
      break;
    case "string_object":
      copy = new String(String.prototype.valueOf.call(value));
      break;
    case "bigint_object":
      copy = Object(BigInt.prototype.valueOf.call(value));
      break;
    case "date":
      copy = new Date(Date.prototype.getTime.call(value));
      break;
    case "regexp":
      copy = new RegExp(value.source, value.flags);
      break;
    case "array_buffer":
      copy = clonedBuffer(value);
      break;
    case "shared_array_buffer":
      // both sides share the same memory, so there's no second handle to make
      copy = value;
      break;
    case "typed_array": {
      const buffer = cloned(bufferOf.call(value), memory);
      if (!inBounds(value)) throw refused(`${described(value)} could not be cloned.`);
      const Kind = typedArrays[typedArrayName.call(value)];
      copy = tracksLength(value)
        ? new Kind(buffer, offsetOf.call(value))
        : new Kind(buffer, offsetOf.call(value), lengthOf.call(value));
      break;
    }
    case "data_view": {
      const original = viewBufferOf.call(value);
      const buffer = cloned(original, memory);
      if (!inBounds(value)) throw refused(`${described(value)} could not be cloned.`);
      copy = tracksLength(value)
        ? new DataView(buffer, viewOffsetOf.call(value))
        : new DataView(buffer, viewOffsetOf.call(value), viewLengthOf.call(value));
      break;
    }
    case "map": {
      copy = new Map();
      memory.set(value, copy);
      for (const [key, item] of [...Map.prototype.entries.call(value)]) {
        copy.set(cloned(key, memory), cloned(item, memory));
      }
      return copy;
    }
    case "set": {
      copy = new Set();
      memory.set(value, copy);
      for (const item of [...Set.prototype.values.call(value)]) {
        copy.add(cloned(item, memory));
      }
      return copy;
    }
    case "error":
      return clonedError(value, memory);
    case "array":
      copy = new Array(value.length);
      memory.set(value, copy);
      copyProperties(value, copy, memory);
      return copy;
    case "object": {
      const mover = moverOf(value);
      if (mover !== undefined) {
        throw refused(mover.check?.(value) === undefined ? needsTransfer : unsupported);
      }
      return clonedPlain(value, memory);
    }
    default:
      throw refused(`${described(value)} could not be cloned.`);
  }
  memory.set(value, copy);
  return copy;
}

function rebuilt({ data, deserializeInfo }, memory) {
  const [file, name] = deserializeInfo.split(":");
  const Kind = require("spark:internal").find(file)[name];
  const copy = new Kind();
  copy[transferable.kDeserialize](cloned(data, memory));
  return copy;
}

function clonedHost(value, mode, memory) {
  const { kCloneable, kTransferable, kClone } = transferable;
  let copy;
  if (mode & kCloneable) {
    const parts = value[kClone]?.();
    if (parts === undefined) return clonedPlain(value, memory);
    copy = rebuilt(parts, memory);
  } else if (mode & kTransferable) {
    throw refused(needsTransfer);
  } else {
    throw refused(unsupported);
  }
  memory.set(value, copy);
  return copy;
}

function clonedPlain(value, memory) {
  const copy = {};
  memory.set(value, copy);
  copyProperties(value, copy, memory);
  return copy;
}

// checks everything that is to move, then gives what to do for each before and
// after the rest of the value is cloned
function transferring(items, memory) {
  const seen = new Set();
  const buffers = [];
  const others = [];
  const add = (item) => {
    if (seen.has(item)) {
      throw refused(
        kind(item) === "array_buffer"
          ? "Transfer list contains duplicate ArrayBuffer"
          : "Transfer list contains duplicate host object",
      );
    }
    const mode = item !== null && typeof item === "object" ? modeOf(item) : undefined;
    if (kind(item) === "array_buffer") {
      if (item.detached || transferable?.isPinned(item)) {
        throw refused("Cannot transfer object of unsupported type.");
      }
      buffers.push(item);
    } else if (moverOf(item) !== undefined) {
      if (transferable?.isPinned(item)) {
        throw refused("Cannot transfer object of unsupported type.");
      }
      others.push(item);
    } else if (mode !== undefined && mode & transferable.kTransferable) {
      others.push(item);
      for (const inner of item[transferable.kTransferList]?.() ?? []) add(inner);
    } else {
      throw refused("Found invalid value in transferList.");
    }
    seen.add(item);
  };
  for (const item of items) add(item);
  const ports = [];
  for (const item of others) {
    const mover = moverOf(item);
    if (mover === undefined) continue;
    const port = mover.check?.(item);
    if (port !== undefined) throw refused(port);
  }
  return {
    ports,
    before() {
      // what is inside another comes after it. It can't be given away before the
      // outer one is, and has to be there when that one is made again
      const given = [];
      for (const item of others) {
        if (moverOf(item) === undefined) given.unshift([item, item[transferable.kTransfer]()]);
      }
      for (const item of others) {
        const mover = moverOf(item);
        if (mover === undefined) continue;
        const moved = mover.move(item);
        ports.push(moved);
        memory.set(item, moved);
      }
      for (const [item, parts] of given) memory.set(item, rebuilt(parts, memory));
    },
    // the clone holds copies of the buffers' bytes. The originals only give
    // them up now that the whole of it is made
    after() {
      for (const buffer of buffers) buffer.transfer(0);
    },
  };
}

// the value as its receiver sees it, and the ports that moved along with it
function clone(value, items) {
  const memory = new Map();
  if (items.length === 0) {
    const copy =
      typeof value === "object" && value !== null ? cloneData(value, modes()) : undefined;
    return { value: copy ?? cloned(value, memory), ports: [] };
  }
  const { before, after, ports } = transferring(items, memory);
  before();
  const copy = cloned(value, memory);
  after();
  return { value: copy, ports };
}

function transferList(options) {
  if (options === undefined || options === null) return [];
  if (typeof options !== "object" && typeof options !== "function") {
    throw typeError(
      "ERR_INVALID_ARG_TYPE",
      "Failed to execute 'structuredClone': Options cannot be converted to a dictionary",
    );
  }
  const list = options.transfer;
  if (list === undefined) return [];
  if (
    list === null ||
    typeof list !== "object" ||
    typeof list[Symbol.iterator] !== "function"
  ) {
    throw typeError(
      "ERR_INVALID_ARG_TYPE",
      "Failed to execute 'structuredClone': transfer in Options cannot be converted to sequence.",
    );
  }
  return [...list];
}

function structuredClone(value, options) {
  if (arguments.length === 0) {
    throw typeError(
      "ERR_MISSING_ARGS",
      'The "The value argument must be specified" argument must be specified',
    );
  }
  return clone(value, transferList(options)).value;
}

module.exports = { structuredClone, clone, described, inBounds, movers };
