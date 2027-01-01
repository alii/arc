"use strict";

// the html structured clone algorithm, behaving as node's global
// structuredClone does. It makes a deep copy that keeps shared and circular
// references, and throws a DataCloneError for anything it can't copy

const { kind, tracksLength } = native;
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
function modeOf(value) {
  transferable ??= require("spark:internal").transferable;
  return transferable.modes.get(value);
}

// the native-like things that can move to a clone, such as a MessagePort. Each
// has `is` and `move`, which gives the object that takes the old one's place
const movers = [];
const moverOf = (value) => movers.find((mover) => mover.is(value));

const unsupported = "Cannot clone object of unsupported type.";
const unlisted =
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
  const itsKind = transferable.plain.has(value) ? "object" : kind(value);
  if (mode !== undefined && itsKind === "object") return clonedHost(value, mode, memory);
  if (transferable.shared.has(value)) return value;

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
        throw refused(mover.check?.(value) === undefined ? unlisted : unsupported);
      }
      const native = transferable.nativeOf(value);
      if (native !== undefined) {
        if (native.moves) throw refused(unlisted);
        copy = native.from(native.parts(value));
        break;
      }
      return clonedPlain(value, memory);
    }
    default:
      throw refused(`${described(value)} could not be cloned.`);
  }
  memory.set(value, copy);
  return copy;
}

// why the end that gets a message couldn't make what's in it, which is for that
// end to hear
class Unmade {
  constructor(error) {
    this.error = error;
  }
}

// an object of node's own, from what its kClone or kTransfer gave
function rebuilt(data, info) {
  const at = info.lastIndexOf(":");
  const file = info.slice(0, at);
  transferable ??= require("spark:internal").transferable;
  let found;
  try {
    found = require("spark:internal").find(file);
  } catch (cause) {
    throw new Unmade(new Error(`Missing internal module '${file}'`, { cause }));
  }
  const Kind = found[info.slice(at + 1)];
  if (Kind === undefined) {
    throw new Unmade(new Error(`Unknown deserialize spec ${info}`));
  }
  const copy = new Kind();
  copy[transferable.kDeserialize](data);
  return copy;
}

function clonedHost(value, mode, memory) {
  const { kCloneable, kTransferable, kClone } = transferable;
  let copy;
  if (mode & kCloneable) {
    const parts = value[kClone]?.();
    if (parts === undefined) return clonedPlain(value, memory);
    copy = rebuilt(cloned(parts.data, memory), parts.deserializeInfo);
  } else if (mode & kTransferable) {
    throw refused(unlisted);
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

// checks everything that is to move. The buffers give up their bytes once the
// whole of the value is copied, and the others have to go before that
function moving(items) {
  const seen = new Set();
  const buffers = [];
  const others = [];
  const ours = [];
  const check = (item) => {
    const problem = moverOf(item)?.check?.(item);
    if (problem !== undefined) throw refused(problem);
  };
  const add = (item) => {
    if (seen.has(item)) {
      throw refused(
        kind(item) === "array_buffer"
          ? "Transfer list contains duplicate ArrayBuffer"
          : `Transfer list contains duplicate ${moverOf(item)?.name ?? "host object"}`,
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
    } else if (transferable?.nativeOf(item)?.moves) {
      others.push(item);
    } else if (mode !== undefined && mode & transferable.kTransferable) {
      // it lets go of what it's made of first, and is made again last
      ours.push(item);
      for (const inner of item[transferable.kTransferList]?.() ?? []) add(inner);
      others.push(item);
    } else {
      throw refused("Found invalid value in transferList.");
    }
    seen.add(item);
  };
  for (const item of items) {
    add(item);
    check(item);
  }
  // what node's own objects are made of moves after they let go of it
  const parts = new Map(ours.map((item) => [item, item[transferable.kTransfer]()]));
  others.forEach(check);
  return { buffers, others, parts };
}

// the value as its receiver sees it, and the ports that moved along with it
function clone(value, items) {
  const memory = new Map();
  if (items.length === 0) return { value: cloned(value, memory), ports: [] };
  const { buffers, others, parts } = moving(items);
  const ports = [];
  for (const item of others) {
    const mover = moverOf(item);
    const native = transferable.nativeOf(item);
    if (native !== undefined) {
      memory.set(item, native.from(native.parts(item)));
    } else if (mover !== undefined) {
      const moved = mover.move(item);
      ports.push(moved);
      memory.set(item, moved);
    } else {
      const { data, deserializeInfo } = parts.get(item);
      try {
        memory.set(item, rebuilt(cloned(data, memory), deserializeInfo));
      } catch (error) {
        if (!(error instanceof Unmade)) throw error;
        return { value: error.error, ports: [], failed: true };
      }
    }
  }
  const copy = cloned(value, memory);
  for (const buffer of buffers) buffer.transfer(0);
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
  const copy = clone(value, transferList(options));
  if (copy.failed) throw copy.value;
  return copy.value;
}

module.exports = { structuredClone, clone, described, inBounds, movers, moverOf, modeOf, moving, rebuilt, refused, unlisted, Unmade };
