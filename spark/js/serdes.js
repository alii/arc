"use strict";

// v8's format for values as bytes, behind node:v8's serializers and the
// messages between child processes

const internal = require("spark:internal");
const { transferable } = internal;
const { Buffer } = require("node:buffer");
const { described, inBounds, modeOf, moverOf, moving, rebuilt, refused, unlisted, Unmade } = require("spark:structured_clone");
const { DOMException, QuotaExceededError } = require("spark:domexception");

const { kind, tracksLength } = native;

const VERSION = 15;
const code = (letter) => letter.charCodeAt(0);
const tags = {
  hole: code("-"),
  undefined: code("_"),
  null: code("0"),
  true: code("T"),
  false: code("F"),
  int32: code("I"),
  uint32: code("U"),
  double: code("N"),
  bigint: code("Z"),
  utf8: code("S"),
  oneByte: code('"'),
  twoByte: code("c"),
  reference: code("^"),
  object: code("o"),
  objectEnd: code("{"),
  sparse: code("a"),
  sparseEnd: code("@"),
  dense: code("A"),
  denseEnd: code("$"),
  date: code("D"),
  trueObject: code("y"),
  falseObject: code("x"),
  numberObject: code("n"),
  bigintObject: code("z"),
  stringObject: code("s"),
  regexp: code("R"),
  map: code(";"),
  mapEnd: code(":"),
  set: code("'"),
  setEnd: code(","),
  buffer: code("B"),
  resizableBuffer: code("~"),
  transferredBuffer: code("t"),
  sharedBuffer: code("u"),
  view: code("V"),
  error: code("r"),
  host: code("\\"),
  count: code("?"),
  version: 0xff,
  padding: 0,
};

const views = [
  ["b", Int8Array], ["B", Uint8Array], ["C", Uint8ClampedArray], ["w", Int16Array],
  ["W", Uint16Array], ["d", Int32Array], ["D", Uint32Array], ["h", globalThis.Float16Array],
  ["f", Float32Array], ["F", Float64Array], ["q", BigInt64Array], ["Q", BigUint64Array],
  ["?", DataView],
].filter(([, Kind]) => Kind !== undefined).map(([letter, Kind]) => [code(letter), Kind]);
const errors = [
  ["E", EvalError], ["R", RangeError], ["F", ReferenceError], ["S", SyntaxError],
  ["T", TypeError], ["U", URIError],
].map(([letter, Kind]) => [code(letter), Kind]);
const errorParts = { message: code("m"), cause: code("c"), stack: code("s"), end: code(".") };
// in the order of their bits. v8 has a flag of its own after "s"
const regexpFlags = ["g", "i", "m", "y", "u", "s", "", "d", "v"];

const getter = (prototype, key) => Object.getOwnPropertyDescriptor(prototype, key).get;
const TypedArray = Object.getPrototypeOf(Uint8Array);
const typedArrayName = getter(TypedArray.prototype, Symbol.toStringTag);
const viewName = (view) => (kind(view) === "data_view" ? "DataView" : typedArrayName.call(view));
const hidden = (object, key, value) =>
  Object.defineProperty(object, key, { value, writable: true, enumerable: false, configurable: true });

const double = new Float64Array(1);
const doubleBytes = new Uint8Array(double.buffer);
const asBytes = (view) => new Uint8Array(view.buffer, view.byteOffset, view.byteLength);

class Writer {
  parts = [];
  bytes = [];
  size = 0;
  ids = new Map();
  transfers = new Map();
  hostViews = false;

  constructor(owner) {
    this.owner = owner;
  }

  byte(value) {
    this.bytes.push(value);
    this.size++;
  }

  varint(value) {
    while (value > 127) {
      this.byte((value % 128) + 128);
      value = Math.floor(value / 128);
    }
    this.byte(value);
  }

  uint64(value) {
    while (value > 127n) {
      this.byte(Number(value & 127n) + 128);
      value >>= 7n;
    }
    this.byte(Number(value));
  }

  raw(bytes) {
    if (this.bytes.length > 0) this.parts.push(Buffer.from(this.bytes));
    this.bytes = [];
    this.parts.push(bytes);
    this.size += bytes.byteLength;
  }

  double(value) {
    double[0] = value;
    this.bytes.push(...doubleBytes);
    this.size += 8;
  }

  release() {
    this.raw(Buffer.alloc(0));
    const all = Buffer.concat(this.parts);
    this.parts = [];
    this.size = 0;
    return all;
  }

  refuse(message) {
    const make = this.owner._getDataCloneError;
    throw Reflect.apply(make, this.owner, [message]);
  }

  refuseValue(value) {
    this.refuse(`${described(value)} could not be cloned.`);
  }

  string(value) {
    if (/^[\0-\xff]*$/.test(value)) {
      const bytes = Buffer.from(value, "latin1");
      this.byte(tags.oneByte);
      this.varint(bytes.length);
      if (bytes.length > 0) this.raw(bytes);
      return;
    }
    const bytes = Buffer.from(value, "utf16le");
    let lengthSize = 1;
    for (let left = bytes.length; left > 127; left = Math.floor(left / 128)) lengthSize++;
    // the characters start at an even place
    if ((this.size + 1 + lengthSize) % 2 === 1) this.byte(tags.padding);
    this.byte(tags.twoByte);
    this.varint(bytes.length);
    this.raw(bytes);
  }

  bigint(value) {
    let left = value < 0n ? -value : value;
    const bytes = [];
    while (left > 0n) {
      for (let i = 0; i < 8; i++) {
        bytes.push(Number(left & 255n));
        left >>= 8n;
      }
    }
    this.varint(bytes.length * 2 + (value < 0n ? 1 : 0));
    for (const byte of bytes) this.byte(byte);
  }

  number(value) {
    if ((value | 0) === value && !Object.is(value, -0)) {
      this.byte(tags.int32);
      this.varint(value < 0 ? -2 * value - 1 : 2 * value);
    } else {
      this.byte(tags.double);
      this.double(value);
    }
  }

  value(value) {
    switch (typeof value) {
      case "undefined": return this.byte(tags.undefined);
      case "boolean": return this.byte(value ? tags.true : tags.false);
      case "number": return this.number(value);
      case "bigint":
        this.byte(tags.bigint);
        return this.bigint(value);
      case "string": return this.string(value);
      case "object": break;
      default: return this.refuseValue(value);
    }
    if (value === null) return this.byte(tags.null);
    if (!this.hostViews && ArrayBuffer.isView(value) && !this.ids.has(value)) {
      this.object(value.buffer);
    }
    this.object(value);
  }

  object(value) {
    const known = this.ids.get(value);
    if (known !== undefined) {
      this.byte(tags.reference);
      this.varint(known);
      return;
    }
    this.ids.set(value, this.ids.size);
    if (this.isHost(value)) return this.host(value);
    switch (transferable.plain.has(value) ? "object" : kind(value)) {
      case "object": return this.plain(value);
      case "array": return this.array(value);
      case "date":
        this.byte(tags.date);
        return this.double(Date.prototype.getTime.call(value));
      case "boolean_object":
        return this.byte(Boolean.prototype.valueOf.call(value) ? tags.trueObject : tags.falseObject);
      case "number_object":
        this.byte(tags.numberObject);
        return this.double(Number.prototype.valueOf.call(value));
      case "bigint_object":
        this.byte(tags.bigintObject);
        return this.bigint(BigInt.prototype.valueOf.call(value));
      case "string_object":
        this.byte(tags.stringObject);
        return this.string(String.prototype.valueOf.call(value));
      case "regexp":
        this.byte(tags.regexp);
        this.string(value.source);
        return this.varint([...value.flags].reduce((bits, flag) => bits + 2 ** regexpFlags.indexOf(flag), 0));
      case "map": {
        const items = [...Map.prototype.entries.call(value)].flat();
        this.byte(tags.map);
        for (const item of items) this.value(item);
        this.byte(tags.mapEnd);
        return this.varint(items.length);
      }
      case "set": {
        const items = [...Set.prototype.values.call(value)];
        this.byte(tags.set);
        for (const item of items) this.value(item);
        this.byte(tags.setEnd);
        return this.varint(items.length);
      }
      case "array_buffer": return this.buffer(value);
      case "shared_array_buffer": {
        const give = this.owner._getSharedArrayBufferId;
        if (typeof give !== "function") return this.refuseValue(value);
        const id = Reflect.apply(give, this.owner, [value]) >>> 0;
        this.byte(tags.sharedBuffer);
        return this.varint(id);
      }
      case "typed_array":
      case "data_view": return this.view(value);
      case "error": return this.error(value);
      default: return this.refuseValue(value);
    }
  }

  isHost(value) {
    return internal.hostKinds.some((Kind) => value instanceof Kind);
  }

  host(value) {
    const write = this.owner._writeHostObject;
    this.byte(tags.host);
    if (typeof write !== "function") return this.refuseValue(value);
    Reflect.apply(write, this.owner, [value]);
  }

  properties(object, keys) {
    let written = 0;
    for (const key of keys) {
      if (!Object.hasOwn(object, key)) continue;
      const value = object[key];
      const index = Number(key);
      if (index >= 0 && index < 2 ** 32 - 1 && String(index) === key) this.number(index);
      else this.string(key);
      this.value(value);
      written++;
    }
    return written;
  }

  plain(object) {
    this.byte(tags.object);
    const written = this.properties(object, Object.keys(object));
    this.byte(tags.objectEnd);
    this.varint(written);
  }

  array(array) {
    const { length } = array;
    const keys = Object.keys(array);
    let dense = keys.length >= length;
    for (let i = 0; dense && i < length; i++) dense = keys[i] === String(i);
    this.byte(dense ? tags.dense : tags.sparse);
    this.varint(length);
    if (dense) {
      const doubles = array.every((item) => typeof item === "number")
        && array.some((item) => (item | 0) !== item || Object.is(item, -0));
      for (let i = 0; i < length; i++) {
        if (!Object.hasOwn(array, i)) {
          this.byte(tags.hole);
        } else if (doubles) {
          this.byte(tags.double);
          this.double(array[i]);
        } else {
          this.value(array[i]);
        }
      }
      keys.splice(0, length);
    }
    const written = this.properties(array, keys);
    this.byte(dense ? tags.denseEnd : tags.sparseEnd);
    this.varint(written);
    this.varint(length);
  }

  buffer(buffer) {
    const id = this.transfers.get(buffer);
    if (id !== undefined) {
      this.byte(tags.transferredBuffer);
      return this.varint(id);
    }
    if (buffer.detached) this.refuse("An ArrayBuffer is detached and could not be cloned.");
    this.byte(buffer.resizable ? tags.resizableBuffer : tags.buffer);
    this.varint(buffer.byteLength);
    if (buffer.resizable) this.varint(buffer.maxByteLength);
    this.raw(new Uint8Array(buffer.slice(0)));
  }

  view(view) {
    if (this.hostViews) return this.host(view);
    if (!inBounds(view)) return this.refuseValue(view);
    const name = viewName(view);
    this.byte(tags.view);
    this.varint(views.find(([, Kind]) => Kind.name === name)[0]);
    this.varint(view.byteOffset);
    this.varint(view.byteLength);
    this.varint((tracksLength(view) ? 1 : 0) + (view.buffer.resizable ? 2 : 0));
  }

  error(error) {
    this.byte(tags.error);
    const name = String(error.name);
    const known = errors.find(([, Kind]) => Kind.name === name);
    if (known !== undefined) this.byte(known[0]);
    const message = Object.getOwnPropertyDescriptor(error, "message");
    const cause = Object.getOwnPropertyDescriptor(error, "cause");
    if (message !== undefined && "value" in message) {
      this.byte(errorParts.message);
      this.string(String(message.value));
    }
    const { stack } = error;
    if (typeof stack === "string") {
      this.byte(errorParts.stack);
      this.string(stack);
    }
    if (cause !== undefined && "value" in cause) {
      this.byte(errorParts.cause);
      this.value(cause.value);
    }
    this.byte(errorParts.end);
  }
}

const broken = () => new Error("Unable to deserialize cloned data.");

class Reader {
  at = 0;
  version = 0;
  objects = [];
  transfers = new Map();

  constructor(owner, view) {
    this.owner = owner;
    this.bytes = Buffer.from(view.buffer, view.byteOffset, view.byteLength);
  }

  header() {
    if (this.bytes[this.at] !== tags.version) return;
    this.at++;
    this.version = this.varint();
    if (!(this.version <= VERSION)) {
      throw new Error("Unable to deserialize cloned data due to invalid or unsupported version.");
    }
  }

  byte() {
    if (this.at >= this.bytes.length) throw broken();
    return this.bytes[this.at++];
  }

  varint() {
    let value = 0;
    let scale = 1;
    let byte;
    do {
      byte = this.byte();
      if (scale < 2 ** 35) value += (byte & 127) * scale;
      scale *= 128;
    } while (byte > 127);
    return value % 2 ** 32;
  }

  uint64() {
    let value = 0n;
    let shift = 0n;
    let byte;
    do {
      byte = this.byte();
      value |= BigInt(byte & 127) << shift;
      shift += 7n;
    } while (byte > 127);
    return BigInt.asUintN(64, value);
  }

  // where the next `length` bytes start
  skip(length) {
    const start = this.at;
    if (!(length >= 0) || length > this.bytes.length - start) throw broken();
    this.at += length;
    return start;
  }

  text(length, encoding) {
    const start = this.skip(length);
    return this.bytes.toString(encoding, start, start + length);
  }

  double() {
    const start = this.skip(8);
    return this.bytes.readDoubleLE(start);
  }

  bigint() {
    const bits = this.varint();
    let value = 0n;
    const start = this.skip(Math.floor(bits / 2) & ~7);
    for (let i = this.at - 1; i >= start; i--) value = (value << 8n) | BigInt(this.bytes[i]);
    return bits % 2 === 1 ? -value : value;
  }

  tag() {
    let tag;
    do tag = this.byte(); while (tag === tags.padding);
    return tag;
  }

  nextIs(wanted) {
    while (this.bytes[this.at] === tags.padding) this.at++;
    if (this.bytes[this.at] !== wanted) return false;
    this.at++;
    return true;
  }

  string() {
    const value = this.value();
    if (typeof value !== "string") throw broken();
    return value;
  }

  value() {
    const value = this.alone();
    // a view comes after the buffer that it looks at
    if (kind(value) === "array_buffer" || kind(value) === "shared_array_buffer") {
      if (this.nextIs(tags.view)) return this.view(value);
    }
    return value;
  }

  keep(object) {
    this.objects.push(object);
    return object;
  }

  // a place for an object that can only be made once its parts are known
  later(make) {
    const id = this.objects.push(undefined) - 1;
    return (this.objects[id] = make());
  }

  alone() {
    const tag = this.tag();
    switch (tag) {
      case tags.count:
        this.varint();
        return this.value();
      case tags.undefined: return undefined;
      case tags.null: return null;
      case tags.true: return true;
      case tags.false: return false;
      case tags.int32: {
        const value = this.varint();
        return value % 2 === 1 ? -(value + 1) / 2 : value / 2;
      }
      case tags.uint32: return this.varint();
      case tags.double: return this.double();
      case tags.bigint: return this.bigint();
      case tags.utf8: return this.text(this.varint(), "utf8");
      case tags.oneByte: return this.text(this.varint(), "latin1");
      case tags.twoByte: return this.text(this.varint(), "utf16le");
      case tags.reference: {
        const object = this.objects[this.varint()];
        if (object === undefined) throw broken();
        return object;
      }
      case tags.object: {
        const object = this.keep({});
        if (this.properties(object, tags.objectEnd) !== this.varint()) throw broken();
        return object;
      }
      case tags.sparse: return this.sparse();
      case tags.dense: return this.dense();
      case tags.date: return this.keep(new Date(this.double()));
      case tags.trueObject: return this.keep(new Boolean(true));
      case tags.falseObject: return this.keep(new Boolean(false));
      case tags.numberObject: return this.keep(new Number(this.double()));
      case tags.bigintObject: return this.keep(Object(this.bigint()));
      case tags.stringObject: return this.later(() => new String(this.string()));
      case tags.regexp:
        return this.later(() => {
          const source = this.string();
          const bits = this.varint();
          return new RegExp(source, regexpFlags.filter((_, bit) => (bits >> bit) & 1).join(""));
        });
      case tags.map: {
        const map = this.keep(new Map());
        let read = 0;
        for (; !this.nextIs(tags.mapEnd); read += 2) {
          const key = this.value();
          map.set(key, this.value());
        }
        if (read !== this.varint()) throw broken();
        return map;
      }
      case tags.set: {
        const set = this.keep(new Set());
        let read = 0;
        for (; !this.nextIs(tags.setEnd); read++) set.add(this.value());
        if (read !== this.varint()) throw broken();
        return set;
      }
      case tags.buffer:
      case tags.resizableBuffer: {
        const length = this.varint();
        const most = tag === tags.buffer ? undefined : { maxByteLength: this.varint() };
        if (most !== undefined && length > most.maxByteLength) throw broken();
        const start = this.skip(length);
        const buffer = new ArrayBuffer(length, most);
        new Uint8Array(buffer).set(this.bytes.subarray(start, start + length));
        return this.keep(buffer);
      }
      case tags.transferredBuffer: {
        const buffer = this.transfers.get(this.varint());
        if (buffer === undefined) throw broken();
        return this.keep(buffer);
      }
      case tags.sharedBuffer: {
        const id = this.varint();
        const give = this.owner._getSharedArrayBufferFromId;
        const buffer = typeof give === "function"
          ? Reflect.apply(give, this.owner, [id])
          : this.transfers.get(id);
        if (buffer === undefined) throw broken();
        return this.keep(buffer);
      }
      case tags.error: return this.error();
      case tags.host: return this.host();
      default:
        // older formats left what they didn't know to the host
        if (this.version >= 13) throw broken();
        this.at--;
        return this.host();
    }
  }

  host() {
    return this.later(() => {
      const read = this.owner._readHostObject;
      if (typeof read !== "function") throw broken();
      const value = Reflect.apply(read, this.owner, []);
      if (value === null || (typeof value !== "object" && typeof value !== "function")) {
        throw new TypeError("readHostObject must return an object");
      }
      return value;
    });
  }

  properties(object, end) {
    let read = 0;
    for (; !this.nextIs(end); read++) {
      const key = this.value();
      if (typeof key !== "string" && typeof key !== "number") throw broken();
      const value = this.value();
      Object.defineProperty(object, key, {
        value, writable: true, enumerable: true, configurable: true,
      });
    }
    return read;
  }

  sparse() {
    const length = this.varint();
    const array = this.keep(new Array(length));
    const read = this.properties(array, tags.sparseEnd);
    if (read !== this.varint() || length !== this.varint()) throw broken();
    return array;
  }

  dense() {
    const length = this.varint();
    if (length > this.bytes.length - this.at) throw broken();
    const array = this.keep(new Array(length));
    for (let i = 0; i < length; i++) {
      if (this.nextIs(tags.hole)) continue;
      const value = this.value();
      if (value === undefined && this.version < 11) continue;
      array[i] = value;
    }
    const read = this.properties(array, tags.denseEnd);
    if (read !== this.varint() || length !== this.varint()) throw broken();
    return array;
  }

  view(buffer) {
    const letter = this.varint();
    const offset = this.varint();
    const length = this.varint();
    const flags = this.version >= 14 ? this.varint() : 0;
    const Kind = views.find(([wanted]) => wanted === letter)?.[1];
    const size = Kind?.BYTES_PER_ELEMENT ?? 1;
    if (
      Kind === undefined || offset > buffer.byteLength || length > buffer.byteLength - offset
      || offset % size !== 0 || length % size !== 0
    ) {
      throw broken();
    }
    return this.keep(flags & 1 ? new Kind(buffer, offset) : new Kind(buffer, offset, length / size));
  }

  error() {
    const id = this.objects.push(undefined) - 1;
    let tag = this.varint();
    const known = errors.find(([letter]) => letter === tag);
    if (known !== undefined) tag = this.varint();
    const Kind = known?.[1] ?? Error;
    let error;
    if (tag === errorParts.message) {
      error = new Kind(this.string());
      tag = this.varint();
    } else {
      error = new Kind();
    }
    if (tag === errorParts.stack) {
      hidden(error, "stack", this.string());
      tag = this.varint();
    } else {
      hidden(error, "stack", undefined);
    }
    this.objects[id] = error;
    if (tag === errorParts.cause) {
      hidden(error, "cause", this.value());
      tag = this.varint();
    }
    if (tag !== errorParts.end) throw broken();
    return error;
  }
}

const writers = new WeakMap();
const readers = new WeakMap();
const of = (states, object) => {
  const state = states.get(object);
  if (state === undefined) throw new TypeError("Illegal invocation");
  return state;
};
const wrongType = (message, code = "ERR_INVALID_ARG_TYPE") =>
  Object.assign(new TypeError(message), { code });
const mustConstruct = (name) =>
  wrongType(
    `Class constructor ${name} cannot be invoked without 'new'`,
    "ERR_CONSTRUCT_CALL_REQUIRED",
  );

function Serializer() {
  if (new.target === undefined) throw mustConstruct("Serializer");
  writers.set(this, new Writer(this));
}

function Deserializer(buffer) {
  if (new.target === undefined) throw mustConstruct("Deserializer");
  if (!ArrayBuffer.isView(buffer)) throw wrongType("buffer must be a TypedArray or a DataView");
  this.buffer = buffer;
  readers.set(this, new Reader(this, buffer));
}

const methods = (Kind, all) => {
  for (const [name, value] of Object.entries(all)) {
    Object.defineProperty(Kind.prototype, name, {
      value, writable: true, enumerable: true, configurable: true,
    });
  }
};

methods(Serializer, {
  writeHeader() {
    const writer = of(writers, this);
    writer.byte(tags.version);
    writer.varint(VERSION);
  },
  writeValue(value) {
    of(writers, this).value(value);
    return true;
  },
  releaseBuffer() {
    return of(writers, this).release();
  },
  transferArrayBuffer(id, buffer) {
    if (kind(buffer) !== "array_buffer") throw wrongType("arrayBuffer must be an ArrayBuffer");
    of(writers, this).transfers.set(buffer, id >>> 0);
  },
  writeUint32(value) {
    of(writers, this).varint(value >>> 0);
  },
  writeUint64(high, low) {
    of(writers, this).uint64((BigInt(high >>> 0) << 32n) | BigInt(low >>> 0));
  },
  writeDouble(value) {
    of(writers, this).double(+value);
  },
  writeRawBytes(source) {
    if (!ArrayBuffer.isView(source)) {
      throw wrongType("source must be a TypedArray or a DataView");
    }
    of(writers, this).raw(Buffer.from(asBytes(source)));
  },
  _setTreatArrayBufferViewsAsHostObjects(value) {
    of(writers, this).hostViews = !!value;
  },
});

// says what node does when the bytes run out
const reading = (name, read) => (self, ...args) => {
  const reader = of(readers, self);
  try {
    return read(reader, ...args);
  } catch (error) {
    throw new Error(`${name}() failed`, { cause: error });
  }
};
const readUint32 = reading("ReadUint32", (reader) => reader.varint());
const readUint64 = reading("ReadUint64", (reader) => reader.uint64());
const readDouble = reading("ReadDouble", (reader) => reader.double());
const readRawBytes = reading("ReadRawBytes", (reader, length) => reader.skip(length));

methods(Deserializer, {
  readHeader() {
    of(readers, this).header();
    return true;
  },
  readValue() {
    return of(readers, this).value();
  },
  getWireFormatVersion() {
    return of(readers, this).version;
  },
  transferArrayBuffer(id, buffer) {
    if (kind(buffer) !== "array_buffer" && kind(buffer) !== "shared_array_buffer") {
      throw wrongType("arrayBuffer must be an ArrayBuffer or SharedArrayBuffer");
    }
    of(readers, this).transfers.set(id >>> 0, buffer);
  },
  readUint32() {
    return readUint32(this);
  },
  readUint64() {
    const value = readUint64(this);
    return [Number(value >> 32n), Number(value & 0xffffffffn)];
  },
  readDouble() {
    return readDouble(this);
  },
  _readRawBytes(length) {
    return readRawBytes(this, Math.trunc(length));
  },
});

internal.addBinding("serdes", () => ({ Serializer, Deserializer }));

// a message between child processes is its length in four bytes, then its value.
// A view is a 0, its kind's place in this list, its length and its bytes, and
// any other host object is a 1 and its properties
const messageViews = [
  Int8Array, Uint8Array, Uint8ClampedArray, Int16Array, Uint16Array, Int32Array, Uint32Array,
  Float32Array, Float64Array, DataView, Buffer, BigInt64Array, BigUint64Array,
  globalThis.Float16Array,
];

function serialize(message) {
  const writer = new Writer({
    _getDataCloneError: Error,
    _writeHostObject(value) {
      if (!ArrayBuffer.isView(value)) {
        writer.varint(1);
        writer.value({ ...value });
        return;
      }
      writer.varint(0);
      const name = viewName(value);
      writer.varint(
        messageViews.findIndex((Kind) =>
          value.constructor === Buffer ? Kind === Buffer : Kind.name === name),
      );
      writer.varint(value.byteLength);
      writer.raw(Buffer.from(asBytes(value)));
    },
  });
  writer.hostViews = true;
  writer.raw(Buffer.alloc(4));
  writer.byte(tags.version);
  writer.varint(VERSION);
  writer.value(message);
  const bytes = writer.release();
  bytes.writeUInt32BE(bytes.length - 4);
  return bytes;
}

function deserialize(bytes) {
  const reader = new Reader({
    _readHostObject() {
      if (reader.varint() === 1) return reader.value();
      const Kind = messageViews[reader.varint()];
      const length = reader.varint();
      const start = reader.skip(length);
      const own = reader.bytes.subarray(start, start + length);
      if (Kind === Buffer) return own;
      return new Kind(new Uint8Array(own).buffer, 0, length / (Kind.BYTES_PER_ELEMENT ?? 1));
    },
  }, bytes);
  reader.header();
  return reader.value();
}

// how an object of node's own is written in a message between threads
const hosts = {
  // its place among the ports that come along
  port: 0,
  // the class to make, and the value that its kDeserialize takes
  rebuilt: 1,
  // it arrives as a plain object
  plain: 2,
  // one of `transferable.natives`, as its name, its module and its parts
  native: 3,
  exception: 4,
};
class ParcelWriter extends Writer {
  memory = [];

  // `letsGo` is for a message that was on its way already, which has nothing in
  // it that the thread still has
  constructor({ others, parts }, letsGo) {
    super({
      _getDataCloneError: refused,
      _getSharedArrayBufferId: (buffer) => this.memory.push(buffer) - 1,
    });
    this.moving = new Set(others);
    this.moved = parts;
    this.letsGo = letsGo;
    this.ports = others.filter((item) => moverOf(item) !== undefined);
  }

  isHost(value) {
    return (
      (modeOf(value) !== undefined && kind(value) === "object")
      || moverOf(value) !== undefined
      || transferable.nativeOf(value) !== undefined
      || value instanceof DOMException
    );
  }

  host(value) {
    this.byte(tags.host);
    const native = transferable.nativeOf(value);
    if (native !== undefined) {
      if (native.moves && !this.moving.has(value) && !this.letsGo) this.refuse(unlisted);
      this.byte(hosts.native);
      this.string(native.name);
      this.string(native.module);
      const parts = native.parts(value);
      if (native.moves) parts.fd = transferable.handOver(parts.fd);
      return this.value(parts);
    }
    if (moverOf(value) !== undefined) {
      const place = this.ports.indexOf(value);
      if (place === -1) this.refuse(unlisted);
      this.byte(hosts.port);
      return this.varint(place);
    }
    const mode = modeOf(value);
    if (mode === undefined) return this.exception(value);
    const { kTransferable, kCloneable, kTransfer, kClone } = transferable;
    const moves = this.moving.has(value) || (this.letsGo && mode & kTransferable);
    if (!moves && !(mode & kCloneable)) {
      this.refuse(mode & kTransferable ? unlisted : "Cannot clone object of unsupported type.");
    }
    const parts = moves
      ? this.moved.get(value) ?? value[kTransfer]()
      : value[kClone]?.();
    if (parts === undefined) {
      this.byte(hosts.plain);
      return this.plain(value);
    }
    this.byte(hosts.rebuilt);
    this.string(parts.deserializeInfo);
    this.value(parts.data);
  }

  exception(value) {
    this.byte(hosts.exception);
    const { name, message, stack, quota, requested } = value;
    this.value(
      value instanceof QuotaExceededError
        ? { message, stack, quota, requested }
        : { name, message, stack },
    );
  }
}

class ParcelReader extends Reader {
  constructor(bytes, ports, memory) {
    super({ _getSharedArrayBufferFromId: (id) => memory[id] }, bytes);
    this.ports = ports;
  }

  host() {
    const how = this.byte();
    if (how === hosts.plain) {
      if (this.byte() !== tags.object) throw broken();
      const object = this.keep({});
      if (this.properties(object, tags.objectEnd) !== this.varint()) throw broken();
      return object;
    }
    return this.later(() => {
      switch (how) {
        case hosts.port: return this.ports[this.varint()];
        case hosts.rebuilt: {
          const info = this.string();
          return rebuilt(this.value(), info);
        }
        case hosts.native: {
          const name = this.string();
          const native = transferable.nativeNamed(name, this.string());
          const parts = this.value();
          if (native.moves) parts.fd = transferable.takeOver(parts.fd);
          return native.from(parts);
        }
        default: return this.exception(this.value());
      }
    });
  }

  exception({ name, message, stack, quota, requested }) {
    const made = name === undefined
      ? new QuotaExceededError(message, {
          ...(quota !== null && { quota }),
          ...(requested !== null && { requested }),
        })
      : new DOMException(message, name);
    hidden(made, "stack", stack);
    return made;
  }
}

// a message between threads as bytes, with the ports and the shared buffers that
// it takes along
function pack(message, items, letsGo = false) {
  const moved = moving(items);
  const writer = new ParcelWriter(moved, letsGo);
  writer.byte(tags.version);
  writer.varint(VERSION);
  writer.value(message);
  for (const buffer of moved.buffers) buffer.transfer(0);
  return { data: writer.release(), ports: writer.ports, memory: writer.memory };
}

function unpack({ data, ports, memory }) {
  const reader = new ParcelReader(new Uint8Array(data), ports, memory);
  reader.header();
  try {
    return reader.value();
  } catch (error) {
    throw error instanceof Unmade ? error.error : error;
  }
}

module.exports = { Serializer, Deserializer, serialize, deserialize, pack, unpack };
