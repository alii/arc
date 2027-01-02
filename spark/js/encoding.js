"use strict";

const {
  typeError,
  rangeError,
  invalidArgType,
  validateString,
  inspect,
} = require("spark:errors");

// the name of the encoding, or undefined if the label isn't one's
const getEncodingFromLabel = native.encodingOf;

function validateOptions(options) {
  if (options !== null && typeof options !== "object" && typeof options !== "function") {
    throw invalidArgType("options", "Object", options);
  }
}

function invalidThis(type) {
  return typeError("ERR_INVALID_THIS", `Value of "this" must be of type ${type}`);
}

const kInspect = Symbol.for("nodejs.util.inspect.custom");

function getConstructorOf(obj) {
  while (obj) {
    const descriptor = Object.getOwnPropertyDescriptor(obj, "constructor");
    if (
      descriptor !== undefined &&
      typeof descriptor.value === "function" &&
      descriptor.value.name !== ""
    ) {
      return descriptor.value;
    }
    obj = Object.getPrototypeOf(obj);
  }
  return null;
}

class TextEncoder {
  #encoding = "utf-8";

  [kInspect](depth, opts) {
    if (typeof depth === "number" && depth < 0) return this;
    const ctor = getConstructorOf(this);
    const obj = {
      __proto__: {
        constructor: ctor === null ? TextEncoder : ctor,
      },
    };
    obj.encoding = this.#encoding;
    return inspect(obj, opts);
  }

  #encode(input) {
    return new Uint8Array(native.encode(`${input}`));
  }

  // `read` counts string positions the way this engine indexes strings
  #encodeInto(src, dest) {
    const [buffer, read] = native.encodeUpTo(src, dest.length);
    const bytes = new Uint8Array(buffer);
    // a detached one takes nothing
    if (bytes.length > 0) dest.set(bytes);
    return { read, written: bytes.length };
  }

  get encoding() {
    return this.#encoding;
  }

  encode(input = "") {
    return this.#encode(input);
  }

  encodeInto(src, dest) {
    validateString(src, "src");
    if (!dest || !(dest instanceof Uint8Array)) {
      throw invalidArgType("dest", "Uint8Array", dest);
    }
    return this.#encodeInto(src, dest);
  }
}

const empty = new Uint8Array(0);

const kDecoder = Symbol("decoder");
const kFlags = Symbol("flags");
const kHandle = Symbol("handle");

class TextDecoder {
  // node marks its decoders this way, and inspect shows it
  [kDecoder] = true;
  #encoding;
  #fatal;
  #ignoreBOM;
  #bomSeen = false;
  // what the last decode call left for the next one, which only the native reads
  #pending;

  constructor(encoding = "utf-8", options = {}) {
    encoding = `${encoding}`;
    validateOptions(options);
    const name = getEncodingFromLabel(encoding);
    // replacement is an encoding, but not one to decode with
    if (name === undefined || name === "replacement") {
      throw rangeError(
        "ERR_ENCODING_NOT_SUPPORTED",
        `The "${name ?? encoding}" encoding is not supported`,
      );
    }
    this.#encoding = name;
    this.#fatal = Boolean(options?.fatal);
    this.#ignoreBOM = Boolean(options?.ignoreBOM);
  }

  static #check(decoder) {
    if (decoder?.[kDecoder] !== true) throw invalidThis("TextDecoder");
  }

  decode(input = empty, options = {}) {
    TextDecoder.#check(this);
    validateOptions(options);
    const stream = Boolean(options?.stream);
    if (
      !ArrayBuffer.isView(input) &&
      !(input instanceof ArrayBuffer) &&
      !(input instanceof SharedArrayBuffer)
    ) {
      throw invalidArgType("input", ["ArrayBuffer", "ArrayBufferView"], input);
    }

    const decoded = native.decode(this.#encoding, this.#pending, input, this.#fatal, stream);
    if (decoded === undefined) {
      this.#pending = undefined;
      this.#bomSeen = false;
      throw typeError(
        "ERR_ENCODING_INVALID_ENCODED_DATA",
        `The encoded data was not valid for encoding ${this.#encoding}`,
      );
    }

    let text = decoded[0];
    this.#pending = decoded[1];
    if (!this.#bomSeen && text !== "") {
      // the others have no byte order to mark
      if (!this.#ignoreBOM && text[0] === "\uFEFF" && this.#encoding.startsWith("utf-")) {
        text = text.slice(1);
      }
      this.#bomSeen = true;
    }
    if (!stream) this.#bomSeen = false;
    return text;
  }

  get encoding() {
    TextDecoder.#check(this);
    return this.#encoding;
  }

  get fatal() {
    TextDecoder.#check(this);
    return this.#fatal;
  }

  get ignoreBOM() {
    TextDecoder.#check(this);
    return this.#ignoreBOM;
  }

  [kInspect](depth, opts) {
    TextDecoder.#check(this);
    if (typeof depth === "number" && depth < 0) return this;
    const constructor = getConstructorOf(this) || TextDecoder;
    const obj = { __proto__: { constructor } };
    obj.encoding = this.encoding;
    obj.fatal = this.fatal;
    obj.ignoreBOM = this.ignoreBOM;
    if (opts.showHidden) {
      // how node holds the options for icu, whose converter is the handle
      obj[kFlags] = (this.fatal ? 2 : 0) | (this.ignoreBOM ? 4 : 0);
      obj[kHandle] = undefined;
    }
    return `${constructor.name} ${inspect(obj)}`;
  }
}

// node has the methods and getters of both enumerable, as a browser does
function describe(constructor, names) {
  for (const name of names) {
    Object.defineProperty(constructor.prototype, name, { enumerable: true });
  }
  Object.defineProperty(constructor.prototype, Symbol.toStringTag, {
    configurable: true,
    value: constructor.name,
  });
}
describe(TextEncoder, ["encode", "encodeInto", "encoding"]);
describe(TextDecoder, ["decode", "encoding", "fatal", "ignoreBOM"]);

module.exports = { TextEncoder, TextDecoder, getEncodingFromLabel };
