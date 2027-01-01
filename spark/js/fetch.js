"use strict";

// fetch, Headers, FormData, Request and Response, written to the fetch
// standard. Where the standard leaves a choice, and in the wording of errors,
// they do what undici does, which is the fetch node comes with. The embedder
// does the networking. We number a request and ask for its status and headers,
// then for its body a piece at a time, so a body that never ends (a stream of
// events) costs nothing extra. Redirects, aborting and decompressing happen
// here

const internal = require("spark:internal");
const { inspect } = require("spark:errors");
const { AbortController, AbortSignal } = require("spark:dom_events");
const { TextEncoder, TextDecoder } = require("spark:encoding");
const { Blob, File, bytesOf, resolveObjectURL } = require("spark:blob");
const { Buffer } = require("node:buffer");
const { URL, URLSearchParams } = require("node:url");
const { isArrayBuffer, isProxy, isUint8Array } = internal.find("internal/util/types");
const { markTransferMode } = internal.transferable;

// The streams are big, and a program that only makes a Headers or a FormData
// has no use for them. So these load them when something does
let streams;
let webStreams;
const nodeStream = () => (streams ??= require("node:stream"));
const webStream = () => (webStreams ??= require("node:stream/web"));

const kInspect = Symbol.for("nodejs.util.inspect.custom");
// pass this to a constructor to make an object we fill in afterwards
const kMake = Symbol("make");
// undici's name for the url that relative ones start from, which a program
// that acts as a page sets
const kGlobalOrigin = Symbol.for("undici.globalOrigin.1");
const encoder = new TextEncoder();
const decoder = new TextDecoder();

// ---- what webidl does with arguments

const isObject = (value) =>
  (typeof value === "object" && value !== null) || typeof value === "function";

function illegalInvocation() {
  const error = new TypeError("Illegal invocation");
  error.code = "ERR_INVALID_THIS";
  return error;
}

function argumentsRequired(context, min, found) {
  if (found >= min) return;
  throw new TypeError(
    `${context}: ${min} argument${min === 1 ? "" : "s"} required, but${found ? " only" : ""} ${found} found.`,
  );
}

// how an error shows the value it's about
function shown(value) {
  if (typeof value === "string") return `"${value}"`;
  if (typeof value === "bigint") return `${value}n`;
  return isObject(value) ? inspect(value) : String(value);
}

// The converters take a value, and then whose argument it is and what it's
// called, both for the error

function domString(value, where, what) {
  if (typeof value === "symbol") {
    throw new TypeError(
      `${where}: ${what} is a symbol, which cannot be converted to a DOMString.`,
    );
  }
  return String(value);
}

// a string whose every character fits in one byte
function byteString(value, where, what) {
  if (typeof value === "symbol") {
    throw new TypeError(
      `${where}: ${what} is a symbol, which cannot be converted to a ByteString.`,
    );
  }
  const string = String(value);
  const at = string.search(/[^\0-\xff]/);
  if (at !== -1) {
    throw new TypeError(
      `Cannot convert argument to a ByteString because the character at index ${at} has a value of ${string.charCodeAt(at)} which is greater than 255.`,
    );
  }
  return string;
}

// replaces any lone surrogate
const scalarString = (value) => `${value}`.toWellFormed();

const oneOf =
  (...allowed) =>
  (value, where, what) => {
    value = domString(value, where, what);
    if (!allowed.includes(value)) {
      throw new TypeError(
        `${where}: ${value} is not an accepted type. Expected one of ${allowed.join(", ")}.`,
      );
    }
    return value;
  };

function sequence(convert, value, where, what, iterate = value?.[Symbol.iterator]) {
  if (!isObject(value)) {
    throw new TypeError(`${where}: ${what} (${shown(value)}) is not iterable.`);
  }
  const iterator = iterate?.call(value);
  if (typeof iterator?.next !== "function") {
    throw new TypeError(`${where}: ${what} is not iterable.`);
  }
  const items = [];
  for (;;) {
    const { done, value: item } = iterator.next();
    if (done) return items;
    items.push(convert(item, where, `${what}[${items.length}]`));
  }
}

const isBufferSource = (value) =>
  isArrayBuffer(value) || (ArrayBuffer.isView(value) && isArrayBuffer(value.buffer));

function bodyInit(value, where, what) {
  if (typeof value === "string") return value.toWellFormed();
  const kept =
    value instanceof Blob ||
    isBufferSource(value) ||
    value instanceof FormData ||
    value instanceof URLSearchParams ||
    value?.[Symbol.asyncIterator] ||
    value instanceof webStream().ReadableStream;
  return kept ? value : domString(value, where, what);
}

function abortSignal(value) {
  if (value === null || value instanceof AbortSignal) return value;
  throw new TypeError(
    `RequestInit: Expected signal ("${shown(value)}") to be an instance of AbortSignal.`,
  );
}

// turns what can be given as headers into pairs of a name and a value
function headersInit(init, where, what) {
  if (!isObject(init)) {
    throw new TypeError(
      "Headers constructor: Argument 1 could not be converted to one of: sequence<sequence<ByteString>>, record<ByteString, ByteString>.",
    );
  }
  const iterate = init[Symbol.iterator];
  if (iterate === Headers.prototype.entries && isHeaders(init)) {
    return listOf(init).pairs();
  }
  if (typeof iterate === "function") {
    const pair = (value, where, what) => sequence(byteString, value, where, what);
    return sequence(pair, init, where, what, iterate);
  }
  const pairs = [];
  // like undici, take every own key of a plain object, enumerable or not
  const proxy = isProxy(init);
  for (const key of Reflect.ownKeys(init)) {
    if (proxy && !Reflect.getOwnPropertyDescriptor(init, key)?.enumerable) continue;
    const name = byteString(key, where, proxy ? what : `Key ${shown(key)} in ${what}`);
    pairs.push([
      name,
      byteString(init[key], where, proxy ? what : `${what}[${shown(key)}]`),
    ]);
  }
  return pairs;
}

// reads the keys of an options object that `converters` has. They are in
// alphabetical order there, the order webidl reads them in. Undici doesn't say
// whose options they are, so neither do we
function dictionary(converters, options) {
  if (options !== undefined && options !== null && !isObject(options)) {
    throw new TypeError(
      `undefined: Expected ${String(options)} to be one of: Null, Undefined, Object.`,
    );
  }
  const read = {};
  for (const key of Object.keys(converters)) {
    const value = options?.[key];
    if (value === undefined) continue;
    read[key] = converters[key](value, "undefined", `undefined.${key}`);
  }
  return read;
}

const REFERRER_POLICIES = [
  "no-referrer",
  "no-referrer-when-downgrade",
  "same-origin",
  "origin",
  "strict-origin",
  "origin-when-cross-origin",
  "strict-origin-when-cross-origin",
  "unsafe-url",
];

const requestInit = {
  body: (value, where, what) => (value === null ? null : bodyInit(value, where, what)),
  cache: oneOf(
    "default",
    "no-store",
    "reload",
    "no-cache",
    "force-cache",
    "only-if-cached",
  ),
  credentials: oneOf("omit", "same-origin", "include"),
  duplex: oneOf("half"),
  headers: headersInit,
  integrity: domString,
  keepalive: Boolean,
  method: byteString,
  mode: oneOf("navigate", "same-origin", "no-cors", "cors"),
  priority: oneOf("high", "low", "auto"),
  redirect: oneOf("follow", "manual", "error"),
  referrer: scalarString,
  referrerPolicy: oneOf("", ...REFERRER_POLICIES),
  signal: abortSignal,
  window: (value) => value,
};

const responseInit = {
  headers: headersInit,
  // an unsigned short
  status: (value) => Number(value) & 0xffff,
  statusText: byteString,
};

// makes these names of a class enumerable, as webidl wants them
function enumerable(holder, names) {
  for (const name of names) Object.defineProperty(holder, name, { enumerable: true });
}

function tagged(prototype, name) {
  Object.defineProperty(prototype, Symbol.toStringTag, { value: name, configurable: true });
}

// adds what every webidl iterable has. `pairsOf` gives the pairs an object has
// at the time, since an iterator sees what is added while it runs
function iterable(name, { prototype }, pairsOf) {
  class Iterator {
    #target;
    #pick;
    #at = 0;

    constructor(target, pick) {
      this.#target = target;
      this.#pick = pick;
    }

    next() {
      if (!isObject(this) || !(#target in this)) {
        throw new TypeError(
          `'next' called on an object that does not implement interface ${name} Iterator.`,
        );
      }
      const pair = pairsOf(this.#target)[this.#at];
      if (pair === undefined) return { value: undefined, done: true };
      this.#at++;
      return { value: this.#pick(pair), done: false };
    }
  }
  delete Iterator.prototype.constructor;
  Object.setPrototypeOf(
    Iterator.prototype,
    Object.getPrototypeOf(Object.getPrototypeOf([][Symbol.iterator]())),
  );
  tagged(Iterator.prototype, `${name} Iterator`);
  enumerable(Iterator.prototype, ["next"]);

  const over = (target, pick) => {
    pairsOf(target);
    return new Iterator(target, pick);
  };
  const methods = {
    keys() {
      return over(this, (pair) => pair[0]);
    },
    values() {
      return over(this, (pair) => pair[1]);
    },
    entries() {
      return over(this, (pair) => [...pair]);
    },
    forEach(callback, thisArg = globalThis) {
      pairsOf(this);
      argumentsRequired(`${name}.forEach`, 1, arguments.length);
      if (typeof callback !== "function") {
        throw new TypeError(
          `Failed to execute 'forEach' on '${name}': parameter 1 is not of type 'Function'.`,
        );
      }
      for (const [key, value] of over(this, (pair) => pair)) {
        callback.call(thisArg, value, key, this);
      }
    },
  };
  Object.assign(prototype, methods);
  Object.defineProperty(prototype, Symbol.iterator, {
    value: methods.entries,
    writable: true,
    configurable: true,
  });
}

// ---- Headers

const TOKEN = /^[!#$%&'*+\-.^_`|~0-9A-Za-z]+$/;

const trimmed = (value) => value.replace(/^[\t\n\r ]+|[\t\n\r ]+$/g, "");

function checkedName(where, name) {
  name = byteString(name, where, "name");
  if (!TOKEN.test(name)) {
    throw new TypeError(`${where}: "${name}" is an invalid header name.`);
  }
  return name;
}

function checkedValue(where, value) {
  if (/[\0\r\n]/.test(value)) {
    throw new TypeError(`${where}: "${value}" is an invalid header value.`);
  }
  return value;
}

// the headers of a request or a response. A name keeps the letters it first
// came with, for sending and showing it
class HeaderList {
  // lower-case name -> { name, value }, with the values of a name as one
  #entries = new Map();
  #cookies = [];
  #sorted;

  copy() {
    const list = new HeaderList();
    list.#entries = new Map(this.#entries);
    list.#cookies = [...this.#cookies];
    list.#sorted = this.#sorted;
    return list;
  }

  has(name) {
    return this.#entries.has(name.toLowerCase());
  }

  get(name) {
    return this.#entries.get(name.toLowerCase())?.value ?? null;
  }

  append(name, value) {
    const key = name.toLowerCase();
    const old = this.#entries.get(key);
    this.#sorted = undefined;
    this.#entries.set(
      key,
      old === undefined
        ? { name, value }
        : { name: old.name, value: old.value + (key === "cookie" ? "; " : ", ") + value },
    );
    if (key === "set-cookie") this.#cookies.push(value);
  }

  // append, unless the name is there
  add(name, value) {
    if (!this.has(name)) this.append(name, value);
  }

  set(name, value) {
    const key = name.toLowerCase();
    this.#sorted = undefined;
    this.#entries.set(key, { name, value });
    if (key === "set-cookie") this.#cookies = [value];
  }

  delete(name) {
    const key = name.toLowerCase();
    this.#sorted = undefined;
    this.#entries.delete(key);
    if (key === "set-cookie") this.#cookies = [];
  }

  get cookies() {
    return [...this.#cookies];
  }

  // in the order they were added, with each cookie by itself
  pairs() {
    return [...this.#entries.values()].flatMap(({ name, value }) =>
      name.toLowerCase() === "set-cookie"
        ? this.#cookies.map((cookie) => [name, cookie])
        : [[name, value]],
    );
  }

  // in lower case by name, as scripts see them
  sorted() {
    this.#sorted ??= [...this.#entries.keys()]
      .sort()
      .flatMap((key) =>
        key === "set-cookie"
          ? this.#cookies.map((cookie) => [key, cookie])
          : [[key, this.#entries.get(key).value]],
      );
    return this.#sorted;
  }

  toObject() {
    return Object.fromEntries(
      [...this.#entries.values()].map(({ name, value }) => [name, value]),
    );
  }
}

let isHeaders;
let listOf;
let guardOf;
let headersOver;

class Headers {
  #list;
  // "immutable" for the headers of what came from the network
  #guard = "none";

  constructor(init = undefined) {
    markTransferMode(this, false, false);
    if (init === kMake) return;
    this.#list = new HeaderList();
    if (init !== undefined) {
      fill(this.#list, headersInit(init, "Headers constructor", "init"));
    }
  }

  append(name, value) {
    const list = listOf(this);
    argumentsRequired("Headers.append", 2, arguments.length);
    name = byteString(name, "Headers.append", "name");
    value = trimmed(byteString(value, "Headers.append", "value"));
    checkedName("Headers.append", name);
    checkedValue("Headers.append", value);
    this.#writable();
    list.append(name, value);
  }

  delete(name) {
    const list = listOf(this);
    argumentsRequired("Headers.delete", 1, arguments.length);
    name = checkedName("Headers.delete", name);
    this.#writable();
    list.delete(name);
  }

  get(name) {
    const list = listOf(this);
    argumentsRequired("Headers.get", 1, arguments.length);
    return list.get(checkedName("Headers.get", name));
  }

  has(name) {
    const list = listOf(this);
    argumentsRequired("Headers.has", 1, arguments.length);
    return list.has(checkedName("Headers.has", name));
  }

  set(name, value) {
    const list = listOf(this);
    argumentsRequired("Headers.set", 2, arguments.length);
    name = byteString(name, "Headers.set", "name");
    value = trimmed(byteString(value, "Headers.set", "value"));
    checkedName("Headers.set", name);
    checkedValue("Headers.set", value);
    this.#writable();
    list.set(name, value);
  }

  getSetCookie() {
    return listOf(this).cookies;
  }

  [kInspect](depth, options, inspect) {
    const headers = this.#list.toObject();
    return `Headers ${inspect(headers, { ...options, depth: options.depth ?? depth })}`;
  }

  #writable() {
    if (this.#guard === "immutable") throw new TypeError("immutable");
  }

  static {
    isHeaders = (value) => isObject(value) && #list in value;
    listOf = (headers) => {
      if (!isHeaders(headers)) throw illegalInvocation();
      return headers.#list;
    };
    guardOf = (headers) => headers.#guard;
    headersOver = (list, guard) => {
      const headers = new Headers(kMake);
      headers.#list = list;
      headers.#guard = guard;
      return headers;
    };
  }
}

function fill(list, pairs) {
  for (const pair of pairs) {
    if (pair.length !== 2) {
      throw new TypeError(
        `Headers constructor: expected name/value pair to be length 2, found ${pair.length}.`,
      );
    }
    const value = trimmed(pair[1]);
    list.append(checkedName("Headers.append", pair[0]), checkedValue("Headers.append", value));
  }
}

iterable("Headers", Headers, (headers) => listOf(headers).sorted());
tagged(Headers.prototype, "Headers");
enumerable(Headers.prototype, ["append", "delete", "get", "has", "set", "getSetCookie"]);

// ---- FormData

let entriesOf;
let boundaryOf;
let formOver;

class FormData {
  // [name, text or File] pairs in the order they were added
  #entries = [];
  #boundary;

  constructor(form = undefined) {
    markTransferMode(this, false, false);
    if (form !== undefined) {
      throw new TypeError(
        "FormData constructor: Argument 1 could not be converted to: undefined.",
      );
    }
  }

  append(name, value, filename = undefined) {
    const entries = entriesOf(this);
    argumentsRequired("FormData.append", 2, arguments.length);
    entries.push(formEntry("FormData.append", arguments));
  }

  delete(name) {
    const entries = entriesOf(this);
    argumentsRequired("FormData.delete", 1, arguments.length);
    name = scalarString(name);
    this.#entries = entries.filter((entry) => entry[0] !== name);
  }

  get(name) {
    const entries = entriesOf(this);
    argumentsRequired("FormData.get", 1, arguments.length);
    name = scalarString(name);
    return entries.find((entry) => entry[0] === name)?.[1] ?? null;
  }

  getAll(name) {
    const entries = entriesOf(this);
    argumentsRequired("FormData.getAll", 1, arguments.length);
    name = scalarString(name);
    return entries.filter((entry) => entry[0] === name).map((entry) => entry[1]);
  }

  has(name) {
    const entries = entriesOf(this);
    argumentsRequired("FormData.has", 1, arguments.length);
    name = scalarString(name);
    return entries.some((entry) => entry[0] === name);
  }

  set(name, value, filename = undefined) {
    const entries = entriesOf(this);
    argumentsRequired("FormData.set", 2, arguments.length);
    const entry = formEntry("FormData.set", arguments);
    const at = entries.findIndex((existing) => existing[0] === entry[0]);
    if (at === -1) {
      entries.push(entry);
    } else {
      entries[at] = entry;
      this.#entries = entries.filter(
        (existing, i) => i <= at || existing[0] !== entry[0],
      );
    }
  }

  [kInspect](depth, options, inspect) {
    const form = { __proto__: null };
    for (const [name, value] of this.#entries) {
      form[name] = name in form ? [].concat(form[name], value) : value;
    }
    const text = inspect(form, { ...options, depth: options.depth ?? depth });
    return `FormData ${text.slice(text.indexOf("]") + 2)}`;
  }

  static {
    entriesOf = (form) => {
      if (!isObject(form) || !(#entries in form)) throw illegalInvocation();
      return form.#entries;
    };
    // stays the same for a form, and can't be guessed, as a value that has it
    // would end the part it's in
    boundaryOf = (form) => {
      const { randomInt } = internal.find("internal/crypto/random");
      form.#boundary ??= `----formdata-undici-0${`${randomInt(1e11)}`.padStart(11, "0")}`;
      return form.#boundary;
    };
    formOver = (entries) => {
      const form = new FormData();
      form.#entries = entries;
      return form;
    };
  }
}

iterable("FormData", FormData, entriesOf);
tagged(FormData.prototype, "FormData");
enumerable(FormData.prototype, ["append", "delete", "get", "getAll", "has", "set"]);

// the entry for the arguments of append or set. Giving a file's name, even
// undefined, says that the value is a file
function formEntry(where, given) {
  const [name, value, filename] = given;
  if (given.length < 3 && !(value instanceof Blob)) {
    return [scalarString(name), scalarString(value)];
  }
  if (!(value instanceof Blob)) {
    throw new TypeError(
      `${where}: Expected value ("${shown(value)}") to be an instance of Blob.`,
    );
  }
  return [scalarString(name), asFile(value, filename)];
}

function asFile(blob, filename) {
  const { type, lastModified } = blob;
  if (filename !== undefined) {
    return new File([blob], scalarString(filename), { type, lastModified });
  }
  return blob instanceof File ? blob : new File([blob], "blob", { type });
}

// a form as multipart/form-data. The parts go into a blob, which doesn't copy
// the files
function multipart(form, boundary) {
  const prefix = `--${boundary}\r\nContent-Disposition: form-data`;
  const escaped = (text) =>
    text.replace(/\n/g, "%0A").replace(/\r/g, "%0D").replace(/"/g, "%22");
  const lineFeeds = (text) => text.replace(/\r?\n|\r/g, "\r\n");
  const parts = [];
  for (const [name, value] of entriesOf(form)) {
    const head = `${prefix}; name="${escaped(lineFeeds(name))}"`;
    if (typeof value === "string") {
      parts.push(`${head}\r\n\r\n${lineFeeds(value)}\r\n`);
    } else {
      const filename = value.name ? `; filename="${escaped(value.name)}"` : "";
      const type = value.type || "application/octet-stream";
      parts.push(`${head}${filename}\r\nContent-Type: ${type}\r\n\r\n`, value, "\r\n");
    }
  }
  parts.push(`--${boundary}--\r\n`);
  return new Blob(parts);
}

function badForm(reason) {
  return new TypeError("Failed to parse body as FormData.", {
    cause: new TypeError(reason),
  });
}

// the entries of a multipart/form-data body, which is a Buffer
function parsedParts(input, boundary) {
  if (boundary === null) throw badForm("missing boundary in content-type header");
  const line = Buffer.from(`--${boundary}`);
  const next = Buffer.from(`\r\n--${boundary}`);
  const entries = [];
  let at = input.indexOf(line);
  if (at === -1) throw badForm("no boundary found in multipart body");
  for (;;) {
    at += line.length;
    // the last boundary has two dashes after it
    if (input[at] === 0x2d && input[at + 1] === 0x2d) return entries;
    if (input[at] !== 0x0d || input[at + 1] !== 0x0a) throw badForm("expected CRLF");
    const head = partHead(input, at + 2);
    const end = input.indexOf(next, head.end);
    if (end === -1) throw badForm("expected boundary after body");
    let content = input.subarray(head.end, end);
    if (head.encoding === "base64") content = Buffer.from(content.toString(), "base64");
    entries.push([head.name, partValue(head, content)]);
    at = end + 2;
  }
}

function partValue({ filename, type }, content) {
  if (filename === null) return new TextDecoder("utf-8", { ignoreBOM: true }).decode(content);
  if (/[^\0-\x7f]/.test(type)) type = "";
  return new File([content], filename, { type });
}

// reads the headers of a part, which starts at `at`, and where they end
function partHead(input, at) {
  const head = { name: null, filename: null, type: "text/plain", encoding: null, end: 0 };
  for (;;) {
    const end = input.indexOf("\r\n", at);
    if (end === -1) throw badForm("expected CRLF");
    const line = input.latin1Slice(at, end);
    at = end + 2;
    if (line === "") {
      if (head.name === null) throw badForm("header name is null");
      head.end = at;
      return head;
    }
    if (/[\r\n]/.test(line)) throw badForm("expected CRLF");
    const header = /^[ \t]*([^: \t]+)[ \t]*:[ \t]*(.*?)[ \t]*$/.exec(line);
    if (header === null || !TOKEN.test(header[1])) {
      throw badForm("header name does not match the field-name token production");
    }
    const name = header[1].toLowerCase();
    if (name === "content-disposition") Object.assign(head, disposition(header[2]));
    if (name === "content-type") head.type = header[2];
    if (name === "content-transfer-encoding") head.encoding = header[2];
  }
}

// one `; name=value` of a content-disposition header. The value is in utf-8 and
// quoted, or a token, or has its encoding in front if there's a star
const ATTRIBUTE =
  /;?[ \t]*([!#$%&'+\-.0-9A-Z^_`a-z{|}~]+)(?:\*=[ \t]*([^ ;]*)|=[ \t]*(?:"([^"]*)"|([!#$%&'*+\-.0-9A-Z^_`a-z{|}~]*)))/y;

function disposition(text) {
  if (!/^form-data(?![!#$%&'*+\-.0-9A-Z^_`a-z{|}~])/i.test(text)) {
    throw badForm("expected form-data for content-disposition header");
  }
  const utf8 = (bytes) => decoder.decode(Buffer.from(bytes, "latin1"));
  const found = { name: null, filename: null };
  let extended = false;
  let read = "form-data".length;
  for (;;) {
    ATTRIBUTE.lastIndex = read;
    const attribute = ATTRIBUTE.exec(text);
    if (attribute === null) break;
    read = ATTRIBUTE.lastIndex;
    const [, key, encoded, quoted, token] = attribute;
    const name = key.toLowerCase();
    let value;
    if (encoded !== undefined) {
      if (!/^utf-8/i.test(encoded)) throw badForm("unknown encoding, expected utf-8''");
      value = decodeURIComponent(utf8(encoded.slice("utf-8''".length)));
    } else if (quoted !== undefined) {
      value = utf8(quoted)
        .replace(/%0A/gi, "\n")
        .replace(/%0D/gi, "\r")
        .replace(/%22/g, '"');
    } else {
      value = utf8(token);
    }
    if (name === "name") found.name = value;
    // the encoded name of a file wins over the other
    if (name === "filename" && (encoded !== undefined || !extended)) {
      found.filename = value;
      extended = encoded !== undefined;
    }
  }
  if (!/^;?[ \t]*$/.test(text.slice(read))) throw badForm("expected CRLF");
  if (found.name === null) {
    throw badForm("name attribute is required in content-disposition header");
  }
  return found;
}

// ---- bodies

// A body has the stream to read it from, and its source if we can make that
// stream again: bytes or a blob

function joined(chunks) {
  let size = 0;
  for (const chunk of chunks) size += chunk.byteLength;
  const all = new Uint8Array(size);
  let at = 0;
  for (const chunk of chunks) {
    all.set(chunk, at);
    at += chunk.byteLength;
  }
  return all;
}

// Every source object and strategy we give a stream has no prototype, so that
// nothing a script puts on Object.prototype gets in
function streamOf(bytes) {
  const { ReadableStream } = webStream();
  return new ReadableStream({
    __proto__: null,
    type: "bytes",
    pull(controller) {
      // the stream takes the buffer with it, and the source has to stay
      if (bytes.byteLength > 0) controller.enqueue(bytes.slice());
      controller.close();
      controller.byobRequest?.respond(0);
    },
  });
}

const bodyOver = (source) => ({
  stream: source instanceof Blob ? source.stream() : streamOf(source),
  source,
});

// turns what a request or response is given as its body into one, and into the
// content type that goes with it
function extractBody(object, keepalive = false) {
  if (typeof object === "string") {
    return [bodyOver(encoder.encode(object)), "text/plain;charset=UTF-8"];
  }
  if (object instanceof URLSearchParams) {
    return [
      bodyOver(encoder.encode(object.toString())),
      "application/x-www-form-urlencoded;charset=UTF-8",
    ];
  }
  if (object instanceof Blob) return [bodyOver(object), object.type || null];
  if (object instanceof FormData) {
    const boundary = boundaryOf(object);
    return [
      bodyOver(multipart(object, boundary)),
      `multipart/form-data; boundary=${boundary}`,
    ];
  }
  if (isArrayBuffer(object)) return [bodyOver(new Uint8Array(object).slice()), null];
  if (ArrayBuffer.isView(object)) {
    const { buffer, byteOffset, byteLength } = object;
    return [bodyOver(new Uint8Array(buffer, byteOffset, byteLength).slice()), null];
  }
  if (keepalive) throw new TypeError("keepalive");
  if (nodeStream().isDisturbed(object) || object.locked) {
    throw new TypeError("Response body object should not be disturbed or locked");
  }
  const { ReadableStream, TransformStream } = webStream();
  const stream =
    object instanceof ReadableStream
      ? object
      : ReadableStream.from(object).pipeThrough(
          new TransformStream({
            __proto__: null,
            transform(chunk, controller) {
              const bytes = isUint8Array(chunk) ? chunk : Buffer.from(chunk);
              if (bytes.byteLength > 0) controller.enqueue(bytes);
            },
          }),
        );
  return [{ stream, source: null }, null];
}

const unusable = (body) =>
  body !== null && (body.stream.locked || nodeStream().isDisturbed(body.stream));

function clonedBody(body) {
  if (body === null) return null;
  const { readableStreamTee } = internal.find("internal/webstreams/readablestream");
  const [mine, theirs] = readableStreamTee(body.stream, true);
  body.stream = mine;
  return { stream: theirs, source: body.source };
}

async function readAll(reader) {
  const chunks = [];
  for (;;) {
    const { done, value } = await reader.read();
    if (done) return joined(chunks);
    if (!isUint8Array(value)) throw new TypeError("Received non-Uint8Array chunk");
    chunks.push(value);
  }
}

// the type that the content-type headers come to, or null. The last one that
// is a type counts, and the same type again keeps the charset it had
function mimeTypeOf(headers) {
  const value = headers.get("content-type");
  if (value === null) return null;
  const { MIMEType } = internal.find("internal/mime");
  let last = null;
  let charset = null;
  for (const part of value.match(/(?:"(?:\\[^]|[^"\\])*(?:"|\\?$)|[^",])+/g) ?? []) {
    const type = MIMEType.parse(part);
    if (type === null || type.essence === "*/*") continue;
    if (type.essence !== last?.essence) {
      charset = type.params.get("charset");
    } else if (charset !== null && !type.params.has("charset")) {
      type.params.set("charset", charset);
    }
    last = type;
  }
  return last;
}

function parsedForm(bytes, type) {
  if (type?.essence === "multipart/form-data") {
    return formOver(parsedParts(Buffer.from(bytes.buffer), type.params.get("boundary")));
  }
  if (type?.essence === "application/x-www-form-urlencoded") {
    const text = new TextDecoder("utf-8", { ignoreBOM: true }).decode(bytes);
    return formOver([...new URLSearchParams(text)]);
  }
  throw new TypeError(
    'Content-Type was not one of "multipart/form-data" or "application/x-www-form-urlencoded".',
  );
}

// reads a body to its end and turns its bytes into what was asked for
async function consumed(object, stateOf, convert) {
  const state = stateOf(object);
  if (unusable(state.body)) {
    throw new TypeError("Body is unusable: Body has already been read");
  }
  const bytes =
    state.body === null
      ? new Uint8Array(0)
      : await readAll(state.body.stream.getReader());
  return convert(bytes, state);
}

// the methods that requests and responses share. `stateOf` gives an object's
// state, and throws if it isn't one of theirs
const bodyMethods = (stateOf) => ({
  blob() {
    return consumed(
      this,
      stateOf,
      (bytes, { headers }) => new Blob([bytes], { type: mimeTypeOf(headers) ?? "" }),
    );
  },
  arrayBuffer() {
    return consumed(this, stateOf, (bytes) => bytes.buffer);
  },
  text() {
    return consumed(this, stateOf, (bytes) => decoder.decode(bytes));
  },
  json() {
    return consumed(this, stateOf, (bytes) => JSON.parse(decoder.decode(bytes)));
  },
  formData() {
    return consumed(this, stateOf, (bytes, { headers }) =>
      parsedForm(bytes, mimeTypeOf(headers)),
    );
  },
  bytes() {
    return consumed(this, stateOf, (bytes) => bytes);
  },
  textStream() {
    const { body } = stateOf(this);
    if (unusable(body)) {
      throw new TypeError("Body is unusable: Body has already been read");
    }
    const { ReadableStream, TextDecoderStream } = webStream();
    if (body !== null) return body.stream.pipeThrough(new TextDecoderStream());
    return new ReadableStream({
      __proto__: null,
      start(controller) {
        controller.close();
      },
    });
  },
});

// ---- Response

const NULL_BODY_STATUS = [101, 204, 205, 304];
const REDIRECT_STATUS = [301, 302, 303, 307, 308];

let responseOver;
let responseState;

class Response {
  #state;
  #headers;

  static error() {
    return responseOver(newResponse({ type: "error", status: 0 }), "immutable");
  }

  static json(data, init = undefined) {
    argumentsRequired("Response.json", 1, arguments.length);
    init = dictionary(responseInit, init);
    const text = JSON.stringify(data);
    if (text === undefined) throw new TypeError("Value is not JSON serializable");
    const response = responseOver(newResponse({}), "response");
    const [body] = extractBody(text);
    response.#begin(init, body, "application/json");
    return response;
  }

  static redirect(url, status = 302) {
    argumentsRequired("Response.redirect", 1, arguments.length);
    url = scalarString(url);
    status = responseInit.status(status);
    const { href } = parsedUrl(url);
    if (!REDIRECT_STATUS.includes(status)) {
      throw new RangeError(`Invalid status code ${status}`);
    }
    const state = newResponse({ status });
    state.headers.append("location", href);
    return responseOver(state, "immutable");
  }

  constructor(body = null, init = undefined) {
    markTransferMode(this, false, false);
    if (body === kMake) return;
    if (body !== null) body = bodyInit(body, "Response", "body");
    init = dictionary(responseInit, init);
    this.#state = newResponse({});
    this.#headers = headersOver(this.#state.headers, "response");
    this.#begin(init, ...(body === null ? [null, null] : extractBody(body)));
  }

  // what is left to do once the arguments are read
  #begin(init, body, type) {
    const state = this.#state;
    const { status = 200, statusText = "", headers } = init;
    if (status < 200 || status > 599) {
      throw new RangeError(
        'init["status"] must be in the range of 200 to 599, inclusive.',
      );
    }
    if (!/^[\t\x20-\x7e\x80-\xff]*$/.test(statusText)) {
      throw new TypeError("Invalid statusText");
    }
    state.status = status;
    state.statusText = statusText;
    if (headers !== undefined) fill(state.headers, headers);
    if (body === null) return;
    if (NULL_BODY_STATUS.includes(status)) {
      throw new TypeError(
        `Response constructor: Invalid response status code ${status}`,
      );
    }
    state.body = body;
    if (type !== null) state.headers.add("content-type", type);
  }

  get type() {
    return responseState(this).type;
  }

  get url() {
    const url = responseState(this).urls.at(-1);
    return url === undefined ? "" : withoutHash(url);
  }

  get redirected() {
    return responseState(this).urls.length > 1;
  }

  get status() {
    return responseState(this).status;
  }

  get ok() {
    const { status } = responseState(this);
    return status >= 200 && status <= 299;
  }

  get statusText() {
    return responseState(this).statusText;
  }

  get headers() {
    responseState(this);
    return this.#headers;
  }

  get body() {
    return responseState(this).body?.stream ?? null;
  }

  get bodyUsed() {
    const { body } = responseState(this);
    return body !== null && nodeStream().isDisturbed(body.stream);
  }

  clone() {
    const state = responseState(this);
    if (unusable(state.body)) {
      throw new TypeError("Response.clone: Body has already been consumed.");
    }
    const copy = { ...state, headers: state.headers.copy(), body: clonedBody(state.body) };
    return responseOver(copy, guardOf(this.#headers));
  }

  [kInspect](depth, options, inspect) {
    if (options.depth === null) options = { ...options, depth: 2 };
    const fields = {
      status: this.status,
      statusText: this.statusText,
      headers: this.headers,
      body: this.body,
      bodyUsed: this.bodyUsed,
      ok: this.ok,
      redirected: this.redirected,
      type: this.type,
      url: this.url,
    };
    return `Response ${inspect(fields, { ...options, depth: options.depth ?? depth })}`;
  }

  static {
    responseState = (response) => {
      if (!isObject(response) || !(#state in response)) throw illegalInvocation();
      return response.#state;
    };
    responseOver = (state, guard) => {
      const response = new Response(kMake);
      response.#state = state;
      response.#headers = headersOver(state.headers, guard);
      return response;
    };
  }
}

const newResponse = (state) => ({
  type: "default",
  status: 200,
  statusText: "",
  headers: new HeaderList(),
  urls: [],
  body: null,
  ...state,
});

function parsedUrl(url) {
  try {
    return new URL(url, globalThis[kGlobalOrigin]);
  } catch (cause) {
    throw new TypeError(`Failed to parse URL from ${url}`, { cause });
  }
}

function withoutHash(url) {
  const { href, hash } = url;
  // a lone "#" at the end isn't in `hash`
  if (hash === "") return href.replace(/#$/, "");
  return href.slice(0, -hash.length);
}

Object.assign(Response.prototype, bodyMethods(responseState));
tagged(Response.prototype, "Response");
enumerable(Response.prototype, [
  "type",
  "url",
  "redirected",
  "status",
  "ok",
  "statusText",
  "headers",
  "body",
  "bodyUsed",
  "clone",
]);
enumerable(Response, ["error", "json", "redirect"]);

// ---- Request

const NORMALIZED_METHODS = ["DELETE", "GET", "HEAD", "OPTIONS", "POST", "PUT"];
const FORBIDDEN_METHODS = ["CONNECT", "TRACE", "TRACK"];
let warnedOfPatch = false;

function checkedMethod(method) {
  if (!TOKEN.test(method)) {
    throw new TypeError(`'${method}' is not a valid HTTP method.`);
  }
  const upper = method.toUpperCase();
  if (FORBIDDEN_METHODS.includes(upper)) {
    throw new TypeError(`'${method}' HTTP method is unsupported.`);
  }
  if (method === "patch" && !warnedOfPatch) {
    warnedOfPatch = true;
    internal.process().emitWarning(
      "Using `patch` is highly likely to result in a `405 Method Not Allowed`. `PATCH` is much more likely to succeed.",
      { code: "UNDICI-FETCH-patch" },
    );
  }
  return NORMALIZED_METHODS.includes(upper) ? upper : method;
}

// "no-referrer", "client" for the page that fetches, or a url
function checkedReferrer(referrer) {
  if (referrer === "") return "no-referrer";
  const page = globalThis[kGlobalOrigin];
  let url;
  try {
    url = new URL(referrer, page);
  } catch (cause) {
    throw new TypeError(`Referrer "${referrer}" is not a valid URL.`, { cause });
  }
  const client = url.protocol === "about:" && url.hostname === "client";
  return client || (page && !sameOrigin(url, page)) ? "client" : url;
}

let isRequest;
let requestState;
let stopFollowing;

class Request {
  #state;
  #headers;
  #signal;
  // the signal that ours aborts with, and how to stop that
  #source = null;
  #stop;

  constructor(input, init = undefined) {
    markTransferMode(this, false, false);
    if (input === kMake) return;
    argumentsRequired("Request constructor", 1, arguments.length);
    const from = isRequest(input) ? input.#state : null;
    if (from === null) input = scalarString(input);
    init = dictionary(requestInit, init);

    const state =
      from === null
        ? newRequest(input)
        : { ...from, urls: [...from.urls], headers: from.headers.copy() };
    if (init.window !== undefined && init.window !== null) {
      throw new TypeError("'window' option 'client' must be null");
    }
    if (Object.keys(init).length > 0) {
      state.referrer = "client";
      state.referrerPolicy = "";
      state.urls = [state.urls.at(-1)];
    }
    if (init.referrer !== undefined) state.referrer = checkedReferrer(init.referrer);
    if (init.mode === "navigate") {
      throw new TypeError("Request constructor: invalid request mode navigate.");
    }
    for (const key of ["referrerPolicy", "mode", "credentials", "cache"]) {
      if (init[key] !== undefined) state[key] = init[key];
    }
    if (state.cache === "only-if-cached" && state.mode !== "same-origin") {
      throw new TypeError("'only-if-cached' can be set only with 'same-origin' mode");
    }
    for (const key of ["redirect", "integrity", "keepalive"]) {
      if (init[key] !== undefined) state[key] = init[key];
    }
    if (init.method !== undefined) state.method = checkedMethod(init.method);

    this.#state = state;
    this.#follow(init.signal === undefined && from !== null ? input.#signal : init.signal ?? null);
    if (init.mode === "no-cors" && !["GET", "HEAD", "POST"].includes(state.method)) {
      throw new TypeError(`'${state.method} is unsupported in no-cors mode.`);
    }
    if (init.headers !== undefined) {
      state.headers = new HeaderList();
      fill(state.headers, init.headers);
    }
    this.#headers = headersOver(state.headers, "request");
    this.#takeBody(init, from?.body ?? null);
  }

  #takeBody(init, old) {
    const state = this.#state;
    const given = init.body ?? null;
    if ((given ?? old) !== null && (state.method === "GET" || state.method === "HEAD")) {
      throw new TypeError("Request with GET/HEAD method cannot have body.");
    }
    state.body = old;
    if (given !== null) {
      const [body, type] = extractBody(given, state.keepalive);
      state.body = body;
      if (type !== null) state.headers.add("content-type", type);
      if (body.source === null && init.duplex === undefined) {
        throw new TypeError("RequestInit: duplex option is required when sending a body.");
      }
    }
    if (state.body?.source === null && !["same-origin", "cors"].includes(state.mode)) {
      throw new TypeError(
        'If request is made from ReadableStream, mode should be "same-origin" or "cors"',
      );
    }
    if (given === null && old !== null) {
      if (unusable(old)) {
        throw new TypeError(
          "Cannot construct a Request with a Request object that has already been used.",
        );
      }
      // the body moves to this request and leaves the old one used
      const stream = old.stream.pipeThrough(new (webStream().TransformStream)());
      state.body = { stream, source: old.source };
    }
  }

  // gives us a signal of our own, which aborts with `source`
  #follow(source) {
    const controller = new AbortController();
    this.#signal = controller.signal;
    this.#source = source;
    if (source === null) return;
    const abort = () => controller.abort(source.reason);
    if (source.aborted) {
      abort();
      return;
    }
    source.addEventListener("abort", abort, { __proto__: null, once: true });
    this.#stop = () => source.removeEventListener("abort", abort);
  }

  get method() {
    return requestState(this).method;
  }

  get url() {
    return requestState(this).urls.at(-1).href;
  }

  get headers() {
    requestState(this);
    return this.#headers;
  }

  get destination() {
    requestState(this);
    return "";
  }

  get referrer() {
    const { referrer } = requestState(this);
    if (referrer === "no-referrer") return "";
    return referrer === "client" ? "about:client" : referrer.href;
  }

  get referrerPolicy() {
    return requestState(this).referrerPolicy;
  }

  get mode() {
    return requestState(this).mode;
  }

  get credentials() {
    return requestState(this).credentials;
  }

  get cache() {
    return requestState(this).cache;
  }

  get redirect() {
    return requestState(this).redirect;
  }

  get integrity() {
    return requestState(this).integrity;
  }

  get keepalive() {
    return requestState(this).keepalive;
  }

  get isReloadNavigation() {
    requestState(this);
    return false;
  }

  get isHistoryNavigation() {
    requestState(this);
    return false;
  }

  get signal() {
    requestState(this);
    return this.#signal;
  }

  get body() {
    return requestState(this).body?.stream ?? null;
  }

  get bodyUsed() {
    const { body } = requestState(this);
    return body !== null && nodeStream().isDisturbed(body.stream);
  }

  get duplex() {
    requestState(this);
    return "half";
  }

  clone() {
    const state = requestState(this);
    if (unusable(state.body)) throw new TypeError("unusable");
    const request = new Request(kMake);
    request.#state = {
      ...state,
      headers: state.headers.copy(),
      body: clonedBody(state.body),
    };
    request.#headers = headersOver(request.#state.headers, guardOf(this.#headers));
    // both follow the same signal, so they abort in the order they were made
    request.#follow(this.#source);
    return request;
  }

  [kInspect](depth, options, inspect) {
    if (options.depth === null) options = { ...options, depth: 2 };
    const fields = {
      method: this.method,
      url: this.url,
      headers: this.headers,
      destination: this.destination,
      referrer: this.referrer,
      referrerPolicy: this.referrerPolicy,
      mode: this.mode,
      credentials: this.credentials,
      cache: this.cache,
      redirect: this.redirect,
      integrity: this.integrity,
      keepalive: this.keepalive,
      isReloadNavigation: this.isReloadNavigation,
      isHistoryNavigation: this.isHistoryNavigation,
      signal: this.signal,
    };
    return `Request ${inspect(fields, { ...options, depth: options.depth ?? depth })}`;
  }

  static {
    isRequest = (value) => isObject(value) && #state in value;
    requestState = (request) => {
      if (!isRequest(request)) throw illegalInvocation();
      return request.#state;
    };
    stopFollowing = (request) => request.#stop?.();
  }
}

function newRequest(input) {
  const url = parsedUrl(input);
  if (url.username !== "" || url.password !== "") {
    throw new TypeError(
      `Request cannot be constructed from a URL that includes credentials: ${input}`,
    );
  }
  return {
    method: "GET",
    // every url so far, as a redirect adds one
    urls: [url],
    headers: new HeaderList(),
    body: null,
    referrer: "client",
    referrerPolicy: "",
    mode: "cors",
    credentials: "same-origin",
    cache: "default",
    redirect: "follow",
    integrity: "",
    keepalive: false,
  };
}

Object.assign(Request.prototype, bodyMethods(requestState));
tagged(Request.prototype, "Request");
enumerable(Request.prototype, [
  "method",
  "url",
  "headers",
  "destination",
  "referrer",
  "referrerPolicy",
  "mode",
  "credentials",
  "cache",
  "redirect",
  "integrity",
  "keepalive",
  "isReloadNavigation",
  "isHistoryNavigation",
  "signal",
  "body",
  "bodyUsed",
  "duplex",
  "clone",
]);
// node has this name on the prototype, set to undefined
Object.defineProperty(Request.prototype, "attribute", { enumerable: true });

// ---- where a request goes and what it says about itself

// ports a fetch may not go to, from the fetch standard
const BAD_PORTS = new Set([
  1, 7, 9, 11, 13, 15, 17, 19, 20, 21, 22, 23, 25, 37, 42, 43, 53, 69, 77, 79,
  87, 95, 101, 102, 103, 104, 109, 110, 111, 113, 115, 117, 119, 123, 135,
  137, 139, 143, 161, 179, 389, 427, 465, 512, 513, 514, 515, 526, 530, 531,
  532, 540, 548, 554, 556, 563, 587, 601, 636, 989, 990, 993, 995, 1719, 1720,
  1723, 2049, 3659, 4045, 4190, 5060, 5061, 6000, 6566, 6665, 6666, 6667,
  6668, 6669, 6679, 6697, 10080,
]);

const isHttp = ({ protocol }) => protocol === "http:" || protocol === "https:";

const sameOrigin = (a, b) =>
  a.protocol === b.protocol && a.hostname === b.hostname && a.port === b.port;

// whether nobody between us and the url can listen in
function isTrustworthy({ protocol, hostname }) {
  return (
    ["https:", "wss:", "file:", "data:", "blob:"].includes(protocol) ||
    /^(127\.\d+\.\d+\.\d+|\[::1\]|(.*\.)?localhost\.?)$/.test(hostname)
  );
}

// what a response may be used for, going by where the request has got to.
// Without a page, the first url stands for the origin that fetches
function taintingOf(request, url) {
  if (!isHttp(url)) return "basic";
  const home = globalThis[kGlobalOrigin] ?? request.urls[0];
  if (request.tainting === "basic" && sameOrigin(url, home)) return "basic";
  if (request.mode === "same-origin") {
    throw new Error('request mode cannot be "same-origin"');
  }
  if (request.mode !== "no-cors") return "cors";
  if (request.redirect === "follow") return "opaque";
  throw new Error('redirect mode cannot be "follow" for "no-cors" request');
}

// the referrer to send to `url`, as much of it as the policy lets out
function referrerFor(request, url) {
  const page = globalThis[kGlobalOrigin];
  const source = request.referrer === "client" ? page : request.referrer;
  if (source === undefined || source === "no-referrer") return "no-referrer";
  let full = new URL(source);
  if (!isHttp(full)) return "no-referrer";
  full.username = "";
  full.password = "";
  full.hash = "";
  const origin = new URL("/", full);
  if (full.href.length > 4096) full = origin;
  const same = sameOrigin(full, url);
  const downgrade = isTrustworthy(full) && !isTrustworthy(url);
  switch (request.referrerPolicy) {
    case "no-referrer":
      return "no-referrer";
    case "unsafe-url":
      return full;
    case "origin":
      return origin;
    case "strict-origin":
      return downgrade ? "no-referrer" : origin;
    case "no-referrer-when-downgrade":
      return downgrade ? "no-referrer" : full;
    case "same-origin":
      return same ? full : "no-referrer";
    case "origin-when-cross-origin":
      return same ? full : origin;
    default:
      if (same) return full;
      return downgrade ? "no-referrer" : origin;
  }
}

// adds the origin of the page that fetches, if there is one
function addOrigin(headers, request, url) {
  const page = globalThis[kGlobalOrigin];
  if (page === undefined) return;
  let { origin } = page;
  if (request.tainting !== "cors") {
    if (request.method === "GET" || request.method === "HEAD") return;
    const downgrade = page.protocol === "https:" && url.protocol !== "https:";
    const hidden = {
      "no-referrer": true,
      "no-referrer-when-downgrade": downgrade,
      "strict-origin": downgrade,
      "strict-origin-when-cross-origin": downgrade,
      "same-origin": !sameOrigin(page, url),
    };
    if (hidden[request.referrerPolicy]) origin = "null";
  }
  headers.append("origin", origin);
}

// the headers that go out, which are the caller's and our own
function sentHeaders(request, url, body) {
  const headers = request.headers.copy();
  if (request.referrer !== "no-referrer") headers.append("referer", request.referrer.href);
  addOrigin(headers, request, url);
  if (isTrustworthy(url)) headers.set("sec-fetch-mode", request.mode);
  headers.add("user-agent", "node");
  const conditional = [
    "if-modified-since",
    "if-none-match",
    "if-unmodified-since",
    "if-match",
    "if-range",
  ].some((name) => headers.has(name));
  const cache = request.cache === "default" && conditional ? "no-store" : request.cache;
  if (cache === "no-cache") headers.add("cache-control", "max-age=0");
  if (cache === "no-store" || cache === "reload") {
    headers.add("pragma", "no-cache");
    headers.add("cache-control", "no-cache");
  }
  if (headers.has("range")) headers.append("accept-encoding", "identity");
  // node asks for brotli too, which we can't unpack
  const packings = url.protocol === "https:" ? "gzip, deflate, zstd" : "gzip, deflate";
  headers.add("accept-encoding", packings);
  return connectionHeaders(headers, body);
}

const refusal = (name, code, message) =>
  Object.assign(new Error(message), { name, code });

// takes out the headers that are the connection's own, once it's clear that
// the caller's don't get in its way
function connectionHeaders(headers, body) {
  const invalid = (name) =>
    refusal("InvalidArgumentError", "UND_ERR_INVALID_ARG", `invalid ${name} header`);
  for (const name of ["transfer-encoding", "keep-alive", "upgrade"]) {
    if (headers.has(name)) throw invalid(name);
  }
  if (headers.has("expect")) {
    throw refusal("NotSupportedError", "UND_ERR_NOT_SUPPORTED", "expect header not supported");
  }
  const connection = headers.get("connection");
  if (connection !== null && !connection.split(",").every((part) => TOKEN.test(part.trim()))) {
    throw invalid("connection");
  }
  const length = headers.get("content-length");
  if (length !== null && !/^\d+$/.test(length)) throw invalid("content-length");
  if (length !== null && body.byteLength > 0 && Number(length) !== body.byteLength) {
    throw refusal(
      "RequestContentLengthMismatchError",
      "UND_ERR_REQ_CONTENT_LENGTH_MISMATCH",
      "Request body length does not match content-length header",
    );
  }
  for (const name of ["host", "connection", "content-length"]) headers.delete(name);
  return headers.pairs();
}

// ---- the network

let requests = 0;

// a request the embedder has, whose id is undefined once there's nothing more to
// ask of it. This tells the embedder that there won't be, without waiting for it
function drop(request) {
  if (request.id !== undefined) native.dropBody(request.id).catch(() => {});
  request.id = undefined;
}

// a program may let go of a response without reading it
const forgotten = new FinalizationRegistry(drop);

const networkError = (thrown) =>
  typeof thrown === "string" ? Object.assign(new Error(thrown), { code: thrown }) : thrown;

// what a call of fetch has going on, for an abort to end wherever it has got to
class Transfer {
  // what we're in the middle of
  #request = { id: undefined };
  #controller;
  // reads the body we're about to send
  #upload;
  #over;
  #aborted = false;

  // `over` is called when there is nothing left to abort
  constructor(over) {
    this.#over = over;
  }

  async ask(method, url, headers, body) {
    // what was going on when the abort came may still get here
    if (this.#aborted) throw new Error("aborted");
    this.#request.id = ++requests;
    try {
      return await native.fetchLater(this.#request.id, method, url, body, ...headers.flat());
    } catch (thrown) {
      this.#request.id = undefined;
      throw networkError(thrown);
    }
  }

  // the next piece of the body, or undefined after the last
  async #read() {
    for (;;) {
      let piece;
      try {
        piece = await native.readBodyLater(this.#request.id);
      } catch (thrown) {
        this.#request.id = undefined;
        throw networkError(thrown);
      }
      if (piece === undefined) this.#request.id = undefined;
      // an empty piece isn't the end
      if (piece?.byteLength !== 0) return piece && new Uint8Array(piece);
    }
  }

  drop() {
    drop(this.#request);
  }

  abort(reason) {
    this.#aborted = true;
    this.drop();
    this.#controller?.error(reason);
    this.#upload?.cancel(reason).catch(() => {});
  }

  // all the bytes of a body to send
  async collect({ stream, source }) {
    if (source !== null) return source instanceof Blob ? bytesOf(source) : source;
    this.#upload = stream.getReader();
    const bytes = await readAll(this.#upload);
    this.#upload = undefined;
    return bytes;
  }

  // the response's body, unpacked by `decoders`. It's read one piece ahead of
  // the script, which so hears of an error even if it reads no further
  stream(decoders) {
    const next = decoders.length === 0 ? () => this.#read() : this.#unpacked(decoders);
    const source = {
      __proto__: null,
      type: "bytes",
      start: (controller) => {
        this.#controller = controller;
      },
      pull: async (controller) => {
        let piece;
        try {
          piece = await next();
        } catch (cause) {
          this.#end();
          controller.error(new TypeError("terminated", { cause }));
          return;
        }
        if (piece !== undefined) {
          controller.enqueue(new Uint8Array(piece));
          return;
        }
        this.#end();
        controller.close();
        controller.byobRequest?.respond(0);
      },
      cancel: () => this.#end(),
    };
    const stream = new (webStream().ReadableStream)(source, { __proto__: null, highWaterMark: 1 });
    forgotten.register(stream, this.#request);
    return stream;
  }

  #end() {
    this.drop();
    this.#controller = undefined;
    this.#over();
  }

  #unpacked(decoders) {
    const packed = new (nodeStream().Readable)({
      read: () => {
        this.#read().then(
          (piece) => packed.push(piece ?? null),
          (error) => packed.destroy(error),
        );
      },
    });
    // whoever reads the last stream gets the error too
    const pieces = nodeStream().pipeline(packed, ...decoders, () => {})[Symbol.asyncIterator]();
    return async () => (await pieces.next()).value;
  }
}

// the streams that undo a response's content-encoding, or none if there is one
// we don't know
function decodersFor(headers) {
  const codings = headers.get("content-encoding")?.toLowerCase().split(",") ?? [];
  if (codings.length > 5) {
    throw new Error(
      `too many content-encodings in response: ${codings.length}, maximum allowed is 5`,
    );
  }
  if (codings.length === 0) return [];
  const zlib = require("node:zlib");
  const { constants } = zlib;
  // a bigger piece than zlib's own, as each costs the same to hand on
  const chunkSize = 65536;
  // takes a body that stops before its end for whole, as browsers do
  const lenient = {
    chunkSize,
    flush: constants.Z_SYNC_FLUSH,
    finishFlush: constants.Z_SYNC_FLUSH,
  };
  const makers = {
    __proto__: null,
    gzip: () => zlib.createGunzip(lenient),
    "x-gzip": () => zlib.createGunzip(lenient),
    deflate: () => inflater(zlib, lenient),
    br: () => zlib.createBrotliDecompress({ chunkSize }),
    zstd: () => zlib.createZstdDecompress({ chunkSize }),
  };
  const known = codings.reverse().map((coding) => makers[coding.trim()]);
  return known.includes(undefined) ? [] : known.map((make) => make());
}

// some servers send deflate without the header it should have. The first byte
// tells
function inflater(zlib, options) {
  let inner;
  return new (nodeStream().Transform)({
    transform(chunk, encoding, callback) {
      if (inner === undefined) {
        const make = (chunk[0] & 0x0f) === 8 ? zlib.createInflate : zlib.createInflateRaw;
        inner = make(options);
        inner.on("data", (piece) => this.push(piece));
        inner.on("error", (error) => this.destroy(error));
      }
      inner.write(chunk, encoding, callback);
    },
    flush(callback) {
      if (inner === undefined) {
        callback();
        return;
      }
      inner.on("end", () => callback());
      inner.end();
    },
  });
}

// ---- fetch

// the response to a url that we can answer ourselves
function localResponse(request, url) {
  switch (url.protocol) {
    case "data:": {
      const { dataURLProcessor } = internal.find("internal/data_url");
      const data = dataURLProcessor(url);
      if (data === "failure") throw new Error("failed to fetch the data URL");
      const headers = new HeaderList();
      headers.append("Content-Type", `${data.mimeType}`);
      return { status: 200, statusText: "OK", headers, body: bodyOver(data.body) };
    }
    case "blob:":
      return blobResponse(request, url);
    case "about:":
      throw new Error("about scheme is not supported");
    case "file:":
      throw new Error("not implemented... yet...");
    default:
      throw new Error("unknown scheme");
  }
}

function blobResponse(request, url) {
  if (url.search !== "") {
    throw new Error("NetworkError when attempting to fetch resource.");
  }
  const blob = resolveObjectURL(url.href);
  if (request.method !== "GET" || blob === undefined) throw new Error("invalid method");
  const headers = new HeaderList();
  const range = request.headers.get("range");
  if (range === null) {
    headers.append("content-length", `${blob.size}`);
    headers.append("content-type", blob.type);
    return { status: 200, statusText: "OK", headers, body: bodyOver(blob) };
  }
  const [start, end] = rangeWithin(range, blob.size);
  const part = blob.slice(start, end + 1, blob.type);
  headers.append("content-length", `${part.size}`);
  headers.append("content-type", blob.type);
  headers.append("content-range", `bytes ${start}-${end}/${blob.size}`);
  return { status: 206, statusText: "Partial Content", headers, body: bodyOver(part) };
}

// the first and the last byte that a range header asks for
function rangeWithin(header, size) {
  const [, first, last] = /^bytes[\t ]*=[\t ]*(\d*)[\t ]*-[\t ]*(\d*)$/.exec(header) ?? [];
  if ((!first && !last) || (first && last && Number(first) > Number(last))) {
    throw new Error("failed to fetch the data URL");
  }
  // without a first byte it's how many to take from the end
  if (!first) return [Math.max(size - Number(last), 0), size - 1];
  if (Number(first) >= size) throw new Error("Range start is greater than the blob's size.");
  return [Number(first), last ? Math.min(Number(last), size - 1) : size - 1];
}

// asks the server, and once more if it says that the connection was the wrong
// one for the url
async function networkResponse(request, url, transfer) {
  const body =
    request.body === null ? new Uint8Array(0) : await transfer.collect(request.body);
  const headers = sentHeaders(request, url, body);
  const lone = url.search === "" && url.href.replace(/#.*/s, "").endsWith("?");
  const target = `${url.origin}${url.pathname}${lone ? "?" : url.search}`;
  for (let tries = 1; ; tries++) {
    const [status, statusText, received] = await transfer.ask(
      request.method,
      target,
      headers,
      body,
    );
    if (status === 407) throw new Error();
    if (status === 421 && tries === 1 && request.body?.source !== null) {
      transfer.drop();
      continue;
    }
    const list = new HeaderList();
    for (let i = 0; i < received.length; i += 2) {
      list.append(received[i].toLowerCase(), received[i + 1]);
    }
    return { status, statusText, headers: list, body: null };
  }
}

// where a redirect goes, or null if the response isn't one
function locationOf({ status, headers }, url) {
  const location = headers.get("location");
  if (!REDIRECT_STATUS.includes(status) || location === null) return null;
  // the header's characters are the bytes of a url in utf-8
  const next = new URL(Buffer.from(location, "latin1").toString(), url);
  if (next.hash === "") next.hash = url.hash;
  return next;
}

// turns the request into the one to make after a redirect
function redirect(request, { status, headers }, url) {
  const from = request.urls.at(-1);
  if (!isHttp(url)) throw new Error("URL scheme must be a HTTP(S) scheme");
  if (request.urls.length > 20) throw new Error("redirect count exceeded");
  if (url.username !== "" || url.password !== "") {
    const page = globalThis[kGlobalOrigin];
    if (request.mode === "cors" && !(page && sameOrigin(page, url))) {
      throw new Error('cross origin not allowed for request mode "cors"');
    }
    if (request.tainting === "cors") {
      throw new Error('URL cannot contain credentials for request mode "cors"');
    }
  }
  // what came from a stream can't be sent again
  if (status !== 303 && request.body?.source === null) throw new Error();
  const { method } = request;
  if (
    ((status === 301 || status === 302) && method === "POST") ||
    (status === 303 && method !== "GET" && method !== "HEAD")
  ) {
    request.method = "GET";
    request.body = null;
    for (const name of ["encoding", "language", "location", "type", "length"]) {
      request.headers.delete(`content-${name}`);
    }
  }
  if (!sameOrigin(from, url)) {
    for (const name of ["authorization", "proxy-authorization", "cookie", "host"]) {
      request.headers.delete(name);
    }
  }
  const policies = headers.get("referrer-policy")?.split(",").map((policy) => policy.trim());
  request.referrerPolicy =
    policies?.findLast((policy) => REFERRER_POLICIES.includes(policy)) ?? request.referrerPolicy;
  request.urls.push(url);
}

// makes a request, and those that its redirects ask for. Gives the state of the
// response, or throws why there is none
async function respond(request, transfer) {
  request.headers.add("accept", "*/*");
  request.headers.add("accept-language", "*");
  request.referrerPolicy ||= "strict-origin-when-cross-origin";
  request.tainting = "basic";
  for (;;) {
    const url = request.urls.at(-1);
    const remote = isHttp(url);
    if (remote && BAD_PORTS.has(Number(url.port))) throw new Error("bad port");
    request.referrer = referrerFor(request, url);
    request.tainting = taintingOf(request, url);
    const response = remote
      ? await networkResponse(request, url, transfer)
      : localResponse(request, url);
    if (remote && REDIRECT_STATUS.includes(response.status) && request.redirect !== "manual") {
      if (request.redirect === "error") throw new Error("unexpected redirect");
      const next = locationOf(response, url);
      if (next !== null) {
        transfer.drop();
        redirect(request, response, next);
        continue;
      }
    }
    if (request.method === "HEAD" || NULL_BODY_STATUS.includes(response.status)) {
      response.body = null;
    } else if (remote && request.tainting !== "opaque") {
      response.body = {
        stream: transfer.stream(decodersFor(response.headers)),
        source: null,
      };
    }
    if (request.integrity !== "") await checkIntegrity(response, request.integrity);
    if (request.tainting === "opaque") return newResponse({ type: "opaque", status: 0 });
    return { type: request.tainting, urls: request.urls, ...response };
  }
}

// reads the whole body, and throws unless it has one of the hashes. Only those
// of the strongest kind in the list count, and kinds we don't know don't
async function checkIntegrity(response, integrity) {
  const hashes = integrity
    .split(" ")
    .map((item) => /^(sha256|sha384|sha512).([^?]*)/.exec(item))
    .filter((hash) => hash !== null);
  if (response.body === null) throw new Error();
  const bytes = await readAll(response.body.stream.getReader());
  const kind = hashes.map((hash) => hash[1]).sort().at(-1);
  if (kind !== undefined) {
    const { hash } = require("node:crypto");
    const found = hash(kind, bytes, "base64url");
    // either alphabet will do, with or without padding
    const plain = (text) => text.replace(/={1,2}$/, "").replace(/\+/g, "-").replace(/\//g, "_");
    if (!hashes.some((item) => item[1] === kind && plain(item[2]) === found)) {
      throw new Error("integrity mismatch");
    }
  }
  response.body = bodyOver(bytes);
}

// tells the stream that a request's body comes from that nobody will read it
function cancelBody(body, reason) {
  if (body !== null && nodeStream().isReadable(body.stream)) body.stream.cancel(reason).catch(() => {});
}

function fetch(input, init = undefined) {
  const { promise, resolve, reject } = Promise.withResolvers();
  let request;
  try {
    request = new Request(input, init);
  } catch (error) {
    reject(error);
    return promise;
  }
  const { signal } = request;
  const state = requestState(request);
  const { body } = state;
  if (signal.aborted) {
    reject(signal.reason);
    cancelBody(body, signal.reason);
    return promise;
  }
  const over = () => {
    signal.removeEventListener("abort", abort);
    stopFollowing(request);
  };
  const transfer = new Transfer(over);
  const abort = () => {
    transfer.abort(signal.reason);
    reject(signal.reason);
    cancelBody(body, signal.reason);
  };
  signal.addEventListener("abort", abort, { __proto__: null, once: true });
  respond(state, transfer).then(
    (response) => {
      // there is nothing to abort once the body isn't the network's
      if (response.body === null || response.body.source !== null) {
        transfer.drop();
        over();
      }
      resolve(responseOver(response, "immutable"));
    },
    (cause) => {
      transfer.drop();
      over();
      if (!(cause instanceof Error)) cause = new Error(cause);
      reject(new TypeError("fetch failed", { cause }));
    },
  );
  return promise;
}

module.exports = {
  fetch,
  Headers,
  Request,
  Response,
  FormData,
  // for WebSocket and EventSource
  shared: {
    BAD_PORTS,
    argumentsRequired,
    enumerable,
    illegalInvocation,
    parsedUrl,
    scalarString,
  },
};
