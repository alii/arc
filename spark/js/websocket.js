"use strict";

// WebSocket, and the CloseEvent and ErrorEvent that come with it, to the
// websockets standard and with errors worded the way node words them. A
// connection is a socket of node:net. The natives take frames apart and put them
// together, so no byte of a message passes through here by itself

const internal = require("spark:internal");
const { Event, EventTarget, createFastMessageEvent, internals } = require("spark:dom_events");
const { DOMException } = require("spark:domexception");
const { TextDecoder } = require("spark:encoding");
const blobs = require("spark:blob");
const { Headers, shared } = require("spark:fetch");
const { Buffer } = require("node:buffer");
const { setImmediate } = require("node:timers");

const { Blob } = blobs;
const { argumentsRequired, enumerable, illegalInvocation, parsedUrl, scalarString } = shared;
const { isArrayBuffer } = internal.load("internal/util/types");
const { transferable } = internal;
const process = internal.process();

const isObject = (value) =>
  value !== null && (typeof value === "object" || typeof value === "function");

const uncloneable = (object) => transferable.modes.set(object, 0);

function string(value, context, name) {
  if (typeof value === "symbol") {
    throw new TypeError(
      `${context}: ${name} is a symbol, which cannot be converted to a DOMString.`,
    );
  }
  return String(value);
}

// ---- events

// what an event is given: the members that all have, then those in `members`,
// each with its default and what turns a value into the right type
function eventInit(init, members) {
  if (init !== undefined && init !== null && !isObject(init)) {
    throw new TypeError(`undefined: Expected ${init} to be one of: Null, Undefined, Object.`);
  }
  const made = {};
  for (const name of ["bubbles", "cancelable", "composed"]) made[name] = Boolean(init?.[name]);
  for (const [name, [initial, convert]] of Object.entries(members)) {
    const value = init?.[name];
    made[name] = value === undefined ? initial : convert(value, "undefined", `undefined.${name}`);
  }
  return made;
}

const closeMembers = {
  code: [0, (value) => value & 0xffff],
  reason: ["", scalarString],
  wasClean: [false, Boolean],
};

class CloseEvent extends Event {
  #given;

  constructor(type, init = {}) {
    argumentsRequired("CloseEvent constructor", 1, arguments.length);
    type = string(type, "CloseEvent constructor", "type");
    const given = eventInit(init, closeMembers);
    super(type, given);
    this.#given = given;
    uncloneable(this);
  }

  get wasClean() {
    if (!(#given in this)) throw illegalInvocation();
    return this.#given.wasClean;
  }

  get code() {
    if (!(#given in this)) throw illegalInvocation();
    return this.#given.code;
  }

  get reason() {
    if (!(#given in this)) throw illegalInvocation();
    return this.#given.reason;
  }
}

enumerable(CloseEvent.prototype, ["wasClean", "code", "reason"]);
Object.defineProperty(CloseEvent.prototype, Symbol.toStringTag, {
  value: "CloseEvent",
  configurable: true,
});

const errorMembers = {
  colno: [0, (value) => value >>> 0],
  error: [undefined, (value) => value],
  filename: ["", scalarString],
  lineno: [0, (value) => value >>> 0],
  message: ["", string],
};

class ErrorEvent extends Event {
  #given;

  constructor(type, init) {
    argumentsRequired("ErrorEvent constructor", 1, arguments.length);
    super(type, init);
    uncloneable(this);
    this.#given = eventInit(init, errorMembers);
  }

  get message() {
    if (!(#given in this)) throw illegalInvocation();
    return this.#given.message;
  }

  get filename() {
    if (!(#given in this)) throw illegalInvocation();
    return this.#given.filename;
  }

  get lineno() {
    if (!(#given in this)) throw illegalInvocation();
    return this.#given.lineno;
  }

  get colno() {
    if (!(#given in this)) throw illegalInvocation();
    return this.#given.colno;
  }

  get error() {
    if (!(#given in this)) throw illegalInvocation();
    return this.#given.error;
  }
}

enumerable(ErrorEvent.prototype, ["message", "filename", "lineno", "colno", "error"]);
Object.defineProperty(ErrorEvent.prototype, Symbol.toStringTag, {
  value: "ErrorEvent",
  configurable: true,
});

// ---- WebSocket

const CONNECTING = 0;
const OPEN = 1;
const CLOSING = 2;
const CLOSED = 3;

const CONTINUATION = 0;
const TEXT = 1;
const BINARY = 2;
const CLOSE = 8;
const PING = 9;
const PONG = 10;

// in the first two bytes of a frame
const FIN = 0x8000;
const PACKED = 0x4000;
const RESERVED = 0x3000;
const MASKED = 0x80;

// the limits that undici has
const MAX_MESSAGE = 128 * 1024 * 1024;
const MAX_PIECES = 131_072;
const MAX_HEAD = 16 * 1024;
const CONNECT_TIMEOUT = 10_000;

const DEFAULT_HEADERS = [
  ["accept", "*/*"],
  ["accept-language", "*"],
  ["sec-fetch-mode", "websocket"],
  ["user-agent", "node"],
  ["pragma", "no-cache"],
  ["cache-control", "no-cache"],
  ["accept-encoding", "gzip, deflate"],
];

const EMPTY = new Uint8Array(0);
const utf8 = new TextDecoder("utf-8", { fatal: true });

const PROTOCOL = /^[!#$%&'*+\-.^_`|~0-9A-Za-z]+$/;

// the second argument is a protocol, several, or an object that has headers for
// the handshake too
function readOptions(given) {
  let protocols = given;
  let headers;
  if (isObject(given) && !(Symbol.iterator in given)) {
    ({ protocols = [], headers } = given);
  }
  protocols =
    isObject(protocols) && Symbol.iterator in protocols
      ? Array.from(protocols, (protocol, i) => string(protocol, "undefined", `undefined[${i}]`))
      : [string(protocols, "undefined", "undefined")];
  return { protocols, headers: headers == null ? [] : [...new Headers(headers)] };
}

function readUrl(url) {
  let parsed;
  try {
    parsed = parsedUrl(url);
  } catch (error) {
    throw new DOMException(error, "SyntaxError");
  }
  if (parsed.protocol === "http:") parsed.protocol = "ws:";
  if (parsed.protocol === "https:") parsed.protocol = "wss:";
  if (parsed.protocol !== "ws:" && parsed.protocol !== "wss:") {
    throw new DOMException("expected a ws: or wss: url", "SyntaxError");
  }
  if (parsed.href.includes("#")) throw new DOMException("hash", "SyntaxError");
  return parsed;
}

// to the nearest whole number from 0 to 65535, and to the even one of two
function clampedShort(value) {
  const number = Math.min(Math.max(Number(value), 0), 65535);
  const floor = Math.floor(number);
  const over = number - floor;
  return (over > 0.5 || (over === 0.5 && floor % 2 === 1) ? floor + 1 : floor) || 0;
}

const isCloseCode = (code) =>
  (code >= 1000 && code < 1015 && ![1004, 1005, 1006].includes(code)) ||
  (code >= 3000 && code <= 4999);

// the status and headers at the start of a server's answer, or undefined if it
// isn't http
function readHead(text) {
  const [first, ...lines] = text.split("\r\n");
  const status = /^HTTP\/1\.[01] (\d{3})(?: |$)/.exec(first)?.[1];
  const pairs = lines.map((line) => /^([^:]+):(.*)$/.exec(line)?.slice(1));
  if (status === undefined || pairs.includes(undefined)) return undefined;
  try {
    return { status: Number(status), headers: new Headers(pairs) };
  } catch {
    return undefined;
  }
}

// whether the server takes up what we offer for packed messages, as an object
// that says if each can point back into the ones before. It's undefined if the
// server answers with anything else
function readExtension(header) {
  const [name, ...parameters] = header.split(";").map((part) => part.trim());
  if (name !== "permessage-deflate") return undefined;
  const bits = parameters.find((parameter) => /^server_max_window_bits\b/.test(parameter));
  if (bits !== undefined && !/=\s*"?(?:[89]|1[0-5])"?$/.test(bits)) return undefined;
  return { looksBack: !parameters.includes("server_no_context_takeover") };
}

class WebSocket extends EventTarget {
  #url;
  #protocols;
  #headers;
  #state = CONNECTING;
  #socket;
  #refed = true;
  #binaryType = "blob";
  #bufferedAmount = 0;
  #protocol = "";
  #extensions = "";
  // what arrived and isn't a whole frame yet, and how much it takes to go on
  #arrived = [];
  #size = 0;
  #needed = 0;
  // the message whose first frames are here
  #message;
  #packing;
  // the end of the last messages, for packed ones that point back into them
  #window = EMPTY;
  // what the server's close frame said
  #farewell;

  constructor(url, protocols = []) {
    super();
    uncloneable(this);
    argumentsRequired("WebSocket constructor", 1, arguments.length);
    const options = readOptions(protocols);
    this.#url = readUrl(scalarString(url));
    this.#protocols = options.protocols;
    this.#headers = options.headers;
    const names = this.#protocols.map((protocol) => protocol.toLowerCase());
    if (
      new Set(names).size !== names.length ||
      !names.every((name) => PROTOCOL.test(name))
    ) {
      throw new DOMException("Invalid Sec-WebSocket-Protocol value", "SyntaxError");
    }
    this.#connect();
  }

  close(code = undefined, reason = undefined) {
    if (!(#url in this)) throw illegalInvocation();
    if (code !== undefined) code = clampedShort(code);
    reason = reason === undefined ? "" : scalarString(reason);
    if (code !== undefined && code !== 1000 && (code < 3000 || code > 4999)) {
      throw new DOMException("invalid code", "InvalidAccessError");
    }
    const size = Buffer.byteLength(reason);
    if (size > 123) {
      throw new DOMException(
        `Reason must be less than 123 bytes; received ${size}`,
        "SyntaxError",
      );
    }
    if (this.#state === CONNECTING) this.#fail();
    if (this.#state === OPEN) this.#sayClose(code ?? (size > 0 ? 1000 : undefined), reason);
  }

  send(data) {
    if (!(#url in this)) throw illegalInvocation();
    argumentsRequired("WebSocket.send", 1, arguments.length);
    const isBlob = data instanceof Blob;
    const isBytes =
      isBlob || isArrayBuffer(data) || (ArrayBuffer.isView(data) && isArrayBuffer(data.buffer));
    if (!isBytes) data = scalarString(data);
    if (this.#state === CONNECTING) {
      throw new DOMException("Sent before connected.", "InvalidStateError");
    }
    if (this.#state !== OPEN) return;
    if (isBlob) data = blobs.bytesOf(data);
    if (!isBytes) data = Buffer.from(data);
    const size = data.byteLength;
    this.#bufferedAmount += size;
    this.#write(isBytes ? BINARY : TEXT, data, () => {
      this.#bufferedAmount -= size;
    });
  }

  get readyState() {
    if (!(#url in this)) throw illegalInvocation();
    return this.#state;
  }

  get bufferedAmount() {
    if (!(#url in this)) throw illegalInvocation();
    return this.#bufferedAmount;
  }

  get url() {
    if (!(#url in this)) throw illegalInvocation();
    return this.#url.href;
  }

  get extensions() {
    if (!(#url in this)) throw illegalInvocation();
    return this.#extensions;
  }

  get protocol() {
    if (!(#url in this)) throw illegalInvocation();
    return this.#protocol;
  }

  get binaryType() {
    if (!(#url in this)) throw illegalInvocation();
    return this.#binaryType;
  }

  set binaryType(type) {
    if (!(#url in this)) throw illegalInvocation();
    this.#binaryType = type === "arraybuffer" ? type : "blob";
  }

  [Symbol.for("nodejs.ref")]() {
    this.#refed = true;
    this.#socket?.ref();
  }

  [Symbol.for("nodejs.unref")]() {
    this.#refed = false;
    this.#socket?.unref();
  }

  // ---- the handshake

  #connect(authorization) {
    const { protocol, hostname, port, host, pathname, search } = this.#url;
    const isSecure = protocol === "wss:";
    const to = {
      host: hostname.replace(/^\[|\]$/g, ""),
      port: port === "" ? (isSecure ? 443 : 80) : Number(port),
    };
    let socket;
    if (!shared.BAD_PORTS.has(to.port)) {
      try {
        socket = isSecure
          ? require("node:tls").connect({ ...to, servername: to.host, ALPNProtocols: ["http/1.1"] })
          : require("node:net").connect(to);
      } catch (error) {
        // node:tls can't connect yet
        if (error.code !== "ERR_METHOD_NOT_IMPLEMENTED") throw error;
      }
    }
    this.#socket = socket;
    if (socket === undefined) {
      process.nextTick(() => this.#closed());
      return;
    }

    const [key, accept] = native.key();
    // of two with the same name the last one counts
    const headers = new Map([
      ["host", host],
      ...this.#headers,
      ["connection", "upgrade"],
      ["upgrade", "websocket"],
      ["sec-websocket-key", key],
      ["sec-websocket-version", "13"],
    ]);
    if (this.#protocols.length > 0) {
      headers.set("sec-websocket-protocol", this.#protocols.join(", "));
    }
    headers.set("sec-websocket-extensions", "permessage-deflate; client_max_window_bits");
    for (const [name, value] of DEFAULT_HEADERS) {
      if (!headers.has(name)) headers.set(name, value);
    }
    if (authorization !== undefined) headers.set("authorization", authorization);
    const lines = Array.from(headers, ([name, value]) => `${name}: ${value}\r\n`);

    if (!this.#refed) socket.unref();
    socket.setNoDelay(true);
    socket.setTimeout(CONNECT_TIMEOUT, () => socket.destroy());
    socket.once(isSecure ? "secureConnect" : "connect", () => socket.setTimeout(0));
    socket.on("error", () => {
      if (this.#socket === socket) this.#state = CLOSING;
    });
    socket.on("close", () => {
      if (this.#socket === socket) this.#closed();
    });
    let head = Buffer.alloc(0);
    const onAnswer = (bytes) => {
      head = Buffer.concat([head, bytes]);
      const end = head.indexOf("\r\n\r\n");
      if (end === -1) {
        if (head.length > MAX_HEAD) socket.destroy();
        return;
      }
      socket.off("data", onAnswer);
      const answer = readHead(head.toString("latin1", 0, end));
      if (answer !== undefined && this.#accepts(answer, accept)) {
        socket.pause();
        socket.unshift(head.subarray(end + 4));
        this.#open(answer.headers);
        // what waits for the connection to open gets to listen before anything
        // that came along with the answer is heard
        setImmediate(() => {
          socket.on("data", (more) => this.#receive(more));
          socket.resume();
        });
        return;
      }
      const { username, password } = this.#url;
      if (answer?.status === 401 && authorization === undefined && (username || password)) {
        const credentials = Buffer.from(`${username}:${password}`).toString("base64");
        this.#connect(`Basic ${credentials}`);
      }
      socket.destroy();
    };
    socket.on("data", onAnswer);
    socket.write(`GET ${pathname}${search} HTTP/1.1\r\n${lines.join("")}\r\n`, "latin1");
  }

  #accepts({ status, headers }, accept) {
    const protocol = headers.get("sec-websocket-protocol");
    const extensions = headers.get("sec-websocket-extensions");
    if (extensions !== null) this.#packing = readExtension(extensions);
    return (
      status === 101 &&
      headers.get("upgrade")?.toLowerCase() === "websocket" &&
      /(?:^|,)\s*upgrade\s*(?:,|$)/i.test(headers.get("connection")) &&
      headers.get("sec-websocket-accept") === accept &&
      (protocol === null
        ? this.#protocols.length === 0
        : this.#protocols.includes(protocol)) &&
      (extensions === null || this.#packing !== undefined)
    );
  }

  #open(headers) {
    this.#state = OPEN;
    this.#extensions = headers.get("sec-websocket-extensions") ?? "";
    this.#protocol = headers.get("sec-websocket-protocol") ?? "";
    this.dispatchEvent(new Event("open"));
  }

  // ---- what the server sends

  #receive(bytes) {
    if (this.#farewell !== undefined) return;
    this.#arrived.push(bytes);
    this.#size += bytes.byteLength;
    if (this.#size < this.#needed) return;
    const all = this.#arrived.length === 1 ? bytes : native.join(...this.#arrived);
    const [rest, needed, head, length, ...frames] = native.frames(all);
    this.#arrived = [rest];
    this.#size = rest.byteLength;
    this.#needed = needed;
    for (let i = 0; i < frames.length; i += 2) {
      if (!this.#allows(frames[i], frames[i + 1].byteLength)) return;
      this.#take(frames[i], frames[i + 1]);
      if (this.#socket.destroyed || this.#farewell !== undefined) return;
    }
    // what's wrong with a frame shows before it's all here
    if (head !== -1) this.#allows(head, length);
  }

  // whether a frame that starts like this can come now. Fails if it can't
  #allows(head, length) {
    const opcode = (head >> 8) & 15;
    const isControl = opcode >= CLOSE;
    if (opcode > PONG || (opcode > BINARY && !isControl)) {
      return this.#refuse(1002, "Invalid opcode received");
    }
    if (head & MASKED) return this.#refuse(1002, "Frame cannot be masked");
    if (head & PACKED && (this.#packing === undefined || isControl || opcode === CONTINUATION)) {
      return this.#refuse(1002, "Expected RSV1 to be clear.");
    }
    if (head & RESERVED) return this.#refuse(1002, "RSV1, RSV2, RSV3 must be clear");
    if (isControl) {
      if (!(head & FIN)) return this.#refuse(1002, "Invalid frame type was fragmented.");
      return (
        length <= 125 || this.#refuse(1002, "Control frame either too large or fragmented")
      );
    }
    const message = this.#message;
    if (opcode === CONTINUATION && message === undefined) {
      return this.#refuse(1002, "Unexpected continuation frame");
    }
    if (opcode !== CONTINUATION && message !== undefined) {
      return this.#refuse(1002, "Expected continuation frame");
    }
    if (length + (message?.size ?? 0) > MAX_MESSAGE) {
      return this.#refuse(1009, "Payload size exceeds maximum allowed size");
    }
    return (
      message?.pieces.length !== MAX_PIECES ||
      this.#refuse(1008, "Too many message fragments")
    );
  }

  #refuse(code, reason) {
    this.#fail(code, reason);
    return false;
  }

  #take(head, bytes) {
    const opcode = (head >> 8) & 15;
    if (opcode === CLOSE) return this.#hearClose(Buffer.from(bytes));
    if (opcode === PING) return this.#write(PONG, bytes);
    if (opcode === PONG) return;
    this.#message ??= { isText: opcode === TEXT, isPacked: head & PACKED, pieces: [], size: 0 };
    const message = this.#message;
    message.pieces.push(bytes);
    message.size += bytes.byteLength;
    if (!(head & FIN)) return;
    this.#message = undefined;
    bytes = message.pieces.length === 1 ? bytes : native.join(...message.pieces);
    if (message.isPacked) {
      const unpacked = native.inflate(bytes, this.#window, MAX_MESSAGE);
      if (unpacked === 1007) return this.#fail(1007, "Invalid compressed data");
      if (unpacked === 1009) return this.#fail(1009, "Max decompressed message size exceeded");
      bytes = unpacked[0];
      if (this.#packing.looksBack) this.#window = unpacked[1];
    }
    if (this.#state === OPEN) this.#deliver(message.isText, bytes);
  }

  #deliver(isText, bytes) {
    let data = bytes;
    if (isText) {
      try {
        data = utf8.decode(bytes);
      } catch {
        return this.#fail(1007, "Received invalid UTF-8 in text frame.");
      }
    } else if (this.#binaryType === "blob") {
      data = new Blob([bytes]);
    }
    this.dispatchEvent(
      createFastMessageEvent("message", { data, origin: this.#url.origin }),
    );
  }

  #hearClose(bytes) {
    if (bytes.length === 1) {
      return this.#fail(1002, "Received close frame with a 1-byte body.");
    }
    const code = bytes.length > 0 ? bytes.readUInt16BE(0) : undefined;
    if (code !== undefined && !isCloseCode(code)) {
      return this.#fail(1002, "Invalid status code");
    }
    let reason;
    try {
      reason = utf8.decode(bytes.subarray(2));
    } catch {
      return this.#fail(1007, "Invalid UTF-8");
    }
    if (this.#state === OPEN) this.#sayClose(code);
    this.#farewell = { code, reason };
  }

  // ---- what we send

  #write(opcode, bytes, done) {
    this.#socket.write(Buffer.from(native.frame(opcode, bytes)), done);
  }

  #sayClose(code, reason = "") {
    const bytes = Buffer.from(code === undefined ? "" : `\0\0${reason}`);
    if (code !== undefined) bytes.writeUInt16BE(code, 0);
    this.#write(CLOSE, bytes);
    this.#state = CLOSING;
  }

  // gives up on the connection, and tells the server why if it's open
  #fail(code, reason) {
    if (this.#state === OPEN) this.#sayClose(code, reason);
    this.#state = CLOSING;
    this.#socket?.destroy();
  }

  #closed() {
    this.#state = CLOSED;
    const wasClean = this.#farewell !== undefined;
    const { code = 1005, reason = "" } = this.#farewell ?? { code: 1006 };
    if (!wasClean) {
      this.dispatchEvent(new ErrorEvent("error", { error: new TypeError(reason) }));
    }
    this.dispatchEvent(new CloseEvent("close", { wasClean, code, reason }));
  }
}

for (const name of ["open", "error", "close", "message"]) {
  internals.defineEventHandler(WebSocket.prototype, name);
}
enumerable(WebSocket.prototype, [
  "close",
  "send",
  "readyState",
  "bufferedAmount",
  "url",
  "extensions",
  "protocol",
  "onopen",
  "onerror",
  "onclose",
  "onmessage",
  "binaryType",
]);
for (const [name, value] of Object.entries({ CONNECTING, OPEN, CLOSING, CLOSED })) {
  Object.defineProperty(WebSocket, name, { value, enumerable: true });
  Object.defineProperty(WebSocket.prototype, name, { value, enumerable: true });
}
Object.defineProperty(WebSocket.prototype, Symbol.toStringTag, {
  value: "WebSocket",
  configurable: true,
});

module.exports = { WebSocket, CloseEvent, ErrorEvent };
