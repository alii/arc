"use strict";

// node's http2 binding, over the session in http2/session.gleam. That reads
// and writes the frames one event at a time, and the callbacks that node sets
// hear of each. The names and the order of things are those of node_http2.cc

const loop = require("spark:loop");
const internal = require("spark:internal");
const { AsyncWrap } = require("spark:handles");
const { Buffer } = require("node:buffer");
const process = require("node:process");

const AsyncContextFrame = internal.find("internal/async_context_frame");
const { JSStream } = internal.internalBinding("js_stream");
const {
  LibuvStreamWrap, WriteWrap, streamBaseState, kReadBytesOrError,
  kArrayBufferOffset, kBytesWritten, kLastWriteWasAsync, kLastWriteErr,
} = internal.internalBinding("stream_wrap");
const { errnoOf } = internal;

const UV_EOF = -4095;
const UV_ECANCELED = errnoOf("ECANCELED");
const UV_EPIPE = errnoOf("EPIPE");

const constants = {
  NGHTTP2_ERR_FRAME_SIZE_ERROR: -522, NGHTTP2_SESSION_SERVER: 0, NGHTTP2_SESSION_CLIENT: 1,
  NGHTTP2_STREAM_STATE_IDLE: 1, NGHTTP2_STREAM_STATE_OPEN: 2,
  NGHTTP2_STREAM_STATE_RESERVED_LOCAL: 3, NGHTTP2_STREAM_STATE_RESERVED_REMOTE: 4,
  NGHTTP2_STREAM_STATE_HALF_CLOSED_LOCAL: 5, NGHTTP2_STREAM_STATE_HALF_CLOSED_REMOTE: 6,
  NGHTTP2_STREAM_STATE_CLOSED: 7, NGHTTP2_FLAG_NONE: 0, NGHTTP2_FLAG_END_STREAM: 1,
  NGHTTP2_FLAG_END_HEADERS: 4, NGHTTP2_FLAG_ACK: 1, NGHTTP2_FLAG_PADDED: 8,
  NGHTTP2_FLAG_PRIORITY: 32, DEFAULT_SETTINGS_HEADER_TABLE_SIZE: 4096,
  DEFAULT_SETTINGS_ENABLE_PUSH: 1, DEFAULT_SETTINGS_MAX_CONCURRENT_STREAMS: 4294967295,
  DEFAULT_SETTINGS_INITIAL_WINDOW_SIZE: 65535, DEFAULT_SETTINGS_MAX_FRAME_SIZE: 16384,
  DEFAULT_SETTINGS_MAX_HEADER_LIST_SIZE: 65535, DEFAULT_SETTINGS_ENABLE_CONNECT_PROTOCOL: 0,
  MAX_MAX_FRAME_SIZE: 16777215, MIN_MAX_FRAME_SIZE: 16384, MAX_INITIAL_WINDOW_SIZE: 2147483647,
  NGHTTP2_SETTINGS_HEADER_TABLE_SIZE: 1, NGHTTP2_SETTINGS_ENABLE_PUSH: 2,
  NGHTTP2_SETTINGS_MAX_CONCURRENT_STREAMS: 3, NGHTTP2_SETTINGS_INITIAL_WINDOW_SIZE: 4,
  NGHTTP2_SETTINGS_MAX_FRAME_SIZE: 5, NGHTTP2_SETTINGS_MAX_HEADER_LIST_SIZE: 6,
  NGHTTP2_SETTINGS_ENABLE_CONNECT_PROTOCOL: 8, PADDING_STRATEGY_NONE: 0,
  PADDING_STRATEGY_ALIGNED: 1, PADDING_STRATEGY_MAX: 2, PADDING_STRATEGY_CALLBACK: 1,
  NGHTTP2_NO_ERROR: 0, NGHTTP2_PROTOCOL_ERROR: 1, NGHTTP2_INTERNAL_ERROR: 2,
  NGHTTP2_FLOW_CONTROL_ERROR: 3, NGHTTP2_SETTINGS_TIMEOUT: 4, NGHTTP2_STREAM_CLOSED: 5,
  NGHTTP2_FRAME_SIZE_ERROR: 6, NGHTTP2_REFUSED_STREAM: 7, NGHTTP2_CANCEL: 8,
  NGHTTP2_COMPRESSION_ERROR: 9, NGHTTP2_CONNECT_ERROR: 10, NGHTTP2_ENHANCE_YOUR_CALM: 11,
  NGHTTP2_INADEQUATE_SECURITY: 12, NGHTTP2_HTTP_1_1_REQUIRED: 13, NGHTTP2_DEFAULT_WEIGHT: 16,
};
const quiet = {
  NGHTTP2_HCAT_REQUEST: 0, NGHTTP2_HCAT_RESPONSE: 1, NGHTTP2_HCAT_PUSH_RESPONSE: 2,
  NGHTTP2_HCAT_HEADERS: 3, NGHTTP2_NV_FLAG_NONE: 0, NGHTTP2_NV_FLAG_NO_INDEX: 1,
  NGHTTP2_ERR_DEFERRED: -508, NGHTTP2_ERR_STREAM_ID_NOT_AVAILABLE: -509,
  NGHTTP2_ERR_INVALID_ARGUMENT: -501, NGHTTP2_ERR_STREAM_CLOSED: -510, NGHTTP2_ERR_NOMEM: -901,
  STREAM_OPTION_EMPTY_PAYLOAD: 1, STREAM_OPTION_GET_TRAILERS: 2,
};
const headerNames = [
  ":status", ":method", ":authority", ":scheme", ":path", ":protocol", "accept-encoding",
  "accept-language", "accept-ranges", "accept", "access-control-allow-credentials",
  "access-control-allow-headers", "access-control-allow-methods",
  "access-control-allow-origin", "access-control-expose-headers",
  "access-control-request-headers", "access-control-request-method", "age", "authorization",
  "cache-control", "connection", "content-disposition", "content-encoding", "content-length",
  "content-type", "cookie", "date", "etag", "forwarded", "host", "if-modified-since",
  "if-none-match", "if-range", "last-modified", "link", "location", "range", "referer",
  "server", "set-cookie", "strict-transport-security", "transfer-encoding", "te",
  "upgrade-insecure-requests", "upgrade", "user-agent", "vary", "x-content-type-options",
  "x-frame-options", "keep-alive", "proxy-connection", "x-xss-protection", "alt-svc",
  "content-security-policy", "early-data", "expect-ct", "origin", "purpose",
  "timing-allow-origin", "x-forwarded-for", "priority", "accept-charset",
  "access-control-max-age", "allow", "content-language", "content-location", "content-md5",
  "content-range", "dnt", "expect", "expires", "from", "if-match", "if-unmodified-since",
  "max-forwards", "prefer", "proxy-authenticate", "proxy-authorization", "refresh",
  "retry-after", "trailer", "tk", "via", "warning", "www-authenticate", "http2-settings",
];
const methods = [
  "ACL", "BASELINE-CONTROL", "BIND", "CHECKIN", "CHECKOUT", "CONNECT", "COPY", "DELETE", "GET",
  "HEAD", "LABEL", "LINK", "LOCK", "MERGE", "MKACTIVITY", "MKCALENDAR", "MKCOL",
  "MKREDIRECTREF", "MKWORKSPACE", "MOVE", "OPTIONS", "ORDERPATCH", "PATCH", "POST", "PRI",
  "PROPFIND", "PROPPATCH", "PUT", "REBIND", "REPORT", "SEARCH", "TRACE", "UNBIND",
  "UNCHECKOUT", "UNLINK", "UNLOCK", "UPDATE", "UPDATEREDIRECTREF", "VERSION-CONTROL",
];
const statuses = {
  CONTINUE: 100, SWITCHING_PROTOCOLS: 101, PROCESSING: 102, EARLY_HINTS: 103, OK: 200,
  CREATED: 201, ACCEPTED: 202, NON_AUTHORITATIVE_INFORMATION: 203, NO_CONTENT: 204,
  RESET_CONTENT: 205, PARTIAL_CONTENT: 206, MULTI_STATUS: 207, ALREADY_REPORTED: 208,
  IM_USED: 226, MULTIPLE_CHOICES: 300, MOVED_PERMANENTLY: 301, FOUND: 302, SEE_OTHER: 303,
  NOT_MODIFIED: 304, USE_PROXY: 305, TEMPORARY_REDIRECT: 307, PERMANENT_REDIRECT: 308,
  BAD_REQUEST: 400, UNAUTHORIZED: 401, PAYMENT_REQUIRED: 402, FORBIDDEN: 403, NOT_FOUND: 404,
  METHOD_NOT_ALLOWED: 405, NOT_ACCEPTABLE: 406, PROXY_AUTHENTICATION_REQUIRED: 407,
  REQUEST_TIMEOUT: 408, CONFLICT: 409, GONE: 410, LENGTH_REQUIRED: 411,
  PRECONDITION_FAILED: 412, PAYLOAD_TOO_LARGE: 413, URI_TOO_LONG: 414,
  UNSUPPORTED_MEDIA_TYPE: 415, RANGE_NOT_SATISFIABLE: 416, EXPECTATION_FAILED: 417,
  TEAPOT: 418, MISDIRECTED_REQUEST: 421, UNPROCESSABLE_ENTITY: 422, LOCKED: 423,
  FAILED_DEPENDENCY: 424, TOO_EARLY: 425, UPGRADE_REQUIRED: 426, PRECONDITION_REQUIRED: 428,
  TOO_MANY_REQUESTS: 429, REQUEST_HEADER_FIELDS_TOO_LARGE: 431,
  UNAVAILABLE_FOR_LEGAL_REASONS: 451, INTERNAL_SERVER_ERROR: 500, NOT_IMPLEMENTED: 501,
  BAD_GATEWAY: 502, SERVICE_UNAVAILABLE: 503, GATEWAY_TIMEOUT: 504,
  HTTP_VERSION_NOT_SUPPORTED: 505, VARIANT_ALSO_NEGOTIATES: 506, INSUFFICIENT_STORAGE: 507,
  LOOP_DETECTED: 508, BANDWIDTH_LIMIT_EXCEEDED: 509, NOT_EXTENDED: 510,
  NETWORK_AUTHENTICATION_REQUIRED: 511,
};
const errors = {
  0: "Success",
  [-501]: "Invalid argument",
  [-502]: "Out of buffer space",
  [-503]: "Unsupported SPDY version",
  [-504]: "Operation would block",
  [-505]: "Protocol error",
  [-506]: "Invalid frame octets",
  [-507]: "EOF",
  [-508]: "Data transfer deferred",
  [-509]: "No more Stream ID available",
  [-510]: "Stream was already closed or invalid",
  [-511]: "Stream is closing",
  [-512]: "The transmission is not allowed for this stream",
  [-513]: "Stream ID is invalid",
  [-514]: "Invalid stream state",
  [-515]: "Another DATA frame has already been deferred",
  [-516]: "request HEADERS is not allowed",
  [-517]: "GOAWAY has already been sent",
  [-518]: "Invalid header block",
  [-519]: "Invalid state",
  [-521]: "The user callback function failed due to the temporal error",
  [-522]: "The length of the frame is invalid",
  [-523]: "Header compression/decompression error",
  [-524]: "Flow control error",
  [-525]: "Insufficient buffer size given to function",
  [-526]: "Callback was paused by the application",
  [-527]: "Too many inflight SETTINGS",
  [-528]: "Server push is disabled by peer",
  [-529]: "DATA or HEADERS frame has already been submitted for the stream",
  [-530]: "The current session is closing",
  [-531]: "Invalid HTTP header field was received",
  [-532]: "Violation in HTTP messaging rule",
  [-533]: "Stream was refused",
  [-534]: "Internal error",
  [-535]: "Cancel",
  [-536]: "When a local endpoint expects to receive SETTINGS frame, it receives an other type of frame",
  [-537]: "SETTINGS frame contained more than the maximum allowed entries",
  [-901]: "Out of memory",
  [-902]: "The user callback function failed",
  [-903]: "Received bad client magic byte string",
  [-904]: "Flooding was detected in this HTTP/2 session, and it must be closed",
  [-905]: "Too many CONTINUATION frames following a HEADER frame",
};
for (const [name, value] of Object.entries(quiet)) {
  Object.defineProperty(constants, name, { value });
}
constants.NGHTTP2_DEFAULT_WEIGHT = 16;
const upper = (name) => name.replace(":", "").replaceAll("-", "_").toUpperCase();
for (const name of headerNames) constants[`HTTP2_HEADER_${upper(name)}`] = name;
for (const name of methods) constants[`HTTP2_METHOD_${upper(name)}`] = name;
for (const [name, code] of Object.entries(statuses)) constants[`HTTP_STATUS_${name}`] = code;

const names = Object.keys(constants);
// node's can't be changed
for (const name of names) {
  Object.defineProperty(constants, name, { writable: false, configurable: false });
}
const nameForErrorCode = names.slice(
  names.indexOf("NGHTTP2_NO_ERROR"),
  names.indexOf("NGHTTP2_HTTP_1_1_REQUIRED") + 1,
);

const {
  NGHTTP2_SESSION_SERVER, NGHTTP2_REFUSED_STREAM, NGHTTP2_ENHANCE_YOUR_CALM,
  NGHTTP2_CANCEL, STREAM_OPTION_EMPTY_PAYLOAD, STREAM_OPTION_GET_TRAILERS,
} = constants;
const ERR_PROTO = -505;
const ERR_FLOW_CONTROL = -524;
const ERR_STREAM_CLOSED = -510;
const ERR_STREAM_CLOSING = -511;
const ERR_SESSION_CLOSING = -530;
const ERR_CALLBACK_FAILURE = -902;

// what goes wrong with a frame, as the code that a stream ends with
const codeFor = {
  [ERR_STREAM_CLOSED]: constants.NGHTTP2_STREAM_CLOSED,
  [-523]: constants.NGHTTP2_COMPRESSION_ERROR,
  [-522]: constants.NGHTTP2_FRAME_SIZE_ERROR,
  [ERR_FLOW_CONTROL]: constants.NGHTTP2_FLOW_CONTROL_ERROR,
  [-533]: constants.NGHTTP2_REFUSED_STREAM,
  [ERR_PROTO]: constants.NGHTTP2_PROTOCOL_ERROR,
  [-531]: constants.NGHTTP2_PROTOCOL_ERROR,
  [-532]: constants.NGHTTP2_PROTOCOL_ERROR,
};

const settingsBuffer = new Uint32Array(29);
const optionsBuffer = new Uint32Array(15);
const sessionState = new Float64Array(9);
const streamState = new Float64Array(6);
const kSettingsFlags = 7;
const kCustomSettings = 8;
const maxCustomSettings = 10;
// where each setting is in the buffer and its number, in the order they're sent
const settingIds = [[0, 1], [1, 2], [4, 3], [2, 4], [3, 5], [5, 6], [6, 8]];
const defaultSettings = [4096, 1, 65535, 16384, 0xffffffff, 65535, 0];

const kBitfield = 0;
const kSessionUint8FieldCount = 12;
const kSessionHasRemoteSettingsListeners = 0;
const kSessionRemoteSettingsIsUpToDate = 1;
const kSessionHasPingListeners = 2;
const kSessionHasAltsvcListeners = 3;

// about what node counts for a stream, a ping and some settings
const streamSize = 560;
const smallSize = 200;

const kState = Symbol("state");
let callbacks;

const now = () => {
  const [seconds, nanoseconds] = process.hrtime();
  return seconds * 1e3 + nanoseconds / 1e6;
};

// Most of what follows is generators that yield each callback, as an object, a
// function and its arguments. That way what a callback leaves to
// process.nextTick can run before the next one, as node does when it was the
// loop that called
function enter(object, callback, args) {
  if (typeof callback !== "function") return undefined;
  // left as it is if this throws, for the listeners of uncaughtException
  const prior = AsyncContextFrame.exchange(object.frame);
  const result = Reflect.apply(callback, object, args);
  AsyncContextFrame.set(prior);
  return result;
}

function fromLoop(steps, answer) {
  const { done, value } = steps.next(answer);
  if (done) return;
  let result;
  loop.goOn(() => fromLoop(steps, result));
  result = enter(...value);
}

// and this is for what javascript called
function fromScript(steps) {
  let failed = false;
  let error;
  let step = steps.next();
  while (!step.done) {
    let answer;
    try {
      answer = enter(...step.value);
    } catch (thrown) {
      if (!failed) error = thrown;
      failed = true;
    }
    step = steps.next(answer);
  }
  if (failed) throw error;
  return step.value;
}

function sentSettings() {
  const flags = settingsBuffer[kSettingsFlags];
  const entries = [];
  for (const [at, id] of settingIds) {
    if (flags & (1 << at)) entries.push(id, settingsBuffer[at]);
  }
  for (let i = 0; i < settingsBuffer[kCustomSettings]; i++) {
    entries.push(settingsBuffer[kCustomSettings + 1 + i * 2], settingsBuffer[kCustomSettings + 2 + i * 2]);
  }
  return entries;
}

function option(at, otherwise) {
  return optionsBuffer[14] & (1 << at) ? optionsBuffer[at] : otherwise;
}

function cut(bytes, sizes) {
  let at = 0;
  return sizes.map((size) => {
    at += size;
    return Buffer.from(bytes.buffer, at - size, size);
  });
}

class Http2Session extends AsyncWrap {
  constructor(type) {
    super();
    const server = type === NGHTTP2_SESSION_SERVER;
    const hasResets = optionsBuffer[14] & (1 << 10) && optionsBuffer[14] & (1 << 11);
    const fields = new Uint8Array(kSessionUint8FieldCount);
    const limits = new Uint32Array(fields.buffer, 4, 2);
    limits[0] = 1000;
    limits[1] = 100;
    this.fields = fields;
    const remoteCustom = new Map();
    for (let i = 0; i < settingsBuffer[kCustomSettings]; i++) {
      remoteCustom.set(settingsBuffer[kCustomSettings + 1 + i * 2] & 0xffff, undefined);
    }
    Object.defineProperty(this, kState, {
      value: {
        session: native.create(
          server ? 1 : 0,
          option(0, 4096),
          option(1, 200),
          option(2, 65536),
          option(3, 100),
          option(12, 0),
          option(4, 0),
          option(9, 32),
          hasResets ? optionsBuffer[11] : 1000,
          hasResets ? optionsBuffer[10] : 33,
          option(13, 65535) | 0,
        ),
        limits,
        maxPairs: Math.max(option(5, 128), server ? 4 : 1),
        maxPings: option(6, 10),
        maxSettings: option(7, 10),
        maxMemory: option(8, 10) * 1e6,
        memory: 0,
        localCustom: new Map(),
        remoteCustom,
        streams: new Map(),
        pings: [],
        settings: [],
        // what was written, until all of it is in the bytes for the socket
        writes: new Map(),
        lastWrite: 0,
        // and after that until the socket took them
        outgoing: [],
        pendingResets: [],
        handle: undefined,
        invalidFrames: 0,
        rejectedStreams: 0,
        customError: null,
        inScope: false,
        writeScheduled: false,
        sending: false,
        writing: false,
        receiving: false,
        readingStopped: false,
        closing: false,
        destroyed: false,
        pendingClose: undefined,
        graceful: false,
        goawayAsked: false,
        goawaySent: false,
        chunksSent: 0,
      },
    });
  }

  // a native that gives what became of the session
  change(name, ...args) {
    const state = this[kState];
    state.session = native[name](state.session, ...args);
  }
  // and one that has an answer too
  ask(name, ...args) {
    const state = this[kState];
    const step = native[name](state.session, ...args);
    state.session = step[0];
    return step;
  }

  // whatever wants to go out does so soon after
  scoped(run) {
    const state = this[kState];
    if (state.inScope || state.writeScheduled) return run();
    state.inScope = true;
    try {
      return run();
    } finally {
      this.leave();
    }
  }
  leave() {
    const state = this[kState];
    state.inScope = false;
    if (!state.writeScheduled) this.scheduleWrite();
  }
  scheduleWrite() {
    const state = this[kState];
    if (!native.wants(state.session)[1]) return;
    state.writeScheduled = true;
    internal.soon(() => {
      if (state.writeScheduled) fromScript(this.sendPending());
    });
  }

  hasRoom(size) {
    const { memory, maxMemory } = this[kState];
    return memory + size <= maxMemory;
  }

  // takes what the handle reads, in place of the handle's own onread
  consume(handle) {
    this[kState].handle = handle;
    handle.reader = this;
  }
  receive(buffer) {
    const { handle } = this[kState];
    const steps = this.take(buffer);
    if (handle === undefined || handle instanceof JSStream || ArrayBuffer.isView(buffer)) fromScript(steps);
    else fromLoop(steps);
  }

  *take(buffer) {
    const state = this[kState];
    const size = buffer.byteLength;
    if (size === 0) return;
    const entered = !state.inScope && !state.writeScheduled;
    if (entered) state.inScope = true;
    state.memory += size;
    state.customError = null;
    state.receiving = true;
    this.change("receive", buffer, Math.floor(now() / 1000));
    const result = yield* this.readFrames();
    state.receiving = false;
    state.memory -= size;
    if (state.pendingClose !== undefined && !state.destroyed) {
      const { code, socketClosed } = state.pendingClose;
      state.pendingClose = undefined;
      yield* this.finishClose(code, socketClosed);
    }
    if (result < 0) yield [this, callbacks.error, [result, state.customError]];
    else if (!state.destroyed) yield* this.sendPending();
    if (entered) this.leave();
    this.maybeStopReading();
  }

  // gives 0, or the error that ends the connection
  *readFrames() {
    const state = this[kState];
    const { streams, limits } = state;
    for (;;) {
      const step = this.ask("next");
      switch (step[1]) {
        case 0:
          return 0;
        case 1: {
          const [, , id, category] = step;
          let stream = streams.get(id);
          if (stream === undefined) {
            let refusal;
            if (state.closing) refusal = NGHTTP2_REFUSED_STREAM;
            else if (streams.size >= native.read(state.session, false)[4] || !this.hasRoom(streamSize)) {
              if (state.rejectedStreams++ > limits[1]) return ERR_CALLBACK_FAILURE;
              refusal = NGHTTP2_ENHANCE_YOUR_CALM;
            }
            if (refusal !== undefined) {
              this.change("reset", id, refusal);
              this.change("answer", -1, 0);
              continue;
            }
            state.rejectedStreams = 0;
            this.change("hold", id);
            stream = new Http2Stream(this, id, category);
          } else {
            stream[kState].category = category;
          }
          const { destroyed, maxLength } = stream[kState];
          const room = state.maxMemory - state.memory;
          if (destroyed) this.change("answer", 0xffffffff, 0xffffffff);
          else this.change("answer", state.maxPairs, Math.min(maxLength, room));
          continue;
        }
        case 2: {
          const [, , id, , flags, headers, secret] = step;
          const stream = streams.get(id);
          if (stream === undefined || stream[kState].destroyed) continue;
          let size = headers.length * 16;
          for (const text of headers) size += text.length;
          stream[kState].headersSize += size;
          state.memory += size;
          yield [this, callbacks.headers, [stream, id, stream[kState].category, flags, headers, secret]];
          continue;
        }
        case 3: {
          const [, , id, data] = step;
          const stream = streams.get(id);
          if (stream === undefined || stream[kState].destroyed) continue;
          const size = data.byteLength;
          stream.bytesRead += size;
          streamBaseState[kReadBytesOrError] = size;
          streamBaseState[kArrayBufferOffset] = 0;
          yield [stream, stream.onread, [data]];
          if (stream[kState].destroyed) continue;
          if (stream[kState].reading) this.change("consume", id, size);
          else stream[kState].unread += size;
          if (native.unsent(state.session, id) > 4096) yield* this.sendPending();
          continue;
        }
        case 4: {
          const [, , id, flags, size] = step;
          const stream = streams.get(id);
          if (flags & 1 && stream !== undefined && !stream[kState].destroyed) {
            streamBaseState[kReadBytesOrError] = UV_EOF;
            yield [stream, stream.onread, [undefined]];
          } else if (size === 0 && this.isOneTooMany()) {
            return ERR_CALLBACK_FAILURE;
          }
          continue;
        }
        case 5: {
          const stream = streams.get(step[2]);
          if (stream !== undefined) stream[kState].peerReset = true;
          continue;
        }
        case 6:
          yield* this.readSettings(step[2], step[3]);
          continue;
        case 7: {
          const [, , ack, data] = step;
          if (ack) {
            const ping = state.pings.shift();
            if (ping === undefined) yield [this, callbacks.error, [ERR_PROTO]];
            else {
              state.memory -= smallSize;
              yield [ping, ping.done, [true, now() - ping.started, Buffer.from(data)]];
            }
          } else if (this.fields[kBitfield] & (1 << kSessionHasPingListeners)) {
            yield [this, callbacks.ping, [Buffer.from(data)]];
          }
          continue;
        }
        case 8: {
          const [, , code, lastStream, data] = step;
          const given = data.byteLength > 0 ? Buffer.from(data) : undefined;
          yield [this, callbacks.goaway, [code, lastStream, given]];
          continue;
        }
        case 9:
          if (this.fields[kBitfield] & (1 << kSessionHasAltsvcListeners)) {
            yield [this, callbacks.altsvc, step.slice(2)];
          }
          continue;
        case 10:
          yield [this, callbacks.origin, [step[2]]];
          continue;
        case 11:
          yield* this.closeStream(step[2], step[3]);
          continue;
        case 12: {
          const error = step[2];
          if (this.isOneTooMany()) return ERR_CALLBACK_FAILURE;
          if (error === ERR_STREAM_CLOSED || error === ERR_FLOW_CONTROL || error === ERR_PROTO) {
            yield [this, callbacks.error, [error]];
          }
          continue;
        }
        case 13:
          yield [this, callbacks.error, [ERR_PROTO]];
          continue;
        case 14:
          return step[2];
      }
    }
  }

  isOneTooMany() {
    const state = this[kState];
    if (state.invalidFrames++ <= state.limits[0]) return false;
    state.customError = "ERR_HTTP2_TOO_MANY_INVALID_FRAMES";
    return true;
  }

  *readSettings(ack, entries) {
    const state = this[kState];
    if (ack) {
      const settings = state.settings.shift();
      if (settings === undefined) yield [this, callbacks.error, [ERR_PROTO]];
      else {
        state.memory -= smallSize;
        yield [settings, settings.done, [true, now() - settings.started]];
      }
      return;
    }
    this.fields[kBitfield] &= ~(1 << kSessionRemoteSettingsIsUpToDate);
    for (let i = 0; i < entries.length; i += 2) {
      if (entries[i] >= kSettingsFlags && state.remoteCustom.has(entries[i])) {
        state.remoteCustom.set(entries[i], entries[i + 1]);
      }
    }
    if (this.fields[kBitfield] & (1 << kSessionHasRemoteSettingsListeners)) {
      yield [this, callbacks.settings, []];
    }
  }

  *closeStream(id, code) {
    const stream = this[kState].streams.get(id);
    if (stream === undefined || stream[kState].destroyed) return;
    stream[kState].code = code;
    const answer = yield [stream, callbacks.streamClose, [code, stream[kState].peerReset]];
    if (answer === undefined || answer === false) stream.destroy();
  }

  // gives 1 if it is already sending
  *sendPending() {
    const state = this[kState];
    if (state.destroyed) return 0;
    state.writeScheduled = false;
    if (state.sending) return 1;
    state.sending = true;
    let bytes;
    let sizes;
    while (bytes === undefined) {
      const step = this.ask("send");
      switch (step[1]) {
        case 0:
          bytes = new Uint8Array(step[2]);
          sizes = step[4];
          for (const number of step[3]) {
            const write = state.writes.get(number);
            state.writes.delete(number);
            if (write !== undefined) state.outgoing.push(write);
          }
          break;
        case 1: {
          const [, , id, type, error] = step;
          const over = error === ERR_SESSION_CLOSING || error === ERR_STREAM_CLOSED || error === ERR_STREAM_CLOSING;
          if (over && type !== 7) break;
          const code = codeFor[error] ?? constants.NGHTTP2_INTERNAL_ERROR;
          yield [this, callbacks.frameError, [id, type, code]];
          break;
        }
        case 2: {
          const stream = state.streams.get(step[2]);
          if (stream === undefined || stream[kState].destroyed) break;
          yield [stream, callbacks.trailers, []];
          break;
        }
        case 3:
          state.streams.get(step[2])?.pipeSource?.fill();
          break;
        case 4:
          yield* this.closeStream(step[2], step[3]);
          break;
        case 5:
          if (!state.closing && !state.destroyed && !state.graceful && !state.goawayAsked) {
            state.goawaySent = true;
          }
      }
    }
    const { handle } = state;
    if (handle === undefined || bytes.byteLength === 0) {
      yield* this.clearOutgoing();
      return 0;
    }
    state.chunksSent++;
    state.writing = true;
    const wrap = new WriteWrap();
    wrap.oncomplete = () => {
      if (handle instanceof JSStream) fromScript(this.wrote());
      else fromLoop(this.wrote());
    };
    const status =
      handle instanceof JSStream ? handle.writePieces(wrap, cut(bytes, sizes)) : handle.write(wrap, bytes);
    if (status !== 0 || streamBaseState[kLastWriteWasAsync] === 0) {
      state.writing = false;
      yield* this.clearOutgoing();
      yield* this.maybeEndGracefully();
    }
    this.maybeStopReading();
    if (state.goawaySent) {
      state.goawaySent = false;
      if (!state.closing && !state.destroyed) yield [this, callbacks.error, [ERR_PROTO]];
    }
    return 0;
  }

  *clearOutgoing() {
    const state = this[kState];
    state.sending = false;
    const { outgoing, pendingResets } = state;
    state.outgoing = [];
    for (const { stream, wrap } of outgoing) {
      yield [wrap, wrap.oncomplete, [0, stream, undefined]];
    }
    if (pendingResets.length === 0) return;
    state.pendingResets = [];
    yield* this.sendPending();
    for (const id of pendingResets) state.streams.get(id)?.flushReset();
  }

  // the socket took what we gave it
  *wrote() {
    const state = this[kState];
    yield* this.maybeEndGracefully();
    state.writing = false;
    yield* this.clearOutgoing();
    if (state.readingStopped && !state.writing && native.wants(state.session)[0]) {
      this.readAgain();
    }
    if (state.destroyed) {
      yield [this, this.ondone, []];
      this.readAgain();
    } else if (!state.writeScheduled) {
      this.scheduleWrite();
    }
  }

  readAgain() {
    const state = this[kState];
    if (state.handle === undefined) return;
    state.readingStopped = false;
    state.handle.readStart();
  }
  maybeStopReading() {
    const state = this[kState];
    if (state.readingStopped || state.closing || state.handle === undefined) return;
    if (native.wants(state.session)[0]) return;
    state.readingStopped = true;
    state.handle.readStop();
  }
  *maybeEndGracefully() {
    if (this[kState].graceful && !this.hasPendingData()) {
      yield [this, this.ongracefulclosecomplete, []];
    }
  }

  destroy(code, socketClosed) {
    const state = this[kState];
    if (state.closing) return;
    state.closing = true;
    if (state.receiving) state.pendingClose = { code, socketClosed };
    else fromScript(this.finishClose(code >>> 0, socketClosed));
  }
  *finishClose(code, socketClosed) {
    const state = this[kState];
    if (state.handle !== undefined) {
      state.readingStopped = true;
      state.handle.readStop();
    }
    if (!socketClosed) {
      this.change("finish", code);
      yield* this.sendPending();
    } else if (state.handle !== undefined) {
      state.handle.reader = undefined;
      state.handle = undefined;
    }
    state.destroyed = true;
    if (!state.writing || state.handle === undefined) {
      yield [this, this.ondone, []];
      this.readAgain();
    }
    for (const ping of state.pings) {
      internal.soon(() => enter(ping, ping.done, [false, now() - ping.started, undefined]));
    }
    state.pings = [];
  }

  goaway(code, lastStream, data) {
    const state = this[kState];
    if (state.destroyed) return;
    state.goawayAsked = true;
    const bytes = ArrayBuffer.isView(data) ? data : new Uint8Array(0);
    this.scoped(() => this.ask("goaway", code >>> 0, lastStream | 0, bytes));
  }
  hasPendingData() {
    const [reads, writes] = native.wants(this[kState].session);
    return reads || writes;
  }
  setGracefulClose() {
    this[kState].graceful = true;
  }
  updateChunksSent() {
    return (this.chunksSentSinceLastWrite = this[kState].chunksSent);
  }

  settings(callback) {
    const state = this[kState];
    const settings = { frame: this.frame, done: callback, started: now() };
    if (state.settings.length === state.maxSettings) {
      enter(settings, callback, [false, 0]);
      return false;
    }
    const entries = sentSettings();
    for (let i = 0; i < entries.length; i += 2) {
      const id = entries[i];
      const { localCustom } = state;
      if (id >= kSettingsFlags && (localCustom.has(id) || localCustom.size < maxCustomSettings)) {
        localCustom.set(id, entries[i + 1]);
      }
    }
    state.memory += smallSize;
    this.scoped(() => this.ask("settings", ...entries));
    state.settings.push(settings);
    return true;
  }
  ping(payload, callback) {
    const state = this[kState];
    const ping = { frame: this.frame, done: callback, started: now() };
    if (state.pings.length === state.maxPings) {
      enter(ping, callback, [false, 0, undefined]);
      return false;
    }
    state.memory += smallSize;
    const bytes = ArrayBuffer.isView(payload) ? payload : new Float64Array([ping.started]);
    this.scoped(() => this.change("ping", bytes));
    state.pings.push(ping);
    return true;
  }
  altsvc(id, origin, value) {
    this.scoped(() => this.ask("altsvc", id | 0, origin, value));
  }
  origin(origins) {
    this.scoped(() => this.ask("origin", origins));
  }
  request(headers, options) {
    return this.scoped(() => {
      const hasBody = (options & STREAM_OPTION_EMPTY_PAYLOAD) === 0;
      const hasTrailers = (options & STREAM_OPTION_GET_TRAILERS) !== 0;
      const id = this.ask("request", headers[0], hasBody, hasTrailers)[1];
      return id > 0 ? new Http2Stream(this, id, constants.NGHTTP2_HCAT_HEADERS, options) : id;
    });
  }

  setNextStreamID(id) {
    return this.ask("setNextId", id | 0)[1] === 0;
  }
  setLocalWindowSize(size) {
    return this.ask("setWindow", size | 0)[1];
  }
  refreshState() {
    sessionState.set(native.state(this[kState].session));
  }
  localSettings() {
    const { session, localCustom } = this[kState];
    writeSettings(native.read(session, false), localCustom);
  }
  remoteSettings() {
    const { session, remoteCustom } = this[kState];
    writeSettings(native.read(session, true), remoteCustom);
  }
}

function writeSettings(settings, custom) {
  settingsBuffer.set(settings);
  let count = 0;
  for (const [id, value] of custom) {
    if (value === undefined) continue;
    settingsBuffer[kCustomSettings + 1 + count * 2] = id;
    settingsBuffer[kCustomSettings + 2 + count * 2] = value;
    count++;
  }
  settingsBuffer[kCustomSettings] = count;
}

class Http2Stream extends LibuvStreamWrap {
  constructor(session, id, category, options = 0) {
    super();
    const { memory, streams, session: held } = session[kState];
    Object.defineProperty(this, kState, {
      value: {
        session,
        id,
        category,
        maxLength: Math.min(native.read(held, false)[5], 16777215),
        headersSize: 0,
        // bytes that came in while nobody read
        unread: 0,
        code: 0,
        reading: false,
        writable: true,
        peerReset: false,
        destroyed: false,
      },
    });
    streams.set(id, this);
    session[kState].memory = memory + streamSize;
    if (options & STREAM_OPTION_EMPTY_PAYLOAD) this.shutdown();
  }

  settle() {}
  askForBytes() {}
  release() {}

  id() {
    return this[kState].id;
  }

  readStart() {
    const { session, id, unread } = this[kState];
    this[kState].reading = true;
    this[kState].unread = 0;
    session.scoped(() => session.change("consume", id, unread));
    return 0;
  }
  readStop() {
    this[kState].reading = false;
    return 0;
  }

  write(given, bytes) {
    const { session, id, writable, destroyed } = this[kState];
    const size = bytes.byteLength;
    streamBaseState[kBytesWritten] = size;
    streamBaseState[kLastWriteWasAsync] = 0;
    streamBaseState[kLastWriteErr] = 0;
    if (!writable || destroyed) return UV_EOF;
    const wrap = given ?? new WriteWrap();
    this.bytesWritten += size;
    session.scoped(() => {
      const state = session[kState];
      const number = ++state.lastWrite;
      state.writes.set(number, { stream: this, wrap });
      session.change("write", id, bytes, number);
    });
    streamBaseState[kLastWriteWasAsync] = 1;
    return given ? 0 : wrap;
  }
  // gives 1, for done
  shutdown() {
    const { session, id, destroyed } = this[kState];
    if (destroyed) return UV_EPIPE;
    session.scoped(() => {
      this[kState].writable = false;
      session.change("end", id);
    });
    return 1;
  }

  respond(headers, options) {
    const { session, id, writable } = this[kState];
    const hasBody = writable && (options & STREAM_OPTION_EMPTY_PAYLOAD) === 0;
    const hasTrailers = (options & STREAM_OPTION_GET_TRAILERS) !== 0;
    return session.scoped(() => session.ask("respond", id, headers[0], hasBody, hasTrailers)[1]);
  }
  info(headers) {
    const { session, id } = this[kState];
    return session.scoped(() => session.ask("inform", id, headers[0])[1]);
  }
  trailers(headers) {
    const { session, id } = this[kState];
    return session.scoped(() => session.ask("trail", id, headers[0])[1]);
  }
  pushPromise(headers, options) {
    const { session, id } = this[kState];
    return session.scoped(() => {
      const hasBody = (options & STREAM_OPTION_EMPTY_PAYLOAD) === 0;
      const promised = session.ask("promise", id, headers[0], hasBody)[1];
      if (promised <= 0) return promised;
      return new Http2Stream(session, promised, constants.NGHTTP2_HCAT_HEADERS, options);
    });
  }
  priority() {
    this[kState].session.scoped(() => {});
  }

  rstStream(code) {
    const { session, id } = this[kState];
    const state = session[kState];
    code >>>= 0;
    this[kState].code = code;
    const later = () => {
      if (!state.pendingResets.includes(id)) state.pendingResets.push(id);
    };
    if (state.receiving && native.unsent(state.session, id) === 0) {
      if (code === NGHTTP2_CANCEL) later();
      else this.flushReset();
    } else if (state.inScope && code === NGHTTP2_CANCEL) {
      later();
    } else if (state.inScope && code === NGHTTP2_REFUSED_STREAM) {
      this.flushReset();
    } else if (fromScript(session.sendPending()) !== 0) {
      later();
    } else {
      this.flushReset();
    }
  }
  flushReset() {
    const { session, id, code } = this[kState];
    const state = session[kState];
    state.pendingResets = state.pendingResets.filter((other) => other !== id);
    session.scoped(() => session.change("reset", id, code));
  }

  destroy() {
    const { session, destroyed } = this[kState];
    if (destroyed) return;
    this[kState].destroyed = true;
    if (session[kState].receiving) internal.soon(() => this.finishDestroy());
    else this.finishDestroy();
  }
  finishDestroy() {
    const { session, id, headersSize } = this[kState];
    const state = session[kState];
    if (state.pendingResets.includes(id)) this.flushReset();
    if (!state.streams.delete(id)) return;
    state.memory -= streamSize + headersSize;
    session.change("forget", id);
    const left = [];
    for (const [number, write] of state.writes) {
      if (write.stream === this) {
        left.push(write.wrap);
        state.writes.delete(number);
      }
    }
    this.pipeSource?.unpipe();
    if (left.length === 0) return;
    internal.soon(() => {
      for (const wrap of left) enter(wrap, wrap.oncomplete, [UV_ECANCELED, this, undefined]);
    });
  }

  refreshState() {
    const { session, id } = this[kState];
    streamState.set(native.streamState(session[kState].session, id));
  }
}

// moves a file into a stream as the stream wants more
class StreamPipe extends AsyncWrap {
  #position;
  #left;
  #reading = false;
  #writing = false;
  #wanted = false;
  #ended = false;
  #closed = true;
  constructor(source, sink) {
    super();
    this.source = source;
    this.sink = sink;
    [this.#position, this.#left] = source.range;
    source.pipeTarget = this;
    sink.pipeSource = this;
  }

  start() {
    this.#closed = false;
    if (this.#wanted) this.fill();
  }
  fill() {
    this.#wanted = true;
    if (this.#closed || this.#reading || this.#writing || this.#ended) return;
    this.#wanted = false;
    this.#reading = true;
    const size = this.#left < 0 ? 65536 : Math.min(65536, this.#left);
    const buffer = new Uint8Array(size);
    const request = {
      oncomplete: (error, count = 0) => {
        this.#reading = false;
        if (this.#closed) return;
        if (error || count === 0) this.#end(error ? error.errno : UV_EOF);
        else this.#pass(buffer.subarray(0, count));
      },
    };
    if (size === 0) internal.soon(() => request.oncomplete(null, 0));
    else internal.internalBinding("fs").read(this.source.fd, buffer, 0, size, this.#position, request);
  }
  #pass(bytes) {
    if (this.#position >= 0) this.#position += bytes.byteLength;
    if (this.#left >= 0) this.#left -= bytes.byteLength;
    const wrap = new WriteWrap();
    wrap.oncomplete = (status) => {
      this.#writing = false;
      if (status !== 0) this.unpipe();
      else if (this.#wanted) this.fill();
    };
    this.#writing = true;
    if (this.sink.write(wrap, bytes) !== 0) {
      this.#writing = false;
      this.unpipe();
    }
  }
  #end(status) {
    this.#ended = true;
    streamBaseState[kReadBytesOrError] = status;
    enter(this.source, this.source.onread, [undefined]);
    this.sink.shutdown();
    this.unpipe();
  }
  unpipe() {
    if (this.#closed) return;
    this.#closed = true;
    internal.soon(() => {
      enter(this, this.onunpipe, []);
      this.source.pipeTarget = undefined;
      this.sink.pipeSource = undefined;
    });
  }
  isClosed() {
    return this.#closed;
  }
  pendingWrites() {
    return this.#writing ? 1 : 0;
  }
}

internal.addBinding("stream_pipe", () => ({ StreamPipe }));
internal.addBinding("http2", () => ({
  sessionState,
  streamState,
  settingsBuffer,
  optionsBuffer,
  streamStats: new Float64Array(6),
  sessionStats: new Float64Array(9),
  kBitfield,
  kSessionPriorityListenerCount: 1,
  kSessionFrameErrorListenerCount: 2,
  kSessionMaxInvalidFrames: 4,
  kSessionMaxRejectedStreams: 8,
  kSessionUint8FieldCount,
  kSessionHasRemoteSettingsListeners,
  kSessionRemoteSettingsIsUpToDate,
  kSessionHasPingListeners,
  kSessionHasAltsvcListeners,
  nghttp2ErrorString: (code) => errors[code] ?? "Unknown error code",
  refreshDefaultSettings() {
    settingsBuffer.set(defaultSettings);
    settingsBuffer[kSettingsFlags] = 127;
    settingsBuffer[kCustomSettings] = 0;
  },
  packSettings() {
    const packed = native.packSettings(...sentSettings());
    return packed && Buffer.from(packed);
  },
  setCallbackFunctions(
    error, priority, settings, ping, headers, frameError, goaway, altsvc, origin, trailers, streamClose,
  ) {
    callbacks = {
      error, priority, settings, ping, headers, frameError, goaway, altsvc, origin, trailers, streamClose,
    };
  },
  Http2Session,
  Http2Stream,
  nameForErrorCode,
  constants,
}));
