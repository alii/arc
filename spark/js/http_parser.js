"use strict";

// node's http_parser binding, over the parser in http_parser.gleam. That gives
// one event at a time, and the callbacks node sets under numbers hear of each

const loop = require("spark:loop");
const internal = require("spark:internal");
const { AsyncWrap } = require("spark:handles");
const { Buffer } = require("node:buffer");
const process = require("node:process");

const { getOptionValue } = internal.find("internal/options");
const AsyncContextFrame = internal.find("internal/async_context_frame");

const kHungry = 0;
const kMessageBegan = 1;
const kMoreHeaders = 2;
const kHeadersEnded = 3;
const kBody = 4;
const kMessageEnded = 5;
const kUpgraded = 6;
const kLimitWanted = 7;

const kOnMessageBegin = 0;
const kOnHeaders = 1;
const kOnHeadersComplete = 2;
const kOnBody = 3;
const kOnMessageComplete = 4;
const kOnExecute = 5;
const kOnTimeout = 6;

const REQUEST = 1;
const RESPONSE = 2;

const kState = Symbol("state");

function now() {
  const [seconds, nanoseconds] = process.hrtime();
  return seconds * 1e3 + nanoseconds / 1e6;
}

function parseError(bytesParsed, code, reason) {
  const error = new Error("Parse Error");
  error.bytesParsed = bytesParsed;
  error.code = code;
  error.reason = reason;
  return error;
}

class HTTPParser extends AsyncWrap {
  constructor() {
    super();
    Object.defineProperty(this, kState, {
      value: {
        parser: undefined,
        // the parser as it was when a callback was called
        told: undefined,
        // how much of a handle's bytes it has read
        at: 0,
        request: false,
        upgrade: false,
        paused: false,
        // no callback hears anything between remove and the next initialize
        removed: false,
        // what execute or kOnExecute is about
        buffer: undefined,
        handle: undefined,
        connections: undefined,
        // when the message that's being read started, or 0
        started: 0,
        // how many headers there can be, times two, or -1 before it's asked for
        limit: -1,
        headersDone: false,
        receivedData: false,
      },
    });
  }

  initialize(type, _resource, maxHeaderSize, lenient = 0, connections) {
    const state = this[kState];
    this.asyncReset();
    state.request = type === REQUEST;
    state.parser = native.create(
      state.request,
      lenient,
      maxHeaderSize || getOptionValue("--max-http-header-size"),
    );
    state.upgrade = false;
    state.paused = false;
    state.removed = false;
    state.headersDone = false;
    state.limit = -1;
    state.connections = connections ?? undefined;
    if (state.connections !== undefined) {
      state.receivedData = false;
      // a connection that never sends anything expires too
      state.started = now();
      state.connections.add(this);
    }
  }

  execute(buffer) {
    return this.read(buffer, 0, false);
  }

  // `ours` is whether the buffer came from a handle, so nobody else can change
  // it. Then what a callback for more headers or a piece of the body leaves to
  // process.nextTick runs before the next callback, as in node. It gives undefined
  // when it has to go on after that
  read(buffer, at, ours) {
    const state = this[kState];
    if (state.paused) return parseError(at, "HPE_PAUSED", "Paused");
    const outer = state.buffer;
    state.buffer = buffer;
    try {
      for (;;) {
        const step = native.next(state.parser, buffer, at, state.limit);
        at = step[1];
        state.parser = step[0];
        const kind = step[2];
        if (kind === kHungry || kind === kUpgraded) return at;
        if (kind === kLimitWanted) {
          const limit = this.maxHeaderPairs;
          state.limit = typeof limit === "number" && limit > 0 ? limit : 0;
          continue;
        }
        if (kind > kLimitWanted) {
          return state.upgrade ? at : parseError(at, step[3], step[4]);
        }
        const wrong = this.tell(step, buffer, ours);
        if (wrong !== undefined) return wrong;
        // closed or started again by a callback
        if (state.parser !== state.told) return at;
        if (ours && (kind === kBody || kind === kMoreHeaders)) {
          state.at = at;
          return undefined;
        }
      }
    } finally {
      state.buffer = outer;
    }
  }

  tell(step, buffer, ours) {
    const state = this[kState];
    state.told = step[0];
    switch (step[2]) {
      case kMessageBegan:
        state.headersDone = false;
        state.limit = -1;
        state.receivedData = true;
        state.started = now();
        state.connections?.activate(this);
        this.call(kOnMessageBegin);
        return;
      case kMoreHeaders:
        this.call(kOnHeaders, step[3], step[4]);
        return;
      case kHeadersEnded: {
        state.headersDone = true;
        state.limit = -1;
        state.upgrade = step[10];
        const answer = this.call(
          kOnHeadersComplete,
          step[3],
          step[4],
          step[5],
          state.request ? step[6] : undefined,
          state.request ? step[7] : undefined,
          state.request ? undefined : step[8],
          state.request ? undefined : step[9],
          step[10],
          step[11],
        );
        const code = Math.trunc(Number(answer)) || 0;
        if (code < 0 || code > 2) {
          return parseError(step[1], "HPE_CB_HEADERS_COMPLETE", "User callback error");
        }
        if (code !== 0 && state.parser === step[0]) {
          if (code === 2) state.upgrade = true;
          state.parser = native.answer(state.parser, code);
          state.told = state.parser;
        }
        return;
      }
      case kBody: {
        if (typeof this[kOnBody] !== "function") return;
        const body = buffer.subarray(step[1] - step[3], step[1]);
        this.call(kOnBody, ours ? body : Buffer.from(body));
        return;
      }
      case kMessageEnded:
        state.connections?.deactivate(this);
        state.started = 0;
        this.call(kOnMessageComplete);
    }
  }

  call(name, ...args) {
    const callback = this[name];
    if (this[kState].removed || typeof callback !== "function") return 0;
    // left as it is if this throws, for the listeners of uncaughtException
    const prior = AsyncContextFrame.exchange(this.frame);
    const result = Reflect.apply(callback, this, args);
    AsyncContextFrame.set(prior);
    return result;
  }

  finish() {
    const state = this[kState];
    while (state.parser !== undefined) {
      const step = native.finish(state.parser);
      state.parser = step[0];
      if (step[2] === kHungry) return undefined;
      if (step[2] > kLimitWanted) {
        return state.upgrade ? undefined : parseError(0, step[3], step[4]);
      }
      this.tell(step);
      if (state.parser !== step[0]) return undefined;
    }
  }

  close() {
    this[kState].parser = undefined;
    this.unconsume();
  }

  free() {}

  remove() {
    const state = this[kState];
    state.removed = true;
    state.connections?.delete(this);
  }

  pause() {
    this[kState].paused = true;
  }

  resume() {
    this[kState].paused = false;
  }

  // takes what the handle reads, in place of the handle's own onread
  consume(handle) {
    this[kState].handle = handle;
    handle.reader = this;
  }

  unconsume() {
    const state = this[kState];
    if (state.handle === undefined) return;
    state.handle.reader = undefined;
    state.handle = undefined;
  }

  receive(bytes) {
    this.readOn(Buffer.from(bytes), 0);
  }

  readOn(buffer, at) {
    const state = this[kState];
    const result = this.read(buffer, at, true);
    if (result === undefined) {
      loop.goOn(() => {
        if (state.parser === state.told) this.readOn(buffer, state.at);
      });
      return;
    }
    state.buffer = buffer;
    try {
      this.call(kOnExecute, result);
    } finally {
      state.buffer = undefined;
    }
  }

  getCurrentBuffer() {
    return Buffer.from(this[kState].buffer ?? []);
  }
}

Object.assign(HTTPParser, {
  REQUEST,
  RESPONSE,
  kOnMessageBegin,
  kOnHeaders,
  kOnHeadersComplete,
  kOnBody,
  kOnMessageComplete,
  kOnExecute,
  kOnTimeout,
  kLenientNone: 0,
  kLenientHeaders: 1,
  kLenientChunkedLength: 2,
  kLenientKeepAlive: 4,
  kLenientTransferEncoding: 8,
  kLenientVersion: 16,
  kLenientDataAfterClose: 32,
  kLenientOptionalLFAfterCR: 64,
  kLenientOptionalCRLFAfterChunk: 128,
  kLenientOptionalCRBeforeLF: 256,
  kLenientSpacesAfterChunkSize: 512,
  kLenientHeaderValueRelaxed: 1024,
  kLenientAll: 1023,
});

// the connections of a server, and which of them are in the middle of a message
class ConnectionsList {
  #all = new Set();
  #active = new Set();

  add(parser) {
    this.#all.add(parser);
    this.activate(parser);
  }
  delete(parser) {
    this.#all.delete(parser);
    this.#active.delete(parser);
  }
  activate(parser) {
    this.#active.delete(parser);
    this.#active.add(parser);
  }
  deactivate(parser) {
    this.#active.delete(parser);
  }

  all() {
    return [...this.#all];
  }
  idle() {
    return this.all().filter((parser) => {
      const { started, receivedData } = parser[kState];
      return started === 0 || !receivedData;
    });
  }
  active() {
    return [...this.#active];
  }
  expired(headersTimeout, requestTimeout) {
    if (requestTimeout > 0 && headersTimeout > requestTimeout) {
      [headersTimeout, requestTimeout] = [requestTimeout, headersTimeout];
    }
    const time = now();
    const late = (started, timeout) => timeout > 0 && started < time - timeout;
    const found = this.active().filter((parser) => {
      const { started, headersDone } = parser[kState];
      return (!headersDone && late(started, headersTimeout)) || late(started, requestTimeout);
    });
    for (const parser of found) this.#active.delete(parser);
    return found;
  }
}

const allMethods = native.methods();

module.exports = {
  HTTPParser,
  ConnectionsList,
  allMethods,
  // without those of rtsp and the start of http/2
  methods: allMethods.filter((_, number) => number <= 33 || number === 46),
};
internal.addBinding("http_parser", () => module.exports);
