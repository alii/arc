"use strict";

// EventSource, to the html standard and with errors worded the way node words
// them. A stream of events is the body of a fetch that doesn't end

const internal = require("spark:internal");
const {
  AbortController,
  Event,
  EventTarget,
  createFastMessageEvent,
  internals,
} = require("spark:dom_events");
const { DOMException } = require("spark:domexception");
const { TextDecoder } = require("spark:encoding");
const { fetch, shared } = require("spark:fetch");
const { Buffer } = require("node:buffer");
const { setTimeout } = require("node:timers");
const { URL } = require("node:url");

const { argumentsRequired, enumerable, illegalInvocation, parsedUrl, scalarString } = shared;
const { transferable } = internal;
const process = internal.process();

const CONNECTING = 0;
const OPEN = 1;
const CLOSED = 2;

const RECONNECTION_TIME = 3000;
const LONGEST_TIMER = 2 ** 31 - 1;

let isWarned = false;

function warnOnce() {
  if (isWarned) return;
  isWarned = true;
  process.emitWarning("EventSource is experimental, expect them to change at any time.", {
    code: "UNDICI-ES",
  });
}

function dictionary(value, context) {
  if (value === undefined || value === null) return {};
  if (typeof value === "object" || typeof value === "function") return value;
  throw new TypeError(
    `${context}: Expected ${String(value)} to be one of: Null, Undefined, Object.`,
  );
}

// calls `take` with each line of a body, without what ends it: \r\n, \n or \r
async function readLines(body, take) {
  const decoder = new TextDecoder();
  // the start of a line that isn't all here yet
  let pieces = [];
  let isAfterReturn = false;
  for await (const bytes of body) {
    let text = decoder.decode(bytes, { stream: true });
    if (text === "") continue;
    if (isAfterReturn && text[0] === "\n") text = text.slice(1);
    isAfterReturn = text.endsWith("\r");
    const lines = text.split(/\r\n|\n|\r/);
    const rest = lines.pop();
    for (const line of lines) {
      pieces.push(line);
      take(pieces.join(""));
      pieces = [];
    }
    pieces.push(rest);
  }
}

class EventSource extends EventTarget {
  #url;
  #withCredentials;
  #state = CONNECTING;
  #controller = new AbortController();
  #reconnectionTime;
  // where the stream comes from, after any redirects
  #origin;
  #lastEventId = "";
  // the event whose first lines are here
  #data = [];
  #type = "";
  #id = "";

  constructor(url, init = {}) {
    super();
    transferable.modes.set(this, 0);
    const context = "EventSource constructor";
    argumentsRequired(context, 1, arguments.length);
    warnOnce();
    url = scalarString(url);
    const { withCredentials, node } = dictionary(init, context);
    const { reconnectionTime = RECONNECTION_TIME } = dictionary(node, context);
    this.#withCredentials = Boolean(withCredentials);
    this.#reconnectionTime = reconnectionTime >>> 0;
    try {
      this.#url = parsedUrl(url);
    } catch (error) {
      throw new DOMException(error, "SyntaxError");
    }
    this.#connect();
  }

  get readyState() {
    if (!(#url in this)) throw illegalInvocation();
    return this.#state;
  }

  get url() {
    if (!(#url in this)) throw illegalInvocation();
    return this.#url.href;
  }

  get withCredentials() {
    if (!(#url in this)) throw illegalInvocation();
    return this.#withCredentials;
  }

  close() {
    if (!(#url in this)) throw illegalInvocation();
    this.#state = CLOSED;
    this.#controller.abort();
  }

  async #connect() {
    let isStream = false;
    try {
      const response = await this.#ask();
      if (this.#state === CLOSED) return;
      const type = response.headers.get("content-type") ?? "";
      isStream = response.status === 200 && /^\s*text\/event-stream\s*(?:;|$)/i.test(type);
      if (isStream) {
        this.#state = OPEN;
        this.#origin = new URL(response.url).origin;
        this.#data = [];
        this.#type = "";
        this.#id = this.#lastEventId;
        this.dispatchEvent(new Event("open"));
        await readLines(response.body, (line) => this.#take(line));
      }
    } catch {
      // the server isn't there, or went away
      isStream = true;
    }
    if (this.#state === CLOSED) return;
    if (isStream) {
      this.#state = CONNECTING;
      const time = Math.min(this.#reconnectionTime, LONGEST_TIMER);
      setTimeout(() => {
        if (this.#state !== CLOSED) this.#connect();
      }, time).unref();
    } else {
      this.close();
    }
    this.dispatchEvent(new Event("error"));
  }

  // fetches the url. A name and password in it go along once the server asks
  async #ask() {
    const url = new URL(this.#url);
    const { username, password } = url;
    url.username = "";
    url.password = "";
    const headers = {
      accept: "text/event-stream",
      pragma: "no-cache",
      "cache-control": "no-cache",
    };
    if (this.#lastEventId !== "") {
      headers["last-event-id"] = Buffer.from(this.#lastEventId).toString("latin1");
    }
    const init = { headers, cache: "no-store", signal: this.#controller.signal };
    const response = await fetch(url, init);
    if (response.status !== 401 || (username === "" && password === "")) return response;
    await response.body.cancel();
    const credentials = Buffer.from(`${username}:${password}`).toString("base64");
    headers.authorization = `Basic ${credentials}`;
    return fetch(url, init);
  }

  #take(line) {
    if (line === "") return this.#dispatch();
    const colon = line.indexOf(":");
    const name = colon === -1 ? line : line.slice(0, colon);
    const value = colon === -1 ? "" : line.slice(colon + (line[colon + 1] === " " ? 2 : 1));
    if (name === "data") this.#data.push(value);
    if (name === "event") this.#type = value;
    if (name === "id" && !value.includes("\0")) this.#id = value;
    if (name === "retry" && /^[0-9]+$/.test(value)) this.#reconnectionTime = Number(value);
  }

  #dispatch() {
    const data = this.#data;
    const type = this.#type || "message";
    this.#lastEventId = this.#id;
    this.#data = [];
    this.#type = "";
    if (data.length === 0 || this.#state === CLOSED) return;
    this.dispatchEvent(
      createFastMessageEvent(type, {
        data: data.join("\n"),
        origin: this.#origin,
        lastEventId: this.#lastEventId,
      }),
    );
  }
}

enumerable(EventSource.prototype, ["readyState", "url", "withCredentials", "close"]);
for (const name of ["open", "message", "error"]) {
  internals.defineEventHandler(EventSource.prototype, name);
}
for (const [name, value] of Object.entries({ CONNECTING, OPEN, CLOSED })) {
  Object.defineProperty(EventSource, name, { value, enumerable: true });
  Object.defineProperty(EventSource.prototype, name, { value, enumerable: true });
}

module.exports = { EventSource };
