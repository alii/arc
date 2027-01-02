"use strict";

// the sockets, pipes and processes that node's files expect from its native
// side, under the names node gives them. Everything here answers in a turn of
// the loop, and errors are libuv's numbers

const loop = require("spark:loop");
const internal = require("spark:internal");
const { Buffer } = require("node:buffer");

const { AsyncWrap, asyncHooks, callInside, errnoOf, makeCallback } = internal;
const kState = Symbol("state");
// these run with whatever a program left of the builtins, so no spreading: it
// reads Array.prototype[Symbol.iterator]
const { apply } = Reflect;
const { signals } = internal.internalBinding("constants").os;
const UV_EOF = -4095;
const UV_EBADF = errnoOf("EBADF");
const UV_EINVAL = errnoOf("EINVAL");
const UV_ENOTSUP = errnoOf("ENOTSUP");
const UV_ECANCELED = errnoOf("ECANCELED");
const UV_EAGAIN = errnoOf("EAGAIN");
const UV_ENOSYS = errnoOf("ENOSYS");

const arrived = [];
// handles that are open, doing something and not unrefed
const active = new Set();
// answers that the program waits for whatever its handles say
let requests = 0;

loop.addSource({
  step() {
    const next = arrived.shift();
    if (next === undefined) return false;
    // left as it is if this throws, for the listeners of uncaughtException
    const prior = native.setContext(next.frame);
    next.run();
    native.setContext(prior);
    return true;
  },
  wait: () => (arrived.length > 0 ? 0 : -1),
  alive: () => arrived.length > 0 || requests > 0 || active.size > 0,
  resources: () => [
    ...Array.from(active, (handle) => handle.constructor.name),
    ...new Array(requests).fill("Request"),
  ],
});

const arrive = (frame, run) => arrived.push({ frame, run });

function attempt(name, ...args) {
  try {
    return { answer: native[name](...args), status: 0 };
  } catch (code) {
    if (typeof code !== "string") throw code;
    return { answer: undefined, status: errnoOf(code) };
  }
}

// `done` gets libuv's number for the error, or 0 and the answer
function later(frame, done, name, ...args) {
  ask(frame, done, name, args);
}

function ask(frame, done, name, args) {
  internal.whenDone(
    apply(native[`${name}Later`], native, args),
    (answer) => arrive(frame, () => done(0, answer)),
    (code) => {
      if (typeof code !== "string") throw code;
      arrive(frame, () => done(errnoOf(code)));
    },
  );
}

function request(frame, done, name, ...args) {
  requests++;
  later(
    frame,
    (status, answer) => {
      requests--;
      done(status, answer);
    },
    name,
    ...args,
  );
}

class HandleWrap extends AsyncWrap {
  constructor(provider) {
    super(provider);
    // node keeps this out of sight
    Object.defineProperty(this, kState, {
      value: { refed: true, closed: false, busy: false },
    });
  }
  ref() {
    this[kState].refed = true;
    this.settle();
  }
  unref() {
    this[kState].refed = false;
    this.settle();
  }
  hasRef() {
    return this[kState].refed && !this[kState].closed;
  }
  settle() {
    const { refed, closed, busy } = this[kState];
    if (refed && busy && !closed) active.add(this);
    else active.delete(this);
  }
  occupy(busy) {
    this[kState].busy = busy;
    this.settle();
  }
  close(callback) {
    const state = this[kState];
    if (state.closed) return;
    state.closed = true;
    this.settle();
    this.release();
    internal.closed(() => {
      try {
        if (typeof callback === "function") makeCallback(this, callback, []);
      } finally {
        this.endAsync();
      }
    });
  }
  release() {}
}

// these only start to be anything once a handle has them wait
class Request extends AsyncWrap {
  begin(handle) {
    if (this.getAsyncId() !== -1) return;
    const { provider } = this.constructor;
    if (handle === undefined || !asyncHooks.on) {
      this.beginAsync(provider, this);
      return;
    }
    asyncHooks.defaultTriggerAsyncIdScope(handle.getAsyncId(), () => {
      this.beginAsync(provider, this);
    });
  }
  finish(...args) {
    internal.completeRequest(this, args);
  }
}
class WriteWrap extends Request {
  static provider = "WRITEWRAP";
  writeStatus = null;
}
class ShutdownWrap extends Request {
  static provider = "SHUTDOWNWRAP";
}
class TCPConnectWrap extends Request {
  static provider = "TCPCONNECTWRAP";
}
class PipeConnectWrap extends Request {
  static provider = "PIPECONNECTWRAP";
}

const kReadBytesOrError = 0;
const kArrayBufferOffset = 1;
const kBytesWritten = 2;
const kLastWriteWasAsync = 3;
const kLastWriteErr = 4;
const streamBaseState = new Int32Array(5);

const hidden = (value) => ({ value, writable: true, configurable: true });

class LibuvStreamWrap extends HandleWrap {
  constructor(provider) {
    super(provider);
    Object.defineProperties(this, {
      fd: { ...hidden(-1), enumerable: true },
      bytesRead: hidden(0),
      bytesWritten: hidden(0),
      writeQueueSize: hidden(0),
      wantsBytes: hidden(false),
      asked: hidden(false),
      held: hidden(undefined),
      neverOpened: hidden(false),
      // what it goes by while it connects
      bound: hidden(-1),
      sending: hidden(undefined),
      userBuffer: hidden(undefined),
    });
  }

  adopt(fd) {
    this.fd = fd;
    return 0;
  }
  open(fd) {
    return this.adopt(fd);
  }
  // the program's own streams stay open until it ends
  release() {
    if (this.fd > 2) attempt("hangup", this.fd);
    this.fd = -1;
  }

  readStart() {
    if (this[kState].closed) return UV_EBADF;
    this.wantsBytes = true;
    this.occupy(true);
    if (this.held !== undefined) {
      const held = this.held;
      this.held = undefined;
      arrive(this.frame, () => this.deliver(0, held));
    } else if (this.neverOpened) {
      arrive(this.frame, () => this.deliver(0, new ArrayBuffer(0)));
    } else {
      // not yet, since node starts a stream that it may then give to a child
      arrive(this.frame, () => this.wantsBytes && this.askForBytes());
    }
    return 0;
  }
  readStop() {
    this.wantsBytes = false;
    this.occupy(this.listening === true);
    return 0;
  }
  askForBytes() {
    if (this.asked || this.fd < 0) return;
    this.asked = true;
    later(
      this.frame,
      (status, bytes) => {
        this.asked = false;
        // a child was given this stream while we waited
        if (status === UV_ECANCELED && this.wantsBytes) this.askForBytes();
        else this.deliver(status, bytes);
      },
      "receive",
      this.fd,
    );
  }
  deliver(status, bytes) {
    if (this[kState].closed) return;
    if (!this.wantsBytes) {
      if (status === 0) this.held = bytes;
      return;
    }
    const size = status === 0 ? bytes.byteLength : 0;
    if (size === 0) {
      this.occupy(false);
      streamBaseState[kReadBytesOrError] = status === 0 ? UV_EOF : status;
      makeCallback(this, this.onread, [undefined]);
      return;
    }
    try {
      if (this.userBuffer !== undefined) {
        this.fill(new Uint8Array(bytes));
      } else {
        this.bytesRead += size;
        streamBaseState[kReadBytesOrError] = size;
        streamBaseState[kArrayBufferOffset] = 0;
        makeCallback(this, this.onread, [bytes]);
      }
    } finally {
      // a listener that throws doesn't stop the reading
      if (this.wantsBytes && this.held === undefined) this.askForBytes();
    }
  }
  fill(bytes) {
    const part = bytes.subarray(0, this.userBuffer.byteLength);
    new Uint8Array(
      this.userBuffer.buffer,
      this.userBuffer.byteOffset,
      this.userBuffer.byteLength,
    ).set(part);
    this.bytesRead += part.byteLength;
    streamBaseState[kReadBytesOrError] = part.byteLength;
    const next = makeCallback(this, this.onread, [undefined]);
    if (next !== undefined) this.userBuffer = next;
    if (part.byteLength === bytes.byteLength || this[kState].closed) return;
    const rest = bytes.slice(part.byteLength);
    if (this.wantsBytes) this.fill(rest);
    else this.held = rest.buffer;
  }
  useUserBuffer(buffer) {
    this.userBuffer = buffer;
  }

  // gives what node's files expect from every kind of write: 0 when the bytes
  // are gone, a request if they have to wait, or an error's number
  write(given, bytes) {
    const size = bytes.byteLength;
    streamBaseState[kBytesWritten] = size;
    streamBaseState[kLastWriteWasAsync] = 0;
    streamBaseState[kLastWriteErr] = 0;
    if (this.fd < 0) return UV_EBADF;
    this.bytesWritten += size;
    if (this.fd <= 2) return attempt("print", this.fd, bytes).status;
    let taken = 0;
    if (this.sending === undefined) {
      const { answer, status } = attempt("offer", this.fd, bytes);
      if (status !== 0) return status;
      taken = answer;
      if (taken === size) return 0;
    }
    const wrap = given ?? new WriteWrap();
    wrap.begin(this);
    streamBaseState[kLastWriteWasAsync] = 1;
    const left = bytes.subarray(taken);
    this.writeQueueSize += left.byteLength;
    this.queue((done) => {
      request(
        wrap.frame,
        (status) => {
          this.writeQueueSize -= left.byteLength;
          done();
          wrap.finish(status, this, undefined);
        },
        "send",
        this.fd,
        left,
      );
    });
    return given ? 0 : wrap;
  }
  // one at a time, in order
  queue(start) {
    const next = () => {
      const following = this.sending.shift();
      if (following === undefined) this.sending = undefined;
      else following(next);
    };
    if (this.sending !== undefined) this.sending.push(start);
    else {
      this.sending = [];
      start(next);
    }
  }
  writeBuffer(req, buffer) {
    return this.write(
      req,
      new Uint8Array(buffer.buffer, buffer.byteOffset, buffer.byteLength),
    );
  }
  writeUtf8String(req, string, handle) {
    const bytes = Buffer.from(string, "utf8");
    return handle ? this.pass(req, bytes, handle) : this.write(req, bytes);
  }
  // sends an open socket along with some bytes
  pass(req, bytes, handle) {
    streamBaseState[kBytesWritten] = bytes.byteLength;
    streamBaseState[kLastWriteWasAsync] = 0;
    streamBaseState[kLastWriteErr] = 0;
    if (this.fd < 0) return UV_EBADF;
    if (this.sending === undefined) {
      const { status } = attempt("pass", this.fd, bytes, handle.fd, 0);
      if (status !== errnoOf("ETIMEDOUT")) return status;
    }
    streamBaseState[kLastWriteWasAsync] = 1;
    req.begin(this);
    this.queue((done) => {
      const finish = (status) => {
        done();
        req.finish(status, this, undefined);
      };
      request(req.frame, finish, "pass", this.fd, bytes, handle.fd, -1);
    });
    return 0;
  }
  writeAsciiString(req, string) {
    return this.write(req, Buffer.from(string, "latin1"));
  }
  writeLatin1String(req, string) {
    return this.write(req, Buffer.from(string, "latin1"));
  }
  writeUcs2String(req, string) {
    return this.write(req, Buffer.from(string, "utf16le"));
  }
  writev(req, chunks, allBuffers) {
    const buffers = [];
    if (allBuffers) buffers.push(...chunks);
    else {
      for (let i = 0; i < chunks.length; i += 2) {
        const chunk = chunks[i];
        buffers.push(
          typeof chunk === "string" ? Buffer.from(chunk, chunks[i + 1]) : chunk,
        );
      }
    }
    return this.write(req, Buffer.concat(buffers));
  }
  shutdown(req) {
    if (this.fd < 0) return errnoOf("ENOTCONN");
    req.begin(this);
    this.queue((done) => {
      const finish = (status) => {
        done();
        req.finish(status, this, undefined);
      };
      if (this.fd < 0) arrive(req.frame, () => finish(errnoOf("ECANCELED")));
      else if (this.fd <= 2) arrive(req.frame, () => finish(0));
      else request(req.frame, finish, "shutdown", this.fd);
    });
    return 0;
  }
  setBlocking() {
    return 0;
  }

  startListening(backlog = 0) {
    const { status } = attempt("listen", this.fd, backlog);
    if (status !== 0) return status;
    this.listening = true;
    this.occupy(true);
    this.acceptNext();
    return 0;
  }
  acceptNext() {
    later(
      this.frame,
      (status, fd) => {
        if (this[kState].closed) {
          if (status === 0) attempt("hangup", fd);
          return;
        }
        if (status !== 0) {
          makeCallback(this, this.onconnection, [status, undefined]);
          return;
        }
        this.acceptNext();
        const client = asyncHooks.defaultTriggerAsyncIdScope(
          this.getAsyncId(),
          () => new this.constructor(0),
        );
        client.adopt(fd);
        makeCallback(this, this.onconnection, [0, client]);
      },
      "accept",
      this.fd,
    );
  }
  reach(req, ...address) {
    const from = this.fd;
    this.bound = from;
    this.fd = -1;
    this.occupy(true);
    req.begin(this);
    request(
      req.frame,
      (status, fd) => {
        this.occupy(this.wantsBytes);
        if (this[kState].closed) {
          if (status === 0) attempt("hangup", fd);
          req.finish(errnoOf("ECANCELED"), this, req, false, false);
          return;
        }
        if (status === 0) {
          this.adopt(fd);
          if (this.wantsBytes) this.askForBytes();
        }
        req.finish(status, this, req, true, true);
      },
      "connect",
      ...address,
      from,
      130_000,
    );
    return 0;
  }
}
Object.defineProperty(LibuvStreamWrap.prototype, "isStreamBase", { value: true });

function named(handle, peer, out) {
  const fd = handle.fd < 0 && !peer ? (handle.bound ?? -1) : handle.fd;
  if (fd < 0) return peer ? errnoOf("ENOTCONN") : UV_EBADF;
  const { answer, status } = attempt("nameOf", fd, peer ? 1 : 0);
  if (status !== 0) return status;
  const [address, port] = answer;
  out.address = address;
  out.family = address.includes(":") ? "IPv6" : "IPv4";
  out.port = port;
  return 0;
}

const configure = (handle, name, ...values) =>
  attempt("configure", handle.fd, name, joined(values));

// 0, or why this machine has no ipv6
let ipv6Status;
function canUseIPv6() {
  if (ipv6Status === undefined) {
    const { answer, status } = attempt("bindDatagram", "::", 0, 0);
    if (status === 0) attempt("hangup", answer);
    ipv6Status = status === errnoOf("EAFNOSUPPORT") ? status : 0;
  }
  return ipv6Status;
}

const tcpConstants = { SOCKET: 0, SERVER: 1, UV_TCP_IPV6ONLY: 1, UV_TCP_REUSEPORT: 2 };
const udpConstants = { UV_UDP_IPV6ONLY: 1, UV_UDP_REUSEADDR: 4, UV_UDP_REUSEPORT: 8 };

function providerOf(type, ...names) {
  if (names[type] === undefined) throw new TypeError("type is not a number");
  return names[type];
}

class TCP extends LibuvStreamWrap {
  constructor(type) {
    super(providerOf(type, "TCPWRAP", "TCPSERVERWRAP"));
    this[kState].isServer = type === 1;
  }
  // what node calls it in process.getActiveResourcesInfo
  get kind() {
    return this[kState].isServer ? "TCPServerWrap" : "TCPSocketWrap";
  }
  bind(address, port, flags = 0) {
    if (this.fd >= 0) return UV_EINVAL;
    const { UV_TCP_REUSEPORT } = tcpConstants;
    if (flags & UV_TCP_REUSEPORT) flags ^= UV_TCP_REUSEPORT | udpConstants.UV_UDP_REUSEPORT;
    const { answer, status } = attempt("bind", address, port >>> 0, flags);
    if (status === 0) this.adopt(answer);
    return status;
  }
  bind6(address, port, flags) {
    return this.bind(address, port, flags);
  }
  connect(req, address, port) {
    return this.reach(req, address, port);
  }
  connect6(req, address, port) {
    return canUseIPv6() || this.reach(req, address, port);
  }
  listen(backlog) {
    const status = this.fd < 0 ? this.bind("0.0.0.0", 0) : 0;
    return status || this.startListening(backlog);
  }
  getsockname(out) {
    return named(this, false, out);
  }
  getpeername(out) {
    return named(this, true, out);
  }
  setNoDelay(on) {
    return configure(this, "noDelay", on ? 1 : 0).status;
  }
  setKeepAlive(on, after = 0, every = 0, times = 0) {
    return configure(this, "keepAlive", on ? 1 : 0, after, every, times).status;
  }
  setTypeOfService(value) {
    this[kState].typeOfService = value;
    return 0;
  }
  getTypeOfService() {
    return this[kState].typeOfService ?? 0;
  }
  setSimultaneousAccepts() {
    return 0;
  }
  reset(callback) {
    const { status } = attempt("reset", this.fd);
    if (status !== 0) return status;
    this.fd = -1;
    this.close(callback);
    return 0;
  }
}

// a socket's path, which can't be as long as other paths. One that starts with
// a zero byte isn't a file
function fromHere(path) {
  if (path.startsWith("/") || path.startsWith("\0")) return path;
  const whole = require("node:path").resolve(path);
  return Buffer.byteLength(whole) < 104 ? whole : path;
}

class Pipe extends LibuvStreamWrap {
  constructor(type) {
    super(providerOf(type, "PIPEWRAP", "PIPESERVERWRAP", "PIPEWRAP"));
    this.pendingHandle = undefined;
    Object.defineProperty(this, "path", hidden(undefined));
    Object.defineProperty(this, "isChannel", hidden(type === 2));
  }
  // for a channel, `fd` stands for the program's end of the one to the program
  // that forked it
  open(fd) {
    if (!this.isChannel) return super.open(fd);
    const path = native.channel();
    if (path === "") return UV_ENOTSUP;
    const { answer, status } = attempt("connect", path, -1, -1, 10_000);
    if (status === 0) this.adopt(answer);
    return status;
  }
  askForBytes() {
    if (!this.isChannel) return super.askForBytes();
    if (this.asked || this.fd < 0) return;
    this.asked = true;
    later(
      this.frame,
      (status, answer) => {
        this.asked = false;
        const [bytes, fd, kind] = answer ?? [];
        if (fd >= 0) {
          const Handle = { tcp: TCP, udp: UDP, pipe: Pipe }[kind];
          this.pendingHandle = new Handle(0);
          this.pendingHandle.adopt(fd);
        }
        this.deliver(status, bytes);
      },
      "receivePassed",
      this.fd,
    );
  }
  bind(path) {
    if (this.fd >= 0) return UV_EINVAL;
    const { answer, status } = attempt("bind", fromHere(path), -1, 0);
    if (status === 0) {
      this.adopt(answer);
      this.path = path;
    }
    // libuv makes these the same everywhere
    return status === errnoOf("ENOENT") ? errnoOf("EACCES") : status;
  }
  listen(backlog) {
    return this.startListening(backlog);
  }
  connect(req, path) {
    return this.reach(req, fromHere(path), -1);
  }
  // lets everyone read from it with 1, write to it with 2
  fchmod(more) {
    if (this.path === undefined) return UV_EBADF;
    const fs = require("node:fs");
    const mode = (more & 1 ? 0o444 : 0) | (more & 2 ? 0o222 : 0);
    try {
      fs.chmodSync(this.path, fs.statSync(this.path).mode | mode);
      return 0;
    } catch (error) {
      return error.errno ?? UV_EINVAL;
    }
  }
  setPendingInstances() {}
}

const joined = (texts) => texts.map((text) => `${text}\0`).join("");

// how the `spawn` native takes each of node's kinds of stdio
function stream(stdio) {
  switch (stdio.type) {
    case "ignore":
      return "nothing";
    case "pipe":
    case "overlapped":
      return stdio.ipc ? "channel" : "pipe";
    case "inherit":
      return `${stdio.fd}`;
    case "fd":
      return `${stdio.fd}`;
    default:
      return `${stdio.handle?.fd ?? stdio.wrapType ?? 0}`;
  }
}

const command = (options) => [
  options.file,
  joined((options.args ?? [options.file]).slice(1)),
  joined(options.envPairs ?? envPairs()),
  options.cwd || currentDirectory(),
  joined((options.stdio ?? []).map(stream)),
  options.args?.[0] ?? options.file,
];

const currentDirectory = () => require("node:process").cwd();
const envPairs = () =>
  Object.entries(require("node:process").env).map(([name, value]) => `${name}=${value}`);

const signalNames = new Map(
  Object.entries(signals)
    .reverse()
    .map(([name, number]) => [number, name]),
);
const signalName = (number) =>
  number === 0 ? null : (signalNames.get(number) ?? `SIG${number}`);

class Process extends HandleWrap {
  constructor() {
    super("PROCESSWRAP");
  }
  get kind() {
    return "ProcessWrap";
  }
  spawn(file, args, cwd, envPairs, stdio) {
    const { answer, status } = attempt(
      "spawn",
      ...command({ file, args, cwd, envPairs, stdio }),
    );
    if (status !== 0) {
      // the pipes of a child that never started have nothing in them
      for (const { handle } of stdio) if (handle) handle.neverOpened = true;
      return status;
    }
    const [pid, ...fds] = answer;
    this.pid = pid;
    fds.forEach((fd, i) => {
      if (fd >= 0) stdio[i].handle.adopt(fd);
    });
    this.occupy(true);
    later(
      this.frame,
      (_status, ended) => {
        this.occupy(false);
        this[kState].ended = true;
        const [code, signal] = ended ?? [0, 0];
        makeCallback(this, this.onexit, [code, signalName(signal) ?? ""]);
      },
      "waitFor",
      pid,
    );
    return 0;
  }
  kill(signal) {
    if (this[kState].ended || this.pid === undefined) return errnoOf("ESRCH");
    const { status } = attempt("kill", this.pid, signal);
    // it can have ended already, only the program hasn't heard of it yet
    return status === errnoOf("ESRCH") ? 0 : status;
  }
}

class Signal extends HandleWrap {
  constructor() {
    super("SIGNALWRAP");
  }
  get kind() {
    return "SignalWrap";
  }
  start(signal) {
    const { answer, status } = attempt("watchSignal", signal);
    if (status !== 0) return status;
    this[kState].fd = answer;
    this.occupy(true);
    this.next(signal);
    return 0;
  }
  next(signal) {
    const { fd } = this[kState];
    later(
      this.frame,
      (status) => {
        if (status !== 0 || this[kState].fd !== fd) return;
        this.next(signal);
        makeCallback(this, this.onsignal, [signal]);
      },
      "nextSignal",
      fd,
    );
  }
  stop() {
    const { fd } = this[kState];
    if (fd !== undefined) attempt("hangup", fd);
    this[kState].fd = undefined;
    this.occupy(false);
    return 0;
  }
  release() {
    this.stop();
  }
}

function spawnSync(options) {
  const piped = (options.stdio ?? []).map((stdio) => stdio.type === "pipe");
  const input = options.stdio?.[0]?.input;
  const { answer, status } = attempt(
    "run",
    ...command(options),
    input === undefined || input === null
      ? new Uint8Array(0)
      : new Uint8Array(input.buffer, input.byteOffset, input.byteLength),
    options.timeout ?? 0,
    Number.isFinite(options.maxBuffer) ? options.maxBuffer : -1,
    options.killSignal ?? signals.SIGTERM,
  );
  if (status !== 0) {
    return { error: status, status: null, signal: null, output: null, pid: 0 };
  }
  const [pid, code, signal, streams, error] = answer;
  const output = piped.map((isPiped, i) => (isPiped && i > 0 ? Buffer.alloc(0) : null));
  for (const [i, bytes] of streams) output[i] = Buffer.from(bytes);
  const result = {
    status: signal === 0 ? code : null,
    signal: signalName(signal),
    output,
    pid,
  };
  if (error !== "") result.error = errnoOf(error);
  return result;
}

function finishInside(req, args) {
  try {
    callInside(req, req.oncomplete, args);
  } finally {
    req.endAsync();
  }
}

// a stream that's written in js. js_stream_socket.js puts its own functions on
// each one: onreadstart, onwrite and so on
class JSStream extends LibuvStreamWrap {
  constructor() {
    super("JSSTREAM");
  }
  settle() {}
  askForBytes() {}
  release() {}
  readStart() {
    this.wantsBytes = true;
    const held = this.held;
    this.held = undefined;
    if (held !== undefined) arrive(this.frame, () => this.deliver(0, held));
    return this.onreadstart();
  }
  readStop() {
    this.wantsBytes = false;
    return this.onreadstop();
  }
  write(given, bytes) {
    const wrap = given ?? new WriteWrap();
    wrap.begin(this);
    streamBaseState[kBytesWritten] = bytes.byteLength;
    streamBaseState[kLastWriteWasAsync] = 1;
    this.bytesWritten += bytes.byteLength;
    const { buffer, byteOffset, byteLength } = bytes;
    const status = this.onwrite(wrap, [Buffer.from(buffer, byteOffset, byteLength)]);
    if (status !== 0) return status;
    return given ? 0 : wrap;
  }
  shutdown(req) {
    req.begin(this);
    return this.onshutdown(req);
  }
  readBuffer(bytes) {
    this.deliver(0, new Uint8Array(bytes).buffer);
  }
  emitEOF() {
    this.deliver(0, new ArrayBuffer(0));
  }
  finishWrite(req, status) {
    finishInside(req, [status, this, undefined]);
  }
  finishShutdown(req, status) {
    finishInside(req, [status, this, undefined]);
  }
}

internal.addBinding("js_stream", () => ({ JSStream }));
internal.addBinding("stream_wrap", () => ({
  LibuvStreamWrap,
  ShutdownWrap,
  WriteWrap,
  kReadBytesOrError,
  kArrayBufferOffset,
  kBytesWritten,
  kLastWriteWasAsync,
  kLastWriteErr,
  streamBaseState,
}));
internal.addBinding("tcp_wrap", () => ({
  TCP,
  TCPConnectWrap,
  constants: tcpConstants,
}));
internal.addBinding("pipe_wrap", () => ({
  Pipe,
  PipeConnectWrap,
  constants: { SOCKET: 0, SERVER: 1, IPC: 2, UV_READABLE: 1, UV_WRITABLE: 2 },
}));
internal.addBinding("process_wrap", () => ({
  Process,
  getEnvPairs: envPairs,
  constants: {
    kProcessFlagDetached: 8,
    kProcessFlagWindowsHide: 16,
    kProcessFlagWindowsVerbatimArguments: 4,
  },
}));
internal.addBinding("signal_wrap", () => ({ Signal }));
internal.addBinding("spawn_sync", () => ({ spawn: spawnSync }));

exports.HandleWrap = HandleWrap;
exports.attempt = attempt;
exports.request = request;
exports.later = later;

class SendWrap extends Request {
  static provider = "UDPSENDWRAP";
}

// whether a datagram may go out at once, which a flag of node's tests forbids
let offers;

class UDP extends HandleWrap {
  constructor() {
    super("UDPWRAP");
    Object.defineProperties(this, {
      fd: { ...hidden(-1), enumerable: true },
      receiving: hidden(false),
      asked: hidden(false),
      peer: hidden(undefined),
      queued: hidden([0, 0]),
    });
  }
  open(fd) {
    if (receiving.has(fd)) return errnoOf("EEXIST");
    if (native.kindOf(fd) !== "UDP") return UV_EINVAL;
    return this.adopt(fd);
  }
  bind(address, port, flags = 0) {
    if (this.fd >= 0) return UV_EINVAL;
    const { answer, status } = attempt("bindDatagram", address, port >>> 0, flags);
    if (status === 0) this.fd = answer;
    return status;
  }
  adopt(fd) {
    this.fd = fd;
    return 0;
  }
  connect(address, port) {
    if (this.fd < 0) this.bind(address.includes(":") ? "::" : "0.0.0.0", 0);
    this.peer = [address, port];
    return 0;
  }
  disconnect() {
    if (this.peer === undefined) return errnoOf("ENOTCONN");
    this.peer = undefined;
    return 0;
  }
  send(req, list, count, ...rest) {
    const [port, address] = this.peer === undefined ? rest : [this.peer[1], this.peer[0]];
    const data = Buffer.concat(list.slice(0, count));
    if (this.fd < 0) {
      const status = this.bind(address.includes(":") ? "::" : "0.0.0.0", 0);
      if (status !== 0) return status;
    }
    offers ??= !internal.load("internal/options").getOptionValue("--test-udp-no-try-send");
    if (offers && this.queued[1] === 0) {
      const { status } = attempt("offerTo", address, port, this.fd, data);
      if (status === 0) return data.byteLength + 1;
      if (status !== UV_EAGAIN && status !== UV_ENOSYS) return status;
    }
    this.queued[0] += data.byteLength;
    this.queued[1]++;
    req.begin(this);
    request(
      req.frame,
      (status) => {
        this.queued[0] -= data.byteLength;
        this.queued[1]--;
        if (req.oncomplete === undefined) req.endAsync();
        else req.finish(status, data.byteLength);
      },
      "sendTo",
      address,
      port,
      this.fd,
      data,
    );
    return 0;
  }
  recvStart() {
    this.receiving = true;
    receiving.add(this.fd);
    this.occupy(true);
    this.receiveNext();
    return 0;
  }
  recvStop() {
    this.receiving = false;
    receiving.delete(this.fd);
    this.occupy(false);
    return 0;
  }
  receiveNext() {
    if (this.asked || this.fd < 0) return;
    this.asked = true;
    later(
      this.frame,
      (status, got) => {
        this.asked = false;
        if (this[kState].closed || !this.receiving) return;
        if (status !== 0) {
          makeCallback(this, this.onerror, [status, this, undefined]);
          return;
        }
        this.receiveNext();
        const [bytes, address, port] = got;
        const buffer = Buffer.from(bytes);
        if (
          this.peer !== undefined &&
          (address !== this.peer[0] || port !== this.peer[1])
        ) {
          return;
        }
        const from = {
          address,
          family: address.includes(":") ? "IPv6" : "IPv4",
          port,
          size: buffer.byteLength,
        };
        makeCallback(this, this.onmessage, [buffer.byteLength, this, buffer, from]);
      },
      "receiveFrom",
      this.fd,
    );
  }
  release() {
    receiving.delete(this.fd);
    if (this.fd >= 0) attempt("hangup", this.fd);
    this.fd = -1;
  }
  getsockname(out) {
    return named(this, false, out);
  }
  getpeername(out) {
    if (this.peer === undefined) return errnoOf("ENOTCONN");
    [out.address, out.port] = this.peer;
    out.family = out.address.includes(":") ? "IPv6" : "IPv4";
    return 0;
  }
  getSendQueueSize() {
    return this.queued[0];
  }
  getSendQueueCount() {
    return this.queued[1];
  }
  bufferSize(size, isReceive, context) {
    const { answer, status } =
      size === 0
        ? attempt("bufferSize", this.fd, isReceive ? 1 : 0)
        : configure(this, isReceive ? "receiveBuffer" : "sendBuffer", size);
    if (status === 0) return size === 0 ? answer : size;
    const [code, message] = internal.internalBinding("uv").getErrorMap().get(status);
    const syscall = `uv_${isReceive ? "recv" : "send"}_buffer_size`;
    Object.assign(context, { errno: status, code, message, syscall });
    return undefined;
  }
  setBroadcast(on) {
    return configure(this, "broadcast", on ? 1 : 0).status;
  }
  setTTL(hops) {
    return configure(this, "ttl", hops).status;
  }
  setMulticastTTL(hops) {
    return configure(this, "multicastTTL", hops).status;
  }
  setMulticastLoopback(on) {
    return configure(this, "multicastLoopback", on ? 1 : 0).status;
  }
  setMulticastInterface(address) {
    return configure(this, "multicastInterface", address).status;
  }
  addMembership(group, from) {
    return this.changeGroup("join", group, from);
  }
  dropMembership(group, from) {
    return this.changeGroup("leave", group, from);
  }
  addSourceSpecificMembership(source, group, from) {
    return this.changeGroup("join", group, from, source);
  }
  dropSourceSpecificMembership(source, group, from) {
    return this.changeGroup("leave", group, from, source);
  }
  changeGroup(what, group, from, source) {
    const status = this.fd < 0 ? this.bind(group.includes(":") ? "::" : "0.0.0.0", 0, 4) : 0;
    if (status !== 0) return status;
    return configure(this, what, group, from ?? "", source ?? "").status;
  }
}
// a handle for ipv6 has these put in place of the others
for (const name of ["bind", "connect", "send"]) {
  UDP.prototype[`${name}6`] = UDP.prototype[name];
}
// the descriptors that something is receiving from
const receiving = new Set();

internal.addBinding("udp_wrap", () => ({
  UDP,
  SendWrap,
  constants: udpConstants,
}));

// names

const DNS_ORDER_VERBATIM = 0;
const DNS_ORDER_IPV4_FIRST = 1;
const DNS_ORDER_IPV6_FIRST = 2;

class GetAddrInfoReqWrap extends Request {
  static provider = "GETADDRINFOREQWRAP";
}
class GetNameInfoReqWrap extends Request {
  static provider = "GETNAMEINFOREQWRAP";
}
class QueryReqWrap extends Request {
  static provider = "QUERYWRAP";
}

function getaddrinfo(req, hostname, family, _hints, order) {
  req.begin();
  request(
    req.frame,
    (status, found) => {
      if (status !== 0) {
        req.finish(status);
        return;
      }
      const isV6 = (address) => address.includes(":");
      const v4 = found.filter((address) => !isV6(address));
      const v6 = found.filter(isV6);
      if (order === DNS_ORDER_IPV4_FIRST) found = [...v4, ...v6];
      if (order === DNS_ORDER_IPV6_FIRST) found = [...v6, ...v4];
      req.finish(null, found);
    },
    "lookup",
    hostname,
    family,
  );
  return 0;
}

const services = new Map([
  [21, "ftp"], [22, "ssh"], [23, "telnet"], [25, "smtp"], [53, "domain"],
  [80, "http"], [110, "pop3"], [143, "imap2"], [443, "https"],
]);

function getnameinfo(req, address, port) {
  const service = services.get(port) ?? `${port}`;
  if (address === "127.0.0.1" || address === "::1") {
    requests++;
    req.begin();
    arrive(req.frame, () => {
      requests--;
      req.finish(null, "localhost", service);
    });
    return 0;
  }
  const found = {
    begin: () => req.begin(),
    get frame() {
      return req.frame;
    },
    finish(error, names) {
      const known = error === null ? names[0] : undefined;
      if (known === undefined) req.finish(errnoOf("EAI_NONAME"));
      else req.finish(null, known, service);
    },
  };
  return new ChannelWrap(-1, 2, 0).getHostByAddr(found, address);
}

const dnsCodes = new Map([
  [1, "EFORMERR"], [2, "ESERVFAIL"], [3, "ENOTFOUND"], [4, "ENOTIMP"], [5, "EREFUSED"],
]);
const PENDING = -1000;

// one question on its way to an answer: each server in turn, as many times as
// the resolver has tries
class Query {
  constructor(channel, req, name, type, done) {
    Object.assign(this, { channel, req, name, type, done });
    this.tries = 0;
    this.error = "ECONNREFUSED";
    this.fd = -1;
    this.timer = undefined;
    channel.queries.add(this);
    req.begin();
  }
  finish(error, records) {
    this.stop();
    this.channel.queries.delete(this);
    requests++;
    arrive(this.req.frame, () => {
      requests--;
      this.done(error, records);
    });
  }
  stop() {
    timers().clearTimeout(this.timer);
    if (this.fd >= 0) attempt("hangup", this.fd);
    this.fd = -1;
  }
  next() {
    this.stop();
    const { channel } = this;
    const servers = channel.getServers();
    if (this.tries >= servers.length * channel.tries) {
      this.finish(this.error);
      return;
    }
    const [address, port] = servers[this.tries % servers.length];
    const round = Math.floor(this.tries / servers.length);
    this.tries++;
    const wait = channel.timeout * 2 ** round;
    this.ask(address, port, channel.maxTimeout > 0 ? Math.min(wait, channel.maxTimeout) : wait);
  }
  ask(address, port, wait) {
    const id = Buffer.from(native.random(2)).readUInt16BE(0);
    const packet = packets().question(id, this.name, this.type);
    if (packet === undefined) {
      this.finish("EBADNAME");
      return;
    }
    const from = this.channel.from[address.includes(":") ? 1 : 0];
    const bound = attempt("bindDatagram", from, 0, 0);
    if (bound.status === 0) {
      this.fd = bound.answer;
      // so that we hear of a server that isn't there
      attempt("connect", address, port, this.fd, 1000);
      if (attempt("offer", this.fd, packet).status === 0) {
        this.timer = timers().setTimeout(() => {
          this.error = "ETIMEOUT";
          this.next();
        }, wait);
        this.hear(this.fd, id, () => this.askAtLength(address, port, packet, id, wait));
        return;
      }
    }
    this.error = "ECONNREFUSED";
    arrive(this.req.frame, () => this.channel.queries.has(this) && this.next());
  }
  hear(fd, id, atLength) {
    later(
      this.req.frame,
      (status, got) => {
        if (this.fd !== fd) return;
        if (status !== 0) {
          this.error = "ECONNREFUSED";
          this.next();
          return;
        }
        const answer = packets().answer(Buffer.from(got[0]));
        if (answer !== undefined && (answer.id !== id || !answer.isAnswer)) {
          this.hear(fd, id, atLength);
        } else if (answer?.cutShort) {
          atLength();
        } else {
          this.take(answer);
        }
      },
      "receiveFrom",
      fd,
    );
  }
  take(answer) {
    if (answer === undefined) {
      this.finish("EBADRESP");
    } else if (answer.code === 0) {
      this.finish(undefined, answer.records);
    } else {
      this.error = dnsCodes.get(answer.code) ?? "EBADRESP";
      if (answer.code === 2 || answer.code >= 4) this.next();
      else this.finish(this.error);
    }
  }
  // over a connection, where each packet has its length in front
  askAtLength(address, port, packet, id, wait) {
    this.stop();
    const socket = require("node:net").connect({ host: address, port, timeout: wait });
    let bytes = Buffer.alloc(0);
    const end = (then) => {
      if (socket.destroyed) return;
      socket.destroy();
      if (this.channel.queries.has(this)) then();
    };
    const fail = (error) => () => {
      this.error = error;
      this.next();
    };
    socket.on("error", () => end(fail("ECONNREFUSED")));
    socket.on("timeout", () => end(fail("ETIMEOUT")));
    socket.on("end", () => end(fail("EBADRESP")));
    socket.on("data", (more) => {
      bytes = Buffer.concat([bytes, more]);
      if (bytes.length < 2 || bytes.length < 2 + bytes.readUInt16BE(0)) return;
      const answer = packets().answer(bytes.subarray(2, 2 + bytes.readUInt16BE(0)));
      end(() => this.take(answer?.id === id ? answer : undefined));
    });
    socket.write(Buffer.concat([Buffer.from([packet.length >> 8, packet.length & 255]), packet]));
  }
}
const packets = () => require("spark:dns_packets");
const timers = () => require("node:timers");

class ChannelWrap extends AsyncWrap {
  constructor(timeout, tries, maxTimeout) {
    super("DNSCHANNEL");
    Object.defineProperties(this, {
      servers: hidden(undefined),
      queries: hidden(new Set()),
      timeout: hidden(timeout < 0 ? 2000 : timeout),
      tries: hidden(tries),
      maxTimeout: hidden(maxTimeout),
      from: hidden(["0.0.0.0", "::"]),
    });
  }
  getServers() {
    if (this.servers === undefined) {
      const { isIP } = require("node:net");
      const known = native.nameServers().map((server) => {
        const [, inside, port] = /^\[(.*)\]:(\d+)$/.exec(server) ?? /^([^:]*):(\d+)$/.exec(server) ?? [];
        return inside === undefined ? [server, 53] : [inside, Number(port)];
      });
      this.servers = known.filter(([address]) => isIP(address) !== 0);
      if (this.servers.length === 0) this.servers = [["127.0.0.1", 53]];
    }
    return this.servers;
  }
  setServers(servers) {
    if (this.queries.size > 0) return PENDING;
    this.servers = servers.map(([_family, address, port]) => [address, port]);
    return 0;
  }
  setLocalAddress(first, second) {
    const { isIP } = require("node:net");
    const { codes } = require("spark:errors");
    const from = ["0.0.0.0", "::"];
    const seen = [];
    for (const address of [first, second]) {
      if (address === undefined) continue;
      const family = isIP(address);
      if (family === 0) throw new Error("Invalid IP address.");
      if (seen.includes(family)) {
        throw new codes.ERR_INVALID_ARG_VALUE(
          "localAddress", address, `can't be a second IPv${family} address`,
        );
      }
      seen.push(family);
      from[family === 4 ? 0 : 1] = address;
    }
    this.from = from;
  }
  cancel() {
    for (const query of [...this.queries]) query.finish("ECANCELLED");
  }
  // rfc 7686 keeps these names away from name servers
  look(req, name, type, done) {
    const query = new Query(this, req, name, type, done);
    if (/\.onion\.?$/i.test(name)) query.finish("ENOTFOUND");
    else query.next();
    return 0;
  }
  getHostByAddr(req, address) {
    const { isIP } = require("node:net");
    const family = isIP(address);
    if (family === 0) return UV_EINVAL;
    const name =
      family === 4
        ? `${address.split(".").reverse().join(".")}.in-addr.arpa`
        : `${[...convertIpv6StringToBuffer(address).toString("hex")].reverse().join(".")}.ip6.arpa`;
    return this.queryPtr(req, name);
  }
  queryAny(req, name) {
    // the kinds in the order node lists them
    const kinds = ["A", "CNAME", "AAAA", "MX", "NS", "TXT", "SRV", "PTR", "NAPTR", "SOA", "CAA", "TLSA"];
    const shown = ({ type, ttl, data }) =>
      type === "A" || type === "AAAA" ? { ...data, ttl, type } : { ...data, type };
    return this.look(req, name, "ANY", (error, records) => {
      const found = kinds.flatMap((kind) =>
        (records ?? []).filter(({ type }) => type === kind).map(shown),
      );
      if (error !== undefined || found.length === 0) req.finish(error ?? "ENODATA");
      else req.finish(null, found);
    });
  }
}
const ownValue = (data) => data;
const shownAs = {
  A: (data) => data.address,
  Aaaa: (data) => data.address,
  Caa: ownValue,
  Cname: (data) => data.value,
  Mx: ownValue,
  Ns: (data) => data.value,
  Txt: (data) => data.entries,
  Tlsa: ownValue,
  Srv: ownValue,
  Ptr: (data) => data.value,
  Naptr: ownValue,
  Soa: ownValue,
};
for (const [kind, show] of Object.entries(shownAs)) {
  const wanted = kind.toUpperCase();
  ChannelWrap.prototype[`query${kind}`] = function (req, name) {
    return this.look(req, name, wanted, (error, records) => {
      const found = (records ?? []).filter(({ type }) => type === wanted);
      if (error !== undefined || found.length === 0) {
        req.finish(error ?? "ENODATA");
        return;
      }
      const shown = found.map(({ data }) => show(data));
      const ttls = found.map(({ ttl }) => ttl);
      req.finish(null, kind === "Soa" ? shown[0] : shown, ttls);
    });
  };
}

const canonicalizeIP = (address) => {
  const { isIP, SocketAddress } = require("node:net");
  const family = isIP(address);
  if (family === 0) return undefined;
  return new SocketAddress({ address, family: `ipv${family}` }).address;
};

function convertIpv6StringToBuffer(address) {
  const canonical = canonicalizeIP(address);
  if (canonical === undefined || !canonical.includes(":")) return undefined;
  const [before, after] = canonical.split("::");
  const words = (text) =>
    text === undefined || text === ""
      ? []
      : text.split(":").flatMap((word) => {
          if (!word.includes(".")) return [Number.parseInt(word, 16)];
          const [a, b, c, d] = word.split(".").map(Number);
          return [(a << 8) | b, (c << 8) | d];
        });
  const head = words(before);
  const tail = words(after);
  const all = [...head, ...new Array(8 - head.length - tail.length).fill(0), ...tail];
  return Buffer.from(all.flatMap((word) => [word >> 8, word & 255]));
}

internal.addBinding("cares_wrap", () => ({
  getaddrinfo,
  getnameinfo,
  canonicalizeIP,
  convertIpv6StringToBuffer,
  strerror: (code) => dnsErrors.get(code) ?? code,
  ChannelWrap,
  GetAddrInfoReqWrap,
  GetNameInfoReqWrap,
  QueryReqWrap,
  AI_ADDRCONFIG: 32,
  AI_ALL: 16,
  AI_V4MAPPED: 8,
  DNS_ORDER_VERBATIM,
  DNS_ORDER_IPV4_FIRST,
  DNS_ORDER_IPV6_FIRST,
}));
const dnsErrors = new Map([
  ["ECONNREFUSED", "Could not contact DNS servers"],
  [PENDING, "There are pending queries."],
]);

const isTTY = (fd) => native.kindOf(fd) === "TTY";
class TTY extends LibuvStreamWrap {
  constructor(fd, context) {
    super("TTYWRAP");
    if (isTTY(fd)) {
      this.adopt(fd);
      return;
    }
    context.errno = UV_EINVAL;
    context.code = "EINVAL";
    context.message = "invalid argument";
    context.syscall = "uv_tty_init";
  }
  getWindowSize(size) {
    const { answer, status } = attempt("windowSize", this.fd);
    if (status === 0) [size[0], size[1]] = answer;
    return status;
  }
  setRawMode(mode) {
    return attempt("setRawMode", this.fd, mode === 0 ? 0 : 1).status;
  }
}
internal.addBinding("tty_wrap", () => ({
  TTY,
  isTTY,
  UV_TTY_MODE_NORMAL: 0,
  UV_TTY_MODE_RAW: 1,
  UV_TTY_MODE_IO: 2,
  UV_TTY_MODE_RAW_VT: 3,
}));

// loaded only for a channel opened with `serialization: "advanced"`
internal.addBinding("ipc_serdes", () => loop.modules.load("spark:serdes"));
