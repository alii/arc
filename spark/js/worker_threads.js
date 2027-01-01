"use strict";

// node's lib/worker_threads.js. Its workers, ports and channels are node's own
// lib/internal/worker.js and the files next to it, over what's below.
//
// A port and its other end start out as two queues in this thread. Once one of
// them leaves for another thread, the host carries what goes between them

const loop = require("spark:loop");
const internal = require("spark:internal");
const { transferable, whenDone } = internal;
const { clone, movers } = require("spark:structured_clone");
const { pack, unpack } = require("spark:serdes");
const { Buffer } = require("node:buffer");
const { DOMException, QuotaExceededError } = require("spark:domexception");
const { codes } = internal.load("internal/errors");
const {
  oninit,
  handle_onclose: onclose,
  no_message_symbol: nothing,
} = internal.internalBinding("symbols");

transferable.handOver = native.handOver;
transferable.takeOver = native.takeOver;

const kHybridDispatch = Symbol.for("nodejs.internal.kHybridDispatch");
const kCurrentlyReceivingPorts = Symbol.for(
  "nodejs.internal.kCurrentlyReceivingPorts",
);

const { thread } = loop;
const making = Symbol("making");
// every port that isn't closed, oldest first
const open = new Set();
// the ports whose messages are next, and how many the first of them got. After
// enough of them it's the others' turn
let round = [];
let got = 0;
const closing = [];
// the open ports of each broadcast channel, by its name
const broadcasts = new Map();

function notConstructed() {
  const error = new TypeError("Constructor cannot be called");
  error.code = "ERR_CONSTRUCT_CALL_INVALID";
  return error;
}

// what was posted to a port and not read yet. It outlives its port when the port
// moves
class Queue {
  messages = [];
  others = new Set();
  name = undefined;
  // the other end is closed
  ended = false;
  // from here on this is for a port of the host's: its number, how many messages
  // are known to be there, and whether we asked to hear of the next one
  remote = undefined;
  known = 0;
  asked = false;

  static at(remote) {
    const queue = new Queue();
    queue.remote = remote;
    queue.ask();
    return queue;
  }

  ask() {
    if (this.asked || this.ended || this.remote === undefined) return;
    this.asked = true;
    const { remote } = this;
    whenDone(
      native.awaitParcel(remote),
      (known) => {
        this.asked = false;
        if (this.remote !== remote) return;
        this.known = known;
        if (known === 0) this.ended = true;
      },
      // another thread has it now
      () => {},
    );
  }

  // the next message as the host has it
  parcel() {
    if (this.remote === undefined) return undefined;
    let parcel;
    try {
      parcel = native.takeParcel(this.remote);
    } catch (code) {
      if (typeof code !== "string") throw code;
      if (code === "EPIPE") this.ended = true;
      this.known = 0;
    }
    if (this.known > 0) this.known--;
    if (this.known === 0) this.ask();
    return parcel;
  }

  next() {
    const message = this.messages.shift();
    if (message !== undefined) return message;
    const parcel = this.parcel();
    return parcel === undefined ? undefined : opened(parcel);
  }

  get isEmpty() {
    return this.messages.length === 0 && this.known === 0;
  }
}

function opened([data, numbers, memory]) {
  const ports = numbers.map((number) => new MessagePort(making, Queue.at(number)));
  try {
    return { value: unpack({ data, ports, memory }), ports };
  } catch (error) {
    return { value: error, ports: [], failed: true };
  }
}

function post(remote, message, items, letsGo) {
  const { data, ports, memory } = pack(message, items, letsGo);
  native.post(remote, data, ...ports.map(leave), ...memory);
}

// gives a queue that's in this thread a port of the host's to read from, and the
// one at its other end too
function handOver(queue) {
  const [mine, theirs] = native.makePorts();
  const [other] = queue.others;
  for (const { value, ports } of queue.messages) post(theirs, value, ports, true);
  queue.messages = [];
  queue.remote = mine;
  queue.others.clear();
  if (other === undefined) {
    native.closePort(theirs);
    return;
  }
  for (const { value, ports } of other.messages) post(mine, value, ports, true);
  other.messages = [];
  other.remote = theirs;
  other.others.clear();
  other.ask();
}

class MessagePort {
  #queue;
  #refed = true;
  #started = false;
  #ending = false;

  constructor(key, queue) {
    if (key !== making) throw notConstructed();
    this.#queue = queue;
    queue.port = this;
    open.add(this);
    this[oninit]?.();
  }

  postMessage(message, options) {
    if (arguments.length === 0) {
      throw new codes.ERR_MISSING_ARGS("message");
    }
    const items = transferList(options);
    if (items.includes(this)) {
      throw new DOMException("Transfer list contains source port", "DataCloneError");
    }
    const queue = this.#queue;
    if (queue === undefined) {
      clone(message, items);
      return undefined;
    }
    if (queue.remote !== undefined) {
      post(queue.remote, message, items);
      return true;
    }
    const lost = [...queue.others].some((other) => items.includes(other.port));
    const made = [];
    if (queue.name === undefined || queue.others.size === 0) {
      made.push(clone(message, items));
    } else {
      for (const _ of queue.others) made.push(clone(message, items));
    }
    if (lost) {
      internal
        .process()
        .emitWarning(
          "The target port was posted to itself, and the communication channel was lost",
        );
      this.close();
      return true;
    }
    let i = 0;
    for (const other of queue.others) other.messages.push(made[i++]);
    const abroad = links.get(queue.name);
    if (abroad !== undefined) post(abroad.remote, message, items);
    return true;
  }

  start() {
    if (this.#queue !== undefined) this.#started = true;
  }

  close() {
    const queue = this.#queue;
    if (queue === undefined) return;
    // what came before this is still delivered
    if (this === receiving && !queue.isEmpty) {
      this.#ending = true;
      return;
    }
    MessagePort.#leave(this, queue);
    if (queue.remote !== undefined) native.closePort(queue.remote);
    for (const other of queue.others) {
      other.others.delete(queue);
      if (queue.name === undefined) other.ended = true;
    }
    queue.others.clear();
  }

  ref() {
    if (this.#queue !== undefined) this.#refed = true;
  }

  unref() {
    if (this.#queue !== undefined) this.#refed = false;
  }

  hasRef() {
    return this.#queue === undefined ? undefined : this.#refed;
  }

  static #leave(port, queue) {
    port.#queue = undefined;
    open.delete(port);
    closing.push(port);
    if (queue.name === undefined) return;
    const group = broadcasts.get(queue.name);
    group.delete(queue);
    if (group.size > 0) return;
    broadcasts.delete(queue.name);
    const abroad = links.get(queue.name);
    if (abroad === undefined) return;
    links.delete(queue.name);
    native.closePort(abroad.remote);
  }

  static is(value) {
    return typeof value === "object" && value !== null && #queue in value;
  }

  static stop(port) {
    port.#started = false;
  }

  static isClosed(port) {
    return port.#queue === undefined;
  }

  static holdsLoop(port) {
    return port.#queue !== undefined && port.#refed;
  }

  static isReady(port) {
    const queue = port.#queue;
    if (queue === undefined) return false;
    return (port.#started && !queue.isEmpty) || queue.ended;
  }

  static take(port) {
    const message = port.#queue?.next();
    if (message === undefined) return nothing;
    if (message.failed) throw message.value;
    return message.value;
  }

  // the port that carries on with this one's queue
  static move(port) {
    const queue = port.#queue;
    MessagePort.#leave(port, queue);
    return new MessagePort(making, queue);
  }

  // what the host calls the port, for the thread that gets it
  static leave(port) {
    const queue = port.#queue;
    if (queue.remote === undefined) handOver(queue);
    MessagePort.#leave(port, queue);
    const { remote } = queue;
    queue.remote = undefined;
    return remote;
  }

  static receive(port) {
    const queue = port.#queue;
    if (queue === undefined) return false;
    const message = queue.next();
    if (message === undefined) {
      if (queue.ended) port.close();
      return false;
    }
    const type = message.failed ? "messageerror" : "message";
    receiving = port;
    try {
      deliver(port, message.value, message.ports, type);
    } finally {
      receiving = undefined;
      if (port.#ending && queue.isEmpty) port.close();
    }
    return true;
  }
}
let receiving;

const { is: isPort, stop, take, receive, isReady, isClosed, holdsLoop, move, leave } =
  MessagePort;
for (const name of Object.getOwnPropertyNames(MessagePort)) {
  if (typeof MessagePort[name] === "function") delete MessagePort[name];
}

function deliver(port, data, ports, type) {
  const abroad = fronts.get(port);
  if (abroad !== undefined) return deliverAbroad(abroad, data, ports, type);
  if (typeof port[kHybridDispatch] === "function") {
    port[kCurrentlyReceivingPorts] = ports;
    port[kHybridDispatch](data, type, undefined);
    return;
  }
  if (typeof port.onmessage === "function") {
    port.onmessage({ data, target: port, type, ports });
  }
}

const isObject = (value) =>
  (typeof value === "object" && value !== null) || typeof value === "function";

function transferList(options) {
  if (options === undefined || options === null) return [];
  if (!isObject(options)) {
    throw invalid("Optional transferList argument must be an iterable");
  }
  const items = listed(options);
  if (items !== undefined) return items;
  const { transfer } = options;
  if (transfer === undefined) return [];
  const list = isObject(transfer) ? listed(transfer) : undefined;
  if (list === undefined) {
    throw invalid("Optional options.transfer argument must be an iterable");
  }
  return list;
}

// undefined for what can't be iterated
function listed(value) {
  const start = value[Symbol.iterator];
  if (typeof start !== "function") return undefined;
  const iterator = Reflect.apply(start, value, []);
  if (!isObject(iterator)) return undefined;
  const { next } = iterator;
  if (typeof next !== "function") return undefined;
  const items = [];
  for (;;) {
    const result = Reflect.apply(next, iterator, []);
    if (!isObject(result)) return undefined;
    if (result.done) return items;
    items.push(result.value);
  }
}

function invalid(message) {
  const error = new TypeError(message);
  error.code = "ERR_INVALID_ARG_TYPE";
  return error;
}

movers.push({
  is: isPort,
  move,
  name: "MessagePort",
  check: (port) =>
    isClosed(port) ? "MessagePort in transfer list is already detached" : undefined,
});

class MessageChannel {
  constructor() {
    const first = new Queue();
    const second = new Queue();
    first.others.add(second);
    second.others.add(first);
    this.port1 = new MessagePort(making, first);
    this.port2 = new MessagePort(making, second);
  }
}

function broadcastChannel(name) {
  const queue = new Queue();
  queue.name = name;
  let group = broadcasts.get(name);
  if (group === undefined) broadcasts.set(name, (group = new Set()));
  for (const other of group) {
    other.others.add(queue);
    queue.others.add(other);
  }
  group.add(queue);
  if (hasThreads) link(name);
  return new MessagePort(making, queue);
}

// what goes between a broadcast channel's ports here and those in other threads,
// by the channel's name
const links = new Map();
let hasThreads = thread.id !== 0;

function link(name) {
  if (!links.has(name)) links.set(name, Queue.at(native.joinPorts(name)));
}

// gives each port here the next message that came from another thread
function relay(name, abroad) {
  const parcel = abroad.parcel();
  if (parcel === undefined) return;
  for (const queue of broadcasts.get(name)) queue.messages.push(opened(parcel));
}

// node's are functions, which say so themselves when they're called without new
const PublicPort = new Proxy(MessagePort, {
  apply() {
    throw notConstructed();
  },
});
MessagePort.prototype.constructor = PublicPort;
const PublicChannel = new Proxy(MessageChannel, {
  apply() {
    const error = new TypeError("Class constructor MessageChannel cannot be invoked without `new`");
    error.code = "ERR_CONSTRUCT_CALL_REQUIRED";
    throw error;
  },
});
MessageChannel.prototype.constructor = PublicChannel;

// A port that moved to another vm context gets functions of that context, and so
// does all that comes to it. This runs there
const contextSource = `(call) => {
  class DOMException extends Error {
    constructor({ message, name, code }) {
      super(message);
      Object.defineProperties(this, { name: { value: name }, code: { value: code } });
    }
  }
  class MessagePort {
    constructor() {
      throw new TypeError("Illegal constructor");
    }
  }
  const calling = (name) => ({
    [name](...args) {
      const { value, error } = call(this, name, args);
      if (error !== undefined) throw new DOMException(error);
      return value;
    },
  })[name];
  for (const name of ["postMessage", "start", "close", "ref", "unref", "hasRef"]) {
    Object.defineProperty(MessagePort.prototype, name, {
      value: calling(name), writable: true, enumerable: true, configurable: true,
    });
  }
  class MessageEvent {
    constructor(target, type, data, ports) {
      this.data = data;
      this.target = target;
      this.type = type;
      this.ports = ports;
    }
  }
  return {
    make: () => Object.create(MessagePort.prototype),
    emit(port, type, data, ports) {
      const take = port["on" + type];
      if (typeof take === "function") {
        take.call(port, new MessageEvent(port, type, data, [...ports]));
      }
    },
    Error,
  };
}`;
const contexts = new WeakMap();
// the port of ours that each of those stands for, and the other way around
const behind = new WeakMap();
const fronts = new WeakMap();
const builtins = [
  "Object", "Array", "Map", "Set", "Date", "RegExp", "Boolean", "Number", "String", "BigInt",
  "ArrayBuffer", "SharedArrayBuffer", "DataView", "Int8Array", "Uint8Array",
  "Uint8ClampedArray", "Int16Array", "Uint16Array", "Int32Array", "Uint32Array",
  "Float32Array", "Float64Array", "BigInt64Array", "BigUint64Array", "Error", "EvalError",
  "RangeError", "ReferenceError", "SyntaxError", "TypeError", "URIError",
];

function inContext(context) {
  let made = contexts.get(context);
  if (made !== undefined) return made;
  const vm = loop.modules.load("node:vm");
  made = vm.runInContext(contextSource, context)((front, name, args) => {
    try {
      return { value: behind.get(front)[name](...args) };
    } catch (error) {
      return { error };
    }
  });
  const theirs = vm.runInContext(`[${builtins.join()}].map((Kind) => Kind.prototype)`, context);
  made.prototypes = new Map(
    builtins.map((name, i) => [globalThis[name].prototype, theirs[i]]),
  );
  contexts.set(context, made);
  return made;
}

function frontOf(port, made) {
  const front = made.make();
  behind.set(front, port);
  fronts.set(port, { front, made });
  return front;
}

// turns a message into the other context's. Node's own objects can't go there
function rehomed(value, made, seen) {
  if (!isObject(value)) return value;
  if (seen.has(value)) return seen.get(value);
  if (isPort(value)) {
    const front = frontOf(value, made);
    seen.set(value, front);
    return front;
  }
  const prototype = made.prototypes.get(Object.getPrototypeOf(value));
  if (prototype === undefined) {
    value.close?.();
    const error = new made.Error("A message object could not be deserialized successfully in the target vm.Context");
    error.code = "ERR_MESSAGE_TARGET_CONTEXT_UNAVAILABLE";
    throw error;
  }
  seen.set(value, value);
  const again = (inner) => rehomed(inner, made, seen);
  if (value instanceof Map) {
    const entries = [...value].map(([key, item]) => [again(key), again(item)]);
    value.clear();
    for (const [key, item] of entries) value.set(key, item);
  } else if (value instanceof Set) {
    const items = [...value].map(again);
    value.clear();
    for (const item of items) value.add(item);
  } else if (ArrayBuffer.isView(value)) {
    again(value.buffer);
  } else {
    for (const key of Object.keys(value)) value[key] = again(value[key]);
  }
  Object.setPrototypeOf(value, prototype);
  return value;
}

function deliverAbroad({ front, made }, data, ports, type) {
  const seen = new Map();
  try {
    data = rehomed(data, made, seen);
  } catch (error) {
    type = "messageerror";
    data = error;
  }
  made.emit(front, type, data, ports.map((port) => seen.get(port)).filter(Boolean));
}

internal.addBinding("messaging", () => ({
  DOMException,
  QuotaExceededError,
  MessagePort: PublicPort,
  MessageChannel: PublicChannel,
  broadcastChannel,
  checkMessagePort: isPort,
  drainMessagePort(port) {
    if (isPort(port)) while (receive(port));
  },
  moveMessagePortToContext(port, context) {
    if (!isPort(port)) {
      throw invalid('The "port" argument must be a MessagePort instance');
    }
    if (isClosed(port)) {
      const error = new Error("Cannot send data on closed MessagePort");
      error.code = "ERR_CLOSED_MESSAGE_PORT";
      throw error;
    }
    if (!isObject(context) || !loop.modules.load("node:vm").isContext(context)) {
      throw invalid("Invalid context argument");
    }
    return frontOf(move(port), inContext(context));
  },
  receiveMessageOnPort(port) {
    if (!isPort(port)) {
      throw invalid('The "port" argument must be a MessagePort instance');
    }
    return take(port);
  },
  setDeserializerCreateObjectFunction() {},
  stopMessagePort(port) {
    if (isPort(port)) stop(port);
  },
  structuredClone: transferable.structuredClone,
}));

// the order of node's enum for these
const limitNames = [
  "kMaxYoungGenerationSizeMb", "kMaxOldGenerationSizeMb", "kCodeRangeSizeMb", "kStackSizeMb",
];
const usualLimits = [48, 2096, 0, 4];

// the workers that run, and what to do for the ones that are over
const running = new Set();
const over = [];

class WorkerHandle {
  #limits;
  #refed = true;
  #ran = 0;
  tracksFiles;

  constructor(url, env, execArgv, limits, trackUnmanagedFds, isInternal, name) {
    const { env: ours } = internal.process();
    const end = execArgv?.indexOf("--") ?? -1;
    if (end !== -1) execArgv = execArgv.slice(0, end);
    const options = execArgv ?? internal.process().execArgv;
    const problem = execArgv && internal.refusedOptions(execArgv);
    if (problem?.length > 0) {
      this.invalidExecArgv = problem;
      return;
    }
    const wrong = env && internal.refusedOptions(internal.optionsOf(env.NODE_OPTIONS), true);
    if (wrong?.length > 0) {
      this.invalidNodeOptions = wrong;
      return;
    }
    this.tracksFiles = trackUnmanagedFds;
    this.#limits = limits.map((limit, i) => (limit > 0 ? limit : usualLimits[i]));
    const [young, old] = limits;
    const [id, port] = native.startThread(
      name,
      Object.entries(env ?? ours).map(([name, value]) => `${name}=${value}\0`).join(""),
      options.map((option) => `${option}\0`).join(""),
      old > 0 ? Math.ceil(old + Math.max(young, 0)) : 0,
      trackUnmanagedFds ? 0 : 1,
    );
    this.threadId = id;
    this.threadName = name;
    this.messagePort = new MessagePort(making, Queue.at(port));
    hasThreads = true;
    for (const name of broadcasts.keys()) link(name);
  }

  // the host starts it once it has something to read
  startThread() {
    running.add(this);
    whenDone(native.waitForThread(this.threadId), ([code, outOfMemory]) => {
      over.push(() => {
        running.delete(this);
        if (outOfMemory) {
          this.onexit(code, "ERR_WORKER_OUT_OF_MEMORY", "JS heap out of memory");
        } else {
          this.onexit(code);
        }
      });
    });
  }

  stopThread() {
    native.stopThread(this.threadId);
  }

  ref() {
    this.#refed = true;
  }

  unref() {
    this.#refed = false;
  }

  hasRef() {
    return this.#refed;
  }

  // asks the host what the thread uses, if it still runs, and gives node the
  // object that it waits for the answer on
  #use(answered) {
    let use;
    try {
      use = native.useOfThread(this.threadId);
    } catch (code) {
      if (typeof code !== "string") throw code;
      return undefined;
    }
    const taker = {};
    over.push(() => taker.ondone(...answered(use)));
    return taker;
  }

  cpuUsage() {
    return this.#use(([user]) => {
      // it's told from a share of the program's, which can shrink
      this.#ran = Math.max(this.#ran, user);
      return [null, { user: this.#ran, system: 0 }];
    });
  }

  getHeapStatistics() {
    return this.#use(([, bytes]) => [
      {
        total_heap_size: bytes,
        total_heap_size_executable: 0,
        total_physical_size: bytes,
        total_available_size: 0,
        used_heap_size: bytes,
        heap_size_limit: 0,
        malloced_memory: 0,
        peak_malloced_memory: 0,
        does_zap_garbage: false,
        number_of_native_contexts: 1,
        number_of_detached_contexts: 0,
        total_global_handles_size: 0,
        used_global_handles_size: 0,
        external_memory: 0,
        total_allocated_bytes: bytes,
      },
    ]);
  }

  getResourceLimits() {
    return this.#limits;
  }

  loopStartTime() {
    return -1;
  }

  loopIdleTime() {
    return 0;
  }
}

loop.addSource({
  step() {
    if (closing.length > 0) {
      closing.shift()[onclose]?.();
      return true;
    }
    if (round.length === 0) round = [...open].filter(isReady);
    while (round.length > 0) {
      const [port] = round;
      if (isReady(port) && got < 1000) {
        got++;
        receive(port);
        return true;
      }
      round.shift();
      got = 0;
    }
    for (const [name, abroad] of links) {
      if (!abroad.isEmpty) {
        relay(name, abroad);
        return true;
      }
    }
    if (over.length > 0) {
      over.shift()();
      return true;
    }
    return false;
  },
  wait() {
    if (closing.length > 0 || over.length > 0) return 0;
    for (const port of open) if (isReady(port)) return 0;
    for (const abroad of links.values()) if (!abroad.isEmpty) return 0;
    return -1;
  },
  alive() {
    if (closing.length > 0 || over.length > 0) return true;
    for (const port of open) if (holdsLoop(port)) return true;
    for (const worker of running) if (worker.hasRef()) return true;
    return false;
  },
  resources: () => [
    ...[...open].filter(holdsLoop).map(() => "MessagePort"),
    ...[...running].filter((worker) => worker.hasRef()).map(() => "Worker"),
  ],
});

let envPort;
const threadLimits = new Float64Array(usualLimits);

internal.addBinding("worker", () => ({
  isMainThread: thread.id === 0,
  isInternalThread: false,
  ownsProcessState: thread.id === 0,
  threadId: thread.id,
  threadName: thread.name,
  resourceLimits: threadLimits,
  Worker: WorkerHandle,
  ...Object.fromEntries(limitNames.map((name, i) => [name, i])),
  kTotalResourceLimitCount: limitNames.length,
  getEnvMessagePort() {
    if (thread.port === -1) return undefined;
    return (envPort ??= new MessagePort(making, Queue.at(thread.port)));
  },
}));

// where the program is, after a count of its moves: the length and then the bytes
const folderSize = 4096 + 8;

function writeFolder(shared) {
  const folder = Buffer.from(internal.process().cwd()).subarray(0, folderSize - 8);
  Buffer.from(shared.buffer, 8).set(folder);
  Atomics.store(shared, 1, folder.length);
}

function readFolder(shared) {
  return Buffer.from(Buffer.from(shared.buffer, 8, Atomics.load(shared, 1))).toString();
}

const load = internal.port(require, {
  "internal/worker/io": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      Array,
      FunctionPrototypeBind,
      FunctionPrototypeCall,
      ObjectAssign,
      ObjectCreate,
      ObjectDefineProperties,
      ObjectDefineProperty,
      ObjectGetOwnPropertyDescriptors,
      ObjectGetPrototypeOf,
      ObjectSetPrototypeOf,
      ObjectValues,
      ReflectApply,
      Symbol,
      SymbolFor,
      SymbolToStringTag,
    } = primordials;

    const {
      assignFunctionName,
      kEnumerableProperty,
      setOwnProperty,
    } = require('internal/util');

    const {
      handle_onclose: handleOnCloseSymbol,
      oninit: onInitSymbol,
      no_message_symbol: noMessageSymbol,
    } = internalBinding('symbols');
    const {
      privateSymbols: {
        transfer_mode_private_symbol,
      },
      constants: {
        kCloneable,
      },
    } = internalBinding('util');
    const {
      MessagePort,
      MessageChannel,
      broadcastChannel,
      drainMessagePort,
      moveMessagePortToContext,
      receiveMessageOnPort: receiveMessageOnPort_,
      stopMessagePort,
      DOMException,
    } = internalBinding('messaging');
    const {
      getEnvMessagePort,
    } = internalBinding('worker');

    const { Readable, Writable } = require('stream');
    const {
      Event,
      EventTarget,
      NodeEventTarget,
      defineEventHandler,
      initNodeEventTarget,
      kCreateEvent,
      kNewListener,
      kRemoveListener,
    } = require('internal/event_target');
    const { inspect } = require('internal/util/inspect');
    const {
      codes: {
        ERR_INVALID_THIS,
        ERR_MISSING_ARGS,
      },
    } = require('internal/errors');

    const kHandle = Symbol('kHandle');
    const kIncrementsPortRef = Symbol('kIncrementsPortRef');
    const kName = Symbol('kName');
    const kOnMessage = Symbol('kOnMessage');
    const kOnMessageError = Symbol('kOnMessageError');
    const kPort = Symbol('kPort');
    const kWaitingStreams = Symbol('kWaitingStreams');
    const kWritableCallback = Symbol('kWritableCallback');
    const kStartedReading = Symbol('kStartedReading');
    const kStdioWantsMoreDataCallback = Symbol('kStdioWantsMoreDataCallback');
    const kCurrentlyReceivingPorts =
      SymbolFor('nodejs.internal.kCurrentlyReceivingPorts');
    const kType = Symbol('kType');

    const messageTypes = {
      UP_AND_RUNNING: 'upAndRunning',
      COULD_NOT_SERIALIZE_ERROR: 'couldNotSerializeError',
      ERROR_MESSAGE: 'errorMessage',
      STDIO_PAYLOAD: 'stdioPayload',
      STDIO_WANTS_MORE_DATA: 'stdioWantsMoreData',
      LOAD_SCRIPT: 'loadScript',
    };

    let fastCreateMessageEvent;
    function lazyMessageEvent(type, init) {
      fastCreateMessageEvent ??= require('internal/deps/undici/undici').createFastMessageEvent;
      return fastCreateMessageEvent(type, init);
    }

    const messagePortPrototypePropertyDescriptors = ObjectGetOwnPropertyDescriptors(MessagePort.prototype);
    const propertiesValues = ObjectValues(messagePortPrototypePropertyDescriptors);
    for (let i = 0; i < propertiesValues.length; i++) {

      ObjectSetPrototypeOf(propertiesValues[i], null);
    }

    const MessagePortPrototype = ObjectCreate(
      ObjectGetPrototypeOf(MessagePort.prototype),
      messagePortPrototypePropertyDescriptors);

    ObjectSetPrototypeOf(MessagePort, NodeEventTarget);
    ObjectSetPrototypeOf(MessagePort.prototype, NodeEventTarget.prototype);

    MessagePort.prototype.ref = MessagePortPrototype.ref;
    MessagePort.prototype.unref = MessagePortPrototype.unref;
    MessagePort.prototype.hasRef = function hasRef() {
      return !!FunctionPrototypeCall(MessagePortPrototype.hasRef, this);
    };

    const originalCreateEvent = EventTarget.prototype[kCreateEvent];
    ObjectDefineProperty(
      MessagePort.prototype,
      kCreateEvent,
      {
        __proto__: null,
        value: assignFunctionName(kCreateEvent, function(data, type) {
          if (type !== 'message' && type !== 'messageerror') {
            return ReflectApply(originalCreateEvent, this, arguments);
          }
          const ports = this[kCurrentlyReceivingPorts];
          this[kCurrentlyReceivingPorts] = undefined;
          return lazyMessageEvent(type, { data, ports });
        }),
        configurable: false,
        writable: false,
        enumerable: false,
      });

    function oninit() {
      initNodeEventTarget(this);
      setupPortReferencing(this, this, 'message');
      this[kCurrentlyReceivingPorts] = undefined;
    }

    defineEventHandler(MessagePort.prototype, 'message');
    defineEventHandler(MessagePort.prototype, 'messageerror');

    ObjectDefineProperty(MessagePort.prototype, onInitSymbol, {
      __proto__: null,
      enumerable: true,
      writable: false,
      value: oninit,
    });

    class MessagePortCloseEvent extends Event {
      constructor() {
        super('close');
      }
    }

    function onclose() {
      this.dispatchEvent(new MessagePortCloseEvent());
    }

    ObjectDefineProperty(MessagePort.prototype, handleOnCloseSymbol, {
      __proto__: null,
      enumerable: false,
      writable: false,
      value: onclose,
    });

    MessagePort.prototype.close = function close(cb) {
      if (typeof cb === 'function')
        this.once('close', cb);
      FunctionPrototypeCall(MessagePortPrototype.close, this);
    };

    ObjectDefineProperty(MessagePort.prototype, inspect.custom, {
      __proto__: null,
      enumerable: false,
      writable: false,
      value: function inspect() {
        let ref;
        try {

          ref = FunctionPrototypeCall(MessagePortPrototype.hasRef, this);
        } catch { return this; }
        return ObjectAssign({ __proto__: MessagePort.prototype },
                            ref === undefined ? {
                              active: false,
                            } : {
                              active: true,
                              refed: ref,
                            },
                            this);
      },
    });

    ObjectDefineProperty(MessagePort.prototype, SymbolToStringTag, {
      __proto__: null,
      writable: false,
      enumerable: false,
      configurable: true,
      value: 'MessagePort',
    });

    ObjectDefineProperty(MessageChannel.prototype, SymbolToStringTag, {
      __proto__: null,
      writable: false,
      enumerable: false,
      configurable: true,
      value: 'MessageChannel',
    });

    function setupPortReferencing(port, eventEmitter, eventName) {

      port.unref();
      eventEmitter.on('newListener', function(name) {
        if (name === eventName) newListener(eventEmitter.listenerCount(name));
      });
      eventEmitter.on('removeListener', function(name) {
        if (name === eventName) removeListener(eventEmitter.listenerCount(name));
      });
      const origNewListener = eventEmitter[kNewListener];
      setOwnProperty(eventEmitter, kNewListener, function(size, type, ...args) {
        if (type === eventName) newListener(size - 1);
        return ReflectApply(origNewListener, this, arguments);
      });
      const origRemoveListener = eventEmitter[kRemoveListener];
      setOwnProperty(eventEmitter, kRemoveListener, function(size, type, ...args) {
        if (type === eventName) removeListener(size);
        return ReflectApply(origRemoveListener, this, arguments);
      });

      function newListener(size) {
        if (size === 0) {
          port.ref();
          FunctionPrototypeCall(MessagePortPrototype.start, port);
        }
      }

      function removeListener(size) {
        if (size === 0) {
          stopMessagePort(port);
          port.unref();
        }
      }
    }

    class ReadableWorkerStdio extends Readable {
      constructor(port, name) {
        super();
        this[kPort] = port;
        this[kName] = name;
        this[kIncrementsPortRef] = true;
        this[kStartedReading] = false;
        this.on('end', () => {
          if (this[kStartedReading] && this[kIncrementsPortRef]) {
            if (--this[kPort][kWaitingStreams] === 0)
              this[kPort].unref();
          }
        });
      }

      _read() {
        if (!this[kStartedReading] && this[kIncrementsPortRef]) {
          this[kStartedReading] = true;
          if (this[kPort][kWaitingStreams]++ === 0)
            this[kPort].ref();
        }

        this[kPort].postMessage({
          type: messageTypes.STDIO_WANTS_MORE_DATA,
          stream: this[kName],
        });
      }
    }

    class WritableWorkerStdio extends Writable {
      constructor(port, name) {
        super({ decodeStrings: false });
        this[kPort] = port;
        this[kName] = name;
        this[kWritableCallback] = null;
      }

      _writev(chunks, cb) {
        const toSend = new Array(chunks.length);

        for (let i = 0; i < chunks.length; i++) {
          const { chunk, encoding } = chunks[i];
          toSend[i] = { chunk, encoding };
        }

        this[kPort].postMessage({
          type: messageTypes.STDIO_PAYLOAD,
          stream: this[kName],
          chunks: toSend,
        });
        if (process._exiting) {
          cb();
        } else {

          this[kWritableCallback] = cb;
          if (this[kPort][kWaitingStreams]++ === 0)
            this[kPort].ref();
        }
      }

      _final(cb) {
        this[kPort].postMessage({
          type: messageTypes.STDIO_PAYLOAD,
          stream: this[kName],
          chunks: [ { chunk: null, encoding: '' } ],
        });
        cb();
      }

      [kStdioWantsMoreDataCallback]() {
        const cb = this[kWritableCallback];
        if (cb) {
          this[kWritableCallback] = null;
          cb();
          if (--this[kPort][kWaitingStreams] === 0)
            this[kPort].unref();
        }
      }
    }

    function createWorkerStdio() {
      const port = getEnvMessagePort();
      port[kWaitingStreams] = 0;
      return {
        stdin: new ReadableWorkerStdio(port, 'stdin'),
        stdout: new WritableWorkerStdio(port, 'stdout'),
        stderr: new WritableWorkerStdio(port, 'stderr'),
      };
    }

    function receiveMessageOnPort(port) {
      const message = receiveMessageOnPort_(port?.[kHandle] ?? port);
      if (message === noMessageSymbol) return undefined;
      return { message };
    }

    function onMessageEvent(type, data) {
      this.dispatchEvent(lazyMessageEvent(type, { data }));
    }

    function isBroadcastChannel(value) {
      return value?.[kType] === 'BroadcastChannel';
    }

    class BroadcastChannel extends EventTarget {

      constructor(name) {
        if (arguments.length === 0)
          throw new ERR_MISSING_ARGS('name');
        super();
        this[kType] = 'BroadcastChannel';
        this[kName] = `${name}`;
        this[kHandle] = broadcastChannel(this[kName]);
        this[kOnMessage] = FunctionPrototypeBind(onMessageEvent, this, 'message');
        this[kOnMessageError] =
          FunctionPrototypeBind(onMessageEvent, this, 'messageerror');
        this[kHandle].on('message', this[kOnMessage]);
        this[kHandle].on('messageerror', this[kOnMessageError]);
      }

      [inspect.custom](depth, options) {
        if (!isBroadcastChannel(this))
          throw new ERR_INVALID_THIS('BroadcastChannel');
        if (depth < 0)
          return 'BroadcastChannel';

        const opts = {
          ...options,
          depth: options.depth == null ? null : options.depth - 1,
        };

        return `BroadcastChannel ${inspect({
          name: this[kName],
          active: this[kHandle] !== undefined,
        }, opts)}`;
      }

      get name() {
        if (!isBroadcastChannel(this))
          throw new ERR_INVALID_THIS('BroadcastChannel');
        return this[kName];
      }

      close() {
        if (!isBroadcastChannel(this))
          throw new ERR_INVALID_THIS('BroadcastChannel');
        if (this[kHandle] === undefined)
          return;
        this[kHandle].off('message', this[kOnMessage]);
        this[kHandle].off('messageerror', this[kOnMessageError]);
        this[kOnMessage] = undefined;
        this[kOnMessageError] = undefined;
        this[kHandle].close();
        this[kHandle] = undefined;
      }

      postMessage(message) {
        if (!isBroadcastChannel(this))
          throw new ERR_INVALID_THIS('BroadcastChannel');
        if (arguments.length === 0)
          throw new ERR_MISSING_ARGS('message');
        if (this[kHandle] === undefined)
          throw new DOMException('BroadcastChannel is closed.', 'InvalidStateError');
        if (this[kHandle].postMessage(message) === undefined)
          throw new DOMException('Message could not be posted.');
      }

      ref() {
        if (!isBroadcastChannel(this))
          throw new ERR_INVALID_THIS('BroadcastChannel');
        if (this[kHandle])
          this[kHandle].ref();
        return this;
      }

      unref() {
        if (!isBroadcastChannel(this))
          throw new ERR_INVALID_THIS('BroadcastChannel');
        if (this[kHandle])
          this[kHandle].unref();
        return this;
      }
    }

    ObjectDefineProperties(BroadcastChannel.prototype, {
      [SymbolToStringTag]: {
        __proto__: null,
        writable: false,
        enumerable: false,
        configurable: true,
        value: 'BroadcastChannel',
      },
      name: kEnumerableProperty,
      close: kEnumerableProperty,
      postMessage: kEnumerableProperty,
    });

    defineEventHandler(BroadcastChannel.prototype, 'message');
    defineEventHandler(BroadcastChannel.prototype, 'messageerror');

    function markAsUncloneable(obj) {
      if ((typeof obj !== 'object' && typeof obj !== 'function') || obj === null) {
        return;
      }
      obj[transfer_mode_private_symbol] &= ~kCloneable;
    }

    module.exports = {
      drainMessagePort,
      lazyMessageEvent,
      messageTypes,
      kPort,
      kIncrementsPortRef,
      kWaitingStreams,
      kStdioWantsMoreDataCallback,
      markAsUncloneable,
      moveMessagePortToContext,
      MessagePort,
      MessageChannel,
      receiveMessageOnPort,
      setupPortReferencing,
      ReadableWorkerStdio,
      WritableWorkerStdio,
      createWorkerStdio,
      BroadcastChannel,
    };
  },

  "internal/worker/messaging": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      AtomicsNotify,
      AtomicsStore,
      AtomicsWaitAsync,
      Int32Array,
      SafeMap,
    } = primordials;

    const {
      isMainThread,
      threadId: currentThreadId,
    } = internalBinding('worker');

    const {
      constructSharedArrayBuffer,
    } = require('internal/util');

    const {
      codes: {
        ERR_WORKER_MESSAGING_ERRORED,
        ERR_WORKER_MESSAGING_FAILED,
        ERR_WORKER_MESSAGING_SAME_THREAD,
        ERR_WORKER_MESSAGING_TIMEOUT,
      },
    } = require('internal/errors');

    const { MessageChannel } = require('internal/worker/io');

    const { validateNumber } = require('internal/validators');

    const messageTypes = {
      REGISTER_MAIN_THREAD_PORT: 'registerMainThreadPort',
      UNREGISTER_MAIN_THREAD_PORT: 'unregisterMainThreadPort',
      SEND_MESSAGE_TO_WORKER: 'sendMessageToWorker',
      RECEIVE_MESSAGE_FROM_WORKER: 'receiveMessageFromWorker',
    };

    const threadsPorts = new SafeMap();

    let mainThreadPort;

    const WORKER_MESSAGING_SHARED_DATA = 2 * 4;
    const WORKER_MESSAGING_STATUS_INDEX = 0;
    const WORKER_MESSAGING_RESULT_INDEX = 1;

    const WORKER_MESSAGING_RESULT_DELIVERED = 0;
    const WORKER_MESSAGING_RESULT_NO_LISTENERS = 1;
    const WORKER_MESSAGING_RESULT_LISTENER_ERROR = 2;

    function handleMessageFromThread(message) {
      switch (message.type) {
        case messageTypes.REGISTER_MAIN_THREAD_PORT:
          {
            const { threadId, port } = message;

            threadsPorts.set(threadId, port);

            port.on('message', handleMessageFromThread);

            port.unref();
          }

          break;
        case messageTypes.UNREGISTER_MAIN_THREAD_PORT:
          threadsPorts.get(message.threadId).close();
          threadsPorts.delete(message.threadId);
          break;
        case messageTypes.SEND_MESSAGE_TO_WORKER:
          {

            const { source, destination, value, transferList, memory } = message;
            sendMessageToWorker(source, destination, value, transferList, memory);
          }
          break;
      }
    }

    function handleMessageFromMainThread(message) {
      switch (message.type) {
        case messageTypes.RECEIVE_MESSAGE_FROM_WORKER:
          receiveMessageFromWorker(message.source, message.value, message.memory);
          break;
      }
    }

    function sendMessageToWorker(source, destination, value, transferList, memory) {

      if (destination === 0) {
        receiveMessageFromWorker(source, value, memory);
        return;
      }

      const port = threadsPorts.get(destination);

      if (!port) {
        const status = new Int32Array(memory);
        AtomicsStore(status, WORKER_MESSAGING_RESULT_INDEX, WORKER_MESSAGING_RESULT_NO_LISTENERS);
        AtomicsStore(status, WORKER_MESSAGING_STATUS_INDEX, 1);
        AtomicsNotify(status, WORKER_MESSAGING_STATUS_INDEX, 1);
        return;
      }

      port.postMessage(
        {
          type: messageTypes.RECEIVE_MESSAGE_FROM_WORKER,
          source,
          destination,
          value,
          memory,
        },
        transferList,
      );
    }

    function receiveMessageFromWorker(source, value, memory) {
      let response = WORKER_MESSAGING_RESULT_NO_LISTENERS;

      try {
        if (process.emit('workerMessage', value, source)) {
          response = WORKER_MESSAGING_RESULT_DELIVERED;
        }
      } catch {
        response = WORKER_MESSAGING_RESULT_LISTENER_ERROR;
      }

      const status = new Int32Array(memory);
      AtomicsStore(status, WORKER_MESSAGING_RESULT_INDEX, response);
      AtomicsStore(status, WORKER_MESSAGING_STATUS_INDEX, 1);
      AtomicsNotify(status, WORKER_MESSAGING_STATUS_INDEX, 1);
    }

    function createMainThreadPort(threadId) {

      const {
        port1: mainThreadPortToMain,
        port2: mainThreadPortToThread,
      } = new MessageChannel();

      const registrationMessage = {
        type: messageTypes.REGISTER_MAIN_THREAD_PORT,
        threadId,
        port: mainThreadPortToMain,
      };

      if (isMainThread) {
        handleMessageFromThread(registrationMessage);
      } else {
        mainThreadPort.postMessage(registrationMessage, [mainThreadPortToMain]);
      }

      return mainThreadPortToThread;
    }

    function destroyMainThreadPort(threadId) {
      const unregistrationMessage = {
        type: messageTypes.UNREGISTER_MAIN_THREAD_PORT,
        threadId,
      };

      if (isMainThread) {
        handleMessageFromThread(unregistrationMessage);
      } else {
        mainThreadPort.postMessage(unregistrationMessage);
      }
    }

    function setupMainThreadPort(port) {
      mainThreadPort = port;
      mainThreadPort.on('message', handleMessageFromMainThread);

      mainThreadPort.unref();
    }

    async function postMessageToThread(threadId, value, transferList, timeout) {
      if (typeof transferList === 'number' && typeof timeout === 'undefined') {
        timeout = transferList;
        transferList = [];
      }

      if (typeof timeout !== 'undefined') {
        validateNumber(timeout, 'timeout', 0);
      }

      if (threadId === currentThreadId) {
        throw new ERR_WORKER_MESSAGING_SAME_THREAD();
      }

      const memory = constructSharedArrayBuffer(WORKER_MESSAGING_SHARED_DATA);
      const status = new Int32Array(memory);
      const promise = AtomicsWaitAsync(status, WORKER_MESSAGING_STATUS_INDEX, 0, timeout).value;

      const message = {
        type: messageTypes.SEND_MESSAGE_TO_WORKER,
        source: currentThreadId,
        destination: threadId,
        value,
        memory,
        transferList,
      };

      if (isMainThread) {
        handleMessageFromThread(message);
      } else {
        mainThreadPort.postMessage(message, transferList);
      }

      const response = await promise;

      if (response === 'timed-out') {
        throw new ERR_WORKER_MESSAGING_TIMEOUT();
      } else if (status[WORKER_MESSAGING_RESULT_INDEX] === WORKER_MESSAGING_RESULT_NO_LISTENERS) {
        throw new ERR_WORKER_MESSAGING_FAILED();
      } else if (status[WORKER_MESSAGING_RESULT_INDEX] === WORKER_MESSAGING_RESULT_LISTENER_ERROR) {
        throw new ERR_WORKER_MESSAGING_ERRORED();
      }
    }

    module.exports = {
      createMainThreadPort,
      destroyMainThreadPort,
      setupMainThreadPort,
      postMessageToThread,
    };
  },

  "internal/worker": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayIsArray,
      ArrayPrototypeForEach,
      ArrayPrototypeMap,
      ArrayPrototypePush,
      AtomicsAdd,
      Float64Array,
      FunctionPrototypeBind,
      MathMax,
      NumberMAX_SAFE_INTEGER,
      ObjectEntries,
      Promise,
      PromiseResolve,
      PromiseWithResolvers,
      ReflectApply,
      RegExpPrototypeExec,
      SafeArrayIterator,
      SafeMap,
      String,
      StringPrototypeTrim,
      Symbol,
      SymbolAsyncDispose,
      SymbolFor,
      TypedArrayPrototypeFill,
      Uint32Array,
    } = primordials;

    const EventEmitter = require('events');
    const assert = require('internal/assert');
    const path = require('path');
    const errorCodes = require('internal/errors').codes;
    const {
      ERR_WORKER_NOT_RUNNING,
      ERR_WORKER_PATH,
      ERR_WORKER_UNSERIALIZABLE_ERROR,
      ERR_WORKER_INVALID_EXEC_ARGV,
      ERR_INVALID_ARG_TYPE,
      ERR_INVALID_ARG_VALUE,
      ERR_OPERATION_FAILED,
    } = errorCodes;

    const workerIo = require('internal/worker/io');
    const {
      drainMessagePort,
      receiveMessageOnPort,
      MessageChannel,
      messageTypes,
      kPort,
      kIncrementsPortRef,
      kWaitingStreams,
      kStdioWantsMoreDataCallback,
      setupPortReferencing,
      ReadableWorkerStdio,
      WritableWorkerStdio,
    } = workerIo;
    const { createMainThreadPort, destroyMainThreadPort } = require('internal/worker/messaging');
    const { fileURLToPath, isURL, pathToFileURL } = require('internal/url');
    const {
      constructSharedArrayBuffer,
      kEmptyObject,
    } = require('internal/util');
    const {
      validateArray,
      validateString,
      validateObject,
      validateNumber,
    } = require('internal/validators');
    const {
      throwIfBuildingSnapshot,
    } = require('internal/v8/startup_snapshot');
    const {
      ownsProcessState,
      isMainThread,
      isInternalThread,
      resourceLimits: resourceLimitsRaw,
      threadId,
      threadName,
      Worker: WorkerImpl,
      kMaxYoungGenerationSizeMb,
      kMaxOldGenerationSizeMb,
      kCodeRangeSizeMb,
      kStackSizeMb,
      kTotalResourceLimitCount,
    } = internalBinding('worker');

    const kHandle = Symbol('kHandle');
    const kPublicPort = Symbol('kPublicPort');
    const kDispose = Symbol('kDispose');
    const kOnExit = Symbol('kOnExit');
    const kOnMessage = Symbol('kOnMessage');
    const kOnCouldNotSerializeErr = Symbol('kOnCouldNotSerializeErr');
    const kOnErrorMessage = Symbol('kOnErrorMessage');
    const kParentSideStdio = Symbol('kParentSideStdio');
    const kLoopStartTime = Symbol('kLoopStartTime');
    const kIsInternal = Symbol('kIsInternal');
    const kIsOnline = Symbol('kIsOnline');
    const kWebWorkerData = Symbol('kWebWorkerData');

    const SHARE_ENV = SymbolFor('nodejs.worker_threads.SHARE_ENV');
    let debug = require('internal/util/debuglog').debuglog('worker', (fn) => {
      debug = fn;
    });

    const dc = require('diagnostics_channel');
    const workerThreadsChannel = dc.channel('worker_threads');

    let cwdCounter;
    let normalizeHeapProfileOptions;
    let normalizeCpuProfileOptions;

    const environmentData = new SafeMap();

    if (isMainThread) {
      cwdCounter = new Uint32Array(constructSharedArrayBuffer(folderSize));
      writeFolder(cwdCounter);
      const originalChdir = process.chdir;
      process.chdir = function(path) {
        originalChdir(path);
        writeFolder(cwdCounter);
        AtomicsAdd(cwdCounter, 0, 1);
      };
    }

    function setEnvironmentData(key, value) {
      if (value === undefined)
        environmentData.delete(key);
      else
        environmentData.set(key, value);
    }

    function getEnvironmentData(key) {
      return environmentData.get(key);
    }

    function assignEnvironmentData(data) {
      if (data === undefined) return;
      data.forEach((value, key) => {
        environmentData.set(key, value);
      });
    }

    class CPUProfileHandle {
      #worker = null;
      #id = null;
      #promise = null;

      constructor(worker, id) {
        this.#worker = worker;
        this.#id = id;
      }

      stop() {
        if (this.#promise) {
          return this.#promise;
        }
        const stopTaker = this.#worker[kHandle]?.stopCpuProfile(this.#id);
        return this.#promise = new Promise((resolve, reject) => {
          if (!stopTaker) return reject(new ERR_WORKER_NOT_RUNNING());
          stopTaker.ondone = (err, profile) => {
            if (err) {
              return reject(err);
            }
            resolve(profile);
          };
        });
      };

      async [SymbolAsyncDispose]() {
        await this.stop();
      }
    }

    class HeapProfileHandle {
      #worker = null;
      #promise = null;

      constructor(worker) {
        this.#worker = worker;
      }

      stop() {
        if (this.#promise) {
          return this.#promise;
        }
        const stopTaker = this.#worker[kHandle]?.stopHeapProfile();
        return this.#promise = new Promise((resolve, reject) => {
          if (!stopTaker) return reject(new ERR_WORKER_NOT_RUNNING());
          stopTaker.ondone = (err, profile) => {
            if (err) {
              return reject(err);
            }
            resolve(profile);
          };
        });
      };

      async [SymbolAsyncDispose]() {
        await this.stop();
      }
    }

    class Worker extends EventEmitter {
      constructor(filename, options = kEmptyObject) {
        throwIfBuildingSnapshot('Creating workers');
        super();
        const isInternal = arguments[2] === kIsInternal;
        debug(
          `[${threadId}] create new worker`,
          filename,
          options,
          `isInternal: ${isInternal}`,
        );
        if (options.execArgv)
          validateArray(options.execArgv, 'options.execArgv');

        let argv;
        if (options.argv) {
          validateArray(options.argv, 'options.argv');
          argv = ArrayPrototypeMap(options.argv, String);
        }

        let url, doEval;
        if (isInternal) {
          doEval = 'internal';
          url = `node:${filename}`;
        } else if (options.eval) {
          if (typeof filename !== 'string') {
            throw new ERR_INVALID_ARG_VALUE(
              'options.eval',
              options.eval,
              'must be false when \'filename\' is not a string',
            );
          }
          url = null;
          doEval = 'classic';
        } else if (isURL(filename) && filename.protocol === 'data:') {
          url = null;
          doEval = 'data-url';
          filename = `${filename}`;
        } else {
          doEval = false;
          if (isURL(filename)) {
            url = filename;
            filename = fileURLToPath(filename);
          } else if (typeof filename !== 'string') {
            throw new ERR_INVALID_ARG_TYPE(
              'filename',
              ['string', 'URL'],
              filename,
            );
          } else if (path.isAbsolute(filename) ||
                     RegExpPrototypeExec(/^\.\.?[\\/]/, filename) !== null) {
            filename = path.resolve(filename);
            url = pathToFileURL(filename);
          } else {
            throw new ERR_WORKER_PATH(filename);
          }
        }

        let env;
        if (typeof options.env === 'object' && options.env !== null) {
          env = { __proto__: null };
          ArrayPrototypeForEach(
            ObjectEntries(options.env),
            ({ 0: key, 1: value }) => { env[key] = `${value}`; },
          );
        } else if (options.env == null) {
          env = process.env;
        } else if (options.env !== SHARE_ENV) {
          throw new ERR_INVALID_ARG_TYPE(
            'options.env',
            ['object', 'undefined', 'null', 'worker_threads.SHARE_ENV'],
            options.env);
        }

        let name = 'WorkerThread';
        if (options.name) {
          validateString(options.name, 'options.name');
          name = StringPrototypeTrim(options.name);
        }

        debug('instantiating Worker.', `url: ${url}`, `doEval: ${doEval}`);

        this[kHandle] = new WorkerImpl(url,
                                       env === process.env ? null : env,
                                       options.execArgv,
                                       parseResourceLimits(options.resourceLimits),
                                       !!(options.trackUnmanagedFds ?? true),
                                       isInternal,
                                       name);
        if (this[kHandle].invalidExecArgv) {
          throw new ERR_WORKER_INVALID_EXEC_ARGV(this[kHandle].invalidExecArgv);
        }
        if (this[kHandle].invalidNodeOptions) {
          throw new ERR_WORKER_INVALID_EXEC_ARGV(
            this[kHandle].invalidNodeOptions, 'invalid NODE_OPTIONS env variable');
        }
        this[kHandle].onexit = (code, customErr, customErrReason) => {
          this[kOnExit](code, customErr, customErrReason);
        };
        this[kPort] = this[kHandle].messagePort;
        this[kPort].on('message', (data) => this[kOnMessage](data));
        this[kPort].start();
        this[kPort].unref();
        this[kPort][kWaitingStreams] = 0;
        debug(`[${threadId}] created Worker with ID ${this.threadId}`);

        let stdin = null;
        if (options.stdin)
          stdin = new WritableWorkerStdio(this[kPort], 'stdin');
        const stdout = new ReadableWorkerStdio(this[kPort], 'stdout');
        if (!options.stdout) {
          stdout[kIncrementsPortRef] = false;
          pipeWithoutWarning(stdout, process.stdout);
        }
        const stderr = new ReadableWorkerStdio(this[kPort], 'stderr');
        if (!options.stderr) {
          stderr[kIncrementsPortRef] = false;
          pipeWithoutWarning(stderr, process.stderr);
        }

        this[kParentSideStdio] = { stdin, stdout, stderr };

        const mainThreadPortToWorker = createMainThreadPort(this.threadId);
        const {
          port1: publicPortToParent,
          port2: publicPortToWorker,
        } = new MessageChannel();
        const transferList = [mainThreadPortToWorker, publicPortToWorker];

        if (options.transferList)
          ArrayPrototypePush(transferList,
                             ...new SafeArrayIterator(options.transferList));

        this[kPublicPort] = publicPortToParent;
        ArrayPrototypeForEach(['message', 'messageerror'], (event) => {
          this[kPublicPort].on(event, (message) => {

            if (
              event === 'message' &&
              process.env.WATCH_REPORT_DEPENDENCIES &&
              process.send
            ) {
              const { isMainThread } = internalBinding('worker');
              if (isMainThread) {
                if (ArrayIsArray(message?.['watch:require'])) {
                  process.send({ 'watch:require': message['watch:require'] });
                }
                if (ArrayIsArray(message?.['watch:import'])) {
                  process.send({ 'watch:import': message['watch:import'] });
                }
              }
            }
            this.emit(event, message);
          });
        });
        setupPortReferencing(this[kPublicPort], this, 'message');

        this[kPort].postMessage({
          argv,
          type: messageTypes.LOAD_SCRIPT,
          filename,
          doEval,
          isInternal,
          sharedOptions: internal.sharedWithThreads(),
          resourceLimits: this.resourceLimits,
          tracksFiles: this[kHandle].tracksFiles,
          envMemory: options.env === SHARE_ENV ? internal.shareEnv() : undefined,
          locks: { memory: internal.locks.share(), thread: internal.locks.thread },
          cwdCounter: cwdCounter || workerIo.sharedCwdCounter,
          workerData: options.workerData,
          webWorkerData: options[kWebWorkerData],
          environmentData,
          hasStdin: !!options.stdin,
          publicPort: publicPortToWorker,
          mainThreadPort: mainThreadPortToWorker,
        }, transferList);

        this[kLoopStartTime] = -1;
        this[kIsOnline] = false;
        this.performance = {
          eventLoopUtilization: FunctionPrototypeBind(eventLoopUtilization, this),
        };

        this[kHandle].startThread();

        process.nextTick(() => process.emit('worker', this));
        if (workerThreadsChannel.hasSubscribers) {
          workerThreadsChannel.publish({
            worker: this,
          });
        }
      }

      [kOnExit](code, customErr, customErrReason) {
        debug(`[${threadId}] hears end event for Worker ${this.threadId}`);
        drainMessagePort(this[kPublicPort]);
        drainMessagePort(this[kPort]);
        destroyMainThreadPort(this.threadId);
        internal.locks.drop(this.threadId);
        this.removeAllListeners('message');
        this.removeAllListeners('messageerror');
        this[kPublicPort].unref();
        this[kPort].unref();
        this[kDispose]();
        if (customErr) {
          debug(`[${threadId}] failing with custom error ${customErr} \
        and with reason ${customErrReason}`);
          this.emit('error', new errorCodes[customErr](customErrReason));
        }
        this.emit('exit', code);
        this.removeAllListeners();
      }

      [kOnCouldNotSerializeErr]() {
        this.emit('error', new ERR_WORKER_UNSERIALIZABLE_ERROR());
      }

      [kOnErrorMessage](serialized) {

        const { deserializeError } = require('internal/error_serdes');
        const error = deserializeError(serialized);
        this.emit('error', error);
      }

      [kOnMessage](message) {
        switch (message.type) {
          case messageTypes.UP_AND_RUNNING:
            this[kIsOnline] = true;
            return this.emit('online');
          case messageTypes.COULD_NOT_SERIALIZE_ERROR:
            return this[kOnCouldNotSerializeErr]();
          case messageTypes.ERROR_MESSAGE:
            return this[kOnErrorMessage](message.error);
          case messageTypes.STDIO_PAYLOAD:
          {
            const { stream, chunks } = message;
            const readable = this[kParentSideStdio][stream];

            for (let i = 0; i < chunks.length; i++) {
              const { chunk, encoding } = chunks[i];
              readable.push(chunk, encoding);
            }
            return;
          }
          case messageTypes.STDIO_WANTS_MORE_DATA:
          {
            const { stream } = message;
            return this[kParentSideStdio][stream][kStdioWantsMoreDataCallback]();
          }
        }

        assert.fail(`Unknown worker message type ${message.type}`);
      }

      [kDispose]() {
        this[kHandle].onexit = null;
        this[kHandle] = null;
        this[kPort] = null;
        this[kPublicPort] = null;

        const { stdout, stderr } = this[kParentSideStdio];

        if (!stdout.readableEnded) {
          debug(`[${threadId}] explicitly closes stdout for ${this.threadId}`);
          stdout.push(null);
        }
        if (!stderr.readableEnded) {
          debug(`[${threadId}] explicitly closes stderr for ${this.threadId}`);
          stderr.push(null);
        }
      }

      postMessage(...args) {
        if (this[kPublicPort] === null) return;

        ReflectApply(this[kPublicPort].postMessage, this[kPublicPort], args);
      }

      terminate() {
        debug(`[${threadId}] terminates Worker with ID ${this.threadId}`);

        this.ref();

        if (this[kHandle] === null) return PromiseResolve();

        this[kHandle].stopThread();

        const { promise, resolve } = PromiseWithResolvers();
        this.once('exit', resolve);
        return promise;
      }

      async [SymbolAsyncDispose]() {
        await this.terminate();
      }

      ref() {
        if (this[kHandle] === null) return;

        this[kHandle].ref();
        this[kPublicPort].ref();
      }

      unref() {
        if (this[kHandle] === null) return;

        this[kHandle].unref();
        this[kPublicPort].unref();
      }

      get threadId() {
        if (this[kHandle] === null) return -1;

        return this[kHandle].threadId;
      }

      get threadName() {
        if (this[kHandle] === null) return null;

        return this[kHandle].threadName;
      }

      get stdin() {
        return this[kParentSideStdio].stdin;
      }

      get stdout() {
        return this[kParentSideStdio].stdout;
      }

      get stderr() {
        return this[kParentSideStdio].stderr;
      }

      get resourceLimits() {
        if (this[kHandle] === null) return {};

        return makeResourceLimits(this[kHandle].getResourceLimits());
      }

      getHeapSnapshot(options) {
        const {
          HeapSnapshotStream,
          getHeapSnapshotOptions,
        } = require('internal/heap_utils');
        const optionsArray = getHeapSnapshotOptions(options);
        const heapSnapshotTaker = this[kHandle]?.takeHeapSnapshot(optionsArray);
        return new Promise((resolve, reject) => {
          if (!heapSnapshotTaker) return reject(new ERR_WORKER_NOT_RUNNING());
          heapSnapshotTaker.ondone = (handle) => {
            resolve(new HeapSnapshotStream(handle));
          };
        });
      }

      getHeapStatistics() {
        const taker = this[kHandle]?.getHeapStatistics();

        return new Promise((resolve, reject) => {
          if (!taker) return reject(new ERR_WORKER_NOT_RUNNING());
          taker.ondone = (handle) => {
            resolve(handle);
          };
        });
      }

      cpuUsage(prev) {
        if (prev) {
          validateObject(prev, 'prev');
          validateNumber(prev.user, 'prev.user', 0, NumberMAX_SAFE_INTEGER);
          validateNumber(prev.system, 'prev.system', 0, NumberMAX_SAFE_INTEGER);
        }
        if (process.platform === 'sunos') {
          throw new ERR_OPERATION_FAILED('worker.cpuUsage() is not available on SunOS');
        }
        const taker = this[kHandle]?.cpuUsage();
        return new Promise((resolve, reject) => {
          if (!taker) return reject(new ERR_WORKER_NOT_RUNNING());
          taker.ondone = (err, current) => {
            if (err !== null) {
              return reject(err);
            }
            if (prev) {
              resolve({
                user: current.user - prev.user,
                system: current.system - prev.system,
              });
            } else {
              resolve({
                user: current.user,
                system: current.system,
              });
            }
          };
        });
      }

      startCpuProfile(options) {
        normalizeCpuProfileOptions ??=
          require('internal/v8/cpu_profiler').normalizeCpuProfileOptions;
        const {
          samplingIntervalMicros,
          maxSamples,
        } = normalizeCpuProfileOptions(options);
        const startTaker = this[kHandle]?.startCpuProfile(
          samplingIntervalMicros,
          maxSamples);
        return new Promise((resolve, reject) => {
          if (!startTaker) return reject(new ERR_WORKER_NOT_RUNNING());
          startTaker.ondone = (err, id) => {
            if (err) {
              return reject(err);
            }
            resolve(new CPUProfileHandle(this, id));
          };
        });
      }

      startHeapProfile(options) {
        normalizeHeapProfileOptions ??=
          require('internal/v8/heap_profile').normalizeHeapProfileOptions;
        const { sampleInterval, stackDepth, flags } =
          normalizeHeapProfileOptions(options);
        const startTaker = this[kHandle]?.startHeapProfile(
          sampleInterval, stackDepth, flags);
        return new Promise((resolve, reject) => {
          if (!startTaker) return reject(new ERR_WORKER_NOT_RUNNING());
          startTaker.ondone = (err) => {
            if (err) {
              return reject(err);
            }
            resolve(new HeapProfileHandle(this));
          };
        });
      }
    }

    class InternalWorker extends Worker {
      constructor(filename, options) {
        super(filename, options, kIsInternal);
      }

      receiveMessageSync() {
        return receiveMessageOnPort(this[kPublicPort]);
      }
    }

    function pipeWithoutWarning(source, dest) {
      const sourceMaxListeners = source._maxListeners;
      const destMaxListeners = dest._maxListeners;
      source.setMaxListeners(Infinity);
      dest.setMaxListeners(Infinity);

      source.pipe(dest);

      source._maxListeners = sourceMaxListeners;
      dest._maxListeners = destMaxListeners;
    }

    const resourceLimitsArray = new Float64Array(kTotalResourceLimitCount);
    function parseResourceLimits(obj) {
      const ret = resourceLimitsArray;
      TypedArrayPrototypeFill(ret, -1);
      if (typeof obj !== 'object' || obj === null) return ret;

      if (typeof obj.maxOldGenerationSizeMb === 'number')
        ret[kMaxOldGenerationSizeMb] = MathMax(obj.maxOldGenerationSizeMb, 2);
      if (typeof obj.maxYoungGenerationSizeMb === 'number')
        ret[kMaxYoungGenerationSizeMb] = obj.maxYoungGenerationSizeMb;
      if (typeof obj.codeRangeSizeMb === 'number')
        ret[kCodeRangeSizeMb] = obj.codeRangeSizeMb;
      if (typeof obj.stackSizeMb === 'number')
        ret[kStackSizeMb] = obj.stackSizeMb;
      return ret;
    }

    function makeResourceLimits(float64arr) {
      return {
        maxYoungGenerationSizeMb: float64arr[kMaxYoungGenerationSizeMb],
        maxOldGenerationSizeMb: float64arr[kMaxOldGenerationSizeMb],
        codeRangeSizeMb: float64arr[kCodeRangeSizeMb],
        stackSizeMb: float64arr[kStackSizeMb],
      };
    }

    function eventLoopUtilization(util1, util2) {
      const { internalEventLoopUtilization } = require('internal/perf/event_loop_utilization');

      if (!this[kIsOnline] || !this[kHandle]) {
        return { idle: 0, active: 0, utilization: 0 };
      }

      if (this[kLoopStartTime] === -1) {
        this[kLoopStartTime] = this[kHandle].loopStartTime();
        if (this[kLoopStartTime] === -1)
          return { idle: 0, active: 0, utilization: 0 };
      }

      return internalEventLoopUtilization(
        this[kLoopStartTime],
        this[kHandle].loopIdleTime(),
        util1,
        util2,
      );
    }

    module.exports = {
      ownsProcessState,
      kIsOnline,
      isMainThread,
      isInternalThread,
      SHARE_ENV,
      resourceLimits:
        !isMainThread ? makeResourceLimits(resourceLimitsRaw) : {},
      setEnvironmentData,
      getEnvironmentData,
      assignEnvironmentData,
      threadId,
      threadName,
      InternalWorker,
      Worker,
      kPublicPort,
      kWebWorkerData,
    };
  },

  "internal/error_serdes": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      AggregateError,
      ArrayPrototypeForEach,
      Error,
      EvalError,
      FunctionPrototypeCall,
      ObjectAssign,
      ObjectCreate,
      ObjectDefineProperty,
      ObjectGetOwnPropertyDescriptor,
      ObjectGetOwnPropertyNames,
      ObjectGetPrototypeOf,
      ObjectKeys,
      ObjectPrototypeToString,
      RangeError,
      ReferenceError,
      SafeSet,
      StringFromCharCode,
      StringPrototypeSubstring,
      SymbolFor,
      SymbolToStringTag,
      SyntaxError,
      TypeError,
      TypedArrayPrototypeGetBuffer,
      TypedArrayPrototypeGetByteLength,
      TypedArrayPrototypeGetByteOffset,
      URIError,
    } = primordials;

    const { Buffer } = require('buffer');
    const { inspect: { custom: customInspectSymbol } } = require('util');

    const kSerializedError = 0;
    const kSerializedObject = 1;
    const kInspectedError = 2;
    const kInspectedSymbol = 3;
    const kCustomInspectedObject = 4;
    const kCircularReference = 5;

    const kSymbolStringLength = 'Symbol('.length;

    const errors = {
      AggregateError,
      Error,
      EvalError,
      RangeError,
      ReferenceError,
      SyntaxError,
      TypeError,
      URIError,
    };
    const errorConstructorNames = new SafeSet(ObjectKeys(errors));

    function TryGetAllProperties(object, target = object, rememberSet) {
      const all = { __proto__: null };
      if (object === null)
        return all;
      ObjectAssign(all,
                   TryGetAllProperties(ObjectGetPrototypeOf(object), target, rememberSet));
      const keys = ObjectGetOwnPropertyNames(object);
      ArrayPrototypeForEach(keys, (key) => {
        let descriptor;
        try {

          descriptor = ObjectGetOwnPropertyDescriptor(object, key);
        } catch { return; }
        const getter = descriptor.get;
        if (getter && key !== '__proto__') {
          try {
            descriptor.value = FunctionPrototypeCall(getter, target);
            delete descriptor.get;
            delete descriptor.set;
          } catch {

          }
        }
        if (key === 'cause') {
          descriptor.value = serializeError(descriptor.value, rememberSet);
          all[key] = descriptor;
        } else if ('value' in descriptor &&
                typeof descriptor.value !== 'function' && typeof descriptor.value !== 'symbol') {
          all[key] = descriptor;
        }
      });
      return all;
    }

    function GetConstructors(object) {
      const constructors = [];

      for (let current = object;
        current !== null;
        current = ObjectGetPrototypeOf(current)) {
        const desc = ObjectGetOwnPropertyDescriptor(current, 'constructor');
        if (desc?.value) {
          ObjectDefineProperty(constructors, constructors.length, {
            __proto__: null,
            value: desc.value, enumerable: true,
          });
        }
      }

      return constructors;
    }

    function GetName(object) {
      const desc = ObjectGetOwnPropertyDescriptor(object, 'name');
      return desc?.value;
    }

    let internalUtilInspect;
    function inspect(...args) {
      internalUtilInspect ??= require('internal/util/inspect');
      return internalUtilInspect.inspect(...args);
    }

    let serialize;
    function serializeError(error, rememberSet = new SafeSet()) {
      serialize ??= require('v8').serialize;
      if (typeof error === 'symbol') {
        return Buffer.from(StringFromCharCode(kInspectedSymbol) + inspect(error), 'utf8');
      }

      try {
        if (typeof error === 'object' &&
            ObjectPrototypeToString(error) === '[object Error]') {
          if (rememberSet.has(error)) {
            return Buffer.from([kCircularReference]);
          }
          rememberSet.add(error);

          const constructors = GetConstructors(error);
          for (let i = 0; i < constructors.length; i++) {
            const name = GetName(constructors[i]);
            if (errorConstructorNames.has(name)) {
              const serialized = serialize({
                constructor: name,
                properties: TryGetAllProperties(error, error, rememberSet),
              });
              return Buffer.concat([Buffer.from([kSerializedError]), serialized]);
            }
          }
        }
      } catch {

      }
      try {
        if (error != null && customInspectSymbol in error) {
          return Buffer.from(StringFromCharCode(kCustomInspectedObject) + inspect(error), 'utf8');
        }
      } catch {

      }
      try {
        const serialized = serialize(error);
        return Buffer.concat([Buffer.from([kSerializedObject]), serialized]);
      } catch {

      }
      return Buffer.from(StringFromCharCode(kInspectedError) + inspect(error), 'utf8');
    }

    function fromBuffer(error) {
      return Buffer.from(TypedArrayPrototypeGetBuffer(error),
                         TypedArrayPrototypeGetByteOffset(error) + 1,
                         TypedArrayPrototypeGetByteLength(error) - 1);
    }

    let deserialize;
    function deserializeError(error) {
      deserialize ??= require('v8').deserialize;
      switch (error[0]) {
        case kSerializedError: {
          const { constructor, properties } = deserialize(error.subarray(1));
          const ctor = errors[constructor];
          ObjectDefineProperty(properties, SymbolToStringTag, {
            __proto__: null,
            value: { __proto__: null, value: 'Error', configurable: true },
            enumerable: true,
          });
          if ('cause' in properties && 'value' in properties.cause) {
            properties.cause.value = deserializeError(properties.cause.value);
          }
          return ObjectCreate(ctor.prototype, properties);
        }
        case kSerializedObject:
          return deserialize(error.subarray(1));
        case kInspectedError:
          return fromBuffer(error).toString('utf8');
        case kInspectedSymbol: {
          const buf = fromBuffer(error);
          return SymbolFor(StringPrototypeSubstring(buf.toString('utf8'), kSymbolStringLength, buf.length - 1));
        }
        case kCustomInspectedObject:
          return {
            __proto__: null,
            [customInspectSymbol]: () => fromBuffer(error).toString('utf8'),
          };
        case kCircularReference:
          return {
            __proto__: null,
            [customInspectSymbol]: () => '[Circular object]',
          };
      }
      require('assert').fail('This should not happen');
    }

    module.exports = { serializeError, deserializeError };
  },
});

const io = load("internal/worker/io");
io.readFolder = readFolder;
const worker = load("internal/worker");

function markAsUntransferable(object) {
  if (typeof object !== "object" && typeof object !== "function") return;
  if (object !== null) transferable.pinned.add(object);
}

function isMarkedAsUntransferable(object) {
  return transferable.isPinned(object);
}

function markAsUncloneable(object) {
  if (typeof object !== "object" && typeof object !== "function") return;
  if (object === null) return;
  const { modes, kCloneable } = transferable;
  modes.set(object, (modes.get(object) ?? 0) & ~kCloneable);
}

module.exports = {
  isInternalThread: worker.isInternalThread,
  isMainThread: worker.isMainThread,
  MessagePort: io.MessagePort,
  MessageChannel: io.MessageChannel,
  markAsUncloneable,
  markAsUntransferable,
  isMarkedAsUntransferable,
  moveMessagePortToContext: io.moveMessagePortToContext,
  receiveMessageOnPort: io.receiveMessageOnPort,
  resourceLimits: worker.resourceLimits,
  postMessageToThread: load("internal/worker/messaging").postMessageToThread,
  threadId: worker.threadId,
  threadName: worker.threadName,
  SHARE_ENV: worker.SHARE_ENV,
  Worker: worker.Worker,
  parentPort: null,
  workerData: null,
  BroadcastChannel: io.BroadcastChannel,
  get locks() {
    return internal.find("internal/locks").locks;
  },
  setEnvironmentData: worker.setEnvironmentData,
  getEnvironmentData: worker.getEnvironmentData,
};
