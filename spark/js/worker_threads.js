"use strict";

// node's lib/worker_threads.js. Its ports and channels are node's own
// lib/internal/worker/io.js over the queues below. There's only this one
// thread, so Worker can't start another

const loop = require("spark:loop");
const internal = require("spark:internal");
const { AsyncWrap, makeCallback, transferable } = internal;
const { clone, movers } = require("spark:structured_clone");
const { DOMException } = require("spark:domexception");
const { codes } = internal.load("internal/errors");
const {
  oninit,
  handle_onclose: onclose,
  no_message_symbol: nothing,
} = internal.internalBinding("symbols");

const kHybridDispatch = Symbol.for("nodejs.internal.kHybridDispatch");
const kCurrentlyReceivingPorts = Symbol.for(
  "nodejs.internal.kCurrentlyReceivingPorts",
);

const making = Symbol("making");
// every port that isn't closed, oldest first
const open = new Set();
const closing = [];
// the open ports of each broadcast channel, by its name
const broadcasts = new Map();

function notConstructed() {
  const error = new TypeError("Constructor cannot be called");
  error.code = "ERR_CONSTRUCT_CALL_INVALID";
  return error;
}

// a queue outlives its port when the port moves
class Queue {
  messages = [];
  others = new Set();
  name = undefined;
}

class MessagePort {
  #queue;
  // false for one being made and one being closed, undefined once that's over
  #refed = false;
  #started = false;
  // node gives ports other prototypes than its native side does
  #wrap = new AsyncWrap();

  constructor(key, queue) {
    if (key !== making) throw notConstructed();
    this.#queue = queue;
    queue.port = this;
    open.add(this);
    this.#wrap.beginAsync("MESSAGEPORT", this);
    this.#refed = true;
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
    return true;
  }

  start() {
    if (this.#queue !== undefined) this.#started = true;
  }

  close() {
    const queue = this.#queue;
    if (queue === undefined) return;
    MessagePort.#leave(this, queue);
    for (const other of queue.others) {
      other.others.delete(queue);
      if (queue.name === undefined) other.ended = true;
    }
    queue.others.clear();
  }

  drain() {
    while (MessagePort.receive(this));
  }

  ref() {
    if (this.#queue !== undefined) this.#refed = true;
  }

  unref() {
    if (this.#queue !== undefined) this.#refed = false;
  }

  hasRef() {
    return this.#refed;
  }

  static #leave(port, queue) {
    port.#queue = undefined;
    open.delete(port);
    closing.push(() => {
      port.#refed = false;
      try {
        if (port[onclose]) makeCallback(port.#wrap, () => port[onclose](), []);
      } finally {
        port.#refed = undefined;
        port.#wrap.endAsync();
      }
    });
    if (queue.name !== undefined) broadcasts.get(queue.name)?.delete(queue);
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
    return (port.#started && queue.messages.length > 0) || queue.ended === true;
  }

  static take(port) {
    const message = port.#queue?.messages.shift();
    return message === undefined ? nothing : message.value;
  }

  // the port that carries on with this one's queue
  static move(port) {
    const queue = port.#queue;
    MessagePort.#leave(port, queue);
    return new MessagePort(making, queue);
  }

  static receive(port) {
    const queue = port.#queue;
    if (queue === undefined) return false;
    const message = queue.messages.shift();
    if (message === undefined) {
      if (queue.ended) port.close();
      return false;
    }
    makeCallback(port.#wrap, deliver, [port, message.value, message.ports, "message"]);
    return true;
  }
}

const { is: isPort, stop, take, receive, isReady, isClosed, holdsLoop, move } =
  MessagePort;
for (const name of Object.getOwnPropertyNames(MessagePort)) {
  if (typeof MessagePort[name] === "function") delete MessagePort[name];
}

function deliver(port, data, ports, type) {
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
  if (typeof options[Symbol.iterator] === "function") return [...options];
  const { transfer } = options;
  if (transfer === undefined || transfer === null) return [];
  if (!isObject(transfer) || typeof transfer[Symbol.iterator] !== "function") {
    throw invalid("Optional options.transfer argument must be an iterable");
  }
  return [...transfer];
}

function invalid(message) {
  const error = new TypeError(message);
  error.code = "ERR_INVALID_ARG_TYPE";
  return error;
}

movers.push({
  is: isPort,
  move,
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
  return new MessagePort(making, queue);
}

function checked(port) {
  if (!isPort(port)) {
    throw new codes.ERR_INVALID_ARG_TYPE("port", "MessagePort", port);
  }
  return port;
}

internal.addBinding("messaging", () => ({
  DOMException,
  MessagePort,
  MessageChannel,
  broadcastChannel,
  checkMessagePort: isPort,
  drainMessagePort(port) {
    if (isPort(port)) port.drain();
  },
  moveMessagePortToContext(port) {
    checked(port);
    if (isClosed(port)) throw new codes.ERR_CLOSED_MESSAGE_PORT();
    throw new codes.ERR_FEATURE_UNAVAILABLE_ON_PLATFORM("moveMessagePortToContext");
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

loop.addSource({
  step() {
    if (closing.length > 0) {
      closing.shift()();
      return true;
    }
    for (const port of open) {
      if (isReady(port)) {
        // to the back, so that one busy port can't starve the rest
        open.delete(port);
        open.add(port);
        receive(port);
        return true;
      }
    }
    return false;
  },
  wait() {
    if (closing.length > 0) return 0;
    for (const port of open) if (isReady(port)) return 0;
    return -1;
  },
  alive() {
    if (closing.length > 0) return true;
    for (const port of open) if (holdsLoop(port)) return true;
    return false;
  },
  resources: () =>
    [...open].filter(holdsLoop).map(() => "MessagePort"),
});

internal.addBinding("worker", () => ({
  isMainThread: true,
  isInternalThread: false,
  ownsProcessState: true,
  threadId: 0,
  threadName: "",
  resourceLimits: new Float64Array(4),
  getEnvMessagePort: () => undefined,
}));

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
}, {});

const io = load("internal/worker/io");
const EventEmitter = require("node:events");

class Worker extends EventEmitter {
  constructor(filename, options = {}) {
    super();
    throw new codes.ERR_FEATURE_UNAVAILABLE_ON_PLATFORM("Worker");
  }
}

const environmentData = new Map();

function setEnvironmentData(key, value) {
  if (value === undefined) environmentData.delete(key);
  else environmentData.set(key, value);
}

function getEnvironmentData(key) {
  return environmentData.get(key);
}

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

async function postMessageToThread(threadId) {
  if (threadId === 0) throw new codes.ERR_WORKER_MESSAGING_SAME_THREAD();
  throw new codes.ERR_WORKER_MESSAGING_FAILED();
}

module.exports = {
  isInternalThread: false,
  isMainThread: true,
  MessagePort: io.MessagePort,
  MessageChannel: io.MessageChannel,
  markAsUncloneable,
  markAsUntransferable,
  isMarkedAsUntransferable,
  moveMessagePortToContext: io.moveMessagePortToContext,
  receiveMessageOnPort: io.receiveMessageOnPort,
  resourceLimits: {},
  postMessageToThread,
  threadId: 0,
  threadName: "",
  SHARE_ENV: Symbol.for("nodejs.worker_threads.SHARE_ENV"),
  Worker,
  parentPort: null,
  workerData: null,
  BroadcastChannel: io.BroadcastChannel,
  setEnvironmentData,
  getEnvironmentData,
};
