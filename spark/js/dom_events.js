"use strict";

// the dom's events: node's lib/internal/event_target.js and
// lib/internal/abort_controller.js, and a MessageEvent, which node gets from
// undici

const internal = require("spark:internal");
const { transferable } = internal;
const { validateObject } = internal.load("internal/validators");
const { codes } = internal.load("internal/errors");

const { startedAt } = require("spark:loop");

const load = internal.port(require, {
  "internal/event_target": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayFrom,
      ArrayPrototypeReduce,
      Boolean,
      Error,
      FunctionPrototypeCall,
      NumberIsInteger,
      ObjectAssign,
      ObjectDefineProperties,
      ObjectDefineProperty,
      ObjectGetOwnPropertyDescriptor,
      ReflectApply,
      SafeFinalizationRegistry,
      SafeMap,
      SafeSet,
      SafeWeakMap,
      SafeWeakRef,
      SafeWeakSet,
      String,
      Symbol,
      SymbolFor,
      SymbolToStringTag,
    } = primordials;

    const {
      codes: {
        ERR_EVENT_RECURSION,
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_THIS,
        ERR_MISSING_ARGS,
      },
    } = require('internal/errors');
    const {
      validateAbortSignal,
      validateObject,
      validateString,
      validateThisInternalField,
      kValidateObjectAllowObjects,
    } = require('internal/validators');

    const {
      customInspectSymbol,
      kEmptyObject,
      kEnumerableProperty,
    } = require('internal/util');
    const { inspect } = require('util');
    const webidl = require('internal/webidl');

    const kIsEventTarget = SymbolFor('nodejs.event_target');
    const kIsNodeEventTarget = Symbol('kIsNodeEventTarget');

    const EventEmitter = require('events');
    const {
      kMaxEventTargetListeners,
      kMaxEventTargetListenersWarned,
    } = EventEmitter;

    const kEvents = Symbol('kEvents');
    const kIsBeingDispatched = Symbol('kIsBeingDispatched');
    const kStop = Symbol('kStop');
    const kTarget = Symbol('kTarget');
    const kHandlers = Symbol('kHandlers');
    const kWeakHandler = Symbol('kWeak');
    const kResistStopPropagation = Symbol('kResistStopPropagation');

    const kHybridDispatch = SymbolFor('nodejs.internal.kHybridDispatch');
    const kRemoveWeakListenerHelper = Symbol('kRemoveWeakListenerHelper');
    const kCreateEvent = Symbol('kCreateEvent');
    const kNewListener = Symbol('kNewListener');
    const kRemoveListener = Symbol('kRemoveListener');
    const kIsNodeStyleListener = Symbol('kIsNodeStyleListener');
    const kTrustEvent = Symbol('kTrustEvent');

    const { now } = require('internal/perf/utils');

    const kType = Symbol('type');
    const kDetail = Symbol('detail');
    const kInPassiveListener = Symbol('kInPassiveListener');

    const isTrustedSet = new SafeWeakSet();
    const isTrusted = ObjectGetOwnPropertyDescriptor({
      get isTrusted() {
        return isTrustedSet.has(this);
      },
    }, 'isTrusted').get;

    const isTrustedDescriptor = {
      __proto__: null,
      configurable: false,
      enumerable: true,
      get: isTrusted,
    };

    function isEvent(value) {
      return typeof value?.[kType] === 'string';
    }

    class Event {
      #cancelable = false;
      #bubbles = false;
      #composed = false;
      #defaultPrevented = false;
      #timestamp = now();
      #propagationStopped = false;

      constructor(type, options = undefined) {
        if (arguments.length === 0)
          throw new ERR_MISSING_ARGS('type');
        if (options != null)
          validateObject(options, 'options');
        this.#bubbles = !!options?.bubbles;
        this.#cancelable = !!options?.cancelable;
        this.#composed = !!options?.composed;

        this[kType] = `${type}`;
        if (options?.[kTrustEvent]) {
          isTrustedSet.add(this);
        }

        this[kTarget] = null;
        this[kIsBeingDispatched] = false;
        this[kInPassiveListener] = false;
      }

      initEvent(type, bubbles = false, cancelable = false) {
        if (arguments.length === 0)
          throw new ERR_MISSING_ARGS('type');

        if (this[kIsBeingDispatched]) {
          return;
        }
        this[kType] = `${type}`;
        this.#bubbles = !!bubbles;
        this.#cancelable = !!cancelable;
      }

      [customInspectSymbol](depth, options) {
        if (!isEvent(this))
          throw new ERR_INVALID_THIS('Event');
        const name = this.constructor.name;
        if (depth < 0)
          return name;

        const opts = ObjectAssign({}, options, {
          depth: NumberIsInteger(options.depth) ? options.depth - 1 : options.depth,
        });

        return `${name} ${inspect({
          type: this[kType],
          defaultPrevented: this.#defaultPrevented,
          cancelable: this.#cancelable,
          timeStamp: this.#timestamp,
        }, opts)}`;
      }

      stopImmediatePropagation() {
        if (!isEvent(this))
          throw new ERR_INVALID_THIS('Event');

        this.stopPropagation();
        this[kStop] = true;
      }

      preventDefault() {
        if (!isEvent(this))
          throw new ERR_INVALID_THIS('Event');
        if (!this.#cancelable || this[kInPassiveListener]) return;
        this.#defaultPrevented = true;
      }

      get target() {
        if (!isEvent(this))
          throw new ERR_INVALID_THIS('Event');
        return this[kTarget];
      }

      get currentTarget() {
        if (!isEvent(this))
          throw new ERR_INVALID_THIS('Event');
        return this[kIsBeingDispatched] ? this[kTarget] : null;
      }

      get srcElement() {
        if (!isEvent(this))
          throw new ERR_INVALID_THIS('Event');
        return this[kTarget];
      }

      get type() {
        if (!isEvent(this))
          throw new ERR_INVALID_THIS('Event');
        return this[kType];
      }

      get cancelable() {
        if (!isEvent(this))
          throw new ERR_INVALID_THIS('Event');
        return this.#cancelable;
      }

      get defaultPrevented() {
        if (!isEvent(this))
          throw new ERR_INVALID_THIS('Event');
        return this.#cancelable && this.#defaultPrevented;
      }

      get timeStamp() {
        if (!isEvent(this))
          throw new ERR_INVALID_THIS('Event');
        return this.#timestamp;
      }

      composedPath() {
        if (!isEvent(this))
          throw new ERR_INVALID_THIS('Event');
        return this[kIsBeingDispatched] ? [this[kTarget]] : [];
      }

      get returnValue() {
        if (!isEvent(this))
          throw new ERR_INVALID_THIS('Event');
        return !this.#cancelable || !this.#defaultPrevented;
      }

      set returnValue(value) {
        if (!isEvent(this))
          throw new ERR_INVALID_THIS('Event');

        if (!value) {
          if (!this.#cancelable || this[kInPassiveListener]) return;
          this.#defaultPrevented = true;
        }
      }

      get bubbles() {
        if (!isEvent(this))
          throw new ERR_INVALID_THIS('Event');
        return this.#bubbles;
      }

      get composed() {
        if (!isEvent(this))
          throw new ERR_INVALID_THIS('Event');
        return this.#composed;
      }

      get eventPhase() {
        if (!isEvent(this))
          throw new ERR_INVALID_THIS('Event');
        return this[kIsBeingDispatched] ? Event.AT_TARGET : Event.NONE;
      }

      get cancelBubble() {
        if (!isEvent(this))
          throw new ERR_INVALID_THIS('Event');
        return this.#propagationStopped;
      }

      set cancelBubble(value) {
        if (!isEvent(this))
          throw new ERR_INVALID_THIS('Event');
        if (value) {
          this.#propagationStopped = true;
        }
      }

      stopPropagation() {
        if (!isEvent(this))
          throw new ERR_INVALID_THIS('Event');
        this.#propagationStopped = true;
      }
    }

    ObjectDefineProperties(
      Event.prototype, {
        [SymbolToStringTag]: {
          __proto__: null,
          writable: false,
          enumerable: false,
          configurable: true,
          value: 'Event',
        },
        initEvent: kEnumerableProperty,
        stopImmediatePropagation: kEnumerableProperty,
        preventDefault: kEnumerableProperty,
        target: kEnumerableProperty,
        currentTarget: kEnumerableProperty,
        srcElement: kEnumerableProperty,
        type: kEnumerableProperty,
        cancelable: kEnumerableProperty,
        defaultPrevented: kEnumerableProperty,
        timeStamp: kEnumerableProperty,
        composedPath: kEnumerableProperty,
        returnValue: kEnumerableProperty,
        bubbles: kEnumerableProperty,
        composed: kEnumerableProperty,
        eventPhase: kEnumerableProperty,
        cancelBubble: kEnumerableProperty,
        stopPropagation: kEnumerableProperty,

        isTrusted: isTrustedDescriptor,
      });

    const staticProps = ['NONE', 'CAPTURING_PHASE', 'AT_TARGET', 'BUBBLING_PHASE'];

    ObjectDefineProperties(
      Event,
      ArrayPrototypeReduce(staticProps, (result, staticProp, index = 0) => {
        result[staticProp] = {
          __proto__: null,
          writable: false,
          configurable: false,
          enumerable: true,
          value: index,
        };
        return result;
      }, {}),
    );

    function isCustomEvent(value) {
      return isEvent(value) && (value?.[kDetail] !== undefined);
    }

    class CustomEvent extends Event {

      constructor(type, options = kEmptyObject) {
        if (arguments.length === 0)
          throw new ERR_MISSING_ARGS('type');
        super(type, options);
        this[kDetail] = options?.detail ?? null;
      }

      get detail() {
        if (!isCustomEvent(this))
          throw new ERR_INVALID_THIS('CustomEvent');
        return this[kDetail];
      }
    }

    ObjectDefineProperties(CustomEvent.prototype, {
      [SymbolToStringTag]: {
        __proto__: null,
        writable: false,
        enumerable: false,
        configurable: true,
        value: 'CustomEvent',
      },
      detail: kEnumerableProperty,
    });

    let weakListenersState = null;

    let objectToWeakListenerMap = null;
    function weakListeners() {
      weakListenersState ??= new SafeFinalizationRegistry(
        ({ eventTarget, listener, eventType }) => eventTarget.deref()?.[kRemoveWeakListenerHelper](eventType, listener),
      );
      objectToWeakListenerMap ??= new SafeWeakMap();
      return { registry: weakListenersState, map: objectToWeakListenerMap };
    }

    const kFlagOnce = 1 << 0;
    const kFlagCapture = 1 << 1;
    const kFlagPassive = 1 << 2;
    const kFlagNodeStyle = 1 << 3;
    const kFlagWeak = 1 << 4;
    const kFlagRemoved = 1 << 5;
    const kFlagResistStopPropagation = 1 << 6;

    class Listener {
      constructor(eventTarget, eventType, previous, listener, once, capture, passive,
                  isNodeStyleListener, weak, resistStopPropagation) {
        this.next = undefined;
        if (previous !== undefined)
          previous.next = this;
        this.previous = previous;
        this.listener = listener;

        let flags = 0b0;
        if (once)
          flags |= kFlagOnce;
        if (capture)
          flags |= kFlagCapture;
        if (passive)
          flags |= kFlagPassive;
        if (isNodeStyleListener)
          flags |= kFlagNodeStyle;
        if (weak)
          flags |= kFlagWeak;
        if (resistStopPropagation)
          flags |= kFlagResistStopPropagation;
        this.flags = flags;

        this.removed = false;

        if (this.weak) {
          this.callback = new SafeWeakRef(listener);
          weakListeners().registry.register(listener, {
            __proto__: null,

            eventTarget: new SafeWeakRef(eventTarget),
            listener: this,
            eventType,
          }, this);

          this.weakKeyRef = new SafeWeakRef(weak);
          let retained = weakListeners().map.get(weak);
          if (retained === undefined) {
            retained = new SafeSet();
            weakListeners().map.set(weak, retained);
          }
          retained.add(listener);
          this.listener = this.callback;
        } else if (typeof listener === 'function') {
          this.callback = listener;
          this.listener = listener;
        } else {
          this.callback = async (...args) => {
            if (listener.handleEvent)
              await ReflectApply(listener.handleEvent, listener, args);
          };
          this.listener = listener;
        }
      }

      get once() {
        return Boolean(this.flags & kFlagOnce);
      }
      get capture() {
        return Boolean(this.flags & kFlagCapture);
      }
      get passive() {
        return Boolean(this.flags & kFlagPassive);
      }
      get isNodeStyleListener() {
        return Boolean(this.flags & kFlagNodeStyle);
      }
      get weak() {
        return Boolean(this.flags & kFlagWeak);
      }
      get resistStopPropagation() {
        return Boolean(this.flags & kFlagResistStopPropagation);
      }
      get removed() {
        return Boolean(this.flags & kFlagRemoved);
      }
      set removed(value) {
        if (value)
          this.flags |= kFlagRemoved;
        else
          this.flags &= ~kFlagRemoved;
      }

      same(listener, capture) {
        const myListener = this.weak ? this.listener.deref() : this.listener;
        return myListener === listener && this.capture === capture;
      }

      remove() {
        if (this.previous !== undefined)
          this.previous.next = this.next;
        if (this.next !== undefined)
          this.next.previous = this.previous;
        this.removed = true;
        if (this.weak) {
          weakListeners().registry.unregister(this);
          const weakKey = this.weakKeyRef?.deref();
          const listener = this.callback?.deref();
          if (weakKey !== undefined && listener !== undefined) {
            const retained = weakListeners().map.get(weakKey);
            if (retained !== undefined) {
              retained.delete(listener);
              if (retained.size === 0)
                weakListeners().map.delete(weakKey);
            }
          }
        }
      }
    }

    function initEventTarget(self) {
      self[kEvents] = undefined;
      self[kMaxEventTargetListeners] = EventEmitter.defaultMaxListeners;
      self[kMaxEventTargetListenersWarned] = false;
      self[kHandlers] = undefined;
    }

    function getEventsMap(self) {
      if (self[kEvents] === undefined)
        self[kEvents] = new SafeMap();
      return self[kEvents];
    }

    class EventTarget {

      static [kIsEventTarget] = true;

      constructor() {
        initEventTarget(this);
      }

      [kNewListener](size, type, listener, once, capture, passive, weak) {
        if (this[kMaxEventTargetListeners] > 0 &&
            size > this[kMaxEventTargetListeners] &&
            !this[kMaxEventTargetListenersWarned]) {
          this[kMaxEventTargetListenersWarned] = true;

          const w = new Error('Possible EventTarget memory leak detected. ' +
                              `${size} ${type} listeners ` +
                              `added to ${inspect(this, { depth: -1 })}. MaxListeners is ${this[kMaxEventTargetListeners]}. Use ` +
                              'events.setMaxListeners() to increase limit');
          w.name = 'MaxListenersExceededWarning';
          w.target = this;
          w.type = type;
          w.count = size;
          process.emitWarning(w);
        }
      }
      [kRemoveListener](size, type, listener, capture) {}

      addEventListener(type, listener, options = kEmptyObject) {
        if (!isEventTarget(this))
          throw new ERR_INVALID_THIS('EventTarget');
        if (arguments.length < 2)
          throw new ERR_MISSING_ARGS('type', 'listener');

        let once = false;
        let capture = false;
        let passive = false;
        let isNodeStyleListener = false;
        let weak = false;
        let resistStopPropagation = false;

        if (options !== kEmptyObject) {

          options = validateEventListenerOptions(options);

          once = options.once;
          capture = options.capture;
          passive = options.passive;
          isNodeStyleListener = options.isNodeStyleListener;
          weak = options.weak;
          resistStopPropagation = options.resistStopPropagation;

          const signal = options.signal;

          validateAbortSignal(signal, 'options.signal');

          if (signal) {
            if (signal.aborted) {
              return;
            }
            signal.addEventListener('abort', () => {
              this.removeEventListener(type, listener, options);
            }, { __proto__: null, once: true, [kWeakHandler]: this, [kResistStopPropagation]: true });
          }
        }

        if (!validateEventListener(listener)) {

          const w = new Error(`addEventListener called with ${listener}` +
                              ' which has no effect.');
          w.name = 'AddEventListenerArgumentTypeWarning';
          w.target = this;
          w.type = type;
          process.emitWarning(w);
          return;
        }

        type = webidl.converters.DOMString(type);

        const eventsMap = getEventsMap(this);
        let root = eventsMap.get(type);

        if (root === undefined) {
          root = { size: 1, next: undefined, resistStopPropagation: Boolean(resistStopPropagation) };

          new Listener(this, type, root, listener, once, capture, passive,
                       isNodeStyleListener, weak, resistStopPropagation);
          this[kNewListener](
            root.size,
            type,
            listener,
            once,
            capture,
            passive,
            weak);
          eventsMap.set(type, root);
          return;
        }

        let handler = root.next;
        let previous = root;

        while (handler !== undefined && !handler.same(listener, capture)) {
          previous = handler;
          handler = handler.next;
        }

        if (handler !== undefined) {
          return;
        }

        new Listener(this, type, previous, listener, once, capture, passive,
                     isNodeStyleListener, weak, resistStopPropagation);
        root.size++;
        root.resistStopPropagation ||= Boolean(resistStopPropagation);
        this[kNewListener](root.size, type, listener, once, capture, passive, weak);
      }

      removeEventListener(type, listener, options = kEmptyObject) {
        if (!isEventTarget(this))
          throw new ERR_INVALID_THIS('EventTarget');
        if (arguments.length < 2)
          throw new ERR_MISSING_ARGS('type', 'listener');
        if (!validateEventListener(listener))
          return;

        type = webidl.converters.DOMString(type);

        const capture = typeof options === 'boolean' ?
          options : options?.capture === true;

        if (this[kEvents] === undefined)
          return;

        const root = this[kEvents].get(type);
        if (root === undefined || root.next === undefined)
          return;

        let handler = root.next;
        while (handler !== undefined) {
          if (handler.same(listener, capture)) {
            handler.remove();
            root.size--;
            if (root.size === 0)
              this[kEvents].delete(type);
            this[kRemoveListener](root.size, type, listener, capture);
            break;
          }
          handler = handler.next;
        }
      }

      [kRemoveWeakListenerHelper](type, listener) {
        if (this[kEvents] === undefined)
          return;

        const root = this[kEvents].get(type);
        if (root === undefined || root.next === undefined)
          return;

        const capture = listener.capture === true;

        let handler = root.next;
        while (handler !== undefined) {
          if (handler === listener) {
            handler.remove();
            root.size--;
            if (root.size === 0)
              this[kEvents].delete(type);

            this[kRemoveListener](root.size, type, undefined, capture);
            break;
          }
          handler = handler.next;
        }
      }

      dispatchEvent(event) {
        if (!isEventTarget(this))
          throw new ERR_INVALID_THIS('EventTarget');
        if (arguments.length < 1)
          throw new ERR_MISSING_ARGS('event');

        if (!(event instanceof Event))
          throw new ERR_INVALID_ARG_TYPE('event', 'Event', event);

        if (event[kIsBeingDispatched])
          throw new ERR_EVENT_RECURSION(event.type);

        this[kHybridDispatch](event, event.type, event);
        return event.defaultPrevented !== true;
      }

      [kHybridDispatch](nodeValue, type, event) {
        if (event !== undefined) {
          event[kTarget] = this;
          event[kIsBeingDispatched] = true;
        }

        const root = this[kEvents]?.get(type);
        if (root === undefined || root.next === undefined) {
          if (event !== undefined)
            event[kIsBeingDispatched] = false;
          return true;
        }

        let handler = root.next;
        let next;

        while (handler !== undefined &&
               (root.resistStopPropagation || handler.passive || event?.[kStop] !== true)) {

          next = handler.next;

          if (handler.removed || (event?.[kStop] === true && !handler.resistStopPropagation)) {

            handler = next;
            continue;
          }
          if (handler.once) {
            handler.remove();
            root.size--;
            const { listener, capture } = handler;
            this[kRemoveListener](root.size, type, listener, capture);
          }

          let arg;
          try {
            if (handler.isNodeStyleListener) {
              arg = nodeValue;
            } else {
              if (event === undefined) {
                event = this[kCreateEvent](nodeValue, type);
                event[kTarget] = this;
                event[kIsBeingDispatched] = true;
              }
              arg = event;
            }
            const callback = handler.weak ?
              handler.callback.deref() : handler.callback;
            let result;
            if (callback) {
              if (handler.passive && !handler.isNodeStyleListener) {
                arg[kInPassiveListener] = true;
              }
              result = FunctionPrototypeCall(callback, this, arg);
              if (!handler.isNodeStyleListener) {
                arg[kIsBeingDispatched] = false;
              }
            }
            if (result !== undefined && result !== null)
              addCatch(result);
          } catch (err) {
            emitUncaughtException(err);
          } finally {
            if (arg?.[kInPassiveListener])
              arg[kInPassiveListener] = false;
          }

          handler = next;
        }

        if (event !== undefined)
          event[kIsBeingDispatched] = false;
      }

      [kCreateEvent](nodeValue, type) {
        return new CustomEvent(type, { detail: nodeValue });
      }
      [customInspectSymbol](depth, options) {
        const name = this.constructor.name;
        if (depth < 0)
          return name;

        const opts = ObjectAssign({}, options, {
          depth: NumberIsInteger(options.depth) ? options.depth - 1 : options.depth,
        });

        return `${name} ${inspect({}, opts)}`;
      }
    }

    ObjectDefineProperties(EventTarget.prototype, {
      addEventListener: kEnumerableProperty,
      removeEventListener: kEnumerableProperty,
      dispatchEvent: kEnumerableProperty,
      [SymbolToStringTag]: {
        __proto__: null,
        writable: false,
        enumerable: false,
        configurable: true,
        value: 'EventTarget',
      },
    });

    function initNodeEventTarget(self) {
      initEventTarget(self);
    }

    class NodeEventTarget extends EventTarget {
      static [kIsNodeEventTarget] = true;
      static defaultMaxListeners = 10;

      constructor() {
        super();
        initNodeEventTarget(this);
      }

      setMaxListeners(n) {
        if (!isNodeEventTarget(this))
          throw new ERR_INVALID_THIS('NodeEventTarget');
        EventEmitter.setMaxListeners(n, this);
      }

      getMaxListeners() {
        if (!isNodeEventTarget(this))
          throw new ERR_INVALID_THIS('NodeEventTarget');
        return this[kMaxEventTargetListeners];
      }

      eventNames() {
        if (!isNodeEventTarget(this))
          throw new ERR_INVALID_THIS('NodeEventTarget');
        if (this[kEvents] === undefined)
          return [];
        return ArrayFrom(this[kEvents].keys());
      }

      listenerCount(type) {
        if (!isNodeEventTarget(this))
          throw new ERR_INVALID_THIS('NodeEventTarget');
        if (this[kEvents] === undefined)
          return 0;
        const root = this[kEvents].get(String(type));
        return root !== undefined ? root.size : 0;
      }

      off(type, listener, options) {
        if (!isNodeEventTarget(this))
          throw new ERR_INVALID_THIS('NodeEventTarget');
        this.removeEventListener(type, listener, options);
        return this;
      }

      removeListener(type, listener, options) {
        if (!isNodeEventTarget(this))
          throw new ERR_INVALID_THIS('NodeEventTarget');
        this.removeEventListener(type, listener, options);
        return this;
      }

      on(type, listener) {
        if (!isNodeEventTarget(this))
          throw new ERR_INVALID_THIS('NodeEventTarget');
        this.addEventListener(type, listener, { [kIsNodeStyleListener]: true });
        return this;
      }

      addListener(type, listener) {
        if (!isNodeEventTarget(this))
          throw new ERR_INVALID_THIS('NodeEventTarget');
        this.addEventListener(type, listener, { [kIsNodeStyleListener]: true });
        return this;
      }

      emit(type, arg) {
        if (!isNodeEventTarget(this))
          throw new ERR_INVALID_THIS('NodeEventTarget');
        validateString(type, 'type');
        const hadListeners = this.listenerCount(type) > 0;
        this[kHybridDispatch](arg, type);
        return hadListeners;
      }

      once(type, listener) {
        if (!isNodeEventTarget(this))
          throw new ERR_INVALID_THIS('NodeEventTarget');
        this.addEventListener(type, listener,
                              { once: true, [kIsNodeStyleListener]: true });
        return this;
      }

      removeAllListeners(type) {
        if (!isNodeEventTarget(this))
          throw new ERR_INVALID_THIS('NodeEventTarget');
        if (this[kEvents] === undefined)
          return this;
        if (type !== undefined)
          this[kEvents].delete(String(type));
        else
          this[kEvents].clear();

        return this;
      }
    }

    ObjectDefineProperties(NodeEventTarget.prototype, {
      setMaxListeners: kEnumerableProperty,
      getMaxListeners: kEnumerableProperty,
      eventNames: kEnumerableProperty,
      listenerCount: kEnumerableProperty,
      off: kEnumerableProperty,
      removeListener: kEnumerableProperty,
      on: kEnumerableProperty,
      addListener: kEnumerableProperty,
      once: kEnumerableProperty,
      emit: kEnumerableProperty,
      removeAllListeners: kEnumerableProperty,
    });

    function validateEventListener(listener) {
      if (typeof listener === 'function' ||
          typeof listener?.handleEvent === 'function') {
        return true;
      }

      if (listener == null)
        return false;

      if (typeof listener === 'object') {

        return true;
      }

      throw new ERR_INVALID_ARG_TYPE('listener', 'EventListener', listener);
    }

    function validateEventListenerOptions(options) {
      if (typeof options === 'boolean')
        return { capture: options };

      if (options === null)
        return kEmptyObject;
      validateObject(options, 'options', kValidateObjectAllowObjects);
      return {
        once: Boolean(options.once),
        capture: Boolean(options.capture),
        passive: Boolean(options.passive),
        signal: options.signal,
        weak: options[kWeakHandler],
        resistStopPropagation: options[kResistStopPropagation] ?? false,
        isNodeStyleListener: Boolean(options[kIsNodeStyleListener]),
      };
    }

    function isEventTarget(obj) {
      return obj?.constructor?.[kIsEventTarget];
    }

    function isNodeEventTarget(obj) {
      return obj?.constructor?.[kIsNodeEventTarget];
    }

    function addCatch(promise) {
      const then = promise.then;
      if (typeof then === 'function') {
        FunctionPrototypeCall(then, promise, undefined, function(err) {

          emitUncaughtException(err);
        });
      }
    }

    function emitUncaughtException(err) {
      process.nextTick(() => { throw err; });
    }

    function makeEventHandler(handler) {

      function eventHandler(...args) {
        if (typeof eventHandler.handler !== 'function') {
          return;
        }
        return ReflectApply(eventHandler.handler, this, args);
      }
      eventHandler.handler = handler;
      return eventHandler;
    }

    function defineEventHandler(emitter, name, event = name) {

      const propName = `on${name}`;
      function get() {
        validateThisInternalField(this, kHandlers, 'EventTarget');
        return this[kHandlers]?.get(event)?.handler ?? null;
      }
      ObjectDefineProperty(get, 'name', {
        __proto__: null,
        value: `get ${propName}`,
      });

      function set(value) {
        validateThisInternalField(this, kHandlers, 'EventTarget');

        if (typeof value !== 'function' &&
            (typeof value !== 'object' || value === null)) {
          value = null;
        }
        if (this[kHandlers] === undefined)
          this[kHandlers] = new SafeMap();
        let wrappedHandler = this[kHandlers].get(event);
        if (wrappedHandler) {
          const eventsMap = getEventsMap(this);
          if (typeof wrappedHandler.handler === 'function') {
            const root = eventsMap.get(event);
            if (root !== undefined) {
              root.size--;
              this[kRemoveListener](root.size, event, wrappedHandler.handler, false);
            }
          }
          wrappedHandler.handler = value;
          if (typeof wrappedHandler.handler === 'function') {
            const root = eventsMap.get(event);
            if (root !== undefined) {
              root.size++;
              this[kNewListener](root.size, event, value, false, false, false, false);
            } else {

              this.addEventListener(event, wrappedHandler);
            }
          }
        } else {
          wrappedHandler = makeEventHandler(value);
          this.addEventListener(event, wrappedHandler);
        }
        this[kHandlers].set(event, wrappedHandler);
      }
      ObjectDefineProperty(set, 'name', {
        __proto__: null,
        value: `set ${propName}`,
      });

      ObjectDefineProperty(emitter, propName, {
        __proto__: null,
        get,
        set,
        configurable: true,
        enumerable: true,
      });
    }

    module.exports = {
      Event,
      CustomEvent,
      EventTarget,
      NodeEventTarget,
      defineEventHandler,
      initEventTarget,
      initNodeEventTarget,
      kCreateEvent,
      kNewListener,
      kTrustEvent,
      kRemoveListener,
      kEvents,
      kIsBeingDispatched,
      kTarget,
      kWeakHandler,
      kResistStopPropagation,
      isEventTarget,
    };
  },

  "internal/abort_controller": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypePush,
      ObjectAssign,
      ObjectDefineProperties,
      ObjectDefineProperty,
      ObjectSetPrototypeOf,
      PromiseResolve,
      PromiseWithResolvers,
      SafeFinalizationRegistry,
      SafeSet,
      SafeWeakRef,
      Symbol,
      SymbolToStringTag,
    } = primordials;

    const {
      defineEventHandler,
      EventTarget,
      Event,
      kTrustEvent,
      kNewListener,
      kRemoveListener,
      kResistStopPropagation,
      kWeakHandler,
    } = require('internal/event_target');
    const { kMaxEventTargetListeners } = require('events');
    const {
      customInspectSymbol,
      kEmptyObject,
      kEnumerableProperty,
    } = require('internal/util');
    const { inspect } = require('internal/util/inspect');
    const {
      codes: {
        ERR_ILLEGAL_CONSTRUCTOR,
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_THIS,
      },
    } = require('internal/errors');
    const {
      converters,
      createInterfaceConverter,
      createSequenceConverter,
    } = require('internal/webidl');

    const {
      validateObject,
      validateUint32,
      kValidateObjectAllowObjects,
    } = require('internal/validators');

    const {
      DOMException,
    } = internalBinding('messaging');

    const {
      clearTimeout,
      setTimeout,
    } = require('timers');
    const assert = require('internal/assert');

    const {
      kDeserialize,
      kTransfer,
      kTransferList,
      markTransferMode,
    } = require('internal/worker/js_transferable');

    let _MessageChannel;

    const kDontThrowSymbol = Symbol('kDontThrowSymbol');

    function lazyMessageChannel() {
      _MessageChannel ??= require('internal/worker/io').MessageChannel;
      return new _MessageChannel();
    }

    const clearTimeoutRegistry = new SafeFinalizationRegistry(clearTimeout);
    const dependantSignalsCleanupRegistry = new SafeFinalizationRegistry(
      ({ sourceSignalRef, dependantSignalRef, sourceSignalsCleanupToken }) => {
        sourceSignalsCleanupRegistry.unregister(sourceSignalsCleanupToken);

        const sourceSignal = sourceSignalRef.deref();
        if (sourceSignal === undefined) {
          return;
        }
        sourceSignal[kDependantSignals].delete(dependantSignalRef);
      });

    const gcPersistentSignals = new SafeSet();

    const sourceSignalsCleanupRegistry = new SafeFinalizationRegistry(({ sourceSignalRef, composedSignalRef }) => {
      const composedSignal = composedSignalRef.deref();
      if (composedSignal !== undefined) {
        composedSignal[kSourceSignals].delete(sourceSignalRef);

        if (composedSignal[kSourceSignals].size === 0) {

          gcPersistentSignals.delete(composedSignal);
        }
      }
    });

    const kAborted = Symbol('kAborted');
    const kReason = Symbol('kReason');
    const kCloneData = Symbol('kCloneData');
    const kTimeout = Symbol('kTimeout');
    const kMakeTransferable = Symbol('kMakeTransferable');
    const kComposite = Symbol('kComposite');
    const kFollowing = Symbol('kFollowing');
    const kResultSignalWeakRef = Symbol('kResultSignalWeakRef');
    const kSourceSignals = Symbol('kSourceSignals');
    const kDependantSignals = Symbol('kDependantSignals');

    function customInspect(self, obj, depth, options) {
      if (depth < 0)
        return self;

      const opts = ObjectAssign({}, options, {
        depth: options.depth === null ? null : options.depth - 1,
      });

      return `${self.constructor.name} ${inspect(obj, opts)}`;
    }

    function validateThisAbortSignal(obj) {
      if (obj?.[kAborted] === undefined)
        throw new ERR_INVALID_THIS('AbortSignal');
    }

    function refreshCompositeSignal(signal) {
      if (!signal[kComposite] || signal[kAborted] || !signal[kSourceSignals]?.size) {
        return;
      }

      for (const sourceSignalWeakRef of signal[kSourceSignals]) {
        const sourceSignal = sourceSignalWeakRef.deref();
        if (sourceSignal === undefined) {
          signal[kSourceSignals].delete(sourceSignalWeakRef);
          continue;
        }

        if (sourceSignal[kAborted]) {
          abortSignal(signal, sourceSignal[kReason]);
          return;
        }
      }
    }

    function followCompositeSignal(signal) {
      if (signal[kFollowing] || signal[kAborted] || !signal[kSourceSignals]?.size) {
        return;
      }

      const resultSignalWeakRef = signal[kResultSignalWeakRef] ??= new SafeWeakRef(signal);

      for (const sourceSignalWeakRef of signal[kSourceSignals]) {
        const sourceSignal = sourceSignalWeakRef.deref();
        if (sourceSignal === undefined) {
          signal[kSourceSignals].delete(sourceSignalWeakRef);
          continue;
        }

        if (sourceSignal[kAborted]) {
          abortSignal(signal, sourceSignal[kReason]);
          return;
        }

        sourceSignal[kDependantSignals] ??= new SafeSet();
        sourceSignal[kDependantSignals].add(resultSignalWeakRef);
        dependantSignalsCleanupRegistry.register(signal, {
          sourceSignalRef: sourceSignalWeakRef,
          dependantSignalRef: resultSignalWeakRef,
          sourceSignalsCleanupToken: sourceSignalWeakRef,
        });
        sourceSignalsCleanupRegistry.register(sourceSignal, {
          sourceSignalRef: sourceSignalWeakRef,
          composedSignalRef: resultSignalWeakRef,
        }, sourceSignalWeakRef);
      }

      signal[kFollowing] = true;
    }

    function setWeakAbortSignalTimeout(weakRef, delay) {
      const timeout = setTimeout(() => {
        const signal = weakRef.deref();
        if (signal !== undefined) {
          clearTimeoutRegistry.unregister(signal);
          gcPersistentSignals.delete(signal);
          abortSignal(
            signal,
            new DOMException(
              'The operation was aborted due to timeout',
              'TimeoutError'));
        }
      }, delay);
      timeout.unref();
      return timeout;
    }

    class AbortSignal extends EventTarget {
      #brand;

      static {
        converters.AbortSignal = createInterfaceConverter(
          'AbortSignal',
          (value) => typeof value === 'object' && value !== null && #brand in value,
        );
      }

      constructor(dontThrowSymbol = undefined, init = kEmptyObject) {
        if (dontThrowSymbol !== kDontThrowSymbol) {
          throw new ERR_ILLEGAL_CONSTRUCTOR();
        }
        super();

        this[kMaxEventTargetListeners] = 0;
        const {
          aborted = false,
          reason = undefined,
          transferable = false,
          composite = false,
        } = init;
        this[kAborted] = aborted;
        this[kReason] = reason;
        this[kComposite] = composite;
        if (transferable) {
          markTransferMode(this, false, true);
        }
      }

      get aborted() {
        validateThisAbortSignal(this);
        refreshCompositeSignal(this);
        return !!this[kAborted];
      }

      get reason() {
        validateThisAbortSignal(this);
        refreshCompositeSignal(this);
        return this[kReason];
      }

      throwIfAborted() {
        validateThisAbortSignal(this);
        refreshCompositeSignal(this);
        if (this[kAborted]) {
          throw this[kReason];
        }
      }

      [customInspectSymbol](depth, options) {
        return customInspect(this, {
          aborted: this.aborted,
        }, depth, options);
      }

      static abort(
        reason = new DOMException('This operation was aborted', 'AbortError')) {
        return new AbortSignal(kDontThrowSymbol, { aborted: true, reason });
      }

      static timeout(delay) {
        validateUint32(delay, 'delay', false);
        const signal = new AbortSignal(kDontThrowSymbol);
        signal[kTimeout] = true;
        clearTimeoutRegistry.register(
          signal,
          setWeakAbortSignalTimeout(new SafeWeakRef(signal), delay),
          signal);
        return signal;
      }

      static any(signals) {
        const signalsArray = converters['sequence<AbortSignal>'](
          signals,
          { __proto__: null, context: 'signals' },
        );

        const resultSignal = new AbortSignal(kDontThrowSymbol, { composite: true });
        if (!signalsArray.length) {
          return resultSignal;
        }

        resultSignal[kSourceSignals] = new SafeSet();

        let hasTimeoutSignals = false;

        for (let i = 0; i < signalsArray.length; i++) {
          const signal = signalsArray[i];

          if (signal[kTimeout]) {
            hasTimeoutSignals = true;

            gcPersistentSignals.add(signal);
          }

          refreshCompositeSignal(signal);
          if (signal[kAborted]) {
            abortSignal(resultSignal, signal[kReason]);
            return resultSignal;
          }

          if (!signal[kComposite]) {
            const signalWeakRef = new SafeWeakRef(signal);
            resultSignal[kSourceSignals].add(signalWeakRef);
          } else if (!signal[kSourceSignals]) {
            continue;
          } else {
            for (const sourceSignalWeakRef of signal[kSourceSignals]) {
              const sourceSignal = sourceSignalWeakRef.deref();
              if (!sourceSignal) {
                continue;
              }
              assert(!sourceSignal[kComposite]);

              if (sourceSignal[kAborted]) {
                abortSignal(resultSignal, sourceSignal[kReason]);
                return resultSignal;
              }

              if (resultSignal[kSourceSignals].has(sourceSignalWeakRef)) {
                continue;
              }
              resultSignal[kSourceSignals].add(sourceSignalWeakRef);
            }
          }
        }

        if (hasTimeoutSignals && resultSignal[kSourceSignals].size > 0) {
          resultSignal[kTimeout] = true;
        }

        followCompositeSignal(resultSignal);

        return resultSignal;
      }

      [kNewListener](size, type, listener, once, capture, passive, weak) {
        super[kNewListener](size, type, listener, once, capture, passive, weak);

        if (this[kComposite] && type === 'abort' && !this.aborted && size === 1) {
          followCompositeSignal(this);
        }

        const isTimeoutOrNonEmptyCompositeSignal = this[kTimeout] || (this[kComposite] && this[kSourceSignals]?.size);
        if (isTimeoutOrNonEmptyCompositeSignal &&
            type === 'abort' &&
            !this.aborted &&
            !weak &&
            size === 1) {

          gcPersistentSignals.add(this);
        }
      }

      [kRemoveListener](size, type, listener, capture) {
        super[kRemoveListener](size, type, listener, capture);
        const isTimeoutOrNonEmptyCompositeSignal = this[kTimeout] || (this[kComposite] && this[kSourceSignals]?.size);
        if (isTimeoutOrNonEmptyCompositeSignal && type === 'abort' && size === 0) {
          gcPersistentSignals.delete(this);
        }
      }

      [kTransfer]() {
        validateThisAbortSignal(this);
        const aborted = this.aborted;
        if (aborted) {
          const reason = this.reason;
          return {
            data: { aborted, reason },
            deserializeInfo: 'internal/abort_controller:ClonedAbortSignal',
          };
        }

        const { port1, port2 } = this[kCloneData];
        this[kCloneData] = undefined;

        this.addEventListener('abort', () => {
          port1.postMessage(this.reason);
          port1.close();
        }, { once: true });

        return {
          data: { port: port2 },
          deserializeInfo: 'internal/abort_controller:ClonedAbortSignal',
        };
      }

      [kTransferList]() {
        if (!this.aborted) {
          const { port1, port2 } = lazyMessageChannel();
          port1.unref();
          port2.unref();
          this[kCloneData] = {
            port1,
            port2,
          };
          return [port2];
        }
        return [];
      }

      [kDeserialize]({ aborted, reason, port }) {
        if (aborted) {
          this[kAborted] = aborted;
          this[kReason] = reason;
          return;
        }

        port.onmessage = ({ data }) => {
          abortSignal(this, data);
          port.close();
          port.onmessage = undefined;
        };

        port.unref();
      }
    }

    converters['sequence<AbortSignal>'] = createSequenceConverter(converters.AbortSignal);

    function ClonedAbortSignal() {
      return new AbortSignal(kDontThrowSymbol, { transferable: true });
    }
    ClonedAbortSignal.prototype[kDeserialize] = () => {};

    ObjectDefineProperties(AbortSignal.prototype, {
      aborted: kEnumerableProperty,
    });

    ObjectDefineProperty(AbortSignal.prototype, SymbolToStringTag, {
      __proto__: null,
      writable: false,
      enumerable: false,
      configurable: true,
      value: 'AbortSignal',
    });

    defineEventHandler(AbortSignal.prototype, 'abort');

    function abortSignal(signal, reason) {

      if (signal[kAborted]) return;

      signal[kAborted] = true;
      signal[kReason] = reason;

      const dependentSignalsToAbort = ObjectSetPrototypeOf([], null);

      signal[kDependantSignals]?.forEach((s) => {
        const dependentSignal = s.deref();

        if (dependentSignal && !dependentSignal[kAborted]) {

          dependentSignal[kReason] = reason;
          dependentSignal[kAborted] = true;

          ArrayPrototypePush(dependentSignalsToAbort, dependentSignal);
        }
      });

      runAbort(signal);

      for (let i = 0; i < dependentSignalsToAbort.length; i++) {
        const dependentSignal = dependentSignalsToAbort[i];
        runAbort(dependentSignal);

        gcPersistentSignals.delete(dependentSignal);
      }

      gcPersistentSignals.delete(signal);

      if (signal[kComposite] && signal[kSourceSignals]) {
        signal[kSourceSignals].forEach((sourceWeakRef) => {
          const sourceSignal = sourceWeakRef.deref();
          if (sourceSignal) {
            gcPersistentSignals.delete(sourceSignal);
          }
        });
      }
    }

    function runAbort(signal) {
      const event = new Event('abort', {
        [kTrustEvent]: true,
      });
      signal.dispatchEvent(event);
    }

    class AbortController {
      #signal;

      get signal() {
        this.#signal ??= new AbortSignal(kDontThrowSymbol);

        return this.#signal;
      }

      abort(reason = new DOMException('This operation was aborted', 'AbortError')) {
        abortSignal(this.#signal ??= new AbortSignal(kDontThrowSymbol), reason);
      }

      [customInspectSymbol](depth, options) {
        return customInspect(this, {
          signal: this.signal,
        }, depth, options);
      }

      static [kMakeTransferable]() {
        const controller = new AbortController();
        controller.#signal = new AbortSignal(kDontThrowSymbol, { transferable: true });
        return controller;
      }
    }

    function transferableAbortSignal(signal) {
      if (signal?.[kAborted] === undefined)
        throw new ERR_INVALID_ARG_TYPE('signal', 'AbortSignal', signal);
      markTransferMode(signal, false, true);
      return signal;
    }

    function transferableAbortController() {
      return AbortController[kMakeTransferable]();
    }

    async function aborted(signal, resource) {
      converters.AbortSignal(signal, { __proto__: null, context: 'signal' });
      validateObject(resource, 'resource', kValidateObjectAllowObjects);
      if (signal.aborted)
        return PromiseResolve();
      const abortPromise = PromiseWithResolvers();
      const opts = { __proto__: null, [kWeakHandler]: resource, once: true, [kResistStopPropagation]: true };
      signal.addEventListener('abort', abortPromise.resolve, opts);
      return abortPromise.promise;
    }

    ObjectDefineProperties(AbortController.prototype, {
      signal: kEnumerableProperty,
      abort: kEnumerableProperty,
    });

    ObjectDefineProperty(AbortController.prototype, SymbolToStringTag, {
      __proto__: null,
      writable: false,
      enumerable: false,
      configurable: true,
      value: 'AbortController',
    });

    module.exports = {
      AbortController,
      AbortSignal,
      ClonedAbortSignal,
      abortSignal,
      aborted,
      transferableAbortSignal,
      transferableAbortController,
    };
  },
}, {
  util: () => internal.load("internal/util/inspect"),
  "internal/perf/utils": () => ({ now: () => native.now() - startedAt.clock }),
  "internal/deps/undici/undici": () => ({
    MessageEvent,
    get ErrorEvent() {
      return require("spark:websocket").ErrorEvent;
    },
    createFastMessageEvent,
  }),
});

const { Event, CustomEvent, EventTarget } = load("internal/event_target");
const { AbortController, AbortSignal } = load("internal/abort_controller");

const kFast = Symbol("kFast");

const unfit = (message) => new TypeError(`MessageEvent constructor: ${message}`);
const shown = (value) =>
  typeof value === "object" && value !== null
    ? internal.load("internal/util/inspect").inspect(value)
    : String(value);

function mustBePort(value, name) {
  if (value instanceof require("node:worker_threads").MessagePort) return;
  throw unfit(
    `Expected eventInitDict.${name} ("${shown(value)}") to be an instance of MessagePort.`,
  );
}

class MessageEvent extends Event {
  #given;

  constructor(type, init = {}) {
    if (type === kFast) {
      super(init.type, init);
      transferable.markTransferMode(this);
      this.#given = init;
      return;
    }
    if (arguments.length === 0) {
      throw new codes.ERR_MISSING_ARGS("type");
    }
    validateObject(init, "eventInitDict");
    super(type, init);
    transferable.markTransferMode(this);
    const {
      data = null,
      origin = "",
      lastEventId = "",
      source = null,
      ports = [],
    } = init;
    if (source !== null) mustBePort(source, "source");
    if (typeof ports?.[Symbol.iterator] !== "function") {
      throw unfit(`eventInitDict.ports (${shown(ports)}) is not iterable.`);
    }
    for (const port of ports) mustBePort(port, "ports");
    this.#given = {
      data,
      origin: `${origin}`,
      lastEventId: `${lastEventId}`,
      source,
      ports: [...ports],
    };
  }

  static fast(type, { data = null, origin = "", lastEventId = "", ports = [] }) {
    return new MessageEvent(kFast, {
      type,
      data,
      origin,
      lastEventId,
      source: null,
      ports,
    });
  }

  get data() {
    return this.#given.data;
  }

  get origin() {
    return this.#given.origin;
  }

  get lastEventId() {
    return this.#given.lastEventId;
  }

  get source() {
    return this.#given.source;
  }

  get ports() {
    const { ports } = this.#given;
    if (!Object.isFrozen(ports)) Object.freeze(ports);
    return ports;
  }
}

const createFastMessageEvent = MessageEvent.fast;
delete MessageEvent.fast;
for (const name of ["data", "origin", "lastEventId", "source", "ports"]) {
  Object.defineProperty(MessageEvent.prototype, name, { enumerable: true });
}
Object.defineProperty(MessageEvent.prototype, Symbol.toStringTag, {
  value: "MessageEvent",
  configurable: true,
});

module.exports = {
  Event,
  CustomEvent,
  EventTarget,
  AbortController,
  AbortSignal,
  MessageEvent,
  createFastMessageEvent,
  internals: load("internal/event_target"),
};
