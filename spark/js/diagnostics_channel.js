"use strict";

// node's lib/diagnostics_channel.js

const internal = require("spark:internal");

// node's native side publishes on a few channels. Nothing here does
internal.addBinding("diagnostics_channel", () => ({
  subscribers: new Uint32Array(1),
  getOrCreateChannelIndex: () => undefined,
  linkNativeChannel() {},
  notifyChannelActive() {},
  notifyChannelInactive() {},
}));

const load = internal.port(require, {
  "diagnostics_channel": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeAt,
      ArrayPrototypeIndexOf,
      ArrayPrototypePush,
      ArrayPrototypePushApply,
      ArrayPrototypeSlice,
      ArrayPrototypeSplice,
      ObjectDefineProperty,
      ObjectGetPrototypeOf,
      ObjectSetPrototypeOf,
      PromisePrototype,
      PromisePrototypeThen,
      ReflectApply,
      SafeFinalizationRegistry,
      SafeMap,
      SymbolDispose,
      SymbolHasInstance,
    } = primordials;

    const {
      aggregateTwoErrors,
      codes: {
        ERR_INVALID_ARG_TYPE,
      },
    } = require('internal/errors');
    const {
      validateFunction,
    } = require('internal/validators');

    const { triggerUncaughtException } = internalBinding('errors');

    const dc_binding = internalBinding('diagnostics_channel');

    const { WeakReference, kEmptyObject } = require('internal/util');
    const { isPromise } = require('internal/util/types');

    class WeakRefMap extends SafeMap {
      #finalizers = new SafeFinalizationRegistry((key) => {

        if (!this.has(key)) this.delete(key);
      });

      set(key, value) {
        this.#finalizers.register(value, key);
        return super.set(key, new WeakReference(value));
      }

      get(key) {
        return super.get(key)?.get();
      }

      has(key) {
        return !!this.get(key);
      }

      incRef(key) {
        return super.get(key)?.incRef();
      }

      decRef(key) {
        return super.get(key)?.decRef();
      }
    }

    function markActive(channel) {

      ObjectSetPrototypeOf(channel, ActiveChannel.prototype);
      channel._subscribers = [];
      channel._stores = new SafeMap();

      if (channel._index !== undefined)
        dc_binding.notifyChannelActive(channel._index);
    }

    function maybeMarkInactive(channel) {

      if (!channel._subscribers.length && !channel._stores.size) {

        if (channel._index !== undefined)
          dc_binding.notifyChannelInactive(channel._index);

        ObjectSetPrototypeOf(channel, Channel.prototype);
        channel._subscribers = undefined;
        channel._stores = undefined;
      }
    }

    function disposeStoreScopes(stack, error, hasError = false) {
      for (let i = stack.length - 1; i >= 0; i--) {
        try {
          stack[i][SymbolDispose]();
        } catch (err) {
          error = hasError ? aggregateTwoErrors(err, error) : err;
          hasError = true;
        }
      }

      if (hasError) throw error;
    }

    class RunStoresScope {
      #stack;

      constructor(activeChannel, data) {

        const stack = [];

        if (activeChannel._stores) {
          for (const entry of activeChannel._stores.entries()) {
            const store = entry[0];
            const transform = entry[1];

            let newContext = data;
            if (transform) {
              try {
                newContext = transform(data);
              } catch (err) {
                process.nextTick(() => {
                  triggerUncaughtException(err, false);
                });
                continue;
              }
            }

            try {
              ArrayPrototypePush(stack, store.withScope(newContext));
            } catch (err) {
              disposeStoreScopes(stack, err, true);
            }
          }
        }

        activeChannel.publish(data);

        this.#stack = stack;
      }

      [SymbolDispose]() {
        if (this.#stack !== undefined) {
          const stack = this.#stack;
          this.#stack = undefined;

          disposeStoreScopes(stack);
        }
      }
    }

    class ActiveChannel {
      subscribe(subscription) {
        validateFunction(subscription, 'subscription');
        this._subscribers = ArrayPrototypeSlice(this._subscribers);
        ArrayPrototypePush(this._subscribers, subscription);
        channels.incRef(this.name);
        if (this._index !== undefined) dc_binding.subscribers[this._index]++;
      }

      unsubscribe(subscription) {
        const index = ArrayPrototypeIndexOf(this._subscribers, subscription);
        if (index === -1) return false;

        const before = ArrayPrototypeSlice(this._subscribers, 0, index);
        const after = ArrayPrototypeSlice(this._subscribers, index + 1);
        this._subscribers = before;
        ArrayPrototypePushApply(this._subscribers, after);

        channels.decRef(this.name);
        if (this._index !== undefined) dc_binding.subscribers[this._index]--;
        maybeMarkInactive(this);

        return true;
      }

      bindStore(store, transform) {
        const replacing = this._stores.has(store);
        if (!replacing) {
          channels.incRef(this.name);
          if (this._index !== undefined) dc_binding.subscribers[this._index]++;
        }
        this._stores.set(store, transform);
      }

      unbindStore(store) {
        if (!this._stores.has(store)) {
          return false;
        }

        this._stores.delete(store);

        channels.decRef(this.name);
        if (this._index !== undefined) dc_binding.subscribers[this._index]--;
        maybeMarkInactive(this);

        return true;
      }

      get hasSubscribers() {
        return true;
      }

      publish(data) {
        const subscribers = this._subscribers;
        for (let i = 0; i < (subscribers?.length || 0); i++) {
          try {
            const onMessage = subscribers[i];
            onMessage(data, this.name);
          } catch (err) {
            process.nextTick(() => {
              triggerUncaughtException(err, false);
            });
          }
        }
      }

      withStoreScope(data) {
        return new RunStoresScope(this, data);
      }

      runStores(data, fn, thisArg, ...args) {
        const scope = this.withStoreScope(data);
        try {
          return ReflectApply(fn, thisArg, args);
        } finally {
          scope[SymbolDispose]();
        }
      }
    }

    class Channel {
      constructor(name) {
        this._subscribers = undefined;
        this._stores = undefined;
        this.name = name;
        this._index = undefined;

        channels.set(name, this);
      }

      static [SymbolHasInstance](instance) {
        const prototype = ObjectGetPrototypeOf(instance);
        return prototype === Channel.prototype ||
               prototype === ActiveChannel.prototype;
      }

      subscribe(subscription) {
        validateFunction(subscription, 'subscription');
        markActive(this);
        this.subscribe(subscription);
      }

      unsubscribe() {
        return false;
      }

      bindStore(store, transform) {
        markActive(this);
        this.bindStore(store, transform);
      }

      unbindStore() {
        return false;
      }

      get hasSubscribers() {
        return false;
      }

      publish() {}

      runStores(data, fn, thisArg, ...args) {
        return ReflectApply(fn, thisArg, args);
      }

      withStoreScope() {

        return {
          [SymbolDispose]() {},
        };
      }
    }

    const channels = new WeakRefMap();

    function channel(name) {
      const channel = channels.get(name);
      if (channel) return channel;

      if (typeof name !== 'string' && typeof name !== 'symbol') {
        throw new ERR_INVALID_ARG_TYPE('channel', ['string', 'symbol'], name);
      }

      return new Channel(name);
    }

    function subscribe(name, subscription) {
      return channel(name).subscribe(subscription);
    }

    function unsubscribe(name, subscription) {
      return channel(name).unsubscribe(subscription);
    }

    function hasSubscribers(name) {
      const channel = channels.get(name);
      if (!channel) return false;

      return channel.hasSubscribers;
    }

    const boundedEvents = [
      'start',
      'end',
    ];

    function assertChannel(value, name) {
      if (!(value instanceof Channel)) {
        throw new ERR_INVALID_ARG_TYPE(name, ['Channel'], value);
      }
    }

    function emitNonThenableWarning(fn) {
      process.emitWarning(`tracePromise was called with the function '${fn.name || '<anonymous>'}', ` +
                          'which returned a non-thenable.');
    }

    function channelFromMap(nameOrChannels, name, className) {
      if (typeof nameOrChannels === 'string') {
        return channel(`tracing:${nameOrChannels}:${name}`);
      }

      if (typeof nameOrChannels === 'object' && nameOrChannels !== null) {
        const channel = nameOrChannels[name];
        assertChannel(channel, `nameOrChannels.${name}`);
        return channel;
      }

      throw new ERR_INVALID_ARG_TYPE('nameOrChannels',
                                     ['string', 'object', className],
                                     nameOrChannels);
    }

    class BoundedChannelScope {
      #context;
      #end;
      #scope;

      constructor(boundedChannel, context) {

        if (!boundedChannel.hasSubscribers) {
          return;
        }

        const { start, end } = boundedChannel;
        this.#context = context;
        this.#end = end;

        this.#scope = new RunStoresScope(start, context);
      }

      [SymbolDispose]() {
        if (!this.#scope) {
          return;
        }

        this.#end.publish(this.#context);

        this.#scope[SymbolDispose]();
        this.#scope = undefined;
      }
    }

    class BoundedChannel {
      constructor(nameOrChannels) {
        for (let i = 0; i < boundedEvents.length; ++i) {
          const eventName = boundedEvents[i];
          ObjectDefineProperty(this, eventName, {
            __proto__: null,
            value: channelFromMap(nameOrChannels, eventName, 'BoundedChannel'),
          });
        }
      }

      get hasSubscribers() {
        return this.start?.hasSubscribers ||
          this.end?.hasSubscribers;
      }

      subscribe(handlers) {
        for (let i = 0; i < boundedEvents.length; ++i) {
          const name = boundedEvents[i];
          if (!handlers[name]) continue;

          this[name]?.subscribe(handlers[name]);
        }
      }

      unsubscribe(handlers) {
        let done = true;

        for (let i = 0; i < boundedEvents.length; ++i) {
          const name = boundedEvents[i];
          if (!handlers[name]) continue;

          if (!this[name]?.unsubscribe(handlers[name])) {
            done = false;
          }
        }

        return done;
      }

      withScope(context = kEmptyObject) {
        return new BoundedChannelScope(this, context);
      }

      run(context, fn, thisArg, ...args) {
        context ??= {};
        const scope = this.withScope(context);
        try {
          return ReflectApply(fn, thisArg, args);
        } finally {
          scope[SymbolDispose]();
        }
      }
    }

    function boundedChannel(nameOrChannels) {
      return new BoundedChannel(nameOrChannels);
    }

    class TracingChannel {
      #callWindow;
      #continuationWindow;

      constructor(nameOrChannels) {

        if (typeof nameOrChannels === 'string') {
          this.#callWindow = new BoundedChannel(nameOrChannels);
          this.#continuationWindow = new BoundedChannel({
            start: channel(`tracing:${nameOrChannels}:asyncStart`),
            end: channel(`tracing:${nameOrChannels}:asyncEnd`),
          });
        } else if (typeof nameOrChannels === 'object') {
          this.#callWindow = new BoundedChannel({
            start: nameOrChannels.start,
            end: nameOrChannels.end,
          });
          this.#continuationWindow = new BoundedChannel({
            start: nameOrChannels.asyncStart,
            end: nameOrChannels.asyncEnd,
          });
        }

        ObjectDefineProperty(this, 'error', {
          __proto__: null,
          value: channelFromMap(nameOrChannels, 'error', 'TracingChannel'),
        });
      }

      get start() {
        return this.#callWindow.start;
      }

      get end() {
        return this.#callWindow.end;
      }

      get asyncStart() {
        return this.#continuationWindow.start;
      }

      get asyncEnd() {
        return this.#continuationWindow.end;
      }

      get hasSubscribers() {
        return this.#callWindow.hasSubscribers ||
          this.#continuationWindow.hasSubscribers ||
          this.error?.hasSubscribers;
      }

      subscribe(handlers) {

        if (handlers.start || handlers.end) {
          this.#callWindow.subscribe({
            start: handlers.start,
            end: handlers.end,
          });
        }

        if (handlers.asyncStart || handlers.asyncEnd) {
          this.#continuationWindow.subscribe({
            start: handlers.asyncStart,
            end: handlers.asyncEnd,
          });
        }

        if (handlers.error) {
          this.error.subscribe(handlers.error);
        }
      }

      unsubscribe(handlers) {
        let done = true;

        if (handlers.start || handlers.end) {
          if (!this.#callWindow.unsubscribe({
            start: handlers.start,
            end: handlers.end,
          })) {
            done = false;
          }
        }

        if (handlers.asyncStart || handlers.asyncEnd) {
          if (!this.#continuationWindow.unsubscribe({
            start: handlers.asyncStart,
            end: handlers.asyncEnd,
          })) {
            done = false;
          }
        }

        if (handlers.error) {
          if (!this.error.unsubscribe(handlers.error)) {
            done = false;
          }
        }

        return done;
      }

      traceSync(fn, context = undefined, thisArg, ...args) {
        if (!this.hasSubscribers) {
          return ReflectApply(fn, thisArg, args);
        }

        if (context === undefined) {
          context = { __proto__: null };
        }

        const { error } = this;
        const scope = this.#callWindow.withScope(context);

        try {
          const result = ReflectApply(fn, thisArg, args);
          context.result = result;
          return result;
        } catch (err) {
          context.error = err;
          error.publish(context);
          throw err;
        } finally {
          scope[SymbolDispose]();
        }
      }

      tracePromise(fn, context = undefined, thisArg, ...args) {
        if (!this.hasSubscribers) {
          const result = ReflectApply(fn, thisArg, args);
          if (typeof result?.then !== 'function') {
            emitNonThenableWarning(fn);
          }
          return result;
        }

        if (context === undefined) {
          context = { __proto__: null };
        }

        const { error } = this;
        const continuationWindow = this.#continuationWindow;

        function onReject(err) {
          context.error = err;
          error.publish(context);

          const scope = continuationWindow.withScope(context);

          scope[SymbolDispose]();
        }

        function onRejectWithRethrow(err) {
          onReject(err);
          throw err;
        }

        function onResolve(result) {
          context.result = result;

          const scope = continuationWindow.withScope(context);

          scope[SymbolDispose]();
          return result;
        }

        const scope = this.#callWindow.withScope(context);

        try {
          const result = ReflectApply(fn, thisArg, args);

          if (typeof result?.then !== 'function') {
            emitNonThenableWarning(fn);
            context.result = result;
            return result;
          }

          if (isPromise(result) && ObjectGetPrototypeOf(result) === PromisePrototype) {
            return PromisePrototypeThen(result, onResolve, onRejectWithRethrow);
          }

          result.then(onResolve, onReject);
          return result;
        } catch (err) {
          context.error = err;
          error.publish(context);
          throw err;
        } finally {
          scope[SymbolDispose]();
        }
      }

      traceCallback(fn, position = -1, context = kEmptyObject, thisArg, ...args) {
        if (!this.hasSubscribers) {
          return ReflectApply(fn, thisArg, args);
        }

        const { error } = this;
        const continuationWindow = this.#continuationWindow;

        function wrappedCallback(err, res) {
          if (err) {
            context.error = err;
            error.publish(context);
          } else {
            context.result = res;
          }

          const scope = continuationWindow.withScope(context);
          try {
            return ReflectApply(callback, this, arguments);
          } finally {
            scope[SymbolDispose]();
          }
        }

        const callback = ArrayPrototypeAt(args, position);
        validateFunction(callback, 'callback');
        ArrayPrototypeSplice(args, position, 1, wrappedCallback);

        const scope = this.#callWindow.withScope(context);

        try {
          return ReflectApply(fn, thisArg, args);
        } catch (err) {
          context.error = err;
          error.publish(context);
          throw err;
        } finally {
          scope[SymbolDispose]();
        }
      }
    }

    function tracingChannel(nameOrChannels) {
      return new TracingChannel(nameOrChannels);
    }

    dc_binding.linkNativeChannel((name, index) => {
      const linkedChannel = channel(name);
      linkedChannel._index = index;
      dc_binding.subscribers[index] =
        (linkedChannel._subscribers?.length || 0) +
        (linkedChannel._stores?.size || 0);
      return linkedChannel;
    });

    module.exports = {
      channel,
      hasSubscribers,
      subscribe,
      tracingChannel,
      unsubscribe,
      boundedChannel,
      Channel,
      BoundedChannel,
    };
  },
});

module.exports = load("diagnostics_channel");
