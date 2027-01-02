"use strict";

// node's lib/cluster.js

const internal = require("spark:internal");

const load = internal.port(require, {
  "internal/cluster/primary": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypePush,
      ArrayPrototypeSlice,
      ArrayPrototypeSome,
      ObjectKeys,
      ObjectValues,
      SafeMap,
      StringPrototypeStartsWith,
    } = primordials;
    const {
      codes: {
        ERR_SOCKET_BAD_PORT,
      },
    } = require('internal/errors');

    const assert = require('internal/assert');
    const { fork } = require('child_process');
    const path = require('path');
    const EventEmitter = require('events');
    const RoundRobinHandle = require('internal/cluster/round_robin_handle');
    const SharedHandle = require('internal/cluster/shared_handle');
    const Worker = require('internal/cluster/worker');
    const { getInspectPort, isUsingInspector } = require('internal/util/inspector');
    const { internal, sendHelper } = require('internal/cluster/utils');
    const cluster = new EventEmitter();
    const intercom = new EventEmitter();
    const SCHED_NONE = 1;
    const SCHED_RR = 2;

    module.exports = cluster;

    const handles = new SafeMap();
    cluster.isWorker = false;
    cluster.isMaster = true;
    cluster.isPrimary = true;
    cluster.Worker = Worker;
    cluster.workers = {};
    cluster.settings = {};
    cluster.SCHED_NONE = SCHED_NONE;
    cluster.SCHED_RR = SCHED_RR;

    let ids = 0;
    let initialized = false;

    let schedulingPolicy = process.env.NODE_CLUSTER_SCHED_POLICY;
    if (schedulingPolicy === 'rr')
      schedulingPolicy = SCHED_RR;
    else if (schedulingPolicy === 'none')
      schedulingPolicy = SCHED_NONE;
    else if (process.platform === 'win32') {

      schedulingPolicy = SCHED_NONE;
    } else
      schedulingPolicy = SCHED_RR;

    cluster.schedulingPolicy = schedulingPolicy;

    cluster.setupPrimary = function(options) {
      const settings = {
        args: ArrayPrototypeSlice(process.argv, 2),
        exec: process.argv[1],
        execArgv: process.execArgv,
        silent: false,
        ...cluster.settings,
        ...options,
      };

      if (ArrayPrototypeSome(settings.execArgv,
                             (s) => StringPrototypeStartsWith(s, '--prof')) &&
          !ArrayPrototypeSome(settings.execArgv,
                              (s) => StringPrototypeStartsWith(s, '--logfile='))) {
        settings.execArgv = [...settings.execArgv, '--logfile=v8-%p.log'];
      }

      cluster.settings = settings;

      if (initialized === true)
        return process.nextTick(setupSettingsNT, settings);

      initialized = true;
      schedulingPolicy = cluster.schedulingPolicy;
      assert(schedulingPolicy === SCHED_NONE || schedulingPolicy === SCHED_RR,
             `Bad cluster.schedulingPolicy: ${schedulingPolicy}`);

      process.nextTick(setupSettingsNT, settings);

      process.on('internalMessage', (message) => {
        if (message.cmd !== 'NODE_DEBUG_ENABLED')
          return;

        for (const worker of ObjectValues(cluster.workers)) {
          if (worker.state === 'online' || worker.state === 'listening') {
            process._debugProcess(worker.process.pid);
          } else {
            worker.once('online', function() {
              process._debugProcess(this.process.pid);
            });
          }
        }
      });
    };

    cluster.setupMaster = cluster.setupPrimary;

    function setupSettingsNT(settings) {
      cluster.emit('setup', settings);
    }

    function createWorkerProcess(id, env) {
      const workerEnv = { ...process.env, ...env, NODE_UNIQUE_ID: `${id}` };
      const execArgv = [...cluster.settings.execArgv];

      if (cluster.settings.inspectPort === null) {
        throw new ERR_SOCKET_BAD_PORT('Port', null, true);
      }
      if (isUsingInspector(cluster.settings.execArgv)) {
        ArrayPrototypePush(execArgv, `--inspect-port=${getInspectPort(cluster.settings.inspectPort)}`);
      }

      return fork(cluster.settings.exec, cluster.settings.args, {
        cwd: cluster.settings.cwd,
        env: workerEnv,
        serialization: cluster.settings.serialization,
        silent: cluster.settings.silent,
        windowsHide: cluster.settings.windowsHide,
        execArgv: execArgv,
        stdio: cluster.settings.stdio,
        gid: cluster.settings.gid,
        uid: cluster.settings.uid,
      });
    }

    function removeWorker(worker) {
      assert(worker);
      delete cluster.workers[worker.id];

      if (ObjectKeys(cluster.workers).length === 0) {
        assert(handles.size === 0, 'Resource leak detected.');
        intercom.emit('disconnect');
      }
    }

    function removeHandlesForWorker(worker) {
      assert(worker);

      for (const { 0: key, 1: handle } of handles) {
        if (handle.remove(worker))
          handles.delete(key);
      }
    }

    cluster.fork = function(env) {
      cluster.setupPrimary();
      const id = ++ids;
      const workerProcess = createWorkerProcess(id, env);
      const worker = new Worker({
        id: id,
        process: workerProcess,
      });

      worker.on('message', function(message, handle) {
        cluster.emit('message', this, message, handle);
      });

      worker.process.once('exit', (exitCode, signalCode) => {

        if (!worker.isConnected()) {
          removeHandlesForWorker(worker);
          removeWorker(worker);
        }

        worker.exitedAfterDisconnect = !!worker.exitedAfterDisconnect;
        worker.state = 'dead';
        worker.emit('exit', exitCode, signalCode);
        cluster.emit('exit', worker, exitCode, signalCode);
      });

      worker.process.once('disconnect', () => {

        removeHandlesForWorker(worker);

        if (worker.isDead())
          removeWorker(worker);

        worker.exitedAfterDisconnect = !!worker.exitedAfterDisconnect;
        worker.state = 'disconnected';
        worker.emit('disconnect');
        cluster.emit('disconnect', worker);
      });

      worker.process.on('internalMessage', internal(worker, onmessage));
      process.nextTick(emitForkNT, worker);
      cluster.workers[worker.id] = worker;
      return worker;
    };

    function emitForkNT(worker) {
      cluster.emit('fork', worker);
    }

    cluster.disconnect = function(cb) {
      const workers = ObjectValues(cluster.workers);

      if (workers.length === 0) {
        process.nextTick(() => intercom.emit('disconnect'));
      } else {
        for (const worker of workers) {
          if (worker.isConnected()) {
            worker.disconnect();
          }
        }
      }

      if (typeof cb === 'function')
        intercom.once('disconnect', cb);
    };

    const methodMessageMapping = {
      close,
      exitedAfterDisconnect,
      listening,
      online,
      queryServer,
    };

    function onmessage(message, handle) {
      const worker = this;

      const fn = methodMessageMapping[message.act];

      if (typeof fn === 'function')
        fn(worker, message);
    }

    function online(worker) {
      worker.state = 'online';
      worker.emit('online');
      cluster.emit('online', worker);
    }

    function exitedAfterDisconnect(worker, message) {
      worker.exitedAfterDisconnect = true;
      send(worker, { ack: message.seq });
    }

    function queryServer(worker, message) {

      if (worker.exitedAfterDisconnect)
        return;

      const key = `${message.address}:${message.port}:${message.addressType}:` +
                  `${message.fd}` + (message.port === 0 ? `:${message.index}` : '');
      const cachedHandle = handles.get(key);
      let handle;
      if (cachedHandle && !cachedHandle.has(worker)) {
        handle = cachedHandle;
      }

      if (handle === undefined) {
        let address = message.address;

        if (message.port < 0 && typeof address === 'string' &&
            process.platform !== 'win32') {

          address = path.relative(process.cwd(), address);

          if (message.address.length < address.length)
            address = message.address;
        }

        if (schedulingPolicy !== SCHED_RR ||
            message.addressType === 'udp4' ||
            message.addressType === 'udp6') {
          handle = new SharedHandle(key, address, message);
        } else {
          handle = new RoundRobinHandle(key, address, message);
        }

        if (!cachedHandle) {
          handles.set(key, handle);
        }
      }

      handle.data ||= message.data;

      handle.add(worker, (errno, reply, serverHandle) => {
        if (!errno) {
          handles.set(key, handle);
        }
        const { data } = handles.get(key);
        if (!cachedHandle && errno) {
          handles.delete(key);
        }

        send(worker, {
          errno,
          key,
          ack: message.seq,
          data,
          ...reply,
        }, serverHandle);
      });
    }

    function listening(worker, message) {
      const info = {
        addressType: message.addressType,
        address: message.address,
        port: message.port,
        fd: message.fd,
      };

      worker.state = 'listening';
      worker.emit('listening', info);
      cluster.emit('listening', worker, info);
    }

    function close(worker, message) {
      const key = message.key;
      const handle = handles.get(key);

      if (handle && handle.remove(worker))
        handles.delete(key);
    }

    function send(worker, message, handle, cb) {
      return sendHelper(worker.process, message, handle, cb);
    }

    Worker.prototype.disconnect = function() {
      this.exitedAfterDisconnect = true;
      send(this, { act: 'disconnect' });
      removeHandlesForWorker(this);
      removeWorker(this);
      return this;
    };

    Worker.prototype.destroy = function(signo) {
      const signal = signo || 'SIGTERM';
      this.process.kill(signal);
    };
  },

  "internal/cluster/child": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypeJoin,
      FunctionPrototype,
      FunctionPrototypeCall,
      ObjectAssign,
      ReflectApply,
      SafeMap,
      SafeSet,
    } = primordials;

    const assert = require('internal/assert');
    const path = require('path');
    const EventEmitter = require('events');
    const { owner_symbol } = require('internal/async_hooks').symbols;
    const Worker = require('internal/cluster/worker');
    const { internal, sendHelper } = require('internal/cluster/utils');
    const { exitCodes: { kNoFailure } } = internalBinding('errors');
    const { TIMEOUT_MAX } = require('internal/timers');
    const { setInterval, clearInterval } = require('timers');

    const cluster = new EventEmitter();
    const handles = new SafeMap();
    const indexes = new SafeMap();
    const noop = FunctionPrototype;

    module.exports = cluster;

    cluster.isWorker = true;
    cluster.isMaster = false;
    cluster.isPrimary = false;
    cluster.worker = null;
    cluster.Worker = Worker;

    cluster._setupWorker = function() {
      const worker = new Worker({
        id: +process.env.NODE_UNIQUE_ID | 0,
        process: process,
        state: 'online',
      });

      cluster.worker = worker;

      process.once('disconnect', () => {
        worker.emit('disconnect');

        if (!worker.exitedAfterDisconnect) {

          process.exit(kNoFailure);
        }
      });

      process.on('internalMessage', internal(worker, onmessage));
      send({ act: 'online' });

      function onmessage(message, handle) {
        if (message.act === 'newconn')
          onconnection(message, handle);
        else if (message.act === 'disconnect')
          FunctionPrototypeCall(_disconnect, worker, true);
      }
    };

    cluster._getServer = function(obj, options, cb) {
      let address = options.address;

      if (options.port < 0 && typeof address === 'string' &&
          process.platform !== 'win32')
        address = path.resolve(address);

      const indexesKey = ArrayPrototypeJoin(
        [
          address,
          options.port,
          options.addressType,
          options.fd,
        ], ':');

      let indexSet = indexes.get(indexesKey);

      if (indexSet === undefined) {
        indexSet = { nextIndex: 0, set: new SafeSet() };
        indexes.set(indexesKey, indexSet);
      }
      const index = indexSet.nextIndex++;
      indexSet.set.add(index);

      const message = {
        act: 'queryServer',
        index,
        data: null,
        ...options,
      };

      message.address = address;

      if (obj._getServerData)
        message.data = obj._getServerData();

      send(message, (reply, handle) => {
        if (typeof obj._setServerData === 'function')
          obj._setServerData(reply.data);

        if (handle) {

          shared(reply, { handle, indexesKey, index }, cb);
        } else {

          rr(reply, { indexesKey, index }, cb);
        }
      });

      obj.once('listening', () => {

        if (!indexes.has(indexesKey)) {
          return;
        }
        cluster.worker.state = 'listening';
        const address = obj.address();
        message.act = 'listening';
        message.port = (address?.port) || options.port;
        send(message);
      });
    };

    function removeIndexesKey(indexesKey, index) {
      const indexSet = indexes.get(indexesKey);
      if (!indexSet) {
        return;
      }

      indexSet.set.delete(index);
      if (indexSet.set.size === 0) {
        indexes.delete(indexesKey);
      }
    }

    function shared(message, { handle, indexesKey, index }, cb) {
      const key = message.key;

      const close = handle.close;

      handle.close = function() {
        send({ act: 'close', key });
        handles.delete(key);
        removeIndexesKey(indexesKey, index);
        return ReflectApply(close, handle, arguments);
      };
      assert(handles.has(key) === false);
      handles.set(key, handle);
      cb(message.errno, handle);
    }

    function rr(message, { indexesKey, index }, cb) {
      if (message.errno)
        return cb(message.errno, null);

      let key = message.key;

      let fakeHandle = null;

      function ref() {
        fakeHandle ||= setInterval(noop, TIMEOUT_MAX);
      }

      function unref() {
        if (fakeHandle) {
          clearInterval(fakeHandle);
          fakeHandle = null;
        }
      }

      function listen(backlog) {

        return 0;
      }

      function close() {

        if (key === undefined)
          return;
        unref();

        send({ act: 'close', key });
        handles.delete(key);
        removeIndexesKey(indexesKey, index);
        key = undefined;
      }

      function getsockname(out) {
        if (key)
          ObjectAssign(out, message.sockname);

        return 0;
      }

      const handle = { close, listen, ref, unref };
      handle.ref();
      if (message.sockname) {
        handle.getsockname = getsockname;
      }

      assert(handles.has(key) === false);
      handles.set(key, handle);
      cb(0, handle);
    }

    function onconnection(message, handle) {
      const key = message.key;
      const server = handles.get(key);
      let accepted = server !== undefined;

      if (accepted && server[owner_symbol]) {
        const self = server[owner_symbol];
        if (self.maxConnections != null &&
            self._connections >= self.maxConnections &&
            !self.dropMaxConnection) {
          accepted = false;
        }
      }

      send({ ack: message.seq, accepted });

      if (accepted)
        server.onconnection(0, handle);
      else
        handle.close();
    }

    function send(message, cb) {
      return sendHelper(process, message, null, cb);
    }

    function _disconnect(primaryInitiated) {
      this.exitedAfterDisconnect = true;
      let waitingCount = 1;

      function checkWaitingCount() {
        waitingCount--;

        if (waitingCount === 0) {

          if (primaryInitiated) {
            process.disconnect();
          } else {
            send({ act: 'exitedAfterDisconnect' }, () => process.disconnect());
          }
        }
      }

      for (const handle of handles.values()) {
        waitingCount++;

        if (handle[owner_symbol])
          handle[owner_symbol].close(checkWaitingCount);
        else
          handle.close(checkWaitingCount);
      }

      handles.clear();
      checkWaitingCount();
    }

    Worker.prototype.disconnect = function() {
      if (this.state !== 'disconnecting' && this.state !== 'destroying') {
        this.state = 'disconnecting';
        FunctionPrototypeCall(_disconnect, this);
      }

      return this;
    };

    Worker.prototype.destroy = function() {
      if (this.state === 'destroying')
        return;

      this.exitedAfterDisconnect = true;
      if (!this.isConnected()) {
        process.exit(kNoFailure);
      } else {
        this.state = 'destroying';
        send({ act: 'exitedAfterDisconnect' }, () => process.disconnect());
        process.once('disconnect', () => process.exit(kNoFailure));
      }
    };
  },

  "internal/cluster/worker": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      FunctionPrototypeCall,
      ObjectSetPrototypeOf,
      ReflectApply,
    } = primordials;

    const EventEmitter = require('events');

    const { kEmptyObject } = require('internal/util');

    module.exports = Worker;

    function Worker(options) {
      if (!(this instanceof Worker))
        return new Worker(options);

      FunctionPrototypeCall(EventEmitter, this);

      if (options === null || typeof options !== 'object')
        options = kEmptyObject;

      this.exitedAfterDisconnect = undefined;

      this.state = options.state || 'none';
      this.id = options.id | 0;

      if (options.process) {
        this.process = options.process;
        this.process.on('error', (code, signal) =>
          this.emit('error', code, signal),
        );
        this.process.on('message', (message, handle) =>
          this.emit('message', message, handle),
        );
      }
    }

    ObjectSetPrototypeOf(Worker.prototype, EventEmitter.prototype);
    ObjectSetPrototypeOf(Worker, EventEmitter);

    Worker.prototype.kill = function() {
      ReflectApply(this.destroy, this, arguments);
    };

    Worker.prototype.send = function() {
      return ReflectApply(this.process.send, this.process, arguments);
    };

    Worker.prototype.isDead = function() {
      return this.process.exitCode != null || this.process.signalCode != null;
    };

    Worker.prototype.isConnected = function() {
      return this.process.connected;
    };
  },

  "internal/cluster/utils": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ReflectApply,
      SafeMap,
    } = primordials;

    module.exports = {
      sendHelper,
      internal,
    };

    const callbacks = new SafeMap();
    let seq = 0;

    function sendHelper(proc, message, handle, cb) {
      if (!proc.connected)
        return false;

      message = { cmd: 'NODE_CLUSTER', ...message, seq };

      if (typeof cb === 'function')
        callbacks.set(seq, cb);

      seq += 1;
      return proc.send(message, handle);
    }

    function internal(worker, cb) {
      return function onInternalMessage(message, handle) {
        if (message.cmd !== 'NODE_CLUSTER')
          return;

        let fn = cb;

        if (message.ack !== undefined) {
          const callback = callbacks.get(message.ack);

          if (callback !== undefined) {
            fn = callback;
            callbacks.delete(message.ack);
          }
        }

        ReflectApply(fn, worker, arguments);
      };
    }
  },

  "internal/cluster/round_robin_handle": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayIsArray,
      Boolean,
      SafeMap,
    } = primordials;

    const assert = require('internal/assert');
    const net = require('net');
    const { sendHelper } = require('internal/cluster/utils');
    const { append, init, isEmpty, peek, remove } = require('internal/linkedlist');
    const { constants } = internalBinding('tcp_wrap');

    module.exports = RoundRobinHandle;

    function RoundRobinHandle(key, address, { port, fd, flags, backlog, readableAll, writableAll }) {
      this.key = key;
      this.all = new SafeMap();
      this.free = new SafeMap();
      this.handles = init({ __proto__: null });
      this.handle = null;
      this.server = net.createServer(assert.fail);

      if (fd >= 0)
        this.server.listen({ fd, backlog });
      else if (port >= 0) {
        this.server.listen({
          port,
          host: address,

          ipv6Only: Boolean(flags & constants.UV_TCP_IPV6ONLY),
          backlog,
        });
      } else
        this.server.listen({
          path: address,
          backlog,
          readableAll,
          writableAll,
        });
      this.server.once('listening', () => {
        this.handle = this.server._handle;
        this.handle.onconnection = (err, handle) => this.distribute(err, handle);
        this.server._handle = null;
        this.server = null;
      });
    }

    RoundRobinHandle.prototype.add = function(worker, send) {
      assert(this.all.has(worker.id) === false);
      this.all.set(worker.id, worker);

      const done = () => {
        if (this.handle.getsockname) {
          const out = {};
          this.handle.getsockname(out);

          send(null, { sockname: out }, null);
        } else {
          send(null, null, null);
        }

        this.handoff(worker);
      };

      if (this.server === null)
        return done();

      this.server.once('listening', done);
      this.server.once('error', (err) => {
        send(err.errno, null);
      });
    };

    RoundRobinHandle.prototype.remove = function(worker) {
      const existed = this.all.delete(worker.id);

      if (!existed)
        return false;

      this.free.delete(worker.id);

      if (this.all.size !== 0)
        return false;

      while (!isEmpty(this.handles)) {
        const handle = peek(this.handles);
        handle.close();
        remove(handle);
      }

      this.handle.close();
      this.handle = null;
      return true;
    };

    RoundRobinHandle.prototype.distribute = function(err, handle) {

      if (err) {
        return;
      }
      append(this.handles, handle);

      const [ workerEntry ] = this.free;

      if (ArrayIsArray(workerEntry)) {
        const { 0: workerId, 1: worker } = workerEntry;
        this.free.delete(workerId);
        this.handoff(worker);
      }
    };

    RoundRobinHandle.prototype.handoff = function(worker) {
      if (!this.all.has(worker.id)) {
        return;
      }

      const handle = peek(this.handles);

      if (handle === null) {
        this.free.set(worker.id, worker);
        return;
      }

      remove(handle);

      const message = { act: 'newconn', key: this.key };

      sendHelper(worker.process, message, handle, (reply) => {
        if (reply.accepted)
          handle.close();
        else
          this.distribute(0, handle);

        this.handoff(worker);
      });
    };

    RoundRobinHandle.prototype.has = function(worker) {
      return this.all.has(worker.id);
    };
  },

  "internal/cluster/shared_handle": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      SafeMap,
    } = primordials;

    const assert = require('internal/assert');
    const dgram = require('internal/dgram');
    const net = require('net');

    module.exports = SharedHandle;

    function SharedHandle(key, address, { port, addressType, fd, flags }) {
      this.key = key;
      this.workers = new SafeMap();
      this.handle = null;
      this.errno = 0;

      let rval;
      if (addressType === 'udp4' || addressType === 'udp6')
        rval = dgram._createSocketHandle(address, port, addressType, fd, flags);
      else
        rval = net._createServerHandle(address, port, addressType, fd, flags);

      if (typeof rval === 'number')
        this.errno = rval;
      else
        this.handle = rval;
    }

    SharedHandle.prototype.add = function(worker, send) {
      assert(!this.workers.has(worker.id));
      this.workers.set(worker.id, worker);
      send(this.errno, null, this.handle);
    };

    SharedHandle.prototype.remove = function(worker) {
      if (!this.workers.has(worker.id))
        return false;

      this.workers.delete(worker.id);

      if (this.workers.size !== 0)
        return false;

      this.handle.close();
      this.handle = null;
      return true;
    };

    SharedHandle.prototype.has = function(worker) {
      return this.workers.has(worker.id);
    };
  },
}, {
  "internal/util/inspector": () => ({ isUsingInspector: () => false }),
});

const isChild = Object.hasOwn(require("node:process").env, "NODE_UNIQUE_ID");
module.exports = load(`internal/cluster/${isChild ? "child" : "primary"}`);
