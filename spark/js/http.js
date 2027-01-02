"use strict";

// node's http, over the parser of spark:http_parser

const internal = require("spark:internal");
require("spark:http_parser");
require("node:net");

const load = internal.port(require, {
  "http": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ObjectDefineProperty,
    } = primordials;

    const { validateInteger, validateObject } = require('internal/validators');
    const httpAgent = require('_http_agent');
    const { ClientRequest } = require('_http_client');
    const { methods, parsers } = require('_http_common');
    const { IncomingMessage } = require('_http_incoming');
    const { ERR_PROXY_INVALID_CONFIG } = require('internal/errors').codes;
    const {
      isValidHeaderName,
      isValidHeaderValue,
      validateHeaderName,
      validateHeaderValue,
      OutgoingMessage,
    } = require('_http_outgoing');
    const {
      _connectionListener,
      STATUS_CODES,
      Server,
      ServerResponse,
    } = require('_http_server');
    const {
      parseProxyUrl,
      getGlobalAgent,
    } = require('internal/http');
    const { URL } = require('internal/url');
    let maxHeaderSize;
    let undici;

    function createServer(opts, requestListener) {
      return new Server(opts, requestListener);
    }

    function request(url, options, cb) {
      return new ClientRequest(url, options, cb);
    }

    function get(url, options, cb) {
      const req = request(url, options, cb);
      req.end();
      return req;
    }

    function lazyUndici() {
      return undici ??= require('internal/deps/undici/undici');
    }

    function setGlobalProxyFromEnv(env = process.env) {
      validateObject(env, 'proxyEnv');
      const httpProxy = parseProxyUrl(env, 'http:');
      const httpsProxy = parseProxyUrl(env, 'https:');
      const noProxy = env.no_proxy || env.NO_PROXY;

      if (!httpProxy && !httpsProxy) {
        return () => {};
      }

      if (httpProxy && !URL.canParse(httpProxy)) {
        throw new ERR_PROXY_INVALID_CONFIG(httpProxy);
      }
      if (httpsProxy && !URL.canParse(httpsProxy)) {
        throw new ERR_PROXY_INVALID_CONFIG(httpsProxy);
      }

      let originalDispatcher, originalHttpsAgent, originalHttpAgent;
      if (httpProxy || httpsProxy) {

        const { setGlobalDispatcher, getGlobalDispatcher, EnvHttpProxyAgent } = lazyUndici();
        const envHttpProxyAgent = new EnvHttpProxyAgent({
          __proto__: null, httpProxy, httpsProxy, noProxy,
        });
        originalDispatcher = getGlobalDispatcher();
        setGlobalDispatcher(envHttpProxyAgent);
      }

      if (httpProxy) {
        originalHttpAgent = module.exports.globalAgent;
        module.exports.globalAgent = getGlobalAgent(env, httpAgent.Agent);
      }
      if (httpsProxy && !!process.versions.openssl) {
        const https = require('https');
        originalHttpsAgent = https.globalAgent;
        https.globalAgent = getGlobalAgent(env, https.Agent);
      }

      return function restore() {
        if (originalDispatcher) {
          const { setGlobalDispatcher } = lazyUndici();
          setGlobalDispatcher(originalDispatcher);
        }
        if (originalHttpAgent) {
          module.exports.globalAgent = originalHttpAgent;
        }
        if (originalHttpsAgent) {
          require('https').globalAgent = originalHttpsAgent;
        }
      };
    }

    module.exports = {
      _connectionListener,
      METHODS: methods.toSorted(),
      STATUS_CODES,
      Agent: httpAgent.Agent,
      ClientRequest,
      IncomingMessage,
      OutgoingMessage,
      Server,
      ServerResponse,
      createServer,
      isValidHeaderName,
      isValidHeaderValue,
      validateHeaderName,
      validateHeaderValue,
      get,
      request,
      setMaxIdleHTTPParsers(max) {
        validateInteger(max, 'max', 1);
        parsers.max = max;
      },
      setGlobalProxyFromEnv,
    };

    ObjectDefineProperty(module.exports, 'maxHeaderSize', {
      __proto__: null,
      configurable: true,
      enumerable: true,
      get() {
        if (maxHeaderSize === undefined) {
          const { getOptionValue } = require('internal/options');
          maxHeaderSize = getOptionValue('--max-http-header-size');
        }

        return maxHeaderSize;
      },
    });

    ObjectDefineProperty(module.exports, 'globalAgent', {
      __proto__: null,
      configurable: true,
      enumerable: true,
      get() {
        return httpAgent.globalAgent;
      },
      set(value) {
        httpAgent.globalAgent = value;
      },
    });

    ObjectDefineProperty(module.exports, 'WebSocket', {
      __proto__: null,
      configurable: true,
      enumerable: true,
      get() {
        return lazyUndici().WebSocket;
      },
    });

    ObjectDefineProperty(module.exports, 'CloseEvent', {
      __proto__: null,
      configurable: true,
      enumerable: true,
      get() {
        return lazyUndici().CloseEvent;
      },
    });

    ObjectDefineProperty(module.exports, 'MessageEvent', {
      __proto__: null,
      configurable: true,
      enumerable: true,
      get() {
        return lazyUndici().MessageEvent;
      },
    });
  },

  "_http_agent": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      NumberIsFinite,
      NumberParseInt,
      ObjectKeys,
      ObjectSetPrototypeOf,
      ObjectValues,
      Symbol,
    } = primordials;

    const net = require('net');
    const EventEmitter = require('events');
    let debug = require('internal/util/debuglog').debuglog('http', (fn) => {
      debug = fn;
    });
    const {
      parseProxyConfigFromEnv,
      kProxyConfig,
      checkShouldUseProxy,
      kWaitForProxyTunnel,
      getGlobalAgent,
    } = require('internal/http');
    const { AsyncResource } = require('async_hooks');
    const {
      async_id_symbol,
      owner_symbol,
    } = require('internal/async_hooks').symbols;
    const {
      getLazy,
      kEmptyObject,
      once,
    } = require('internal/util');
    const {
      onStreamRead,
    } = require('internal/stream_base_commons');
    const {
      kReadBytesOrError,
      streamBaseState,
    } = internalBinding('stream_wrap');
    const {
      validateNumber,
      validateOneOf,
      validateString,
    } = require('internal/validators');
    const assert = require('internal/assert');
    const { getOptionValue } = require('internal/options');

    const kOnKeylog = Symbol('onkeylog');
    const kRequestOptions = Symbol('requestOptions');
    const kRequestAsyncResource = Symbol('requestAsyncResource');
    const kFreeSocketDataGuard = Symbol('freeSocketDataGuard');

    class ReusedHandle {
      constructor(type, handle) {
        this.type = type;
        this.handle = handle;
      }
    }

    function freeSocketErrorListener(err) {
      const socket = this;
      debug('SOCKET ERROR on FREE socket:', err.message, err.stack);
      socket.destroy();
      socket.emit('agentRemove');
    }

    function freeSocketOnReadGuard() {
      const nread = streamBaseState[kReadBytesOrError];
      if (nread === 0) return;

      debug('READ on FREE socket - destroying poisoned socket');
      this[owner_symbol].destroy();
    }

    function installFreeSocketDataGuard(socket) {
      if (socket.readableLength > 0) {
        debug('BUFFERED DATA on FREE socket - destroying poisoned socket');
        socket.destroy();
        return;
      }

      if (socket.connecting) {
        socket[kFreeSocketDataGuard] = function onConnect() {
          socket[kFreeSocketDataGuard] = null;
          installFreeSocketDataGuard(socket);
        };
        socket.once('connect', socket[kFreeSocketDataGuard]);
        return;
      }

      const handle = socket._handle;
      if (handle) {
        handle.onread = freeSocketOnReadGuard;
        if (!handle.reading) {
          handle.reading = true;
          const err = handle.readStart();
          if (err) socket.destroy();
        }
      }
    }

    function removeFreeSocketDataGuard(socket) {
      if (socket[kFreeSocketDataGuard]) {
        socket.removeListener('connect', socket[kFreeSocketDataGuard]);
        socket[kFreeSocketDataGuard] = null;
      }

      const handle = socket._handle;
      if (handle?.onread === freeSocketOnReadGuard) {
        handle.onread = onStreamRead;
      }
    }

    function Agent(options) {
      if (!(this instanceof Agent))
        return new Agent(options);

      EventEmitter.call(this);

      this.options = { __proto__: null, ...options };

      this.defaultPort = this.options.defaultPort || 80;
      this.protocol = this.options.protocol || 'http:';

      if (this.options.noDelay === undefined)
        this.options.noDelay = true;

      this.options.path = null;
      this.requests = { __proto__: null };
      this.sockets = { __proto__: null };
      this.freeSockets = { __proto__: null };
      this.keepAliveMsecs = this.options.keepAliveMsecs || 1000;
      this.keepAlive = this.options.keepAlive || false;
      this.maxSockets = this.options.maxSockets || Agent.defaultMaxSockets;
      this.maxFreeSockets = this.options.maxFreeSockets || 256;
      this.scheduling = this.options.scheduling || 'lifo';
      this.maxTotalSockets = this.options.maxTotalSockets;
      this.totalSocketCount = 0;

      this.agentKeepAliveTimeoutBuffer =
        typeof this.options.agentKeepAliveTimeoutBuffer === 'number' &&
        this.options.agentKeepAliveTimeoutBuffer >= 0 &&
        NumberIsFinite(this.options.agentKeepAliveTimeoutBuffer) ?
          this.options.agentKeepAliveTimeoutBuffer :
          1000;

      const proxyEnv = this.options.proxyEnv;
      if (typeof proxyEnv === 'object' && proxyEnv !== null) {
        this[kProxyConfig] = parseProxyConfigFromEnv(proxyEnv, this.protocol, this.keepAlive);
        debug(`new ${this.protocol} agent with proxy config`, this[kProxyConfig]);
      }

      validateOneOf(this.scheduling, 'scheduling', ['fifo', 'lifo']);

      if (this.maxTotalSockets !== undefined) {
        validateNumber(this.maxTotalSockets, 'maxTotalSockets', 1);
      } else {
        this.maxTotalSockets = Infinity;
      }

      this.on('free', (socket, options) => {
        const name = this.getName(options);
        debug('agent.on(free)', name);

        if (!socket.writable) {
          socket.destroy();
          return;
        }

        const requests = this.requests[name];
        if (requests?.length) {
          const req = requests.shift();
          const reqAsyncRes = req[kRequestAsyncResource];
          if (reqAsyncRes) {

            reqAsyncRes.runInAsyncScope(() => {
              asyncResetHandle(socket);
              setRequestSocket(this, req, socket);
            });
            req[kRequestAsyncResource] = null;
          } else {
            setRequestSocket(this, req, socket);
          }
          if (requests.length === 0) {
            delete this.requests[name];
          }
          return;
        }

        const req = socket._httpMessage;
        if (!req || !req.shouldKeepAlive || !this.keepAlive) {
          socket.destroy();
          return;
        }

        const freeSockets = this.freeSockets[name] || [];
        const freeLen = freeSockets.length;
        let count = freeLen;
        if (this.sockets[name])
          count += this.sockets[name].length;

        if (this.totalSocketCount > this.maxTotalSockets ||
            count > this.maxSockets ||
            freeLen >= this.maxFreeSockets ||
            !this.keepSocketAlive(socket)) {
          socket.destroy();
          return;
        }

        this.freeSockets[name] = freeSockets;
        socket[async_id_symbol] = -1;
        socket._httpMessage = null;
        this.removeSocket(socket, options);

        socket.once('error', freeSocketErrorListener);
        installFreeSocketDataGuard(socket);
        freeSockets.push(socket);
      });

      this.on('newListener', maybeEnableKeylog);
    }
    ObjectSetPrototypeOf(Agent.prototype, EventEmitter.prototype);
    ObjectSetPrototypeOf(Agent, EventEmitter);

    function maybeEnableKeylog(eventName) {
      if (eventName === 'keylog') {
        this.removeListener('newListener', maybeEnableKeylog);

        const agent = this;
        this[kOnKeylog] = function onkeylog(keylog) {
          agent.emit('keylog', keylog, this);
        };

        const sets = [this.freeSockets, this.sockets];
        for (let s = 0; s < sets.length; s++) {
          const buckets = ObjectValues(sets[s]);
          for (let b = 0; b < buckets.length; b++) {
            const sockets = buckets[b];
            for (let n = 0; n < sockets.length; n++) {
              sockets[n].on('keylog', this[kOnKeylog]);
            }
          }
        }
      }
    }

    const lazyTLS = getLazy(() => require('tls'));

    Agent.defaultMaxSockets = Infinity;

    Agent.prototype.createConnection = function createConnection(...args) {
      const normalized = net._normalizeArgs(args);
      const options = normalized[0];
      const cb = normalized[1];

      const shouldUseProxy = checkShouldUseProxy(this[kProxyConfig], options);
      debug(`http createConnection should use proxy for ${options.host}:${options.port}:`, shouldUseProxy);
      if (!shouldUseProxy) {
        return net.createConnection(...args);
      }

      const connectOptions = {
        ...this[kProxyConfig].proxyConnectionOptions,
      };
      const proxyProtocol = this[kProxyConfig].protocol;
      if (proxyProtocol === 'http:') {
        return net.connect(connectOptions, cb);
      } else if (proxyProtocol === 'https:') {
        return lazyTLS().connect(connectOptions, cb);
      }

      assert.fail(`Unexpected proxy protocol ${proxyProtocol}`);

    };

    Agent.prototype.getName = function getName(options = kEmptyObject) {
      let name = options.host || 'localhost';

      name += ':';
      if (options.port)
        name += options.port;

      name += ':';
      if (options.localAddress)
        name += options.localAddress;

      if (options.family === 4 || options.family === 6)
        name += `:${options.family}`;

      if (options.socketPath)
        name += `:${options.socketPath}`;

      return name;
    };

    function handleSocketAfterProxy(err, req) {
      if (err.code === 'ERR_PROXY_TUNNEL') {
        if (err.proxyTunnelTimeout) {
          req.emit('timeout');
        }
        req.emit('error', err);
      }
    }

    Agent.prototype.addRequest = function addRequest(req, options, port,
                                                     localAddress) {

      if (typeof options === 'string') {
        options = {
          __proto__: null,
          host: options,
          port,
          localAddress,
        };
      }

      options = { __proto__: null, ...options, ...this.options };
      if (options.socketPath)
        options.path = options.socketPath;

      normalizeServerName(options, req);

      const name = this.getName(options);
      this.sockets[name] ||= [];

      const freeSockets = this.freeSockets[name];
      let socket;
      if (freeSockets) {
        while (freeSockets.length && freeSockets[0].destroyed) {
          freeSockets.shift();
        }
        socket = this.scheduling === 'fifo' ?
          freeSockets.shift() :
          freeSockets.pop();
        if (!freeSockets.length)
          delete this.freeSockets[name];
      }

      const freeLen = freeSockets ? freeSockets.length : 0;
      const sockLen = freeLen + this.sockets[name].length;

      if (socket && options.highWaterMark != null &&
          socket.writableHighWaterMark !== options.highWaterMark) {
        debug('sync reused socket HWM (socket=%d, request=%d)',
              socket.writableHighWaterMark, options.highWaterMark);
        socket._writableState.highWaterMark = options.highWaterMark;
      }

      if (socket) {
        asyncResetHandle(socket);
        this.reuseSocket(socket, req);
        setRequestSocket(this, req, socket);
        this.sockets[name].push(socket);
      } else if (sockLen < this.maxSockets &&
                 this.totalSocketCount < this.maxTotalSockets) {

        this.createSocket(req, options, (err, socket) => {
          if (err) {
            handleSocketAfterProxy(err, req);
            debug('call onSocket', sockLen, freeLen);
            req.onSocket(socket, err);
            return;
          }

          setRequestSocket(this, req, socket);
        });
      } else {
        debug('wait for socket');

        this.requests[name] ||= [];

        req[kRequestOptions] = options;

        req[kRequestAsyncResource] = new AsyncResource('QueuedRequest');

        this.requests[name].push(req);
      }
    };

    Agent.prototype.createSocket = function createSocket(req, options, cb) {

      options = { __proto__: null, ...options, ...this.options };
      if (options.socketPath)
        options.path = options.socketPath;

      normalizeServerName(options, req);

      const timeout = req.timeout || this.options.timeout || undefined;
      if (timeout) {
        options.timeout = timeout;
      }

      const name = this.getName(options);
      options._agentKey = name;

      debug('createConnection', name);
      options.encoding = null;

      const oncreate = once((err, s) => {
        if (err)
          return cb(err);
        this.sockets[name] ||= [];
        this.sockets[name].push(s);
        this.totalSocketCount++;
        debug('sockets', name, this.sockets[name].length, this.totalSocketCount);
        installListeners(this, s, options);
        cb(null, s);
      });

      if (this.keepAlive) {
        options.keepAlive = this.keepAlive;
        options.keepAliveInitialDelay = this.keepAliveMsecs;
      }

      const newSocket = this.createConnection(options, oncreate);

      if (newSocket && !newSocket[kWaitForProxyTunnel])
        oncreate(null, newSocket);
    };

    function normalizeServerName(options, req) {
      if (!options.servername && options.servername !== '')
        options.servername = calculateServerName(options, req);
    }

    function calculateServerName(options, req) {
      let servername = options.host;
      const hostHeader = req.getHeader('host');
      if (hostHeader) {
        validateString(hostHeader, 'options.headers.host');

        if (hostHeader[0] === '[') {
          const index = hostHeader.indexOf(']');
          if (index === -1) {

            servername = hostHeader;
          } else {
            servername = hostHeader.substring(1, index);
          }
        } else {
          servername = hostHeader.split(':', 1)[0];
        }
      }

      if (net.isIP(servername))
        servername = '';
      return servername;
    }

    function installListeners(agent, s, options) {
      function onFree() {
        debug('CLIENT socket onFree');
        agent.emit('free', s, options);
      }
      s.on('free', onFree);

      function onClose(err) {
        debug('CLIENT socket onClose');

        agent.totalSocketCount--;
        agent.removeSocket(s, options);
      }
      s.on('close', onClose);

      function onTimeout() {
        debug('CLIENT socket onTimeout');

        const sockets = agent.freeSockets;
        if (ObjectKeys(sockets).some((name) => sockets[name].includes(s))) {
          return s.destroy();
        }
      }
      s.on('timeout', onTimeout);

      function onRemove() {

        debug('CLIENT socket onRemove');
        agent.totalSocketCount--;
        agent.removeSocket(s, options);
        s.removeListener('close', onClose);
        s.removeListener('free', onFree);
        s.removeListener('timeout', onTimeout);
        s.removeListener('agentRemove', onRemove);
      }
      s.on('agentRemove', onRemove);

      if (agent[kOnKeylog]) {
        s.on('keylog', agent[kOnKeylog]);
      }
    }

    Agent.prototype.removeSocket = function removeSocket(s, options) {
      const name = this.getName(options);
      debug('removeSocket', name, 'writable:', s.writable);
      const sets = [this.sockets];

      if (!s.writable)
        sets.push(this.freeSockets);

      for (let sk = 0; sk < sets.length; sk++) {
        const sockets = sets[sk];

        if (sockets[name]) {
          const index = sockets[name].indexOf(s);
          if (index !== -1) {
            sockets[name].splice(index, 1);

            if (sockets[name].length === 0)
              delete sockets[name];
          }
        }
      }

      let req;
      if (this.requests[name]?.length) {
        debug('removeSocket, have a request, make a socket');
        req = this.requests[name][0];
      } else {

        const keys = ObjectKeys(this.requests);
        for (let i = 0; i < keys.length; i++) {
          const prop = keys[i];

          if (this.sockets[prop]?.length) break;
          debug('removeSocket, have a request with different origin,' +
            ' make a socket');
          req = this.requests[prop][0];
          options = req[kRequestOptions];
          break;
        }
      }

      if (req && options) {
        req[kRequestOptions] = undefined;

        this.createSocket(req, options, (err, socket) => {
          if (err) {
            handleSocketAfterProxy(err, req);
            req.onSocket(null, err);
            return;
          }

          socket.emit('free');
        });
      }

    };

    Agent.prototype.keepSocketAlive = function keepSocketAlive(socket) {
      socket.setKeepAlive(true, this.keepAliveMsecs);
      socket.unref();

      let agentTimeout = this.options.timeout || 0;
      let canKeepSocketAlive = true;

      if (socket._httpMessage?.res) {
        const keepAliveHint = socket._httpMessage.res.headers['keep-alive'];

        if (keepAliveHint) {
          const hint = /^timeout=(\d+)/.exec(keepAliveHint)?.[1];

          if (hint) {

            let serverHintTimeout = (NumberParseInt(hint) * 1000) - this.agentKeepAliveTimeoutBuffer;
            serverHintTimeout = serverHintTimeout > 0 ? serverHintTimeout : 0;
            if (serverHintTimeout === 0) {

              canKeepSocketAlive = false;
            } else if (serverHintTimeout < agentTimeout) {
              agentTimeout = serverHintTimeout;
            }
          }
        }
      }

      if (socket.timeout !== agentTimeout) {
        socket.setTimeout(agentTimeout);
      }

      return canKeepSocketAlive;
    };

    Agent.prototype.reuseSocket = function reuseSocket(socket, req) {
      debug('have free socket');
      socket.removeListener('error', freeSocketErrorListener);
      removeFreeSocketDataGuard(socket);
      req.reusedSocket = true;
      socket.ref();
    };

    Agent.prototype.destroy = function destroy() {
      const sets = [this.freeSockets, this.sockets];
      for (let s = 0; s < sets.length; s++) {
        const set = sets[s];
        const keys = ObjectKeys(set);
        for (let v = 0; v < keys.length; v++) {
          const setName = set[keys[v]];
          for (let n = 0; n < setName.length; n++) {
            setName[n].destroy();
          }
        }
      }
    };

    function setRequestSocket(agent, req, socket) {
      req.onSocket(socket);
      const agentTimeout = agent.options.timeout || 0;
      if (req.timeout === undefined || req.timeout === agentTimeout) {
        return;
      }
      socket.setTimeout(req.timeout);
    }

    function asyncResetHandle(socket) {

      const handle = socket._handle;
      if (handle && typeof handle.asyncReset === 'function') {

        handle.asyncReset(new ReusedHandle(handle.getProviderType(), handle));
        socket[async_id_symbol] = handle.getAsyncId();
      }
    }

    module.exports = {
      Agent,
      globalAgent: getGlobalAgent(getOptionValue('--use-env-proxy') ? process.env : undefined, Agent),
    };
  },

  "_http_client": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayIsArray,
      Boolean,
      Error,
      NumberIsFinite,
      ObjectAssign,
      ObjectDefineProperty,
      ObjectHasOwn,
      ObjectKeys,
      ObjectSetPrototypeOf,
      ReflectApply,
      String,
      Symbol,
    } = primordials;

    const net = require('net');
    const assert = require('internal/assert');
    const {
      kEmptyObject,
      once,
    } = require('internal/util');
    const {
      _checkIsHttpToken: checkIsHttpToken,
      freeParser,
      parsers,
      HTTPParser,
      calculateLenientFlags,
      prepareError,
      kSkipPendingData,
    } = require('_http_common');
    const { kDetachAbortSignal } = require('_http_incoming');
    const {
      kHighWaterMark,
      kUniqueHeaders,
      parseUniqueHeadersOption,
      OutgoingMessage,
    } = require('_http_outgoing');
    const Agent = require('_http_agent');
    const { Buffer } = require('buffer');
    const { defaultTriggerAsyncIdScope } = require('internal/async_hooks');
    const { URL, urlToHttpOptions, isURL } = require('internal/url');
    const {
      kOutHeaders,
      kNeedDrain,
      isTraceHTTPEnabled,
      traceBegin,
      traceEnd,
      getNextTraceEventId,
      kProxyConfig,
      checkShouldUseProxy,
    } = require('internal/http');
    const {
      ConnResetException,
      codes: {
        ERR_HTTP_HEADERS_SENT,
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_ARG_VALUE,
        ERR_INVALID_HTTP_TOKEN,
        ERR_INVALID_PROTOCOL,
        ERR_UNESCAPED_CHARACTERS,
      },
    } = require('internal/errors');
    const {
      validateInteger,
      validateBoolean,
      validateOneOf,
      validatePort,
      validateString,
    } = require('internal/validators');
    const { getTimerDuration } = require('internal/timers');
    const {
      hasObserver,
      startPerf,
      stopPerf,
    } = require('internal/perf/observe');

    const kClientRequestStatistics = Symbol('ClientRequestStatistics');

    const dc = require('diagnostics_channel');
    const onClientRequestCreatedChannel = dc.channel('http.client.request.created');
    const onClientRequestStartChannel = dc.channel('http.client.request.start');
    const onClientRequestErrorChannel = dc.channel('http.client.request.error');
    const onClientResponseFinishChannel = dc.channel('http.client.response.finish');

    function emitErrorEvent(request, error) {
      if (onClientRequestErrorChannel.hasSubscribers) {
        onClientRequestErrorChannel.publish({
          request,
          error,
        });
      }
      request.emit('error', error);
    }

    const { addAbortSignal, finished } = require('stream');

    let debug = require('internal/util/debuglog').debuglog('http', (fn) => {
      debug = fn;
    });

    const INVALID_PATH_REGEX = /[^\u0021-\u00ff]/;
    const kError = Symbol('kError');
    const kPath = Symbol('kPath');
    const kAuthority = Symbol('kAuthority');
    const kProxyRewrittenToAbsolute = Symbol('kProxyRewrittenToAbsolute');

    const HTTP_CLIENT_TRACE_EVENT_NAME = 'http.client.request';

    function validateHost(host, name) {
      if (host !== null && host !== undefined && typeof host !== 'string') {
        throw new ERR_INVALID_ARG_TYPE(`options.${name}`,
                                       ['string', 'undefined', 'null'],
                                       host);
      }
      return host;
    }

    class HTTPClientAsyncResource {
      constructor(type, req) {
        this.type = type;
        this.req = req;
      }
    }

    function getHostFromHeaderArray(headers) {
      let host;
      const isPairs = headers.length > 0 && ArrayIsArray(headers[0]);
      if (isPairs) {
        for (let i = 0; i < headers.length; i++) {
          const entry = headers[i];
          if (!ArrayIsArray(entry)) {
            throw new ERR_INVALID_ARG_VALUE(`options.headers[${i}]`, typeof entry,
                                            'must be an array when headers is passed as an array of pairs');
          }
          if (`${entry[0]}`.toLowerCase() === 'host') {
            if (host !== undefined) {
              throw new ERR_INVALID_ARG_VALUE('options.headers', '(redacted)',
                                              'must not contain duplicate Host headers');
            }
            host = `${entry[1]}`;
          }
        }
      } else {
        for (let i = 0; i + 1 < headers.length; i += 2) {
          if (`${headers[i]}`.toLowerCase() === 'host') {
            if (host !== undefined) {
              throw new ERR_INVALID_ARG_VALUE('options.headers', '(redacted)',
                                              'must not contain duplicate Host headers');
            }
            host = `${headers[i + 1]}`;
          }
        }
      }
      return host;
    }

    function authoritiesMatch(canonicalHost, hostFromHeader) {
      let parsed;
      try {
        parsed = new URL(`http://${hostFromHeader}`);
      } catch {
        return false;
      }
      if (parsed.username || parsed.password ||
          parsed.pathname !== '/' || parsed.search || parsed.hash) {
        return false;
      }
      return parsed.host === canonicalHost;
    }

    function validateRequestAuthority(pathOption, proxyAuthority, userHostHeader, headerArray) {
      validatePort(proxyAuthority.port, 'options.port', true);
      pathOption = `${pathOption}`;
      const requestBase = new URL(`http://${proxyAuthority.host}`);
      requestBase.port = proxyAuthority.port;

      const result = { requestBase };
      if (headerArray !== undefined) {
        const host = getHostFromHeaderArray(headerArray);

        if (host !== undefined && host !== requestBase.host) {
          throw new ERR_INVALID_ARG_VALUE(
            'Host in options.headers', host,
            `must match the request authority (${requestBase.host})`);
        }
      } else if (userHostHeader !== undefined) {
        if (!authoritiesMatch(requestBase.host, userHostHeader)) {
          throw new ERR_INVALID_ARG_VALUE(
            'Host in options.headers', userHostHeader,
            `must match the request authority (${requestBase.host})`);
        }
      }

      let requestURL;
      let isAbsoluteForm = false;
      try {
        requestURL = new URL(pathOption);
        isAbsoluteForm = true;
      } catch {
        if (pathOption.charCodeAt(0) !== 0x2F) {
          throw new ERR_INVALID_ARG_VALUE(
            'options.path', pathOption, 'must be in absolute-form or start with /');
        }
        requestURL = new URL(requestBase.origin + pathOption);
      }
      result.requestURL = requestURL;
      if (!isAbsoluteForm) {
        return result;
      }

      if (requestURL.username || requestURL.password) {
        requestURL.username = '';
        requestURL.password = '';
        throw new ERR_INVALID_ARG_VALUE(
          'options.path', requestURL.href, 'must not contain userinfo, use options.auth instead');
      }

      if (requestURL.protocol !== 'http:') {
        throw new ERR_INVALID_ARG_VALUE(
          'options.path', requestURL.protocol, 'must use http: scheme when specified as an absolute URL');
      }

      if (requestBase.host !== requestURL.host) {
        throw new ERR_INVALID_ARG_VALUE(
          'options.path', requestURL, `must match the request authority (${requestBase.host})`);
      }

      return result;
    }

    function rewriteForProxiedHttp(req, reqOptions, proxyAuthority, userHostHeader, headerArray) {
      if (req._header) {
        debug('request._header is already sent, skipping rewriteForProxiedHttp', reqOptions);
        return false;
      }
      const agent = req.agent;
      if (!agent || !agent[kProxyConfig]) {
        return false;
      }
      if ((reqOptions.protocol || agent.protocol) !== 'http:') {
        return false;
      }

      const shouldUseProxy = checkShouldUseProxy(agent[kProxyConfig], reqOptions);
      debug(`rewriteForProxiedHttp should use proxy for ${reqOptions.host}:${reqOptions.port}:`, shouldUseProxy);
      if (!shouldUseProxy) {
        return false;
      }

      let requestURL;
      if (req.method !== 'CONNECT' && !(req.method === 'OPTIONS' && req.path === '*')) {

        const result = validateRequestAuthority(req.path, proxyAuthority, userHostHeader, headerArray);
        if (headerArray === undefined) {
          const currentHost = req.getHeader('host');
          if (currentHost !== undefined && currentHost !== result.requestBase.host) {
            req.setHeader('Host', result.requestBase.host);
          }
        }
        requestURL = result.requestURL;
      }

      const { auth, href } = agent[kProxyConfig];
      if (auth) {
        req.setHeader('proxy-authorization', auth);
      }
      if (req.shouldKeepAlive) {
        req.setHeader('proxy-connection', 'keep-alive');
      } else {
        req.setHeader('proxy-connection', 'close');
      }

      if (requestURL !== undefined) {

        req.path = requestURL.href;
        req[kProxyRewrittenToAbsolute] = true;
      }
      debug(`updated request for HTTP proxy ${href} with ${req.path} `, req[kOutHeaders]);
      return true;
    };

    function ClientRequest(input, options, cb) {
      OutgoingMessage.call(this);

      let pathIsFromURL = false;
      if (typeof input === 'string') {
        const urlStr = input;
        input = urlToHttpOptions(new URL(urlStr));
        pathIsFromURL = true;
      } else if (isURL(input)) {

        input = urlToHttpOptions(input);
        pathIsFromURL = true;
      } else {
        cb = options;
        options = input;
        input = null;
      }

      if (typeof options === 'function') {
        cb = options;
        options = input || kEmptyObject;
      } else {
        const hasPathOverride = pathIsFromURL &&
          options != null &&
          ObjectHasOwn(options, 'path');
        if (hasPathOverride) {
          pathIsFromURL = false;
        }

        options = ObjectAssign({ __proto__: null }, input, options);
      }

      if (options.highWaterMark != null) {
        this[kHighWaterMark] = options.highWaterMark;
      }

      let agent = options.agent;
      const defaultAgent = options._defaultAgent || Agent.globalAgent;
      if (agent === false) {
        agent = new defaultAgent.constructor();
      } else if (agent === null || agent === undefined) {
        if (typeof options.createConnection !== 'function') {
          agent = defaultAgent;
        }

      } else if (typeof agent.addRequest !== 'function') {
        throw new ERR_INVALID_ARG_TYPE('options.agent',
                                       ['Agent-like Object', 'undefined', 'false'],
                                       agent);
      }
      this.agent = agent;

      const protocol = options.protocol || defaultAgent.protocol;
      let expectedProtocol = defaultAgent.protocol;
      if (this.agent?.protocol)
        expectedProtocol = this.agent.protocol;

      if (options.path) {
        const path = String(options.path);
        if (INVALID_PATH_REGEX.test(path)) {
          debug('Path contains unescaped characters: "%s"', path);
          throw new ERR_UNESCAPED_CHARACTERS('Request path');
        }
      }

      if (protocol !== expectedProtocol) {
        throw new ERR_INVALID_PROTOCOL(protocol, expectedProtocol);
      }

      const defaultPort = options.defaultPort ||
                        (this.agent?.defaultPort);

      const optsWithoutSignal = { __proto__: null, ...options };

      const port = optsWithoutSignal.port = options.port || defaultPort || 80;
      const host = optsWithoutSignal.host = validateHost(options.hostname, 'hostname') ||
                                            validateHost(options.host, 'host') || 'localhost';

      const setHost = options.setHost !== undefined ?
        Boolean(options.setHost) :
        options.setDefaultHeaders !== false;

      this._removedConnection = options.setDefaultHeaders === false;
      this._removedContLen = options.setDefaultHeaders === false;
      this._removedTE = options.setDefaultHeaders === false;

      this.socketPath = options.socketPath;

      if (options.timeout !== undefined)
        this.timeout = getTimerDuration(options.timeout, 'timeout');

      const signal = options.signal;
      if (signal) {
        addAbortSignal(signal, this);
        delete optsWithoutSignal.signal;
      }
      let method = options.method;
      if (method != null) {
        validateString(method, 'options.method');
      }

      if (method) {
        if (!checkIsHttpToken(method)) {
          throw new ERR_INVALID_HTTP_TOKEN('Method', method);
        }
        method = this.method = method.toUpperCase();
      } else {
        method = this.method = 'GET';
      }

      const maxHeaderSize = options.maxHeaderSize;
      if (maxHeaderSize !== undefined)
        validateInteger(maxHeaderSize, 'maxHeaderSize', 0);
      this.maxHeaderSize = maxHeaderSize;

      const insecureHTTPParser = options.insecureHTTPParser;
      if (insecureHTTPParser !== undefined) {
        validateBoolean(insecureHTTPParser, 'options.insecureHTTPParser');
      }

      this.insecureHTTPParser = insecureHTTPParser;

      const httpValidation = options.httpValidation;
      if (httpValidation !== undefined) {
        validateOneOf(httpValidation, 'options.httpValidation',
                      ['strict', 'relaxed', 'insecure']);
        if (insecureHTTPParser !== undefined) {
          throw new ERR_INVALID_ARG_VALUE(
            'options.httpValidation',
            httpValidation,
            'cannot be used together with options.insecureHTTPParser',
          );
        }
      }

      this.httpValidation = httpValidation;

      if (options.joinDuplicateHeaders !== undefined) {
        validateBoolean(options.joinDuplicateHeaders, 'options.joinDuplicateHeaders');
      }

      this.joinDuplicateHeaders = options.joinDuplicateHeaders;

      let path = options.path || '/';

      if (method === 'CONNECT' && pathIsFromURL && path[0] === '/') {
        path = path.slice(1) || '/';
      }

      this[kPath] = path;
      if (cb) {
        this.once('response', cb);
      }

      if (method === 'GET' ||
          method === 'HEAD' ||
          method === 'DELETE' ||
          method === 'OPTIONS' ||
          method === 'TRACE' ||
          method === 'CONNECT') {
        this.useChunkedEncodingByDefault = false;
      } else {
        this.useChunkedEncodingByDefault = true;
      }

      this._ended = false;
      this.res = null;
      this.aborted = false;
      this.timeoutCb = null;
      this.upgradeOrConnect = false;
      this.parser = null;
      this.maxHeadersCount = null;
      this.reusedSocket = false;
      this.host = host;
      this.protocol = protocol;
      this[kProxyRewrittenToAbsolute] = false;

      if (this.agent) {

        if (!this.agent.keepAlive && !NumberIsFinite(this.agent.maxSockets)) {
          this._last = true;
          this.shouldKeepAlive = false;
        } else {
          this._last = false;
          this.shouldKeepAlive = true;
        }
      }

      let hostHeaderFromOptions = host;

      const posColon = hostHeaderFromOptions.indexOf(':');
      if (posColon !== -1 &&
          hostHeaderFromOptions.includes(':', posColon + 1) &&
          hostHeaderFromOptions.charCodeAt(0) !== 91) {
        hostHeaderFromOptions = `[${hostHeaderFromOptions}]`;
      }
      const proxyAuthority = { host: hostHeaderFromOptions, port };

      if (port && +port !== defaultPort) {
        hostHeaderFromOptions += ':' + port;
      }

      this[kAuthority] = hostHeaderFromOptions;
      const headersArray = ArrayIsArray(options.headers);
      if (!headersArray) {
        if (options.headers) {
          const keys = ObjectKeys(options.headers);

          for (let i = 0; i < keys.length; i++) {
            const key = keys[i];
            this.setHeader(key, options.headers[key]);
          }
        }

        const userHostHeader = this.getHeader('host');

        if (host && !this.getHeader('host') && setHost) {
          const hostHeader = method === 'CONNECT' && options.path ?
            String(this.path) : hostHeaderFromOptions;
          this.setHeader('Host', hostHeader);
        }

        if (options.auth && !this.getHeader('Authorization')) {
          this.setHeader('Authorization', 'Basic ' +
                         Buffer.from(options.auth).toString('base64'));
        }

        if (this.getHeader('expect')) {
          if (this._header) {
            throw new ERR_HTTP_HEADERS_SENT('render');
          }

          rewriteForProxiedHttp(this, optsWithoutSignal, proxyAuthority, userHostHeader);
          this._storeHeader(this.method + ' ' + this.path + ' HTTP/1.1\r\n',
                            this[kOutHeaders]);
        } else {
          rewriteForProxiedHttp(this, optsWithoutSignal, proxyAuthority, userHostHeader);
        }
      } else {
        rewriteForProxiedHttp(this, optsWithoutSignal, proxyAuthority, undefined, options.headers);
        this._storeHeader(this.method + ' ' + this.path + ' HTTP/1.1\r\n',
                          options.headers);
      }

      this[kUniqueHeaders] = parseUniqueHeadersOption(options.uniqueHeaders);

      if (this.agent) {
        this.agent.addRequest(this, optsWithoutSignal);
      } else {

        this._last = true;
        this.shouldKeepAlive = false;
        let opts = optsWithoutSignal;
        if (opts.path || opts.socketPath) {
          opts = { ...optsWithoutSignal };
          if (opts.socketPath) {
            opts.path = opts.socketPath;
          } else {
            opts.path &&= undefined;
          }
        }
        if (typeof opts.createConnection === 'function') {
          const oncreate = once((err, socket) => {
            if (err) {
              process.nextTick(() => emitErrorEvent(this, err));
            } else {
              this.onSocket(socket);
            }
          });

          try {
            const newSocket = opts.createConnection(opts, oncreate);
            if (newSocket) {
              oncreate(null, newSocket);
            }
          } catch (err) {
            oncreate(err);
          }
        } else {
          debug('CLIENT use net.createConnection', opts);
          this.onSocket(net.createConnection(opts));
        }
      }
      if (onClientRequestCreatedChannel.hasSubscribers) {
        onClientRequestCreatedChannel.publish({
          request: this,
        });
      }
    }
    ObjectSetPrototypeOf(ClientRequest.prototype, OutgoingMessage.prototype);
    ObjectSetPrototypeOf(ClientRequest, OutgoingMessage);

    ObjectDefineProperty(ClientRequest.prototype, 'path', {
      __proto__: null,
      get() {
        return this[kPath];
      },
      set(value) {
        const path = String(value);
        if (INVALID_PATH_REGEX.test(path)) {
          throw new ERR_UNESCAPED_CHARACTERS('Request path');
        }
        this[kPath] = path;
      },
      configurable: true,
      enumerable: true,
    });

    ClientRequest.prototype._finish = function _finish() {
      OutgoingMessage.prototype._finish.call(this);
      if (hasObserver('http')) {
        startPerf(this, kClientRequestStatistics, {
          type: 'http',
          name: 'HttpClient',
          detail: {
            req: {
              method: this.method,

              url: this[kProxyRewrittenToAbsolute] ?
                this.path :
                `${this.protocol}//${this[kAuthority]}${this.path}`,
              headers: typeof this.getHeaders === 'function' ? this.getHeaders() : {},
            },
          },
        });
      }
      if (onClientRequestStartChannel.hasSubscribers) {
        onClientRequestStartChannel.publish({
          request: this,
        });
      }
      if (isTraceHTTPEnabled()) {
        this._traceEventId = getNextTraceEventId();
        traceBegin(HTTP_CLIENT_TRACE_EVENT_NAME, this._traceEventId);
      }
    };

    ClientRequest.prototype._implicitHeader = function _implicitHeader() {
      if (this._header) {
        throw new ERR_HTTP_HEADERS_SENT('render');
      }
      this._storeHeader(this.method + ' ' + this.path + ' HTTP/1.1\r\n',
                        this[kOutHeaders]);
    };

    ClientRequest.prototype.abort = function abort() {
      if (this.aborted) {
        return;
      }
      this.aborted = true;
      process.nextTick(emitAbortNT, this);
      this.destroy();
    };

    ClientRequest.prototype.destroy = function destroy(err) {
      if (this.destroyed) {
        return this;
      }
      this.destroyed = true;

      if (this.res) {
        this.res._dump();
      }

      if (this.writableFinished && this.res?.complete) {
        return this;
      }

      this[kError] = err;
      this.socket?.destroy(err);

      return this;
    };

    function emitAbortNT(req) {
      req.emit('abort');
    }

    function ondrain() {
      const msg = this._httpMessage;
      if (msg && !msg.finished && msg[kNeedDrain]) {
        msg[kNeedDrain] = false;
        msg.emit('drain');
      }
    }

    function socketCloseListener() {
      const socket = this;
      const req = socket._httpMessage;
      debug('HTTP socket close');

      const parser = socket.parser;
      const res = req.res;

      req.destroyed = true;
      if (res) {

        if (!res.complete) {
          res.destroy(new ConnResetException('aborted',
                                             req[kError] ? { cause: req[kError] } : undefined));
        }
        req._closed = true;
        req.emit('close');
        if (!res.aborted && res.readable) {
          res.push(null);
        }
      } else {
        if (!req.socket._hadError) {

          req.socket._hadError = true;
          emitErrorEvent(req, new ConnResetException('socket hang up'));
        }
        req._closed = true;
        req.emit('close');
      }

      if (req.outputData)
        req.outputData.length = 0;

      if (parser) {
        parser.finish();
        freeParser(parser, req, socket);
      }
    }

    function socketErrorListener(err) {
      const socket = this;
      const req = socket._httpMessage;
      debug('SOCKET ERROR:', err.message, err.stack);

      if (req) {

        socket._hadError = true;
        emitErrorEvent(req, err);

        req[kError] ||= err;
      }

      const parser = socket.parser;
      if (parser) {
        parser.finish();
        freeParser(parser, req, socket);
      }

      socket.removeListener('data', socketOnData);
      socket.removeListener('end', socketOnEnd);
      socket.destroy();
    }

    function socketOnEnd() {
      const socket = this;
      const req = this._httpMessage;
      const parser = this.parser;

      if (!req.res && !req.socket._hadError) {

        req.socket._hadError = true;
        emitErrorEvent(req, new ConnResetException('socket hang up'));
      }
      if (parser) {
        parser.finish();
        freeParser(parser, req, socket);
      }
      socket.destroy();
    }

    function socketOnData(d) {
      const socket = this;
      const req = this._httpMessage;
      const parser = this.parser;

      assert(parser && parser.socket === socket);

      const ret = parser.execute(d);
      if (ret instanceof Error) {
        prepareError(ret, parser, d);
        debug('parse error', ret);
        freeParser(parser, req, socket);
        socket.removeListener('data', socketOnData);
        socket.removeListener('end', socketOnEnd);
        socket.destroy();
        req.socket._hadError = true;
        emitErrorEvent(req, ret);
      } else if (parser.incoming?.upgrade) {

        const bytesParsed = ret;
        const res = parser.incoming;
        req.res = res;

        socket.removeListener('data', socketOnData);
        socket.removeListener('end', socketOnEnd);
        socket.removeListener('drain', ondrain);

        if (req.timeoutCb) socket.removeListener('timeout', req.timeoutCb);
        socket.removeListener('timeout', responseOnTimeout);

        parser.finish();
        freeParser(parser, req, socket);

        const bodyHead = d.slice(bytesParsed, d.length);

        const eventName = req.method === 'CONNECT' ? 'connect' : 'upgrade';
        if (req.listenerCount(eventName) > 0) {
          req.upgradeOrConnect = true;

          socket.emit('agentRemove');
          socket.removeListener('close', socketCloseListener);
          socket.removeListener('error', socketErrorListener);

          socket._httpMessage = null;
          socket.readableFlowing = null;

          req.emit(eventName, res, socket, bodyHead);
          req.destroyed = true;
          req._closed = true;
          req.emit('close');
        } else {

          socket.destroy();
        }
      } else if (parser.incoming?.complete &&

                 !statusIsInformational(parser.incoming.statusCode)) {
        socket.removeListener('data', socketOnData);
        socket.removeListener('end', socketOnEnd);
        socket.removeListener('drain', ondrain);
        freeParser(parser, req, socket);
      }
    }

    function statusIsInformational(status) {

      return (status < 200 && status >= 100 && status !== 101);
    }

    function parserOnIncomingClient(res, shouldKeepAlive) {
      const socket = this.socket;
      const req = socket._httpMessage;

      debug('AGENT incoming response!');

      if (req.res) {

        socket.destroy();
        if (socket.parser) {

          socket.parser.incoming = req.res;
          socket.parser.incoming[kSkipPendingData] = true;
        }
        return 0;
      }
      req.res = res;

      if (res.upgrade)
        return 2;

      const method = req.method;
      if (method === 'CONNECT') {
        res.upgrade = true;
        return 2;
      }

      if (statusIsInformational(res.statusCode)) {

        req.res = null;

        if (res.statusCode === 100) {
          req.emit('continue');
        }

        req.emit('information', {
          statusCode: res.statusCode,
          statusMessage: res.statusMessage,
          httpVersion: res.httpVersion,
          httpVersionMajor: res.httpVersionMajor,
          httpVersionMinor: res.httpVersionMinor,
          headers: res.headers,
          rawHeaders: res.rawHeaders,
        });

        return 1;
      }

      if (req.shouldKeepAlive && !shouldKeepAlive && !req.upgradeOrConnect) {

        req.shouldKeepAlive = false;
      }

      if (req[kClientRequestStatistics] && hasObserver('http')) {
        stopPerf(req, kClientRequestStatistics, {
          detail: {
            res: {
              statusCode: res.statusCode,
              statusMessage: res.statusMessage,
              headers: res.headers,
            },
          },
        });
      }
      if (onClientResponseFinishChannel.hasSubscribers) {
        onClientResponseFinishChannel.publish({
          request: req,
          response: res,
        });
      }
      if (isTraceHTTPEnabled() && typeof req._traceEventId === 'number') {
        traceEnd(HTTP_CLIENT_TRACE_EVENT_NAME, req._traceEventId, {
          path: req.path,
          statusCode: res.statusCode,
        });
      }
      req.res = res;
      res.req = req;

      res.on('end', responseOnEnd);
      req.on('finish', requestOnFinish);
      socket.on('timeout', responseOnTimeout);

      if (req.aborted || !req.emit('response', res))
        res._dump();

      if (method === 'HEAD')
        return 1;

      if (res.statusCode === 304) {
        res.complete = true;
        return 1;
      }

      return 0;
    }

    function responseKeepAlive(req) {
      const socket = req.socket;

      debug('AGENT socket keep-alive');
      if (req.timeoutCb) {
        socket.setTimeout(0, req.timeoutCb);
        req.timeoutCb = null;
      }
      socket.removeListener('close', socketCloseListener);
      socket.removeListener('error', socketErrorListener);
      socket.removeListener('data', socketOnData);
      socket.removeListener('end', socketOnEnd);

      const asyncId = socket._handle ? socket._handle.getAsyncId() : undefined;

      defaultTriggerAsyncIdScope(asyncId, process.nextTick, emitFreeNT, req);

      req.destroyed = true;
      if (req.res) {

        req.res.socket = null;
      }
    }

    function responseOnEnd() {
      const req = this.req;
      const socket = req.socket;

      this[kDetachAbortSignal]();

      if (socket) {
        if (req.timeoutCb) socket.removeListener('timeout', emitRequestTimeout);
        socket.removeListener('timeout', responseOnTimeout);
      }

      req._ended = true;

      if (!req.shouldKeepAlive) {
        if (socket.writable) {
          debug('AGENT socket.destroySoon()');
          if (typeof socket.destroySoon === 'function')
            socket.destroySoon();
          else
            socket.end();
        }
        assert(!socket.writable);
      } else if (req.writableFinished && !this.aborted) {
        assert(req.finished);

        responseKeepAlive(req);
      }
    }

    function responseOnTimeout() {
      const req = this._httpMessage;
      if (!req) return;
      const res = req.res;
      if (!res) return;
      res.emit('timeout');
    }

    function requestOnFinish() {
      const req = this;

      if (req.shouldKeepAlive && req._ended && !req.destroyed)
        responseKeepAlive(req);
    }

    function emitFreeNT(req) {
      req._closed = true;
      req.emit('close');
      if (req.socket) {
        req.socket.emit('free');
      }
    }

    function tickOnSocket(req, socket) {
      const parser = parsers.alloc();
      req.socket = socket;
      const lenientFlags = calculateLenientFlags(req.httpValidation, req.insecureHTTPParser);
      parser.initialize(HTTPParser.RESPONSE,
                        new HTTPClientAsyncResource('HTTPINCOMINGMESSAGE', req),
                        req.maxHeaderSize || 0,
                        lenientFlags);
      parser.socket = socket;
      parser.outgoing = req;
      req.parser = parser;

      socket.parser = parser;
      socket._httpMessage = req;

      if (typeof req.maxHeadersCount === 'number') {
        parser.maxHeaderPairs = req.maxHeadersCount << 1;
      }

      parser.joinDuplicateHeaders = req.joinDuplicateHeaders;

      parser.onIncoming = parserOnIncomingClient;
      socket.on('data', socketOnData);
      socket.on('end', socketOnEnd);
      socket.on('close', socketCloseListener);
      socket.on('drain', ondrain);

      if (
        req.timeout !== undefined ||
        (req.agent?.options?.timeout)
      ) {
        listenSocketTimeout(req);
      }
      req.emit('socket', socket);
    }

    function emitRequestTimeout() {
      const req = this._httpMessage;
      if (req) {
        req.emit('timeout');
      }
    }

    function listenSocketTimeout(req) {
      if (req.timeoutCb) {
        return;
      }

      req.timeoutCb = emitRequestTimeout;

      if (req.socket) {
        req.socket.once('timeout', emitRequestTimeout);
      } else {
        req.on('socket', (socket) => {
          socket.once('timeout', emitRequestTimeout);
        });
      }
    }

    ClientRequest.prototype.onSocket = function onSocket(socket, err) {

      if (socket && !err) {
        socket._httpMessage = this;
        socket.on('error', socketErrorListener);
      }
      process.nextTick(onSocketNT, this, socket, err);
    };

    function onSocketNT(req, socket, err) {
      if (req.destroyed || err) {
        req.destroyed = true;

        function _destroy(req, err) {
          if (!req.aborted && !err) {
            err = new ConnResetException('socket hang up');
          }

          if (err && err.code !== 'ERR_PROXY_TUNNEL' &&
              !socket?._hadError) {
            emitErrorEvent(req, err);
          }
          req._closed = true;
          req.emit('close');
        }

        if (socket) {
          if (!err && req.agent && !socket.destroyed) {
            socket.emit('free');
            socket.removeListener('error', socketErrorListener);
          } else {
            finished(socket.destroy(err || req[kError]), (er) => {
              if (er?.code === 'ERR_STREAM_PREMATURE_CLOSE') {
                er = null;
              }
              _destroy(req, er || err);
            });
            return;
          }
        }

        _destroy(req, err || req[kError]);
      } else {
        tickOnSocket(req, socket);
        req._flush();
      }
    }

    ClientRequest.prototype._deferToConnect = _deferToConnect;
    function _deferToConnect(method, arguments_) {

      const callSocketMethod = () => {
        if (method)
          ReflectApply(this.socket[method], this.socket, arguments_);
      };

      const onSocket = () => {
        if (this.socket.writable) {
          callSocketMethod();
        } else {
          this.socket.once('connect', callSocketMethod);
        }
      };

      if (!this.socket) {
        this.once('socket', onSocket);
      } else {
        onSocket();
      }
    }

    ClientRequest.prototype.setTimeout = function setTimeout(msecs, callback) {
      if (this._ended) {
        return this;
      }

      listenSocketTimeout(this);
      msecs = getTimerDuration(msecs, 'msecs');
      if (callback) this.once('timeout', callback);

      if (this.socket) {
        setSocketTimeout(this.socket, msecs);
      } else {
        this.once('socket', (sock) => setSocketTimeout(sock, msecs));
      }

      return this;
    };

    function setSocketTimeout(sock, msecs) {
      if (sock.connecting) {
        sock.once('connect', function() {
          sock.setTimeout(msecs);
        });
      } else {
        sock.setTimeout(msecs);
      }
    }

    ClientRequest.prototype.setNoDelay = function setNoDelay(noDelay) {
      this._deferToConnect('setNoDelay', [noDelay]);
    };

    ClientRequest.prototype.setSocketKeepAlive =
        function setSocketKeepAlive(enable, initialDelay) {
          this._deferToConnect('setKeepAlive', [enable, initialDelay]);
        };

    ClientRequest.prototype.clearTimeout = function clearTimeout(cb) {
      this.setTimeout(0, cb);
    };

    module.exports = {
      ClientRequest,
    };
  },

  "_http_common": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      MathMin,
      Symbol,
      Uint8Array,
    } = primordials;
    const { setImmediate } = require('timers');

    const { methods, allMethods, HTTPParser } = internalBinding('http_parser');
    const { getOptionValue } = require('internal/options');
    const insecureHTTPParser = getOptionValue('--insecure-http-parser');

    const FreeList = require('internal/freelist');
    const incoming = require('_http_incoming');
    const {
      IncomingMessage,
      readStart,
      readStop,
    } = incoming;

    const kIncomingMessage = Symbol('IncomingMessage');
    const kSkipPendingData = Symbol('SkipPendingData');
    const kOnMessageBegin = HTTPParser.kOnMessageBegin | 0;
    const kOnHeaders = HTTPParser.kOnHeaders | 0;
    const kOnHeadersComplete = HTTPParser.kOnHeadersComplete | 0;
    const kOnBody = HTTPParser.kOnBody | 0;
    const kOnMessageComplete = HTTPParser.kOnMessageComplete | 0;
    const kOnExecute = HTTPParser.kOnExecute | 0;
    const kOnTimeout = HTTPParser.kOnTimeout | 0;

    const MAX_HEADER_PAIRS = 2000;

    function parserOnHeaders(headers, url) {

      const capacity = this.maxHeaderPairs - this._headers.length;
      if (this.maxHeaderPairs <= 0 || capacity >= headers.length) {
        this._headers.push(...headers);
      } else if (capacity > 0) {
        this._headers.push(...headers.slice(0, capacity));
      }
      this._url += url;
    }

    const HTTP_VERSION_1_1 = '1.1';

    function parserOnHeadersComplete(versionMajor, versionMinor, headers, method,
                                     url, statusCode, statusMessage, upgrade,
                                     shouldKeepAlive) {
      const parser = this;
      const { socket } = parser;

      if (headers === undefined) {
        headers = parser._headers;
        parser._headers = [];
      }

      if (url === undefined) {
        url = parser._url;
        parser._url = '';
      }

      const ParserIncomingMessage = (socket?.server?.[kIncomingMessage]) ||
                                     IncomingMessage;

      const incoming = parser.incoming = new ParserIncomingMessage(socket);
      incoming.httpVersionMajor = versionMajor;
      incoming.httpVersionMinor = versionMinor;
      incoming.httpVersion = versionMajor === 1 && versionMinor === 1 ?
        HTTP_VERSION_1_1 :
        `${versionMajor}.${versionMinor}`;
      incoming.joinDuplicateHeaders = socket?.server?.joinDuplicateHeaders ||
                                      parser.joinDuplicateHeaders;
      incoming.url = url;
      incoming.upgrade = upgrade;

      let n = headers.length;

      if (parser.maxHeaderPairs > 0)
        n = MathMin(n, parser.maxHeaderPairs);

      incoming._addHeaderLines(headers, n);

      if (typeof method === 'number') {

        incoming.method = allMethods[method];
      } else {

        incoming.statusCode = statusCode;
        incoming.statusMessage = statusMessage;
      }

      return parser.onIncoming(incoming, shouldKeepAlive);
    }

    function parserOnBody(b) {
      const stream = this.incoming;

      if (stream === null || stream[kSkipPendingData])
        return;

      if (!stream._dumped) {
        const ret = stream.push(b);
        if (!ret)
          readStop(this.socket);
      }
    }

    function parserOnMessageComplete() {
      const parser = this;
      const stream = parser.incoming;

      if (stream !== null && !stream[kSkipPendingData]) {
        stream.complete = true;

        const headers = parser._headers;
        if (headers.length) {
          stream._addHeaderLines(headers, headers.length);
          parser._headers = [];
          parser._url = '';
        }

        stream.push(null);
      }

      readStart(parser.socket);
    }

    const parsers = new FreeList('parsers', 1000, function parsersCb() {
      const parser = new HTTPParser();

      cleanParser(parser);

      parser[kOnHeaders] = parserOnHeaders;
      parser[kOnHeadersComplete] = parserOnHeadersComplete;
      parser[kOnBody] = parserOnBody;
      parser[kOnMessageComplete] = parserOnMessageComplete;

      return parser;
    });

    function closeParserInstance(parser) { parser.close(); }

    function freeParser(parser, req, socket) {
      if (parser) {
        if (parser._consumed)
          parser.unconsume();
        parser.remove();
        cleanParser(parser);
        if (parsers.free(parser) === false) {

          setImmediate(closeParserInstance, parser);
        } else {

          parser.free();
        }
      }
      if (req) {
        req.parser = null;
      }
      if (socket) {
        socket.parser = null;
      }
    }

    const tokenRegExp = /^[\^_`a-zA-Z\-0-9!#$%&'*+.|~]+$/;
    const validTokenChars = new Uint8Array([
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 1, 0, 1, 1, 1, 1, 1, 0, 0, 1, 1, 0, 1, 1, 0,
      1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 0, 0, 0, 0, 0, 0,
      0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
      1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 0, 0, 0, 1, 1,
      1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
      1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 0, 1, 0, 1, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
    ]);

    function checkIsHttpToken(val) {
      if (val.length >= 10) {
        return tokenRegExp.test(val);
      }

      if (val.length === 0) return false;

      for (let i = 0; i < val.length; i++) {
        if (!validTokenChars[val.charCodeAt(i)]) {
          return false;
        }
      }
      return true;
    }

    const strictHeaderCharRegex = /[^\t\x20-\x7e\x80-\xff]/;

    const lenientHeaderCharRegex = /[\x00\x0a\x0d]|[^\x00-\xff]/;

    function checkInvalidHeaderChar(val, lenient = false) {
      const regex = lenient ? lenientHeaderCharRegex : strictHeaderCharRegex;
      return regex.test(val);
    }

    function cleanParser(parser) {
      parser._headers = [];
      parser._url = '';
      parser.socket = null;
      parser.incoming = null;
      parser.outgoing = null;
      parser.maxHeaderPairs = MAX_HEADER_PAIRS;
      parser[kOnMessageBegin] = null;
      parser[kOnExecute] = null;
      parser[kOnTimeout] = null;
      parser._consumed = false;
      parser.onIncoming = null;
      parser.joinDuplicateHeaders = null;
    }

    function prepareError(err, parser, rawPacket) {
      err.rawPacket = rawPacket || parser.getCurrentBuffer();
      if (typeof err.reason === 'string')
        err.message = `Parse Error: ${err.reason}`;
    }

    let warnedLenient = false;

    function isLenient() {
      if (insecureHTTPParser && !warnedLenient) {
        warnedLenient = true;
        process.emitWarning('Using insecure HTTP parsing');
      }
      return insecureHTTPParser;
    }

    function calculateLenientFlags(httpValidation, insecureHTTPParserOption) {
      if (httpValidation === 'strict') {
        return HTTPParser.kLenientNone | 0;
      } else if (httpValidation === 'relaxed') {
        return HTTPParser.kLenientHeaderValueRelaxed | 0;
      } else if (httpValidation === 'insecure') {
        return HTTPParser.kLenientAll | 0;
      }
      const lenient = insecureHTTPParserOption === undefined ?
        isLenient() : insecureHTTPParserOption;
      return lenient ? HTTPParser.kLenientAll | 0 : HTTPParser.kLenientNone | 0;
    }

    module.exports = {
      _checkInvalidHeaderChar: checkInvalidHeaderChar,
      _checkIsHttpToken: checkIsHttpToken,
      chunkExpression: /(?:^|\W)chunked(?:$|\W)/i,
      continueExpression: /(?:^|\W)100-continue(?:$|\W)/i,
      CRLF: '\r\n',
      freeParser,
      methods,
      parsers,
      kIncomingMessage,
      HTTPParser,
      isLenient,
      calculateLenientFlags,
      prepareError,
      kSkipPendingData,
    };
  },

  "_http_incoming": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ObjectDefineProperty,
      ObjectSetPrototypeOf,
      Symbol,
    } = primordials;

    const { Readable, finished } = require('stream');

    const { AbortController } = require('internal/abort_controller');

    const kHeaders = Symbol('kHeaders');
    const kHeadersDistinct = Symbol('kHeadersDistinct');
    const kHeadersCount = Symbol('kHeadersCount');
    const kTrailers = Symbol('kTrailers');
    const kTrailersDistinct = Symbol('kTrailersDistinct');
    const kTrailersCount = Symbol('kTrailersCount');
    const kAbortController = Symbol('kAbortController');
    const kAbortSignalSocket = Symbol('kAbortSignalSocket');
    const kAbortSignalListener = Symbol('kAbortSignalListener');
    const kAbortSignalDetached = Symbol('kAbortSignalDetached');
    const kAttachAbortSignal = Symbol('kAttachAbortSignal');
    const kDetachAbortSignal = Symbol('kDetachAbortSignal');

    function readStart(socket) {
      if (socket && !socket._paused && socket.readable)
        socket.resume();
    }

    function readStop(socket) {
      if (socket)
        socket.pause();
    }

    function IncomingMessage(socket) {
      Readable.call(this);

      if (socket) {
        const hwm = socket.readableHighWaterMark;
        if (this._readableState.highWaterMark !== hwm) {
          this._readableState.highWaterMark = hwm;
        }
      }

      this._readableState.readingMore = true;

      this.socket = socket;

      this.httpVersionMajor = null;
      this.httpVersionMinor = null;
      this.httpVersion = null;
      this.complete = false;
      this[kHeaders] = null;
      this[kHeadersCount] = 0;
      this.rawHeaders = [];
      this[kTrailers] = null;
      this[kTrailersCount] = 0;
      this.rawTrailers = [];
      this.joinDuplicateHeaders = false;
      this.aborted = false;

      this.upgrade = null;

      this.url = '';
      this.method = null;

      this.statusCode = null;
      this.statusMessage = null;
      this.client = socket;

      this._consuming = false;

      this._dumped = false;
      this[kAbortController] = null;
      this[kAbortSignalSocket] = null;
      this[kAbortSignalListener] = null;
      this[kAbortSignalDetached] = false;
    }
    ObjectSetPrototypeOf(IncomingMessage.prototype, Readable.prototype);
    ObjectSetPrototypeOf(IncomingMessage, Readable);

    ObjectDefineProperty(IncomingMessage.prototype, 'connection', {
      __proto__: null,
      get: function() {
        return this.socket;
      },
      set: function(val) {
        this.socket = val;
      },
    });

    ObjectDefineProperty(IncomingMessage.prototype, 'headers', {
      __proto__: null,
      get: function() {
        if (!this[kHeaders]) {
          this[kHeaders] = {};

          const src = this.rawHeaders;
          const dst = this[kHeaders];

          for (let n = 0; n < this[kHeadersCount]; n += 2) {
            this._addHeaderLine(src[n + 0], src[n + 1], dst);
          }
        }
        return this[kHeaders];
      },
      set: function(val) {
        this[kHeaders] = val;
      },
    });

    ObjectDefineProperty(IncomingMessage.prototype, 'headersDistinct', {
      __proto__: null,
      get: function() {
        if (!this[kHeadersDistinct]) {
          this[kHeadersDistinct] = { __proto__: null };

          const src = this.rawHeaders;
          const dst = this[kHeadersDistinct];

          for (let n = 0; n < this[kHeadersCount]; n += 2) {
            this._addHeaderLineDistinct(src[n + 0], src[n + 1], dst);
          }
        }
        return this[kHeadersDistinct];
      },
      set: function(val) {
        this[kHeadersDistinct] = val;
      },
    });

    ObjectDefineProperty(IncomingMessage.prototype, 'trailers', {
      __proto__: null,
      get: function() {
        if (!this[kTrailers]) {
          this[kTrailers] = {};

          const src = this.rawTrailers;
          const dst = this[kTrailers];

          for (let n = 0; n < this[kTrailersCount]; n += 2) {
            this._addHeaderLine(src[n + 0], src[n + 1], dst);
          }
        }
        return this[kTrailers];
      },
      set: function(val) {
        this[kTrailers] = val;
      },
    });

    ObjectDefineProperty(IncomingMessage.prototype, 'trailersDistinct', {
      __proto__: null,
      get: function() {
        if (!this[kTrailersDistinct]) {
          this[kTrailersDistinct] = { __proto__: null };

          const src = this.rawTrailers;
          const dst = this[kTrailersDistinct];

          for (let n = 0; n < this[kTrailersCount]; n += 2) {
            this._addHeaderLineDistinct(src[n + 0], src[n + 1], dst);
          }
        }
        return this[kTrailersDistinct];
      },
      set: function(val) {
        this[kTrailersDistinct] = val;
      },
    });

    ObjectDefineProperty(IncomingMessage.prototype, 'signal', {
      __proto__: null,
      configurable: true,
      get: function() {
        if (this[kAbortController] === null) {
          const ac = new AbortController();
          this[kAbortController] = ac;
          if (this.destroyed && (!this.readableEnded || !this.complete)) {
            ac.abort();
          } else {
            this[kAttachAbortSignal]();
          }
        }
        return this[kAbortController].signal;
      },
    });

    IncomingMessage.prototype[kAttachAbortSignal] = function() {
      if (this[kAbortController].signal.aborted ||
          this[kAbortSignalDetached] ||
          this[kAbortSignalListener] !== null) {
        return;
      }

      const socket = this.socket;
      if (!socket) {
        return;
      }

      if (socket.destroyed) {
        abortSignal(this);
        return;
      }

      this[kAbortSignalSocket] = socket;
      this[kAbortSignalListener] = () => {
        abortSignal(this);
      };
      socket.once('close', this[kAbortSignalListener]);
    };

    IncomingMessage.prototype[kDetachAbortSignal] = function() {
      const socket = this[kAbortSignalSocket];
      const listener = this[kAbortSignalListener];
      this[kAbortSignalDetached] = true;
      this[kAbortSignalSocket] = null;
      this[kAbortSignalListener] = null;
      if (socket !== null && listener !== null) {
        socket.removeListener('close', listener);
      }
    };

    IncomingMessage.prototype.setTimeout = function setTimeout(msecs, callback) {
      if (callback)
        this.on('timeout', callback);
      this.socket.setTimeout(msecs);
      return this;
    };

    IncomingMessage.prototype._read = function _read() {
      if (!this._consuming) {
        this._readableState.readingMore = false;
        this._consuming = true;
      }

      if (this.socket.readable)
        readStart(this.socket);
    };

    IncomingMessage.prototype._destroy = function _destroy(err, cb) {
      if (!this.readableEnded || !this.complete) {
        this.aborted = true;
        this.emit('aborted');
        abortSignal(this);
      }

      if (this.socket && !this.socket.destroyed && this.aborted) {
        this.socket.destroy(err);
        const cleanup = finished(this.socket, (e) => {
          if (e?.code === 'ERR_STREAM_PREMATURE_CLOSE') {
            e = null;
          }
          cleanup();
          process.nextTick(onError, this, e || err, cb);
        });
      } else if (err == null && !this.aborted) {

        cb();
      } else {
        process.nextTick(onError, this, err, cb);
      }
    };

    function abortSignal(self) {
      self[kDetachAbortSignal]();
      if (self[kAbortController] !== null) {
        self[kAbortController].abort();
      }
    }

    IncomingMessage.prototype._addHeaderLines = _addHeaderLines;
    function _addHeaderLines(headers, n) {
      if (headers?.length) {
        let dest;
        if (this.complete) {
          this.rawTrailers = headers;
          this[kTrailersCount] = n;
          dest = this[kTrailers];
        } else {
          this.rawHeaders = headers;
          this[kHeadersCount] = n;
          dest = this[kHeaders];
        }

        if (dest) {
          for (let i = 0; i < n; i += 2) {
            this._addHeaderLine(headers[i], headers[i + 1], dest);
          }
        }
      }
    }

    const kFirstWins = 0;
    const kJoinComma = 1;
    const kJoinSemicolon = 2;
    const kArray = 3;

    function knownField(name, merge) {
      return { name, merge };
    }

    const kAge = knownField('age', kFirstWins);
    const kHost = knownField('host', kFirstWins);
    const kFrom = knownField('from', kFirstWins);
    const kETag = knownField('etag', kFirstWins);
    const kServer = knownField('server', kFirstWins);
    const kReferer = knownField('referer', kFirstWins);
    const kExpires = knownField('expires', kFirstWins);
    const kLocation = knownField('location', kFirstWins);
    const kUserAgent = knownField('user-agent', kFirstWins);
    const kRetryAfter = knownField('retry-after', kFirstWins);
    const kContentType = knownField('content-type', kFirstWins);
    const kMaxForwards = knownField('max-forwards', kFirstWins);
    const kAuthorization = knownField('authorization', kFirstWins);
    const kLastModified = knownField('last-modified', kFirstWins);
    const kContentLength = knownField('content-length', kFirstWins);
    const kIfModifiedSince = knownField('if-modified-since', kFirstWins);
    const kProxyAuthorization = knownField('proxy-authorization', kFirstWins);
    const kIfUnmodifiedSince = knownField('if-unmodified-since', kFirstWins);

    const kDate = knownField('date', kJoinComma);
    const kVary = knownField('vary', kJoinComma);
    const kOrigin = knownField('origin', kJoinComma);
    const kExpect = knownField('expect', kJoinComma);
    const kAccept = knownField('accept', kJoinComma);
    const kUpgrade = knownField('upgrade', kJoinComma);
    const kIfMatch = knownField('if-match', kJoinComma);
    const kConnection = knownField('connection', kJoinComma);
    const kCacheControl = knownField('cache-control', kJoinComma);
    const kIfNoneMatch = knownField('if-none-match', kJoinComma);
    const kAcceptEncoding = knownField('accept-encoding', kJoinComma);
    const kAcceptLanguage = knownField('accept-language', kJoinComma);
    const kXForwardedFor = knownField('x-forwarded-for', kJoinComma);
    const kContentEncoding = knownField('content-encoding', kJoinComma);
    const kXForwardedHost = knownField('x-forwarded-host', kJoinComma);
    const kTransferEncoding = knownField('transfer-encoding', kJoinComma);
    const kXForwardedProto = knownField('x-forwarded-proto', kJoinComma);

    const kCookie = knownField('cookie', kJoinSemicolon);

    const kSetCookie = knownField('set-cookie', kArray);

    function matchKnownFields(field, lowercased) {
      switch (field.length) {
        case 3:
          if (field === 'Age' || field === 'age') return kAge;
          break;
        case 4:
          if (field === 'Host' || field === 'host') return kHost;
          if (field === 'From' || field === 'from') return kFrom;
          if (field === 'ETag' || field === 'etag') return kETag;
          if (field === 'Date' || field === 'date') return kDate;
          if (field === 'Vary' || field === 'vary') return kVary;
          break;
        case 6:
          if (field === 'Server' || field === 'server') return kServer;
          if (field === 'Cookie' || field === 'cookie') return kCookie;
          if (field === 'Origin' || field === 'origin') return kOrigin;
          if (field === 'Expect' || field === 'expect') return kExpect;
          if (field === 'Accept' || field === 'accept') return kAccept;
          break;
        case 7:
          if (field === 'Referer' || field === 'referer') return kReferer;
          if (field === 'Expires' || field === 'expires') return kExpires;
          if (field === 'Upgrade' || field === 'upgrade') return kUpgrade;
          break;
        case 8:
          if (field === 'Location' || field === 'location')
            return kLocation;
          if (field === 'If-Match' || field === 'if-match')
            return kIfMatch;
          break;
        case 10:
          if (field === 'User-Agent' || field === 'user-agent')
            return kUserAgent;
          if (field === 'Set-Cookie' || field === 'set-cookie')
            return kSetCookie;
          if (field === 'Connection' || field === 'connection')
            return kConnection;
          break;
        case 11:
          if (field === 'Retry-After' || field === 'retry-after')
            return kRetryAfter;
          break;
        case 12:
          if (field === 'Content-Type' || field === 'content-type')
            return kContentType;
          if (field === 'Max-Forwards' || field === 'max-forwards')
            return kMaxForwards;
          break;
        case 13:
          if (field === 'Authorization' || field === 'authorization')
            return kAuthorization;
          if (field === 'Last-Modified' || field === 'last-modified')
            return kLastModified;
          if (field === 'Cache-Control' || field === 'cache-control')
            return kCacheControl;
          if (field === 'If-None-Match' || field === 'if-none-match')
            return kIfNoneMatch;
          break;
        case 14:
          if (field === 'Content-Length' || field === 'content-length')
            return kContentLength;
          break;
        case 15:
          if (field === 'Accept-Encoding' || field === 'accept-encoding')
            return kAcceptEncoding;
          if (field === 'Accept-Language' || field === 'accept-language')
            return kAcceptLanguage;
          if (field === 'X-Forwarded-For' || field === 'x-forwarded-for')
            return kXForwardedFor;
          break;
        case 16:
          if (field === 'Content-Encoding' || field === 'content-encoding')
            return kContentEncoding;
          if (field === 'X-Forwarded-Host' || field === 'x-forwarded-host')
            return kXForwardedHost;
          break;
        case 17:
          if (field === 'If-Modified-Since' || field === 'if-modified-since')
            return kIfModifiedSince;
          if (field === 'Transfer-Encoding' || field === 'transfer-encoding')
            return kTransferEncoding;
          if (field === 'X-Forwarded-Proto' || field === 'x-forwarded-proto')
            return kXForwardedProto;
          break;
        case 19:
          if (field === 'Proxy-Authorization' || field === 'proxy-authorization')
            return kProxyAuthorization;
          if (field === 'If-Unmodified-Since' || field === 'if-unmodified-since')
            return kIfUnmodifiedSince;
          break;
      }
      if (lowercased) {
        return field;
      }
      return matchKnownFields(field.toLowerCase(), true);
    }

    IncomingMessage.prototype._addHeaderLine = _addHeaderLine;
    function _addHeaderLine(field, value, dest) {
      const known = matchKnownFields(field);
      let merge = kJoinComma;
      if (typeof known === 'string') {
        field = known;
      } else {
        field = known.name;
        merge = known.merge;
      }
      if (merge === kJoinComma || merge === kJoinSemicolon) {

        if (typeof dest[field] === 'string') {
          dest[field] += (merge === kJoinComma ? ', ' : '; ') + value;
        } else {
          dest[field] = value;
        }
      } else if (merge === kArray) {

        if (dest['set-cookie'] !== undefined) {
          dest['set-cookie'].push(value);
        } else {
          dest['set-cookie'] = [value];
        }
      } else if (this.joinDuplicateHeaders) {

        if (dest[field] === undefined) {
          dest[field] = value;
        } else {
          dest[field] += ', ' + value;
        }
      } else if (dest[field] === undefined) {

        dest[field] = value;
      }
    }

    IncomingMessage.prototype._addHeaderLineDistinct = _addHeaderLineDistinct;
    function _addHeaderLineDistinct(field, value, dest) {
      field = field.toLowerCase();
      if (!dest[field]) {
        dest[field] = [value];
      } else {
        dest[field].push(value);
      }
    }

    IncomingMessage.prototype._dumpAndCloseReadable = function _dumpAndCloseReadable() {
      this._dumped = true;
      this._readableState.ended = true;
      this._readableState.endEmitted = true;
      this._readableState.destroyed = true;
      this._readableState.closed = true;
      this._readableState.closeEmitted = true;
    };

    IncomingMessage.prototype._dump = function _dump() {
      if (!this._dumped) {
        this._dumped = true;

        this.removeAllListeners('data');
        if (this.complete && !this.destroyed && this.readableLength === 0) {

          this.read(0);
        } else {
          this.resume();
        }
      }
    };

    function asciiEqualIgnoreCase(a, lower) {
      const len = lower.length;
      if (a.length !== len)
        return false;
      if (a === lower)
        return true;
      for (let i = 0; i < len; i++) {
        let c = a.charCodeAt(i);
        if (c >= 65 && c <= 90)
          c += 32;
        if (c !== lower.charCodeAt(i))
          return false;
      }
      return true;
    }

    function getRawHeader(msg, lowerName, joinDuplicates) {
      const rawHeaders = msg.rawHeaders;
      const count = msg[kHeadersCount];
      let result;
      for (let i = 0; i < count; i += 2) {
        if (!asciiEqualIgnoreCase(rawHeaders[i], lowerName))
          continue;
        const value = rawHeaders[i + 1];
        if (result === undefined) {
          result = value;
          if (!joinDuplicates)
            return result;
        } else {
          result += ', ' + value;
        }
      }
      return result;
    }

    function onError(self, error, cb) {

      if (self.listenerCount('error') === 0) {
        cb();
      } else {
        cb(error);
      }
    }

    module.exports = {
      IncomingMessage,
      kDetachAbortSignal,
      kHeadersCount,
      asciiEqualIgnoreCase,
      getRawHeader,
      readStart,
      readStop,
    };
  },

  "_http_outgoing": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      Array,
      ArrayIsArray,
      MathFloor,
      ObjectDefineProperty,
      ObjectHasOwn,
      ObjectKeys,
      ObjectSetPrototypeOf,
      ObjectValues,
      SafeSet,
      Symbol,
    } = primordials;

    const { getDefaultHighWaterMark } = require('internal/streams/state');
    const assert = require('internal/assert');
    const EE = require('events');
    const Stream = require('stream');
    const { kOutHeaders, utcDateHeader, kNeedDrain } = require('internal/http');
    const { Buffer } = require('buffer');
    const {
      _checkIsHttpToken: checkIsHttpToken,
      _checkInvalidHeaderChar: checkInvalidHeaderChar,
      chunkExpression: RE_TE_CHUNKED,
      isLenient,
    } = require('_http_common');
    const {
      defaultTriggerAsyncIdScope,
      symbols: { async_id_symbol },
    } = require('internal/async_hooks');
    const {
      codes: {
        ERR_HTTP_BODY_NOT_ALLOWED,
        ERR_HTTP_CONTENT_LENGTH_MISMATCH,
        ERR_HTTP_HEADERS_SENT,
        ERR_HTTP_INVALID_HEADER_VALUE,
        ERR_HTTP_TRAILER_INVALID,
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_ARG_VALUE,
        ERR_INVALID_CHAR,
        ERR_INVALID_HTTP_TOKEN,
        ERR_METHOD_NOT_IMPLEMENTED,
        ERR_STREAM_ALREADY_FINISHED,
        ERR_STREAM_CANNOT_PIPE,
        ERR_STREAM_DESTROYED,
        ERR_STREAM_NULL_VALUES,
        ERR_STREAM_WRITE_AFTER_END,
        ERR_UNKNOWN_ENCODING,
      },
      hideStackFrames,
    } = require('internal/errors');
    const {
      validateObject,
      validateOneOf,
      validateString,
    } = require('internal/validators');
    const { assignFunctionName } = require('internal/util');
    const { isUint8Array } = require('internal/util/types');

    let debug = require('internal/util/debuglog').debuglog('http', (fn) => {
      debug = fn;
    });

    const kCorked = Symbol('corked');

    class OutgoingHeaders {}
    ObjectSetPrototypeOf(OutgoingHeaders.prototype, null);
    delete OutgoingHeaders.prototype.constructor;
    const kSocket = Symbol('kSocket');
    const kChunkedBuffer = Symbol('kChunkedBuffer');
    const kChunkedLength = Symbol('kChunkedLength');
    const kUniqueHeaders = Symbol('kUniqueHeaders');
    const kBytesWritten = Symbol('kBytesWritten');
    const kErrored = Symbol('errored');
    const kLenientCache = Symbol('kLenientCache');

    let keepAliveTimeoutCache = -1;
    let keepAliveMaxCache = -1;
    let keepAliveHeaderCache = '';
    const kWritableFinished = Symbol('kWritableFinished');
    const kEndCallbacks = Symbol('kEndCallbacks');
    const kFlushError = Symbol('kFlushError');
    const kHighWaterMark = Symbol('kHighWaterMark');
    const kRejectNonStandardBodyWrites = Symbol('kRejectNonStandardBodyWrites');

    const nop = () => {};

    const RE_CONN_CLOSE = /(?:^|\W)close(?:$|\W)/i;

    function isCookieField(s) {
      return s.length === 6 && s.toLowerCase() === 'cookie';
    }

    function isContentDispositionField(s) {
      return s.length === 19 && s.toLowerCase() === 'content-disposition';
    }

    function OutgoingMessage(options) {

      this._events ??= {
        close: undefined,
        error: undefined,
        finish: undefined,
        prefinish: undefined,
        drain: undefined,
      };

      Stream.call(this);

      this.outputData = [];

      this.outputSize = 0;

      this.writable = true;
      this.destroyed = false;

      this._last = false;
      this.chunkedEncoding = false;
      this.shouldKeepAlive = true;
      this.maxRequestsOnConnectionReached = false;
      this._defaultKeepAlive = true;
      this.useChunkedEncodingByDefault = true;
      this.sendDate = false;
      this._removedConnection = false;
      this._removedContLen = false;
      this._removedTE = false;

      this.strictContentLength = false;
      this[kBytesWritten] = 0;
      this._contentLength = null;
      this._hasBody = true;
      this._trailer = '';
      this[kNeedDrain] = false;

      this.finished = false;
      this._headerSent = false;
      this[kCorked] = 0;
      this[kChunkedBuffer] = [];
      this[kChunkedLength] = 0;
      this._closed = false;

      this[kSocket] = null;
      this._header = null;
      this[kOutHeaders] = null;

      this._keepAliveTimeout = 0;

      this._onPendingData = nop;

      this[kErrored] = null;
      this[kWritableFinished] = false;
      this[kEndCallbacks] = null;
      this[kFlushError] = null;
      this[kHighWaterMark] = options?.highWaterMark ?? getDefaultHighWaterMark();
      this[kRejectNonStandardBodyWrites] = options?.rejectNonStandardBodyWrites ?? false;
      this[kLenientCache] = null;
    }
    ObjectSetPrototypeOf(OutgoingMessage.prototype, Stream.prototype);
    ObjectSetPrototypeOf(OutgoingMessage, Stream);

    OutgoingMessage.prototype._isLenientHeaderValidation = function() {

      this[kLenientCache] ??= isLenientHeaderValidation(this);
      return this[kLenientCache];
    };

    function isLenientHeaderValidation(msg) {

      if (msg.httpValidation !== undefined) {
        return msg.httpValidation !== 'strict';
      }

      const serverHttpValidation = msg.req?.socket?.server?.httpValidation;
      if (serverHttpValidation !== undefined) {
        return serverHttpValidation !== 'strict';
      }

      if (typeof msg.insecureHTTPParser === 'boolean') {
        return msg.insecureHTTPParser;
      }

      const serverOption = msg.req?.socket?.server?.insecureHTTPParser;
      if (typeof serverOption === 'boolean') {
        return serverOption;
      }

      return isLenient();
    }

    ObjectDefineProperty(OutgoingMessage.prototype, 'errored', {
      __proto__: null,
      get() {
        return this[kErrored];
      },
    });

    ObjectDefineProperty(OutgoingMessage.prototype, 'closed', {
      __proto__: null,
      get() {
        return this._closed;
      },
    });

    ObjectDefineProperty(OutgoingMessage.prototype, 'writableFinished', {
      __proto__: null,
      get() {
        return this[kWritableFinished];
      },
    });

    ObjectDefineProperty(OutgoingMessage.prototype, 'writableObjectMode', {
      __proto__: null,
      get() {
        return false;
      },
    });

    ObjectDefineProperty(OutgoingMessage.prototype, 'writableLength', {
      __proto__: null,
      get() {
        let bufferedLength = this[kChunkedLength];
        if (bufferedLength !== 0) {
          bufferedLength += bufferedLength.toString(16).length + 4 +
            (!this._headerSent && this._header !== null ? this._header.length : 0);
        }
        return this.outputSize + bufferedLength + (this[kSocket] ? this[kSocket].writableLength : 0);
      },
    });

    ObjectDefineProperty(OutgoingMessage.prototype, 'writableHighWaterMark', {
      __proto__: null,
      get() {
        return this[kSocket] ? this[kSocket].writableHighWaterMark : this[kHighWaterMark];
      },
    });

    ObjectDefineProperty(OutgoingMessage.prototype, 'writableCorked', {
      __proto__: null,
      get() {
        return this[kCorked];
      },
    });

    ObjectDefineProperty(OutgoingMessage.prototype, 'connection', {
      __proto__: null,
      get: function() {
        return this[kSocket];
      },
      set: function(val) {
        this.socket = val;
      },
    });

    ObjectDefineProperty(OutgoingMessage.prototype, 'socket', {
      __proto__: null,
      get: function() {
        return this[kSocket];
      },
      set: function(val) {
        for (let n = 0; n < this[kCorked]; n++) {
          val?.cork();
          this[kSocket]?.uncork();
        }
        this[kSocket] = val;
      },
    });

    OutgoingMessage.prototype._renderHeaders = function _renderHeaders() {
      if (this._header) {
        throw new ERR_HTTP_HEADERS_SENT('render');
      }

      const headersMap = this[kOutHeaders];
      const headers = {};

      if (headersMap !== null) {
        const keys = ObjectKeys(headersMap);

        for (let i = 0, l = keys.length; i < l; i++) {
          const key = keys[i];
          headers[headersMap[key][0]] = headersMap[key][1];
        }
      }
      return headers;
    };

    OutgoingMessage.prototype.cork = function cork() {
      this[kCorked]++;
      if (this[kSocket]) {
        this[kSocket].cork();
      }
    };

    OutgoingMessage.prototype.uncork = function uncork() {
      this[kCorked]--;
      const socket = this[kSocket];
      try {
        if (this[kCorked] || this[kChunkedBuffer].length === 0) {
          return;
        }

        const len = this[kChunkedLength];
        const buf = this[kChunkedBuffer];
        if (this.destroyed || socket?.destroyed) {
          const error = this[kErrored] || socket?._writableState?.errored || new ERR_STREAM_DESTROYED('write');
          for (let n = 2; n < buf.length; n += 3) {
            if (buf[n] !== nop) {
              process.nextTick(buf[n], error);
            }
          }
          buf.length = 0;
          this[kChunkedLength] = 0;
          return;
        }
        assert(this.chunkedEncoding);

        const callbacks = [];
        this._send(len.toString(16), 'latin1', null);
        this._send(crlf_buf, null, null);
        for (let n = 0; n < buf.length; n += 3) {
          this._send(buf[n + 0], buf[n + 1], null);
          callbacks.push(buf[n + 2]);
        }
        this._send(crlf_buf, null, (err) => {
          for (const callback of callbacks) {
            callback(err);
          }
        });

        this[kChunkedBuffer].length = 0;
        this[kChunkedLength] = 0;
      } finally {
        socket?.uncork();
      }

      if (this[kNeedDrain] && this.writableLength === 0) {
        this[kNeedDrain] = false;
        this.emit('drain');
      }
    };

    OutgoingMessage.prototype.setTimeout = function setTimeout(msecs, callback) {

      if (callback) {
        this.on('timeout', callback);
      }

      if (!this[kSocket]) {
        this.once('socket', function socketSetTimeoutOnConnect(socket) {
          socket.setTimeout(msecs);
        });
      } else {
        this[kSocket].setTimeout(msecs);
      }
      return this;
    };

    OutgoingMessage.prototype.destroy = function destroy(error) {
      if (this.destroyed) {
        return this;
      }
      this.destroyed = true;

      this[kErrored] = error;
      if (this[kChunkedBuffer].length !== 0) {
        this[kCorked] = 1;
        this.uncork();
      }

      if (this[kSocket]) {
        this[kSocket].destroy(error);
      } else {
        process.nextTick(emitDestroyNT, this);
      }

      return this;
    };

    function emitDestroyNT(self) {
      if (!self._closed) {
        self._closed = true;
        self.emit('close');
      }
    }

    OutgoingMessage.prototype._send = function _send(data, encoding, callback, byteLength) {

      if (!this._headerSent && this._header !== null) {

        if (typeof data === 'string' &&
            (encoding === 'utf8' || encoding === 'latin1' || !encoding)) {
          data = this._header + data;
        } else {
          const header = this._header;
          this.outputData.unshift({
            data: header,
            encoding: 'latin1',
            callback: null,
          });
          this.outputSize += header.length;
          this._onPendingData(header.length);
        }
        this._headerSent = true;
      }
      return this._writeRaw(data, encoding, callback, byteLength);
    };

    OutgoingMessage.prototype._writeRaw = _writeRaw;
    function _writeRaw(data, encoding, callback, size) {
      const conn = this[kSocket];
      if (conn?.destroyed) {

        return false;
      }

      if (typeof encoding === 'function') {
        callback = encoding;
        encoding = null;
      }

      if (conn && conn._httpMessage === this && conn.writable) {

        if (this.outputData.length) {
          this._flushOutput(conn);
        }

        return conn.write(data, encoding, callback);
      }

      this.outputData.push({ data, encoding, callback });
      this.outputSize += data.length;
      this._onPendingData(data.length);
      return this.outputSize < this[kHighWaterMark];
    }

    OutgoingMessage.prototype._storeHeader = _storeHeader;
    function _storeHeader(firstLine, headers) {

      const state = {
        connection: false,
        contLen: false,
        te: false,
        date: false,
        expect: false,
        trailer: false,
        header: firstLine,
      };
      const lenient = this._isLenientHeaderValidation();

      if (headers) {
        if (headers === this[kOutHeaders]) {
          for (const key in headers) {
            const entry = headers[key];
            processHeader(this, state, entry[0], entry[1], false, lenient);
          }
        } else if (ArrayIsArray(headers)) {
          if (headers.length && ArrayIsArray(headers[0])) {
            for (let i = 0; i < headers.length; i++) {
              const entry = headers[i];
              processHeader(this, state, entry[0], entry[1], true, lenient);
            }
          } else {
            if (headers.length % 2 !== 0) {
              throw new ERR_INVALID_ARG_VALUE('headers', headers);
            }

            for (let n = 0; n < headers.length; n += 2) {
              processHeader(this, state, headers[n + 0], headers[n + 1], true, lenient);
            }
          }
        } else {
          for (const key in headers) {
            if (ObjectHasOwn(headers, key)) {
              processHeader(this, state, key, headers[key], true, lenient);
            }
          }
        }
      }

      let { header } = state;

      if (this.sendDate && !state.date) {
        header += utcDateHeader();
      }

      if (this.chunkedEncoding && (this.statusCode === 204 ||
                                   this.statusCode === 304)) {
        debug(this.statusCode + ' response should not use chunked encoding,' +
              ' closing connection.');
        this.chunkedEncoding = false;
        this.shouldKeepAlive = false;
      }

      if (this._removedConnection) {

        this._last = !this.shouldKeepAlive;
      } else if (!state.connection) {
        const shouldSendKeepAlive = this.shouldKeepAlive &&
            (state.contLen || this.useChunkedEncodingByDefault || this.agent);
        if (shouldSendKeepAlive && this.maxRequestsOnConnectionReached) {
          header += 'Connection: close\r\n';
        } else if (shouldSendKeepAlive) {
          if (this._keepAliveTimeout && this._defaultKeepAlive) {

            const timeout = this._keepAliveTimeout;
            const max = ~~this._maxRequestsPerSocket;
            if (timeout !== keepAliveTimeoutCache || max !== keepAliveMaxCache) {
              keepAliveTimeoutCache = timeout;
              keepAliveMaxCache = max;
              keepAliveHeaderCache = 'Connection: keep-alive\r\n' +
                `Keep-Alive: timeout=${MathFloor(timeout / 1000)}` +
                (max > 0 ? `, max=${max}` : '') + '\r\n';
            }
            header += keepAliveHeaderCache;
          } else {
            header += 'Connection: keep-alive\r\n';
          }
        } else {
          this._last = true;
          header += 'Connection: close\r\n';
        }
      }

      if (!state.contLen && !state.te) {
        if (!this._hasBody) {

          this.chunkedEncoding = false;
        } else if (!this.useChunkedEncodingByDefault) {
          this._last = true;
        } else if (!state.trailer &&
                   !this._removedContLen &&
                   typeof this._contentLength === 'number') {
          header += 'Content-Length: ' + this._contentLength + '\r\n';
        } else if (!this._removedTE) {
          header += 'Transfer-Encoding: chunked\r\n';
          this.chunkedEncoding = true;
        } else {

          debug('Both Content-Length and Transfer-Encoding are removed');

          this._last = true;
        }
      }

      if (this.chunkedEncoding !== true && state.trailer) {
        throw new ERR_HTTP_TRAILER_INVALID();
      }

      this._header = header + '\r\n';
      this._headerSent = false;

      if (state.expect) this._send('');
    }

    function processHeader(self, state, key, value, validate, lenient) {
      if (validate)
        validateHeaderName(key);

      if (isContentDispositionField(key) && self._contentLength) {

        if (ArrayIsArray(value)) {
          for (let i = 0; i < value.length; i++) {
            value[i] = Buffer.from(value[i], 'latin1');
          }
        } else {
          value = Buffer.from(value, 'latin1');
        }
      }

      if (ArrayIsArray(value)) {
        if (
          (value.length < 2 || !isCookieField(key)) &&
          (!self[kUniqueHeaders] || !self[kUniqueHeaders].has(key.toLowerCase()))
        ) {

          for (let i = 0; i < value.length; i++)
            storeHeader(self, state, key, value[i], validate, lenient);
          return;
        }
        value = value.join('; ');
      }
      storeHeader(self, state, key, value, validate, lenient);
    }

    function storeHeader(self, state, key, value, validate, lenient) {
      if (validate)
        validateHeaderValue(key, value, lenient);
      state.header += key + ': ' + value + '\r\n';
      matchHeader(self, state, key, value);
    }

    function lowerOutgoingHeaderName(field) {
      switch (field) {
        case 'Connection':
        case 'connection':
          return 'connection';
        case 'Content-Length':
        case 'content-length':
          return 'content-length';
        case 'Transfer-Encoding':
        case 'transfer-encoding':
          return 'transfer-encoding';
        case 'Date':
        case 'date':
          return 'date';
        case 'Expect':
        case 'expect':
          return 'expect';
        case 'Trailer':
        case 'trailer':
          return 'trailer';
        case 'Keep-Alive':
        case 'keep-alive':
          return 'keep-alive';
        default:
          return field.toLowerCase();
      }
    }

    function matchHeader(self, state, field, value) {
      if (field.length < 4 || field.length > 17)
        return;
      field = lowerOutgoingHeaderName(field);
      switch (field) {
        case 'connection':
          state.connection = true;
          self._removedConnection = false;
          if (RE_CONN_CLOSE.test(value))
            self._last = true;
          else
            self.shouldKeepAlive = true;
          break;
        case 'transfer-encoding':
          state.te = true;
          self._removedTE = false;
          if (RE_TE_CHUNKED.test(value))
            self.chunkedEncoding = true;
          break;
        case 'content-length':
          state.contLen = true;
          self._contentLength = +value;
          self._removedContLen = false;
          break;
        case 'date':
        case 'expect':
        case 'trailer':
          state[field] = true;
          break;
        case 'keep-alive':
          self._defaultKeepAlive = false;
          break;
      }
    }

    const validateHeaderName = assignFunctionName('validateHeaderName', hideStackFrames((name, label) => {
      if (!isValidHeaderName(name)) {
        throw new ERR_INVALID_HTTP_TOKEN.HideStackFramesError(label || 'Header name', name);
      }
    }));

    function isValidHeaderName(name) {
      return typeof name === 'string' && checkIsHttpToken(name);
    }

    const kHttpValidationValues = ['strict', 'relaxed'];

    function isValidHeaderValue(value, options) {
      let lenient = false;
      if (options !== undefined) {
        validateObject(options, 'options');
        const { httpValidation } = options;
        if (httpValidation === 'relaxed') {
          lenient = true;
        } else if (httpValidation !== undefined && httpValidation !== 'strict') {
          validateOneOf(httpValidation, 'options.httpValidation', kHttpValidationValues);
        }
      }
      if (value === undefined || typeof value === 'symbol') {
        return false;
      }
      return !checkInvalidHeaderChar(value, lenient);
    }

    const validateHeaderValue = assignFunctionName('validateHeaderValue', hideStackFrames((name, value, lenient) => {
      if (value === undefined) {
        throw new ERR_HTTP_INVALID_HEADER_VALUE.HideStackFramesError(value, name);
      }
      if (checkInvalidHeaderChar(value, lenient)) {
        debug('Header "%s" contains invalid characters', name);
        throw new ERR_INVALID_CHAR.HideStackFramesError('header content', name);
      }
    }));

    function parseUniqueHeadersOption(headers) {
      if (!ArrayIsArray(headers)) {
        return null;
      }

      const unique = new SafeSet();
      const l = headers.length;
      for (let i = 0; i < l; i++) {
        unique.add(headers[i].toLowerCase());
      }

      return unique;
    }

    OutgoingMessage.prototype.setHeader = function setHeader(name, value) {
      if (this._header) {
        throw new ERR_HTTP_HEADERS_SENT('set');
      }
      validateHeaderName(name);
      if (value === undefined) {
        throw new ERR_HTTP_INVALID_HEADER_VALUE(value, name);
      }
      if (checkInvalidHeaderChar(value, this._isLenientHeaderValidation())) {
        debug('Header "%s" contains invalid characters', name);
        throw new ERR_INVALID_CHAR('header content', name);
      }

      let headers = this[kOutHeaders];
      if (headers === null)
        this[kOutHeaders] = headers = new OutgoingHeaders();

      headers[name.toLowerCase()] = [name, value];
      return this;
    };

    OutgoingMessage.prototype.setHeaders = function setHeaders(headers) {
      if (this._header) {
        throw new ERR_HTTP_HEADERS_SENT('set');
      }

      if (
        !headers ||
        ArrayIsArray(headers) ||
        typeof headers.keys !== 'function' ||
        typeof headers.get !== 'function'
      ) {
        throw new ERR_INVALID_ARG_TYPE('headers', ['Headers', 'Map'], headers);
      }

      let cookies = null;

      for (const { 0: key, 1: value } of headers) {
        if (key === 'set-cookie') {
          if (ArrayIsArray(value)) {
            cookies ??= [];
            cookies.push(...value);
          } else {
            cookies ??= [];
            cookies.push(value);
          }
          continue;
        }
        this.setHeader(key, value);
      }
      if (cookies != null) {
        this.setHeader('set-cookie', cookies);
      }

      return this;
    };

    OutgoingMessage.prototype.appendHeader = function appendHeader(name, value) {
      if (this._header) {
        throw new ERR_HTTP_HEADERS_SENT('append');
      }
      validateHeaderName(name);
      if (value === undefined) {
        throw new ERR_HTTP_INVALID_HEADER_VALUE(value, name);
      }
      if (checkInvalidHeaderChar(value, this._isLenientHeaderValidation())) {
        debug('Header "%s" contains invalid characters', name);
        throw new ERR_INVALID_CHAR('header content', name);
      }

      const field = name.toLowerCase();
      const headers = this[kOutHeaders];
      if (headers === null || !headers[field]) {
        return this.setHeader(name, value);
      }

      if (!ArrayIsArray(headers[field][1])) {
        headers[field][1] = [headers[field][1]];
      }

      const existingValues = headers[field][1];
      if (ArrayIsArray(value)) {
        for (let i = 0, length = value.length; i < length; i++) {
          existingValues.push(value[i]);
        }
      } else {
        existingValues.push(value);
      }

      return this;
    };

    OutgoingMessage.prototype.getHeader = function getHeader(name) {
      validateString(name, 'name');

      const headers = this[kOutHeaders];
      if (headers === null)
        return;

      const entry = headers[name.toLowerCase()];
      return entry?.[1];
    };

    OutgoingMessage.prototype.getHeaderNames = function getHeaderNames() {
      return this[kOutHeaders] !== null ? ObjectKeys(this[kOutHeaders]) : [];
    };

    OutgoingMessage.prototype.getRawHeaderNames = function getRawHeaderNames() {
      const headersMap = this[kOutHeaders];
      if (headersMap === null) return [];

      const values = ObjectValues(headersMap);
      const headers = Array(values.length);

      for (let i = 0, l = values.length; i < l; i++) {
        headers[i] = values[i][0];
      }

      return headers;
    };

    OutgoingMessage.prototype.getHeaders = function getHeaders() {
      const headers = this[kOutHeaders];
      const ret = { __proto__: null };
      if (headers) {
        const keys = ObjectKeys(headers);

        for (let i = 0; i < keys.length; ++i) {
          const key = keys[i];
          const val = headers[key][1];
          ret[key] = val;
        }
      }
      return ret;
    };

    OutgoingMessage.prototype.hasHeader = function hasHeader(name) {
      validateString(name, 'name');
      return this[kOutHeaders] !== null &&
        !!this[kOutHeaders][name.toLowerCase()];
    };

    OutgoingMessage.prototype.removeHeader = function removeHeader(name) {
      validateString(name, 'name');

      if (this._header) {
        throw new ERR_HTTP_HEADERS_SENT('remove');
      }

      const key = name.toLowerCase();

      switch (key) {
        case 'connection':
          this._removedConnection = true;
          break;
        case 'content-length':
          this._removedContLen = true;
          break;
        case 'transfer-encoding':
          this._removedTE = true;
          break;
        case 'date':
          this.sendDate = false;
          break;
      }

      if (this[kOutHeaders] !== null) {
        delete this[kOutHeaders][key];
      }
    };

    OutgoingMessage.prototype._implicitHeader = function _implicitHeader() {
      throw new ERR_METHOD_NOT_IMPLEMENTED('_implicitHeader()');
    };

    ObjectDefineProperty(OutgoingMessage.prototype, 'headersSent', {
      __proto__: null,
      configurable: true,
      enumerable: true,
      get: function() { return !!this._header; },
    });

    ObjectDefineProperty(OutgoingMessage.prototype, 'writableEnded', {
      __proto__: null,
      get: function() { return this.finished; },
    });

    ObjectDefineProperty(OutgoingMessage.prototype, 'writableNeedDrain', {
      __proto__: null,
      get: function() {
        return !this.destroyed && !this.finished && this[kNeedDrain];
      },
    });

    const crlf_buf = Buffer.from('\r\n');
    OutgoingMessage.prototype.write = function write(chunk, encoding, callback) {
      if (typeof encoding === 'function') {
        callback = encoding;
        encoding = null;
      }

      const ret = write_(this, chunk, encoding, callback, false);
      if (!ret)
        this[kNeedDrain] = true;
      return ret;
    };

    function onError(msg, err, callback) {
      if (msg.destroyed) {
        return;
      }

      const triggerAsyncId = msg.socket ? msg.socket[async_id_symbol] : undefined;
      defaultTriggerAsyncIdScope(triggerAsyncId,
                                 process.nextTick,
                                 emitErrorNt,
                                 msg,
                                 err,
                                 callback);
    }

    function emitErrorNt(msg, err, callback) {
      callback(err);
      if (typeof msg.emit === 'function' && !msg.destroyed) {
        msg.emit('error', err);
      }
    }

    function strictContentLength(msg) {
      return (
        msg.strictContentLength &&
        msg._contentLength != null &&
        msg._hasBody &&
        !msg._removedContLen &&
        !msg.chunkedEncoding &&
        !msg.hasHeader('transfer-encoding')
      );
    }

    function write_(msg, chunk, encoding, callback, fromEnd) {
      if (typeof callback !== 'function')
        callback = nop;

      if (chunk === null) {
        throw new ERR_STREAM_NULL_VALUES();
      } else if (typeof chunk !== 'string' && !isUint8Array(chunk)) {
        throw new ERR_INVALID_ARG_TYPE(
          'chunk', ['string', 'Buffer', 'Uint8Array'], chunk);
      }

      let err;
      if (msg.finished) {
        err = new ERR_STREAM_WRITE_AFTER_END();
      } else if (msg.destroyed) {
        err = new ERR_STREAM_DESTROYED('write');
      }

      if (err) {
        if (!msg.destroyed) {
          onError(msg, err, callback);
        } else {
          process.nextTick(callback, err);
        }
        return false;
      }

      let len;

      if (msg.strictContentLength) {
        len ??= typeof chunk === 'string' ? Buffer.byteLength(chunk, encoding) : chunk.byteLength;

        if (
          strictContentLength(msg) &&
          (fromEnd ? msg[kBytesWritten] + len !== msg._contentLength : msg[kBytesWritten] + len > msg._contentLength)
        ) {
          throw new ERR_HTTP_CONTENT_LENGTH_MISMATCH(len + msg[kBytesWritten], msg._contentLength);
        }

        msg[kBytesWritten] += len;
      }

      if (!msg._header) {
        if (fromEnd) {
          len ??= typeof chunk === 'string' ? Buffer.byteLength(chunk, encoding) : chunk.byteLength;
          msg._contentLength = len;
        }
        msg._implicitHeader();
      }

      if (!msg._hasBody) {
        if (msg[kRejectNonStandardBodyWrites]) {
          throw new ERR_HTTP_BODY_NOT_ALLOWED();
        } else {
          debug('This type of response MUST NOT have a body. ' +
            'Ignoring write() calls.');
          process.nextTick(callback);
          return true;
        }
      }

      if (msg.chunkedEncoding && typeof chunk === 'string' && encoding && !Buffer.isEncoding(encoding)) {
        throw new ERR_UNKNOWN_ENCODING(encoding);
      }

      if (!fromEnd && msg.socket && !msg.socket.writableCorked) {
        msg.cork();
        process.nextTick(connectionCorkNT, msg);
      }

      let ret;
      if (msg.chunkedEncoding && chunk.length !== 0) {
        len ??= typeof chunk === 'string' ? Buffer.byteLength(chunk, encoding) : chunk.byteLength;
        if (msg[kCorked]) {
          if (typeof chunk !== 'string' && !(chunk instanceof Buffer)) {
            chunk = Stream._uint8ArrayToBuffer(chunk);
          }
          msg[kChunkedBuffer].push(chunk, encoding, callback);
          msg[kChunkedLength] += len;
          ret = msg.writableLength < msg.writableHighWaterMark;
        } else {
          msg._send(len.toString(16), 'latin1', null);
          msg._send(crlf_buf, null, null);
          msg._send(chunk, encoding, null, len);
          ret = msg._send(crlf_buf, null, callback);
        }
      } else if (msg.chunkedEncoding && msg[kCorked] && msg[kChunkedBuffer].length !== 0) {
        msg[kChunkedBuffer].push(chunk, encoding, callback);
        ret = msg.writableLength < msg.writableHighWaterMark;
      } else {
        ret = msg._send(chunk, encoding, callback, len);
      }

      debug('write ret = ' + ret);
      return ret;
    }

    function maybePrepareFinalChunk(msg, chunk, encoding) {
      if (typeof chunk !== 'string' && !isUint8Array(chunk))
        return false;

      if (msg.destroyed || msg.strictContentLength)
        return false;

      if (!msg._header) {
        msg._contentLength = typeof chunk === 'string' ?
          Buffer.byteLength(chunk, encoding) : chunk.byteLength;
        msg._implicitHeader();
      }

      return !!msg._header && msg._hasBody && !msg.chunkedEncoding;
    }

    function connectionCorkNT(msg) {
      if (msg[kCorked]) {
        msg.uncork();
      }
    }

    OutgoingMessage.prototype.addTrailers = function addTrailers(headers) {
      this._trailer = '';
      const keys = ObjectKeys(headers);
      const isArray = ArrayIsArray(headers);

      for (let i = 0, l = keys.length; i < l; i++) {
        let field, value;
        const key = keys[i];
        if (isArray) {
          field = headers[key][0];
          value = headers[key][1];
        } else {
          field = key;
          value = headers[key];
        }
        validateHeaderName(field, 'Trailer name');

        const isArrayValue = ArrayIsArray(value);
        const lenient = this._isLenientHeaderValidation();
        if (
          isArrayValue && value.length > 1 &&
          (!this[kUniqueHeaders] || !this[kUniqueHeaders].has(field.toLowerCase()))
        ) {
          for (let j = 0, l = value.length; j < l; j++) {
            if (checkInvalidHeaderChar(value[j], lenient)) {
              debug('Trailer "%s"[%d] contains invalid characters', field, j);
              throw new ERR_INVALID_CHAR('trailer content', field);
            }
            this._trailer += field + ': ' + value[j] + '\r\n';
          }
        } else {
          if (isArrayValue) {
            value = value.join('; ');
          }

          if (checkInvalidHeaderChar(value, lenient)) {
            debug('Trailer "%s" contains invalid characters', field);
            throw new ERR_INVALID_CHAR('trailer content', field);
          }
          this._trailer += field + ': ' + value + '\r\n';
        }
      }
    };

    function flushEndCallbacks(msg, err) {
      const callbacks = msg[kEndCallbacks];
      if (callbacks === null)
        return;
      msg[kEndCallbacks] = null;
      for (let i = 0; i < callbacks.length; i++)
        callbacks[i](err);
    }

    function getEndCallbackError(msg) {
      return msg[kErrored] ??
        msg[kSocket]?.errored ??
        new ERR_STREAM_DESTROYED('end');
    }

    function queueEndCallback(msg, callback) {
      if (msg[kWritableFinished]) {
        callback(new ERR_STREAM_ALREADY_FINISHED('end'));
        return;
      }
      if (msg[kFlushError] !== null) {
        process.nextTick(callback, msg[kFlushError]);
        return;
      }
      msg[kEndCallbacks] ??= [];
      msg[kEndCallbacks].push(callback);
    }

    function onFinish(outmsg, err) {
      if (err ||
          outmsg[kErrored] ||
          outmsg[kSocket]?.errored ||
          outmsg[kSocket]?._hadError) {
        outmsg[kFlushError] = err ?? getEndCallbackError(outmsg);
        flushEndCallbacks(outmsg, outmsg[kFlushError]);
        return;
      }

      outmsg[kWritableFinished] = true;
      flushEndCallbacks(outmsg, null);
      outmsg.emit('finish');
    }

    OutgoingMessage.prototype.end = function end(chunk, encoding, callback) {
      if (typeof chunk === 'function') {
        callback = chunk;
        chunk = null;
        encoding = null;
      } else if (typeof encoding === 'function') {
        callback = encoding;
        encoding = null;
      }

      let finishCallback = null;

      if (chunk) {
        if (this.finished) {
          onError(this,
                  new ERR_STREAM_WRITE_AFTER_END(),
                  typeof callback !== 'function' ? nop : callback);
          return this;
        }

        if (this[kSocket]) {
          this[kSocket].cork();
        }

        if (maybePrepareFinalChunk(this, chunk, encoding)) {

          if (typeof callback === 'function') {
            queueEndCallback(this, callback);
            callback = undefined;
          }
          finishCallback = onFinish.bind(undefined, this);
        }

        write_(this, chunk, encoding, finishCallback, true);
      } else if (this.finished) {
        if (typeof callback === 'function') {
          queueEndCallback(this, callback);
        }
        return this;
      } else if (!this._header) {
        if (this[kSocket]) {
          this[kSocket].cork();
        }

        this._contentLength = 0;
        this._implicitHeader();
      }

      if (typeof callback === 'function')
        queueEndCallback(this, callback);

      if (strictContentLength(this) && this[kBytesWritten] !== this._contentLength) {
        throw new ERR_HTTP_CONTENT_LENGTH_MISMATCH(this[kBytesWritten], this._contentLength);
      }

      if (this[kChunkedBuffer].length !== 0) {
        this[kSocket]?.cork();
        this[kCorked] = 1;
        this.uncork();
      }

      if (finishCallback === null) {

        finishCallback = onFinish.bind(undefined, this);

        if (this._hasBody && this.chunkedEncoding) {
          this._send('0\r\n' + this._trailer + '\r\n', 'latin1', finishCallback);
        } else if (!this._headerSent || this.writableLength || chunk) {
          this._send('', 'latin1', finishCallback);
        } else {
          process.nextTick(finishCallback);
        }
      }

      if (this[kSocket]) {

        this[kSocket]._writableState.corked = 1;
        this[kSocket].uncork();
      }
      this[kCorked] = 1;
      this.uncork();

      this.finished = true;

      debug('outgoing message end.');
      if (this.outputData.length === 0 &&
          this[kSocket] &&
          this[kSocket]._httpMessage === this) {
        this._finish();
      }

      return this;
    };

    OutgoingMessage.prototype._finish = function _finish() {
      assert(this[kSocket]);
      this.emit('prefinish');
    };

    OutgoingMessage.prototype._flush = function _flush() {
      const socket = this[kSocket];

      if (socket?.writable) {

        const ret = this._flushOutput(socket);

        if (this.finished) {

          this._finish();
        } else if (this[kNeedDrain] && ret !== false) {

          this[kNeedDrain] = false;
          this.emit('drain');
        }
      }
    };

    OutgoingMessage.prototype._flushOutput = function _flushOutput(socket) {
      const outputLength = this.outputData.length;
      if (outputLength <= 0)
        return undefined;

      const outputData = this.outputData;
      socket.cork();
      let ret;

      for (let i = 0; i < outputLength; i++) {
        const { data, encoding, callback } = outputData[i];

        outputData[i].data = null;
        ret = socket.write(data, encoding, callback);
      }
      socket.uncork();

      this.outputData = [];
      this._onPendingData(-this.outputSize);
      this.outputSize = 0;

      return ret;
    };

    OutgoingMessage.prototype.flushHeaders = function flushHeaders() {
      if (!this._header) {
        this._implicitHeader();
      }

      this._send('');
    };

    OutgoingMessage.prototype.pipe = function pipe() {

      this.emit('error', new ERR_STREAM_CANNOT_PIPE());
    };

    OutgoingMessage.prototype[EE.captureRejectionSymbol] =
    function(err, event) {
      this.destroy(err);
    };

    module.exports = {
      kHighWaterMark,
      kUniqueHeaders,
      parseUniqueHeadersOption,
      isValidHeaderName,
      isValidHeaderValue,
      validateHeaderName,
      validateHeaderValue,
      OutgoingMessage,
    };
  },

  "_http_server": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayIsArray,
      Error,
      MathMin,
      NumberIsFinite,
      ObjectKeys,
      ObjectSetPrototypeOf,
      ReflectApply,
      Symbol,
      SymbolAsyncDispose,
      SymbolFor,
    } = primordials;

    const { Duplex } = require('stream');
    const net = require('net');
    const EE = require('events');
    const assert = require('internal/assert');
    const {
      parsers,
      freeParser,
      continueExpression,
      chunkExpression,
      kIncomingMessage,
      kSocket,
      HTTPParser,
      calculateLenientFlags,
      _checkInvalidHeaderChar: checkInvalidHeaderChar,
      prepareError,
    } = require('_http_common');
    const { ConnectionsList } = internalBinding('http_parser');
    const {
      kUniqueHeaders,
      parseUniqueHeadersOption,
      OutgoingMessage,
      validateHeaderName,
      validateHeaderValue,
    } = require('_http_outgoing');
    const {
      kOutHeaders,
      kNeedDrain,
      isTraceHTTPEnabled,
      traceBegin,
      traceEnd,
      getNextTraceEventId,
    } = require('internal/http');
    const {
      defaultTriggerAsyncIdScope,
      getOrSetAsyncId,
    } = require('internal/async_hooks');
    const {
      IncomingMessage,
      kDetachAbortSignal,
      kHeadersCount,
      asciiEqualIgnoreCase,
      getRawHeader,
    } = require('_http_incoming');
    const {
      ConnResetException,
      codes: {
        ERR_HTTP_HEADERS_SENT,
        ERR_HTTP_INVALID_STATUS_CODE,
        ERR_HTTP_REQUEST_TIMEOUT,
        ERR_HTTP_SOCKET_ASSIGNED,
        ERR_HTTP_SOCKET_ENCODING,
        ERR_INVALID_ARG_VALUE,
        ERR_INVALID_CHAR,
        ERR_OUT_OF_RANGE,
      },
    } = require('internal/errors');
    const {
      assignFunctionName,
      kEmptyObject,
      promisify,
    } = require('internal/util');
    const {
      validateInteger,
      validateBoolean,
      validateOneOf,
      validateLinkHeaderValue,
      validateObject,
      validateFunction,
    } = require('internal/validators');
    const Buffer = require('buffer').Buffer;
    const { setInterval, clearInterval } = require('timers');
    let debug = require('internal/util/debuglog').debuglog('http', (fn) => {
      debug = fn;
    });

    const dc = require('diagnostics_channel');
    const onRequestStartChannel = dc.channel('http.server.request.start');
    const onResponseCreatedChannel = dc.channel('http.server.response.created');
    const onResponseFinishChannel = dc.channel('http.server.response.finish');

    const kServerResponse = Symbol('ServerResponse');
    const kServerResponseStatistics = Symbol('ServerResponseStatistics');
    const kUpgradeStream = Symbol('UpgradeStream');

    const kOptimizeEmptyRequests = Symbol('OptimizeEmptyRequestsOption');
    const kConnectionState = Symbol('ConnectionState');
    const kResponseOptions = Symbol('ResponseOptions');

    const statusLineCache = [];

    const {
      hasObserver,
      startPerf,
      stopPerf,
    } = require('internal/perf/observe');

    const STATUS_CODES = {
      100: 'Continue',
      101: 'Switching Protocols',
      102: 'Processing',
      103: 'Early Hints',
      200: 'OK',
      201: 'Created',
      202: 'Accepted',
      203: 'Non-Authoritative Information',
      204: 'No Content',
      205: 'Reset Content',
      206: 'Partial Content',
      207: 'Multi-Status',
      208: 'Already Reported',
      226: 'IM Used',
      300: 'Multiple Choices',
      301: 'Moved Permanently',
      302: 'Found',
      303: 'See Other',
      304: 'Not Modified',
      305: 'Use Proxy',
      307: 'Temporary Redirect',
      308: 'Permanent Redirect',
      400: 'Bad Request',
      401: 'Unauthorized',
      402: 'Payment Required',
      403: 'Forbidden',
      404: 'Not Found',
      405: 'Method Not Allowed',
      406: 'Not Acceptable',
      407: 'Proxy Authentication Required',
      408: 'Request Timeout',
      409: 'Conflict',
      410: 'Gone',
      411: 'Length Required',
      412: 'Precondition Failed',
      413: 'Payload Too Large',
      414: 'URI Too Long',
      415: 'Unsupported Media Type',
      416: 'Range Not Satisfiable',
      417: 'Expectation Failed',
      418: 'I\'m a Teapot',
      421: 'Misdirected Request',
      422: 'Unprocessable Entity',
      423: 'Locked',
      424: 'Failed Dependency',
      425: 'Too Early',
      426: 'Upgrade Required',
      428: 'Precondition Required',
      429: 'Too Many Requests',
      431: 'Request Header Fields Too Large',
      451: 'Unavailable For Legal Reasons',
      500: 'Internal Server Error',
      501: 'Not Implemented',
      502: 'Bad Gateway',
      503: 'Service Unavailable',
      504: 'Gateway Timeout',
      505: 'HTTP Version Not Supported',
      506: 'Variant Also Negotiates',
      507: 'Insufficient Storage',
      508: 'Loop Detected',
      509: 'Bandwidth Limit Exceeded',
      510: 'Not Extended',
      511: 'Network Authentication Required',
    };

    const kOnExecute = HTTPParser.kOnExecute | 0;
    const kOnTimeout = HTTPParser.kOnTimeout | 0;

    const kConnections = Symbol('http.server.connections');
    const kConnectionsCheckingInterval = Symbol('http.server.connectionsCheckingInterval');

    const HTTP_SERVER_TRACE_EVENT_NAME = 'http.server.request';

    class HTTPServerAsyncResource {
      constructor(type, socket) {
        this.type = type;
        this.socket = socket;
      }
    }

    function ServerResponse(req, options) {
      OutgoingMessage.call(this, options);

      if (req.method === 'HEAD') this._hasBody = false;

      this.req = req;
      this.sendDate = true;
      this._sent100 = false;
      this._expect_continue = false;

      if (req.httpVersionMajor < 1 || req.httpVersionMinor < 1) {
        this.useChunkedEncodingByDefault =
          chunkExpression.test(getRawHeader(req, 'te', true));
        this.shouldKeepAlive = false;
      }

      if (hasObserver('http')) {
        startPerf(this, kServerResponseStatistics, {
          type: 'http',
          name: 'HttpRequest',
          detail: {
            req: {
              method: req.method,
              url: req.url,
              headers: req.headers,
            },
          },
        });
      }
      if (isTraceHTTPEnabled()) {
        this._traceEventId = getNextTraceEventId();
        traceBegin(HTTP_SERVER_TRACE_EVENT_NAME, this._traceEventId);
      }
      if (onResponseCreatedChannel.hasSubscribers) {
        onResponseCreatedChannel.publish({
          request: req,
          response: this,
        });
      }
    }
    ObjectSetPrototypeOf(ServerResponse.prototype, OutgoingMessage.prototype);
    ObjectSetPrototypeOf(ServerResponse, OutgoingMessage);

    ServerResponse.prototype._finish = function _finish() {
      if (this[kServerResponseStatistics] && hasObserver('http')) {
        stopPerf(this, kServerResponseStatistics, {
          detail: {
            res: {
              statusCode: this.statusCode,
              statusMessage: this.statusMessage,
              headers: typeof this.getHeaders === 'function' ? this.getHeaders() : {},
            },
          },
        });
      }
      OutgoingMessage.prototype._finish.call(this);
      if (isTraceHTTPEnabled() && typeof this._traceEventId === 'number') {
        const data = {
          url: this.req?.url,
          statusCode: this.statusCode,
        };
        traceEnd(HTTP_SERVER_TRACE_EVENT_NAME, this._traceEventId, data);
      }
    };

    ServerResponse.prototype.statusCode = 200;
    ServerResponse.prototype.statusMessage = undefined;

    function onServerResponseClose() {

      if (this._httpMessage) {
        emitCloseNT(this._httpMessage);
      }
    }

    ServerResponse.prototype.assignSocket = function assignSocket(socket) {
      if (socket._httpMessage) {
        throw new ERR_HTTP_SOCKET_ASSIGNED();
      }
      socket._httpMessage = this;
      socket.on('close', onServerResponseClose);
      this.socket = socket;
      this.emit('socket', socket);
      this._flush();
    };

    ServerResponse.prototype.detachSocket = function detachSocket(socket) {
      assert(socket._httpMessage === this);
      socket.removeListener('close', onServerResponseClose);
      socket._httpMessage = null;
      this.socket = null;
    };

    ServerResponse.prototype.writeInformation = function writeInformation(
      statusCode, headers, cb) {
      if (this._header) {
        throw new ERR_HTTP_HEADERS_SENT('write');
      }

      validateInteger(statusCode, 'statusCode', 100, 199);
      if (statusCode === 101) {
        throw new ERR_HTTP_INVALID_STATUS_CODE(statusCode);
      }

      const statusMessage = STATUS_CODES[statusCode] || 'unknown';
      let head = `HTTP/1.1 ${statusCode} ${statusMessage}\r\n`;

      const lenient = this._isLenientHeaderValidation();
      if (headers !== undefined && headers !== null) {
        if (ArrayIsArray(headers)) {
          if (headers.length && ArrayIsArray(headers[0])) {
            for (let i = 0; i < headers.length; i++) {
              const entry = headers[i];
              head += processInformationHeader(entry[0], entry[1], lenient);
            }
          } else {
            if (headers.length % 2 !== 0) {
              throw new ERR_INVALID_ARG_VALUE('headers', headers);
            }
            for (let i = 0; i < headers.length; i += 2) {
              head += processInformationHeader(headers[i], headers[i + 1], lenient);
            }
          }
        } else {
          validateObject(headers, 'headers');
          const keys = ObjectKeys(headers);
          for (let i = 0; i < keys.length; i++) {
            const key = keys[i];
            head += processInformationHeader(key, headers[key], lenient);
          }
        }
      }

      head += '\r\n';

      return this._writeRaw(head, 'ascii', cb);
    };

    function processInformationHeader(name, value, lenient) {
      validateHeaderName(name);
      validateHeaderValue(name, value, lenient);
      return `${name}: ${value}\r\n`;
    }

    ServerResponse.prototype.writeContinue = function writeContinue(cb) {
      this.writeInformation(100, null, cb);
      this._sent100 = true;
    };

    ServerResponse.prototype.writeProcessing = function writeProcessing(cb) {
      this.writeInformation(102, null, cb);
    };

    ServerResponse.prototype.writeEarlyHints = function writeEarlyHints(hints, cb) {
      validateObject(hints, 'hints');

      if (hints.link === null || hints.link === undefined) {
        return;
      }

      const link = validateLinkHeaderValue(hints.link);

      if (link.length === 0) {
        return;
      }

      if (checkInvalidHeaderChar(link)) {
        throw new ERR_INVALID_CHAR('header content', 'Link');
      }

      const headers = { __proto__: null, Link: link };
      const keys = ObjectKeys(hints);
      for (let i = 0; i < keys.length; i++) {
        const key = keys[i];
        if (key !== 'link') {
          headers[key] = hints[key];
        }
      }

      this.writeInformation(103, headers, cb);
    };

    ServerResponse.prototype._implicitHeader = function _implicitHeader() {
      this.writeHead(this.statusCode);
    };

    ServerResponse.prototype.writeHead = writeHead;
    function writeHead(statusCode, reason, obj) {

      if (this._header) {
        throw new ERR_HTTP_HEADERS_SENT('write');
      }

      const originalStatusCode = statusCode;

      statusCode |= 0;
      if (statusCode < 100 || statusCode > 999) {
        throw new ERR_HTTP_INVALID_STATUS_CODE(originalStatusCode);
      }

      if (typeof reason === 'string') {

        this.statusMessage = reason;
      } else {

        this.statusMessage ||= STATUS_CODES[statusCode] || 'unknown';
        obj ??= reason;
      }
      this.statusCode = statusCode;

      let headers;
      if (this[kOutHeaders]) {

        let k;
        if (ArrayIsArray(obj)) {
          if (obj.length % 2 !== 0) {
            throw new ERR_INVALID_ARG_VALUE('headers', obj);
          }

          for (let n = 0; n < obj.length; n += 2) {
            k = obj[n + 0];
            this.removeHeader(k);
          }

          for (let n = 0; n < obj.length; n += 2) {
            k = obj[n + 0];
            if (k) this.appendHeader(k, obj[n + 1]);
          }
        } else if (obj) {
          const keys = ObjectKeys(obj);

          for (let i = 0; i < keys.length; i++) {
            k = keys[i];
            if (k) this.setHeader(k, obj[k]);
          }
        }

        headers = this[kOutHeaders];
      } else {

        headers = obj;
      }

      let statusLine;
      if (this.statusMessage === STATUS_CODES[statusCode]) {

        statusLine = statusLineCache[statusCode] ??=
          `HTTP/1.1 ${statusCode} ${this.statusMessage}\r\n`;
      } else {
        if (checkInvalidHeaderChar(this.statusMessage))
          throw new ERR_INVALID_CHAR('statusMessage');

        statusLine = `HTTP/1.1 ${statusCode} ${this.statusMessage}\r\n`;
      }

      if (statusCode === 204 || statusCode === 304 ||
          (statusCode >= 100 && statusCode <= 199)) {

        this._hasBody = false;
      }

      if (this._expect_continue && !this._sent100) {
        this.shouldKeepAlive = false;
      }

      this._storeHeader(statusLine, headers);

      return this;
    }

    function storeHTTPOptions(options) {
      this[kIncomingMessage] = options.IncomingMessage || IncomingMessage;
      this[kServerResponse] = options.ServerResponse || ServerResponse;

      const maxHeaderSize = options.maxHeaderSize;
      if (maxHeaderSize !== undefined)
        validateInteger(maxHeaderSize, 'maxHeaderSize', 0);
      this.maxHeaderSize = maxHeaderSize;

      const optimizeEmptyRequests = options.optimizeEmptyRequests;
      if (optimizeEmptyRequests !== undefined)
        validateBoolean(optimizeEmptyRequests, 'options.optimizeEmptyRequests');
      this[kOptimizeEmptyRequests] = optimizeEmptyRequests || false;

      const insecureHTTPParser = options.insecureHTTPParser;
      if (insecureHTTPParser !== undefined)
        validateBoolean(insecureHTTPParser, 'options.insecureHTTPParser');
      this.insecureHTTPParser = insecureHTTPParser;

      const httpValidation = options.httpValidation;
      if (httpValidation !== undefined) {
        validateOneOf(httpValidation, 'options.httpValidation',
                      ['strict', 'relaxed', 'insecure']);
        if (insecureHTTPParser !== undefined) {
          throw new ERR_INVALID_ARG_VALUE(
            'options.httpValidation',
            httpValidation,
            'cannot be used together with options.insecureHTTPParser',
          );
        }
      }
      this.httpValidation = httpValidation;

      const requestTimeout = options.requestTimeout;
      if (requestTimeout !== undefined) {
        validateInteger(requestTimeout, 'requestTimeout', 0);
        this.requestTimeout = requestTimeout;
      } else {
        this.requestTimeout = 300_000;
      }

      const headersTimeout = options.headersTimeout;
      if (headersTimeout !== undefined) {
        validateInteger(headersTimeout, 'headersTimeout', 0);
        this.headersTimeout = headersTimeout;
      } else {
        this.headersTimeout = MathMin(60_000, this.requestTimeout);
      }

      if (this.requestTimeout > 0 && this.headersTimeout > 0 && this.headersTimeout > this.requestTimeout) {
        throw new ERR_OUT_OF_RANGE('headersTimeout', '<= requestTimeout', headersTimeout);
      }

      const keepAliveTimeout = options.keepAliveTimeout;
      if (keepAliveTimeout !== undefined) {
        validateInteger(keepAliveTimeout, 'keepAliveTimeout', 0);
        this.keepAliveTimeout = keepAliveTimeout;
      } else {
        this.keepAliveTimeout = 5_000;
      }

      const keepAliveTimeoutBuffer = options.keepAliveTimeoutBuffer;
      if (keepAliveTimeoutBuffer !== undefined) {
        validateInteger(keepAliveTimeoutBuffer, 'keepAliveTimeoutBuffer', 0);
        this.keepAliveTimeoutBuffer = keepAliveTimeoutBuffer;
      } else {
        this.keepAliveTimeoutBuffer = 1000;
      }

      const connectionsCheckingInterval = options.connectionsCheckingInterval;
      if (connectionsCheckingInterval !== undefined) {
        validateInteger(connectionsCheckingInterval, 'connectionsCheckingInterval', 0);
        this.connectionsCheckingInterval = connectionsCheckingInterval;
      } else {
        this.connectionsCheckingInterval = 30_000;
      }

      const requireHostHeader = options.requireHostHeader;
      if (requireHostHeader !== undefined) {
        validateBoolean(requireHostHeader, 'options.requireHostHeader');
        this.requireHostHeader = requireHostHeader;
      } else {
        this.requireHostHeader = true;
      }

      const joinDuplicateHeaders = options.joinDuplicateHeaders;
      if (joinDuplicateHeaders !== undefined) {
        validateBoolean(joinDuplicateHeaders, 'options.joinDuplicateHeaders');
      }
      this.joinDuplicateHeaders = joinDuplicateHeaders;

      const rejectNonStandardBodyWrites = options.rejectNonStandardBodyWrites;
      if (rejectNonStandardBodyWrites !== undefined) {
        validateBoolean(rejectNonStandardBodyWrites, 'options.rejectNonStandardBodyWrites');
        this.rejectNonStandardBodyWrites = rejectNonStandardBodyWrites;
      } else {
        this.rejectNonStandardBodyWrites = false;
      }

      const shouldUpgradeCallback = options.shouldUpgradeCallback;
      if (shouldUpgradeCallback !== undefined) {
        validateFunction(shouldUpgradeCallback, 'options.shouldUpgradeCallback');
        this.shouldUpgradeCallback = shouldUpgradeCallback;
      } else {
        this.shouldUpgradeCallback = function() {
          return this.listenerCount('upgrade') > 0;
        };
      }
    }

    function setupConnectionsTracking() {

      this[kConnections] ||= new ConnectionsList();

      if (this[kConnectionsCheckingInterval]) {
        clearInterval(this[kConnectionsCheckingInterval]);
      }

      this[kConnectionsCheckingInterval] =
        setInterval(checkConnections.bind(this), this.connectionsCheckingInterval).unref();
    }

    function httpServerPreClose(server) {
      server.closeIdleConnections();
      clearInterval(server[kConnectionsCheckingInterval]);
    }

    function Server(options, requestListener) {
      if (!(this instanceof Server)) return new Server(options, requestListener);

      if (typeof options === 'function') {
        requestListener = options;
        options = kEmptyObject;
      } else if (options == null) {
        options = kEmptyObject;
      } else {
        validateObject(options, 'options');
      }

      storeHTTPOptions.call(this, options);

      net.Server.call(
        this,
        { allowHalfOpen: true, noDelay: options.noDelay ?? true,
          keepAlive: options.keepAlive,
          keepAliveInitialDelay: options.keepAliveInitialDelay,
          highWaterMark: options.highWaterMark });

      if (requestListener) {
        this.on('request', requestListener);
      }

      this.httpAllowHalfOpen = false;

      this.on('connection', connectionListener);
      this.on('listening', setupConnectionsTracking);

      this.timeout = 0;
      this.maxHeadersCount = null;
      this.maxRequestsPerSocket = 0;

      this[kUniqueHeaders] = parseUniqueHeadersOption(options.uniqueHeaders);
    }
    ObjectSetPrototypeOf(Server.prototype, net.Server.prototype);
    ObjectSetPrototypeOf(Server, net.Server);

    Server.prototype.close = function close() {
      httpServerPreClose(this);
      ReflectApply(net.Server.prototype.close, this, arguments);
      return this;
    };

    Server.prototype[SymbolAsyncDispose] = assignFunctionName(SymbolAsyncDispose, async function() {
      await promisify(this.close).call(this);
    });

    Server.prototype.closeAllConnections = function closeAllConnections() {
      if (!this[kConnections]) {
        return;
      }

      const connections = this[kConnections].all();

      for (let i = 0, l = connections.length; i < l; i++) {
        connections[i].socket.destroy();
      }
    };

    Server.prototype.closeIdleConnections = function closeIdleConnections() {
      if (!this[kConnections]) {
        return;
      }

      const connections = this[kConnections].idle();

      for (let i = 0, l = connections.length; i < l; i++) {
        if (connections[i].socket._httpMessage && !connections[i].socket._httpMessage.finished) {
          continue;
        }

        connections[i].socket.destroy();
      }
    };

    Server.prototype.setTimeout = function setTimeout(msecs, callback) {
      this.timeout = msecs;
      if (callback)
        this.on('timeout', callback);
      return this;
    };

    Server.prototype[EE.captureRejectionSymbol] =
    assignFunctionName(EE.captureRejectionSymbol, function(err, event, ...args) {
      switch (event) {
        case 'request': {
          const { 1: res } = args;
          if (!res.headersSent && !res.writableEnded) {

            const names = res.getHeaderNames();
            for (let i = 0; i < names.length; i++) {
              res.removeHeader(names[i]);
            }
            res.statusCode = 500;
            res.end(STATUS_CODES[500]);
          } else {
            res.destroy();
          }
          break;
        }
        default:
          ReflectApply(
            net.Server.prototype[SymbolFor('nodejs.rejection')],
            this, arguments);
      }
    });

    function checkConnections() {
      const headersTimeout =
        NumberIsFinite(this.headersTimeout) && this.headersTimeout >= 0 ?
          this.headersTimeout : 0;
      const requestTimeout =
        NumberIsFinite(this.requestTimeout) && this.requestTimeout >= 0 ?
          this.requestTimeout : 0;

      if (headersTimeout === 0 && requestTimeout === 0) {
        return;
      }

      const expired = this[kConnections].expired(headersTimeout, requestTimeout);

      for (let i = 0; i < expired.length; i++) {
        const socket = expired[i].socket;

        if (socket) {
          onRequestTimeout(socket);
        }
      }
    }

    function connectionListener(socket) {
      defaultTriggerAsyncIdScope(
        getOrSetAsyncId(socket), connectionListenerInternal, this, socket,
      );
    }

    function connectionListenerInternal(server, socket) {
      debug('SERVER new http connection');

      socket.server = server;

      if (server.timeout && typeof socket.setTimeout === 'function')
        socket.setTimeout(server.timeout);
      socket.on('timeout', socketOnTimeout);

      const parser = parsers.alloc();

      const lenientFlags = calculateLenientFlags(server.httpValidation, server.insecureHTTPParser);

      parser.initialize(
        HTTPParser.REQUEST,
        new HTTPServerAsyncResource('HTTPINCOMINGMESSAGE', socket),
        server.maxHeaderSize || 0,
        lenientFlags,
        server[kConnections],
      );
      parser.socket = socket;
      socket.parser = parser;

      if (typeof server.maxHeadersCount === 'number') {
        parser.maxHeaderPairs = server.maxHeadersCount << 1;
      }

      const state = {
        onData: null,
        onEnd: null,
        onClose: null,
        onDrain: null,
        outgoing: [],
        incoming: [],

        outgoingData: 0,
        requestsCount: 0,
        keepAliveTimeoutSet: false,
        onPendingData: null,
        server,
        socket,
      };
      state.onPendingData = updateOutgoingData.bind(undefined, socket, state);
      state.onData = socketOnData.bind(undefined,
                                       server, socket, parser, state);
      state.onEnd = socketOnEnd.bind(undefined,
                                     server, socket, parser, state);
      state.onClose = socketOnClose.bind(undefined,
                                         socket, state);
      state.onDrain = socketOnDrain.bind(undefined,
                                         socket, state);
      socket.on('data', state.onData);
      socket.on('error', socketOnError);
      socket.on('end', state.onEnd);
      socket.on('close', state.onClose);
      socket.on('drain', state.onDrain);
      parser.onIncoming = parserOnIncoming.bind(undefined,
                                                server, socket, state);

      socket.on('resume', onSocketResume);
      socket.on('pause', onSocketPause);

      socket.on = generateSocketListenerWrapper('on');
      socket.addListener = generateSocketListenerWrapper('addListener');
      socket.prependListener = generateSocketListenerWrapper('prependListener');
      socket.setEncoding = socketSetEncoding;

      if (socket._handle?.isStreamBase &&
          !socket._handle._consumed) {
        parser._consumed = true;
        socket._handle._consumed = true;
        parser.consume(socket._handle);
      }
      parser[kOnExecute] =
        onParserExecute.bind(undefined,
                             server, socket, parser, state);

      parser[kOnTimeout] =
        onParserTimeout.bind(undefined,
                             server, socket);

      socket._paused = false;
    }

    function socketSetEncoding() {
      throw new ERR_HTTP_SOCKET_ENCODING();
    }

    function updateOutgoingData(socket, state, delta) {
      state.outgoingData += delta;
      socketOnDrain(socket, state);
    }

    function socketOnDrain(socket, state) {
      const needPause = state.outgoingData > socket.writableHighWaterMark;

      if (socket._paused && !needPause) {
        socket._paused = false;
        if (socket.parser)
          socket.parser.resume();
        socket.resume();
      }

      const msg = socket._httpMessage;

      if (msg && !msg.finished && msg[kNeedDrain] && msg.writableLength === 0) {
        msg[kNeedDrain] = false;
        msg.emit('drain');
      }
    }

    function socketOnTimeout() {
      const req = this.parser?.incoming;
      const reqTimeout = req && !req.complete && req.emit('timeout', this);
      const res = this._httpMessage;
      const resTimeout = res && res.emit('timeout', this);
      const serverTimeout = this.server.emit('timeout', this);

      if (!reqTimeout && !resTimeout && !serverTimeout)
        this.destroy();
    }

    function socketOnClose(socket, state) {
      debug('server socket close');
      freeParser(socket.parser, null, socket);
      abortIncoming(state.incoming);
      abortOutgoing(state.outgoing);
    }

    function abortIncoming(incoming) {
      while (incoming.length) {
        const req = incoming.shift();
        req.destroy(new ConnResetException('aborted'));
      }
    }

    function abortOutgoing(outgoing) {
      while (outgoing.length) {
        const req = outgoing.shift();
        req.destroy(new ConnResetException('aborted'));
      }
    }

    function socketOnEnd(server, socket, parser, state) {
      const ret = parser.finish();

      if (ret instanceof Error) {
        debug('parse error');

        socketOnError.call(socket, ret);
      } else if (!server.httpAllowHalfOpen) {
        socket.end();
      } else if (state.outgoing.length) {
        state.outgoing[state.outgoing.length - 1]._last = true;
      } else if (socket._httpMessage) {
        socket._httpMessage._last = true;
      } else {
        socket.end();
      }
    }

    function socketOnData(server, socket, parser, state, d) {
      assert(!socket._paused);
      debug('SERVER socketOnData %d', d.length);

      const ret = parser.execute(d);
      onParserExecuteCommon(server, socket, parser, state, ret, d);
    }

    function onRequestTimeout(socket) {

      socketOnError.call(socket, new ERR_HTTP_REQUEST_TIMEOUT());
    }

    function onParserExecute(server, socket, parser, state, ret) {

      socket._unrefTimer();
      debug('SERVER socketOnParserExecute %d', ret);
      onParserExecuteCommon(server, socket, parser, state, ret, undefined);
    }

    function onParserTimeout(server, socket) {
      const serverTimeout = server.emit('timeout', socket);

      if (!serverTimeout)
        socket.destroy();
    }

    const noop = () => {};
    const badRequestResponse = Buffer.from(
      `HTTP/1.1 400 ${STATUS_CODES[400]}\r\n` +
      'Connection: close\r\n\r\n', 'ascii',
    );
    const requestTimeoutResponse = Buffer.from(
      `HTTP/1.1 408 ${STATUS_CODES[408]}\r\n` +
      'Connection: close\r\n\r\n', 'ascii',
    );
    const requestHeaderFieldsTooLargeResponse = Buffer.from(
      `HTTP/1.1 431 ${STATUS_CODES[431]}\r\n` +
      'Connection: close\r\n\r\n', 'ascii',
    );

    const requestChunkExtensionsTooLargeResponse = Buffer.from(
      `HTTP/1.1 413 ${STATUS_CODES[413]}\r\n` +
      'Connection: close\r\n\r\n', 'ascii',
    );

    function socketOnError(e) {

      this.removeListener('error', socketOnError);

      if (this.listenerCount('error', noop) === 0) {
        this.on('error', noop);
      }

      if (!this.server.emit('clientError', e, this)) {

        if (this.writable &&
            (!this._httpMessage || !this._httpMessage._headerSent)) {
          let response;

          switch (e.code) {
            case 'HPE_HEADER_OVERFLOW':
              response = requestHeaderFieldsTooLargeResponse;
              break;
            case 'HPE_CHUNK_EXTENSIONS_OVERFLOW':
              response = requestChunkExtensionsTooLargeResponse;
              break;
            case 'ERR_HTTP_REQUEST_TIMEOUT':
              response = requestTimeoutResponse;
              break;
            default:
              response = badRequestResponse;
              break;
          }

          this.write(response);
        }
        this.destroy(e);
      }
    }

    class UpgradeStream extends Duplex {
      constructor(socket, req) {
        super({
          allowHalfOpen: socket.allowHalfOpen,
        });

        this[kSocket] = socket;
        this[kIncomingMessage] = req;

        socket.on('error', (err) => this.destroy(err));

        socket.on('close', () => this.destroy());
        this.on('close', () => socket.destroy());

        socket.on('end', () => {
          this.push(null);

          if (this.readableLength === 0) {
            this.resume();
          }
        });

      }

      requestBodyCompleted(upgradeHead) {
        this[kIncomingMessage] = null;

        if (upgradeHead?.length > 0) {
          if (!this.push(upgradeHead)) {
            this[kSocket].pause();
          }
        }

        this[kSocket].on('data', (data) => {
          if (!this.push(data)) {
            this[kSocket].pause();
          }
        });
      }

      _read(size) {

        this[kIncomingMessage]?.resume();

        this[kSocket].resume();
      }

      _final(callback) {
        this[kSocket].end(callback);
      }

      _write(chunk, encoding, callback) {
        this[kSocket].write(chunk, encoding, callback);
      }

      _destroy(err, callback) {
        this[kSocket].destroy(err);
        callback(err);
      }
    }

    function onParserExecuteCommon(server, socket, parser, state, ret, d) {
      if (ret instanceof Error) {
        prepareError(ret, parser, d);
        debug('parse error', ret);
        socketOnError.call(socket, ret);
      } else if (parser.incoming?.upgrade) {

        const req = parser.incoming;
        debug('SERVER upgrade or connect', req.method);
        const eventName = req.method === 'CONNECT' ? 'connect' : 'upgrade';

        let upgradeStream;
        if (req.complete) {
          d ||= parser.getCurrentBuffer();

          socket.removeListener('data', state.onData);
          socket.removeListener('end', state.onEnd);
          socket.removeListener('close', state.onClose);
          socket.removeListener('drain', state.onDrain);
          socket.removeListener('error', socketOnError);
          socket.removeListener('timeout', socketOnTimeout);

          unconsume(parser, socket);
          parser.finish();
          freeParser(parser, req, socket);
          parser = null;

          upgradeStream = socket;
        } else {

          if (socket[kUpgradeStream]) {

            return;
          }

          d ||= Buffer.alloc(0);

          upgradeStream = new UpgradeStream(socket, req);
          socket[kUpgradeStream] = upgradeStream;
        }

        if (server.listenerCount(eventName) > 0) {
          debug('SERVER have listener for %s', eventName);

          const bodyHead = d.slice(ret, d.length);

          if (req.complete && socket[kUpgradeStream]) {

            socket[kUpgradeStream].requestBodyCompleted(bodyHead);
          } else {
            socket.readableFlowing = null;
            server.emit(eventName, req, upgradeStream, bodyHead);
          }
        } else {

          socket.destroy();
        }
      } else if (parser.incoming && parser.incoming.method === 'PRI') {
        debug('SERVER got PRI request');
        socket.destroy();
      }

      if (socket._paused && socket.parser) {

        debug('pause parser');
        socket.parser.pause();
      }
    }

    function clearIncoming(req) {
      req ||= this;
      const parser = req.socket?.parser;

      if (parser && parser.incoming === req) {
        if (req.readableEnded) {
          parser.incoming = null;
        } else {
          req.on('end', clearIncoming);
        }
      }
    }

    function resOnFinish(req, res, socket, state, server) {
      if (onResponseFinishChannel.hasSubscribers) {
        onResponseFinishChannel.publish({
          request: req,
          response: res,
          socket,
          server,
        });
      }

      assert(state.incoming.length === 0 || state.incoming[0] === req);

      req[kDetachAbortSignal]();
      state.incoming.shift();

      if (!req._consuming && !req._readableState.resumeScheduled)
        req._dump();

      res.detachSocket(socket);
      clearIncoming(req);
      process.nextTick(emitCloseNT, res);

      if (res._last) {
        if (typeof socket.destroySoon === 'function') {
          socket.destroySoon();
        } else {
          socket.end();
        }
      } else if (state.outgoing.length === 0) {
        const keepAliveTimeout = NumberIsFinite(server.keepAliveTimeout) && server.keepAliveTimeout >= 0 ?
          server.keepAliveTimeout : 0;
        const keepAliveTimeoutBuffer = NumberIsFinite(server.keepAliveTimeoutBuffer) && server.keepAliveTimeoutBuffer >= 0 ?
          server.keepAliveTimeoutBuffer : 1e3;

        if (keepAliveTimeout && typeof socket.setTimeout === 'function') {

          socket.setTimeout(keepAliveTimeout + keepAliveTimeoutBuffer);
          state.keepAliveTimeoutSet = true;
        }
      } else {

        const m = state.outgoing.shift();
        if (m) {
          m.assignSocket(socket);
        }
      }
    }

    function emitCloseNT(self) {
      if (!self._closed) {
        self.destroyed = true;
        self._closed = true;
        self.emit('close');
      }
    }

    function hasRequestHeader(req, length, lowerName) {
      const rawHeaders = req.rawHeaders;
      const count = req[kHeadersCount];
      for (let i = 0; i < count; i += 2) {
        const key = rawHeaders[i];
        if (key.length === length && asciiEqualIgnoreCase(key, lowerName))
          return true;
      }
      return false;
    }

    function hasBodyHeaders(req) {
      const rawHeaders = req.rawHeaders;
      const count = req[kHeadersCount];
      for (let i = 0; i < count; i += 2) {
        const key = rawHeaders[i];
        const length = key.length;
        if (length === 14) {
          if (asciiEqualIgnoreCase(key, 'content-length'))
            return true;
        } else if (length === 17) {
          if (asciiEqualIgnoreCase(key, 'transfer-encoding'))
            return true;
        }
      }
      return false;
    }

    function getResponseOptions(server, socket) {
      const highWaterMark = socket.writableHighWaterMark;
      const rejectNonStandardBodyWrites = server.rejectNonStandardBodyWrites;
      if (server[kServerResponse] !== ServerResponse) {
        return { highWaterMark, rejectNonStandardBodyWrites };
      }
      let options = server[kResponseOptions];
      if (options === undefined ||
          options.highWaterMark !== highWaterMark ||
          options.rejectNonStandardBodyWrites !== rejectNonStandardBodyWrites) {
        options = server[kResponseOptions] =
          { highWaterMark, rejectNonStandardBodyWrites };
      }
      return options;
    }

    function onResponseFinish() {
      const state = this[kConnectionState];
      resOnFinish(this.req, this, state.socket, state, state.server);
    }

    function parserOnIncoming(server, socket, state, req, keepAlive) {
      resetSocketTimeout(server, socket, state);

      if (req.upgrade) {
        req.upgrade = req.method === 'CONNECT' ||
                      !!server.shouldUpgradeCallback(req);
        if (req.upgrade) {
          return 0;
        }
      }

      state.incoming.push(req);

      if (!socket._paused) {
        const ws = socket._writableState;
        if (ws.needDrain || state.outgoingData >= socket.writableHighWaterMark) {
          socket._paused = true;

          socket.pause();
        }
      }

      const res = new server[kServerResponse](req, getResponseOptions(server, socket));
      res._keepAliveTimeout = server.keepAliveTimeout;
      res._maxRequestsPerSocket = server.maxRequestsPerSocket;
      res._onPendingData = state.onPendingData;
      res[kConnectionState] = state;

      res.shouldKeepAlive = keepAlive;
      res[kUniqueHeaders] = server[kUniqueHeaders];

      if (onRequestStartChannel.hasSubscribers) {
        onRequestStartChannel.publish({
          request: req,
          response: res,
          socket,
          server,
        });
      }

      const shouldOptimize = server[kOptimizeEmptyRequests] === true && !hasBodyHeaders(req);

      if (shouldOptimize) {

        req._dumpAndCloseReadable();
        req._read();
      }

      if (socket._httpMessage) {

        state.outgoing.push(res);
      } else {
        res.assignSocket(socket);
      }

      res.on('finish', onResponseFinish);

      let handled = false;

      if (req.httpVersionMajor === 1 && req.httpVersionMinor === 1) {

        if (server.requireHostHeader && !hasRequestHeader(req, 4, 'host')) {
          res.writeHead(400, ['Connection', 'close']);
          res.end();
          return 0;
        }

        const isRequestsLimitSet = (
          typeof server.maxRequestsPerSocket === 'number' &&
          server.maxRequestsPerSocket > 0
        );

        if (isRequestsLimitSet) {
          state.requestsCount++;
          res.maxRequestsOnConnectionReached = (
            server.maxRequestsPerSocket <= state.requestsCount);
        }

        if (isRequestsLimitSet &&
          (server.maxRequestsPerSocket < state.requestsCount)) {
          handled = true;
          server.emit('dropRequest', req, socket);
          res.writeHead(503);
          res.end();
        } else {
          const expect = getRawHeader(req, 'expect', true);
          if (expect !== undefined) {
            handled = true;

            if (continueExpression.test(expect)) {
              res._expect_continue = true;
              if (server.listenerCount('checkContinue') > 0) {
                server.emit('checkContinue', req, res);
              } else {
                res.writeContinue();
                server.emit('request', req, res);
              }
            } else if (server.listenerCount('checkExpectation') > 0) {
              server.emit('checkExpectation', req, res);
            } else {
              res.writeHead(417);
              res.end();
            }
          }
        }
      }

      if (!handled) {
        server.emit('request', req, res);
      }

      return 0;
    }

    function resetSocketTimeout(server, socket, state) {
      if (!state.keepAliveTimeoutSet)
        return;

      socket.setTimeout(server.timeout || 0);
      state.keepAliveTimeoutSet = false;
    }

    function onSocketResume() {

      if (this._paused) {
        this.pause();
        return;
      }

      if (this._handle && !this._handle.reading) {
        this._handle.reading = true;
        this._handle.readStart();
      }
    }

    function onSocketPause() {
      if (this._handle?.reading) {
        this._handle.reading = false;
        this._handle.readStop();
      }
    }

    function unconsume(parser, socket) {
      if (socket._handle) {
        if (parser._consumed)
          parser.unconsume();
        parser._consumed = false;
        socket.removeListener('pause', onSocketPause);
        socket.removeListener('resume', onSocketResume);
      }
    }

    function generateSocketListenerWrapper(originalFnName) {
      return function socketListenerWrap(ev, fn) {
        const res = net.Socket.prototype[originalFnName].call(this,
                                                              ev, fn);
        if (!this.parser) {
          this.on = net.Socket.prototype.on;
          this.addListener = net.Socket.prototype.addListener;
          this.prependListener = net.Socket.prototype.prependListener;
          return res;
        }

        if (ev === 'data' || ev === 'readable')
          unconsume(this.parser, this);

        return res;
      };
    }

    module.exports = {
      STATUS_CODES,
      Server,
      ServerResponse,
      setupConnectionsTracking,
      storeHTTPOptions,
      _connectionListener: connectionListener,
      kServerResponse,
      httpServerPreClose,
      kConnectionsCheckingInterval,
    };
  },

  "internal/http": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      Date,
      Number,
      NumberParseInt,
      Symbol,
      decodeURIComponent,
    } = primordials;

    const { setUnrefTimeout } = require('internal/timers');
    const {
      categoryEnabledChecker,
      trace,
      nodeTraceEventCategory,
      kAsyncBegin,
      kAsyncEnd,
    } = require('internal/trace_events');

    const { URL } = require('internal/url');
    const { Buffer } = require('buffer');
    const { isIPv4 } = require('internal/net');
    const { ERR_PROXY_INVALID_CONFIG } = require('internal/errors').codes;
    let utcCache;
    let utcHeaderCache;

    function utcDate() {
      if (!utcCache) cache();
      return utcCache;
    }

    function utcDateHeader() {
      utcHeaderCache ||= 'Date: ' + utcDate() + '\r\n';
      return utcHeaderCache;
    }

    function cache() {
      const d = new Date();
      utcCache = d.toUTCString();
      setUnrefTimeout(resetCache, 1000 - d.getMilliseconds());
    }

    function resetCache() {
      utcCache = undefined;
      utcHeaderCache = undefined;
    }

    let traceEventId = 0;

    function getNextTraceEventId() {
      return ++traceEventId;
    }

    const isTraceHTTPEnabled = categoryEnabledChecker('node.http');

    const traceEventCategory = nodeTraceEventCategory('node.http');

    function traceBegin(...args) {
      trace(kAsyncBegin, traceEventCategory, ...args);
    }

    function traceEnd(...args) {
      trace(kAsyncEnd, traceEventCategory, ...args);
    }

    function ipToInt(ip) {
      const octets = ip.split('.');
      let result = 0;
      for (let i = 0; i < octets.length; i++) {
        result = (result << 8) + NumberParseInt(octets[i]);
      }

      return result >>> 0;
    }

    class ProxyConfig {
      constructor(proxyUrl, keepAlive, noProxyList) {
        let parsedURL;
        try {
          parsedURL = new URL(proxyUrl);
        } catch {
          throw new ERR_PROXY_INVALID_CONFIG(`Invalid proxy URL: ${proxyUrl}`);
        }
        const { hostname, port, protocol, username, password } = parsedURL;

        if (username || password) {
          parsedURL.username = '';
          parsedURL.password = '';
          this.href = parsedURL.href;
        } else {
          this.href = proxyUrl;
        }
        this.protocol = protocol;

        if (username || password) {

          const auth = `${decodeURIComponent(username)}:${decodeURIComponent(password)}`;
          this.auth = `Basic ${Buffer.from(auth).toString('base64')}`;
        }
        if (noProxyList) {
          this.bypassList = noProxyList.split(',').map((entry) => entry.trim().toLowerCase());
        } else {
          this.bypassList = [];
        }

        this.proxyConnectionOptions = {

          host: hostname[0] === '[' ? hostname.slice(1, -1) : hostname,

          port: port ? Number(port) : (protocol === 'https:' ? 443 : 80),
        };
      }

      shouldUseProxy(hostname, port) {
        const bypassList = this.bypassList;
        if (this.bypassList.length === 0) {
          return true;
        }

        const host = hostname.toLowerCase();
        const hostWithPort = port ? `${host}:${port}` : host;

        for (let i = 0; i < bypassList.length; i++) {
          const entry = bypassList[i];

          if (entry === '*') return false;
          if (entry === host || entry === hostWithPort) return false;

          if (entry[0] === '.') {
            const suffix = entry.substring(1);
            if (host === suffix || (host.endsWith(suffix) && host[host.length - suffix.length - 1] === '.')) return false;
          }

          if (entry.startsWith('*.') && host.endsWith(entry.substring(1))) return false;

          if (entry.includes('-') && isIPv4(host)) {
            let { 0: startIP, 1: endIP } = entry.split('-');
            startIP = startIP.trim();
            endIP = endIP.trim();
            if (startIP && endIP && isIPv4(startIP) && isIPv4(endIP)) {
              const hostInt = ipToInt(host);
              const startInt = ipToInt(startIP);
              const endInt = ipToInt(endIP);
              if (hostInt >= startInt && hostInt <= endInt) return false;
            }
          }

        }

        return true;
      }
    }

    function parseProxyUrl(env, protocol) {

      const proxyUrl = (protocol === 'https:') ?
        (env.https_proxy || env.HTTPS_PROXY) : (env.http_proxy || env.HTTP_PROXY);

      if (!proxyUrl) {
        return null;
      }

      if (proxyUrl.includes('\r') || proxyUrl.includes('\n')) {
        throw new ERR_PROXY_INVALID_CONFIG(`Invalid proxy URL: ${proxyUrl}`);
      }

      return proxyUrl;
    }

    function parseProxyConfigFromEnv(env, protocol, keepAlive) {

      if (protocol !== 'http:' && protocol !== 'https:') {
        return null;
      }

      const proxyUrl = parseProxyUrl(env, protocol);
      if (proxyUrl === null) {
        return null;
      }

      if (!proxyUrl.startsWith('http://') && !proxyUrl.startsWith('https://')) {
        return null;
      }

      const noProxyList = env.no_proxy || env.NO_PROXY;
      return new ProxyConfig(proxyUrl, keepAlive, noProxyList);
    }

    function checkShouldUseProxy(proxyConfig, reqOptions) {
      if (!proxyConfig) {
        return false;
      }
      if (reqOptions.socketPath) {

        return false;
      }
      return proxyConfig.shouldUseProxy(reqOptions.host || 'localhost', reqOptions.port);
    }

    function filterEnvForProxies(env) {
      return {
        __proto__: null,
        http_proxy: env.http_proxy,
        HTTP_PROXY: env.HTTP_PROXY,
        https_proxy: env.https_proxy,
        HTTPS_PROXY: env.HTTPS_PROXY,
        no_proxy: env.no_proxy,
        NO_PROXY: env.NO_PROXY,
      };
    }

    function getGlobalAgent(proxyEnv, Agent) {
      return new Agent({
        keepAlive: true, scheduling: 'lifo', timeout: 5000,
        proxyEnv,
      });
    }

    module.exports = {
      kOutHeaders: Symbol('kOutHeaders'),
      kNeedDrain: Symbol('kNeedDrain'),
      kProxyConfig: Symbol('kProxyConfig'),
      kWaitForProxyTunnel: Symbol('kWaitForProxyTunnel'),
      checkShouldUseProxy,
      parseProxyConfigFromEnv,
      utcDate,
      utcDateHeader,
      traceBegin,
      traceEnd,
      getNextTraceEventId,
      isTraceHTTPEnabled,
      filterEnvForProxies,
      getGlobalAgent,
      parseProxyUrl,
    };
  },

  "internal/freelist": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ReflectApply,
    } = primordials;

    class FreeList {
      constructor(name, max, ctor) {
        this.name = name;
        this.ctor = ctor;
        this.max = max;
        this.list = [];
      }

      alloc() {
        return this.list.length > 0 ?
          this.list.pop() :
          ReflectApply(this.ctor, this, arguments);
      }

      free(obj) {
        if (this.list.length < this.max) {
          this.list.push(obj);
          return true;
        }
        return false;
      }
    }

    module.exports = FreeList;
  },
}, {});

module.exports = load("http");
