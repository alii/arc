"use strict";

// node's http2, over the sessions of spark:http2

const internal = require("spark:internal");
require("spark:http2");
require("node:http");
require("node:tls");

const load = internal.port(require, {
  "http2": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      connect,
      constants,
      createServer,
      createSecureServer,
      getDefaultSettings,
      getPackedSettings,
      getUnpackedSettings,
      performServerHandshake,
      sensitiveHeaders,
      Http2ServerRequest,
      Http2ServerResponse,
    } = require('internal/http2/core');

    module.exports = {
      connect,
      constants,
      createServer,
      createSecureServer,
      getDefaultSettings,
      getPackedSettings,
      getUnpackedSettings,
      performServerHandshake,
      sensitiveHeaders,
      Http2ServerRequest,
      Http2ServerResponse,
    };
  },

  "internal/http2/core": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayFrom,
      ArrayIsArray,
      MathMin,
      Number,
      ObjectAssign,
      ObjectDefineProperty,
      ObjectEntries,
      ObjectHasOwn,
      Promise,
      Proxy,
      ReflectApply,
      ReflectGet,
      ReflectGetPrototypeOf,
      ReflectSet,
      SafeMap,
      SafeSet,
      Symbol,
      SymbolAsyncDispose,
      SymbolDispose,
      Uint32Array,
      Uint8Array,
    } = primordials;

    const {
      assignFunctionName,
      assertCrypto,
      customInspectSymbol: kInspect,
      kEmptyObject,
      promisify,
      deprecate,
      deprecateProperty,
    } = require('internal/util');

    assertCrypto();

    const assert = require('assert');
    const EventEmitter = require('events');
    const { addAbortListener } = require('internal/events/abort_listener');
    const fs = require('fs');
    const http = require('http');
    const { readUInt16BE, readUInt32BE } = require('internal/buffer');
    const { URL, getURLOrigin } = require('internal/url');
    const net = require('net');
    const { Duplex } = require('stream');
    const tls = require('tls');
    const { setImmediate, setTimeout, clearTimeout } = require('timers');

    const {
      Server: HttpServer,
      httpServerPreClose,
      setupConnectionsTracking,
      storeHTTPOptions,
    } = require('_http_server');
    const JSStreamSocket = require('internal/js_stream_socket');

    const {
      defaultTriggerAsyncIdScope,
      symbols: {
        async_id_symbol,
        owner_symbol,
      },
    } = require('internal/async_hooks');
    const { AsyncResource } = require('async_hooks');

    const {
      AbortError,
      aggregateTwoErrors,
      codes: {
        ERR_HTTP2_ALTSVC_INVALID_ORIGIN,
        ERR_HTTP2_ALTSVC_LENGTH,
        ERR_HTTP2_GOAWAY_SESSION,
        ERR_HTTP2_HEADERS_AFTER_RESPOND,
        ERR_HTTP2_HEADERS_SENT,
        ERR_HTTP2_INVALID_INFO_STATUS,
        ERR_HTTP2_INVALID_ORIGIN,
        ERR_HTTP2_INVALID_PACKED_SETTINGS_LENGTH,
        ERR_HTTP2_INVALID_SESSION,
        ERR_HTTP2_INVALID_SETTING_VALUE,
        ERR_HTTP2_INVALID_STREAM,
        ERR_HTTP2_MAX_PENDING_SETTINGS_ACK,
        ERR_HTTP2_NESTED_PUSH,
        ERR_HTTP2_NO_MEM,
        ERR_HTTP2_NO_SOCKET_MANIPULATION,
        ERR_HTTP2_ORIGIN_LENGTH,
        ERR_HTTP2_OUT_OF_STREAMS,
        ERR_HTTP2_PAYLOAD_FORBIDDEN,
        ERR_HTTP2_PING_CANCEL,
        ERR_HTTP2_PING_LENGTH,
        ERR_HTTP2_PUSH_DISABLED,
        ERR_HTTP2_SEND_FILE,
        ERR_HTTP2_SEND_FILE_NOSEEK,
        ERR_HTTP2_SESSION_ERROR,
        ERR_HTTP2_SETTINGS_CANCEL,
        ERR_HTTP2_SOCKET_BOUND,
        ERR_HTTP2_SOCKET_UNBOUND,
        ERR_HTTP2_STATUS_101,
        ERR_HTTP2_STATUS_INVALID,
        ERR_HTTP2_STREAM_CANCEL,
        ERR_HTTP2_STREAM_ERROR,
        ERR_HTTP2_STREAM_SELF_DEPENDENCY,
        ERR_HTTP2_TOO_MANY_CUSTOM_SETTINGS,
        ERR_HTTP2_TOO_MANY_ORIGINS,
        ERR_HTTP2_TRAILERS_ALREADY_SENT,
        ERR_HTTP2_TRAILERS_NOT_READY,
        ERR_HTTP2_UNSUPPORTED_PROTOCOL,
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_ARG_VALUE,
        ERR_INVALID_CHAR,
        ERR_OUT_OF_RANGE,
        ERR_SOCKET_CLOSED,
      },
      hideStackFrames,
    } = require('internal/errors');
    const {
      isUint32,
      validateAbortSignal,
      validateBoolean,
      validateBuffer,
      validateFunction,
      validateInt32,
      validateInteger,
      validateNumber,
      validateString,
      validateUint32,
    } = require('internal/validators');
    const fsPromisesInternal = require('internal/fs/promises');
    const { utcDate } = require('internal/http');
    const {
      Http2ServerRequest,
      Http2ServerResponse,
      onServerStream,
    } = require('internal/http2/compat');

    const {
      assertIsObject,
      assertIsArray,
      assertValidPseudoHeader,
      assertValidPseudoHeaderResponse,
      assertValidPseudoHeaderTrailer,
      assertWithinRange,
      buildNgHeaderString,
      getAuthority,
      getDefaultSettings,
      getSessionState,
      getSettings,
      getStreamState,
      isPayloadMeaningless,
      kAuthority,
      kSensitiveHeaders,
      kStrictSingleValueFields,
      kSocket,
      kRequest,
      kProtocol,
      kProxySocket,
      MAX_ADDITIONAL_SETTINGS,
      NghttpError,
      prepareRequestHeadersArray,
      prepareRequestHeadersObject,
      remoteCustomSettingsToBuffer,
      sessionName,
      toHeaderObject,
      updateOptionsBuffer,
      updateSettingsBuffer,
    } = require('internal/http2/util');
    const {
      writeGeneric,
      writevGeneric,
      onStreamRead,
      kAfterAsyncWrite,
      kMaybeDestroy,
      kUpdateTimer,
      kHandle,
      kSession,
      kBoundSession,
      setStreamTimeout,
    } = require('internal/stream_base_commons');
    const { kTimeout } = require('internal/timers');
    const { isArrayBufferView } = require('internal/util/types');
    const { format } = require('internal/util/inspect');

    const { FileHandle } = internalBinding('fs');
    const binding = internalBinding('http2');
    const {
      ShutdownWrap,
      kReadBytesOrError,
      streamBaseState,
    } = internalBinding('stream_wrap');
    const { UV_EOF } = internalBinding('uv');

    const { StreamPipe } = internalBinding('stream_pipe');
    const { _connectionListener: httpConnectionListener } = http;

    const dc = require('diagnostics_channel');
    const onClientStreamCreatedChannel = dc.channel('http2.client.stream.created');
    const onClientStreamStartChannel = dc.channel('http2.client.stream.start');
    const onClientStreamErrorChannel = dc.channel('http2.client.stream.error');
    const onClientStreamBodyChunkSentChannel = dc.channel('http2.client.stream.bodyChunkSent');
    const onClientStreamBodySentChannel = dc.channel('http2.client.stream.bodySent');
    const onClientStreamFinishChannel = dc.channel('http2.client.stream.finish');
    const onClientStreamCloseChannel = dc.channel('http2.client.stream.close');
    const onServerStreamCreatedChannel = dc.channel('http2.server.stream.created');
    const onServerStreamStartChannel = dc.channel('http2.server.stream.start');
    const onServerStreamErrorChannel = dc.channel('http2.server.stream.error');
    const onServerStreamFinishChannel = dc.channel('http2.server.stream.finish');
    const onServerStreamCloseChannel = dc.channel('http2.server.stream.close');

    let debug = require('internal/util/debuglog').debuglog('http2', (fn) => {
      debug = fn;
    });
    const debugEnabled = debug.enabled;

    function debugStream(id, sessionType, message, ...args) {
      if (!debugEnabled) {
        return;
      }
      debug('Http2Stream %s [Http2Session %s]: ' + message,
            id, sessionName(sessionType), ...args);
    }

    function debugStreamObj(stream, message, ...args) {
      const session = stream[kSession];
      const type = session ? session[kType] : undefined;
      debugStream(stream[kID], type, message, ...args);
    }

    function debugSession(sessionType, message, ...args) {
      debug('Http2Session %s: ' + message, sessionName(sessionType),
            ...args);
    }

    function debugSessionObj(session, message, ...args) {
      debugSession(session[kType], message, ...args);
    }

    const kMaxFrameSize = (2 ** 24) - 1;
    const kMaxInt = (2 ** 32) - 1;
    const kMaxInitialWindowSize = (2 ** 31) - 1;

    const kMinConnectionWindowSize = 1;
    const kMaxStreams = (2 ** 32) - 1;
    const kMaxALTSVC = (2 ** 14) - 2;

    const kQuotedString = /^[\x09\x20-\x5b\x5d-\x7e\x80-\xff]*$/;

    const { constants, nameForErrorCode } = binding;

    const NETServer = net.Server;
    const TLSServer = tls.Server;

    const kAlpnProtocol = Symbol('alpnProtocol');
    const kEncrypted = Symbol('encrypted');
    const kID = Symbol('id');
    const kInit = Symbol('init');
    const kInfoHeaders = Symbol('sent-info-headers');
    const kLocalSettings = Symbol('local-settings');
    const kNativeFields = Symbol('kNativeFields');
    const kMaxOriginSetSize = Symbol('max-ORIGIN-set-size');
    const kOptions = Symbol('options');
    const kOwner = owner_symbol;
    const kOrigin = Symbol('origin');
    const kPendingRequestCalls = Symbol('kPendingRequestCalls');
    const kProceed = Symbol('proceed');
    const kRemoteSettings = Symbol('remote-settings');
    const kRequestAsyncResource = Symbol('requestAsyncResource');
    const kSentHeaders = Symbol('sent-headers');
    const kRawHeaders = Symbol('raw-headers');
    const kSentTrailers = Symbol('sent-trailers');
    const kServer = Symbol('server');
    const kState = Symbol('state');
    const kType = Symbol('type');
    const kWriteGeneric = Symbol('write-generic');
    const kSessions = Symbol('sessions');

    const {
      kBitfield,
      kSessionPriorityListenerCount,
      kSessionFrameErrorListenerCount,
      kSessionMaxInvalidFrames,
      kSessionMaxRejectedStreams,
      kSessionUint8FieldCount,
      kSessionHasRemoteSettingsListeners,
      kSessionRemoteSettingsIsUpToDate,
      kSessionHasPingListeners,
      kSessionHasAltsvcListeners,
    } = binding;

    const {
      NGHTTP2_CANCEL,
      NGHTTP2_REFUSED_STREAM,
      NGHTTP2_DEFAULT_WEIGHT,
      NGHTTP2_FLAG_END_STREAM,
      NGHTTP2_HCAT_PUSH_RESPONSE,
      NGHTTP2_HCAT_RESPONSE,
      NGHTTP2_INTERNAL_ERROR,
      NGHTTP2_NO_ERROR,
      NGHTTP2_SESSION_CLIENT,
      NGHTTP2_SESSION_SERVER,
      NGHTTP2_ERR_STREAM_ID_NOT_AVAILABLE,
      NGHTTP2_ERR_INVALID_ARGUMENT,
      NGHTTP2_ERR_STREAM_CLOSED,
      NGHTTP2_ERR_NOMEM,

      HTTP2_HEADER_AUTHORITY,
      HTTP2_HEADER_DATE,
      HTTP2_HEADER_METHOD,
      HTTP2_HEADER_PATH,
      HTTP2_HEADER_SCHEME,
      HTTP2_HEADER_STATUS,
      HTTP2_HEADER_CONTENT_LENGTH,

      NGHTTP2_SETTINGS_HEADER_TABLE_SIZE,
      NGHTTP2_SETTINGS_ENABLE_PUSH,
      NGHTTP2_SETTINGS_MAX_CONCURRENT_STREAMS,
      NGHTTP2_SETTINGS_INITIAL_WINDOW_SIZE,
      NGHTTP2_SETTINGS_MAX_FRAME_SIZE,
      NGHTTP2_SETTINGS_MAX_HEADER_LIST_SIZE,
      NGHTTP2_SETTINGS_ENABLE_CONNECT_PROTOCOL,

      HTTP2_METHOD_GET,
      HTTP2_METHOD_HEAD,

      HTTP_STATUS_CONTINUE,
      HTTP_STATUS_RESET_CONTENT,
      HTTP_STATUS_OK,
      HTTP_STATUS_NO_CONTENT,
      HTTP_STATUS_NOT_MODIFIED,
      HTTP_STATUS_SWITCHING_PROTOCOLS,
      HTTP_STATUS_MISDIRECTED_REQUEST,

      STREAM_OPTION_EMPTY_PAYLOAD,
      STREAM_OPTION_GET_TRAILERS,
    } = constants;

    const STREAM_FLAGS_PENDING = 0x0;
    const STREAM_FLAGS_READY = 0x1;
    const STREAM_FLAGS_CLOSED = 0x2;
    const STREAM_FLAGS_HEADERS_SENT = 0x4;
    const STREAM_FLAGS_HEAD_REQUEST = 0x8;
    const STREAM_FLAGS_ABORTED = 0x10;
    const STREAM_FLAGS_HAS_TRAILERS = 0x20;

    const SESSION_FLAGS_PENDING = 0x0;
    const SESSION_FLAGS_READY = 0x1;
    const SESSION_FLAGS_CLOSED = 0x2;
    const SESSION_FLAGS_DESTROYED = 0x4;

    function emit(self, ...args) {
      ReflectApply(self.emit, self, args);
    }

    function onSessionHeaders(handle, id, cat, flags, headers, sensitiveHeaders) {
      const session = this[kOwner];

      if (session.destroyed) {
        handle.rstStream(NGHTTP2_REFUSED_STREAM);
        handle.destroy();
        return;
      }

      const type = session[kType];
      session[kUpdateTimer]();
      debugStream(id, type, 'headers received');
      const streams = session[kState].streams;

      const endOfStream = !!(flags & NGHTTP2_FLAG_END_STREAM);
      let stream = streams.get(id);

      const obj = toHeaderObject(headers, sensitiveHeaders);

      if (stream === undefined) {
        if (session.closed) {

          handle.rstStream(NGHTTP2_REFUSED_STREAM);
          handle.destroy();
          return;
        }

        if (type === NGHTTP2_SESSION_SERVER) {

          stream = new ServerHttp2Stream(session, handle, id, {}, obj);
          if (onServerStreamCreatedChannel.hasSubscribers) {
            onServerStreamCreatedChannel.publish({
              stream,
              headers: obj,
            });
          }
          if (onServerStreamStartChannel.hasSubscribers) {
            onServerStreamStartChannel.publish({
              stream,
              headers: obj,
            });
          }
          if (endOfStream) {
            stream.push(null);
          }
          if (obj[HTTP2_HEADER_METHOD] === HTTP2_METHOD_HEAD) {

            stream.end();
            stream[kState].flags |= STREAM_FLAGS_HEAD_REQUEST;
          }
        } else {

          stream = new ClientHttp2Stream(session, handle, id, {});
          if (onClientStreamCreatedChannel.hasSubscribers) {
            onClientStreamCreatedChannel.publish({
              stream,
              headers: obj,
            });
          }
          if (onClientStreamStartChannel.hasSubscribers) {
            onClientStreamStartChannel.publish({
              stream,
              headers: obj,
            });
          }
          if (endOfStream) {
            stream.push(null);
          }
          stream.end();
        }
        if (endOfStream)
          stream[kState].endAfterHeaders = true;
        process.nextTick(emit, session, 'stream', stream, obj, flags, headers);
      } else {
        let event;
        const status = obj[HTTP2_HEADER_STATUS];
        if (cat === NGHTTP2_HCAT_RESPONSE) {
          if (!endOfStream &&
              status !== undefined &&
              status >= 100 &&
              status < 200) {
            event = 'headers';
          } else {
            event = 'response';
          }
        } else if (cat === NGHTTP2_HCAT_PUSH_RESPONSE) {
          event = 'push';
        } else if (status !== undefined && status >= 200) {
          event = 'response';
        } else {
          event = endOfStream ? 'trailers' : 'headers';
        }
        const session = stream.session;
        if (status === HTTP_STATUS_MISDIRECTED_REQUEST) {
          const originSet = session[kState].originSet = initOriginSet(session);
          originSet.delete(stream[kOrigin]);
        }
        debugStream(id, type, "emitting stream '%s' event", event);
        const reqAsync = stream[kRequestAsyncResource];
        if (reqAsync)
          reqAsync.runInAsyncScope(process.nextTick, null, emit, stream, event, obj, flags, headers);
        else
          process.nextTick(emit, stream, event, obj, flags, headers);
        if ((event === 'response' ||
             event === 'push') &&
            onClientStreamFinishChannel.hasSubscribers) {
          onClientStreamFinishChannel.publish({
            stream,
            headers: obj,
            flags: flags,
          });
        }
      }
      if (endOfStream) {
        const reqAsync = stream[kRequestAsyncResource];
        if (reqAsync)
          reqAsync.runInAsyncScope(() => stream.push(null));
        else
          stream.push(null);
      }
    }

    function tryClose(fd) {

      fs.close(fd, assert.ifError);
    }

    function onStreamTrailers() {
      const stream = this[kOwner];
      stream[kState].trailersReady = true;
      if (stream.destroyed || stream.closed)
        return;
      if (!stream.emit('wantTrailers')) {

        stream.sendTrailers({});
      }
    }

    function submitRstStream(code) {
      if (this[kHandle] !== undefined) {
        this[kHandle].rstStream(code);
      }
    }

    function sessionListenerAdded(name) {
      switch (name) {
        case 'ping':
          this[kNativeFields][kBitfield] |= 1 << kSessionHasPingListeners;
          break;
        case 'altsvc':
          this[kNativeFields][kBitfield] |= 1 << kSessionHasAltsvcListeners;
          break;
        case 'remoteSettings':
          this[kNativeFields][kBitfield] |= 1 << kSessionHasRemoteSettingsListeners;
          break;
        case 'priority':
          this[kNativeFields][kSessionPriorityListenerCount]++;
          break;
        case 'frameError':
          this[kNativeFields][kSessionFrameErrorListenerCount]++;
          break;
      }
    }

    function sessionListenerRemoved(name) {
      switch (name) {
        case 'ping':
          if (this.listenerCount(name) > 0) return;
          this[kNativeFields][kBitfield] &= ~(1 << kSessionHasPingListeners);
          break;
        case 'altsvc':
          if (this.listenerCount(name) > 0) return;
          this[kNativeFields][kBitfield] &= ~(1 << kSessionHasAltsvcListeners);
          break;
        case 'remoteSettings':
          if (this.listenerCount(name) > 0) return;
          this[kNativeFields][kBitfield] &=
              ~(1 << kSessionHasRemoteSettingsListeners);
          break;
        case 'priority':
          this[kNativeFields][kSessionPriorityListenerCount]--;
          break;
        case 'frameError':
          this[kNativeFields][kSessionFrameErrorListenerCount]--;
          break;
      }
    }

    function streamListenerAdded(name) {
      const session = this[kSession];
      if (!session) return;
      switch (name) {
        case 'priority':
          session[kNativeFields][kSessionPriorityListenerCount]++;
          break;
        case 'frameError':
          session[kNativeFields][kSessionFrameErrorListenerCount]++;
          break;
      }
    }

    function streamListenerRemoved(name) {
      const session = this[kSession];
      if (!session) return;
      switch (name) {
        case 'priority':
          session[kNativeFields][kSessionPriorityListenerCount]--;
          break;
        case 'frameError':
          session[kNativeFields][kSessionFrameErrorListenerCount]--;
          break;
      }
    }

    function onPing(payload) {
      const session = this[kOwner];
      if (session.destroyed)
        return;
      session[kUpdateTimer]();
      debugSessionObj(session, 'new ping received');
      session.emit('ping', payload);
    }

    function onStreamClose(code, peerReset) {
      const stream = this[kOwner];
      if (!stream || stream.destroyed)
        return false;

      debugStreamObj(
        stream, 'closed with code %d, closed %s, readable %s',
        code, stream.closed, stream.readable,
      );

      if (!stream.closed)
        closeStream(stream, code, kNoRstStream);

      stream[kState].fd = -1;

      if (!stream.readable || code !== NGHTTP2_NO_ERROR) {

        stream.destroy();
      } else {

        stream.on('end', peerReset ? stream.destroy : stream[kMaybeDestroy]);

        stream.push(null);

        if (stream[kSession][kType] === NGHTTP2_SESSION_SERVER &&
            !stream[kState].didRead &&
            stream.readableFlowing === null)
          stream.resume();
        else
          stream.read(0);
      }
      return true;
    }

    function onSettings() {
      const session = this[kOwner];
      if (session.destroyed)
        return;
      session[kUpdateTimer]();
      debugSessionObj(session, 'new settings received');
      session[kRemoteSettings] = undefined;
      session.emit('remoteSettings', session.remoteSettings);
    }

    function onPriority(id, parent, weight, exclusive) {
      const session = this[kOwner];
      if (session.destroyed)
        return;
      debugStream(id, session[kType],
                  'priority [parent: %d, weight: %d, exclusive: %s]',
                  parent, weight, exclusive);
      const emitter = session[kState].streams.get(id) || session;
      if (!emitter.destroyed) {
        emitter[kUpdateTimer]();
        emitter.emit('priority', id, parent, weight, exclusive);
      }
    }

    function onFrameError(id, type, code) {
      const session = this[kOwner];
      if (session.destroyed)
        return;
      debugSessionObj(session, 'error sending frame type %d on stream %d, code: %d',
                      type, id, code);

      const stream = session[kState].streams.get(id);
      const emitter = stream || session;
      emitter[kUpdateTimer]();
      emitter.emit('frameError', type, code, id);

      setImmediate(() => {
        stream?.close(code);
        session.close();
      });
    }

    function onAltSvc(stream, origin, alt) {
      const session = this[kOwner];
      if (session.destroyed)
        return;
      debugSessionObj(session, 'altsvc received: stream: %d, origin: %s, alt: %s',
                      stream, origin, alt);
      session[kUpdateTimer]();
      session.emit('altsvc', alt, origin, stream);
    }

    function initOriginSet(session) {
      let originSet = session[kState].originSet;
      if (originSet === undefined) {
        const socket = session[kSocket];
        session[kState].originSet = originSet = new SafeSet();
        let hostName = socket.servername;
        if (hostName === null || hostName === false) {
          if (socket.remoteFamily === 'IPv6') {
            hostName = `[${socket.remoteAddress}]`;
          } else {
            hostName = socket.remoteAddress;
          }
        }
        let originString = `https://${hostName}`;
        if (socket.remotePort != null)
          originString += `:${socket.remotePort}`;

        originSet.add(getURLOrigin(originString));
      }
      return originSet;
    }

    function onOrigin(origins) {
      const session = this[kOwner];
      if (session.destroyed)
        return;
      debugSessionObj(session, 'origin received: %j', origins);
      session[kUpdateTimer]();
      if (!session.encrypted || session.destroyed)
        return undefined;
      const originSet = initOriginSet(session);
      for (let n = 0; n < origins.length; n++) {
        if (originSet.size >= session[kMaxOriginSetSize]) {
          session.destroy(new ERR_HTTP2_TOO_MANY_ORIGINS(session[kMaxOriginSetSize]));
          return;
        }
        originSet.add(origins[n]);
      }
      session.emit('origin', origins);
    }

    function onGoawayData(code, lastStreamID, buf) {
      const session = this[kOwner];
      if (session.destroyed)
        return;
      debugSessionObj(session, 'goaway %d received [last stream id: %d]',
                      code, lastStreamID);

      const state = session[kState];
      state.goawayCode = code;
      state.goawayLastStreamID = lastStreamID;

      session.emit('goaway', code, lastStreamID, buf);
      if (code === NGHTTP2_NO_ERROR) {

        session.close();
      } else {

        session.destroy(new ERR_HTTP2_SESSION_ERROR(code), NGHTTP2_NO_ERROR);
      }
    }

    const deprecateWeight = deprecateProperty('weight',
                                              'Priority signaling has been deprecated as of RFC 9113.',
                                              'DEP0194');

    function requestOnConnect(headersList, options) {
      const session = this[kSession];

      if (session === undefined || session.destroyed)
        return;

      if (session.closed) {
        const err = new ERR_HTTP2_GOAWAY_SESSION();
        this.destroy(err);
        return;
      }

      debugSessionObj(session, 'connected, initializing request');

      let streamOptions = 0;
      if (options.endStream)
        streamOptions |= STREAM_OPTION_EMPTY_PAYLOAD;

      if (options.waitForTrailers)
        streamOptions |= STREAM_OPTION_GET_TRAILERS;

      deprecateWeight(options);

      const ret = session[kHandle].request(headersList,
                                           streamOptions,
                                           options.parent | 0,
                                           NGHTTP2_DEFAULT_WEIGHT,
                                           !!options.exclusive);

      if (typeof ret === 'number') {
        let err;
        switch (ret) {
          case NGHTTP2_ERR_STREAM_ID_NOT_AVAILABLE:
            err = new ERR_HTTP2_OUT_OF_STREAMS();
            this.destroy(err);
            break;
          case NGHTTP2_ERR_INVALID_ARGUMENT:
            err = new ERR_HTTP2_STREAM_SELF_DEPENDENCY();
            this.destroy(err);
            break;
          default:
            session.destroy(new NghttpError(ret));
        }
        return;
      }
      this[kInit](ret.id(), ret);
      if (onClientStreamStartChannel.hasSubscribers) {
        onClientStreamStartChannel.publish({
          stream: this,
          headers: this.sentHeaders,
        });
      }
    }

    function requestOnError(error) {
      this.destroy(error);
    }

    const setAndValidatePriorityOptions = hideStackFrames((options) => {
      deprecateWeight(options);

      if (options.parent === undefined) {
        options.parent = 0;
      } else {
        validateNumber.withoutStackTrace(options.parent, 'options.parent', 0);
      }

      if (options.exclusive === undefined) {
        options.exclusive = false;
      } else {
        validateBoolean.withoutStackTrace(options.exclusive, 'options.exclusive');
      }

      if (options.silent === undefined) {
        options.silent = false;
      } else {
        validateBoolean.withoutStackTrace(options.silent, 'options.silent');
      }
    });

    function onSessionInternalError(integerCode, customErrorCode) {
      if (this[kOwner] !== undefined)
        this[kOwner].destroy(new NghttpError(integerCode, customErrorCode));
    }

    function settingsCallback(cb, ack, duration) {
      this[kState].pendingAck--;
      this[kLocalSettings] = undefined;
      if (ack) {
        debugSessionObj(this, 'settings received');
        const settings = this.localSettings;
        if (typeof cb === 'function')
          cb(null, settings, duration);
        this.emit('localSettings', settings);
      } else {
        debugSessionObj(this, 'settings canceled');
        if (typeof cb === 'function')
          cb(new ERR_HTTP2_SETTINGS_CANCEL());
      }
    }

    function submitSettings(settings, callback) {
      if (this.destroyed)
        return;
      debugSessionObj(this, 'submitting settings');
      this[kUpdateTimer]();
      updateSettingsBuffer(settings);
      if (!this[kHandle].settings(settingsCallback.bind(this, callback))) {
        this.destroy(new ERR_HTTP2_MAX_PENDING_SETTINGS_ACK());
      }
    }

    function submitGoaway(code, lastStreamID, opaqueData) {
      if (this.destroyed)
        return;
      debugSessionObj(this, 'submitting goaway');
      this[kUpdateTimer]();
      this[kHandle].goaway(code, lastStreamID, opaqueData);
    }

    const proxySocketHandler = {
      get(session, prop) {
        switch (prop) {
          case 'setTimeout':
          case 'ref':
          case 'unref':
          case 'destroy':
            return session[prop].bind(session);
          case 'emit':
          case 'end':
          case 'pause':
          case 'read':
          case 'resume':
          case 'write':
          case 'setEncoding':
          case 'setKeepAlive':
          case 'setNoDelay':
            throw new ERR_HTTP2_NO_SOCKET_MANIPULATION();
          default: {
            const socket = session[kSocket];
            if (socket === undefined)
              throw new ERR_HTTP2_SOCKET_UNBOUND();
            const value = socket[prop];
            return typeof value === 'function' ?
              value.bind(socket) :
              value;
          }
        }
      },
      getPrototypeOf(session) {
        const socket = session[kSocket];
        if (socket === undefined)
          throw new ERR_HTTP2_SOCKET_UNBOUND();
        return ReflectGetPrototypeOf(socket);
      },
      set(session, prop, value) {
        switch (prop) {
          case 'setTimeout':
          case 'ref':
          case 'unref':
          case 'destroy':
            session[prop] = value;
            return true;
          case 'emit':
          case 'end':
          case 'pause':
          case 'read':
          case 'resume':
          case 'write':
          case 'setEncoding':
          case 'setKeepAlive':
          case 'setNoDelay':
            throw new ERR_HTTP2_NO_SOCKET_MANIPULATION();
          default: {
            const socket = session[kSocket];
            if (socket === undefined)
              throw new ERR_HTTP2_SOCKET_UNBOUND();
            socket[prop] = value;
            return true;
          }
        }
      },
    };

    function pingCallback(cb) {
      return function pingCallback(ack, duration, payload) {
        if (ack) {
          cb(null, duration, payload);
        } else {
          cb(new ERR_HTTP2_PING_CANCEL());
        }
      };
    }

    const validateSettings = hideStackFrames((settings) => {
      if (settings === undefined) return;
      assertIsObject.withoutStackTrace(settings.customSettings, 'customSettings', 'Number');
      if (settings.customSettings) {
        const entries = ObjectEntries(settings.customSettings);
        if (entries.length > MAX_ADDITIONAL_SETTINGS)
          throw new ERR_HTTP2_TOO_MANY_CUSTOM_SETTINGS();
        for (const { 0: key, 1: value } of entries) {
          assertWithinRange.withoutStackTrace('customSettings:id', Number(key), 0, 0xffff);
          assertWithinRange.withoutStackTrace('customSettings:value', Number(value), 0, kMaxInt);
        }
      }

      assertWithinRange.withoutStackTrace('headerTableSize',
                                          settings.headerTableSize,
                                          0, kMaxInt);
      assertWithinRange.withoutStackTrace('initialWindowSize',
                                          settings.initialWindowSize,
                                          0, kMaxInitialWindowSize);
      assertWithinRange.withoutStackTrace('maxFrameSize',
                                          settings.maxFrameSize,
                                          16384, kMaxFrameSize);
      assertWithinRange.withoutStackTrace('maxConcurrentStreams',
                                          settings.maxConcurrentStreams,
                                          0, kMaxStreams);
      assertWithinRange.withoutStackTrace('maxHeaderListSize',
                                          settings.maxHeaderListSize,
                                          0, kMaxInt);
      assertWithinRange.withoutStackTrace('maxHeaderSize',
                                          settings.maxHeaderSize,
                                          0, kMaxInt);
      if (settings.enablePush !== undefined &&
          typeof settings.enablePush !== 'boolean') {
        throw new ERR_HTTP2_INVALID_SETTING_VALUE.HideStackFramesError('enablePush',
                                                                       settings.enablePush);
      }
      if (settings.enableConnectProtocol !== undefined &&
          typeof settings.enableConnectProtocol !== 'boolean') {
        throw new ERR_HTTP2_INVALID_SETTING_VALUE.HideStackFramesError('enableConnectProtocol',
                                                                       settings.enableConnectProtocol);
      }
    });

    function trackAssignmentsTypedArray(typedArray) {
      const typedArrayLength = typedArray.length;
      const modifiedEntries = new Uint8Array(typedArrayLength);

      function copyAssigned(target) {
        for (let i = 0; i < typedArrayLength; i++) {
          if (modifiedEntries[i]) {
            target[i] = typedArray[i];
          }
        }
      }

      return new Proxy(typedArray, {
        __proto__: null,
        get(obj, prop, receiver) {
          if (prop === 'copyAssigned') {
            return copyAssigned;
          }
          return ReflectGet(obj, prop, receiver);
        },
        set(obj, prop, value) {
          if (`${+prop}` === prop) {
            modifiedEntries[prop] = 1;
          }
          return ReflectSet(obj, prop, value);
        },
      });
    }

    function setupHandle(socket, type, options) {

      if (this.destroyed) {
        process.nextTick(emit, this, 'connect', this, socket);
        return;
      }

      assert(socket._handle !== undefined,
             'Internal HTTP/2 Failure. The socket is not connected. Please ' +
             'report this as a bug in Node.js');

      debugSession(type, 'setting up session handle');
      this[kState].flags |= SESSION_FLAGS_READY;

      updateOptionsBuffer(options);
      if (options.remoteCustomSettings) {
        remoteCustomSettingsToBuffer(options.remoteCustomSettings);
      }
      const handle = new binding.Http2Session(type);
      handle[kOwner] = this;

      handle.consume(socket._handle);
      handle.ongracefulclosecomplete = this[kMaybeDestroy].bind(this, null);

      this[kHandle] = handle;
      if (this[kNativeFields]) {

        this[kNativeFields].copyAssigned(handle.fields);
      }

      this[kNativeFields] = handle.fields;

      if (socket.encrypted) {
        this[kAlpnProtocol] = socket.alpnProtocol;
        this[kEncrypted] = true;
      } else {

        this[kAlpnProtocol] = 'h2c';
        this[kEncrypted] = false;
      }

      if (isUint32(options.maxSessionInvalidFrames)) {
        const uint32 = new Uint32Array(
          this[kNativeFields].buffer, kSessionMaxInvalidFrames, 1);
        uint32[0] = options.maxSessionInvalidFrames;
      }

      if (isUint32(options.maxSessionRejectedStreams)) {
        const uint32 = new Uint32Array(
          this[kNativeFields].buffer, kSessionMaxRejectedStreams, 1);
        uint32[0] = options.maxSessionRejectedStreams;
      }

      const settings = typeof options.settings === 'object' ?
        options.settings : {};

      this.settings(settings);

      if (type === NGHTTP2_SESSION_SERVER &&
          ArrayIsArray(options.origins)) {
        ReflectApply(this.origin, this, options.origins);
      }

      process.nextTick(emit, this, 'connect', this, socket);
    }

    function emitClose(self, error) {
      if (error)
        self.emit('error', error);
      self.emit('close');
    }

    function cleanupSession(session) {
      const socket = session[kSocket];
      const handle = session[kHandle];
      const server = session[kServer];
      session[kProxySocket] = undefined;
      session[kSocket] = undefined;
      session[kHandle] = undefined;
      if (server) {
        server[kSessions].delete(session);
      }
      session[kNativeFields] = trackAssignmentsTypedArray(
        new Uint8Array(kSessionUint8FieldCount));
      if (handle)
        handle.ondone = null;
      if (socket) {
        socket[kBoundSession] = undefined;
        socket[kServer] = undefined;
      }
    }

    function finishSessionClose(session, error) {
      debugSessionObj(session, 'finishSessionClose');

      const socket = session[kSocket];
      cleanupSession(session);

      if (socket && !socket.destroyed) {
        socket.on('close', () => {
          emitClose(session, error);
        });
        if (session.closed) {

          socket.resume();
        }

        socket.end((err) => {
          debugSessionObj(session, 'finishSessionClose socket end', err, error);

          if (!session.closed) {
            setImmediate(() => {
              socket.destroy(error);
            });
          }
        });
      } else {
        process.nextTick(emitClose, session, error);
      }
    }

    function closeSession(session, code, error) {
      debugSessionObj(session, 'start closing/destroying', error);

      const state = session[kState];
      state.flags |= SESSION_FLAGS_DESTROYED;
      state.destroyCode = code;

      session.setTimeout(0);
      session.removeAllListeners('timeout');

      const socket = session[kSocket];
      const handle = session[kHandle];

      if (state.pendingStreams.size > 0 || state.streams.size > 0) {
        const cancel = new ERR_HTTP2_STREAM_CANCEL(error);
        state.pendingStreams.forEach((stream) => stream.destroy(cancel));
        state.streams.forEach((stream) => stream.destroy(error));
      }

      if (handle !== undefined) {
        handle.ondone = finishSessionClose.bind(null, session, error);
        handle.destroy(code, socket.destroyed);
      } else {
        finishSessionClose(session, error);
      }
    }

    class Http2Session extends EventEmitter {
      constructor(type, options, socket) {
        super();

        if (socket[kBoundSession] !== undefined)
          throw new ERR_HTTP2_SOCKET_BOUND();

        socket[kBoundSession] = this;

        if (!socket._handle || !socket._handle.isStreamBase) {
          socket = new JSStreamSocket(socket);
        }
        socket.on('error', socketOnError);
        socket.on('close', socketOnClose);

        this[kState] = {
          destroyCode: NGHTTP2_NO_ERROR,
          flags: SESSION_FLAGS_PENDING,
          goawayCode: null,
          goawayLastStreamID: null,
          streams: new SafeMap(),
          pendingStreams: new SafeSet(),
          pendingAck: 0,
          shutdownWritableCalled: false,
          writeQueueSize: 0,
          originSet: undefined,
        };

        this[kEncrypted] = undefined;
        this[kAlpnProtocol] = undefined;
        this[kType] = type;
        this[kProxySocket] = null;
        this[kSocket] = socket;
        this[kTimeout] = null;
        this[kHandle] = undefined;
        this[kStrictSingleValueFields] =
          options.strictSingleValueFields;

        if (typeof socket.setNoDelay === 'function')
          socket.setNoDelay();

        if (typeof socket.disableRenegotiation === 'function')
          socket.disableRenegotiation();

        const setupFn = setupHandle.bind(this, socket, type, options);
        if (socket.connecting || socket.secureConnecting) {
          const connectEvent =
            socket instanceof tls.TLSSocket ? 'secureConnect' : 'connect';
          socket.once(connectEvent, () => {
            try {
              setupFn();
            } catch (error) {
              socket.destroy(error);
            }
          });
        } else {
          setupFn();
        }

        this[kNativeFields] ||= trackAssignmentsTypedArray(new Uint8Array(kSessionUint8FieldCount));
        this.on('newListener', sessionListenerAdded);
        this.on('removeListener', sessionListenerRemoved);

        process.nextTick(() => {

          if (socket.readableLength) {
            let buf;
            while ((buf = socket.read()) !== null) {
              debugSession(type, `${buf.length} bytes already in buffer`);
              this[kHandle].receive(buf);
            }
          }
        });

        debugSession(type, 'created');
      }

      get encrypted() {
        return this[kEncrypted];
      }

      get alpnProtocol() {
        return this[kAlpnProtocol];
      }

      get originSet() {
        if (!this.encrypted || this.destroyed)
          return undefined;
        return ArrayFrom(initOriginSet(this));
      }

      get connecting() {
        return (this[kState].flags & SESSION_FLAGS_READY) === 0;
      }

      get closed() {
        return !!(this[kState].flags & SESSION_FLAGS_CLOSED);
      }

      get destroyed() {
        return !!(this[kState].flags & SESSION_FLAGS_DESTROYED);
      }

      [kUpdateTimer]() {
        if (this.destroyed)
          return;
        if (this[kTimeout]) this[kTimeout].refresh();
      }

      setNextStreamID(id) {
        if (this.destroyed)
          throw new ERR_HTTP2_INVALID_SESSION();

        validateNumber(id, 'id');
        if (id <= 0 || id > kMaxStreams)
          throw new ERR_OUT_OF_RANGE('id', `> 0 and <= ${kMaxStreams}`, id);
        this[kHandle].setNextStreamID(id);
      }

      setLocalWindowSize(windowSize) {
        if (this.destroyed)
          throw new ERR_HTTP2_INVALID_SESSION();

        validateInt32(windowSize, 'windowSize', 0);
        const ret = this[kHandle].setLocalWindowSize(windowSize);

        if (ret === NGHTTP2_ERR_NOMEM) {
          this.destroy(new ERR_HTTP2_NO_MEM());
        }
      }

      ping(payload, callback) {
        if (this.destroyed)
          throw new ERR_HTTP2_INVALID_SESSION();

        if (typeof payload === 'function') {
          callback = payload;
          payload = undefined;
        }
        if (payload) {
          validateBuffer(payload, 'payload');
          if (payload.byteLength !== 8) {
            throw new ERR_HTTP2_PING_LENGTH();
          }
        }
        validateFunction(callback, 'callback');

        const cb = pingCallback(callback);
        if (this.connecting || this.closed) {
          process.nextTick(cb, false, 0.0, payload);
          return;
        }

        return this[kHandle].ping(payload, cb);
      }

      [kInspect](depth, opts) {
        if (typeof depth === 'number' && depth < 0)
          return this;

        const obj = {
          type: this[kType],
          closed: this.closed,
          destroyed: this.destroyed,
          state: this.state,
          localSettings: this.localSettings,
          remoteSettings: this.remoteSettings,
        };
        return `Http2Session ${format(obj)}`;
      }

      get socket() {
        const proxySocket = this[kProxySocket];
        if (proxySocket === null)
          return this[kProxySocket] = new Proxy(this, proxySocketHandler);
        return proxySocket;
      }

      get type() {
        return this[kType];
      }

      get goawayCode() {
        return this[kState].goawayCode || NGHTTP2_NO_ERROR;
      }

      get goawayLastStreamID() {
        return this[kState].goawayLastStreamID || 0;
      }

      get pendingSettingsAck() {
        return this[kState].pendingAck > 0;
      }

      get state() {
        return this.connecting || this.destroyed ?
          {} : getSessionState(this[kHandle]);
      }

      get localSettings() {
        const settings = this[kLocalSettings];
        if (settings !== undefined)
          return settings;

        if (this.destroyed || this.connecting)
          return {};

        return this[kLocalSettings] = getSettings(this[kHandle], false);
      }

      get remoteSettings() {
        if (this[kNativeFields][kBitfield] &
            (1 << kSessionRemoteSettingsIsUpToDate)) {
          const settings = this[kRemoteSettings];
          if (settings !== undefined) {
            return settings;
          }
        }

        if (this.destroyed || this.connecting)
          return {};

        this[kNativeFields][kBitfield] |= (1 << kSessionRemoteSettingsIsUpToDate);
        return this[kRemoteSettings] = getSettings(this[kHandle], true);
      }

      settings(settings, callback) {
        if (this.destroyed)
          throw new ERR_HTTP2_INVALID_SESSION();
        assertIsObject(settings, 'settings');
        validateSettings(settings);

        if (callback) {
          validateFunction(callback, 'callback');
        }
        debugSessionObj(this, 'sending settings');

        this[kState].pendingAck++;

        const settingsFn = submitSettings.bind(this, { ...settings }, callback);
        if (this.connecting) {
          this.once('connect', settingsFn);
          return;
        }
        settingsFn();
      }

      goaway(code = NGHTTP2_NO_ERROR, lastStreamID = 0, opaqueData) {
        if (this.destroyed)
          throw new ERR_HTTP2_INVALID_SESSION();

        if (opaqueData !== undefined) {
          validateBuffer(opaqueData, 'opaqueData');
        }
        validateNumber(code, 'code');
        validateNumber(lastStreamID, 'lastStreamID');

        const goawayFn = submitGoaway.bind(this, code, lastStreamID, opaqueData);
        if (this.connecting) {
          this.once('connect', goawayFn);
          return;
        }
        goawayFn();
      }

      destroy(error = NGHTTP2_NO_ERROR, code) {
        if (this.destroyed)
          return;

        debugSessionObj(this, 'destroying');

        if (typeof error === 'number') {
          code = error;
          error =
            code !== NGHTTP2_NO_ERROR ?
              new ERR_HTTP2_SESSION_ERROR(code) : undefined;
        }
        if (code === undefined && error != null)
          code = NGHTTP2_INTERNAL_ERROR;

        closeSession(this, code, error);
      }

      close(callback) {
        if (this.closed || this.destroyed)
          return;
        debugSessionObj(this, 'marking session closed');
        this[kState].flags |= SESSION_FLAGS_CLOSED;
        if (typeof callback === 'function')
          this.once('close', callback);
        this.goaway();
        const handle = this[kHandle];
        if (handle) {
          handle.setGracefulClose();
        }
        this[kMaybeDestroy]();
      }

      [EventEmitter.captureRejectionSymbol](err, event, ...args) {
        switch (event) {
          case 'stream': {
            const stream = args[0];
            stream.destroy(err);
            break;
          }
          default:
            this.destroy(err);
        }
      }

      [kMaybeDestroy](error) {
        if (error == null) {
          const handle = this[kHandle];
          const hasPendingData = !!handle && handle.hasPendingData();
          const state = this[kState];

          if (!this.closed ||
              state.streams.size > 0 ||
              state.pendingStreams.size > 0 || hasPendingData) {
            return;
          }
        }
        this.destroy(error);
      }

      _onTimeout() {
        callTimeout(this, this);
      }

      ref() {
        if (this[kSocket]) {
          this[kSocket].ref();
        }
      }

      unref() {
        if (this[kSocket]) {
          this[kSocket].unref();
        }
      }
    }

    class ServerHttp2Session extends Http2Session {
      constructor(options, socket, server) {
        super(NGHTTP2_SESSION_SERVER, options, socket);
        this[kServer] = server;
        if (server) {
          server[kSessions].add(this);
        }

        this[kNativeFields][kSessionPriorityListenerCount] =
          server ? server.listenerCount('priority') : 0;
      }

      get server() {
        return this[kServer];
      }

      altsvc(alt, originOrStream) {
        if (this.destroyed)
          throw new ERR_HTTP2_INVALID_SESSION();

        let stream = 0;
        let origin;

        if (typeof originOrStream === 'string') {
          origin = getURLOrigin(originOrStream);
          if (origin === 'null')
            throw new ERR_HTTP2_ALTSVC_INVALID_ORIGIN();
        } else if (typeof originOrStream === 'number') {
          if (originOrStream >>> 0 !== originOrStream || originOrStream === 0) {
            throw new ERR_OUT_OF_RANGE('originOrStream',
                                       `> 0 && < ${2 ** 32}`, originOrStream);
          }
          stream = originOrStream;
        } else if (originOrStream !== undefined) {

          if (originOrStream !== null && typeof originOrStream === 'object')
            origin = originOrStream.origin;

          if (typeof origin !== 'string') {
            throw new ERR_INVALID_ARG_TYPE('originOrStream',
                                           ['string', 'number', 'URL', 'object'],
                                           originOrStream);
          } else if (origin === 'null' || origin.length === 0) {
            throw new ERR_HTTP2_ALTSVC_INVALID_ORIGIN();
          }
        }

        validateString(alt, 'alt');
        if (!kQuotedString.test(alt))
          throw new ERR_INVALID_CHAR('alt');

        if ((alt.length + (origin !== undefined ? origin.length : 0)) > kMaxALTSVC)
          throw new ERR_HTTP2_ALTSVC_LENGTH();

        this[kHandle].altsvc(stream, origin || '', alt);
      }

      origin(...origins) {
        if (this.destroyed)
          throw new ERR_HTTP2_INVALID_SESSION();

        if (origins.length === 0)
          return;

        let arr = '';
        let len = 0;
        const count = origins.length;
        for (let i = 0; i < count; i++) {
          let origin = origins[i];
          if (typeof origin === 'string') {
            origin = getURLOrigin(origin);
          } else if (origin != null && typeof origin === 'object') {
            origin = origin.origin;
          }
          validateString(origin, 'origin');
          if (origin === 'null')
            throw new ERR_HTTP2_INVALID_ORIGIN();

          arr += `${origin}\0`;
          len += origin.length;
        }

        if (len > kMaxALTSVC)
          throw new ERR_HTTP2_ORIGIN_LENGTH();

        this[kHandle].origin(arr, count);
      }

    }

    class ClientHttp2Session extends Http2Session {
      constructor(options, socket) {
        super(NGHTTP2_SESSION_CLIENT, options, socket);
        this[kPendingRequestCalls] = null;
      }

      request(headersParam, options) {
        debugSessionObj(this, 'initiating request');

        let requestError;
        if (this.destroyed) {
          requestError = new ERR_HTTP2_INVALID_SESSION();
        } else if (this.closed) {
          requestError = new ERR_HTTP2_GOAWAY_SESSION();
        }

        this[kUpdateTimer]();

        let headersList;
        let headersObject;
        let rawHeaders;
        let scheme;
        let authority;
        let method;

        if (ArrayIsArray(headersParam)) {
          ({
            rawHeaders,
            headersList,
            scheme,
            authority,
            method,
          } = prepareRequestHeadersArray(headersParam, this));
        } else if (!!headersParam && typeof headersParam === 'object') {
          ({
            headersObject,
            headersList,
            scheme,
            authority,
            method,
          } = prepareRequestHeadersObject(headersParam, this));
        } else if (headersParam === undefined) {
          ({
            headersObject,
            headersList,
            scheme,
            authority,
            method,
          } = prepareRequestHeadersObject({}, this));
        } else {
          throw new ERR_INVALID_ARG_TYPE.HideStackFramesError(
            'headers',
            ['Object', 'Array'],
            headersParam,
          );
        }

        assertIsObject(options, 'options');
        options = { ...options };

        setAndValidatePriorityOptions(options);

        if (options.endStream === undefined) {

          options.endStream = isPayloadMeaningless(method);
        } else {
          validateBoolean(options.endStream, 'options.endStream');
        }

        const stream = new ClientHttp2Stream(this, undefined, undefined, {});
        stream[kSentHeaders] = headersObject;
        stream[kRawHeaders] = rawHeaders;
        stream[kOrigin] = `${scheme}://${authority}`;
        const reqAsync = new AsyncResource('PendingRequest');
        stream[kRequestAsyncResource] = reqAsync;

        if (options.endStream)
          stream.end();

        if (options.waitForTrailers)
          stream[kState].flags |= STREAM_FLAGS_HAS_TRAILERS;

        const { signal } = options;
        if (signal) {
          validateAbortSignal(signal, 'options.signal');
          const aborter = () => {
            stream.destroy(new AbortError(undefined, { cause: signal.reason }));
          };
          if (signal.aborted) {
            aborter();
          } else {
            const disposable = addAbortListener(signal, aborter);
            stream.once('close', disposable[SymbolDispose]);
          }
        }

        if (requestError) {
          process.nextTick(reqAsync.bind(requestOnError.bind(stream, requestError)));
        } else {
          const onConnect = reqAsync.bind(
            requestOnConnect.bind(stream, headersList, options));
          if (this.connecting) {
            if (this[kPendingRequestCalls] !== null) {
              this[kPendingRequestCalls].push(onConnect);
            } else {
              this[kPendingRequestCalls] = [onConnect];
              this.once('connect', () => {
                this[kPendingRequestCalls].forEach((f) => f());
                this[kPendingRequestCalls] = null;
              });
            }
          } else {
            onConnect();
          }
        }

        if (onClientStreamCreatedChannel.hasSubscribers) {
          onClientStreamCreatedChannel.publish({
            stream,
            headers: stream.sentHeaders,
          });
        }

        return stream;
      }
    }

    function trackWriteState(stream, bytes) {
      const session = stream[kSession];
      stream[kState].writeQueueSize += bytes;
      session[kState].writeQueueSize += bytes;
      session[kHandle].chunksSentSinceLastWrite = 0;
    }

    function streamOnResume() {
      if (!this.destroyed)
        this[kHandle].readStart();
    }

    function streamOnPause() {
      if (!this.destroyed && !this.pending)
        this[kHandle].readStop();
    }

    function afterShutdown(status) {
      const stream = this.handle[kOwner];
      if (stream) {
        stream.on('finish', () => {
          stream[kMaybeDestroy]();
        });
      }

      this.callback();
    }

    function shutdownWritable(callback) {
      const handle = this[kHandle];
      if (!handle) return callback();
      const state = this[kState];
      if (state.shutdownWritableCalled) {
        debugStreamObj(this, 'shutdownWritable() already called');
        return callback();
      }
      state.shutdownWritableCalled = true;

      const req = new ShutdownWrap();
      req.oncomplete = afterShutdown;
      req.callback = callback;
      req.handle = handle;
      const err = handle.shutdown(req);
      if (err === 1)
        return afterShutdown.call(req, 0);
    }

    function finishWrite(stream) {
      const state = stream[kState];
      if (--state.writePending !== 0)
        return;
      const cb = state.writeCb;
      state.writeCb = null;
      const err = aggregateTwoErrors(state.endErr, state.writeErr);
      state.writeErr = null;
      state.endErr = null;

      if (err) {
        stream.destroy(err);
      }
      cb(err);
    }

    function endCheckNT(stream) {
      const state = stream[kState];
      if (state.writeErr ||
          !stream._writableState.ending ||
          stream._writableState.buffered.length ||
          (state.flags & STREAM_FLAGS_HAS_TRAILERS)) {
        finishWrite(stream);
        return;
      }
      debugStreamObj(stream, 'shutting down writable on last write');
      shutdownWritable.call(stream, (err) => {
        state.endErr = err;
        finishWrite(stream);
      });
    }

    function finishSendTrailers(stream, headersList) {

      if (stream.destroyed) {
        return;
      }

      stream[kState].flags &= ~STREAM_FLAGS_HAS_TRAILERS;

      const ret = stream[kHandle].trailers(headersList);
      if (ret < 0)
        stream.destroy(new NghttpError(ret));
      else
        stream[kMaybeDestroy]();
    }

    const kNoRstStream = 0;
    const kSubmitRstStream = 1;
    const kForceRstStream = 2;

    function closeStream(stream, code, rstStreamStatus = kSubmitRstStream) {
      const type = stream[kSession][kType];
      const state = stream[kState];
      state.flags |= STREAM_FLAGS_CLOSED;
      state.rstCode = code;

      stream.setTimeout(0);
      stream.removeAllListeners('timeout');

      const { ending } = stream._writableState;

      if (!ending) {

        if (!stream.aborted) {
          state.flags |= STREAM_FLAGS_ABORTED;
          stream.emit('aborted');
        }

        stream.end();
      }

      if (rstStreamStatus !== kNoRstStream) {
        const finishFn = finishCloseStream.bind(stream, code);
        if (!ending || stream.writableFinished || code !== NGHTTP2_NO_ERROR ||
            rstStreamStatus === kForceRstStream)
          finishFn();
        else
          stream.once('finish', finishFn);
      }

      if (type === NGHTTP2_SESSION_CLIENT) {
        if (onClientStreamCloseChannel.hasSubscribers) {
          onClientStreamCloseChannel.publish({ stream });
        }
      } else if (onServerStreamCloseChannel.hasSubscribers) {
        onServerStreamCloseChannel.publish({ stream });
      }
    }

    function finishCloseStream(code) {
      const rstStreamFn = submitRstStream.bind(this, code);

      if (this.pending) {
        this.push(null);
        this.once('ready', rstStreamFn);
        return;
      }
      rstStreamFn();
    }

    class Http2Stream extends Duplex {
      constructor(session, options) {
        options.allowHalfOpen = true;
        options.decodeStrings = false;
        options.autoDestroy = false;
        super(options);
        this[async_id_symbol] = -1;

        this.cork();
        this[kSession] = session;
        session[kState].pendingStreams.add(this);

        this._readableState.readingMore = true;

        this[kTimeout] = null;

        this[kState] = {
          didRead: false,
          flags: STREAM_FLAGS_PENDING,
          rstCode: NGHTTP2_NO_ERROR,
          writeQueueSize: 0,
          trailersReady: false,
          endAfterHeaders: false,
          writeCb: null,
          writeErr: null,
          endErr: null,
          writePending: 0,
          shutdownWritableCalled: false,
          fd: -1,
        };

        this[kRequest] = null;
        this[kProxySocket] = null;

        this.on('pause', streamOnPause);

        this.on('newListener', streamListenerAdded);
        this.on('removeListener', streamListenerRemoved);
      }

      [kUpdateTimer]() {
        if (this.destroyed)
          return;
        if (this[kTimeout])
          this[kTimeout].refresh();
        if (this[kSession])
          this[kSession][kUpdateTimer]();
      }

      [kInit](id, handle) {
        const state = this[kState];
        state.flags |= STREAM_FLAGS_READY;

        const session = this[kSession];
        session[kState].pendingStreams.delete(this);
        session[kState].streams.set(id, this);

        this[kID] = id;
        this[async_id_symbol] = handle.getAsyncId();
        handle[kOwner] = this;
        this[kHandle] = handle;
        handle.onread = onStreamRead;
        this.uncork();
        this.emit('ready');
      }

      [kInspect](depth, opts) {
        if (typeof depth === 'number' && depth < 0)
          return this;

        const obj = {
          id: this[kID] || '<pending>',
          closed: this.closed,
          destroyed: this.destroyed,
          state: this.state,
          readableState: this._readableState,
          writableState: this._writableState,
        };
        return `Http2Stream ${format(obj)}`;
      }

      get bufferSize() {

        return this[kState].writeQueueSize + this.writableLength;
      }

      get endAfterHeaders() {
        return this[kState].endAfterHeaders;
      }

      get sentHeaders() {
        if (this[kSentHeaders] || !this[kRawHeaders]) {
          return this[kSentHeaders];
        }

        const rawHeaders = this[kRawHeaders];
        const headersObject = { __proto__: null };

        for (let i = 0; i < rawHeaders.length; i += 2) {
          const key = rawHeaders[i];
          const value = rawHeaders[i + 1];

          const existing = headersObject[key];
          if (existing === undefined) {
            headersObject[key] = value;
          } else if (ArrayIsArray(existing)) {
            existing.push(value);
          } else {
            headersObject[key] = [existing, value];
          }
        }

        if (rawHeaders[kSensitiveHeaders] !== undefined) {
          headersObject[kSensitiveHeaders] = rawHeaders[kSensitiveHeaders];
        }

        this[kSentHeaders] = headersObject;

        return this[kSentHeaders];
      }

      get sentTrailers() {
        return this[kSentTrailers];
      }

      get sentInfoHeaders() {
        return this[kInfoHeaders];
      }

      get pending() {
        return this[kID] === undefined;
      }

      get id() {
        return this[kID];
      }

      get session() {
        return this[kSession];
      }

      _onTimeout() {
        callTimeout(this, this[kSession]);
      }

      get headersSent() {
        return !!(this[kState].flags & STREAM_FLAGS_HEADERS_SENT);
      }

      get aborted() {
        return !!(this[kState].flags & STREAM_FLAGS_ABORTED);
      }

      get headRequest() {
        return !!(this[kState].flags & STREAM_FLAGS_HEAD_REQUEST);
      }

      get rstCode() {
        return this[kState].rstCode;
      }

      get state() {
        const id = this[kID];
        if (this.destroyed || id === undefined)
          return {};
        return getStreamState(this[kHandle], id);
      }

      [kProceed]() {
        assert.fail('Implementers MUST implement this. Please report this as a ' +
                    'bug in Node.js');
      }

      [kAfterAsyncWrite]({ bytes }) {
        this[kState].writeQueueSize -= bytes;

        if (this.session !== undefined)
          this.session[kState].writeQueueSize -= bytes;
      }

      [kWriteGeneric](writev, data, encoding, cb) {

        if (this.pending) {
          this.once(
            'ready',
            this[kWriteGeneric].bind(this, writev, data, encoding, cb),
          );
          return;
        }

        if (this.destroyed)
          return;

        this[kUpdateTimer]();
        if (!this.headersSent)
          this[kProceed]();

        const state = this[kState];
        state.writeCb = cb;
        state.writeErr = null;
        state.endErr = null;

        if (state.flags & STREAM_FLAGS_HAS_TRAILERS) {

          state.writePending = 1;
        } else {
          state.writePending = 2;

          process.nextTick(endCheckNT, this);
        }

        const writeCallback = (err) => {
          state.writeErr = err;
          finishWrite(this);
        };

        let req;
        if (writev)
          req = writevGeneric(this, data, writeCallback);
        else
          req = writeGeneric(this, data, encoding, writeCallback);

        trackWriteState(this, req.bytes);

        if (this.session[kType] === NGHTTP2_SESSION_CLIENT && onClientStreamBodyChunkSentChannel.hasSubscribers) {
          onClientStreamBodyChunkSentChannel.publish({
            stream: this,
            writev,
            data,
            encoding,
          });
        }
      }

      _write(data, encoding, cb) {
        this[kWriteGeneric](false, data, encoding, cb);
      }

      _writev(data, cb) {
        this[kWriteGeneric](true, data, '', cb);
      }

      _final(cb) {
        if (this.pending) {
          this.once('ready', () => this._final(cb));
          return;
        }
        debugStreamObj(this, 'shutting down writable on _final');
        shutdownWritable.call(this, cb);

        if (this.session[kType] === NGHTTP2_SESSION_CLIENT && onClientStreamBodySentChannel.hasSubscribers) {
          onClientStreamBodySentChannel.publish({ stream: this });
        }
      }

      _read(nread) {
        if (this.destroyed) {
          this.push(null);
          return;
        }
        if (!this[kState].didRead) {
          this._readableState.readingMore = false;
          this[kState].didRead = true;
        }
        if (!this.pending) {
          streamOnResume.call(this);
        } else {
          this.once('ready', streamOnResume);
        }
      }

      sendTrailers(headers) {
        if (this.destroyed || this.closed)
          throw new ERR_HTTP2_INVALID_STREAM();
        if (this[kSentTrailers])
          throw new ERR_HTTP2_TRAILERS_ALREADY_SENT();
        if (!this[kState].trailersReady)
          throw new ERR_HTTP2_TRAILERS_NOT_READY();

        assertIsObject(headers, 'headers');
        headers = ObjectAssign({ __proto__: null }, headers);

        debugStreamObj(this, 'sending trailers');

        this[kUpdateTimer]();

        const headersList = buildNgHeaderString(
          headers,
          assertValidPseudoHeaderTrailer,
          this.session[kStrictSingleValueFields],
        );
        this[kSentTrailers] = headers;

        setImmediate(finishSendTrailers, this, headersList);
      }

      get closed() {
        return !!(this[kState].flags & STREAM_FLAGS_CLOSED);
      }

      close(code = NGHTTP2_NO_ERROR, callback) {
        validateInteger(code, 'code', 0, kMaxInt);

        if (callback !== undefined) {
          validateFunction(callback, 'callback');
        }

        if (this.closed)
          return;

        if (callback !== undefined)
          this.once('close', callback);

        closeStream(this, code);
      }

      _destroy(err, callback) {
        const session = this[kSession];
        const handle = this[kHandle];
        const id = this[kID];

        debugStream(this[kID] || 'pending', session[kType], 'destroying stream');

        const state = this[kState];
        const sessionState = session[kState];
        const sessionCode = sessionState.goawayCode || sessionState.destroyCode;

        let code = this.closed ? this.rstCode : sessionCode;
        if (err != null) {
          if (sessionCode) {
            code = sessionCode;
          } else if (err instanceof AbortError) {

            code = NGHTTP2_CANCEL;
          } else {
            code = NGHTTP2_INTERNAL_ERROR;
          }
        }
        const hasHandle = handle !== undefined;

        if (!this.closed)
          closeStream(this, code, hasHandle ? kForceRstStream : kNoRstStream);
        this.push(null);

        if (hasHandle) {
          handle.destroy();
          sessionState.streams.delete(id);
        } else {
          sessionState.pendingStreams.delete(this);
        }

        sessionState.writeQueueSize -= state.writeQueueSize;
        state.writeQueueSize = 0;

        if (err == null && code !== NGHTTP2_NO_ERROR && code !== NGHTTP2_CANCEL)
          err = new ERR_HTTP2_STREAM_ERROR(nameForErrorCode[code] || code);

        this[kSession] = undefined;
        this[kHandle] = undefined;

        setImmediate(() => {
          session[kMaybeDestroy]();
        });
        if (err) {
          if (session[kType] === NGHTTP2_SESSION_CLIENT) {
            if (onClientStreamErrorChannel.hasSubscribers) {
              onClientStreamErrorChannel.publish({
                stream: this,
                error: err,
              });
            }
          } else if (onServerStreamErrorChannel.hasSubscribers) {
            onServerStreamErrorChannel.publish({
              stream: this,
              error: err,
            });
          }
        }

        if (state.writeCb !== null) {
          const writeCb = state.writeCb;
          state.writeCb = null;
          state.writePending = 0;
          writeCb(err);
        }
        callback(err);
      }

      [kMaybeDestroy](code = NGHTTP2_NO_ERROR) {
        if (code !== NGHTTP2_NO_ERROR) {
          this.destroy();
          return;
        }

        if (this.writableFinished) {
          if (!this.readable && this.closed) {
            this.destroy();
            return;
          }

          const state = this[kState];
          if (this.headersSent &&
              this[kSession] &&
              this[kSession][kType] === NGHTTP2_SESSION_SERVER &&
              !(state.flags & STREAM_FLAGS_HAS_TRAILERS) &&
              !state.didRead &&
              this.readableFlowing === null) {

            setImmediate(callStreamClose, this);
          }
        }
      }
    }

    Http2Stream.prototype.priority = deprecate(function priority(options) {
      if (this.destroyed)
        throw new ERR_HTTP2_INVALID_STREAM();
    }, 'http2Stream.priority is longer supported after priority signalling was deprecated in RFC 9113', 'DEP0194');

    function callTimeout(self, session) {

      if (self.destroyed)
        return;

      if (self[kState].writeQueueSize > 0) {
        const handle = session[kHandle];
        const chunksSentSinceLastWrite = handle !== undefined ?
          handle.chunksSentSinceLastWrite : null;
        if (chunksSentSinceLastWrite !== null &&
          chunksSentSinceLastWrite !== handle.updateChunksSent()) {
          self[kUpdateTimer]();
          return;
        }
      }

      self.emit('timeout');
    }

    function callStreamClose(stream) {
      stream.close();
    }

    function prepareResponseHeaders(stream, headersParam, options) {
      let headers;
      let statusCode;

      if (ArrayIsArray(headersParam)) {
        ({
          headers,
          statusCode,
        } = prepareResponseHeadersArray(headersParam, options));
        stream[kRawHeaders] = headers;
      } else {
        ({
          headers,
          statusCode,
        } = prepareResponseHeadersObject(headersParam, options));
        stream[kSentHeaders] = headers;
      }

      const headersList = buildNgHeaderString(
        headers,
        assertValidPseudoHeaderResponse,
        stream.session[kStrictSingleValueFields],
      );

      return { headers, headersList, statusCode };
    }

    function prepareResponseHeadersObject(oldHeaders, options) {
      assertIsObject(oldHeaders, 'headers', ['Object', 'Array']);
      const headers = { __proto__: null };
      let statusCode;
      let hasDate = false;

      if (oldHeaders !== null && oldHeaders !== undefined) {

        for (const key in oldHeaders) {
          if (ObjectHasOwn(oldHeaders, key)) {
            const value = oldHeaders[key];
            headers[key] = value;
            if (key === HTTP2_HEADER_STATUS)
              statusCode = value;
            else if (key === HTTP2_HEADER_DATE)
              hasDate = value != null;
          }
        }
        headers[kSensitiveHeaders] = oldHeaders[kSensitiveHeaders];
      }

      statusCode = headers[HTTP2_HEADER_STATUS] = statusCode | 0 || HTTP_STATUS_OK;

      if (!hasDate && (options.sendDate == null || options.sendDate)) {
        headers[HTTP2_HEADER_DATE] = utcDate();
      }

      validatePreparedResponseHeaders(headers, statusCode);

      return { headers, statusCode };
    }

    function prepareResponseHeadersArray(headers, options) {
      let statusCode;
      let isDateSet = false;

      for (let i = 0; i < headers.length; i += 2) {
        const header = headers[i].toLowerCase();
        const value = headers[i + 1];

        if (header === HTTP2_HEADER_STATUS) {
          statusCode = value | 0;
        } else if (header === HTTP2_HEADER_DATE) {
          isDateSet = true;
        }
      }

      if (!statusCode) {
        statusCode = HTTP_STATUS_OK;
        headers.unshift(HTTP2_HEADER_STATUS, statusCode);
      }

      if (!isDateSet && (options.sendDate == null || options.sendDate)) {
        headers.push(HTTP2_HEADER_DATE, utcDate());
      }

      validatePreparedResponseHeaders(headers, statusCode);

      return { headers, statusCode };
    }

    function validatePreparedResponseHeaders(headers, statusCode) {

      if (statusCode < 200 || statusCode > 599)
        throw new ERR_HTTP2_STATUS_INVALID(statusCode);

      const neverIndex = headers[kSensitiveHeaders];
      if (neverIndex !== undefined && !ArrayIsArray(neverIndex))
        throw new ERR_INVALID_ARG_VALUE('headers[http2.neverIndex]', neverIndex);
    }

    function onFileUnpipe() {
      const stream = this.sink[kOwner];
      if (stream.ownsFd)
        this.source.close().catch(stream.destroy.bind(stream));
      else
        this.source.releaseFD();
    }

    function onPipedFileHandleRead() {
      const err = streamBaseState[kReadBytesOrError];
      if (err < 0 && err !== UV_EOF) {
        this.stream.close(NGHTTP2_INTERNAL_ERROR);
      }
    }

    function processRespondWithFD(self, fd, headers, offset = 0, length = -1,
                                  streamOptions = 0) {
      const state = self[kState];
      state.flags |= STREAM_FLAGS_HEADERS_SENT;

      let headersList;
      try {
        headersList = buildNgHeaderString(
          headers,
          assertValidPseudoHeaderResponse,
          self.session[kStrictSingleValueFields],
        );
      } catch (err) {
        if (self.ownsFd)
          tryClose(fd);
        self.destroy(err);
        return;
      }
      self[kSentHeaders] = headers;

      self._final = null;
      self.end();

      const ret = self[kHandle].respond(headersList, streamOptions);

      if (ret < 0) {
        if (self.ownsFd)
          tryClose(fd);
        self.destroy(new NghttpError(ret));
        return;
      }

      defaultTriggerAsyncIdScope(self[async_id_symbol], startFilePipe,
                                 self, fd, offset, length);
    }

    function startFilePipe(self, fd, offset, length) {
      const handle = new FileHandle(fd, offset, length);
      handle.onread = onPipedFileHandleRead;
      handle.stream = self;

      const pipe = new StreamPipe(handle, self[kHandle]);
      pipe.onunpipe = onFileUnpipe;
      pipe.start();

      trackWriteState(self, 1);
    }

    function doSendFD(session, options, fd, headers, streamOptions, err, stat) {
      if (err) {
        this.destroy(err);
        return;
      }

      if (this.destroyed || this.closed) {
        this.destroy(new ERR_HTTP2_INVALID_STREAM());
        return;
      }

      const statOptions = {
        offset: options.offset !== undefined ? options.offset : 0,
        length: options.length !== undefined ? options.length : -1,
      };

      if ((typeof options.statCheck === 'function' &&
           options.statCheck.call(this, stat, headers, statOptions) === false) ||
           (this[kState].flags & STREAM_FLAGS_HEADERS_SENT)) {
        return;
      }

      processRespondWithFD(this, fd, headers,
                           statOptions.offset | 0,
                           statOptions.length | 0,
                           streamOptions);
    }

    function doSendFileFD(session, options, fd, headers, streamOptions, err, stat) {
      const onError = options.onError;

      if (err) {
        tryClose(fd);
        if (onError)
          onError(err);
        else
          this.destroy(err);
        return;
      }

      if (!stat.isFile()) {
        const isDirectory = stat.isDirectory();
        if (options.offset !== undefined || options.offset > 0 ||
            options.length !== undefined || options.length >= 0 ||
            isDirectory) {
          const err = isDirectory ?
            new ERR_HTTP2_SEND_FILE() : new ERR_HTTP2_SEND_FILE_NOSEEK();
          tryClose(fd);
          if (onError)
            onError(err);
          else
            this.destroy(err);
          return;
        }

        options.offset = -1;
        options.length = -1;
      }

      if (this.destroyed || this.closed) {
        tryClose(fd);
        this.destroy(new ERR_HTTP2_INVALID_STREAM());
        return;
      }

      const statOptions = {
        offset: options.offset !== undefined ? options.offset : 0,
        length: options.length !== undefined ? options.length : -1,
      };

      if ((typeof options.statCheck === 'function' &&
           options.statCheck.call(this, stat, headers) === false) ||
           (this[kState].flags & STREAM_FLAGS_HEADERS_SENT)) {
        tryClose(fd);
        return;
      }

      if (stat.isFile()) {
        statOptions.length =
          statOptions.length < 0 ? stat.size - (+statOptions.offset) :
            MathMin(stat.size - (+statOptions.offset),
                    statOptions.length);

        headers[HTTP2_HEADER_CONTENT_LENGTH] = statOptions.length;
      }

      processRespondWithFD(this, fd, headers,
                           options.offset | 0,
                           statOptions.length | 0,
                           streamOptions);
    }

    function afterOpen(session, options, headers, streamOptions, err, fd) {
      const state = this[kState];
      const onError = options.onError;
      if (err) {
        if (onError)
          onError(err);
        else
          this.destroy(err);
        return;
      }
      if (this.destroyed || this.closed) {
        tryClose(fd);
        return;
      }
      state.fd = fd;

      fs.fstat(fd,
               doSendFileFD.bind(this, session, options, fd, headers, streamOptions));
    }

    class ServerHttp2Stream extends Http2Stream {
      constructor(session, handle, id, options, headers) {
        super(session, options);
        handle.owner = this;
        this[kInit](id, handle);
        this[kProtocol] = headers[HTTP2_HEADER_SCHEME];
        this[kAuthority] = getAuthority(headers);
      }

      get pushAllowed() {
        return !this.destroyed &&
               !this.closed &&
               !this.session.closed &&
               !this.session.destroyed &&
               this[kSession].remoteSettings.enablePush;
      }

      pushStream(headers, options, callback) {
        if (!this.pushAllowed)
          throw new ERR_HTTP2_PUSH_DISABLED();
        if (this[kID] % 2 === 0)
          throw new ERR_HTTP2_NESTED_PUSH();

        const session = this[kSession];

        debugStreamObj(this, 'initiating push stream');

        this[kUpdateTimer]();

        if (typeof options === 'function') {
          callback = options;
          options = undefined;
        }

        validateFunction(callback, 'callback');

        assertIsObject(options, 'options');
        options = { ...options };
        options.endStream = !!options.endStream;

        assertIsObject(headers, 'headers');
        headers = ObjectAssign({ __proto__: null }, headers);

        if (headers[HTTP2_HEADER_METHOD] === undefined)
          headers[HTTP2_HEADER_METHOD] = HTTP2_METHOD_GET;
        if (getAuthority(headers) === undefined)
          headers[HTTP2_HEADER_AUTHORITY] = this[kAuthority];
        if (headers[HTTP2_HEADER_SCHEME] === undefined)
          headers[HTTP2_HEADER_SCHEME] = this[kProtocol];
        if (headers[HTTP2_HEADER_PATH] === undefined)
          headers[HTTP2_HEADER_PATH] = '/';

        let headRequest = false;
        if (headers[HTTP2_HEADER_METHOD] === HTTP2_METHOD_HEAD)
          headRequest = options.endStream = true;

        const headersList = buildNgHeaderString(
          headers,
          assertValidPseudoHeader,
          this.session[kStrictSingleValueFields],
        );

        const streamOptions = options.endStream ? STREAM_OPTION_EMPTY_PAYLOAD : 0;

        const ret = this[kHandle].pushPromise(headersList, streamOptions);
        let err;
        if (typeof ret === 'number') {
          switch (ret) {
            case NGHTTP2_ERR_STREAM_ID_NOT_AVAILABLE:
              err = new ERR_HTTP2_OUT_OF_STREAMS();
              break;
            case NGHTTP2_ERR_STREAM_CLOSED:
              err = new ERR_HTTP2_INVALID_STREAM();
              break;
            default:
              err = new NghttpError(ret);
              break;
          }
          process.nextTick(callback, err);
          return;
        }

        const id = ret.id();
        const stream = new ServerHttp2Stream(session, ret, id, options, headers);
        stream[kSentHeaders] = headers;

        stream.push(null);

        if (options.endStream)
          stream.end();

        if (headRequest)
          stream[kState].flags |= STREAM_FLAGS_HEAD_REQUEST;

        process.nextTick(() => {
          if (onServerStreamStartChannel.hasSubscribers) {
            onServerStreamStartChannel.publish({
              stream,
              headers,
            });
          }

          callback(null, stream, headers, 0);
        });

        if (onServerStreamCreatedChannel.hasSubscribers) {
          onServerStreamCreatedChannel.publish({
            stream,
            headers,
          });
        }
      }

      respond(headersParam, options) {
        if (this.destroyed || this.closed)
          throw new ERR_HTTP2_INVALID_STREAM();
        if (this.headersSent)
          throw new ERR_HTTP2_HEADERS_SENT();

        const state = this[kState];

        assertIsObject(options, 'options');

        options ??= kEmptyObject;

        debugStreamObj(this, 'initiating response');
        this[kUpdateTimer]();

        const endStream = !!options.endStream;

        let streamOptions = 0;
        if (endStream)
          streamOptions |= STREAM_OPTION_EMPTY_PAYLOAD;

        if (options.waitForTrailers) {
          streamOptions |= STREAM_OPTION_GET_TRAILERS;
          state.flags |= STREAM_FLAGS_HAS_TRAILERS;
        }

        const {
          headers,
          headersList,
          statusCode,
        } = prepareResponseHeaders(this, headersParam, options);

        state.flags |= STREAM_FLAGS_HEADERS_SENT;

        if (endStream ||
            statusCode === HTTP_STATUS_NO_CONTENT ||
            statusCode === HTTP_STATUS_RESET_CONTENT ||
            statusCode === HTTP_STATUS_NOT_MODIFIED ||
            this.headRequest === true) {
          this.end();
        }

        const ret = this[kHandle].respond(headersList, streamOptions);
        if (ret < 0) {
          this.destroy(new NghttpError(ret));
        } else if (onServerStreamFinishChannel.hasSubscribers) {

          onServerStreamFinishChannel.publish({
            stream: this,
            headers,
            flags: state.flags,
          });
        }
      }

      respondWithFD(fd, headersParam, options) {
        if (this.destroyed || this.closed)
          throw new ERR_HTTP2_INVALID_STREAM();
        if (this.headersSent)
          throw new ERR_HTTP2_HEADERS_SENT();

        const session = this[kSession];

        assertIsObject(options, 'options');
        options = { ...options };

        if (options.offset !== undefined && typeof options.offset !== 'number')
          throw new ERR_INVALID_ARG_VALUE('options.offset', options.offset);

        if (options.length !== undefined && typeof options.length !== 'number')
          throw new ERR_INVALID_ARG_VALUE('options.length', options.length);

        if (options.statCheck !== undefined &&
            typeof options.statCheck !== 'function') {
          throw new ERR_INVALID_ARG_VALUE('options.statCheck', options.statCheck);
        }

        let streamOptions = 0;
        if (options.waitForTrailers) {
          streamOptions |= STREAM_OPTION_GET_TRAILERS;
          this[kState].flags |= STREAM_FLAGS_HAS_TRAILERS;
        }

        if (fd instanceof fsPromisesInternal.FileHandle)
          fd = fd.fd;
        else if (typeof fd !== 'number')
          throw new ERR_INVALID_ARG_TYPE('fd', ['number', 'FileHandle'], fd);

        debugStreamObj(this, 'initiating response from fd');
        this[kUpdateTimer]();
        this.ownsFd = false;

        const {
          headers,
          statusCode,
        } = prepareResponseHeadersObject(headersParam, options);

        if (statusCode === HTTP_STATUS_NO_CONTENT ||
            statusCode === HTTP_STATUS_RESET_CONTENT ||
            statusCode === HTTP_STATUS_NOT_MODIFIED ||
            this.headRequest) {
          throw new ERR_HTTP2_PAYLOAD_FORBIDDEN(statusCode);
        }

        if (options.statCheck !== undefined) {
          fs.fstat(fd,
                   doSendFD.bind(this, session, options, fd, headers, streamOptions));
          return;
        }

        processRespondWithFD(this, fd, headers,
                             options.offset,
                             options.length,
                             streamOptions);
      }

      respondWithFile(path, headersParam, options) {
        if (this.destroyed || this.closed)
          throw new ERR_HTTP2_INVALID_STREAM();
        if (this.headersSent)
          throw new ERR_HTTP2_HEADERS_SENT();

        assertIsObject(options, 'options');
        options = { ...options };

        if (options.offset !== undefined && typeof options.offset !== 'number')
          throw new ERR_INVALID_ARG_VALUE('options.offset', options.offset);

        if (options.length !== undefined && typeof options.length !== 'number')
          throw new ERR_INVALID_ARG_VALUE('options.length', options.length);

        if (options.statCheck !== undefined &&
            typeof options.statCheck !== 'function') {
          throw new ERR_INVALID_ARG_VALUE('options.statCheck', options.statCheck);
        }

        let streamOptions = 0;
        if (options.waitForTrailers) {
          streamOptions |= STREAM_OPTION_GET_TRAILERS;
          this[kState].flags |= STREAM_FLAGS_HAS_TRAILERS;
        }

        const session = this[kSession];
        debugStreamObj(this, 'initiating response from file');
        this[kUpdateTimer]();
        this.ownsFd = true;

        const {
          headers,
          statusCode,
        } = prepareResponseHeadersObject(headersParam, options);

        if (statusCode === HTTP_STATUS_NO_CONTENT ||
            statusCode === HTTP_STATUS_RESET_CONTENT ||
            statusCode === HTTP_STATUS_NOT_MODIFIED ||
            this.headRequest) {
          throw new ERR_HTTP2_PAYLOAD_FORBIDDEN(statusCode);
        }

        fs.open(path, 'r',
                afterOpen.bind(this, session, options, headers, streamOptions));
      }

      additionalHeaders(headers) {
        if (this.destroyed || this.closed)
          throw new ERR_HTTP2_INVALID_STREAM();
        if (this.headersSent)
          throw new ERR_HTTP2_HEADERS_AFTER_RESPOND();

        assertIsObject(headers, 'headers');
        headers = ObjectAssign({ __proto__: null }, headers);

        debugStreamObj(this, 'sending additional headers');

        if (headers[HTTP2_HEADER_STATUS] != null) {
          const statusCode = headers[HTTP2_HEADER_STATUS] |= 0;
          if (statusCode === HTTP_STATUS_SWITCHING_PROTOCOLS)
            throw new ERR_HTTP2_STATUS_101();
          if (statusCode < 100 || statusCode >= 200) {
            throw new ERR_HTTP2_INVALID_INFO_STATUS(headers[HTTP2_HEADER_STATUS]);
          }
        }

        this[kUpdateTimer]();

        const headersList = buildNgHeaderString(
          headers,
          assertValidPseudoHeaderResponse,
          this.session[kStrictSingleValueFields],
        );
        if (!this[kInfoHeaders])
          this[kInfoHeaders] = [headers];
        else
          this[kInfoHeaders].push(headers);

        const ret = this[kHandle].info(headersList);
        if (ret < 0)
          this.destroy(new NghttpError(ret));
      }
    }

    ServerHttp2Stream.prototype[kProceed] = ServerHttp2Stream.prototype.respond;

    class ClientHttp2Stream extends Http2Stream {
      constructor(session, handle, id, options) {
        super(session, options);
        this[kState].flags |= STREAM_FLAGS_HEADERS_SENT;
        if (id !== undefined)
          this[kInit](id, handle);
        this.on('headers', handleHeaderContinue);
      }
    }

    function handleHeaderContinue(headers) {
      if (headers[HTTP2_HEADER_STATUS] === HTTP_STATUS_CONTINUE)
        this.emit('continue');
    }

    const setTimeoutValue = {
      __proto__: null,
      configurable: true,
      enumerable: true,
      writable: true,
      value: setStreamTimeout,
    };
    ObjectDefineProperty(Http2Stream.prototype, 'setTimeout', setTimeoutValue);
    ObjectDefineProperty(Http2Session.prototype, 'setTimeout', setTimeoutValue);

    function socketOnError(error) {
      const session = this[kBoundSession];
      if (session !== undefined) {

        if (error.code === 'ECONNRESET' && session[kState].goawayCode !== null)
          return session.destroy();
        debugSessionObj(this, 'socket error [%s]', error.message);
        session.destroy(error);
      }
    }

    function sessionOnStream(stream, headers, flags, rawHeaders) {
      if (this[kServer] !== undefined)
        this[kServer].emit('stream', stream, headers, flags, rawHeaders);
    }

    function sessionOnPriority(stream, parent, weight, exclusive) {
      if (this[kServer] !== undefined)
        this[kServer].emit('priority', stream, parent, weight, exclusive);
    }

    function sessionOnError(error) {
      if (this[kServer] !== undefined)
        this[kServer].emit('sessionError', error, this);
    }

    function sessionOnTimeout() {

      if (this.destroyed || this.closed)
        return;
      const server = this[kServer];
      if (!server.emit('timeout', this))
        this.destroy();
    }

    function connectionListener(socket) {
      debug('Http2Session server: received a connection');
      const options = this[kOptions] || {};

      if (socket.alpnProtocol === false || socket.alpnProtocol === 'http/1.1') {

        if (options.allowHTTP1 === true) {
          return httpConnectionListener.call(this, socket);
        }

        debug('Unknown protocol from %s:%s',
              socket.remoteAddress, socket.remotePort);
        if (!this.emit('unknownProtocol', socket)) {
          debug('Unknown protocol timeout:  %s', options.unknownProtocolTimeout);

          const timer = setTimeout(() => {
            if (!socket.destroyed) {
              debug('UnknownProtocol socket timeout, destroy socket');
              socket.destroy();
            }
          }, options.unknownProtocolTimeout);

          timer.unref();

          socket.once('close', () => clearTimeout(timer));

          socket.end('HTTP/1.0 403 Forbidden\r\n' +
                     'Content-Type: text/plain\r\n\r\n' +
                     'Missing ALPN Protocol, expected `h2` to be available.\n' +
                     'If this is a HTTP request: The server was not ' +
                     'configured with the `allowHTTP1` option or a ' +
                     'listener for the `unknownProtocol` event.\n');
        }
        return;
      }

      const session = new ServerHttp2Session(options, socket, this);

      session.on('stream', sessionOnStream);
      session.on('error', sessionOnError);

      session.on('priority', sessionOnPriority);
      session[kNativeFields][kSessionPriorityListenerCount]--;

      if (this.timeout)
        session.setTimeout(this.timeout, sessionOnTimeout);

      socket[kServer] = this;

      this.emit('session', session);
    }

    function validateSessionOptions(options) {
      assertIsArray(options.remoteCustomSettings, 'options.remoteCustomSettings');
      if (options.remoteCustomSettings) {
        options.remoteCustomSettings = [ ...options.remoteCustomSettings ];
        if (options.remoteCustomSettings.length > MAX_ADDITIONAL_SETTINGS)
          throw new ERR_HTTP2_TOO_MANY_CUSTOM_SETTINGS();
      }

      if (options.strictSingleValueFields !== undefined) {
        validateBoolean(
          options.strictSingleValueFields,
          'options.strictSingleValueFields',
        );
      } else {
        options.strictSingleValueFields = true;
      }

      if (options.connectionWindowSize !== undefined) {
        validateInt32(options.connectionWindowSize, 'options.connectionWindowSize',
                      kMinConnectionWindowSize, kMaxInitialWindowSize);
      }
    }

    function initializeOptions(options) {
      assertIsObject(options, 'options');
      options = { ...options };
      assertIsObject(options.settings, 'options.settings');
      options.settings = { ...options.settings };

      validateSessionOptions(options);

      if (options.maxSessionInvalidFrames !== undefined)
        validateUint32(options.maxSessionInvalidFrames, 'options.maxSessionInvalidFrames');

      if (options.maxSessionRejectedStreams !== undefined) {
        validateUint32(
          options.maxSessionRejectedStreams,
          'options.maxSessionRejectedStreams',
        );
      }

      if (options.unknownProtocolTimeout !== undefined)
        validateUint32(options.unknownProtocolTimeout, 'options.unknownProtocolTimeout');
      else

        options.unknownProtocolTimeout = 10000;

      options.http1Options = { ...options.http1Options };

      if (options.Http1IncomingMessage !== undefined) {
        options.http1Options.IncomingMessage ??= options.Http1IncomingMessage;
      }
      if (options.Http1ServerResponse !== undefined) {
        options.http1Options.ServerResponse ??= options.Http1ServerResponse;
      }

      options.Http2ServerRequest ||= Http2ServerRequest;
      options.Http2ServerResponse ||= Http2ServerResponse;
      return options;
    }

    function initializeTLSOptions(options, servername) {
      options = initializeOptions(options);

      if (!options.ALPNCallback) {
        options.ALPNProtocols = ['h2'];
        if (options.allowHTTP1 === true)
          options.ALPNProtocols.push('http/1.1');
      }

      if (servername !== undefined && !options.servername)
        options.servername = servername;
      return options;
    }

    function onErrorSecureServerSession(err, socket) {
      if (!this.emit('clientError', err, socket))
        socket.destroy(err);
    }

    function closeAllSessions(server) {
      const sessions = server[kSessions];
      if (sessions.size > 0) {
        for (const session of sessions) {
          session.close();
        }
      }
    }

    class Http2SecureServer extends TLSServer {
      constructor(options, requestListener) {
        options = initializeTLSOptions(options);
        super(options, connectionListener);
        this[kOptions] = options;
        this[kSessions] = new SafeSet();
        this.timeout = 0;
        this.on('newListener', setupCompat);
        if (options.allowHTTP1 === true) {
          storeHTTPOptions.call(this, { ...options, ...options.http1Options });
          this.shouldUpgradeCallback = function() {
            return this.listenerCount('upgrade') > 0;
          };
          this.on('listening', setupConnectionsTracking);
        }
        if (typeof requestListener === 'function')
          this.on('request', requestListener);
        this.on('tlsClientError', onErrorSecureServerSession);
      }

      setTimeout(msecs, callback) {
        this.timeout = msecs;
        if (callback !== undefined) {
          validateFunction(callback, 'callback');
          this.on('timeout', callback);
        }
        return this;
      }

      updateSettings(settings) {
        assertIsObject(settings, 'settings');
        validateSettings(settings);
        this[kOptions].settings = { ...this[kOptions].settings, ...settings };
      }

      close() {
        ReflectApply(TLSServer.prototype.close, this, arguments);
        if (this[kOptions].allowHTTP1 === true) {
          httpServerPreClose(this);
        }
        closeAllSessions(this);
      }

      closeIdleConnections() {
        if (this[kOptions].allowHTTP1 === true) {
          ReflectApply(HttpServer.prototype.closeIdleConnections, this, arguments);
        }
      }
    }

    class Http2Server extends NETServer {
      constructor(options, requestListener) {
        options = initializeOptions(options);
        super(options, connectionListener);
        this[kOptions] = options;
        this[kSessions] = new SafeSet();
        this.timeout = 0;
        this.on('newListener', setupCompat);
        if (typeof requestListener === 'function')
          this.on('request', requestListener);
      }

      setTimeout(msecs, callback) {
        this.timeout = msecs;
        if (callback !== undefined) {
          validateFunction(callback, 'callback');
          this.on('timeout', callback);
        }
        return this;
      }

      updateSettings(settings) {
        assertIsObject(settings, 'settings');
        validateSettings(settings);
        this[kOptions].settings = { ...this[kOptions].settings, ...settings };
      }

      close() {
        ReflectApply(NETServer.prototype.close, this, arguments);
        closeAllSessions(this);
      }

      async [SymbolAsyncDispose]() {
        await promisify(super.close).call(this);
      }
    }

    Http2Server.prototype[EventEmitter.captureRejectionSymbol] = function(
      err, event, ...args) {

      switch (event) {
        case 'stream': {

          const { 0: stream } = args;
          if (stream.sentHeaders) {
            stream.destroy(err);
          } else {
            stream.respond({ [HTTP2_HEADER_STATUS]: 500 });
            stream.end();
          }
          break;
        }
        case 'request': {
          const { 1: res } = args;
          if (!res.headersSent && !res.finished) {

            for (const name of res.getHeaderNames()) {
              res.removeHeader(name);
            }
            res.statusCode = 500;
            res.end(http.STATUS_CODES[500]);
          } else {
            res.destroy();
          }
          break;
        }
        default:
          args.unshift(err, event);
          ReflectApply(net.Server.prototype[EventEmitter.captureRejectionSymbol],
                       this, args);
      }
    };

    function setupCompat(ev) {
      if (ev === 'request') {
        this.removeListener('newListener', setupCompat);
        this.on('stream', onServerStream.bind(this, this[kOptions].Http2ServerRequest,
                                              this[kOptions].Http2ServerResponse));
      }
    }

    function socketOnClose() {
      const session = this[kBoundSession];
      if (session !== undefined) {
        debugSessionObj(session, 'socket closed');
        const err = session.connecting ? new ERR_SOCKET_CLOSED() : null;
        const state = session[kState];
        state.streams.forEach((stream) => stream.close(NGHTTP2_CANCEL));
        state.pendingStreams.forEach((stream) => stream.close(NGHTTP2_CANCEL));
        session.close();
        closeSession(session, NGHTTP2_NO_ERROR, err);
      }
    }

    function connect(authority, options, listener) {
      if (typeof options === 'function') {
        listener = options;
        options = undefined;
      }

      assertIsObject(options, 'options');
      options = { ...options };

      let { maxOriginSetSize } = options;
      if (maxOriginSetSize != null) {
        validateNumber(maxOriginSetSize, 'options.maxOriginSetSize', 0);
      } else {
        maxOriginSetSize = 128;
      }

      validateSessionOptions(options);

      if (typeof authority === 'string')
        authority = new URL(authority);

      assertIsObject(authority, 'authority', ['string', 'Object', 'URL']);

      const protocol = authority.protocol || options.protocol || 'https:';
      const port = '' + (authority.port !== '' ?
        authority.port : (authority.protocol === 'http:' ? 80 : 443));
      let host = 'localhost';

      if (authority.hostname) {
        host = authority.hostname;

        if (host[0] === '[')
          host = host.slice(1, -1);
      } else if (authority.host) {
        host = authority.host;
      }

      let socket;
      if (typeof options.createConnection === 'function') {
        socket = options.createConnection(authority, options);
      } else {
        switch (protocol) {
          case 'http:':
            socket = net.connect({ port, host, ...options });
            break;
          case 'https:':
            socket = tls.connect(port, host, initializeTLSOptions(options, net.isIP(host) ? undefined : host));
            break;
          default:
            throw new ERR_HTTP2_UNSUPPORTED_PROTOCOL(protocol);
        }
      }

      const session = new ClientHttp2Session(options, socket);

      session[kAuthority] = `${options.servername || host}:${port}`;
      session[kProtocol] = protocol;
      session[kMaxOriginSetSize] = maxOriginSetSize;

      if (typeof listener === 'function')
        session.once('connect', listener);

      return session;
    }

    ObjectDefineProperty(connect, promisify.custom, {
      __proto__: null,
      value: assignFunctionName('connect', function(authority, options) {
        return new Promise((resolve, reject) => {
          const server = connect(authority, options, () => {
            server.removeListener('error', reject);
            return resolve(server);
          });

          server.once('error', reject);
        });
      }),
    });

    function createSecureServer(options, handler) {
      return new Http2SecureServer(options, handler);
    }

    function createServer(options, handler) {
      if (typeof options === 'function') {
        handler = options;
        options = kEmptyObject;
      }
      return new Http2Server(options, handler);
    }

    function getPackedSettings(settings) {
      assertIsObject(settings, 'settings');
      validateSettings(settings);
      updateSettingsBuffer({ ...settings });
      return binding.packSettings();
    }

    function getUnpackedSettings(buf, options = kEmptyObject) {
      if (!isArrayBufferView(buf) || buf.length === undefined) {
        throw new ERR_INVALID_ARG_TYPE('buf',
                                       ['Buffer', 'TypedArray'], buf);
      }
      if (buf.length % 6 !== 0)
        throw new ERR_HTTP2_INVALID_PACKED_SETTINGS_LENGTH();
      const settings = {};
      let offset = 0;
      while (offset < buf.length) {
        const id = readUInt16BE(buf, offset);
        offset += 2;
        const value = readUInt32BE(buf, offset);
        switch (id) {
          case NGHTTP2_SETTINGS_HEADER_TABLE_SIZE:
            settings.headerTableSize = value;
            break;
          case NGHTTP2_SETTINGS_ENABLE_PUSH:
            settings.enablePush = value !== 0;
            break;
          case NGHTTP2_SETTINGS_MAX_CONCURRENT_STREAMS:
            settings.maxConcurrentStreams = value;
            break;
          case NGHTTP2_SETTINGS_INITIAL_WINDOW_SIZE:
            settings.initialWindowSize = value;
            break;
          case NGHTTP2_SETTINGS_MAX_FRAME_SIZE:
            settings.maxFrameSize = value;
            break;
          case NGHTTP2_SETTINGS_MAX_HEADER_LIST_SIZE:
            settings.maxHeaderListSize = settings.maxHeaderSize = value;
            break;
          case NGHTTP2_SETTINGS_ENABLE_CONNECT_PROTOCOL:
            settings.enableConnectProtocol = value !== 0;
            break;
          default:
            settings.customSettings ||= {};
            settings.customSettings[id] = value;
        }
        offset += 4;
      }

      if (options != null && options.validate)
        validateSettings(settings);

      return settings;
    }

    function performServerHandshake(socket, options = kEmptyObject) {
      options = initializeOptions(options);
      return new ServerHttp2Session(options, socket, undefined);
    }

    binding.setCallbackFunctions(
      onSessionInternalError,
      onPriority,
      onSettings,
      onPing,
      onSessionHeaders,
      onFrameError,
      onGoawayData,
      onAltSvc,
      onOrigin,
      onStreamTrailers,
      onStreamClose,
    );

    module.exports = {
      connect,
      constants,
      createServer,
      createSecureServer,
      getDefaultSettings,
      getPackedSettings,
      getUnpackedSettings,
      performServerHandshake,
      sensitiveHeaders: kSensitiveHeaders,
      Http2Session,
      Http2Stream,
      ServerHttp2Session,
      Http2ServerRequest,
      Http2ServerResponse,
    };
  },

  "internal/http2/compat": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayIsArray,
      Boolean,
      ObjectAssign,
      ObjectHasOwn,
      ObjectKeys,
      Proxy,
      ReflectGetPrototypeOf,
      Symbol,
    } = primordials;

    const assert = require('internal/assert');
    const Stream = require('stream');
    const { Readable } = Stream;
    const {
      constants: {
        HTTP2_HEADER_AUTHORITY,
        HTTP2_HEADER_CONNECTION,
        HTTP2_HEADER_METHOD,
        HTTP2_HEADER_PATH,
        HTTP2_HEADER_SCHEME,
        HTTP2_HEADER_STATUS,

        HTTP_STATUS_CONTINUE,
        HTTP_STATUS_EARLY_HINTS,
        HTTP_STATUS_EXPECTATION_FAILED,
        HTTP_STATUS_METHOD_NOT_ALLOWED,
        HTTP_STATUS_OK,
      },
    } = internalBinding('http2');
    const {
      codes: {
        ERR_HTTP2_HEADERS_SENT,
        ERR_HTTP2_INFO_STATUS_NOT_ALLOWED,
        ERR_HTTP2_INVALID_HEADER_VALUE,
        ERR_HTTP2_INVALID_STREAM,
        ERR_HTTP2_NO_SOCKET_MANIPULATION,
        ERR_HTTP2_PSEUDOHEADER_NOT_ALLOWED,
        ERR_HTTP2_STATUS_INVALID,
        ERR_INVALID_ARG_VALUE,
        ERR_INVALID_HTTP_TOKEN,
        ERR_STREAM_WRITE_AFTER_END,
      },
      hideStackFrames,
    } = require('internal/errors');
    const {
      validateFunction,
      validateString,
      validateLinkHeaderValue,
      validateObject,
    } = require('internal/validators');
    const {
      kSocket,
      kRequest,
      kProxySocket,
      assertValidPseudoHeader,
      getAuthority,
    } = require('internal/http2/util');
    const { _checkIsHttpToken: checkIsHttpToken } = require('_http_common');

    const kBeginSend = Symbol('begin-send');
    const kState = Symbol('state');
    const kStream = Symbol('stream');
    const kResponse = Symbol('response');
    const kHeaders = Symbol('headers');
    const kRawHeaders = Symbol('rawHeaders');
    const kTrailers = Symbol('trailers');
    const kRawTrailers = Symbol('rawTrailers');
    const kSetHeader = Symbol('setHeader');
    const kAppendHeader = Symbol('appendHeader');
    const kAborted = Symbol('aborted');

    let statusMessageWarned = false;
    let statusConnectionHeaderWarned = false;

    const assertValidHeader = hideStackFrames((name, value) => {
      if (name === '' ||
          typeof name !== 'string' ||
          name.includes(' ')) {
        throw new ERR_INVALID_HTTP_TOKEN.HideStackFramesError('Header name', name);
      }
      if (isPseudoHeader(name)) {
        throw new ERR_HTTP2_PSEUDOHEADER_NOT_ALLOWED.HideStackFramesError();
      }
      if (value === undefined || value === null) {
        throw new ERR_HTTP2_INVALID_HEADER_VALUE.HideStackFramesError(value, name);
      }
      if (!isConnectionHeaderAllowed(name, value)) {
        connectionHeaderMessageWarn();
      }
    });

    function isPseudoHeader(name) {
      switch (name) {
        case HTTP2_HEADER_STATUS:
        case HTTP2_HEADER_METHOD:
        case HTTP2_HEADER_PATH:
        case HTTP2_HEADER_AUTHORITY:
        case HTTP2_HEADER_SCHEME:
          return true;
        default:
          return false;
      }
    }

    function statusMessageWarn() {
      if (statusMessageWarned === false) {
        process.emitWarning(
          'Status message is not supported by HTTP/2 (RFC7540 8.1.2.4)',
          'UnsupportedWarning',
        );
        statusMessageWarned = true;
      }
    }

    function isConnectionHeaderAllowed(name, value) {
      return name !== HTTP2_HEADER_CONNECTION ||
             value === 'trailers';
    }

    function connectionHeaderMessageWarn() {
      if (statusConnectionHeaderWarned === false) {
        process.emitWarning(
          'The provided connection header is not valid, ' +
          'the value will be dropped from the header and ' +
          'will never be in use.',
          'UnsupportedWarning',
        );
        statusConnectionHeaderWarned = true;
      }
    }

    function onStreamData(chunk) {
      const request = this[kRequest];
      if (request !== undefined && !request.push(chunk))
        this.pause();
    }

    function onStreamTrailers(trailers, flags, rawTrailers) {
      const request = this[kRequest];
      if (request !== undefined) {
        ObjectAssign(request[kTrailers], trailers);
        request[kRawTrailers].push(...rawTrailers);
      }
    }

    function onStreamEnd() {

      const request = this[kRequest];
      if (request !== undefined)
        this[kRequest].push(null);
    }

    function onStreamError(error) {

    }

    function onRequestPause() {
      this[kStream].pause();
    }

    function onRequestResume() {
      this[kStream].resume();
    }

    function onStreamDrain() {
      const response = this[kResponse];
      if (response !== undefined)
        response.emit('drain');
    }

    function onStreamAbortedRequest() {
      const request = this[kRequest];
      if (request !== undefined && request[kState].closed === false) {
        request[kAborted] = true;
        request.emit('aborted');
      }
    }

    function onStreamAbortedResponse() {

    }

    function resumeStream(stream) {
      stream.resume();
    }

    const proxySocketHandler = {
      has(stream, prop) {
        const ref = stream.session !== undefined ? stream.session[kSocket] : stream;
        return (prop in stream) || (prop in ref);
      },

      get(stream, prop) {
        switch (prop) {
          case 'on':
          case 'once':
          case 'end':
          case 'emit':
          case 'destroy':
            return stream[prop].bind(stream);
          case 'writable':
          case 'destroyed':
            return stream[prop];
          case 'readable': {
            if (stream.destroyed)
              return false;
            const request = stream[kRequest];
            return request ? request.readable : stream.readable;
          }
          case 'setTimeout': {
            const session = stream.session;
            if (session !== undefined)
              return session.setTimeout.bind(session);
            return stream.setTimeout.bind(stream);
          }
          case 'write':
          case 'read':
          case 'pause':
          case 'resume':
            throw new ERR_HTTP2_NO_SOCKET_MANIPULATION();
          default: {
            const ref = stream.session !== undefined ?
              stream.session[kSocket] : stream;
            const value = ref[prop];
            return typeof value === 'function' ?
              value.bind(ref) :
              value;
          }
        }
      },
      getPrototypeOf(stream) {
        if (stream.session !== undefined)
          return ReflectGetPrototypeOf(stream.session[kSocket]);
        return ReflectGetPrototypeOf(stream);
      },
      set(stream, prop, value) {
        switch (prop) {
          case 'writable':
          case 'readable':
          case 'destroyed':
          case 'on':
          case 'once':
          case 'end':
          case 'emit':
          case 'destroy':
            stream[prop] = value;
            return true;
          case 'setTimeout': {
            const session = stream.session;
            if (session !== undefined)
              session.setTimeout = value;
            else
              stream.setTimeout = value;
            return true;
          }
          case 'write':
          case 'read':
          case 'pause':
          case 'resume':
            throw new ERR_HTTP2_NO_SOCKET_MANIPULATION();
          default: {
            const ref = stream.session !== undefined ?
              stream.session[kSocket] : stream;
            ref[prop] = value;
            return true;
          }
        }
      },
    };

    function onStreamCloseRequest() {
      const req = this[kRequest];

      if (req === undefined)
        return;

      const state = req[kState];
      state.closed = true;

      req.push(null);

      if (!state.didRead && !req._readableState.resumeScheduled)
        req.resume();

      this[kProxySocket] = null;
      this[kRequest] = undefined;

      req.emit('close');
    }

    function onStreamTimeoutRequest() {
      this[kRequest].emit('timeout');
    }

    function onStreamTimeoutResponse() {
      this[kResponse].emit('timeout');
    }

    class Http2ServerRequest extends Readable {
      constructor(stream, headers, options, rawHeaders) {
        super({ autoDestroy: false, ...options });
        this[kState] = {
          closed: false,
          didRead: false,
        };

        this[kHeaders] = headers;
        this[kRawHeaders] = rawHeaders;
        this[kTrailers] = {};
        this[kRawTrailers] = [];
        this[kStream] = stream;
        this[kAborted] = false;
        stream[kProxySocket] = null;
        stream[kRequest] = this;

        stream.on('trailers', onStreamTrailers);
        stream.on('end', onStreamEnd);
        stream.on('error', onStreamError);
        stream.on('aborted', onStreamAbortedRequest);
        stream.on('close', onStreamCloseRequest);
        stream.on('timeout', onStreamTimeoutRequest);
        this.on('pause', onRequestPause);
        this.on('resume', onRequestResume);
      }

      get aborted() {
        return this[kAborted];
      }

      get complete() {
        return this[kAborted] ||
               this.readableEnded ||
               this[kState].closed ||
               this[kStream].destroyed;
      }

      get stream() {
        return this[kStream];
      }

      get headers() {
        return this[kHeaders];
      }

      get rawHeaders() {
        return this[kRawHeaders];
      }

      get trailers() {
        return this[kTrailers];
      }

      get rawTrailers() {
        return this[kRawTrailers];
      }

      get httpVersionMajor() {
        return 2;
      }

      get httpVersionMinor() {
        return 0;
      }

      get httpVersion() {
        return '2.0';
      }

      get socket() {
        const stream = this[kStream];
        const proxySocket = stream[kProxySocket];
        if (proxySocket === null)
          return stream[kProxySocket] = new Proxy(stream, proxySocketHandler);
        return proxySocket;
      }

      get connection() {
        return this.socket;
      }

      _read(nread) {
        const state = this[kState];
        assert(!state.closed);
        if (!state.didRead) {
          state.didRead = true;
          this[kStream].on('data', onStreamData);
        } else {
          process.nextTick(resumeStream, this[kStream]);
        }
      }

      get method() {
        return this[kHeaders][HTTP2_HEADER_METHOD];
      }

      set method(method) {
        validateString(method, 'method');
        if (method.trim() === '')
          throw new ERR_INVALID_ARG_VALUE('method', method);

        this[kHeaders][HTTP2_HEADER_METHOD] = method;
      }

      get authority() {
        return getAuthority(this[kHeaders]);
      }

      get scheme() {
        return this[kHeaders][HTTP2_HEADER_SCHEME];
      }

      get url() {
        return this[kHeaders][HTTP2_HEADER_PATH];
      }

      set url(url) {
        this[kHeaders][HTTP2_HEADER_PATH] = url;
      }

      setTimeout(msecs, callback) {
        if (!this[kState].closed)
          this[kStream].setTimeout(msecs, callback);
        return this;
      }
    }

    function onStreamTrailersReady() {
      this.sendTrailers(this[kResponse][kTrailers]);
    }

    function onStreamCloseResponse() {
      const res = this[kResponse];

      if (res === undefined)
        return;

      const state = res[kState];

      if (this.headRequest !== state.headRequest)
        return;

      state.closed = true;

      this[kProxySocket] = null;

      this.removeListener('wantTrailers', onStreamTrailersReady);
      this[kResponse] = undefined;

      res.emit('finish');
      res.emit('close');
    }

    class Http2ServerResponse extends Stream {
      constructor(stream, options) {
        super(options);
        this[kState] = {
          closed: false,
          ending: false,
          destroyed: false,
          headRequest: false,
          sendDate: true,
          statusCode: HTTP_STATUS_OK,
        };
        this[kHeaders] = { __proto__: null };
        this[kTrailers] = { __proto__: null };
        this[kStream] = stream;
        stream[kProxySocket] = null;
        stream[kResponse] = this;
        this.writable = true;
        this.req = stream[kRequest];
        stream.on('drain', onStreamDrain);
        stream.on('aborted', onStreamAbortedResponse);
        stream.on('close', onStreamCloseResponse);
        stream.on('wantTrailers', onStreamTrailersReady);
        stream.on('timeout', onStreamTimeoutResponse);
      }

      get _header() {
        return this.headersSent;
      }

      get writableEnded() {
        const state = this[kState];
        return state.ending;
      }

      get finished() {
        const state = this[kState];
        return state.ending;
      }

      get socket() {

        if (this[kState].closed)
          return undefined;

        const stream = this[kStream];
        const proxySocket = stream[kProxySocket];
        if (proxySocket === null)
          return stream[kProxySocket] = new Proxy(stream, proxySocketHandler);
        return proxySocket;
      }

      get connection() {
        return this.socket;
      }

      get stream() {
        return this[kStream];
      }

      get headersSent() {
        return this[kStream].headersSent;
      }

      get sendDate() {
        return this[kState].sendDate;
      }

      set sendDate(bool) {
        this[kState].sendDate = Boolean(bool);
      }

      get statusCode() {
        return this[kState].statusCode;
      }

      get writableCorked() {
        return this[kStream].writableCorked;
      }

      get writableHighWaterMark() {
        return this[kStream].writableHighWaterMark;
      }

      get writableObjectMode() {
        return this[kStream].writableObjectMode;
      }

      get writableFinished() {
        return this[kStream].writableFinished;
      }

      get writableLength() {
        return this[kStream].writableLength;
      }

      get writableNeedDrain() {
        return this[kStream].writableNeedDrain;
      }

      set statusCode(code) {
        code |= 0;
        if (code >= 100 && code < 200)
          throw new ERR_HTTP2_INFO_STATUS_NOT_ALLOWED();
        if (code < 100 || code > 599)
          throw new ERR_HTTP2_STATUS_INVALID(code);
        this[kState].statusCode = code;
      }

      setTrailer(name, value) {
        validateString(name, 'name');
        name = name.trim().toLowerCase();
        assertValidHeader(name, value);
        this[kTrailers][name] = value;
      }

      addTrailers(headers) {
        const keys = ObjectKeys(headers);
        let key = '';
        for (let i = 0; i < keys.length; i++) {
          key = keys[i];
          this.setTrailer(key, headers[key]);
        }
      }

      getHeader(name) {
        validateString(name, 'name');
        name = name.trim().toLowerCase();
        return this[kHeaders][name];
      }

      getHeaderNames() {
        return ObjectKeys(this[kHeaders]);
      }

      getHeaders() {
        const headers = { __proto__: null };
        return ObjectAssign(headers, this[kHeaders]);
      }

      hasHeader(name) {
        validateString(name, 'name');
        name = name.trim().toLowerCase();
        return ObjectHasOwn(this[kHeaders], name);
      }

      removeHeader(name) {
        validateString(name, 'name');
        if (this[kStream].headersSent)
          throw new ERR_HTTP2_HEADERS_SENT();

        name = name.trim().toLowerCase();

        if (name === 'date') {
          this[kState].sendDate = false;

          return;
        }

        delete this[kHeaders][name];
      }

      setHeader(name, value) {
        validateString(name, 'name');
        if (this[kStream].headersSent)
          throw new ERR_HTTP2_HEADERS_SENT();

        this[kSetHeader](name, value);
      }

      [kSetHeader](name, value) {
        name = name.trim().toLowerCase();
        assertValidHeader(name, value);

        if (!isConnectionHeaderAllowed(name, value)) {
          return;
        }

        if (name[0] === ':')
          assertValidPseudoHeader(name);
        else if (!checkIsHttpToken(name))
          this.destroy(new ERR_INVALID_HTTP_TOKEN('Header name', name));

        this[kHeaders][name] = value;
      }

      appendHeader(name, value) {
        validateString(name, 'name');
        if (this[kStream].headersSent)
          throw new ERR_HTTP2_HEADERS_SENT();

        this[kAppendHeader](name, value);
      }

      [kAppendHeader](name, value) {
        name = name.trim().toLowerCase();
        assertValidHeader(name, value);

        if (!isConnectionHeaderAllowed(name, value)) {
          return;
        }

        if (name[0] === ':')
          assertValidPseudoHeader(name);
        else if (!checkIsHttpToken(name))
          this.destroy(new ERR_INVALID_HTTP_TOKEN('Header name', name));

        const headers = this[kHeaders];
        if (headers === null || !headers[name]) {
          return this.setHeader(name, value);
        }

        if (!ArrayIsArray(headers[name])) {
          headers[name] = [headers[name]];
        }

        const existingValues = headers[name];
        if (ArrayIsArray(value)) {
          for (let i = 0, length = value.length; i < length; i++) {
            existingValues.push(value[i]);
          }
        } else {
          existingValues.push(value);
        }
      }

      get statusMessage() {
        statusMessageWarn();

        return '';
      }

      set statusMessage(msg) {
        statusMessageWarn();
      }

      flushHeaders() {
        const state = this[kState];
        if (!state.closed && !this[kStream].headersSent)
          this.writeHead(state.statusCode);
      }

      writeHead(statusCode, statusMessage, headers) {
        const state = this[kState];

        if (state.closed || this.stream.destroyed || this.stream.closed)
          return this;
        if (this[kStream].headersSent)
          throw new ERR_HTTP2_HEADERS_SENT();

        if (typeof statusMessage === 'string')
          statusMessageWarn();

        if (headers === undefined && typeof statusMessage === 'object')
          headers = statusMessage;

        let i;
        if (ArrayIsArray(headers)) {
          if (this[kHeaders]) {

            if (headers.length && ArrayIsArray(headers[0])) {
              for (let n = 0; n < headers.length; n += 1) {
                const key = headers[n + 0][0];
                this.removeHeader(key);
              }
            } else {
              for (let n = 0; n < headers.length; n += 2) {
                const key = headers[n + 0];
                this.removeHeader(key);
              }
            }
          }

          if (headers.length && ArrayIsArray(headers[0])) {
            for (i = 0; i < headers.length; i++) {
              const header = headers[i];
              this[kAppendHeader](header[0], header[1]);
            }
          } else {
            if (headers.length % 2 !== 0) {
              throw new ERR_INVALID_ARG_VALUE('headers', headers);
            }

            for (i = 0; i < headers.length; i += 2) {
              this[kAppendHeader](headers[i], headers[i + 1]);
            }
          }
        } else if (typeof headers === 'object') {
          const keys = ObjectKeys(headers);
          let key = '';
          for (i = 0; i < keys.length; i++) {
            key = keys[i];
            this[kSetHeader](key, headers[key]);
          }
        }

        state.statusCode = statusCode;
        this[kBeginSend]();

        return this;
      }

      cork() {
        this[kStream].cork();
      }

      uncork() {
        this[kStream].uncork();
      }

      write(chunk, encoding, cb) {
        const state = this[kState];

        if (typeof encoding === 'function') {
          cb = encoding;
          encoding = 'utf8';
        }

        let err;
        if (state.ending) {
          err = new ERR_STREAM_WRITE_AFTER_END();
        } else if (state.closed) {
          err = new ERR_HTTP2_INVALID_STREAM();
        } else if (state.destroyed) {
          return false;
        }

        if (err) {
          if (typeof cb === 'function')
            process.nextTick(cb, err);
          this.destroy(err);
          return false;
        }

        const stream = this[kStream];
        if (!stream.headersSent)
          this.writeHead(state.statusCode);
        return stream.write(chunk, encoding, cb);
      }

      end(chunk, encoding, cb) {
        const stream = this[kStream];
        const state = this[kState];

        if (typeof chunk === 'function') {
          cb = chunk;
          chunk = null;
        } else if (typeof encoding === 'function') {
          cb = encoding;
          encoding = 'utf8';
        }

        if ((state.closed || state.ending) &&
            state.headRequest === stream.headRequest) {
          if (typeof cb === 'function') {
            process.nextTick(cb);
          }
          return this;
        }

        if (chunk !== null && chunk !== undefined)
          this.write(chunk, encoding);

        state.headRequest = stream.headRequest;
        state.ending = true;

        if (typeof cb === 'function') {
          if (stream.writableEnded)
            this.once('finish', cb);
          else
            stream.once('finish', cb);
        }

        if (!stream.headersSent)
          this.writeHead(this[kState].statusCode);

        if (this[kState].closed || stream.destroyed)
          onStreamCloseResponse.call(stream);
        else
          stream.end();

        return this;
      }

      destroy(err) {
        if (this[kState].destroyed)
          return;

        this[kState].destroyed = true;
        this[kStream].destroy(err);
      }

      setTimeout(msecs, callback) {
        if (this[kState].closed)
          return;
        this[kStream].setTimeout(msecs, callback);
      }

      createPushResponse(headers, callback) {
        validateFunction(callback, 'callback');
        if (this[kState].closed) {
          process.nextTick(callback, new ERR_HTTP2_INVALID_STREAM());
          return;
        }
        this[kStream].pushStream(headers, {}, (err, stream, headers, options) => {
          if (err) {
            callback(err);
            return;
          }
          callback(null, new Http2ServerResponse(stream));
        });
      }

      [kBeginSend]() {
        const state = this[kState];
        const headers = this[kHeaders];
        headers[HTTP2_HEADER_STATUS] = state.statusCode;
        const options = {
          endStream: state.ending,
          waitForTrailers: true,
          sendDate: state.sendDate,
        };
        this[kStream].respond(headers, options);
      }

      writeInformation(statusCode, headers) {
        if (typeof statusCode !== 'number' ||
            statusCode < 100 || statusCode > 199) {
          throw new ERR_HTTP2_STATUS_INVALID(statusCode);
        }
        if (statusCode === 101) {
          throw new ERR_HTTP2_STATUS_INVALID(statusCode);
        }

        const stream = this[kStream];

        if (stream.headersSent || this[kState].closed)
          return false;

        const outHeaders = { __proto__: null };
        if (headers !== undefined && headers !== null) {
          validateObject(headers, 'headers');
          const keys = ObjectKeys(headers);
          for (let i = 0; i < keys.length; i++) {
            outHeaders[keys[i]] = headers[keys[i]];
          }
        }
        outHeaders[HTTP2_HEADER_STATUS] = statusCode;

        stream.additionalHeaders(outHeaders);
        return true;
      }

      writeContinue() {
        return this.writeInformation(HTTP_STATUS_CONTINUE);
      }

      writeEarlyHints(hints) {
        validateObject(hints, 'hints');

        const headers = { __proto__: null };

        const linkHeaderValue = validateLinkHeaderValue(hints.link);

        for (const key of ObjectKeys(hints)) {
          if (key !== 'link') {
            const name = key.trim().toLowerCase();
            assertValidHeader(name, hints[key]);
            if (!checkIsHttpToken(name))
              throw new ERR_INVALID_HTTP_TOKEN('Header name', name);
            headers[name] = hints[key];
          }
        }

        if (linkHeaderValue.length === 0) {
          return false;
        }

        headers.Link = linkHeaderValue;

        return this.writeInformation(HTTP_STATUS_EARLY_HINTS, headers);
      }
    }

    function onServerStream(ServerRequest, ServerResponse,
                            stream, headers, flags, rawHeaders) {
      const server = this;
      const request = new ServerRequest(stream, headers, undefined, rawHeaders);
      const response = new ServerResponse(stream);

      const method = headers[HTTP2_HEADER_METHOD];
      if (method === 'CONNECT') {
        if (!server.emit('connect', request, response)) {
          response.statusCode = HTTP_STATUS_METHOD_NOT_ALLOWED;
          response.end();
        }
        return;
      }

      if (headers.expect !== undefined) {
        if (headers.expect === '100-continue') {
          if (server.listenerCount('checkContinue')) {
            server.emit('checkContinue', request, response);
          } else {
            response.writeContinue();
            server.emit('request', request, response);
          }
        } else if (server.listenerCount('checkExpectation')) {
          server.emit('checkExpectation', request, response);
        } else {
          response.statusCode = HTTP_STATUS_EXPECTATION_FAILED;
          response.end();
        }
        return;
      }

      server.emit('request', request, response);
    }

    module.exports = {
      onServerStream,
      Http2ServerRequest,
      Http2ServerResponse,
    };
  },

  "internal/http2/util": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayIsArray,
      Error,
      MathMax,
      Number,
      NumberIsNaN,
      ObjectAssign,
      ObjectKeys,
      SafeSet,
      String,
      StringFromCharCode,
      Symbol,
    } = primordials;

    const {
      _checkIsHttpToken: checkIsHttpToken,
    } = require('_http_common');

    const binding = internalBinding('http2');
    const {
      codes: {
        ERR_HTTP2_CONNECT_AUTHORITY,
        ERR_HTTP2_CONNECT_PATH,
        ERR_HTTP2_CONNECT_SCHEME,
        ERR_HTTP2_HEADER_SINGLE_VALUE,
        ERR_HTTP2_INVALID_CONNECTION_HEADERS,
        ERR_HTTP2_INVALID_PSEUDOHEADER: { HideStackFramesError: ERR_HTTP2_INVALID_PSEUDOHEADER },
        ERR_HTTP2_INVALID_SETTING_VALUE,
        ERR_HTTP2_TOO_MANY_CUSTOM_SETTINGS,
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_HTTP_TOKEN,
      },
      getMessage,
      hideStackFrames,
      kIsNodeError,
    } = require('internal/errors');

    const kAuthority = Symbol('authority');
    const kSensitiveHeaders = Symbol('sensitiveHeaders');
    const kStrictSingleValueFields = Symbol('strictSingleValueFields');
    const kSocket = Symbol('socket');
    const kProtocol = Symbol('protocol');
    const kProxySocket = Symbol('proxySocket');
    const kRequest = Symbol('request');

    const {
      NGHTTP2_NV_FLAG_NONE,
      NGHTTP2_NV_FLAG_NO_INDEX,
      NGHTTP2_SESSION_CLIENT,
      NGHTTP2_SESSION_SERVER,

      HTTP2_HEADER_STATUS,
      HTTP2_HEADER_METHOD,
      HTTP2_HEADER_AUTHORITY,
      HTTP2_HEADER_SCHEME,
      HTTP2_HEADER_PATH,
      HTTP2_HEADER_PROTOCOL,
      HTTP2_HEADER_ACCESS_CONTROL_ALLOW_CREDENTIALS,
      HTTP2_HEADER_ACCESS_CONTROL_MAX_AGE,
      HTTP2_HEADER_ACCESS_CONTROL_REQUEST_METHOD,
      HTTP2_HEADER_AGE,
      HTTP2_HEADER_AUTHORIZATION,
      HTTP2_HEADER_CONTENT_ENCODING,
      HTTP2_HEADER_CONTENT_LANGUAGE,
      HTTP2_HEADER_CONTENT_LENGTH,
      HTTP2_HEADER_CONTENT_LOCATION,
      HTTP2_HEADER_CONTENT_MD5,
      HTTP2_HEADER_CONTENT_RANGE,
      HTTP2_HEADER_CONTENT_TYPE,
      HTTP2_HEADER_COOKIE,
      HTTP2_HEADER_DATE,
      HTTP2_HEADER_DNT,
      HTTP2_HEADER_ETAG,
      HTTP2_HEADER_EXPIRES,
      HTTP2_HEADER_FROM,
      HTTP2_HEADER_HOST,
      HTTP2_HEADER_IF_MATCH,
      HTTP2_HEADER_IF_NONE_MATCH,
      HTTP2_HEADER_IF_MODIFIED_SINCE,
      HTTP2_HEADER_IF_RANGE,
      HTTP2_HEADER_IF_UNMODIFIED_SINCE,
      HTTP2_HEADER_LAST_MODIFIED,
      HTTP2_HEADER_LOCATION,
      HTTP2_HEADER_MAX_FORWARDS,
      HTTP2_HEADER_PROXY_AUTHORIZATION,
      HTTP2_HEADER_RANGE,
      HTTP2_HEADER_REFERER,
      HTTP2_HEADER_RETRY_AFTER,
      HTTP2_HEADER_SET_COOKIE,
      HTTP2_HEADER_TK,
      HTTP2_HEADER_UPGRADE_INSECURE_REQUESTS,
      HTTP2_HEADER_USER_AGENT,
      HTTP2_HEADER_X_CONTENT_TYPE_OPTIONS,

      HTTP2_HEADER_CONNECTION,
      HTTP2_HEADER_UPGRADE,
      HTTP2_HEADER_HTTP2_SETTINGS,
      HTTP2_HEADER_TE,
      HTTP2_HEADER_TRANSFER_ENCODING,
      HTTP2_HEADER_KEEP_ALIVE,
      HTTP2_HEADER_PROXY_CONNECTION,

      HTTP2_METHOD_CONNECT,
      HTTP2_METHOD_DELETE,
      HTTP2_METHOD_GET,
      HTTP2_METHOD_HEAD,
    } = binding.constants;

    const kValidPseudoHeaders = new SafeSet([
      HTTP2_HEADER_STATUS,
      HTTP2_HEADER_METHOD,
      HTTP2_HEADER_AUTHORITY,
      HTTP2_HEADER_SCHEME,
      HTTP2_HEADER_PATH,
      HTTP2_HEADER_PROTOCOL,
    ]);

    const kSingleValueFields = new SafeSet([
      HTTP2_HEADER_STATUS,
      HTTP2_HEADER_METHOD,
      HTTP2_HEADER_AUTHORITY,
      HTTP2_HEADER_SCHEME,
      HTTP2_HEADER_PATH,
      HTTP2_HEADER_PROTOCOL,
      HTTP2_HEADER_ACCESS_CONTROL_ALLOW_CREDENTIALS,
      HTTP2_HEADER_ACCESS_CONTROL_MAX_AGE,
      HTTP2_HEADER_ACCESS_CONTROL_REQUEST_METHOD,
      HTTP2_HEADER_AGE,
      HTTP2_HEADER_AUTHORIZATION,
      HTTP2_HEADER_CONTENT_ENCODING,
      HTTP2_HEADER_CONTENT_LANGUAGE,
      HTTP2_HEADER_CONTENT_LENGTH,
      HTTP2_HEADER_CONTENT_LOCATION,
      HTTP2_HEADER_CONTENT_MD5,
      HTTP2_HEADER_CONTENT_RANGE,
      HTTP2_HEADER_CONTENT_TYPE,
      HTTP2_HEADER_DATE,
      HTTP2_HEADER_DNT,
      HTTP2_HEADER_ETAG,
      HTTP2_HEADER_EXPIRES,
      HTTP2_HEADER_FROM,
      HTTP2_HEADER_HOST,
      HTTP2_HEADER_IF_MATCH,
      HTTP2_HEADER_IF_MODIFIED_SINCE,
      HTTP2_HEADER_IF_NONE_MATCH,
      HTTP2_HEADER_IF_RANGE,
      HTTP2_HEADER_IF_UNMODIFIED_SINCE,
      HTTP2_HEADER_LAST_MODIFIED,
      HTTP2_HEADER_LOCATION,
      HTTP2_HEADER_MAX_FORWARDS,
      HTTP2_HEADER_PROXY_AUTHORIZATION,
      HTTP2_HEADER_RANGE,
      HTTP2_HEADER_REFERER,
      HTTP2_HEADER_RETRY_AFTER,
      HTTP2_HEADER_TK,
      HTTP2_HEADER_UPGRADE_INSECURE_REQUESTS,
      HTTP2_HEADER_USER_AGENT,
      HTTP2_HEADER_X_CONTENT_TYPE_OPTIONS,
    ]);

    const kNoPayloadMethods = new SafeSet([
      HTTP2_METHOD_DELETE,
      HTTP2_METHOD_GET,
      HTTP2_METHOD_HEAD,
    ]);

    const { settingsBuffer, optionsBuffer } = binding;

    const { sessionState, streamState } = binding;

    const IDX_SETTINGS_HEADER_TABLE_SIZE = 0;
    const IDX_SETTINGS_ENABLE_PUSH = 1;
    const IDX_SETTINGS_INITIAL_WINDOW_SIZE = 2;
    const IDX_SETTINGS_MAX_FRAME_SIZE = 3;
    const IDX_SETTINGS_MAX_CONCURRENT_STREAMS = 4;
    const IDX_SETTINGS_MAX_HEADER_LIST_SIZE = 5;
    const IDX_SETTINGS_ENABLE_CONNECT_PROTOCOL = 6;
    const IDX_SETTINGS_FLAGS = 7;

    const MAX_ADDITIONAL_SETTINGS = 10;

    const IDX_SESSION_STATE_EFFECTIVE_LOCAL_WINDOW_SIZE = 0;
    const IDX_SESSION_STATE_EFFECTIVE_RECV_DATA_LENGTH = 1;
    const IDX_SESSION_STATE_NEXT_STREAM_ID = 2;
    const IDX_SESSION_STATE_LOCAL_WINDOW_SIZE = 3;
    const IDX_SESSION_STATE_LAST_PROC_STREAM_ID = 4;
    const IDX_SESSION_STATE_REMOTE_WINDOW_SIZE = 5;
    const IDX_SESSION_STATE_OUTBOUND_QUEUE_SIZE = 6;
    const IDX_SESSION_STATE_HD_DEFLATE_DYNAMIC_TABLE_SIZE = 7;
    const IDX_SESSION_STATE_HD_INFLATE_DYNAMIC_TABLE_SIZE = 8;
    const IDX_STREAM_STATE = 0;
    const IDX_STREAM_STATE_WEIGHT = 1;
    const IDX_STREAM_STATE_SUM_DEPENDENCY_WEIGHT = 2;
    const IDX_STREAM_STATE_LOCAL_CLOSE = 3;
    const IDX_STREAM_STATE_REMOTE_CLOSE = 4;
    const IDX_STREAM_STATE_LOCAL_WINDOW_SIZE = 5;

    const IDX_OPTIONS_MAX_DEFLATE_DYNAMIC_TABLE_SIZE = 0;
    const IDX_OPTIONS_MAX_RESERVED_REMOTE_STREAMS = 1;
    const IDX_OPTIONS_MAX_SEND_HEADER_BLOCK_LENGTH = 2;
    const IDX_OPTIONS_PEER_MAX_CONCURRENT_STREAMS = 3;
    const IDX_OPTIONS_PADDING_STRATEGY = 4;
    const IDX_OPTIONS_MAX_HEADER_LIST_PAIRS = 5;
    const IDX_OPTIONS_MAX_OUTSTANDING_PINGS = 6;
    const IDX_OPTIONS_MAX_OUTSTANDING_SETTINGS = 7;
    const IDX_OPTIONS_MAX_SESSION_MEMORY = 8;
    const IDX_OPTIONS_MAX_SETTINGS = 9;
    const IDX_OPTIONS_STREAM_RESET_RATE = 10;
    const IDX_OPTIONS_STREAM_RESET_BURST = 11;
    const IDX_OPTIONS_STRICT_HTTP_FIELD_WHITESPACE_VALIDATION = 12;
    const IDX_OPTIONS_CONNECTION_WINDOW_SIZE = 13;
    const IDX_OPTIONS_FLAGS = 14;

    function updateOptionsBuffer(options) {
      let flags = 0;
      if (typeof options.maxDeflateDynamicTableSize === 'number') {
        flags |= (1 << IDX_OPTIONS_MAX_DEFLATE_DYNAMIC_TABLE_SIZE);
        optionsBuffer[IDX_OPTIONS_MAX_DEFLATE_DYNAMIC_TABLE_SIZE] =
          options.maxDeflateDynamicTableSize;
      }
      if (typeof options.maxReservedRemoteStreams === 'number') {
        flags |= (1 << IDX_OPTIONS_MAX_RESERVED_REMOTE_STREAMS);
        optionsBuffer[IDX_OPTIONS_MAX_RESERVED_REMOTE_STREAMS] =
          options.maxReservedRemoteStreams;
      }
      if (typeof options.maxSendHeaderBlockLength === 'number') {
        flags |= (1 << IDX_OPTIONS_MAX_SEND_HEADER_BLOCK_LENGTH);
        optionsBuffer[IDX_OPTIONS_MAX_SEND_HEADER_BLOCK_LENGTH] =
          options.maxSendHeaderBlockLength;
      }
      if (typeof options.peerMaxConcurrentStreams === 'number') {
        flags |= (1 << IDX_OPTIONS_PEER_MAX_CONCURRENT_STREAMS);
        optionsBuffer[IDX_OPTIONS_PEER_MAX_CONCURRENT_STREAMS] =
          options.peerMaxConcurrentStreams;
      }
      if (typeof options.paddingStrategy === 'number') {
        flags |= (1 << IDX_OPTIONS_PADDING_STRATEGY);
        optionsBuffer[IDX_OPTIONS_PADDING_STRATEGY] =
          options.paddingStrategy;
      }
      if (typeof options.maxHeaderListPairs === 'number') {
        flags |= (1 << IDX_OPTIONS_MAX_HEADER_LIST_PAIRS);
        optionsBuffer[IDX_OPTIONS_MAX_HEADER_LIST_PAIRS] =
          options.maxHeaderListPairs;
      }
      if (typeof options.maxOutstandingPings === 'number') {
        flags |= (1 << IDX_OPTIONS_MAX_OUTSTANDING_PINGS);
        optionsBuffer[IDX_OPTIONS_MAX_OUTSTANDING_PINGS] =
          options.maxOutstandingPings;
      }
      if (typeof options.maxOutstandingSettings === 'number') {
        flags |= (1 << IDX_OPTIONS_MAX_OUTSTANDING_SETTINGS);
        optionsBuffer[IDX_OPTIONS_MAX_OUTSTANDING_SETTINGS] =
          MathMax(1, options.maxOutstandingSettings);
      }
      if (typeof options.maxSessionMemory === 'number') {
        flags |= (1 << IDX_OPTIONS_MAX_SESSION_MEMORY);
        optionsBuffer[IDX_OPTIONS_MAX_SESSION_MEMORY] =
          MathMax(1, options.maxSessionMemory);
      }
      if (typeof options.maxSettings === 'number') {
        flags |= (1 << IDX_OPTIONS_MAX_SETTINGS);
        optionsBuffer[IDX_OPTIONS_MAX_SETTINGS] =
          MathMax(1, options.maxSettings);
      }
      if (typeof options.streamResetRate === 'number') {
        flags |= (1 << IDX_OPTIONS_STREAM_RESET_RATE);
        optionsBuffer[IDX_OPTIONS_STREAM_RESET_RATE] =
          MathMax(1, options.streamResetRate);
      }
      if (typeof options.streamResetBurst === 'number') {
        flags |= (1 << IDX_OPTIONS_STREAM_RESET_BURST);
        optionsBuffer[IDX_OPTIONS_STREAM_RESET_BURST] =
          MathMax(1, options.streamResetBurst);
      }

      if (typeof options.strictFieldWhitespaceValidation === 'boolean') {
        flags |= (1 << IDX_OPTIONS_STRICT_HTTP_FIELD_WHITESPACE_VALIDATION);
        optionsBuffer[IDX_OPTIONS_STRICT_HTTP_FIELD_WHITESPACE_VALIDATION] =
          options.strictFieldWhitespaceValidation === true ? 0 : 1;
      }
      if (typeof options.connectionWindowSize === 'number') {
        flags |= (1 << IDX_OPTIONS_CONNECTION_WINDOW_SIZE);
        optionsBuffer[IDX_OPTIONS_CONNECTION_WINDOW_SIZE] =
          options.connectionWindowSize;
      }

      optionsBuffer[IDX_OPTIONS_FLAGS] = flags;
    }

    function addCustomSettingsToObj() {
      const toRet = {};
      const num = settingsBuffer[IDX_SETTINGS_FLAGS + 1];
      for (let i = 0; i < num; i++) {
        toRet[settingsBuffer[IDX_SETTINGS_FLAGS + 1 + 2 * i + 1].toString()] =
           Number(settingsBuffer[IDX_SETTINGS_FLAGS + 1 + 2 * i + 2]);
      }
      return toRet;
    }

    function getDefaultSettings() {
      settingsBuffer[IDX_SETTINGS_FLAGS] = 0;
      settingsBuffer[IDX_SETTINGS_FLAGS + 1] = 0;
      binding.refreshDefaultSettings();
      const holder = { __proto__: null };

      const flags = settingsBuffer[IDX_SETTINGS_FLAGS];

      if ((flags & (1 << IDX_SETTINGS_HEADER_TABLE_SIZE)) ===
          (1 << IDX_SETTINGS_HEADER_TABLE_SIZE)) {
        holder.headerTableSize =
          settingsBuffer[IDX_SETTINGS_HEADER_TABLE_SIZE];
      }

      if ((flags & (1 << IDX_SETTINGS_ENABLE_PUSH)) ===
          (1 << IDX_SETTINGS_ENABLE_PUSH)) {
        holder.enablePush =
          settingsBuffer[IDX_SETTINGS_ENABLE_PUSH] === 1;
      }

      if ((flags & (1 << IDX_SETTINGS_INITIAL_WINDOW_SIZE)) ===
          (1 << IDX_SETTINGS_INITIAL_WINDOW_SIZE)) {
        holder.initialWindowSize =
          settingsBuffer[IDX_SETTINGS_INITIAL_WINDOW_SIZE];
      }

      if ((flags & (1 << IDX_SETTINGS_MAX_FRAME_SIZE)) ===
          (1 << IDX_SETTINGS_MAX_FRAME_SIZE)) {
        holder.maxFrameSize =
          settingsBuffer[IDX_SETTINGS_MAX_FRAME_SIZE];
      }

      if ((flags & (1 << IDX_SETTINGS_MAX_CONCURRENT_STREAMS)) ===
          (1 << IDX_SETTINGS_MAX_CONCURRENT_STREAMS)) {
        holder.maxConcurrentStreams =
          settingsBuffer[IDX_SETTINGS_MAX_CONCURRENT_STREAMS];
      }

      if ((flags & (1 << IDX_SETTINGS_MAX_HEADER_LIST_SIZE)) ===
          (1 << IDX_SETTINGS_MAX_HEADER_LIST_SIZE)) {
        holder.maxHeaderListSize = holder.maxHeaderSize =
          settingsBuffer[IDX_SETTINGS_MAX_HEADER_LIST_SIZE];
      }

      if ((flags & (1 << IDX_SETTINGS_ENABLE_CONNECT_PROTOCOL)) ===
          (1 << IDX_SETTINGS_ENABLE_CONNECT_PROTOCOL)) {
        holder.enableConnectProtocol =
          settingsBuffer[IDX_SETTINGS_ENABLE_CONNECT_PROTOCOL] === 1;
      }

      if (settingsBuffer[IDX_SETTINGS_FLAGS + 1]) holder.customSettings = addCustomSettingsToObj();

      return holder;
    }

    function getSettings(session, remote) {
      if (remote)
        session.remoteSettings();
      else
        session.localSettings();

      const toRet = {
        headerTableSize: settingsBuffer[IDX_SETTINGS_HEADER_TABLE_SIZE],
        enablePush: !!settingsBuffer[IDX_SETTINGS_ENABLE_PUSH],
        initialWindowSize: settingsBuffer[IDX_SETTINGS_INITIAL_WINDOW_SIZE],
        maxFrameSize: settingsBuffer[IDX_SETTINGS_MAX_FRAME_SIZE],
        maxConcurrentStreams: settingsBuffer[IDX_SETTINGS_MAX_CONCURRENT_STREAMS],
        maxHeaderListSize: settingsBuffer[IDX_SETTINGS_MAX_HEADER_LIST_SIZE],
        maxHeaderSize: settingsBuffer[IDX_SETTINGS_MAX_HEADER_LIST_SIZE],
        enableConnectProtocol:
          !!settingsBuffer[IDX_SETTINGS_ENABLE_CONNECT_PROTOCOL],
      };
      if (settingsBuffer[IDX_SETTINGS_FLAGS + 1]) toRet.customSettings = addCustomSettingsToObj();
      return toRet;
    }

    function updateSettingsBuffer(settings) {
      let flags = 0;
      let numCustomSettings = 0;

      if (typeof settings.customSettings === 'object') {
        const customSettings = settings.customSettings;
        for (const setting in customSettings) {
          const val = customSettings[setting];
          if (typeof val === 'number') {
            let set = false;
            const nsetting = Number(setting);
            if (NumberIsNaN(nsetting) ||
              typeof nsetting !== 'number' ||
              0 >= nsetting ||
              nsetting > 0xffff)
              throw new ERR_HTTP2_INVALID_SETTING_VALUE.RangeError(
                'Range Error', nsetting, 0, 0xffff);
            if (NumberIsNaN(val) ||
                typeof val !== 'number' ||
                0 >= val ||
                val > 0xffffffff)
              throw new ERR_HTTP2_INVALID_SETTING_VALUE.RangeError(
                'Range Error', val, 0, 0xffffffff);
            if (nsetting < IDX_SETTINGS_FLAGS) {
              set = true;
              switch (nsetting) {
                case IDX_SETTINGS_HEADER_TABLE_SIZE:
                  flags |= (1 << IDX_SETTINGS_HEADER_TABLE_SIZE);
                  settingsBuffer[IDX_SETTINGS_HEADER_TABLE_SIZE] =
                    val;
                  break;
                case IDX_SETTINGS_ENABLE_PUSH:
                  flags |= (1 << IDX_SETTINGS_ENABLE_PUSH);
                  settingsBuffer[IDX_SETTINGS_ENABLE_PUSH] = val;
                  break;
                case IDX_SETTINGS_INITIAL_WINDOW_SIZE:
                  flags |= (1 << IDX_SETTINGS_INITIAL_WINDOW_SIZE);
                  settingsBuffer[IDX_SETTINGS_INITIAL_WINDOW_SIZE] =
                    val;
                  break;
                case IDX_SETTINGS_MAX_FRAME_SIZE:
                  flags |= (1 << IDX_SETTINGS_MAX_FRAME_SIZE);
                  settingsBuffer[IDX_SETTINGS_MAX_FRAME_SIZE] =
                    val;
                  break;
                case IDX_SETTINGS_MAX_CONCURRENT_STREAMS:
                  flags |= (1 << IDX_SETTINGS_MAX_CONCURRENT_STREAMS);
                  settingsBuffer[IDX_SETTINGS_MAX_CONCURRENT_STREAMS] = val;
                  break;
                case IDX_SETTINGS_MAX_HEADER_LIST_SIZE:
                  flags |= (1 << IDX_SETTINGS_MAX_HEADER_LIST_SIZE);
                  settingsBuffer[IDX_SETTINGS_MAX_HEADER_LIST_SIZE] =
                    val;
                  break;
                case IDX_SETTINGS_ENABLE_CONNECT_PROTOCOL:
                  flags |= (1 << IDX_SETTINGS_ENABLE_CONNECT_PROTOCOL);
                  settingsBuffer[IDX_SETTINGS_ENABLE_CONNECT_PROTOCOL] = val;
                  break;
                default:
                  set = false;
                  break;
              }
            }
            if (!set) {
              let i = 0;
              while (i < numCustomSettings) {
                if (settingsBuffer[IDX_SETTINGS_FLAGS + 1 + 2 * i + 1] === nsetting) {
                  settingsBuffer[IDX_SETTINGS_FLAGS + 1 + 2 * i + 2] = val;
                  break;
                }
                i++;
              }
              if (i === numCustomSettings) {
                if (numCustomSettings === MAX_ADDITIONAL_SETTINGS)
                  throw new ERR_HTTP2_TOO_MANY_CUSTOM_SETTINGS();

                settingsBuffer[IDX_SETTINGS_FLAGS + 1 + 2 * numCustomSettings + 1] = nsetting;
                settingsBuffer[IDX_SETTINGS_FLAGS + 1 + 2 * numCustomSettings + 2] = val;
                numCustomSettings++;
              }
            }
          }
        }
      }
      settingsBuffer[IDX_SETTINGS_FLAGS + 1] = numCustomSettings;

      if (typeof settings.headerTableSize === 'number') {
        flags |= (1 << IDX_SETTINGS_HEADER_TABLE_SIZE);
        settingsBuffer[IDX_SETTINGS_HEADER_TABLE_SIZE] =
          settings.headerTableSize;
      }
      if (typeof settings.maxConcurrentStreams === 'number') {
        flags |= (1 << IDX_SETTINGS_MAX_CONCURRENT_STREAMS);
        settingsBuffer[IDX_SETTINGS_MAX_CONCURRENT_STREAMS] =
          settings.maxConcurrentStreams;
      }
      if (typeof settings.initialWindowSize === 'number') {
        flags |= (1 << IDX_SETTINGS_INITIAL_WINDOW_SIZE);
        settingsBuffer[IDX_SETTINGS_INITIAL_WINDOW_SIZE] =
          settings.initialWindowSize;
      }
      if (typeof settings.maxFrameSize === 'number') {
        flags |= (1 << IDX_SETTINGS_MAX_FRAME_SIZE);
        settingsBuffer[IDX_SETTINGS_MAX_FRAME_SIZE] =
          settings.maxFrameSize;
      }
      if (typeof settings.maxHeaderListSize === 'number' ||
          typeof settings.maxHeaderSize === 'number') {
        flags |= (1 << IDX_SETTINGS_MAX_HEADER_LIST_SIZE);
        if (settings.maxHeaderSize !== undefined &&
          (settings.maxHeaderSize !== settings.maxHeaderListSize)) {
          process.emitWarning(
            'settings.maxHeaderSize overwrite settings.maxHeaderListSize',
          );
          settingsBuffer[IDX_SETTINGS_MAX_HEADER_LIST_SIZE] =
            settings.maxHeaderSize;
        } else {
          settingsBuffer[IDX_SETTINGS_MAX_HEADER_LIST_SIZE] =
            settings.maxHeaderListSize;
        }
      }
      if (typeof settings.enablePush === 'boolean') {
        flags |= (1 << IDX_SETTINGS_ENABLE_PUSH);
        settingsBuffer[IDX_SETTINGS_ENABLE_PUSH] = Number(settings.enablePush);
      }
      if (typeof settings.enableConnectProtocol === 'boolean') {
        flags |= (1 << IDX_SETTINGS_ENABLE_CONNECT_PROTOCOL);
        settingsBuffer[IDX_SETTINGS_ENABLE_CONNECT_PROTOCOL] =
          Number(settings.enableConnectProtocol);
      }

      settingsBuffer[IDX_SETTINGS_FLAGS] = flags;
    }

    function remoteCustomSettingsToBuffer(remoteCustomSettings) {
      if (remoteCustomSettings.length > MAX_ADDITIONAL_SETTINGS)
        throw new ERR_HTTP2_TOO_MANY_CUSTOM_SETTINGS();
      let numCustomSettings = 0;
      for (let i = 0; i < remoteCustomSettings.length; i++) {
        const nsetting = remoteCustomSettings[i];
        if (typeof nsetting === 'number' && nsetting <= 0xffff &&
            nsetting >= 0) {
          settingsBuffer[IDX_SETTINGS_FLAGS + 1 + 2 * numCustomSettings + 1] = nsetting;
          numCustomSettings++;
        } else
          throw new ERR_HTTP2_INVALID_SETTING_VALUE.RangeError(
            'Range Error', nsetting, 0, 0xffff);

      }
      settingsBuffer[IDX_SETTINGS_FLAGS + 1] = numCustomSettings;
    }

    function getSessionState(session) {
      session.refreshState();
      return {
        effectiveLocalWindowSize:
          sessionState[IDX_SESSION_STATE_EFFECTIVE_LOCAL_WINDOW_SIZE],
        effectiveRecvDataLength:
          sessionState[IDX_SESSION_STATE_EFFECTIVE_RECV_DATA_LENGTH],
        nextStreamID:
          sessionState[IDX_SESSION_STATE_NEXT_STREAM_ID],
        localWindowSize:
          sessionState[IDX_SESSION_STATE_LOCAL_WINDOW_SIZE],
        lastProcStreamID:
          sessionState[IDX_SESSION_STATE_LAST_PROC_STREAM_ID],
        remoteWindowSize:
          sessionState[IDX_SESSION_STATE_REMOTE_WINDOW_SIZE],
        outboundQueueSize:
          sessionState[IDX_SESSION_STATE_OUTBOUND_QUEUE_SIZE],
        deflateDynamicTableSize:
          sessionState[IDX_SESSION_STATE_HD_DEFLATE_DYNAMIC_TABLE_SIZE],
        inflateDynamicTableSize:
          sessionState[IDX_SESSION_STATE_HD_INFLATE_DYNAMIC_TABLE_SIZE],
      };
    }

    function getStreamState(stream) {
      stream.refreshState();
      return {
        state: streamState[IDX_STREAM_STATE],
        weight: streamState[IDX_STREAM_STATE_WEIGHT],
        sumDependencyWeight: streamState[IDX_STREAM_STATE_SUM_DEPENDENCY_WEIGHT],
        localClose: streamState[IDX_STREAM_STATE_LOCAL_CLOSE],
        remoteClose: streamState[IDX_STREAM_STATE_REMOTE_CLOSE],
        localWindowSize: streamState[IDX_STREAM_STATE_LOCAL_WINDOW_SIZE],
      };
    }

    function isIllegalConnectionSpecificHeader(name, value) {
      switch (name) {
        case HTTP2_HEADER_CONNECTION:
        case HTTP2_HEADER_UPGRADE:
        case HTTP2_HEADER_HTTP2_SETTINGS:
        case HTTP2_HEADER_KEEP_ALIVE:
        case HTTP2_HEADER_PROXY_CONNECTION:
        case HTTP2_HEADER_TRANSFER_ENCODING:
          return true;
        case HTTP2_HEADER_TE:
          return value !== 'trailers';
        default:
          return false;
      }
    }

    const assertValidPseudoHeader = hideStackFrames((key) => {
      if (!kValidPseudoHeaders.has(key)) {
        throw new ERR_HTTP2_INVALID_PSEUDOHEADER(key);
      }
    });

    const assertValidPseudoHeaderResponse = hideStackFrames((key) => {
      if (key !== ':status') {
        throw new ERR_HTTP2_INVALID_PSEUDOHEADER(key);
      }
    });

    const assertValidPseudoHeaderTrailer = hideStackFrames((key) => {
      throw new ERR_HTTP2_INVALID_PSEUDOHEADER(key);
    });

    function prepareRequestHeadersArray(headers, session) {
      let method;
      let scheme;
      let authority;
      let path;
      let protocol;

      for (let i = 0; i < headers.length; i += 2) {
        if (headers[i][0] !== ':') {
          continue;
        }

        const header = headers[i].toLowerCase();
        const value = headers[i + 1];

        if (header === HTTP2_HEADER_METHOD) {
          method = value;
        } else if (header === HTTP2_HEADER_SCHEME) {
          scheme = value;
        } else if (header === HTTP2_HEADER_AUTHORITY) {
          authority = value;
        } else if (header === HTTP2_HEADER_PATH) {
          path = value;
        } else if (header === HTTP2_HEADER_PROTOCOL) {
          protocol = value;
        }
      }

      const additionalPseudoHeaders = [];

      if (method === undefined) {
        method = HTTP2_METHOD_GET;
        additionalPseudoHeaders.push(HTTP2_HEADER_METHOD, method);
      }

      const connect = method === HTTP2_METHOD_CONNECT;

      if (!connect || protocol !== undefined) {
        if (authority === undefined && headers[HTTP2_HEADER_HOST] === undefined) {
          authority = session[kAuthority];
          additionalPseudoHeaders.push(HTTP2_HEADER_AUTHORITY, authority);
        }
        if (scheme === undefined) {
          scheme = session[kProtocol].slice(0, -1);
          additionalPseudoHeaders.push(HTTP2_HEADER_SCHEME, scheme);
        }
        if (path === undefined) {
          additionalPseudoHeaders.push(HTTP2_HEADER_PATH, '/');
        }
      } else {
        if (authority === undefined)
          throw new ERR_HTTP2_CONNECT_AUTHORITY();
        if (scheme !== undefined)
          throw new ERR_HTTP2_CONNECT_SCHEME();
        if (path !== undefined)
          throw new ERR_HTTP2_CONNECT_PATH();
      }

      const rawHeaders =
        additionalPseudoHeaders.length ?
          additionalPseudoHeaders.concat(headers) :
          headers;

      if (headers[kSensitiveHeaders] !== undefined) {
        rawHeaders[kSensitiveHeaders] = headers[kSensitiveHeaders];
      }

      const headersList = buildNgHeaderString(
        rawHeaders,
        assertValidPseudoHeader,
        session[kStrictSingleValueFields],
      );

      return {
        rawHeaders,
        headersList,
        scheme,
        authority: authority ?? headers[HTTP2_HEADER_HOST],
        method,
      };
    }

    function prepareRequestHeadersObject(headers, session) {
      const headersObject = ObjectAssign({ __proto__: null }, headers);

      if (headersObject[HTTP2_HEADER_METHOD] === undefined) {
        headersObject[HTTP2_HEADER_METHOD] = HTTP2_METHOD_GET;
      }

      const connect = headersObject[HTTP2_HEADER_METHOD] === HTTP2_METHOD_CONNECT;

      if (!connect || headersObject[HTTP2_HEADER_PROTOCOL] !== undefined) {
        if (getAuthority(headersObject) === undefined)
          headersObject[HTTP2_HEADER_AUTHORITY] = session[kAuthority];
        if (headersObject[HTTP2_HEADER_SCHEME] === undefined)
          headersObject[HTTP2_HEADER_SCHEME] = session[kProtocol].slice(0, -1);
        if (headersObject[HTTP2_HEADER_PATH] === undefined)
          headersObject[HTTP2_HEADER_PATH] = '/';
      } else {
        if (headersObject[HTTP2_HEADER_AUTHORITY] === undefined)
          throw new ERR_HTTP2_CONNECT_AUTHORITY();
        if (headersObject[HTTP2_HEADER_SCHEME] !== undefined)
          throw new ERR_HTTP2_CONNECT_SCHEME();
        if (headersObject[HTTP2_HEADER_PATH] !== undefined)
          throw new ERR_HTTP2_CONNECT_PATH();
      }

      const headersList = buildNgHeaderString(
        headersObject,
        assertValidPseudoHeader,
        session[kStrictSingleValueFields],
      );

      return {
        headersObject,
        headersList,
        scheme: headersObject[HTTP2_HEADER_SCHEME],
        authority: getAuthority(headersObject),
        method: headersObject[HTTP2_HEADER_METHOD],
      };
    }

    const emptyArray = [];
    const kNeverIndexFlag = StringFromCharCode(NGHTTP2_NV_FLAG_NO_INDEX);
    const kNoHeaderFlags = StringFromCharCode(NGHTTP2_NV_FLAG_NONE);

    function buildNgHeaderString(arrayOrMap,
                                 validatePseudoHeaderValue,
                                 strictSingleValueFields) {
      let headers = '';
      let pseudoHeaders = '';
      let count = 0;

      let singles;
      const sensitiveHeaders = arrayOrMap[kSensitiveHeaders] || emptyArray;
      const neverIndex = sensitiveHeaders.length === 0 ?
        emptyArray : sensitiveHeaders.map((v) => v.toLowerCase());

      function processHeader(key, value) {
        key = key.toLowerCase();
        const isSingleValueField = kSingleValueFields.has(key);
        const isStrictSingleValueField = strictSingleValueFields &&
          isSingleValueField;
        let isArray = ArrayIsArray(value);
        if (isArray) {
          switch (value.length) {
            case 0:
              return;
            case 1:
              value = String(value[0]);
              isArray = false;
              break;
            default:
              if (isStrictSingleValueField)
                throw new ERR_HTTP2_HEADER_SINGLE_VALUE(key);
          }
        } else {
          value = String(value);
        }
        if (isStrictSingleValueField) {
          if (singles === undefined) {
            singles = [key];
          } else if (singles.includes(key)) {
            throw new ERR_HTTP2_HEADER_SINGLE_VALUE(key);
          } else {
            singles.push(key);
          }
        }
        const flags = neverIndex.length !== 0 && neverIndex.includes(key) ?
          kNeverIndexFlag :
          kNoHeaderFlags;
        if (key[0] === ':') {
          const err = validatePseudoHeaderValue(key);
          if (err !== undefined)
            throw err;
          pseudoHeaders += `${key}\0${value}\0${flags}`;
          count++;
          return;
        }

        if (!isSingleValueField) {
          if (!checkIsHttpToken(key)) {
            throw new ERR_INVALID_HTTP_TOKEN('Header name', key);
          }
          if (isIllegalConnectionSpecificHeader(key, value)) {
            throw new ERR_HTTP2_INVALID_CONNECTION_HEADERS(key);
          }
        }
        if (isArray) {
          for (let j = 0; j < value.length; ++j) {
            const val = String(value[j]);
            headers += `${key}\0${val}\0${flags}`;
          }
          count += value.length;
          return;
        }
        headers += `${key}\0${value}\0${flags}`;
        count++;
      }

      if (ArrayIsArray(arrayOrMap)) {
        for (let i = 0; i < arrayOrMap.length; i += 2) {
          const key = arrayOrMap[i];
          const value = arrayOrMap[i + 1];
          if (value === undefined || key === '')
            continue;
          processHeader(key, value);
        }
      } else {
        const keys = ObjectKeys(arrayOrMap);
        for (let i = 0; i < keys.length; ++i) {
          const key = keys[i];
          const value = arrayOrMap[key];
          if (value === undefined || key === '')
            continue;
          processHeader(key, value);
        }
      }

      return [pseudoHeaders + headers, count];
    }

    class NghttpError extends Error {
      constructor(integerCode, customErrorCode) {
        super(customErrorCode ?
          getMessage(customErrorCode, [], null) :
          binding.nghttp2ErrorString(integerCode));
        this.code = customErrorCode || 'ERR_HTTP2_ERROR';
        this.errno = integerCode;
      }

      get [kIsNodeError]() {
        return true;
      }

      toString() {
        return `${this.name} [${this.code}]: ${this.message}`;
      }
    }

    const assertIsObject = hideStackFrames((value, name, types) => {
      if (value !== undefined &&
          (value === null ||
           typeof value !== 'object' ||
           ArrayIsArray(value))) {
        throw new ERR_INVALID_ARG_TYPE.HideStackFramesError(name, types || 'Object', value);
      }
    });

    const assertIsArray = hideStackFrames((value, name, types) => {
      if (value !== undefined &&
          (value === null ||
           !ArrayIsArray(value))) {
        throw new ERR_INVALID_ARG_TYPE.HideStackFramesError(name, types || 'Array', value);
      }
    });

    const assertWithinRange = hideStackFrames(
      (name, value, min = 0, max = Infinity) => {
        if (value !== undefined &&
          (typeof value !== 'number' || value < min || value > max)) {
          throw new ERR_HTTP2_INVALID_SETTING_VALUE.RangeError.HideStackFramesError(
            name, value, min, max);
        }
      },
    );

    function toHeaderObject(headers, sensitiveHeaders) {
      const obj = { __proto__: null };
      for (let n = 0; n < headers.length; n += 2) {
        const name = headers[n];
        let value = headers[n + 1];
        if (name === HTTP2_HEADER_STATUS)
          value |= 0;
        const existing = obj[name];
        if (existing === undefined) {
          obj[name] = name === HTTP2_HEADER_SET_COOKIE ? [value] : value;
        } else if (!kSingleValueFields.has(name)) {
          switch (name) {
            case HTTP2_HEADER_COOKIE:

              obj[name] = `${existing}; ${value}`;
              break;
            case HTTP2_HEADER_SET_COOKIE:

              existing.push(value);
              break;
            default:

              obj[name] = `${existing}, ${value}`;
              break;
          }
        }
      }
      obj[kSensitiveHeaders] = sensitiveHeaders;
      return obj;
    }

    function isPayloadMeaningless(method) {
      return kNoPayloadMethods.has(method);
    }

    function sessionName(type) {
      switch (type) {
        case NGHTTP2_SESSION_CLIENT:
          return 'client';
        case NGHTTP2_SESSION_SERVER:
          return 'server';
        default:
          return '<invalid>';
      }
    }

    function getAuthority(headers) {

      if (headers[HTTP2_HEADER_AUTHORITY] !== undefined)
        return headers[HTTP2_HEADER_AUTHORITY];
      if (headers[HTTP2_HEADER_HOST] !== undefined)
        return headers[HTTP2_HEADER_HOST];
    }

    module.exports = {
      assertIsObject,
      assertIsArray,
      assertValidPseudoHeader,
      assertValidPseudoHeaderResponse,
      assertValidPseudoHeaderTrailer,
      assertWithinRange,
      buildNgHeaderString,
      getAuthority,
      getDefaultSettings,
      getSessionState,
      getSettings,
      getStreamState,
      isPayloadMeaningless,
      kAuthority,
      kSensitiveHeaders,
      kStrictSingleValueFields,
      kSocket,
      kProtocol,
      kProxySocket,
      kRequest,
      MAX_ADDITIONAL_SETTINGS,
      NghttpError,
      prepareRequestHeadersArray,
      prepareRequestHeadersObject,
      remoteCustomSettingsToBuffer,
      sessionName,
      toHeaderObject,
      updateOptionsBuffer,
      updateSettingsBuffer,
    };
  },
}, {});

module.exports = load("http2");
