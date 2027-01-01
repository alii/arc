"use strict";

// node's net over the sockets of spark:handles, and by hand what c++ does for
// SocketAddress and BlockList. Addresses are parsed and printed as libuv's
// inet_pton and inet_ntop do

const { error } = require("spark:errors");

const internal = require("spark:internal");
const { transferable } = internal;

const v4Seg = "(?:25[0-5]|2[0-4][0-9]|1[0-9][0-9]|[1-9][0-9]|[0-9])";
const v4Str = `(?:${v4Seg}\\.){3}${v4Seg}`;
const IPv4Reg = new RegExp(`^${v4Str}$`);

const v6Seg = "(?:[0-9a-fA-F]{1,4})";
const IPv6Reg = new RegExp(
  "^(?:" +
    `(?:${v6Seg}:){7}(?:${v6Seg}|:)|` +
    `(?:${v6Seg}:){6}(?:${v4Str}|:${v6Seg}|:)|` +
    `(?:${v6Seg}:){5}(?::${v4Str}|(?::${v6Seg}){1,2}|:)|` +
    `(?:${v6Seg}:){4}(?:(?::${v6Seg}){0,1}:${v4Str}|(?::${v6Seg}){1,3}|:)|` +
    `(?:${v6Seg}:){3}(?:(?::${v6Seg}){0,2}:${v4Str}|(?::${v6Seg}){1,4}|:)|` +
    `(?:${v6Seg}:){2}(?:(?::${v6Seg}){0,3}:${v4Str}|(?::${v6Seg}){1,5}|:)|` +
    `(?:${v6Seg}:){1}(?:(?::${v6Seg}){0,4}:${v4Str}|(?::${v6Seg}){1,6}|:)|` +
    `(?::(?:(?::${v6Seg}){0,5}:${v4Str}|(?::${v6Seg}){1,7}|:))` +
    ")(?:%[0-9a-zA-Z-.:]{1,})?$",
);

function isIPv4(s) {
  return IPv4Reg.test(s);
}

function isIPv6(s) {
  if (typeof s === "string") {
    if (s.length < 2 || s.indexOf(":") === -1) return false;
  }
  return IPv6Reg.test(s);
}

function isIP(s) {
  if (isIPv4(s)) return 4;
  if (isIPv6(s)) return 6;
  return 0;
}

const AF_INET = 4;
const AF_INET6 = 6;

// returns four bytes, or undefined unless the text is exactly four parts with
// no leading zeros
function parseIPv4(text) {
  const bytes = [0];
  let sawDigit = false;
  let octets = 0;
  for (let i = 0; i < text.length; i++) {
    const ch = text.charCodeAt(i);
    if (ch >= 48 && ch <= 57) {
      const at = bytes.length - 1;
      const value = bytes[at] * 10 + (ch - 48);
      if (sawDigit && bytes[at] === 0) return undefined;
      if (value > 255) return undefined;
      bytes[at] = value;
      if (!sawDigit) {
        if (++octets > 4) return undefined;
        sawDigit = true;
      }
    } else if (ch === 46 && sawDigit) {
      if (octets === 4) return undefined;
      bytes.push(0);
      sawDigit = false;
    } else {
      return undefined;
    }
  }
  if (octets < 4) return undefined;
  return bytes;
}

function hexValue(ch) {
  if (ch >= 48 && ch <= 57) return ch - 48;
  if (ch >= 97 && ch <= 102) return ch - 87;
  if (ch >= 65 && ch <= 70) return ch - 55;
  return -1;
}

// returns sixteen bytes, or undefined. We ignore the zone, which is anything
// from a '%' on
function parseIPv6(text) {
  const zone = text.indexOf("%");
  // libuv has room for 39 characters before a zone
  if (zone !== -1) text = text.slice(0, Math.min(zone, 39));
  const bytes = [];
  let gap = -1;
  let i = 0;
  if (text.charCodeAt(0) === 58) {
    if (text.charCodeAt(1) !== 58) return undefined;
    i = 1;
  }
  let token = i;
  let digits = 0;
  let value = 0;
  let endedByQuad = false;
  while (i < text.length) {
    const ch = text.charCodeAt(i++);
    const digit = hexValue(ch);
    if (digit !== -1) {
      value = (value << 4) | digit;
      if (++digits > 4) return undefined;
      continue;
    }
    if (ch === 58) {
      token = i;
      if (digits === 0) {
        if (gap !== -1) return undefined;
        gap = bytes.length;
        continue;
      }
      if (i === text.length) return undefined;
      if (bytes.length + 2 > 16) return undefined;
      bytes.push((value >> 8) & 0xff, value & 0xff);
      digits = 0;
      value = 0;
      continue;
    }
    if (ch === 46 && bytes.length + 4 <= 16) {
      const quad = parseIPv4(text.slice(token));
      if (quad !== undefined) {
        bytes.push(...quad);
        digits = 0;
        endedByQuad = true;
        break;
      }
    }
    return undefined;
  }
  if (!endedByQuad && digits !== 0) {
    if (bytes.length + 2 > 16) return undefined;
    bytes.push((value >> 8) & 0xff, value & 0xff);
  }
  if (gap !== -1) {
    if (bytes.length === 16) return undefined;
    const tail = bytes.splice(gap);
    while (bytes.length + tail.length < 16) bytes.push(0);
    bytes.push(...tail);
  }
  if (bytes.length !== 16) return undefined;
  return bytes;
}

function formatIPv6(bytes) {
  const words = [];
  for (let i = 0; i < 16; i += 2) words.push((bytes[i] << 8) | bytes[i + 1]);
  // the longest run of zero words becomes "::"
  let bestBase = -1;
  let bestLen = 0;
  let curBase = -1;
  let curLen = 0;
  for (let i = 0; i < 8; i++) {
    if (words[i] === 0) {
      if (curBase === -1) {
        curBase = i;
        curLen = 1;
      } else {
        curLen++;
      }
    } else if (curBase !== -1) {
      if (bestBase === -1 || curLen > bestLen) {
        bestBase = curBase;
        bestLen = curLen;
      }
      curBase = -1;
    }
  }
  if (curBase !== -1 && (bestBase === -1 || curLen > bestLen)) {
    bestBase = curBase;
    bestLen = curLen;
  }
  if (bestBase !== -1 && bestLen < 2) bestBase = -1;

  let text = "";
  for (let i = 0; i < 8; i++) {
    if (bestBase !== -1 && i >= bestBase && i < bestBase + bestLen) {
      if (i === bestBase) text += ":";
      continue;
    }
    if (i !== 0) text += ":";
    // an address that wraps an ipv4 one ends in dotted form
    if (
      i === 6 &&
      bestBase === 0 &&
      (bestLen === 6 ||
        (bestLen === 7 && words[7] !== 0x0001) ||
        (bestLen === 5 && words[5] === 0xffff))
    ) {
      return text + bytes.slice(12).join(".");
    }
    text += words[i].toString(16);
  }
  if (bestBase !== -1 && bestBase + bestLen === 8) text += ":";
  return text;
}

function parseAddress(text, family) {
  return family === AF_INET ? parseIPv4(text) : parseIPv6(text);
}

function formatAddress(handle) {
  return handle.family === AF_INET
    ? handle.bytes.join(".")
    : formatIPv6(handle.bytes);
}

function familyName(handle) {
  return handle.family === AF_INET ? "IPv4" : "IPv6";
}

function sameBytes(a, b, count, aFrom = 0, bFrom = 0) {
  for (let i = 0; i < count; i++) {
    if (a[aFrom + i] !== b[bFrom + i]) return false;
  }
  return true;
}

// compares `count` bytes and returns -1, 0 or 1
function orderBytes(a, b, count, aFrom = 0, bFrom = 0) {
  for (let i = 0; i < count; i++) {
    const d = a[aFrom + i] - b[bFrom + i];
    if (d !== 0) return d < 0 ? -1 : 1;
  }
  return 0;
}

const mappedPrefix = [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0xff, 0xff];

function isMapped(v6) {
  return sameBytes(v6, mappedPrefix, 12);
}

function isMatch(a, b) {
  if (a.family === b.family) {
    return sameBytes(a.bytes, b.bytes, a.bytes.length);
  }
  const v4 = a.family === AF_INET ? a : b;
  const v6 = a.family === AF_INET ? b : a;
  return isMapped(v6.bytes) && sameBytes(v6.bytes, v4.bytes, 4, 12, 0);
}

// returns undefined when comparing an ipv4 address with an ipv6 one that
// doesn't wrap an ipv4 address
function compare(a, b) {
  if (a.family === b.family) {
    return orderBytes(a.bytes, b.bytes, a.bytes.length);
  }
  if (a.family === AF_INET) {
    if (!isMapped(b.bytes)) return undefined;
    return orderBytes(a.bytes, b.bytes, 4, 0, 12);
  }
  if (!isMapped(a.bytes)) return undefined;
  return orderBytes(a.bytes, b.bytes, 4, 12, 0);
}

function prefixMatches(a, b, prefix) {
  const whole = prefix >> 3;
  const rest = prefix & 7;
  if (!sameBytes(a, b, whole)) return false;
  if (rest === 0) return true;
  const mask = (0xff << (8 - rest)) & 0xff;
  return (a[whole] & mask) === (b[whole] & mask);
}

function inNetwork(address, network, prefix) {
  if (address.family === network.family) {
    return prefixMatches(address.bytes, network.bytes, prefix);
  }
  if (address.family === AF_INET) {
    return prefixMatches(
      [...mappedPrefix, ...address.bytes],
      network.bytes,
      prefix,
    );
  }
  if (!isMapped(address.bytes)) return false;
  return prefixMatches(address.bytes.slice(12), network.bytes, prefix);
}

const addressKey = ({ family, bytes }) => `${family} ${bytes.join(".")}`;

class AddressHandle {
  constructor(address, port, family, flowlabel) {
    const bytes = parseAddress(address, family);
    if (bytes === undefined) {
      throw error("ERR_INVALID_ADDRESS", "Invalid socket address");
    }
    this.parts = { family, bytes, port, flowlabel: family === AF_INET6 ? flowlabel : 0 };
  }

  static from(parts) {
    return Object.assign(Object.create(AddressHandle.prototype), { parts });
  }

  detail(into) {
    const { family, port, flowlabel } = this.parts;
    return Object.assign(into, {
      address: formatAddress(this.parts),
      port,
      family,
      flowlabel,
    });
  }

  flowlabel() {
    return this.parts.flowlabel;
  }
}

class BlockListHandle {
  // addresses by key, then subnets and ranges, each newest first
  constructor(rules = { addresses: new Map(), subnets: [], ranges: [] }) {
    this.parts = rules;
    // what's added to a clone in the same thread is added to both
    transferable.shared.add(this);
  }

  addAddress({ parts }) {
    const key = addressKey(parts);
    this.parts.addresses.delete(key);
    this.parts.addresses.set(key, parts);
  }

  addAddresses(addresses) {
    for (const address of addresses) this.addAddress(address);
  }

  addRange({ parts: start }, { parts: end }) {
    if (compare(start, end) === 1) return false;
    this.parts.ranges.unshift({ start, end });
  }

  addSubnet({ parts: network }, prefix) {
    this.parts.subnets.unshift({ network, prefix });
  }

  removeAddress({ parts }) {
    this.parts.addresses.delete(addressKey(parts));
  }

  removeRange({ parts: from }, { parts: to }) {
    const { ranges } = this.parts;
    const at = ranges.findIndex(
      ({ start, end }) =>
        addressKey(start) === addressKey(from) && addressKey(end) === addressKey(to),
    );
    if (at !== -1) ranges.splice(at, 1);
  }

  removeSubnet({ parts }, prefix) {
    const { subnets } = this.parts;
    const at = subnets.findIndex(
      (subnet) => addressKey(subnet.network) === addressKey(parts) && subnet.prefix === prefix,
    );
    if (at !== -1) subnets.splice(at, 1);
  }

  check({ parts }) {
    const { addresses, subnets, ranges } = this.parts;
    for (const rule of addresses.values()) {
      if (isMatch(rule, parts)) return true;
    }
    return (
      subnets.some(({ network, prefix }) => inNetwork(parts, network, prefix)) ||
      ranges.some(({ start, end }) => compare(parts, start) >= 0 && compare(parts, end) <= 0)
    );
  }

  checkString(address, family) {
    const bytes = parseAddress(address, family);
    return bytes !== undefined && this.check({ parts: { family, bytes } });
  }

  getRules() {
    const { addresses, subnets, ranges } = this.parts;
    const shown = (parts) => `${familyName(parts)} ${formatAddress(parts)}`;
    return [
      ...[...addresses.values()].reverse().map((parts) => `Address: ${shown(parts)}`),
      ...subnets.map(({ network, prefix }) => `Subnet: ${shown(network)}/${prefix}`),
      ...ranges.map(({ start, end }) => `Range: ${shown(start)}-${formatAddress(end)}`),
    ];
  }

  getSize() {
    const { addresses, subnets, ranges } = this.parts;
    return addresses.size + subnets.length + ranges.length;
  }

  clear() {
    this.parts.addresses.clear();
    this.parts.subnets.length = 0;
    this.parts.ranges.length = 0;
  }
}

internal.addBinding("block_list", () => ({
  SocketAddress: AddressHandle,
  BlockList: BlockListHandle,
  AF_INET,
  AF_INET6,
}));
transferable.natives.push(
  {
    name: "SocketAddress",
    module: "node:net",
    is: (value) => value instanceof AddressHandle,
    parts: ({ parts }) => parts,
    from: AddressHandle.from,
  },
  {
    name: "BlockList",
    module: "node:net",
    is: (value) => value instanceof BlockListHandle,
    parts: ({ parts }) => parts,
    from: (parts) => new BlockListHandle(parts),
  },
);

const handles = require("spark:handles");

const load = internal.port(require, {
  "net": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayIsArray,
      ArrayPrototypeIncludes,
      ArrayPrototypeIndexOf,
      ArrayPrototypePush,
      Boolean,
      FunctionPrototypeBind,
      FunctionPrototypeCall,
      MathMax,
      Number,
      NumberIsNaN,
      NumberParseInt,
      ObjectDefineProperty,
      ObjectSetPrototypeOf,
      Symbol,
      SymbolAsyncDispose,
      SymbolDispose,
    } = primordials;

    const EventEmitter = require('events');
    const { addAbortListener } = require('internal/events/abort_listener');
    const stream = require('stream');
    let debug = require('internal/util/debuglog').debuglog('net', (fn) => {
      debug = fn;
    });
    const {
      kReinitializeHandle,
      kSetNoDelay,
      kSetKeepAlive,
      kSetKeepAliveInitialDelay,
      kSetKeepAliveInterval,
      kSetKeepAliveCount,
      isIP,
      isIPv4,
      isIPv6,
      normalizedArgsSymbol,
      makeSyncWrite,
    } = require('internal/net');
    const assert = require('internal/assert');
    const {
      UV_EADDRINUSE,
      UV_EBADF,
      UV_EINVAL,
      UV_ENOTCONN,
      UV_ECANCELED,
      UV_ETIMEDOUT,
    } = internalBinding('uv');
    const { convertIpv6StringToBuffer } = internalBinding('cares_wrap');

    const { Buffer } = require('buffer');
    const { ShutdownWrap } = internalBinding('stream_wrap');
    const {
      TCP,
      TCPConnectWrap,
      constants: TCPConstants,
    } = internalBinding('tcp_wrap');
    const {
      Pipe,
      PipeConnectWrap,
      constants: PipeConstants,
    } = internalBinding('pipe_wrap');
    const {
      newAsyncId,
      defaultTriggerAsyncIdScope,
      symbols: { async_id_symbol, owner_symbol },
    } = require('internal/async_hooks');
    const {
      writevGeneric,
      writeGeneric,
      onStreamRead,
      kAfterAsyncWrite,
      kHandle,
      kUpdateTimer,
      setStreamTimeout,
      kBuffer,
      kBufferCb,
      kBufferGen,
    } = require('internal/stream_base_commons');
    const {
      ErrnoException,
      ExceptionWithHostPort,
      NodeAggregateError,
      UVExceptionWithHostPort,
      codes: {
        ERR_INVALID_ADDRESS_FAMILY,
        ERR_INVALID_ARG_TYPE,
        ERR_INVALID_ARG_VALUE,
        ERR_INVALID_FD_TYPE,
        ERR_INVALID_HANDLE_TYPE,
        ERR_INVALID_IP_ADDRESS,
        ERR_IP_BLOCKED,
        ERR_MISSING_ARGS,
        ERR_SERVER_ALREADY_LISTEN,
        ERR_SERVER_NOT_RUNNING,
        ERR_SOCKET_CLOSED,
        ERR_SOCKET_CLOSED_BEFORE_CONNECTION,
        ERR_SOCKET_CONNECTION_TIMEOUT,
        ERR_SOCKET_HANDLE_ADOPTED,
        ERR_WORKER_HANDLE_NOT_TRANSFERABLE,
      },
      genericNodeError,
    } = require('internal/errors');
    const {
      markTransferMode,
      kDeserialize,
      kTransfer,
      kTransferList,
    } = require('internal/worker/js_transferable');
    const { isUint8Array } = require('internal/util/types');
    const { queueMicrotask } = require('internal/process/task_queues');
    const {
      guessHandleType,
      isWindows,
      kEmptyObject,
      promisify,
    } = require('internal/util');
    const {
      validateAbortSignal,
      validateBoolean,
      validateFunction,
      validateInt32,
      validateNumber,
      validateObject,
      validatePort,
      validateString,
      validateStringWithoutNullBytes,
    } = require('internal/validators');
    const kLastWriteQueueSize = Symbol('lastWriteQueueSize');
    const { getOptionValue } = require('internal/options');

    let cluster;
    let dns;
    let BlockList;
    let SocketAddress;
    let autoSelectFamilyDefault = getOptionValue('--network-family-autoselection');
    let autoSelectFamilyAttemptTimeoutDefault = getOptionValue('--network-family-autoselection-attempt-timeout');

    const { clearTimeout, setTimeout } = require('timers');
    const { kTimeout } = require('internal/timers');

    const DEFAULT_IPV4_ADDR = '0.0.0.0';
    const DEFAULT_IPV6_ADDR = '::';

    const noop = () => {};

    const kPerfHooksNetConnectContext = Symbol('kPerfHooksNetConnectContext');

    const dc = require('diagnostics_channel');
    const netClientSocketChannel = dc.channel('net.client.socket');
    const netServerSocketChannel = dc.channel('net.server.socket');
    const netServerListen = dc.tracingChannel('net.server.listen');

    const {
      hasObserver,
      startPerf,
      stopPerf,
    } = require('internal/perf/observe');
    const { getDefaultHighWaterMark } = require('internal/streams/state');

    function getFlags(options) {
      let flags = 0;
      if (options.ipv6Only === true) {
        flags |= TCPConstants.UV_TCP_IPV6ONLY;
      }
      if (options.reusePort === true) {
        flags |= TCPConstants.UV_TCP_REUSEPORT;
      }
      return flags;
    }

    function createHandle(fd, is_server) {
      validateInt32(fd, 'fd', 0);
      const type = guessHandleType(fd);
      if (type === 'PIPE') {
        return new Pipe(
          is_server ? PipeConstants.SERVER : PipeConstants.SOCKET,
        );
      }

      if (type === 'TCP') {
        return new TCP(
          is_server ? TCPConstants.SERVER : TCPConstants.SOCKET,
        );
      }

      throw new ERR_INVALID_FD_TYPE(type);
    }

    function getNewAsyncId(handle) {
      return (!handle || typeof handle.getAsyncId !== 'function') ?
        newAsyncId() : handle.getAsyncId();
    }

    function isPipeName(s) {
      return typeof s === 'string' && toNumber(s) === false;
    }

    function createServer(options, connectionListener) {
      return new Server(options, connectionListener);
    }

    function connect(...args) {
      const normalized = normalizeArgs(args);
      const options = normalized[0];
      debug('createConnection', normalized);
      const socket = new Socket(options);

      if (options.timeout) {
        socket.setTimeout(options.timeout);
      }

      return socket.connect(normalized);
    }

    function getDefaultAutoSelectFamily() {
      return autoSelectFamilyDefault;
    }

    function setDefaultAutoSelectFamily(value) {
      validateBoolean(value, 'value');
      autoSelectFamilyDefault = value;
    }

    function getDefaultAutoSelectFamilyAttemptTimeout() {
      return autoSelectFamilyAttemptTimeoutDefault;
    }

    function setDefaultAutoSelectFamilyAttemptTimeout(value) {
      validateInt32(value, 'value', 1);

      if (value < 10) {
        value = 10;
      }

      autoSelectFamilyAttemptTimeoutDefault = value;
    }

    function normalizeArgs(args) {
      let arr;

      if (args.length === 0) {
        arr = [{}, null];
        arr[normalizedArgsSymbol] = true;
        return arr;
      }

      const arg0 = args[0];
      let options = {};
      if (typeof arg0 === 'object' && arg0 !== null) {

        options = arg0;
      } else if (isPipeName(arg0)) {

        options.path = arg0;
      } else {

        options.port = arg0;
        if (args.length > 1 && typeof args[1] === 'string') {
          options.host = args[1];
        }
      }

      const cb = args[args.length - 1];
      if (typeof cb !== 'function')
        arr = [options, null];
      else
        arr = [options, cb];

      arr[normalizedArgsSymbol] = true;
      return arr;
    }

    function initSocketHandle(self) {
      self._undestroy();
      self._sockname = null;

      if (self._handle) {
        self._handle[owner_symbol] = self;
        self._handle.onread = onStreamRead;
        self[async_id_symbol] = getNewAsyncId(self._handle);

        let userBuf = self[kBuffer];
        if (userBuf) {
          const bufGen = self[kBufferGen];
          if (bufGen !== null) {
            userBuf = bufGen();
            if (!isUint8Array(userBuf))
              return;
            self[kBuffer] = userBuf;
          }
          self._handle.useUserBuffer(userBuf);
        }
      }
    }

    function closeSocketHandle(self, isException, isCleanupPending = false) {
      if (self._handle) {
        self._handle.close(() => {
          debug('emit close');
          self.emit('close', isException);
          if (isCleanupPending) {
            self._handle.onread = noop;
            self._handle = null;
            self._sockname = null;
          }
        });
      }
    }

    const kBytesRead = Symbol('kBytesRead');
    const kBytesWritten = Symbol('kBytesWritten');
    const kSetTOS = Symbol('kSetTOS');

    const kBoundSource = Symbol('kBoundSource');

    const kBoundSocketConsume = Symbol('kBoundSocketConsume');

    const kBoundSocketPath = Symbol('kBoundSocketPath');

    const kBoundPath = Symbol('kBoundPath');

    const isLinux = process.platform === 'linux';

    const kBoundSocketDeserialize = Symbol('kBoundSocketDeserialize');

    class BoundSocket {
      #handle = null;
      #address = {};
      #path;

      constructor(options = kEmptyObject) {

        markTransferMode(this, false, true);

        if (options === kBoundSocketDeserialize) {
          return;
        }

        validateObject(options, 'options');

        if (options.path !== undefined) {
          this.#bindPipe(options);
          return;
        }

        const port = validatePort(options.port ?? 0, 'options.port');

        const ipv6Only = options.ipv6Only ?? false;
        validateBoolean(ipv6Only, 'options.ipv6Only');

        const reusePort = options.reusePort ?? false;
        validateBoolean(reusePort, 'options.reusePort');

        let { host } = options;
        let addressType;
        if (host === undefined || host === null) {
          host = ipv6Only ? DEFAULT_IPV6_ADDR : DEFAULT_IPV4_ADDR;
          addressType = ipv6Only ? 6 : 4;
        } else {
          validateString(host, 'options.host');
          addressType = isIP(host);
          if (addressType === 0) {
            throw new ERR_INVALID_ARG_VALUE(
              'options.host', host,
              'must be a numeric IP address; net.BoundSocket does not perform DNS resolution');
          }
        }

        let flags = 0;
        if (ipv6Only) {
          flags |= TCPConstants.UV_TCP_IPV6ONLY;
        }
        if (reusePort) {
          flags |= TCPConstants.UV_TCP_REUSEPORT;
        }

        const handle = new TCP(TCPConstants.SOCKET);
        let err = addressType === 6 ?
          handle.bind6(host, port, flags) :
          handle.bind(host, port, flags);

        if (err === 0) {
          err = handle.getsockname(this.#address);
        }
        if (err) {
          handle.close();
          throw new ExceptionWithHostPort(err, 'bind', host, port);
        }

        this.#handle = handle;
      }

      #bindPipe(options) {
        const { path, host, port, ipv6Only, reusePort } = options;
        if (host !== undefined || port !== undefined ||
            ipv6Only !== undefined || reusePort !== undefined) {
          throw new ERR_INVALID_ARG_VALUE(
            'options', options,
            'path is mutually exclusive with host, port, ipv6Only, and reusePort');
        }
        validateString(path, 'options.path');
        if (path[0] === '\0' && !isLinux) {
          throw new ERR_INVALID_ARG_VALUE(
            'options.path', path,
            'abstract socket paths are only supported on Linux');
        }

        const handle = new Pipe(PipeConstants.SOCKET);
        const err = handle.bind(path);
        if (err) {
          handle.close();
          throw new ErrnoException(err, 'bind');
        }

        this.#handle = handle;
        this.#path = path;
      }

      address() {
        if (this.#handle === null) {
          throw new ERR_SOCKET_HANDLE_ADOPTED();
        }
        return this.#path ?? this.#address;
      }

      get [kBoundSocketPath]() {
        return this.#path;
      }

      fd() {
        if (this.#handle === null) {
          throw new ERR_SOCKET_HANDLE_ADOPTED();
        }
        return this.#handle.fd;
      }

      close() {
        if (this.#handle === null) {
          throw new ERR_SOCKET_HANDLE_ADOPTED();
        }
        this.#handle.close();
        this.#handle = null;
      }

      [SymbolDispose]() {
        if (this.#handle !== null) {
          this.#handle.close();
          this.#handle = null;
        }
      }

      [kBoundSocketConsume]() {
        if (this.#handle === null) {
          throw new ERR_SOCKET_HANDLE_ADOPTED();
        }
        const handle = this.#handle;
        this.#handle = null;
        return handle;
      }

      get isPipe() {
        return this.#path !== undefined;
      }

      #assertTransferable() {
        if (this.#handle === null || !(this.#handle instanceof TCP)) {
          throw new ERR_WORKER_HANDLE_NOT_TRANSFERABLE('net.BoundSocket');
        }
      }

      [kTransferList]() {
        this.#assertTransferable();
        return [this.#handle];
      }

      [kTransfer]() {
        this.#assertTransferable();
        const handle = this.#handle;

        this.#handle = null;
        return {
          data: { handle },
          deserializeInfo: 'net:_TransferredBoundSocket',
        };
      }

      [kDeserialize](data) {
        const handle = data?.handle;
        if (handle == null || !(handle instanceof TCP)) {
          throw new ERR_WORKER_HANDLE_NOT_TRANSFERABLE('net.BoundSocket');
        }

        const err = handle.getsockname(this.#address);
        if (err) {
          handle.close();
          throw new ERR_WORKER_HANDLE_NOT_TRANSFERABLE('net.BoundSocket');
        }
        this.#handle = handle;
      }
    }

    function _TransferredBoundSocket() {
      return new BoundSocket(kBoundSocketDeserialize);
    }
    _TransferredBoundSocket.prototype = BoundSocket.prototype;

    function Socket(options) {
      if (!(this instanceof Socket)) return new Socket(options);

      markTransferMode(this, false, true);
      if (options?.objectMode) {
        throw new ERR_INVALID_ARG_VALUE(
          'options.objectMode',
          options.objectMode,
          'is not supported',
        );
      } else if (options?.readableObjectMode || options?.writableObjectMode) {
        throw new ERR_INVALID_ARG_VALUE(
          `options.${
            options.readableObjectMode ? 'readableObjectMode' : 'writableObjectMode'
          }`,
          options.readableObjectMode || options.writableObjectMode,
          'is not supported',
        );
      }
      if (options?.keepAliveInitialDelay !== undefined) {
        validateNumber(
          options?.keepAliveInitialDelay, 'options.keepAliveInitialDelay',
        );

        if (options.keepAliveInitialDelay < 0) {
          options.keepAliveInitialDelay = 0;
        }
      }

      this.connecting = false;

      this[async_id_symbol] = -1;
      this._hadError = false;
      this[kHandle] = null;
      this._parent = null;
      this._host = null;
      this[kLastWriteQueueSize] = 0;
      this[kTimeout] = null;
      this[kBuffer] = null;
      this[kBufferCb] = null;
      this[kBufferGen] = null;
      this._closeAfterHandlingError = false;

      if (typeof options === 'number')
        options = { fd: options };
      else
        options = { ...options };

      options.allowHalfOpen = Boolean(options.allowHalfOpen);

      options.emitClose = false;
      options.autoDestroy = true;

      options.decodeStrings = false;
      stream.Duplex.call(this, options);

      let boundNotConnected = false;
      if (options.handle) {
        if (options.handle instanceof BoundSocket) {
          const boundPath = options.handle[kBoundSocketPath];
          this._handle = options.handle[kBoundSocketConsume]();
          this[kBoundSource] = true;
          boundNotConnected = true;

          if (boundPath !== undefined) {
            this[kBoundPath] = boundPath;

            if (this._handle.fd >= 0) {
              const err = this._handle.open(this._handle.fd);
              if (err) {
                throw new ErrnoException(err, 'open');
              }
            }
          }
        } else {
          this._handle = options.handle;
        }
        this[async_id_symbol] = getNewAsyncId(this._handle);
      } else if (options.fd !== undefined) {
        const { fd } = options;
        let err;

        this._handle = createHandle(fd, false);

        err = this._handle.open(fd);

        if (err)
          throw new ErrnoException(err, 'open');

        this[async_id_symbol] = this._handle.getAsyncId();

        if ((fd === 1 || fd === 2) &&
            (this._handle instanceof Pipe) && isWindows) {

          err = this._handle.setBlocking(true);
          if (err)
            throw new ErrnoException(err, 'setBlocking');

          this._writev = null;
          this._write = makeSyncWrite(fd);

          ObjectDefineProperty(this._handle, 'bytesWritten', {
            __proto__: null,
            value: 0, writable: true,
          });
        }
      }

      const onread = options.onread;
      if (onread !== null && typeof onread === 'object' &&
          (isUint8Array(onread.buffer) || typeof onread.buffer === 'function') &&
          typeof onread.callback === 'function') {
        if (typeof onread.buffer === 'function') {
          this[kBuffer] = true;
          this[kBufferGen] = onread.buffer;
        } else {
          this[kBuffer] = onread.buffer;
        }
        this[kBufferCb] = onread.callback;
      }

      this[kSetNoDelay] = Boolean(options.noDelay);
      this[kSetKeepAlive] = Boolean(options.keepAlive);
      this[kSetKeepAliveInitialDelay] = ~~(options.keepAliveInitialDelay / 1000);
      if (options.typeOfService !== undefined) {
        validateInt32(options.typeOfService, 'options.typeOfService', 0, 255);
      }
      this[kSetTOS] = options.typeOfService;

      this.on('end', onReadableStreamEnd);

      initSocketHandle(this);

      this._pendingData = null;
      this._pendingEncoding = '';

      if (this._handle && options.readable !== false && !boundNotConnected) {
        if (options.pauseOnCreate) {

          this._handle.reading = false;
          this._handle.readStop();
          this.readableFlowing = false;
        } else if (!options.manualStart) {
          this.read(0);
        }
      }

      if (options.signal) {
        addClientAbortSignalOption(this, options);
      }

      this.server = null;
      this._server = null;

      this[kBytesRead] = 0;
      this[kBytesWritten] = 0;
      if (options.blockList) {
        if (!module.exports.BlockList.isBlockList(options.blockList)) {
          throw new ERR_INVALID_ARG_TYPE('options.blockList', 'net.BlockList', options.blockList);
        }
        this.blockList = options.blockList;
      }
    }
    ObjectSetPrototypeOf(Socket.prototype, stream.Duplex.prototype);
    ObjectSetPrototypeOf(Socket, stream.Duplex);

    Socket.prototype._unrefTimer = function _unrefTimer() {

      for (let s = this; s != null; s = s._parent) {
        if (s[kTimeout])
          s[kTimeout].refresh();
      }
    };

    Socket.prototype._final = function(cb) {

      if (this.connecting) {
        debug('_final: not yet connected');
        return this.once('connect', () => this._final(cb));
      }

      if (!this._handle)
        return cb();

      debug('_final: not ended, call shutdown()');

      const req = new ShutdownWrap();
      req.oncomplete = afterShutdown;
      req.handle = this._handle;
      req.callback = cb;
      const err = this._handle.shutdown(req);

      if (err === 1 || err === UV_ENOTCONN)
        return cb();
      else if (err !== 0)
        return cb(new ErrnoException(err, 'shutdown'));
    };

    function afterShutdown() {
      const self = this.handle[owner_symbol];

      debug('afterShutdown destroyed=%j', self.destroyed);

      this.callback();
    }

    function writeAfterFIN(chunk, encoding, cb) {
      if (!this.writableEnded) {
        return stream.Duplex.prototype.write.call(this, chunk, encoding, cb);
      }

      if (typeof encoding === 'function') {
        cb = encoding;
        encoding = null;
      }

      const er = genericNodeError(
        'This socket has been ended by the other party',
        { code: 'EPIPE' },
      );
      if (typeof cb === 'function') {
        defaultTriggerAsyncIdScope(this[async_id_symbol], process.nextTick, cb, er);
      }
      this.destroy(er);

      return false;
    }

    Socket.prototype.setTimeout = setStreamTimeout;

    Socket.prototype._onTimeout = function() {
      const handle = this._handle;
      const lastWriteQueueSize = this[kLastWriteQueueSize];
      if (lastWriteQueueSize > 0 && handle) {

        const { writeQueueSize } = handle;
        if (lastWriteQueueSize !== writeQueueSize) {
          this[kLastWriteQueueSize] = writeQueueSize;
          this._unrefTimer();
          return;
        }
      }
      debug('_onTimeout');
      this.emit('timeout');
    };

    Socket.prototype.setNoDelay = function(enable) {

      enable = Boolean(enable === undefined ? true : enable);

      if (!this._handle) {
        this[kSetNoDelay] = enable;
        return this;
      }

      if (this._handle.setNoDelay && enable !== this[kSetNoDelay]) {
        this[kSetNoDelay] = enable;
        this._handle.setNoDelay(enable);
      }

      return this;
    };

    Socket.prototype.setKeepAlive = function(enable, initialDelayMsecs,
                                             intervalMsecs, count) {
      if (enable !== null && typeof enable === 'object') {
        const options = enable;
        enable = options.enable;
        initialDelayMsecs = options.initialDelay;
        intervalMsecs = options.interval;
        count = options.count;
      }
      enable = Boolean(enable);
      const initialDelay = ~~(initialDelayMsecs / 1000);
      const interval = intervalMsecs === undefined ?
        undefined : ~~(intervalMsecs / 1000);

      if (!this._handle) {
        this[kSetKeepAlive] = enable;
        this[kSetKeepAliveInitialDelay] = initialDelay;
        this[kSetKeepAliveInterval] = interval;
        this[kSetKeepAliveCount] = count;
        return this;
      }

      if (!this._handle.setKeepAlive) {
        return this;
      }

      if (enable !== this[kSetKeepAlive] ||
          (
            enable &&
            (this[kSetKeepAliveInitialDelay] !== initialDelay ||
             this[kSetKeepAliveInterval] !== interval ||
             this[kSetKeepAliveCount] !== count)
          )
      ) {
        this[kSetKeepAlive] = enable;
        this[kSetKeepAliveInitialDelay] = initialDelay;
        this[kSetKeepAliveInterval] = interval;
        this[kSetKeepAliveCount] = count;
        this._handle.setKeepAlive(enable, initialDelay, interval, count);
      }

      return this;
    };

    Socket.prototype.setTypeOfService = function(tos) {
      if (NumberIsNaN(tos)) {
        throw new ERR_INVALID_ARG_TYPE('tos', 'number', tos);
      }
      validateInt32(tos, 'tos', 0, 255);

      if (!this._handle) {
        this[kSetTOS] = tos;
        return this;
      }

      if (!this._handle.setTypeOfService) {
        this[kSetTOS] = tos;
        return this;
      }

      if (tos !== this[kSetTOS]) {
        this[kSetTOS] = tos;
        const err = this._handle.setTypeOfService(tos);

        if (err && !isWindows) {
          throw new ErrnoException(err, 'setTypeOfService');
        }
      }

      return this;
    };

    Socket.prototype.getTypeOfService = function() {
      if (!this._handle) {

        return this[kSetTOS] !== undefined ? this[kSetTOS] : 0;
      }

      if (!this._handle.getTypeOfService) {
        return this[kSetTOS] !== undefined ? this[kSetTOS] : 0;
      }

      const res = this._handle.getTypeOfService();
      if (typeof res === 'number' && res < 0) {

        if (isWindows) {
          return this[kSetTOS] !== undefined ? this[kSetTOS] : 0;
        }
        throw new ErrnoException(res, 'getTypeOfService');
      }
      return res;
    };

    Socket.prototype.address = function() {
      return this._getsockname();
    };

    ObjectDefineProperty(Socket.prototype, '_connecting', {
      __proto__: null,
      get: function() {
        return this.connecting;
      },
    });

    ObjectDefineProperty(Socket.prototype, 'pending', {
      __proto__: null,
      get() {
        return !this._handle || this.connecting;
      },
      configurable: true,
    });

    ObjectDefineProperty(Socket.prototype, 'readyState', {
      __proto__: null,
      get: function() {
        if (this.connecting) {
          return 'opening';
        } else if (this.readable && this.writable) {
          return 'open';
        } else if (this.readable && !this.writable) {
          return 'readOnly';
        } else if (!this.readable && this.writable) {
          return 'writeOnly';
        }
        return 'closed';
      },
    });

    ObjectDefineProperty(Socket.prototype, 'bufferSize', {
      __proto__: null,
      get: function() {
        if (this._handle) {
          return this.writableLength;
        }
      },
    });

    ObjectDefineProperty(Socket.prototype, kUpdateTimer, {
      __proto__: null,
      get: function() {
        return this._unrefTimer;
      },
    });

    function tryReadStart(socket) {

      debug('Socket._handle.readStart');
      socket._handle.reading = true;
      const err = socket._handle.readStart();
      if (err)
        socket.destroy(new ErrnoException(err, 'read'));
    }

    Socket.prototype._read = function(n) {
      debug(
        '_read - n', n,
        'isConnecting?', !!this.connecting,
        'hasHandle?', !!this._handle,
      );

      if (this.connecting || !this._handle) {
        debug('_read wait for connection');
        this.once('connect', () => this._read(n));
      } else if (!this._handle.reading) {
        tryReadStart(this);
      }
    };

    Socket.prototype.end = function(data, encoding, callback) {
      stream.Duplex.prototype.end.call(this,
                                       data, encoding, callback);
      return this;
    };

    Socket.prototype.resetAndDestroy = function() {
      if (this._handle) {
        if (!(this._handle instanceof TCP))
          throw new ERR_INVALID_HANDLE_TYPE();
        if (this.connecting) {
          debug('reset wait for connection');
          this.once('connect', () => this._reset());
        } else {
          this._reset();
        }
      } else {
        this.destroy(new ERR_SOCKET_CLOSED());
      }
      return this;
    };

    Socket.prototype.pause = function() {
      if (this[kBuffer] && !this.connecting && this._handle?.reading) {
        this._handle.reading = false;
        if (!this.destroyed) {
          const err = this._handle.readStop();
          if (err)
            this.destroy(new ErrnoException(err, 'read'));
        }
      }
      return stream.Duplex.prototype.pause.call(this);
    };

    Socket.prototype.resume = function() {
      if (this[kBuffer] && !this.connecting && this._handle &&
          !this._handle.reading) {
        tryReadStart(this);
      }
      return stream.Duplex.prototype.resume.call(this);
    };

    Socket.prototype.read = function(n) {
      if (this[kBuffer] && !this.connecting && this._handle &&
          !this._handle.reading) {
        tryReadStart(this);
      }
      return stream.Duplex.prototype.read.call(this, n);
    };

    function onReadableStreamEnd() {
      if (!this.allowHalfOpen) {
        this.write = writeAfterFIN;
      }
    }

    Socket.prototype.destroySoon = function() {
      if (this.writable)
        this.end();

      if (this.writableFinished)
        this.destroy();
      else
        this.once('finish', this.destroy);
    };

    Socket.prototype._destroy = function(exception, cb) {
      debug('destroy');

      this.connecting = false;

      for (let s = this; s != null; s = s._parent) {
        clearTimeout(s[kTimeout]);
      }

      debug('close');
      if (this._handle) {
        if (this !== process.stderr)
          debug('close handle');
        const isException = exception ? true : false;

        this[kBytesRead] = this._handle.bytesRead;
        this[kBytesWritten] = this._handle.bytesWritten;

        if (this.resetAndClosing) {
          this.resetAndClosing = false;
          const err = this._handle.reset(() => {
            debug('emit close');
            this.emit('close', isException);
          });
          if (err)
            this.emit('error', new ErrnoException(err, 'reset'));
        } else if (this._closeAfterHandlingError) {

          queueMicrotask(() => closeSocketHandle(this, isException, true));
        } else {
          closeSocketHandle(this, isException);
        }

        if (!this._closeAfterHandlingError) {
          this._handle.onread = noop;
          this._handle = null;
          this._sockname = null;
        }
        cb(exception);
      } else {
        cb(exception);
        process.nextTick(emitCloseNT, this);
      }

      if (this._server) {
        debug('has server');
        this._server._connections--;
        if (this._server._emitCloseIfDrained) {
          this._server._emitCloseIfDrained();
        }
      }
    };

    Socket.prototype._reset = function() {
      debug('reset connection');
      this.resetAndClosing = true;
      return this.destroy();
    };

    Socket.prototype._getpeername = function() {
      if (!this._handle || !this._handle.getpeername || this.connecting) {
        return this._peername || {};
      } else if (!this._peername) {
        const out = {};
        const err = this._handle.getpeername(out);
        if (err) return out;
        this._peername = out;
      }
      return this._peername;
    };

    function protoGetter(name, callback) {
      ObjectDefineProperty(Socket.prototype, name, {
        __proto__: null,
        configurable: false,
        enumerable: true,
        get: callback,
      });
    }

    protoGetter('bytesRead', function bytesRead() {
      return this._handle ? this._handle.bytesRead : this[kBytesRead];
    });

    protoGetter('remoteAddress', function remoteAddress() {
      return this._getpeername().address;
    });

    protoGetter('remoteFamily', function remoteFamily() {
      return this._getpeername().family;
    });

    protoGetter('remotePort', function remotePort() {
      return this._getpeername().port;
    });

    Socket.prototype._getsockname = function() {

      if (this[kBoundPath] !== undefined) {
        return { address: this[kBoundPath] };
      }
      if (!this._handle || !this._handle.getsockname) {
        return {};
      } else if (!this._sockname) {
        this._sockname = {};

        this._handle.getsockname(this._sockname);
      }
      return this._sockname;
    };

    protoGetter('localAddress', function localAddress() {
      return this._getsockname().address;
    });

    protoGetter('localPort', function localPort() {
      return this._getsockname().port;
    });

    protoGetter('localFamily', function localFamily() {
      return this._getsockname().family;
    });

    Socket.prototype[kAfterAsyncWrite] = function() {
      this[kLastWriteQueueSize] = 0;
    };

    Socket.prototype._writeGeneric = function(writev, data, encoding, cb) {

      if (this.connecting) {
        this._pendingData = data;
        this._pendingEncoding = encoding;
        this.once('connect', function connect() {
          this.off('close', onClose);
          this._writeGeneric(writev, data, encoding, cb);
        });
        function onClose() {
          cb(new ERR_SOCKET_CLOSED_BEFORE_CONNECTION());
        }
        this.once('close', onClose);
        return;
      }
      this._pendingData = null;
      this._pendingEncoding = '';

      if (!this._handle) {
        cb(new ERR_SOCKET_CLOSED());
        return false;
      }

      this._unrefTimer();

      let req;
      if (writev)
        req = writevGeneric(this, data, cb);
      else
        req = writeGeneric(this, data, encoding, cb);
      if (req.async)
        this[kLastWriteQueueSize] = req.bytes;
    };

    Socket.prototype._writev = function(chunks, cb) {
      this._writeGeneric(true, chunks, '', cb);
    };

    Socket.prototype._write = function(data, encoding, cb) {
      this._writeGeneric(false, data, encoding, cb);
    };

    protoGetter('_bytesDispatched', function _bytesDispatched() {
      return this._handle ? this._handle.bytesWritten : this[kBytesWritten];
    });

    protoGetter('bytesWritten', function bytesWritten() {
      let bytes = this._bytesDispatched;
      const data = this._pendingData;
      const encoding = this._pendingEncoding;
      const writableBuffer = this.writableBuffer;

      if (!writableBuffer)
        return undefined;

      for (const el of writableBuffer) {
        bytes += el.chunk instanceof Buffer ?
          el.chunk.length :
          Buffer.byteLength(el.chunk, el.encoding);
      }

      if (ArrayIsArray(data)) {

        for (let i = 0; i < data.length; i++) {
          const chunk = data[i];

          if (data.allBuffers || chunk instanceof Buffer)
            bytes += chunk.length;
          else
            bytes += Buffer.byteLength(chunk.chunk, chunk.encoding);
        }
      } else if (data) {

        if (typeof data !== 'string')
          bytes += data.length;
        else
          bytes += Buffer.byteLength(data, encoding);
      }

      return bytes;
    });

    function checkBindError(err, port, handle) {

      if (err === 0 && port > 0 && handle.getsockname) {
        const out = {};
        err = handle.getsockname(out);
        if (err === 0 && port !== out.port) {
          debug(`checkBindError, bound to ${out.port} instead of ${port}`);
          err = UV_EADDRINUSE;
        }
      }
      return err;
    }

    function internalConnect(
      self, address, port, addressType, localAddress, localPort, flags) {

      assert(self.connecting);

      let err;

      if (localAddress || localPort) {
        if (addressType === 4) {
          localAddress ||= DEFAULT_IPV4_ADDR;
          err = self._handle.bind(localAddress, localPort);
        } else {
          localAddress ||= DEFAULT_IPV6_ADDR;
          err = self._handle.bind6(localAddress, localPort, flags);
        }
        debug('connect: binding to localAddress: %s and localPort: %d (addressType: %d)',
              localAddress, localPort, addressType);

        err = checkBindError(err, localPort, self._handle);
        if (err) {
          const ex = new ExceptionWithHostPort(err, 'bind', localAddress, localPort);
          self.destroy(ex);
          return;
        }
      }

      debug('connect: attempting to connect to %s:%d (addressType: %d)', address, port, addressType);
      self.emit('connectionAttempt', address, port, addressType);

      if (addressType === 6 || addressType === 4) {
        if (self.blockList?.check(address, `ipv${addressType}`)) {
          self.destroy(new ERR_IP_BLOCKED(address));
          return;
        }
        const req = new TCPConnectWrap();
        req.oncomplete = afterConnect;
        req.address = address;
        req.port = port;
        req.localAddress = localAddress;
        req.localPort = localPort;
        req.addressType = addressType;

        if (addressType === 4)
          err = self._handle.connect(req, address, port);
        else
          err = self._handle.connect6(req, address, port);
      } else {
        const req = new PipeConnectWrap();
        req.address = address;
        req.oncomplete = afterConnect;

        err = self._handle.connect(req, address);
      }

      if (err) {
        const sockname = self._getsockname();
        let details;

        if (sockname) {
          details = sockname.address + ':' + sockname.port;
        }

        const ex = new ExceptionWithHostPort(err, 'connect', address, port, details);
        self.destroy(ex);
      } else if ((addressType === 6 || addressType === 4) && hasObserver('net')) {
        startPerf(self, kPerfHooksNetConnectContext, { type: 'net', name: 'connect', detail: { host: address, port } });
      }
    }

    function internalConnectMultiple(context, canceled) {
      clearTimeout(context[kTimeout]);
      const self = context.socket;

      if (self._aborted) {
        return;
      }

      if (canceled || context.current === context.addresses.length) {
        if (context.errors.length === 0) {
          self.destroy(new ERR_SOCKET_CONNECTION_TIMEOUT());
          return;
        }

        self.destroy(new NodeAggregateError(context.errors));
        return;
      }

      assert(self.connecting);

      const current = context.current++;

      if (current > 0) {
        self[kReinitializeHandle](new TCP(TCPConstants.SOCKET));
      }

      const { localPort, port, flags } = context;
      const { address, family: addressType } = context.addresses[current];
      let localAddress;
      let err;

      if (localPort) {
        if (addressType === 4) {
          localAddress = DEFAULT_IPV4_ADDR;
          err = self._handle.bind(localAddress, localPort);
        } else {
          localAddress = DEFAULT_IPV6_ADDR;
          err = self._handle.bind6(localAddress, localPort, flags);
        }

        debug('connect/multiple: binding to localAddress: %s and localPort: %d (addressType: %d)',
              localAddress, localPort, addressType);

        err = checkBindError(err, localPort, self._handle);
        if (err) {
          ArrayPrototypePush(context.errors, new ExceptionWithHostPort(err, 'bind', localAddress, localPort));
          internalConnectMultiple(context);
          return;
        }
      }

      if (self.blockList?.check(address, `ipv${addressType}`)) {
        const ex = new ERR_IP_BLOCKED(address);
        ArrayPrototypePush(context.errors, ex);
        self.emit('connectionAttemptFailed', address, port, addressType, ex);
        internalConnectMultiple(context);
        return;
      }

      debug('connect/multiple: attempting to connect to %s:%d (addressType: %d)', address, port, addressType);
      self.emit('connectionAttempt', address, port, addressType);

      const req = new TCPConnectWrap();
      req.oncomplete = FunctionPrototypeBind(afterConnectMultiple, undefined, context, current);
      req.address = address;
      req.port = port;
      req.localAddress = localAddress;
      req.localPort = localPort;
      req.addressType = addressType;

      ArrayPrototypePush(self.autoSelectFamilyAttemptedAddresses, `${address}:${port}`);

      if (addressType === 4) {
        err = self._handle.connect(req, address, port);
      } else {
        err = self._handle.connect6(req, address, port);
      }

      if (err) {
        const sockname = self._getsockname();
        let details;

        if (sockname) {
          details = sockname.address + ':' + sockname.port;
        }

        const ex = new ExceptionWithHostPort(err, 'connect', address, port, details);
        ArrayPrototypePush(context.errors, ex);

        self.emit('connectionAttemptFailed', address, port, addressType, ex);
        internalConnectMultiple(context);
        return;
      }

      if (current < context.addresses.length - 1) {
        debug('connect/multiple: setting the attempt timeout to %d ms', context.timeout);

        context[kTimeout] = setTimeout(internalConnectMultipleTimeout, context.timeout, context, req, self._handle);
      }
    }

    Socket.prototype.connect = function(...args) {
      let normalized;

      if (ArrayIsArray(args[0]) && args[0][normalizedArgsSymbol]) {
        normalized = args[0];
      } else {
        normalized = normalizeArgs(args);
      }
      const options = normalized[0];
      const cb = normalized[1];

      if (netClientSocketChannel.hasSubscribers) {
        netClientSocketChannel.publish({
          socket: this,
        });
      }

      if (cb !== null) {
        this.once('connect', cb);
      }

      if (this._parent?.connecting) {
        return this;
      }

      if (options.port === undefined && options.path == null)
        throw new ERR_MISSING_ARGS(['options', 'port', 'path']);

      if (this.write !== Socket.prototype.write)
        this.write = Socket.prototype.write;

      if (this.destroyed) {
        this._handle = null;
        this._peername = null;
        this._sockname = null;
      }

      const { path } = options;

      const pipe = this[kBoundSource] && this._handle ?
        this._handle instanceof Pipe : !!path;
      debug('pipe', pipe, path);

      if (!this._handle) {
        this._handle = pipe ?
          new Pipe(PipeConstants.SOCKET) :
          new TCP(TCPConstants.SOCKET);
        initSocketHandle(this);
      }

      this._unrefTimer();

      this.connecting = true;

      if (pipe) {
        validateString(path, 'options.path');
        defaultTriggerAsyncIdScope(
          this[async_id_symbol], internalConnect, this, path,
        );
      } else {
        lookupAndConnect(this, options);
      }
      return this;
    };

    Socket.prototype[kReinitializeHandle] = function reinitializeHandle(handle) {
      this._handle?.close();

      this._handle = handle;
      this._handle[owner_symbol] = this;

      initSocketHandle(this);
    };

    function assertTransferableSocket(socket) {
      const handle = socket._handle;
      if (handle == null || !(handle instanceof TCP) ||
          socket.destroyed || socket.connecting ||
          socket.bytesRead > 0 || socket.bytesWritten > 0 ||
          socket.readableLength > 0 || socket.writableLength > 0 ||
          socket.readableEncoding != null) {
        throw new ERR_WORKER_HANDLE_NOT_TRANSFERABLE('net.Socket');
      }
    }

    Socket.prototype[kTransferList] = function() {
      assertTransferableSocket(this);
      return [this._handle];
    };

    Socket.prototype[kTransfer] = function() {
      assertTransferableSocket(this);
      const handle = this._handle;
      const data = {
        handle,
        allowHalfOpen: this.allowHalfOpen,
      };

      this._handle = null;
      this.destroy();
      return {
        data,
        deserializeInfo: 'net:Socket',
      };
    };

    Socket.prototype[kDeserialize] = function(data) {
      const handle = data?.handle;
      if (handle == null || !(handle instanceof TCP)) {
        throw new ERR_WORKER_HANDLE_NOT_TRANSFERABLE('net.Socket');
      }
      this.allowHalfOpen = Boolean(data.allowHalfOpen);
      this[kReinitializeHandle](handle);
      this.readable = this.writable = true;
    };

    function socketToDnsFamily(family) {
      switch (family) {
        case 'IPv4':
          return 4;
        case 'IPv6':
          return 6;
      }

      return family;
    }

    function lookupAndConnect(self, options) {
      const { localAddress, localPort } = options;
      const host = options.host || 'localhost';
      let { port, autoSelectFamilyAttemptTimeout, autoSelectFamily } = options;

      validateStringWithoutNullBytes(host, 'options.host');

      if (self[kBoundSource]) {
        if (localAddress !== undefined || localPort !== undefined) {
          throw new ERR_INVALID_ARG_VALUE(
            'options',
            options,
            'localAddress and localPort cannot be used with an adopted bound socket');
        }
        autoSelectFamily = false;
      }

      if (localAddress && !isIP(localAddress)) {
        throw new ERR_INVALID_IP_ADDRESS(localAddress);
      }

      if (localPort) {
        validateNumber(localPort, 'options.localPort');
      }

      if (port !== undefined) {
        if (typeof port !== 'number' && typeof port !== 'string') {
          throw new ERR_INVALID_ARG_TYPE('options.port',
                                         ['number', 'string'], port);
        }
        validatePort(port);
      }
      port |= 0;

      if (autoSelectFamily != null) {
        validateBoolean(autoSelectFamily, 'options.autoSelectFamily');
      } else {
        autoSelectFamily = autoSelectFamilyDefault;
      }

      if (autoSelectFamilyAttemptTimeout != null) {
        validateInt32(autoSelectFamilyAttemptTimeout, 'options.autoSelectFamilyAttemptTimeout', 1);

        if (autoSelectFamilyAttemptTimeout < 10) {
          autoSelectFamilyAttemptTimeout = 10;
        }
      } else {
        autoSelectFamilyAttemptTimeout = autoSelectFamilyAttemptTimeoutDefault;
      }

      const addressType = isIP(host);
      if (addressType) {

        if (self[kBoundSource]) {
          defaultTriggerAsyncIdScope(
            self[async_id_symbol],
            internalConnect,
            self, host, port, addressType, localAddress, localPort,
          );
          return;
        }
        defaultTriggerAsyncIdScope(self[async_id_symbol], process.nextTick, () => {
          if (self.connecting)
            defaultTriggerAsyncIdScope(
              self[async_id_symbol],
              internalConnect,
              self, host, port, addressType, localAddress, localPort,
            );
        });
        return;
      }

      if (options.lookup != null)
        validateFunction(options.lookup, 'options.lookup');

      if (dns === undefined) dns = require('dns');
      const dnsopts = {
        family: socketToDnsFamily(options.family),
        hints: options.hints || 0,
      };

      if (!isWindows &&
          dnsopts.family !== 4 &&
          dnsopts.family !== 6 &&
          dnsopts.hints === 0) {
        dnsopts.hints = dns.ADDRCONFIG;
      }

      debug('connect: find host', host);
      debug('connect: dns options', dnsopts);
      self._host = host;
      const lookup = options.lookup || dns.lookup;

      if (dnsopts.family !== 4 && dnsopts.family !== 6 && !localAddress && autoSelectFamily) {
        debug('connect: autodetecting');

        dnsopts.all = true;
        defaultTriggerAsyncIdScope(self[async_id_symbol], function() {
          lookupAndConnectMultiple(
            self,
            async_id_symbol,
            lookup,
            host,
            options,
            dnsopts,
            port,
            localAddress,
            localPort,
            autoSelectFamilyAttemptTimeout,
          );
        });

        return;
      }

      defaultTriggerAsyncIdScope(self[async_id_symbol], function() {
        lookup(host, dnsopts, function emitLookup(err, ip, addressType) {
          self.emit('lookup', err, ip, addressType, host);

          if (!self.connecting) return;

          if (err) {

            process.nextTick(connectErrorNT, self, err);
          } else if ((typeof ip !== 'string') || !isIP(ip)) {
            err = new ERR_INVALID_IP_ADDRESS(ip);
            process.nextTick(connectErrorNT, self, err);
          } else if (addressType !== 4 && addressType !== 6) {
            err = new ERR_INVALID_ADDRESS_FAMILY(addressType,
                                                 options.host,
                                                 options.port);
            process.nextTick(connectErrorNT, self, err);
          } else {
            self._unrefTimer();
            defaultTriggerAsyncIdScope(
              self[async_id_symbol],
              internalConnect,
              self, ip, port, addressType, localAddress, localPort,
            );
          }
        });
      });
    }

    function lookupAndConnectMultiple(
      self, async_id_symbol, lookup, host, options, dnsopts, port, localAddress, localPort, timeout,
    ) {
      defaultTriggerAsyncIdScope(self[async_id_symbol], function emitLookup() {
        lookup(host, dnsopts, function emitLookup(err, addresses) {

          if (!self.connecting) {
            return;
          } else if (err) {
            self.emit('lookup', err, undefined, undefined, host);

            process.nextTick(connectErrorNT, self, err);
            return;
          }

          const validAddresses = [[], []];
          const validIps = [[], []];
          let destinations;
          for (let i = 0, l = addresses.length; i < l; i++) {
            const address = addresses[i];
            const { address: ip, family: addressType } = address;
            self.emit('lookup', err, ip, addressType, host);

            if (!self.connecting) {
              return;
            }
            if (isIP(ip) && (addressType === 4 || addressType === 6)) {
              destinations ||= addressType === 6 ? { 6: 0, 4: 1 } : { 4: 0, 6: 1 };

              const destination = destinations[addressType];

              if (!ArrayPrototypeIncludes(validIps[destination], ip)) {
                ArrayPrototypePush(validAddresses[destination], address);
                ArrayPrototypePush(validIps[destination], ip);
              }
            }
          }

          if (!validAddresses[0].length && !validAddresses[1].length) {
            const { address: firstIp, family: firstAddressType } = addresses[0];

            if (!isIP(firstIp)) {
              err = new ERR_INVALID_IP_ADDRESS(firstIp);
              process.nextTick(connectErrorNT, self, err);
            } else if (firstAddressType !== 4 && firstAddressType !== 6) {
              err = new ERR_INVALID_ADDRESS_FAMILY(firstAddressType,
                                                   options.host,
                                                   options.port);
              process.nextTick(connectErrorNT, self, err);
            }

            return;
          }

          const toAttempt = [];
          for (let i = 0, l = MathMax(validAddresses[0].length, validAddresses[1].length); i < l; i++) {
            if (i in validAddresses[0]) {
              ArrayPrototypePush(toAttempt, validAddresses[0][i]);
            }
            if (i in validAddresses[1]) {
              ArrayPrototypePush(toAttempt, validAddresses[1][i]);
            }
          }

          if (toAttempt.length === 1) {
            debug('connect/multiple: only one address found, switching back to single connection');
            const { address: ip, family: addressType } = toAttempt[0];

            self._unrefTimer();
            defaultTriggerAsyncIdScope(
              self[async_id_symbol],
              internalConnect,
              self,
              ip,
              port,
              addressType,
              localAddress,
              localPort,
            );

            return;
          }

          self.autoSelectFamilyAttemptedAddresses = [];
          debug('connect/multiple: will try the following addresses', toAttempt);

          const context = {
            socket: self,
            addresses: toAttempt,
            current: 0,
            port,
            localPort,
            timeout,
            [kTimeout]: null,
            errors: [],
          };

          self._unrefTimer();
          defaultTriggerAsyncIdScope(self[async_id_symbol], internalConnectMultiple, context);
        });
      });
    }

    function connectErrorNT(self, err) {
      self.destroy(err);
    }

    Socket.prototype.ref = function() {
      if (!this._handle) {
        this.once('connect', this.ref);
        return this;
      }

      if (typeof this._handle.ref === 'function') {
        this._handle.ref();
      }

      return this;
    };

    Socket.prototype.unref = function() {
      if (!this._handle) {
        this.once('connect', this.unref);
        return this;
      }

      if (typeof this._handle.unref === 'function') {
        this._handle.unref();
      }

      return this;
    };

    function afterConnect(status, handle, req, readable, writable) {
      const self = handle[owner_symbol];

      if (self.destroyed) {
        return;
      }

      debug('afterConnect');

      assert(self.connecting);
      self.connecting = false;
      self._sockname = null;

      if (status === 0) {
        if (self.readable && !readable) {
          self.push(null);
          self.read();
        }
        if (self.writable && !writable) {
          self.end();
        }
        self._unrefTimer();

        if (self[kSetNoDelay] && self._handle.setNoDelay) {
          self._handle.setNoDelay(true);
        }

        if (self[kSetKeepAlive] && self._handle.setKeepAlive) {
          self._handle.setKeepAlive(true, self[kSetKeepAliveInitialDelay],
                                    self[kSetKeepAliveInterval],
                                    self[kSetKeepAliveCount]);
        }

        if (self[kSetTOS] !== undefined && self._handle.setTypeOfService) {
          const err = self._handle.setTypeOfService(self[kSetTOS]);

          if (err && err !== UV_EBADF && !isWindows) {
            self.emit('error', new ErrnoException(err, 'setTypeOfService'));
          }
        }

        self.emit('connect');
        self.emit('ready');

        if (readable && !self.isPaused())
          self.read(0);
        if (self[kPerfHooksNetConnectContext] && hasObserver('net')) {
          stopPerf(self, kPerfHooksNetConnectContext);
        }
      } else {
        let details;
        if (req.localAddress && req.localPort) {
          details = req.localAddress + ':' + req.localPort;
        }
        const ex = new ExceptionWithHostPort(status,
                                             'connect',
                                             req.address,
                                             req.port,
                                             details);
        if (details) {
          ex.localAddress = req.localAddress;
          ex.localPort = req.localPort;
        }

        self.emit('connectionAttemptFailed', req.address, req.port, req.addressType, ex);
        self.destroy(ex);
      }
    }

    function addClientAbortSignalOption(self, options) {
      validateAbortSignal(options.signal, 'options.signal');
      const { signal } = options;
      let disposable;

      function onAbort() {
        disposable?.[SymbolDispose]();
        self._aborted = true;
      }

      if (signal.aborted) {
        process.nextTick(onAbort);
      } else {
        process.nextTick(() => {
          disposable = addAbortListener(signal, onAbort);
        });
      }
    }

    function createConnectionError(req, status) {
      let details;

      if (req.localAddress && req.localPort) {
        details = req.localAddress + ':' + req.localPort;
      }

      const ex = new ExceptionWithHostPort(status,
                                           'connect',
                                           req.address,
                                           req.port,
                                           details);
      if (details) {
        ex.localAddress = req.localAddress;
        ex.localPort = req.localPort;
      }

      return ex;
    }

    function afterConnectMultiple(context, current, status, handle, req, readable, writable) {
      debug('connect/multiple: connection attempt to %s:%s completed with status %s', req.address, req.port, status);

      clearTimeout(context[kTimeout]);

      if (status === 0 && current !== context.current - 1) {
        debug('connect/multiple: ignoring successful but timedout connection to %s:%s', req.address, req.port);
        handle.close();
        return;
      }

      const self = context.socket;

      if (status !== 0) {
        const ex = createConnectionError(req, status);
        ArrayPrototypePush(context.errors, ex);

        self.emit('connectionAttemptFailed', req.address, req.port, req.addressType, ex);

        if (context.socket.connecting) {
          internalConnectMultiple(context, status === UV_ECANCELED);
        }

        return;
      }

      if (hasObserver('net')) {
        startPerf(
          self,
          kPerfHooksNetConnectContext,
          { type: 'net', name: 'connect', detail: { host: req.address, port: req.port } },
        );
      }

      afterConnect(status, self._handle, req, readable, writable);
    }

    function internalConnectMultipleTimeout(context, req, handle) {
      debug('connect/multiple: connection to %s:%s timed out', req.address, req.port);
      context.socket.emit('connectionAttemptTimeout', req.address, req.port, req.addressType);

      req.oncomplete = undefined;
      ArrayPrototypePush(context.errors, createConnectionError(req, UV_ETIMEDOUT));
      handle.close();

      if (context.socket.connecting) {
        internalConnectMultiple(context);
      }
    }

    function addServerAbortSignalOption(self, options) {
      if (options?.signal === undefined) {
        return;
      }
      validateAbortSignal(options.signal, 'options.signal');
      const { signal } = options;
      const onAborted = () => {
        self.close();
      };
      if (signal.aborted) {
        process.nextTick(onAborted);
      } else {
        const disposable = addAbortListener(signal, onAborted);
        self.once('close', disposable[SymbolDispose]);
      }
    }

    function Server(options, connectionListener) {
      if (!(this instanceof Server))
        return new Server(options, connectionListener);

      EventEmitter.call(this);

      markTransferMode(this, false, true);

      if (typeof options === 'function') {
        connectionListener = options;
        options = kEmptyObject;
        this.on('connection', connectionListener);
      } else if (options == null || typeof options === 'object') {
        options = { ...options };

        if (typeof connectionListener === 'function') {
          this.on('connection', connectionListener);
        }
      } else {
        throw new ERR_INVALID_ARG_TYPE('options', 'Object', options);
      }
      if (options.keepAliveInitialDelay !== undefined) {
        validateNumber(
          options.keepAliveInitialDelay, 'options.keepAliveInitialDelay',
        );

        if (options.keepAliveInitialDelay < 0) {
          options.keepAliveInitialDelay = 0;
        }
      }
      if (options.highWaterMark !== undefined) {
        validateNumber(
          options.highWaterMark, 'options.highWaterMark',
        );

        if (options.highWaterMark < 0) {
          options.highWaterMark = getDefaultHighWaterMark();
        }
      }

      this._connections = 0;

      this[async_id_symbol] = -1;
      this._handle = null;
      this._usingWorkers = false;
      this._workers = [];
      this._unref = false;
      this._listeningId = 1;

      this.allowHalfOpen = options.allowHalfOpen || false;
      this.pauseOnConnect = !!options.pauseOnConnect;
      this.noDelay = Boolean(options.noDelay);
      this.keepAlive = Boolean(options.keepAlive);
      this.keepAliveInitialDelay = ~~(options.keepAliveInitialDelay / 1000);
      this.highWaterMark = options.highWaterMark ?? getDefaultHighWaterMark();
      if (options.blockList) {
        if (!module.exports.BlockList.isBlockList(options.blockList)) {
          throw new ERR_INVALID_ARG_TYPE('options.blockList', 'net.BlockList', options.blockList);
        }
        this.blockList = options.blockList;
      }
    }
    ObjectSetPrototypeOf(Server.prototype, EventEmitter.prototype);
    ObjectSetPrototypeOf(Server, EventEmitter);

    function toNumber(x) { return (x = Number(x)) >= 0 ? x : false; }

    function createServerHandle(address, port, addressType, fd, flags) {
      let err = 0;

      let handle;

      let isTCP = false;
      if (typeof fd === 'number' && fd >= 0) {
        try {
          handle = createHandle(fd, true);
        } catch (e) {

          debug('listen invalid fd=%d:', fd, e.message);
          return UV_EINVAL;
        }

        err = handle.open(fd);
        if (err)
          return err;

        assert(!address && !port);
      } else if (port === -1 && addressType === -1) {
        handle = new Pipe(PipeConstants.SERVER);
        if (isWindows) {
          const instances = NumberParseInt(process.env.NODE_PENDING_PIPE_INSTANCES);
          if (!NumberIsNaN(instances)) {
            handle.setPendingInstances(instances);
          }
        }
      } else {
        handle = new TCP(TCPConstants.SERVER);
        isTCP = true;
      }

      if (address || port || isTCP) {
        debug('bind to', address || 'any');
        if (!address) {

          err = handle.bind6(DEFAULT_IPV6_ADDR, port, flags);
          if (err) {
            handle.close();

            return createServerHandle(DEFAULT_IPV4_ADDR, port, undefined, undefined, flags);
          }
        } else if (addressType === 6) {
          err = handle.bind6(address, port, flags);
        } else {
          err = handle.bind(address, port, flags);
        }
      }

      if (err) {
        handle.close();
        return err;
      }

      return handle;
    }

    function setupListenHandle(address, port, addressType, backlog, fd, flags) {
      debug('setupListenHandle', address, port, addressType, backlog, fd);

      if (this._handle) {
        debug('setupListenHandle: have a handle already');
      } else {
        debug('setupListenHandle: create a handle');

        let rval = null;

        if (!address && typeof fd !== 'number') {
          rval = createServerHandle(DEFAULT_IPV6_ADDR, port, 6, fd, flags);

          if (typeof rval === 'number') {
            rval = null;
            address = DEFAULT_IPV4_ADDR;
            addressType = 4;
          } else {
            address = DEFAULT_IPV6_ADDR;
            addressType = 6;
          }
        }

        if (rval === null)
          rval = createServerHandle(address, port, addressType, fd, flags);

        if (typeof rval === 'number') {
          const error = new UVExceptionWithHostPort(rval, 'listen', address, port);

          if (netServerListen.hasSubscribers) {
            netServerListen.error.publish({ server: this, error });
          }

          process.nextTick(emitErrorNT, this, error);
          return;
        }
        this._handle = rval;
      }

      this[async_id_symbol] = getNewAsyncId(this._handle);
      this._handle.onconnection = onconnection;
      this._handle[owner_symbol] = this;

      const err = this._handle.listen(backlog || 511);

      if (err) {
        const ex = new UVExceptionWithHostPort(err, 'listen', address, port);
        this._handle.close();
        this._handle = null;

        if (netServerListen.hasSubscribers) {
          netServerListen.error.publish({ server: this, error: ex });
        }

        defaultTriggerAsyncIdScope(this[async_id_symbol],
                                   process.nextTick,
                                   emitErrorNT,
                                   this,
                                   ex);
        return;
      }

      if (netServerListen.hasSubscribers) {
        netServerListen.asyncEnd.publish({ server: this });
      }

      this._connectionKey = addressType + ':' + address + ':' + port;

      if (this._unref)
        this.unref();

      defaultTriggerAsyncIdScope(this[async_id_symbol],
                                 process.nextTick,
                                 emitListeningNT,
                                 this);
    }

    Server.prototype._listen2 = setupListenHandle;

    function assertTransferableServer(server) {
      if (server._handle == null || !(server._handle instanceof TCP)) {
        throw new ERR_WORKER_HANDLE_NOT_TRANSFERABLE('net.Server');
      }
    }

    Server.prototype[kTransferList] = function() {
      assertTransferableServer(this);
      return [this._handle];
    };

    Server.prototype[kTransfer] = function() {
      assertTransferableServer(this);
      const handle = this._handle;
      const data = {
        handle,

        allowHalfOpen: this.allowHalfOpen,
        pauseOnConnect: this.pauseOnConnect,
        noDelay: this.noDelay,
        keepAlive: this.keepAlive,
        keepAliveInitialDelay: this.keepAliveInitialDelay * 1000,
        highWaterMark: this.highWaterMark,
      };

      this._handle = null;
      return {
        data,
        deserializeInfo: 'net:Server',
      };
    };

    Server.prototype[kDeserialize] = function(data) {
      const { handle, ...options } = data ?? {};
      if (handle == null || !(handle instanceof TCP)) {
        throw new ERR_WORKER_HANDLE_NOT_TRANSFERABLE('net.Server');
      }
      this.allowHalfOpen = Boolean(options.allowHalfOpen);
      this.pauseOnConnect = Boolean(options.pauseOnConnect);
      this.noDelay = Boolean(options.noDelay);
      this.keepAlive = Boolean(options.keepAlive);
      this.keepAliveInitialDelay = ~~(options.keepAliveInitialDelay / 1000);
      this.highWaterMark = options.highWaterMark ?? getDefaultHighWaterMark();

      this.listen(handle);
    };

    function emitErrorNT(self, err) {
      self.emit('error', err);
    }

    function emitListeningNT(self) {

      if (self._handle)
        self.emit('listening');
    }

    function listenInCluster(server, address, port, addressType,
                             backlog, fd, exclusive, flags, options) {
      exclusive = !!exclusive;

      if (cluster === undefined) cluster = require('cluster');

      if (cluster.isPrimary || exclusive) {

        server._listen2(address, port, addressType, backlog, fd, flags);
        return;
      }

      const serverQuery = {
        address: address,
        port: port,
        addressType: addressType,
        fd: fd,
        flags,
        backlog,
        ...options,
      };
      const listeningId = server._listeningId;

      cluster._getServer(server, serverQuery, listenOnPrimaryHandle);
      function listenOnPrimaryHandle(err, handle) {
        if (listeningId !== server._listeningId) {
          handle.close();
          return;
        }
        err = checkBindError(err, port, handle);

        if (err) {
          const ex = new ExceptionWithHostPort(err, 'bind', address, port);
          return server.emit('error', ex);
        }

        if (server._handle) {
          server._handle.close();
        }

        server._handle = handle;

        server._listen2(address, port, addressType, backlog, fd, flags);
      }
    }

    Server.prototype.listen = function(...args) {
      const normalized = normalizeArgs(args);
      let options = normalized[0];
      const cb = normalized[1];

      if (this._handle) {
        throw new ERR_SERVER_ALREADY_LISTEN();
      }

      if (netServerListen.hasSubscribers) {
        netServerListen.asyncStart.publish({ server: this, options });
      }

      if (cb !== null) {
        this.once('listening', cb);
      }
      const backlogFromArgs =

        toNumber(args.length > 1 && args[1]) ||
        toNumber(args.length > 2 && args[2]);

      let boundSocket = null;
      if (options instanceof BoundSocket) {
        boundSocket = options;
      } else if (options.handle instanceof BoundSocket) {
        boundSocket = options.handle;
      }
      if (boundSocket !== null) {
        const boundPath = boundSocket[kBoundSocketPath];
        this._handle = boundSocket[kBoundSocketConsume]();

        if (boundPath !== undefined) {
          this._pipeName = boundPath;
        }
        this[async_id_symbol] = this._handle.getAsyncId();
        this._listeningId++;
        listenInCluster(this, null, -1, -1, backlogFromArgs, undefined, true);
        return this;
      }
      options = options._handle || options.handle || options;
      const flags = getFlags(options);

      this._listeningId++;

      if (options instanceof TCP) {
        this._handle = options;
        this[async_id_symbol] = this._handle.getAsyncId();
        listenInCluster(this, null, -1, -1, backlogFromArgs, undefined, true);
        return this;
      }
      addServerAbortSignalOption(this, options);

      if (typeof options.fd === 'number' && options.fd >= 0) {
        listenInCluster(this, null, null, null, backlogFromArgs, options.fd);
        return this;
      }

      if (args.length === 0 || typeof args[0] === 'function' ||
          (options.port === undefined && 'port' in options) ||
          options.port === null) {
        options.port = 0;
      }

      let backlog;
      if (typeof options.port === 'number' || typeof options.port === 'string') {
        validatePort(options.port, 'options.port');
        backlog = options.backlog || backlogFromArgs;
        if (options.reusePort === true) {
          options.exclusive = true;
        }

        if (options.host) {
          lookupAndListen(this, options.port | 0, options.host, backlog,
                          options.exclusive, flags);
        } else {

          listenInCluster(this, null, options.port | 0, 4,
                          backlog, undefined, options.exclusive, flags);
        }
        return this;
      }

      if (options.path && isPipeName(options.path)) {

        if (options.path[0] === '\0' &&
            (options.readableAll || options.writableAll)) {
          const msg = 'can not set readableAll or writableAllt to true when path is abstract unix socket';
          throw new ERR_INVALID_ARG_VALUE('options', options, msg);
        }
        const pipeName = this._pipeName = options.path;
        backlog = options.backlog || backlogFromArgs;
        listenInCluster(this,
                        pipeName,
                        -1,
                        -1,
                        backlog,
                        undefined,
                        options.exclusive,
                        undefined,
                        {
                          readableAll: options.readableAll,
                          writableAll: options.writableAll,
                        });

        if (!this._handle) {

          return this;
        }

        let mode = 0;
        if (options.readableAll === true)
          mode |= PipeConstants.UV_READABLE;
        if (options.writableAll === true)
          mode |= PipeConstants.UV_WRITABLE;
        if (mode !== 0) {
          const err = this._handle.fchmod(mode);
          if (err) {
            this._handle.close();
            this._handle = null;
            throw new ErrnoException(err, 'uv_pipe_chmod');
          }
        }
        return this;
      }

      if (!(('port' in options) || ('path' in options))) {
        throw new ERR_INVALID_ARG_VALUE('options', options,
                                        'must have the property "port" or "path"');
      }

      throw new ERR_INVALID_ARG_VALUE('options', options);
    };

    function isIpv6LinkLocal(ip) {
      if (!isIPv6(ip)) { return false; }

      const ipv6Buffer = convertIpv6StringToBuffer(ip);
      const firstByte = ipv6Buffer[0];
      const secondByte = ipv6Buffer[1];

      const isFirstByteCorrect = (firstByte === 0xfe);
      const isSecondByteCorrect = (secondByte & 0xc0) === 0x80;

      return isFirstByteCorrect && isSecondByteCorrect;
    }

    function filterOnlyValidAddress(addresses) {

      for (const address of addresses) {
        if (!isIpv6LinkLocal(address.address)) {
          return address;
        }
      }

      return addresses[0];
    }

    function lookupAndListen(self, port, address, backlog,
                             exclusive, flags) {
      if (dns === undefined) dns = require('dns');
      const listeningId = self._listeningId;

      dns.lookup(address, { all: true }, (err, addresses) => {
        if (listeningId !== self._listeningId) {
          return;
        }
        if (err) {
          self.emit('error', err);
        } else {
          const validAddress = filterOnlyValidAddress(addresses);
          const family = validAddress?.family || 4;

          listenInCluster(self, validAddress.address, port, family,
                          backlog, undefined, exclusive, flags);
        }
      });
    }

    ObjectDefineProperty(Server.prototype, 'listening', {
      __proto__: null,
      get: function() {
        return !!this._handle;
      },
      configurable: true,
      enumerable: true,
    });

    Server.prototype.address = function() {
      if (this._handle?.getsockname) {
        const out = {};
        const err = this._handle.getsockname(out);
        if (err) {
          throw new ErrnoException(err, 'address');
        }
        return out;
      } else if (this._pipeName) {
        return this._pipeName;
      }
      return null;
    };

    function onconnection(err, clientHandle) {
      const handle = this;
      const self = handle[owner_symbol];

      debug('onconnection');

      if (err) {
        self.emit('error', new ErrnoException(err, 'accept'));
        return;
      }

      if (self.maxConnections != null && self._connections >= self.maxConnections) {
        if (clientHandle.getsockname || clientHandle.getpeername) {
          const data = { __proto__: null };
          if (clientHandle.getsockname) {
            const localInfo = { __proto__: null };
            clientHandle.getsockname(localInfo);
            data.localAddress = localInfo.address;
            data.localPort = localInfo.port;
            data.localFamily = localInfo.family;
          }
          if (clientHandle.getpeername) {
            const remoteInfo = { __proto__: null };
            clientHandle.getpeername(remoteInfo);
            data.remoteAddress = remoteInfo.address;
            data.remotePort = remoteInfo.port;
            data.remoteFamily = remoteInfo.family;
          }
          self.emit('drop', data);
        } else {
          self.emit('drop');
        }
        clientHandle.close();
        return;
      }
      if (self.blockList && typeof clientHandle.getpeername === 'function') {
        const remoteInfo = { __proto__: null };
        clientHandle.getpeername(remoteInfo);
        const addressType = isIP(remoteInfo.address);
        if (addressType && self.blockList.check(remoteInfo.address, `ipv${addressType}`)) {
          clientHandle.close();
          return;
        }
      }
      const socket = new Socket({
        handle: clientHandle,
        allowHalfOpen: self.allowHalfOpen,
        pauseOnCreate: self.pauseOnConnect,
        readable: true,
        writable: true,
        readableHighWaterMark: self.highWaterMark,
        writableHighWaterMark: self.highWaterMark,
      });

      if (self.noDelay && clientHandle.setNoDelay) {
        socket[kSetNoDelay] = true;
        clientHandle.setNoDelay(true);
      }
      if (self.keepAlive && clientHandle.setKeepAlive) {
        socket[kSetKeepAlive] = true;
        socket[kSetKeepAliveInitialDelay] = self.keepAliveInitialDelay;
        clientHandle.setKeepAlive(true, self.keepAliveInitialDelay);
      }

      self._connections++;
      socket.server = self;
      socket._server = self;
      self.emit('connection', socket);
      if (netServerSocketChannel.hasSubscribers) {
        netServerSocketChannel.publish({
          socket,
        });
      }
    }

    Server.prototype.getConnections = function(cb) {
      const self = this;

      function end(err, connections) {
        defaultTriggerAsyncIdScope(self[async_id_symbol],
                                   process.nextTick,
                                   cb,
                                   err,
                                   connections);
      }

      if (!this._usingWorkers) {
        end(null, this._connections);
        return this;
      }

      let left = this._workers.length;
      let total = this._connections;

      function oncount(err, count) {
        if (err) {
          left = -1;
          return end(err);
        }

        total += count;
        if (--left === 0) return end(null, total);
      }

      for (let n = 0; n < this._workers.length; n++) {
        this._workers[n].getConnections(oncount);
      }

      return this;
    };

    Server.prototype.close = function(cb) {
      this._listeningId++;
      if (typeof cb === 'function') {
        if (!this._handle) {
          this.once('close', function close() {
            cb(new ERR_SERVER_NOT_RUNNING());
          });
        } else {
          this.once('close', cb);
        }
      }

      if (this._handle) {
        this._handle.close();
        this._handle = null;
      }

      if (this._usingWorkers) {
        let left = this._workers.length;
        const onWorkerClose = () => {
          if (--left !== 0) return;

          this._connections = 0;
          this._emitCloseIfDrained();
        };

        this._connections++;

        for (let n = 0; n < this._workers.length; n++)
          this._workers[n].close(onWorkerClose);
      } else {
        this._emitCloseIfDrained();
      }

      return this;
    };

    Server.prototype[SymbolAsyncDispose] = async function() {
      if (!this._handle) {
        return;
      }
      await FunctionPrototypeCall(promisify(this.close), this);
    };

    Server.prototype._emitCloseIfDrained = function() {
      debug('SERVER _emitCloseIfDrained');

      if (this._handle || this._connections) {
        debug('SERVER handle? %j   connections? %d',
              !!this._handle, this._connections);
        return;
      }

      defaultTriggerAsyncIdScope(this[async_id_symbol],
                                 process.nextTick,
                                 emitCloseNT,
                                 this);
    };

    function emitCloseNT(self) {
      debug('SERVER: emit close');
      self.emit('close');
    }

    Server.prototype[EventEmitter.captureRejectionSymbol] = function(
      err, event, sock) {

      switch (event) {
        case 'connection':
          sock.destroy(err);
          break;
        default:
          this.emit('error', err);
      }
    };

    ObjectDefineProperty(TCP.prototype, 'owner', {
      __proto__: null,
      get() { return this[owner_symbol]; },
      set(v) { return this[owner_symbol] = v; },
    });

    ObjectDefineProperty(Socket.prototype, '_handle', {
      __proto__: null,
      get() { return this[kHandle]; },
      set(v) { return this[kHandle] = v; },
    });

    Server.prototype._setupWorker = function(socketList) {
      this._usingWorkers = true;
      this._workers.push(socketList);
      socketList.once('exit', (socketList) => {
        const index = ArrayPrototypeIndexOf(this._workers, socketList);
        this._workers.splice(index, 1);
      });
    };

    Server.prototype.ref = function() {
      this._unref = false;

      if (this._handle)
        this._handle.ref();

      return this;
    };

    Server.prototype.unref = function() {
      this._unref = true;

      if (this._handle)
        this._handle.unref();

      return this;
    };

    module.exports = {
      _createServerHandle: createServerHandle,
      _normalizeArgs: normalizeArgs,
      _TransferredBoundSocket,
      get BlockList() {
        BlockList ??= require('internal/blocklist').BlockList;
        return BlockList;
      },
      get SocketAddress() {
        SocketAddress ??= require('internal/socketaddress').SocketAddress;
        return SocketAddress;
      },
      BoundSocket,
      connect,
      createConnection: connect,
      createServer,
      isIP: isIP,
      isIPv4: isIPv4,
      isIPv6: isIPv6,
      Server,
      Socket,
      Stream: Socket,
      getDefaultAutoSelectFamily,
      setDefaultAutoSelectFamily,
      getDefaultAutoSelectFamilyAttemptTimeout,
      setDefaultAutoSelectFamilyAttemptTimeout,
    };
  },

  "internal/blocklist": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayIsArray,
      Boolean,
      JSONParse,
      NumberIsNaN,
      NumberParseInt,
      ObjectFreeze,
      ObjectSetPrototypeOf,
      StringPrototypeIncludes,
      StringPrototypeLastIndexOf,
      StringPrototypeSlice,
      StringPrototypeToLowerCase,
      Symbol,
    } = primordials;

    const {
      BlockList: BlockListHandle,
      AF_INET,
      AF_INET6,
    } = internalBinding('block_list');

    const {
      customInspectSymbol: kInspect,
    } = require('internal/util');

    const {
      SocketAddress,
      kHandle: kSocketAddressHandle,
    } = require('internal/socketaddress');

    const {
      markTransferMode,
      kClone,
      kDeserialize,
    } = require('internal/worker/js_transferable');

    const { inspect } = require('internal/util/inspect');

    const kHandle = Symbol('kHandle');
    const { owner_symbol } = internalBinding('symbols');

    const {
      ERR_INVALID_ARG_VALUE,
      ERR_INVALID_ARG_TYPE,
    } = require('internal/errors').codes;

    const { validateArray, validateInt32, validateString } = require('internal/validators');

    function parseCIDR(cidr) {
      validateString(cidr, 'cidr');
      const slash = StringPrototypeLastIndexOf(cidr, '/');
      if (slash === -1) {
        throw new ERR_INVALID_ARG_VALUE('cidr', cidr, 'must contain a prefix length (e.g. "10.0.0.0/8")');
      }
      const address = StringPrototypeSlice(cidr, 0, slash);
      const prefixStr = StringPrototypeSlice(cidr, slash + 1);
      const prefix = NumberParseInt(prefixStr, 10);
      if (NumberIsNaN(prefix) || `${prefix}` !== prefixStr) {
        throw new ERR_INVALID_ARG_VALUE('cidr', cidr, 'prefix length must be a valid integer');
      }
      const family = StringPrototypeIncludes(address, ':') ? 'ipv6' : 'ipv4';
      return { address, prefix, family };
    }

    class BlockList {
      constructor() {
        markTransferMode(this, true, false);
        this[kHandle] = new BlockListHandle();
        this[kHandle][owner_symbol] = this;
      }

      static isBlockList(value) {
        return value?.[kHandle] !== undefined;
      }

      static PRIVATE_RANGES = ObjectFreeze([

        '10.0.0.0/8',
        '172.16.0.0/12',
        '192.168.0.0/16',

        '127.0.0.0/8',
        '::1/128',

        '169.254.0.0/16',
        'fe80::/10',

        'fc00::/7',
      ]);

      [kInspect](depth, options) {
        if (depth < 0)
          return this;

        const opts = {
          ...options,
          depth: options.depth == null ? null : options.depth - 1,
        };

        return `BlockList ${inspect({
          rules: this.rules,
        }, opts)}`;
      }

      addAddress(address, family = 'ipv4') {
        if (!SocketAddress.isSocketAddress(address)) {
          validateString(address, 'address');
          validateString(family, 'family');
          address = new SocketAddress({
            address,
            family,
          });
        }
        this[kHandle].addAddress(address[kSocketAddressHandle]);
      }

      addAddresses(addresses, family = 'ipv4') {
        validateArray(addresses, 'addresses');
        validateString(family, 'family');
        const handles = [];
        for (let i = 0; i < addresses.length; i++) {
          let address = addresses[i];
          if (!SocketAddress.isSocketAddress(address)) {
            validateString(address, `addresses[${i}]`);
            address = new SocketAddress({ address, family });
          }
          handles.push(address[kSocketAddressHandle]);
        }
        this[kHandle].addAddresses(handles);
      }

      addRange(start, end, family = 'ipv4') {
        if (!SocketAddress.isSocketAddress(start)) {
          validateString(start, 'start');
          validateString(family, 'family');
          start = new SocketAddress({
            address: start,
            family,
          });
        }
        if (!SocketAddress.isSocketAddress(end)) {
          validateString(end, 'end');
          validateString(family, 'family');
          end = new SocketAddress({
            address: end,
            family,
          });
        }
        const ret = this[kHandle].addRange(
          start[kSocketAddressHandle],
          end[kSocketAddressHandle]);
        if (ret === false)
          throw new ERR_INVALID_ARG_VALUE('start', start, 'must come before end');
      }

      addSubnet(network, prefix, family = 'ipv4') {
        if (!SocketAddress.isSocketAddress(network)) {
          validateString(network, 'network');
          validateString(family, 'family');
          network = new SocketAddress({
            address: network,
            family,
          });
        }
        switch (network.family) {
          case 'ipv4':
            validateInt32(prefix, 'prefix', 0, 32);
            break;
          case 'ipv6':
            validateInt32(prefix, 'prefix', 0, 128);
            break;
        }

        prefix += 0;
        this[kHandle].addSubnet(network[kSocketAddressHandle], prefix);
      }

      addCIDR(cidr) {
        const { address, prefix, family } = parseCIDR(cidr);
        this.addSubnet(address, prefix, family);
      }

      addCIDRs(cidrs) {
        validateArray(cidrs, 'cidrs');

        const parsed = [];
        for (let i = 0; i < cidrs.length; i++) {
          validateString(cidrs[i], `cidrs[${i}]`);
          parsed.push(parseCIDR(cidrs[i]));
        }
        for (let i = 0; i < parsed.length; i++) {
          const { address, prefix, family } = parsed[i];
          this.addSubnet(address, prefix, family);
        }
      }

      removeAddress(address, family = 'ipv4') {
        if (!SocketAddress.isSocketAddress(address)) {
          validateString(address, 'address');
          validateString(family, 'family');
          address = new SocketAddress({
            address,
            family,
          });
        }
        this[kHandle].removeAddress(address[kSocketAddressHandle]);
      }

      removeRange(start, end, family = 'ipv4') {
        if (!SocketAddress.isSocketAddress(start)) {
          validateString(start, 'start');
          validateString(family, 'family');
          start = new SocketAddress({
            address: start,
            family,
          });
        }
        if (!SocketAddress.isSocketAddress(end)) {
          validateString(end, 'end');
          validateString(family, 'family');
          end = new SocketAddress({
            address: end,
            family,
          });
        }
        this[kHandle].removeRange(
          start[kSocketAddressHandle],
          end[kSocketAddressHandle]);
      }

      removeSubnet(network, prefix, family = 'ipv4') {
        if (!SocketAddress.isSocketAddress(network)) {
          validateString(network, 'network');
          validateString(family, 'family');
          network = new SocketAddress({
            address: network,
            family,
          });
        }
        switch (network.family) {
          case 'ipv4':
            validateInt32(prefix, 'prefix', 0, 32);
            break;
          case 'ipv6':
            validateInt32(prefix, 'prefix', 0, 128);
            break;
        }
        prefix += 0;
        this[kHandle].removeSubnet(network[kSocketAddressHandle], prefix);
      }

      removeCIDR(cidr) {
        const { address, prefix, family } = parseCIDR(cidr);
        this.removeSubnet(address, prefix, family);
      }

      check(address, family = 'ipv4') {
        if (!SocketAddress.isSocketAddress(address)) {
          validateString(address, 'address');
          validateString(family, 'family');

          let af;
          if (family === 'ipv4' || family === 'IPv4') {
            af = AF_INET;
          } else if (family === 'ipv6' || family === 'IPv6') {
            af = AF_INET6;
          } else {
            af = StringPrototypeToLowerCase(family) === 'ipv4' ?
              AF_INET : AF_INET6;
          }
          return this[kHandle].checkString(address, af);
        }
        return Boolean(this[kHandle].check(address[kSocketAddressHandle]));
      }

      clear() {
        this[kHandle].clear();
      }

      #parseIPInfo(data) {
        for (const item of data) {
          if (item.includes('IPv4')) {
            const subnetMatch = item.match(
              /Subnet: IPv4 (\d{1,3}(?:\.\d{1,3}){3})\/(\d{1,2})/,
            );
            if (subnetMatch) {
              const { 1: network, 2: prefix } = subnetMatch;
              this.addSubnet(network, NumberParseInt(prefix));
              continue;
            }
            const addressMatch = item.match(/Address: IPv4 (\d{1,3}(?:\.\d{1,3}){3})/);
            if (addressMatch) {
              const { 1: address } = addressMatch;
              this.addAddress(address);
              continue;
            }

            const rangeMatch = item.match(
              /Range: IPv4 (\d{1,3}(?:\.\d{1,3}){3})-(\d{1,3}(?:\.\d{1,3}){3})/,
            );
            if (rangeMatch) {
              const { 1: start, 2: end } = rangeMatch;
              this.addRange(start, end);
              continue;
            }
          }

          if (item.includes('IPv6')) {

            const ipv6SubnetMatch = item.match(
              /Subnet: IPv6 ([0-9a-fA-F:.]{1,45})\/([0-9]{1,3})/i,
            );
            if (ipv6SubnetMatch) {
              const { 1: network, 2: prefix } = ipv6SubnetMatch;
              this.addSubnet(network, NumberParseInt(prefix), 'ipv6');
              continue;
            }

            const ipv6AddressMatch = item.match(/Address: IPv6 ([0-9a-fA-F:.]{1,45})/i);
            if (ipv6AddressMatch) {
              const { 1: address } = ipv6AddressMatch;
              this.addAddress(address, 'ipv6');
              continue;
            }

            const ipv6RangeMatch = item.match(/Range: IPv6 ([0-9a-fA-F:.]{1,45})-([0-9a-fA-F:.]{1,45})/i);
            if (ipv6RangeMatch) {
              const { 1: start, 2: end } = ipv6RangeMatch;
              this.addRange(start, end, 'ipv6');
              continue;
            }
          }
        }
      }

      toJSON() {
        return this.rules;
      }

      fromJSON(data) {

        if (ArrayIsArray(data)) {
          for (const n of data) {
            if (typeof n !== 'string') {
              throw new ERR_INVALID_ARG_TYPE('data', ['string', 'string[]'], data);
            }
          }
        } else if (typeof data !== 'string') {
          throw new ERR_INVALID_ARG_TYPE('data', ['string', 'string[]'], data);
        } else {
          data = JSONParse(data);
          if (!ArrayIsArray(data)) {
            throw new ERR_INVALID_ARG_TYPE('data', ['string', 'string[]'], data);
          }
          for (const n of data) {
            if (typeof n !== 'string') {
              throw new ERR_INVALID_ARG_TYPE('data', ['string', 'string[]'], data);
            }
          }
        }

        this.#parseIPInfo(data);
      }

      get rules() {
        return this[kHandle].getRules();
      }

      get size() {
        return this[kHandle].getSize();
      }

      [kClone]() {
        const handle = this[kHandle];
        return {
          data: { handle },
          deserializeInfo: 'internal/blocklist:InternalBlockList',
        };
      }

      [kDeserialize]({ handle }) {
        this[kHandle] = handle;
        this[kHandle][owner_symbol] = this;
      }
    }

    class InternalBlockList {
      constructor(handle) {
        markTransferMode(this, true, false);
        this[kHandle] = handle;
        if (handle !== undefined)
          handle[owner_symbol] = this;
      }
    }

    InternalBlockList.prototype.constructor = BlockList.prototype.constructor;
    ObjectSetPrototypeOf(InternalBlockList.prototype, BlockList.prototype);

    module.exports = {
      BlockList,
      InternalBlockList,
      kHandle,
    };
  },

  "internal/socketaddress": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ObjectSetPrototypeOf,
      Symbol,
    } = primordials;

    const {
      SocketAddress: _SocketAddress,
      AF_INET,
      AF_INET6,
    } = internalBinding('block_list');

    const {
      validateObject,
      validateString,
      validatePort,
      validateUint32,
    } = require('internal/validators');

    const {
      codes: {
        ERR_INVALID_ARG_VALUE,
      },
    } = require('internal/errors');

    const {
      customInspectSymbol: kInspect,
      kEmptyObject,
    } = require('internal/util');

    const { inspect } = require('internal/util/inspect');

    const {
      markTransferMode,
      kClone,
      kDeserialize,
    } = require('internal/worker/js_transferable');

    const { URLParse } = require('internal/url');

    const kHandle = Symbol('kHandle');
    const kDetail = Symbol('kDetail');

    class SocketAddress {
      static isSocketAddress(value) {
        return value?.[kHandle] !== undefined;
      }

      constructor(options = kEmptyObject) {
        markTransferMode(this, true, false);

        validateObject(options, 'options');
        let { family = 'ipv4' } = options;
        const {
          address = (family === 'ipv4' ? '127.0.0.1' : '::'),
          port = 0,
          flowlabel = 0,
        } = options;

        let type;
        if (typeof family?.toLowerCase === 'function')
          family = family.toLowerCase();
        switch (family) {
          case 'ipv4':
            type = AF_INET;
            break;
          case 'ipv6':
            type = AF_INET6;
            break;
          default:
            throw new ERR_INVALID_ARG_VALUE('options.family', options.family);
        }

        validateString(address, 'options.address');
        validatePort(port, 'options.port');
        validateUint32(flowlabel, 'options.flowlabel', false);

        this[kHandle] = new _SocketAddress(address, port | 0, type, flowlabel | 0);
        this[kDetail] = this[kHandle].detail({
          address: undefined,
          port: undefined,
          family: undefined,
          flowlabel: undefined,
        });
      }

      get address() {
        return this[kDetail].address;
      }

      get port() {
        return this[kDetail].port;
      }

      get family() {
        return this[kDetail].family === AF_INET ? 'ipv4' : 'ipv6';
      }

      get flowlabel() {

        return this[kHandle].flowlabel();
      }

      [kInspect](depth, options) {
        if (depth < 0)
          return this;

        const opts = {
          ...options,
          depth: options.depth == null ? null : options.depth - 1,
        };

        return `SocketAddress ${inspect(this.toJSON(), opts)}`;
      }

      [kClone]() {
        const handle = this[kHandle];
        return {
          data: { handle },
          deserializeInfo: 'internal/socketaddress:InternalSocketAddress',
        };
      }

      [kDeserialize]({ handle }) {
        this[kHandle] = handle;
        this[kDetail] = handle.detail({
          address: undefined,
          port: undefined,
          family: undefined,
          flowlabel: undefined,
        });
      }

      toJSON() {
        return {
          address: this.address,
          port: this.port,
          family: this.family,
          flowlabel: this.flowlabel,
        };
      }

      static parse(input) {
        validateString(input, 'input');

        try {
          const {
            hostname: address,
            port,
          } = URLParse(`http://${input}`);
          if (address[0] === '[' && address[address.length - 1] === ']') {
            return new SocketAddress({
              address: address.slice(1, -1),
              port: port | 0,
              family: 'ipv6',
            });
          }
          return new SocketAddress({ address, port: port | 0 });
        } catch {

        }
      }
    }

    class InternalSocketAddress {
      constructor(handle) {
        markTransferMode(this, true, false);

        this[kHandle] = handle;
        this[kDetail] = this[kHandle]?.detail({
          address: undefined,
          port: undefined,
          family: undefined,
          flowlabel: undefined,
        });
      }
    }

    InternalSocketAddress.prototype.constructor =
      SocketAddress.prototype.constructor;
    ObjectSetPrototypeOf(InternalSocketAddress.prototype, SocketAddress.prototype);

    module.exports = {
      SocketAddress,
      InternalSocketAddress,
      kHandle,
    };
  },

  "internal/js_stream_socket": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      Symbol,
    } = primordials;

    const { setImmediate } = require('timers');
    const assert = require('internal/assert');
    const { Socket } = require('net');
    const { JSStream } = internalBinding('js_stream');
    const uv = internalBinding('uv');
    let debug = require('internal/util/debuglog').debuglog(
      'stream_socket',
      (fn) => {
        debug = fn;
      },
    );
    const { owner_symbol } = require('internal/async_hooks').symbols;
    const { ERR_STREAM_WRAP } = require('internal/errors').codes;
    const { kBoundSession } = require('internal/stream_base_commons');

    const kCurrentWriteRequest = Symbol('kCurrentWriteRequest');
    const kCurrentShutdownRequest = Symbol('kCurrentShutdownRequest');
    const kPendingShutdownRequest = Symbol('kPendingShutdownRequest');
    const kPendingClose = Symbol('kPendingClose');

    function isClosing() { return this[owner_symbol].isClosing(); }

    function onreadstart() { return this[owner_symbol].readStart(); }

    function onreadstop() { return this[owner_symbol].readStop(); }

    function onshutdown(req) { return this[owner_symbol].doShutdown(req); }

    function onwrite(req, bufs) { return this[owner_symbol].doWrite(req, bufs); }

    class JSStreamSocket extends Socket {
      constructor(stream) {
        const handle = new JSStream();
        handle.close = (cb) => {
          debug('close');
          this.doClose(cb);
        };

        handle.isClosing = isClosing;
        handle.onreadstart = onreadstart;
        handle.onreadstop = onreadstop;
        handle.onshutdown = onshutdown;
        handle.onwrite = onwrite;

        stream.pause();
        stream.on('error', (err) => this.emit('error', err));
        const ondata = (chunk) => {
          if (typeof chunk === 'string' ||
              stream.readableObjectMode === true) {

            stream.pause();
            stream.removeListener('data', ondata);

            this.emit('error', new ERR_STREAM_WRAP());
            return;
          }

          debug('data', chunk.length);
          if (this._handle)
            this._handle.readBuffer(chunk);
        };
        stream.on('data', ondata);
        stream.once('end', () => {
          debug('end');
          if (this._handle)
            this._handle.emitEOF();
        });

        stream.once('close', () => {

          this.destroy();
        });

        super({ handle, manualStart: true });
        this.stream = stream;
        this[kCurrentWriteRequest] = null;
        this[kCurrentShutdownRequest] = null;
        this[kPendingShutdownRequest] = null;
        this[kPendingClose] = false;
        this.readable = stream.readable;
        this.writable = stream.writable;

        this.read(0);
      }

      static get StreamWrap() {
        return JSStreamSocket;
      }

      isClosing() {
        return !this.readable || !this.writable;
      }

      readStart() {
        this.stream.resume();
        return 0;
      }

      readStop() {
        this.stream.pause();
        return 0;
      }

      doShutdown(req) {

        if (this[kCurrentWriteRequest] !== null) {
          this[kPendingShutdownRequest] = req;
          return 0;
        }

        assert(this[kCurrentWriteRequest] === null);
        assert(this[kCurrentShutdownRequest] === null);
        this[kCurrentShutdownRequest] = req;

        if (this[kPendingClose]) {

          return 0;
        }

        const handle = this._handle;
        assert(handle !== null);

        process.nextTick(() => {

          this.stream.end(() => {
            this.finishShutdown(handle, 0);
          });
        });
        return 0;
      }

      finishShutdown(handle, errCode) {

        if (this[kCurrentShutdownRequest] === null)
          return;
        const req = this[kCurrentShutdownRequest];
        this[kCurrentShutdownRequest] = null;
        handle.finishShutdown(req, errCode);
      }

      doWrite(req, bufs) {
        assert(this[kCurrentWriteRequest] === null);
        assert(this[kCurrentShutdownRequest] === null);

        if (this[kPendingClose]) {

          this[kCurrentWriteRequest] = req;
          return 0;
        } else if (this._handle === null) {

          return 0;
        }

        const handle = this._handle;

        const self = this;

        let pending = bufs.length;

        this.stream.cork();

        for (var i = 0; i < bufs.length; ++i)
          this.stream.write(bufs[i], done);
        this.stream.uncork();

        this[kCurrentWriteRequest] = req;

        function done(err) {
          if (!err && --pending !== 0)
            return;

          pending = 0;

          let errCode = 0;
          if (err) {
            errCode = uv[`UV_${err.code}`] || uv.UV_EPIPE;
          }

          setImmediate(() => {
            self.finishWrite(handle, errCode);
          });
        }

        return 0;
      }

      finishWrite(handle, errCode) {

        if (this[kCurrentWriteRequest] === null)
          return;
        const req = this[kCurrentWriteRequest];
        this[kCurrentWriteRequest] = null;

        handle.finishWrite(req, errCode);
        if (this[kPendingShutdownRequest]) {
          const req = this[kPendingShutdownRequest];
          this[kPendingShutdownRequest] = null;
          this.doShutdown(req);
        }
      }

      doClose(cb) {
        this[kPendingClose] = true;

        const handle = this._handle;

        this.stream.destroy();

        setImmediate(() => {

          assert(this._handle === null);

          this.finishWrite(handle, uv.UV_ECANCELED);
          this.finishShutdown(handle, uv.UV_ECANCELED);

          this[kPendingClose] = false;

          cb();
        });
      }

      get [kBoundSession]() {
        return this.stream[kBoundSession];
      }

      set [kBoundSession](session) {
        this.stream[kBoundSession] = session;
      }
    }

    module.exports = JSStreamSocket;
  },

  "internal/net": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      RegExp,
      RegExpPrototypeTest,
      StringPrototypeIndexOf,
      Symbol,
    } = primordials;

    const Buffer = require('buffer').Buffer;
    const { writeBuffer } = internalBinding('fs');
    const {
      UVException,
    } = require('internal/errors');

    const v4Seg = '(?:25[0-5]|2[0-4][0-9]|1[0-9][0-9]|[1-9][0-9]|[0-9])';
    const v4Str = `(?:${v4Seg}\\.){3}${v4Seg}`;
    const IPv4Reg = new RegExp(`^${v4Str}$`);

    const v6Seg = '(?:[0-9a-fA-F]{1,4})';
    const IPv6Reg = new RegExp('^(?:' +
      `(?:${v6Seg}:){7}(?:${v6Seg}|:)|` +
      `(?:${v6Seg}:){6}(?:${v4Str}|:${v6Seg}|:)|` +
      `(?:${v6Seg}:){5}(?::${v4Str}|(?::${v6Seg}){1,2}|:)|` +
      `(?:${v6Seg}:){4}(?:(?::${v6Seg}){0,1}:${v4Str}|(?::${v6Seg}){1,3}|:)|` +
      `(?:${v6Seg}:){3}(?:(?::${v6Seg}){0,2}:${v4Str}|(?::${v6Seg}){1,4}|:)|` +
      `(?:${v6Seg}:){2}(?:(?::${v6Seg}){0,3}:${v4Str}|(?::${v6Seg}){1,5}|:)|` +
      `(?:${v6Seg}:){1}(?:(?::${v6Seg}){0,4}:${v4Str}|(?::${v6Seg}){1,6}|:)|` +
      `(?::(?:(?::${v6Seg}){0,5}:${v4Str}|(?::${v6Seg}){1,7}|:))` +
    ')(?:%[0-9a-zA-Z-.:]{1,})?$');

    function isIPv4(s) {

      return RegExpPrototypeTest(IPv4Reg, s);
    }

    function isIPv6(s) {
      if (typeof s === 'string') {

        if (s.length < 2 || StringPrototypeIndexOf(s, ':') === -1)
          return false;
      }

      return RegExpPrototypeTest(IPv6Reg, s);
    }

    function isIP(s) {
      if (isIPv4(s)) return 4;
      if (isIPv6(s)) return 6;
      return 0;
    }

    function makeSyncWrite(fd) {
      return function(chunk, enc, cb) {
        if (enc !== 'buffer')
          chunk = Buffer.from(chunk, enc);

        this._handle.bytesWritten += chunk.length;

        const ctx = {};
        writeBuffer(fd, chunk, 0, chunk.length, null, undefined, ctx);
        if (ctx.errno !== undefined) {
          const ex = new UVException(ctx);
          ex.errno = ctx.errno;
          return cb(ex);
        }
        cb();
      };
    }

    function isLoopback(host) {
      const hostLower = host.toLowerCase();

      return (
        hostLower === 'localhost' ||
        hostLower.startsWith('127.') ||
        hostLower === '[::1]' ||
        hostLower === '::1' ||
        hostLower === '[0:0:0:0:0:0:0:1]' ||
        hostLower === '0:0:0:0:0:0:0:1'
      );
    }

    module.exports = {
      kReinitializeHandle: Symbol('kReinitializeHandle'),
      kSetNoDelay: Symbol('kSetNoDelay'),
      kSetKeepAlive: Symbol('kSetKeepAlive'),
      kSetKeepAliveInitialDelay: Symbol('kSetKeepAliveInitialDelay'),
      kSetKeepAliveInterval: Symbol('kSetKeepAliveInterval'),
      kSetKeepAliveCount: Symbol('kSetKeepAliveCount'),
      isIP,
      isIPv4,
      isIPv6,
      makeSyncWrite,
      normalizedArgsSymbol: Symbol('normalizedArgs'),
      isLoopback,
    };
  },

  "internal/stream_base_commons": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      Array,
      Symbol,
    } = primordials;

    const { Buffer } = require('buffer');
    const { FastBuffer } = require('internal/buffer');
    const {
      kReadBytesOrError,
      kArrayBufferOffset,
      kBytesWritten,
      kLastWriteErr,
      streamBaseState,
    } = internalBinding('stream_wrap');
    const { UV_EOF } = internalBinding('uv');
    const {
      ErrnoException,
    } = require('internal/errors');
    const { owner_symbol } = require('internal/async_hooks').symbols;
    const {
      kTimeout,
      reuseOrCreateUnrefTimeout,
      getTimerDuration,
    } = require('internal/timers');
    const { isUint8Array } = require('internal/util/types');
    const { clearTimeout } = require('timers');
    const { validateFunction } = require('internal/validators');

    const kMaybeDestroy = Symbol('kMaybeDestroy');
    const kUpdateTimer = Symbol('kUpdateTimer');
    const kAfterAsyncWrite = Symbol('kAfterAsyncWrite');
    const kHandle = Symbol('kHandle');
    const kBoundSession = Symbol('kBoundSession');
    const kSession = Symbol('kSession');

    let debug = require('internal/util/debuglog').debuglog('stream', (fn) => {
      debug = fn;
    });
    const kBuffer = Symbol('kBuffer');
    const kBufferGen = Symbol('kBufferGen');
    const kBufferCb = Symbol('kBufferCb');

    function onWriteComplete(status) {
      debug('onWriteComplete', status, this.error);

      const stream = this.handle[owner_symbol];

      if (status < 0) {
        const error = new ErrnoException(status, 'write', this.error);
        if (typeof this.callback === 'function') {
          return this.callback(error);
        }

        return stream.destroy(error);
      }

      if (stream.destroyed) {
        if (typeof this.callback === 'function')
          this.callback(null);
        return;
      }

      stream[kUpdateTimer]();
      stream[kAfterAsyncWrite](this);

      if (typeof this.callback === 'function')
        this.callback(null);
    }

    function writevGeneric(self, data, cb) {
      const handle = self[kHandle];
      const allBuffers = data.allBuffers;
      let chunks;
      if (allBuffers) {
        chunks = data;
        for (let i = 0; i < data.length; i++)
          data[i] = data[i].chunk;
      } else {
        chunks = new Array(data.length << 1);
        for (let i = 0; i < data.length; i++) {
          const entry = data[i];
          chunks[i * 2] = entry.chunk;
          chunks[i * 2 + 1] = entry.encoding;
        }
      }
      const ret = handle.writev(null, chunks, allBuffers);

      return afterWriteDispatched(handle, ret, chunks, cb);
    }

    function writeGeneric(self, data, encoding, cb) {
      const handle = self[kHandle];
      let ret;
      let buffer = null;

      switch (encoding) {
        case 'buffer':
          buffer = data;
          ret = handle.writeBuffer(null, data);
          break;
        case 'latin1':
        case 'binary':
          ret = handle.writeLatin1String(null, data);
          break;
        case 'utf8':
        case 'utf-8':
          ret = handle.writeUtf8String(null, data);
          break;
        case 'ascii':
          ret = handle.writeAsciiString(null, data);
          break;
        case 'ucs2':
        case 'ucs-2':
        case 'utf16le':
        case 'utf-16le':
          ret = handle.writeUcs2String(null, data);
          break;
        default:
          buffer = Buffer.from(data, encoding);
          ret = handle.writeBuffer(null, buffer);
          break;
      }

      return afterWriteDispatched(handle, ret, buffer, cb);
    }

    function afterWriteDispatched(handle, ret, buffer, cb) {
      const bytes = streamBaseState[kBytesWritten];

      if (typeof ret === 'number') {

        if (ret !== 0)
          cb(new ErrnoException(ret, 'write'));
        else if (typeof cb === 'function')
          cb();
        return { async: false, bytes };
      }

      const req = ret;
      const err = streamBaseState[kLastWriteErr];
      if (err !== 0) {
        cb(new ErrnoException(err, 'write', req.error));
        return { async: false, bytes };
      }

      req.handle = handle;
      req.oncomplete = onWriteComplete;
      req.callback = cb;
      req.async = true;
      req.bytes = bytes;

      req.buffer = buffer;

      const status = req.writeStatus;
      if (status !== null) {
        req.writeStatus = null;
        req.oncomplete(status);
      }

      return req;
    }

    function onStreamRead(arrayBuffer) {
      const nread = streamBaseState[kReadBytesOrError];

      const handle = this;
      const stream = this[owner_symbol];

      stream[kUpdateTimer]();

      if (nread > 0 && !stream.destroyed) {
        let ret;
        let result;
        const userBuf = stream[kBuffer];
        if (userBuf) {
          result = (stream[kBufferCb](nread, userBuf) !== false);
          const bufGen = stream[kBufferGen];
          if (bufGen !== null) {
            const nextBuf = bufGen();
            if (isUint8Array(nextBuf))
              stream[kBuffer] = ret = nextBuf;
          }
        } else {
          const offset = streamBaseState[kArrayBufferOffset];
          const buf = new FastBuffer(arrayBuffer, offset, nread);
          result = stream.push(buf);
        }
        if (!result) {
          handle.reading = false;
          if (!stream.destroyed) {
            const err = handle.readStop();
            if (err)
              stream.destroy(new ErrnoException(err, 'read'));
          }
        }

        return ret;
      }

      if (nread === 0) {
        return;
      }

      if (nread !== UV_EOF) {

        stream.destroy(new ErrnoException(nread, 'read'));
        return;
      }

      if (stream._readableState.endEmitted) {
        if (stream[kMaybeDestroy])
          stream[kMaybeDestroy]();
      } else {
        if (stream[kMaybeDestroy])
          stream.on('end', stream[kMaybeDestroy]);

        stream.push(null);
        stream.read(0);
      }
    }

    function onStreamTimeout(stream) {
      stream._onTimeout();
    }

    function setStreamTimeout(msecs, callback) {
      if (this.destroyed)
        return this;

      this.timeout = msecs;

      msecs = getTimerDuration(msecs, 'msecs');

      clearTimeout(this[kTimeout]);

      if (msecs === 0) {
        if (callback !== undefined) {
          validateFunction(callback, 'callback');
          this.removeListener('timeout', callback);
        }
      } else {
        this[kTimeout] =
          reuseOrCreateUnrefTimeout(this[kTimeout], onStreamTimeout, msecs, this);
        if (this[kSession]) this[kSession][kUpdateTimer]();
        if (this[kBoundSession]) this[kBoundSession][kUpdateTimer]();

        if (callback !== undefined) {
          validateFunction(callback, 'callback');
          this.once('timeout', callback);
        }
      }
      return this;
    }

    module.exports = {
      writevGeneric,
      writeGeneric,
      onStreamRead,
      kAfterAsyncWrite,
      kMaybeDestroy,
      kUpdateTimer,
      kHandle,
      kSession,
      setStreamTimeout,
      kBuffer,
      kBufferCb,
      kBufferGen,
    };
  },
}, {
  stream: () => require("node:stream"),
});

module.exports = load("net");
