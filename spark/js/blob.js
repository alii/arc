"use strict";

// node's Blob and File, from lib/internal/blob.js and lib/internal/file.js.
// Node keeps their bytes in a c++ store, which we write out below

const internal = require("spark:internal");
const { URL } = require("node:url");

internal.addLoader(shared, own);

function joined(parts) {
  let size = 0;
  for (const part of parts) size += part.byteLength;
  const all = new Uint8Array(size);
  let at = 0;
  for (const part of parts) {
    all.set(ArrayBuffer.isView(part) ? part : new Uint8Array(part), at);
    at += part.byteLength;
  }
  return all;
}

const stampOf = (stats) => `${stats.size}:${stats.mtimeNs}`;

// some of a file, which is only read when it's asked for. The blob is no longer
// readable once the file has changed
class FilePart {
  constructor(path, stamp, start, end) {
    this.path = path;
    this.stamp = stamp;
    this.start = start;
    this.end = end;
    this.byteLength = end - start;
  }

  subarray(start, end) {
    return new FilePart(this.path, this.stamp, this.start + start, this.start + end);
  }

  // this opens the file for each piece, so a reader that's dropped holds nothing
  read(at, done) {
    const fs = require("node:fs");
    fs.open(this.path, "r", (error, fd) => {
      if (error) return done(error);
      const end = (error, bytes) => fs.close(fd, () => done(error, bytes));
      fs.fstat(fd, { bigint: true }, (error, stats) => {
        if (error) return end(error);
        if (stampOf(stats) !== this.stamp) return end(new Error("the file has changed"));
        const length = Math.min(pieceLength, this.byteLength - at);
        const piece = new Uint8Array(length);
        fs.read(fd, piece, 0, length, this.start + at, (error, count) => {
          end(error ?? (count < length ? new Error("the file has changed") : null), piece);
        });
      });
    });
  }

  readAll() {
    const fs = require("node:fs");
    if (stampOf(fs.statSync(this.path, { bigint: true })) !== this.stamp) {
      throw new Error("the file has changed");
    }
    return fs.readFileSync(this.path).subarray(this.start, this.end);
  }
}

const pieceLength = 65536;

// a blob's bytes, as pieces in memory and parts of files. It never changes, so
// clones share it
class Stored {
  constructor(parts) {
    this.parts = parts;
    internal.transferable.shared.add(this);
  }

  get bytes() {
    return joined(this.parts.map((part) => (part instanceof FilePart ? part.readAll() : part)));
  }

  // gives a piece at a time to the callback, which gets 0 at the end, a number
  // below 0 for a failure, and otherwise 1
  getReader() {
    const { parts } = this;
    let index = 0;
    let at = 0;
    return {
      pull(callback) {
        const part = parts[index];
        if (part === undefined) {
          callback(0);
          return;
        }
        if (!(part instanceof FilePart)) {
          index++;
          callback(1, part.buffer.slice(part.byteOffset, part.byteOffset + part.byteLength));
          return;
        }
        part.read(at, (error, bytes) => {
          if (error) {
            callback(-1);
            return;
          }
          at += bytes.byteLength;
          if (at === part.byteLength) {
            index++;
            at = 0;
          }
          callback(1, bytes.buffer);
        });
      },
      setWakeup() {},
    };
  }

  slice(start, end) {
    const parts = [];
    let at = 0;
    for (const part of this.parts) {
      const from = Math.max(start - at, 0);
      const to = Math.min(end - at, part.byteLength);
      if (from < to) parts.push(part.subarray(from, to));
      at += part.byteLength;
    }
    return new Stored(parts);
  }
}

internal.transferable.natives.push({
  name: "Stored",
  module: "spark:blob",
  is: (value) => value instanceof Stored,
  parts: ({ parts }) =>
    parts.map((part) =>
      part instanceof FilePart ? [part.path, part.stamp, part.start, part.end] : part),
  from: (parts) =>
    new Stored(parts.map((part) => (Array.isArray(part) ? new FilePart(...part) : part))),
});

// what URL.createObjectURL has given out
const dataObjects = new Map();

const blob = {
  createBlob(sources) {
    return new Stored(
      sources.flatMap((source) => {
        if (source instanceof Stored) return source.parts;
        return source.byteLength === 0 ? [] : [source];
      }),
    );
  },
  createBlobFromFilePath(path) {
    const stats = require("node:fs").statSync(path, { bigint: true });
    const size = Number(stats.size);
    return [new Stored([new FilePart(path, stampOf(stats), 0, size)]), size];
  },
  concat(buffers) {
    return joined(buffers).buffer;
  },
  storeDataObject(id, handle, size, type) {
    dataObjects.set(id, [handle, size, type]);
  },
  getDataObject(id) {
    return dataObjects.get(id);
  },
  revokeObjectURL(url) {
    const [base, id, ...rest] = URL.parse(url)?.pathname.split(":") ?? [];
    if (base === "nodedata" && rest.length === 0) dataObjects.delete(id);
  },
};
internal.addBinding("blob", () => blob);

const shims = {
  process: internal.process,
  primordials: internal.primordials,
  internalBinding(name) {
    if (name === "buffer") {
      return { ...internal.internalBinding("buffer"), kMaxLength: require("node:buffer").kMaxLength };
    }
    return internal.internalBinding(name);
  },
  fallback: internal.find,
  timers: () => require("node:timers"),
  "internal/url": () => ({ URL }),
  "internal/webstreams/encoding": () => require("node:stream/web"),
  "internal/webstreams/readablestream": () => require("node:stream/web"),
};

const files = {
  "internal/blob": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      ArrayPrototypePush,
      MathMax,
      MathMin,
      ObjectDefineProperties,
      ObjectDefineProperty,
      ObjectSetPrototypeOf,
      PromisePrototypeThen,
      PromiseReject,
      PromiseWithResolvers,
      RegExpPrototypeExec,
      RegExpPrototypeSymbolReplace,
      StringPrototypeSplit,
      StringPrototypeToLowerCase,
      Symbol,
      SymbolToStringTag,
      Uint8Array,
    } = primordials;

    const {
      createBlob: _createBlob,
      createBlobFromFilePath: _createBlobFromFilePath,
      concat,
      getDataObject,
    } = internalBinding('blob');
    const {
      kMaxLength,
    } = internalBinding('buffer');

    const {
      getUtf8Decoder,
      TextEncoder,
    } = require('internal/encoding');
    const { URL } = require('internal/url');

    const {
      markTransferMode,
      kClone,
      kDeserialize,
    } = require('internal/worker/js_transferable');

    const {
      isAnyArrayBuffer,
      isArrayBufferView,
    } = require('internal/util/types');

    const {
      customInspectSymbol: kInspect,
      kEmptyObject,
      kEnumerableProperty,
      lazyDOMException,
    } = require('internal/util');
    const { inspect } = require('internal/util/inspect');
    const {
      converters,
      createSequenceConverter,
    } = require('internal/webidl');

    const {
      codes: {
        ERR_BUFFER_TOO_LARGE,
        ERR_INVALID_ARG_VALUE,
        ERR_INVALID_STATE,
        ERR_INVALID_THIS,
      },
    } = require('internal/errors');

    const {
      validateDictionary,
    } = require('internal/validators');

    const {
      setImmediate,
    } = require('timers');

    const { queueMicrotask } = require('internal/process/task_queues');

    const kHandle = Symbol('kHandle');
    const kType = Symbol('kType');
    const kLength = Symbol('kLength');
    const kNotCloneable = Symbol('kNotCloneable');

    const disallowedTypeCharacters = /[^\u{0020}-\u{007E}]/u;

    let ReadableStream;
    let TextDecoderStream;

    const enc = new TextEncoder();

    function lazyReadableStream(options) {
      ReadableStream ??=
        require('internal/webstreams/readablestream').ReadableStream;
      return new ReadableStream(options);
    }

    function lazyTextDecoderStream() {
      TextDecoderStream ??=
        require('internal/webstreams/encoding').TextDecoderStream;
      return new TextDecoderStream();
    }

    const { EOL } = require('internal/constants');

    function isBlob(object) {
      return object?.[kHandle] !== undefined;
    }

    function getSource(source, endings) {
      if (isBlob(source))
        return [source.size, source[kHandle]];

      if (isAnyArrayBuffer(source)) {
        source = new Uint8Array(source);
      } else if (!isArrayBufferView(source)) {
        if (endings === 'native')
          source = RegExpPrototypeSymbolReplace(/\r\n|\r|\n/g, source, EOL);
        source = enc.encode(source);
      }

      const { buffer, byteOffset, byteLength } = source;
      const slice = buffer.slice(byteOffset, byteOffset + byteLength);
      return [byteLength, new Uint8Array(slice)];
    }

    const sourcesConverter = createSequenceConverter((source, opts = kEmptyObject) => {
      if (isBlob(source) || isAnyArrayBuffer(source) || isArrayBufferView(source)) {
        return source;
      }
      return converters.DOMString(source, opts);
    });

    class Blob {
      
        constructor(sources = [], options) {
        markTransferMode(this, true, false);

        const sources_ = sourcesConverter(sources);

        validateDictionary(options, 'options');
        let {
          endings = 'transparent',
          type = '',
        } = options ?? kEmptyObject;

        endings = `${endings}`;
        if (endings !== 'transparent' && endings !== 'native')
          throw new ERR_INVALID_ARG_VALUE('options.endings', endings);

        let length = 0;
        for (let i = 0; i < sources_.length; ++i) {
          const { 0: len, 1: src } = getSource(sources_[i], endings);
          length += len;
          sources_[i] = src;
        }

        if (length > kMaxLength)
          throw new ERR_BUFFER_TOO_LARGE(kMaxLength);

        this[kHandle] = _createBlob(sources_, length);
        this[kLength] = length;

        type = `${type}`;
        this[kType] = disallowedTypeCharacters.exec(type) !== null ?
          '' : type.toLowerCase();
      }

      [kInspect](depth, options) {
        if (depth < 0)
          return this;

        const opts = {
          ...options,
          depth: options.depth == null ? null : options.depth - 1,
        };

        return `Blob ${inspect({
          size: this.size,
          type: this.type,
        }, opts)}`;
      }

      [kClone]() {
        if (this[kNotCloneable]) {
          throw new ERR_INVALID_STATE.TypeError('File-backed Blobs are not cloneable');
        }
        const handle = this[kHandle];
        const type = this[kType];
        const length = this[kLength];
        return {
          data: { handle, type, length },
          deserializeInfo: 'internal/blob:Blob',
        };
      }

      [kDeserialize]({ handle, type, length }) {
        this[kHandle] = handle;
        this[kType] = type;
        this[kLength] = length;
      }

        get type() {
        if (!isBlob(this))
          throw new ERR_INVALID_THIS('Blob');
        return this[kType];
      }

        get size() {
        if (!isBlob(this))
          throw new ERR_INVALID_THIS('Blob');
        return this[kLength];
      }

        slice(start = 0, end = this[kLength], contentType = '') {
        if (!isBlob(this))
          throw new ERR_INVALID_THIS('Blob');

        start = converters['long long'](
          start,
          { __proto__: null, context: 'start', clamp: true },
        );
        end = converters['long long'](
          end,
          { __proto__: null, context: 'end', clamp: true },
        );

        if (start < 0) {
          start = Math.max(this[kLength] + start, 0);
        } else {
          start = Math.min(start, this[kLength]);
        }

        if (end < 0) {
          end = Math.max(this[kLength] + end, 0);
        } else {
          end = Math.min(end, this[kLength]);
        }

        contentType = `${contentType}`;
        if (disallowedTypeCharacters.exec(contentType) !== null) {
          contentType = '';
        } else {
          contentType = contentType.toLowerCase();
        }

        const span = Math.max(end - start, 0);

        return createBlob(
          this[kHandle].slice(start, start + span),
          span,
          contentType);
      }

        arrayBuffer() {
        if (!isBlob(this))
          return Promise.reject(new ERR_INVALID_THIS('Blob'));

        return arrayBuffer(this);
      }

        text() {
        if (!isBlob(this))
          return Promise.reject(new ERR_INVALID_THIS('Blob'));

        const dec = getUtf8Decoder();

        return PromisePrototypeThen(
          arrayBuffer(this),
          (buffer) => dec.decode(buffer));
      }

        bytes() {
        if (!isBlob(this))
          return Promise.reject(new ERR_INVALID_THIS('Blob'));

        return PromisePrototypeThen(
          arrayBuffer(this),
          (buffer) => new Uint8Array(buffer));
      }

        stream() {
        if (!isBlob(this))
          throw new ERR_INVALID_THIS('Blob');
        return createBlobReaderStream(this[kHandle].getReader());
      }

        textStream() {
        if (!isBlob(this))
          throw new ERR_INVALID_THIS('Blob');
        const stream = createBlobReaderStream(this[kHandle].getReader());
        const decoder = lazyTextDecoderStream();
        return stream.pipeThrough(decoder);
      }
    }

    function TransferableBlob(handle, length, type = '') {
      Object.setPrototypeOf(this, Blob.prototype);
      markTransferMode(this, true, false);
      this[kHandle] = handle;
      this[kType] = type;
      this[kLength] = length;
    }

    Object.setPrototypeOf(TransferableBlob.prototype, Blob.prototype);
    Object.setPrototypeOf(TransferableBlob, Blob);

    function createBlob(handle, length, type = '') {
      const transferredBlob = new TransferableBlob(handle, length, type);

      transferredBlob.constructor = Blob;

      return transferredBlob;
    }

    Object.defineProperty(Blob.prototype, SymbolToStringTag, {
      __proto__: null,
      configurable: true,
      value: 'Blob',
    });

    Object.defineProperties(Blob.prototype, {
      size: kEnumerableProperty,
      type: kEnumerableProperty,
      slice: kEnumerableProperty,
      stream: kEnumerableProperty,
      textStream: kEnumerableProperty,
      text: kEnumerableProperty,
      arrayBuffer: kEnumerableProperty,
      bytes: kEnumerableProperty,
    });

    function resolveObjectURL(url) {
      url = `${url}`;
      try {
        const parsed = new URL(url);

        const split = parsed.pathname.split(':', 3);

        if (split.length !== 2)
          return;

        const {
          0: base,
          1: id,
        } = split;

        if (base !== 'nodedata')
          return;

        const ret = getDataObject(id);

        if (ret === undefined)
          return;

        const {
          0: handle,
          1: length,
          2: type,
        } = ret;

        if (handle !== undefined)
          return createBlob(handle, length, type);
      } catch {
      }
    }

    function createBlobFromFilePath(path, options) {
      const maybeBlob = _createBlobFromFilePath(path);
      if (maybeBlob === undefined) {
        return lazyDOMException('The blob could not be read', 'NotReadableError');
      }
      const { 0: blob, 1: length } = maybeBlob;
      const res = createBlob(blob, length, options?.type);
      res[kNotCloneable] = true;
      return res;
    }

    function arrayBuffer(blob) {
      const { promise, resolve, reject } = PromiseWithResolvers();
      const reader = blob[kHandle].getReader();
      const buffers = [];
      const readNext = () => {
        reader.pull((status, buffer) => {
          if (status === 0) {
            resolve(concat(buffers));
            return;
          } else if (status < 0) {
            const error = lazyDOMException('The blob could not be read', 'NotReadableError');
            reject(error);
            return;
          }
          if (buffer !== undefined)
            buffers.push(buffer);
          queueMicrotask(() => readNext());
        });
      };
      readNext();
      return promise;
    }

    function getBlobDataSync(blob) {
      const reader = blob[kHandle].getReader();
      const buffers = [];
      let result;
      let ended = false;
      while (!ended) {
        let sync = false;
        reader.pull((status, buffer) => {
          sync = true;
          if (status === 0) {
            result = concat(buffers);
            ended = true;
            return;
          } else if (status < 0) {
            ended = true;
            return;
          }
          if (buffer !== undefined)
            buffers.push(buffer);
        });
        if (!sync) {
          break;
        }
      }
      return result;
    }

    function createBlobReaderStream(reader) {
      return new lazyReadableStream({
        type: 'bytes',
        start(c) {
          this.pendingPulls = [];
          let immediate;
          this.wakeup = () => {
            if (this.pendingPulls.length > 0) {
              immediate ??= setImmediate(() => {
                immediate = undefined;
                this.readNext(c);
              });
            }
          };
        },
        pull(c) {
          const { promise, resolve, reject } = PromiseWithResolvers();
          if (this.pendingPulls.length === 0) {
            reader.setWakeup(this.wakeup);
          }
          this.pendingPulls.push({ resolve, reject });
          this.readNext(c);
          return promise;
        },
        clearWakeupIfIdle() {
          if (this.pendingPulls.length === 0) {
            reader.setWakeup(undefined);
          }
        },
        readNext(c) {
          reader.pull((status, buffer) => {
            if (this.pendingPulls.length === 0) {
              reader.setWakeup(undefined);
              return;
            }
            if (status === 0) {
              reader.setWakeup(undefined);
              c.close();
              c.byobRequest?.respond(0);
              const pending = this.pendingPulls.shift();
              pending.resolve();
              return;
            } else if (status < 0) {
              reader.setWakeup(undefined);
              const error =
                lazyDOMException('The blob could not be read',
                                 'NotReadableError');
              const pending = this.pendingPulls.shift();
              c.error(error);
              pending.reject(error);
              return;
            } else if (status === 2) {
              return;
            }
            if (buffer !== undefined && buffer.byteLength !== 0) {
              c.enqueue(new Uint8Array(buffer));
            }
            setImmediate(() => {
              if (c.desiredSize < 0) {
                if (this.pendingPulls.length !== 0) {
                  const pending = this.pendingPulls.shift();
                  pending.resolve();
                  this.clearWakeupIfIdle();
                }
                return;
              }
              this.readNext(c);
            });
          });
        },
        cancel(reason) {
          reader.setWakeup(undefined);
          for (const pending of this.pendingPulls) {
            pending.reject(reason);
          }
          this.pendingPulls = [];
        },
      }, { highWaterMark: 0 });
    }

    const kMaxBatchChunks = 16;

    const kDefaultMaxBatchBytes = 65536;

    async function* createBlobReaderIterable(reader, options = kEmptyObject) {
      const { maxBatchBytes = kDefaultMaxBatchBytes } = options;
      let wakeup = PromiseWithResolvers();
      let immediate;
      reader.setWakeup(() => {
        immediate ??= setImmediate(() => {
          immediate = undefined;
          wakeup.resolve?.();
        });
      });

      try {
        while (true) {
          const batch = [];
          let batchBytes = 0;
          let blocked = false;
          let eos = false;
          let error = null;

          while (true) {
            let pullResult;
            reader.pull((status, buffer) => {
              pullResult = { status, buffer };
            });

            if (pullResult.status === 0) {
              eos = true;
              break;
            }
            if (pullResult.status < 0) {
              error = new ERR_INVALID_STATE('The reader is not readable');
              break;
            }
            if (pullResult.status === 2) {
              blocked = true;
              break;
            }
            const chunk = new Uint8Array(pullResult.buffer);
            batch.push(chunk);
            batchBytes += chunk.byteLength;
            if (batchBytes >= maxBatchBytes || batch.length >= kMaxBatchChunks) {
              break;
            }
          }

          if (batch.length > 0) {
            yield batch;
          }

          if (eos) return;
          if (error) throw error;

          if (blocked) {
            await wakeup.promise;
            wakeup = PromiseWithResolvers();
          }
        }
      } finally {
        reader.setWakeup(undefined);
      }
    }

    module.exports = {
      Blob,
      createBlob,
      createBlobFromFilePath,
      createBlobReaderIterable,
      createBlobReaderStream,
      getBlobDataSync,
      isBlob,
      kHandle,
      kType,
      resolveObjectURL,
      TransferableBlob,
    };
  },
  "internal/file": function (module, exports, require, process, primordials, internalBinding) {
    'use strict';

    const {
      DateNow,
      FunctionPrototypeCall,
      NumberIsNaN,
      ObjectDefineProperties,
      ObjectSetPrototypeOf,
      StringPrototypeToWellFormed,
      Symbol,
      SymbolToStringTag,
    } = primordials;

    const {
      Blob,
      TransferableBlob,
    } = require('internal/blob');

    const {
      customInspectSymbol: kInspect,
      kEnumerableProperty,
      kEmptyObject,
    } = require('internal/util');

    const {
      codes: {
        ERR_INVALID_THIS,
        ERR_MISSING_ARGS,
      },
    } = require('internal/errors');

    const {
      inspect,
    } = require('internal/util/inspect');

    const {
      kClone,
      kDeserialize,
    } = require('internal/worker/js_transferable');

    const kState = Symbol('state');

    function isFile(object) {
      return object?.[kState] !== undefined;
    }

    class FileState {
      name;
      lastModified;

        constructor(name, lastModified) {
        this.name = name;
        this.lastModified = lastModified;
      }
    }

    class File extends Blob {
      constructor(fileBits, fileName, options = kEmptyObject) {
        if (arguments.length < 2) {
          throw new ERR_MISSING_ARGS('fileBits', 'fileName');
        }

        super(fileBits, options);

        let { lastModified } = options ?? kEmptyObject;

        if (lastModified !== undefined) {
          lastModified = +lastModified;

          if (Number.isNaN(lastModified)) {
            lastModified = 0;
          }
        } else {
          lastModified = Date.now();
        }

        this[kState] = new FileState(`${fileName}`.toWellFormed(), lastModified);
      }

      get name() {
        if (!isFile(this))
          throw new ERR_INVALID_THIS('File');

        return this[kState].name;
      }

      get lastModified() {
        if (!isFile(this))
          throw new ERR_INVALID_THIS('File');

        return this[kState].lastModified;
      }

      [kInspect](depth, options) {
        if (depth < 0) {
          return this;
        }

        const opts = {
          ...options,
          depth: options.depth == null ? null : options.depth - 1,
        };

        return `File ${inspect({
          size: this.size,
          type: this.type,
          name: this[kState].name,
          lastModified: this[kState].lastModified,
        }, opts)}`;
      }

      [kClone]() {
        return {
          data: { ...super[kClone]().data, ...this[kState] },
          deserializeInfo: 'internal/file:TransferableFile',
        };
      }

      [kDeserialize](data) {
        super[kDeserialize](data);

        this[kState] = new FileState(data.name, data.lastModified);
      }
    }

    function TransferableFile(handle, length, type = '') {
      FunctionPrototypeCall(TransferableBlob, this, handle, length, type);
      Object.setPrototypeOf(this, File.prototype);
    }

    Object.setPrototypeOf(TransferableFile.prototype, File.prototype);
    Object.setPrototypeOf(TransferableFile, File);

    Object.defineProperties(File.prototype, {
      name: kEnumerableProperty,
      lastModified: kEnumerableProperty,
      [SymbolToStringTag]: {
        __proto__: null,
        configurable: true,
        value: 'File',
      },
    });

    module.exports = {
      File,
      TransferableFile,
    };
  },
  "blob": function (module, exports, require, process, primordials, internalBinding) {
    "use strict";

    const { Blob, kHandle, resolveObjectURL } = require("internal/blob");
    const { File } = require("internal/file");

    module.exports = { Blob, File, resolveObjectURL };

    Object.defineProperties(module.exports, {
      // fetch uses this to send a blob's bytes without waiting on a stream
      bytesOf: { value: (blob) => joined(blob[kHandle].pieces) },
      // and structuredClone this, to make a clone's
      Stored: { value: Stored },
    });
  },
};

const loaded = new Map();

// returns a module this file holds, looked up by its node name
function own(name) {
  if (loaded.has(name)) return loaded.get(name).exports;
  if (Object.hasOwn(shims, name)) {
    const made = { exports: shims[name]() };
    loaded.set(name, made);
    return made.exports;
  }
  if (!Object.hasOwn(files, name)) {
    throw new Error("no module " + name + " in this port");
  }
  const made = { exports: {} };
  loaded.set(name, made);
  files[name](
    made,
    made.exports,
    load,
    shims.process(),
    shims.primordials,
    shims.internalBinding,
  );
  shims.afterLoad?.[name]?.(made.exports);
  return made.exports;
}

// lets other ports load the files here, but not the stand-ins, which only
// answer this port's own requires
function shared(name) {
  if (!Object.hasOwn(files, name)) {
    throw new Error("no module " + name + " in this port");
  }
  return own(name);
}

// the files here call this as require. It tries this file's modules first,
// then the fallback
function load(name) {
  if (
    loaded.has(name) ||
    Object.hasOwn(shims, name) ||
    Object.hasOwn(files, name) ||
    shims.fallback === undefined
  ) {
    return own(name);
  }
  return shims.fallback(name);
}

module.exports = load("blob");
