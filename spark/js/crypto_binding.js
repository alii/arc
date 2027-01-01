"use strict";

// what node has in c++ for its crypto: the binding that the files in
// lib/internal/crypto drive

const internal = require("spark:internal");
const loop = require("spark:loop");
const { Buffer } = require("node:buffer");
// the script can change these
const { from: toBuffer, alloc: emptyBuffer, concat: concatBytes, isEncoding } = Buffer;

// ---- errors ----

// the number, the name in an error's code and the name in its text of each part
// of openssl
const libraries = {
  __proto__: null,
  BN: [3, "BN_", "bignum routines"],
  RSA: [4, "RSA_", "rsa routines"],
  DH: [5, "DH_", "Diffie-Hellman routines"],
  EVP: [6, "EVP_", "digital envelope routines"],
  PEM: [9, "PEM_", "PEM routines"],
  DSA: [10, "DSA_", "dsa routines"],
  X509: [11, "X509_", "x509 certificate routines"],
  ASN1: [13, "ASN1_", "asn1 encoding routines"],
  CRYPTO: [15, "CRYPTO_", "common libcrypto routines"],
  EC: [16, "EC_", "elliptic curve routines"],
  SSL: [20, "", "SSL routines"],
  PKCS12: [35, "PKCS12_", "PKCS12 routines"],
  STORE: [44, "OSSL_STORE_", "STORE routines"],
  PROV: [57, "", "Provider routines"],
  DECODER: [60, "", "DECODER routines"],
};

function opensslText(library, number, reason) {
  const [index, , name] = libraries[library];
  const id = (index * 2 ** 23 + number).toString(16).toUpperCase().padStart(8, "0");
  return `error:${id}:${name}::${reason}`;
}

// `stack` is what openssl says about the same failure, the last one first
function opensslError(library, number, reason, stack, text = opensslText(library, number, reason)) {
  const error = new Error(text);
  if (stack !== undefined) error.opensslErrorStack = stack;
  const [, prefix, name] = libraries[library];
  error.library = name;
  error.reason = reason;
  const code = reason.replaceAll(" ", "_").toUpperCase();
  error.code = library === "SSL" ? `ERR_SSL_${code}` : `ERR_OSSL_${prefix}${code}`;
  return error;
}

const unsupported = ["DECODER", 0x8010c, "unsupported"];
const interrupted = ["CRYPTO", 0x80109, "interrupted or cancelled"];
const badDecrypt = ["PROV", 0x64, "bad decrypt"];

// the reasons that the natives give
const reasons = {
  __proto__: null,
  "operation not supported for this keytype": ["EVP", 0x96],
  "invalid digest": ["PROV", 0x7a],
  "digest not allowed": ["PROV", 0xae],
  "invalid padding mode": ["PROV", 0xa8],
  "illegal or unsupported padding mode": ["PROV", 0xa5],
  "invalid salt length": ["PROV", 0x70],
  "pss saltlen too small": ["PROV", 0xac],
  "digest too big for rsa key": ["RSA", 0x70],
  "data too large for key size": ["RSA", 0x6e],
  "provider signature failure": ["EVP", 0xea],
};

function failedCipher(reason, number) {
  return opensslError("PROV", number, reason, [opensslText("PROV", number, reason)]);
}

function failedFor(reason) {
  if (reason === "context not supported") {
    return nodeError("ERR_CRYPTO_OPERATION_FAILED", "Context parameter is unsupported");
  }
  const [library, number] = reasons[reason];
  const stack =
    library === "RSA"
      ? [
          opensslText("EVP", 0xea, "provider signature failure"),
          opensslText("PROV", 0x80004, "RSA lib"),
        ]
      : undefined;
  return opensslError(library, number, reason, stack);
}

// node's own errors, the ones that it throws from c++
const nodeErrors = {
  __proto__: null,
  ERR_CRYPTO_INCOMPATIBLE_KEY_OPTIONS: [
    Error,
    "The selected key encoding is incompatible with the key type",
  ],
  ERR_CRYPTO_INITIALIZATION_FAILED: [Error, "Initialization failed"],
  ERR_CRYPTO_INVALID_AUTH_TAG: [TypeError, "Invalid authentication tag"],
  ERR_CRYPTO_INVALID_COUNTER: [TypeError, "Invalid counter"],
  ERR_INVALID_ARG_TYPE: [TypeError, "Invalid argument type"],
  ERR_CRYPTO_INVALID_CURVE: [TypeError, "Invalid EC curve name"],
  ERR_CRYPTO_INVALID_DIGEST: [TypeError, "Invalid digest"],
  ERR_CRYPTO_INVALID_IV: [TypeError, "Invalid initialization vector"],
  ERR_CRYPTO_INVALID_JWK: [TypeError, "Invalid JWK format"],
  ERR_CRYPTO_INVALID_KEYLEN: [RangeError, "Invalid key length"],
  ERR_CRYPTO_INVALID_KEYPAIR: [RangeError, "Invalid key pair"],
  ERR_CRYPTO_INVALID_KEYTYPE: [RangeError, "Invalid key type"],
  ERR_CRYPTO_INVALID_MAC: [TypeError, "Invalid MAC"],
  ERR_CRYPTO_INVALID_MESSAGELEN: [RangeError, "Invalid message length"],
  ERR_CRYPTO_INVALID_SCRYPT_PARAMS: [RangeError, "Invalid scrypt params"],
  ERR_CRYPTO_INVALID_STATE: [Error, "Invalid state"],
  ERR_CRYPTO_JWK_UNSUPPORTED_CURVE: [Error, "Unsupported JWK EC curve"],
  ERR_CRYPTO_JWK_UNSUPPORTED_KEY_TYPE: [Error, "Unsupported JWK Key Type."],
  ERR_CRYPTO_OPERATION_FAILED: [Error, "Operation failed"],
  ERR_CRYPTO_UNKNOWN_CIPHER: [Error, "Unknown cipher"],
  ERR_CRYPTO_UNKNOWN_DH_GROUP: [Error, "Unknown DH group"],
  ERR_CRYPTO_UNSUPPORTED_OPERATION: [Error, "Unsupported crypto operation"],
  ERR_CRYPTO_TIMING_SAFE_EQUAL_LENGTH: [
    RangeError, "Input buffers must have the same byte length",
  ],
  ERR_INVALID_ARG_VALUE: [TypeError, "Invalid argument value"],
  ERR_INVALID_THIS: [TypeError, "Value of \"this\" is the wrong type"],
  ERR_MISSING_ARGS: [TypeError, "Missing arguments"],
  ERR_MISSING_PASSPHRASE: [TypeError, "Passphrase required for encrypted key"],
  ERR_OSSL_EVP_INVALID_DIGEST: [Error, "Invalid digest used"],
  ERR_OUT_OF_RANGE: [RangeError, "value is out of range"],
};

function nodeError(code, message) {
  const [Base, usual] = nodeErrors[code];
  const error = new Base(message ?? usual);
  error.code = code;
  return error;
}

// ---- bytes ----

function isBytes(value) {
  return ArrayBuffer.isView(value) || value instanceof ArrayBuffer || value instanceof SharedArrayBuffer;
}

// like node, read a string as utf8 if node doesn't know its encoding. The bytes
// are a copy, so what happens to the script's own ones later doesn't matter
function bytesOf(data, encoding) {
  if (typeof data === "string") {
    return toBuffer(data, isEncoding(encoding) ? encoding : "utf8");
  }
  return new Uint8Array(viewOf(data));
}

// like `subarray`, which would ask the script what kind of array to make
function part(bytes, from, to = bytes.length) {
  return new Uint8Array(bytes.buffer, bytes.byteOffset + from, to - from);
}

// what a view is of. The script can't change these answers
const { getOwnPropertyDescriptor, getPrototypeOf } = Object;
const placeIn = (prototype) => {
  const names = ["buffer", "byteOffset", "byteLength"];
  const getters = names.map((name) => getOwnPropertyDescriptor(prototype, name).get);
  return (view) => getters.map((get) => Reflect.apply(get, view, []));
};
const typedArray = getPrototypeOf(Uint8Array.prototype);
const typeName = getOwnPropertyDescriptor(typedArray, Symbol.toStringTag).get;
const placeOfArray = placeIn(typedArray);
const placeOfDataView = placeIn(DataView.prototype);
const detached = getOwnPropertyDescriptor(ArrayBuffer.prototype, "detached").get;
const isGone = (buffer) => buffer instanceof ArrayBuffer && Reflect.apply(detached, buffer, []);

function viewOf(data) {
  if (!ArrayBuffer.isView(data)) return new Uint8Array(isGone(data) ? 0 : data);
  const isArray = Reflect.apply(typeName, data, []) !== undefined;
  const place = (isArray ? placeOfArray : placeOfDataView)(data);
  return isGone(place[0]) ? new Uint8Array(0) : new Uint8Array(...place);
}

// takes as long for every two of a size, so the time says nothing about them
const isSame = (one, other) => one.length === other.length && native.isSame(one, other);

function joined(chunks) {
  if (chunks.length === 1) return chunks[0];
  let size = 0;
  for (const chunk of chunks) size += chunk.length;
  const all = new Uint8Array(size);
  let at = 0;
  for (const chunk of chunks) {
    all.set(chunk, at);
    at += chunk.length;
  }
  return all;
}

// gives the bytes as a Buffer if node doesn't know the digest's encoding
function encoded(bytes, encoding) {
  const buffer = toBuffer(bytes);
  return isEncoding(encoding) ? buffer.toString(encoding) : buffer;
}

// ---- fips ----

// asking for it never fails, but there's no provider that has it, and so
// nothing works until it's off again
const fips = { isOn: 0, generation: 0n };

const notProvided = (text) => opensslError("EVP", 0x8010c, "unsupported", undefined, text);

function checkFips() {
  if (fips.isOn === 1) throw notProvided();
}

// ---- jobs ----

const kCryptoJobAsync = 0;
const kCryptoJobSync = 1;
const kCryptoJobWebCrypto = 2;

// a finished job's callback gets a turn of the loop to itself
const finished = [];
let waiting = 0;
loop.addSource({
  step() {
    const next = finished.shift();
    if (next === undefined) return false;
    waiting--;
    const prior = native.setContext(next.frame);
    next.run();
    native.setContext(prior);
    return true;
  },
  wait: () => (finished.length > 0 ? 0 : -1),
  alive: () => finished.length > 0,
  resources: () => new Array(waiting).fill("CryptoJob"),
});

// some work that node does on a thread
class Job {
  #mode;
  #work;
  #start;
  #finish;

  // `work` gives a value or throws
  prepare(mode, work) {
    this.#mode = mode;
    this.#work = fips.isOn === 1 ? () => this.refuse() : work;
  }

  // what there is to say when nothing works
  refuse() {
    checkFips();
  }

  // the same for what the host does. `start` gives what it says or, if it's for
  // later, a promise for that, and `finish` makes the value out of it
  prepareSlow(mode, start, finish = (answer) => answer) {
    this.prepare(mode, () => finish(start(false)));
    if (fips.isOn === 1) return;
    this.#start = () => start(true);
    this.#finish = finish;
  }

  run() {
    if (this.#mode === kCryptoJobSync) {
      try {
        return [undefined, this.#work()];
      } catch (error) {
        return [error, undefined];
      }
    }
    if (this.#mode === kCryptoJobWebCrypto) {
      return new Promise((resolve, reject) => {
        this.#runLater((error, value) => {
          if (error === undefined) settle(resolve, value);
          else reject(operationError(error));
        });
      });
    }
    this.#runLater((error, value) => {
      if (error === undefined) this.ondone(undefined, value);
      else this.ondone(error);
    });
    return undefined;
  }

  #runLater(done) {
    const frame = native.getContext();
    waiting++;
    const end = (...result) => finished.push({ frame, run: () => done(...result) });
    const tell = (work) => {
      let value;
      try {
        value = work();
      } catch (error) {
        end(error);
        return;
      }
      end(undefined, value);
    };
    if (this.#start === undefined) {
      tell(this.#work);
      return;
    }
    let started;
    try {
      started = this.#start();
    } catch (error) {
      end(error);
      return;
    }
    internal.whenDone(started, ({ answer }) => tell(() => this.#finish(answer)), end);
  }
}

const operationError = (cause) =>
  new DOMException("The operation failed for an operation-specific reason", {
    name: "OperationError",
    cause,
  });

// a promise looks for a `then`, and that shouldn't find one that the script gave
// every object
function settle(resolve, value) {
  const shadows = typeof value === "object" && value !== null && !Object.hasOwn(value, "then");
  if (shadows) Object.defineProperty(value, "then", { value: undefined, configurable: true });
  resolve(value);
  if (shadows) delete value.then;
}

// ---- digests ----

// openssl knows these, but not without its legacy provider
const legacy = /^((rsa-)?(md4|mdc2)|md4withrsaencryption|whirlpool)$/i;

// what's wrong with a digest that there isn't
function noDigest(name, otherwise) {
  return legacy.test(name) ? opensslError("EVP", 0x8010c, "unsupported") : otherwise;
}

const digestSize = (name) => native.hash(name, new Uint8Array(0)).byteLength;

// most digests are of little, which goes to the natives in one call
const KEPT = 65536;

// what a digest was given, up to KEPT bytes of it, and past that what the natives
// have made of it so far
class Given {
  #name;
  #key;
  #chunks = [];
  #size = 0;
  #state;

  constructor(name, key) {
    this.#name = name;
    this.#key = key;
  }

  copy() {
    const copy = new Given(this.#name, this.#key);
    copy.#chunks = [...this.#chunks];
    copy.#size = this.#size;
    copy.#state = this.#state;
    return copy;
  }

  add(bytes) {
    this.#chunks.push(bytes);
    this.#size += bytes.length;
    if (this.#size < KEPT) return;
    this.#state = native.digestMore(this.#state, joined(this.#chunks), this.#name, this.#key);
    this.#chunks = [];
    this.#size = 0;
  }

  digest(length) {
    const rest = joined(this.#chunks);
    if (this.#state !== undefined) return native.digestEnd(this.#state, rest, length);
    if (this.#key !== undefined) return native.hmac(this.#name, this.#key, rest);
    return native.hash(this.#name, rest, length);
  }
}

class Hash {
  #name;
  #length;
  #given;

  constructor(algorithm, length, id, cache, functionName, customization) {
    const isCopy = algorithm instanceof Hash;
    this.#name = isCopy ? algorithm.#name : algorithm;
    this.#length = length;
    this.#given = isCopy ? algorithm.#given.copy() : new Given(algorithm);
    const unknown = () => new Error("Digest method not supported");
    checkFips();
    if (!isDigest(this.#name)) throw noDigest(this.#name, unknown());
    if (functionName !== undefined || customization !== undefined) throw unknown();
    if (length !== undefined && !native.isXof(this.#name) && length !== digestSize(this.#name)) {
      throw opensslError("EVP", 0xb2, "not XOF or invalid length");
    }
  }

  update(data, encoding) {
    this.#given.add(bytesOf(data, encoding));
    return true;
  }

  digest(encoding) {
    return encoded(this.#given.digest(this.#length), encoding);
  }
}

function isDigest(name) {
  return native.hash(name, new Uint8Array(0)) !== undefined;
}

class Hmac {
  #given;

  init(name, key) {
    key = secretOf(key);
    checkFips();
    if (native.hmac(name, key, new Uint8Array(0)) === undefined) {
      if (native.isXof(name)) throw new Error("error:00000000:lib(0)::reason(0)");
      throw noDigest(name, nodeError("ERR_CRYPTO_INVALID_DIGEST", `Invalid digest: ${name}`));
    }
    this.#given = new Given(name, key);
  }

  update(data, encoding) {
    this.#given.add(bytesOf(data, encoding));
    return true;
  }

  digest(encoding) {
    return encoded(this.#given.digest(), encoding);
  }
}

function oneShotDigest(
  algorithm,
  id,
  cache,
  input,
  outputEncoding,
  encodingId,
  outputLength,
  functionName,
  customization,
) {
  checkFips();
  if (!isDigest(algorithm)) {
    throw noDigest(algorithm, new Error(`Digest method ${algorithm} is not supported`));
  }
  if (outputLength !== undefined && !native.isXof(algorithm) && outputLength !== digestSize(algorithm)) {
    throw new Error(
      `Output length ${outputLength} is invalid for ${algorithm}, which does not support XOF`,
    );
  }
  if (functionName !== undefined || customization !== undefined) {
    throw new Error("Digest options are not supported");
  }
  return encoded(native.hash(algorithm, bytesOf(input, "utf8"), outputLength), outputEncoding);
}

// ---- random bytes ----

const noRandom = () =>
  opensslError("EVP", 0x8010c, "unsupported", [
    "error:12000090:random number generator::unable to fetch drbg",
  ]);

const random = (size, isLater) => (isLater ? native.randomLater(size) : native.random(size));

function fill(target, offset, size) {
  if (size === 0) return;
  if (fips.isOn === 1) throw noRandom();
  part(viewOf(target), offset, offset + size).set(new Uint8Array(random(size)));
}

class RandomBytesJob extends Job {
  refuse() {
    throw noRandom();
  }

  constructor(mode, target, offset, size) {
    super();
    if (size === 0) {
      this.prepare(mode, () => fill(target, offset, size));
      return;
    }
    this.prepareSlow(
      mode,
      (isLater) => random(size, isLater),
      (bytes) => part(viewOf(target), offset, offset + size).set(new Uint8Array(bytes)),
    );
  }
}

// ---- keys ----

const kKeyTypeSecret = 0;
const kKeyTypePublic = 1;
const kKeyTypePrivate = 2;

const kKeyFormatDER = 0;
const kKeyFormatPEM = 1;
const kKeyFormatJWK = 2;
const kKeyFormatRawPublic = 3;
const kKeyFormatRawPrivate = 4;
const kKeyFormatRawSeed = 5;
const kKeyFormatStore = 6;

const structures = ["pkcs1", "pkcs8", "spki", "sec1"];

// a key. `bytes` are the secret, or the DER that the natives take for the rest
class KeyData {
  constructor(type, kind, bytes) {
    this.type = type;
    this.kind = kind;
    this.bytes = bytes;
    internal.transferable.shared.add(this);
  }

  static from([kind, der, isPrivate]) {
    return new KeyData(isPrivate ? kKeyTypePrivate : kKeyTypePublic, kind, new Uint8Array(der));
  }

  get isPrivate() {
    return this.type === kKeyTypePrivate;
  }

  // the public half, which a public key is already
  get shown() {
    if (!this.isPrivate) return this;
    return (this.public ??= new KeyData(
      kKeyTypePublic,
      this.kind,
      new Uint8Array(native.publicHalf(this.bytes)),
    ));
  }
}

function isRaw(format) {
  return format === kKeyFormatRawPublic || format === kKeyFormatRawPrivate || format === kKeyFormatRawSeed;
}

// the same five arguments stand for a key everywhere: what holds it, and then
// the format, the type, the password and the curve, if what holds it isn't a
// key object
function privateKeyOf(holder, format, type, password) {
  if (holder instanceof KeyObjectHandle) return holder.data;
  if (!isBytes(holder) && typeof holder !== "string") {
    if (format === kKeyFormatJWK) return keyOfJwk(holder);
    return storedKey(holder, password);
  }
  if (isRaw(format)) return keyOfRaw(...arguments);
  return readPrivate(holder, format, type, password);
}

// openssl has loaders for what an address is of, and we have the one for files
function storedKey({ uri, properties }, password) {
  const noFile = systemText("ENOENT");
  const notStored = ["STORE", 0x8010c, "unsupported"];
  const missing = (...rest) => opensslError(...notStored, [opensslText(...notStored), ...rest]);
  if (/^[a-z][a-z0-9+.-]*:/i.test(uri)) throw uri.includes("://") ? missing() : missing(noFile);
  if (/provider\s*=(?!\s*default\b)/.test(properties ?? "")) throw missing();
  let bytes;
  try {
    bytes = internal.find("fs").readFileSync(uri);
  } catch (error) {
    if (error.code === "EISDIR") {
      throw nodeError(
        "ERR_CRYPTO_OPERATION_FAILED",
        "No private key found through the OpenSSL STORE loader",
      );
    }
    const text = systemText(error.code);
    const failed = new Error(text);
    failed.library = "system library";
    failed.opensslErrorStack = [text];
    throw failed;
  }
  const label = /-----BEGIN ([^-]*)-----/.exec(bytes.latin1Slice())?.[1];
  if (label !== undefined && !label.endsWith("PRIVATE KEY")) throw missing();
  const isOld = label !== undefined && label !== "ENCRYPTED PRIVATE KEY";
  const wrong = isOld ? ["PEM", 0x65, "bad decrypt"] : ["PKCS12", 0x74, "pkcs12 cipherfinal error"];
  const ways =
    label === undefined
      ? [[kKeyFormatDER, structures.indexOf("pkcs8")], [kKeyFormatDER, structures.indexOf("pkcs1")]]
      : [[kKeyFormatPEM]];
  for (const [format, type] of ways) {
    const read = native.readKey(
      bytesOf(bytes),
      true,
      format === kKeyFormatPEM ? "pem" : structures[type],
      password == null ? null : bytesOf(password),
    );
    if (typeof read !== "string") return KeyData.from(read);
    if (read === "needs password") throw nodeError("ERR_MISSING_PASSPHRASE");
    if (read === "bad decrypt") {
      throw opensslError(...wrong, [opensslText(...wrong), opensslText(...badDecrypt)]);
    }
  }
  throw nodeError(
    "ERR_CRYPTO_OPERATION_FAILED",
    "Failed to load private key through an OpenSSL STORE loader",
  );
}

function systemText(code) {
  const number = -internal.errnoOf(code);
  const text = internal.internalBinding("uv").getErrorMessage(-number);
  const id = (2 ** 31 + number).toString(16).toUpperCase();
  return `error:${id}:system library::${text[0].toUpperCase()}${text.slice(1)}`;
}

function anyKeyOf(holder, format, type, password) {
  if (holder instanceof KeyObjectHandle) return holder.data;
  if (!isBytes(holder) && typeof holder !== "string") {
    if (format === kKeyFormatJWK) return keyOfJwk(holder);
    throw nodeError(
      "ERR_INVALID_ARG_VALUE",
      "URLs for OpenSSL STORE loaders are only accepted for private keys",
    );
  }
  if (isRaw(format)) return keyOfRaw(...arguments);
  const bytes = bytesOf(holder);
  if (format === kKeyFormatPEM) {
    const read = native.readKey(bytes, false, "pem", null);
    if (typeof read !== "string") return KeyData.from(read);
    if (read === "unsupported") return readPrivate(holder, format, type, password);
    throw opensslError("ASN1", 0xa8, "wrong tag", [
      opensslText(...unsupported),
      opensslText("ASN1", 0x8010a, "nested asn1 error"),
      opensslText("ASN1", 0xa8, "wrong tag"),
    ]);
  }
  const structure = structures[type];
  if (structure === "pkcs8" || structure === "sec1" || (structure === "pkcs1" && looksPrivate(bytes))) {
    return readPrivate(holder, format, type, password);
  }
  const read = native.readKey(bytes, false, structure, null);
  if (typeof read !== "string") return KeyData.from(read);
  const error = structure === "pkcs1" ? unsupported : ["ASN1", 0xa8, "wrong tag"];
  throw opensslError(...error, [opensslText(...error)], "Failed to read asymmetric key");
}

// a private key starts with a version, and a public one with a larger number
function looksPrivate(bytes) {
  if (bytes.length < 2 || bytes[0] !== 0x30) return false;
  const at = bytes[1] & 0x80 ? 2 + (bytes[1] & 0x7f) : 2;
  return bytes[at] === 2 && bytes[at + 1] === 1 && bytes[at + 2] <= 1;
}

function readPrivate(holder, format, type, password) {
  const bytes = bytesOf(holder);
  const isPem = format === kKeyFormatPEM;
  // openssl has room for this much of a password
  const long = password != null && viewOf(password).length > 1024;
  const given = password == null || long ? null : bytesOf(password);
  const read = native.readKey(bytes, true, isPem ? "pem" : structures[type], given);
  if (typeof read !== "string") return KeyData.from(read);
  switch (read) {
    case "needs password":
      if (!isPem && !long) throw nodeError("ERR_MISSING_PASSPHRASE");
      throw opensslError(...interrupted, [
        opensslText("PEM", 0x68, "bad password read"),
        opensslText(...interrupted),
        opensslText(...interrupted),
      ]);
    case "bad decrypt":
      throw opensslError(...badDecrypt, [
        opensslText("PKCS12", 0x74, "pkcs12 cipherfinal error"),
        opensslText(...badDecrypt),
      ]);
    case "unsupported":
      if (bytes.length === 0 && !isPem) break;
      throw opensslError(...unsupported, [opensslText(...unsupported)]);
    default:
      if (bytes.length === 0) break;
      throw opensslError("ASN1", 0xa8, "wrong tag", [
        opensslText("ASN1", 0x8010a, "nested asn1 error"),
        opensslText("ASN1", 0xa8, "wrong tag"),
      ]);
  }
  throw new Error("Failed to read private key");
}

const edwardsKinds = ["ed25519", "ed448", "x25519", "x448"];
const plainKinds = ["rsa", "rsa-pss", "dsa", "dh"];

// the kinds that a quantum computer doesn't break. In a jwk they have the same
// names, in capitals except for the last letter of the slh-dsa ones
const quantumDsa = ["ml-dsa-44", "ml-dsa-65", "ml-dsa-87"];
const quantumKem = ["ml-kem-512", "ml-kem-768", "ml-kem-1024"];
const slhDsa = ["sha2", "shake"].flatMap((hash) =>
  ["128f", "128s", "192f", "192s", "256f", "256s"].map((size) => `slh-dsa-${hash}-${size}`),
);
const seededKinds = [...quantumDsa, ...quantumKem];
const quantumKinds = [...seededKinds, ...slhDsa];
const quantumName = (kind) =>
  slhDsa.includes(kind) ? kind.slice(0, -1).toUpperCase() + kind.at(-1) : kind.toUpperCase();

function keyOfRaw(holder, format, kind, password, curve) {
  if (plainKinds.includes(kind)) throw incompatible();
  const isSeeded = seededKinds.includes(kind);
  if (kind !== "ec" && !edwardsKinds.includes(kind) && !isSeeded && !slhDsa.includes(kind)) {
    throw nodeError("ERR_INVALID_ARG_VALUE", `Invalid asymmetricKeyType: ${kind.split("\0")[0]}`);
  }
  if (format === (isSeeded ? kKeyFormatRawPrivate : kKeyFormatRawSeed)) throw incompatible();
  if (kind === "ec" && native.curveName(curve) === null) throw nodeError("ERR_CRYPTO_INVALID_CURVE");
  const made = native.rawKey(kind, curve ?? "", bytesOf(holder), format !== kKeyFormatRawPublic);
  if (made === null) throw nodeError("ERR_INVALID_ARG_VALUE", "Invalid key data");
  return KeyData.from(made);
}

const fromBase64url = (text) => toBuffer(text, "base64url");
const toBase64url = (bytes) => toBuffer(bytes).toString("base64url");

const jwkCurves = { __proto__: null, prime256v1: "P-256", secp256k1: "secp256k1", secp384r1: "P-384", secp521r1: "P-521" };
const jwkEdwards = { __proto__: null, ed25519: "Ed25519", ed448: "Ed448", x25519: "X25519", x448: "X448" };

function keyOfJwk(jwk) {
  const { kty } = jwk;
  if (typeof kty !== "string") throw nodeError("ERR_CRYPTO_INVALID_JWK");
  switch (kty) {
    case "RSA":
      return rsaKeyOfJwk(jwk);
    case "EC":
      return ecKeyOfJwk(jwk);
    case "OKP":
      return edwardsKeyOfJwk(jwk);
    case "AKP":
      return quantumKeyOfJwk(jwk);
  }
  throw nodeError("ERR_CRYPTO_INVALID_JWK", `${kty} is not a supported JWK key type`);
}

function rsaKeyOfJwk(jwk) {
  const invalid = () => nodeError("ERR_CRYPTO_INVALID_JWK", "Invalid JWK RSA key");
  const { n, e, d, oth } = jwk;
  if (typeof n !== "string" || typeof e !== "string") throw invalid();
  if (d !== undefined && typeof d !== "string") throw invalid();
  const parts = [n, e];
  if (d === undefined) {
    if (oth !== undefined) throw invalid();
  } else {
    parts.push(d, jwk.p, jwk.q, jwk.dp, jwk.dq, jwk.qi);
    if (oth !== undefined) {
      if (!Array.isArray(oth) || oth.length === 0 || oth.length > 3) throw invalid();
      for (const prime of oth) {
        if (prime === null || typeof prime !== "object") throw invalid();
        parts.push(prime.r, prime.d, prime.t);
      }
    }
  }
  if (!parts.every((part) => typeof part === "string")) throw invalid();
  const made = native.rsaKey(...parts.map(fromBase64url));
  if (made === null) throw invalid();
  return KeyData.from(made);
}

function ecKeyOfJwk(jwk) {
  const invalid = () => nodeError("ERR_CRYPTO_INVALID_JWK", "Invalid JWK EC key");
  const { crv } = jwk;
  if (typeof crv !== "string") throw invalid();
  if (native.curveName(crv) === null) throw nodeError("ERR_CRYPTO_INVALID_CURVE");
  const { x, y, d } = jwk;
  if (typeof x !== "string" || typeof y !== "string") throw invalid();
  if (d !== undefined && typeof d !== "string") throw invalid();
  const made = native.ecKey(
    crv,
    fromBase64url(x),
    fromBase64url(y),
    d === undefined ? null : fromBase64url(d),
  );
  if (made === null) throw invalid();
  return KeyData.from(made);
}

function edwardsKeyOfJwk(jwk) {
  const invalid = () => nodeError("ERR_CRYPTO_INVALID_JWK", "Invalid JWK OKP key");
  const { crv, x, d } = jwk;
  if (typeof crv !== "string" || typeof x !== "string") throw invalid();
  if (d !== undefined && typeof d !== "string") throw invalid();
  const kind = Object.keys(jwkEdwards).find((name) => jwkEdwards[name] === crv);
  if (kind === undefined) throw invalid();
  const key = keyOfHalves(kind, x, d);
  if (key === null) throw invalid();
  return key;
}

function quantumKeyOfJwk(jwk) {
  const { alg, pub, priv } = jwk;
  const kind = quantumKinds.find((kind) => quantumName(kind) === alg);
  if (kind === undefined) throw nodeError("ERR_CRYPTO_INVALID_JWK", 'Unsupported JWK AKP "alg"');
  const isText = typeof pub === "string" && (priv === undefined || typeof priv === "string");
  const key = isText ? keyOfHalves(kind, pub, priv) : null;
  if (key === null) throw nodeError("ERR_CRYPTO_INVALID_JWK", "Invalid JWK AKP key");
  return key;
}

// null if they aren't of the same key
function keyOfHalves(kind, shown, hidden) {
  const half = native.rawKey(kind, "", fromBase64url(shown), false);
  if (half === null) return null;
  if (hidden === undefined) return KeyData.from(half);
  const made = native.rawKey(kind, "", fromBase64url(hidden), true);
  if (made === null) return null;
  const key = KeyData.from(made);
  return native.sameKey(key.bytes, true, half[1], false) ? key : null;
}

function jwkOf(data, target, takesPss) {
  const define = (name, value) => {
    Object.defineProperty(target, name, {
      value: typeof value === "string" ? value : toBase64url(value),
      enumerable: true,
      configurable: true,
      writable: true,
    });
  };
  if (data.type === kKeyTypeSecret) {
    define("kty", "oct");
    define("k", data.bytes);
    return target;
  }
  const { kind } = data;
  const [name, ...parts] = native.keyParts(data.bytes, data.isPrivate);
  if (kind === "rsa" || (kind === "rsa-pss" && takesPss)) {
    define("kty", "RSA");
    ["n", "e", "d", "p", "q", "dp", "dq", "qi"].forEach((part, index) => {
      if (index < parts.length) define(part, parts[index]);
    });
    if (parts.length > 8) {
      const others = [];
      for (let at = 8; at < parts.length; at += 3) {
        const [r, d, t] = parts.slice(at, at + 3).map(toBase64url);
        others.push({ r, d, t });
      }
      Object.defineProperty(target, "oth", {
        value: others,
        enumerable: true,
        configurable: true,
        writable: true,
      });
    }
    return target;
  }
  if (kind === "ec") {
    define("kty", "EC");
    define("x", parts[0]);
    define("y", parts[1]);
    const crv = jwkCurves[name];
    if (crv === undefined) {
      throw nodeError("ERR_CRYPTO_JWK_UNSUPPORTED_CURVE", `Unsupported JWK EC curve: ${name}.`);
    }
    define("crv", crv);
    if (data.isPrivate) define("d", parts[2]);
    return target;
  }
  if (kind in jwkEdwards) {
    define("kty", "OKP");
    define("crv", jwkEdwards[kind]);
    define("x", parts[0]);
    if (data.isPrivate) define("d", parts[1]);
    return target;
  }
  if (quantumKinds.includes(kind)) {
    if (data.isPrivate && parts.length === 1) {
      throw nodeError("ERR_CRYPTO_OPERATION_FAILED", "key does not have an available seed");
    }
    define("kty", "AKP");
    define("alg", quantumName(kind));
    define("pub", parts[0]);
    if (data.isPrivate) define("priv", parts[1]);
    return target;
  }
  throw nodeError("ERR_CRYPTO_JWK_UNSUPPORTED_KEY_TYPE");
}

function writeKey(data, format, type, cipher, password) {
  const wantsPem = format === kKeyFormatPEM;
  let random = null;
  if (typeof cipher === "string") {
    if (!native.isKeyCipher(cipher)) throw nodeError("ERR_CRYPTO_UNKNOWN_CIPHER");
    random = native.random(32);
  }
  const written = native.writeKey(
    data.bytes,
    data.isPrivate,
    structures[type],
    wantsPem,
    random === null ? null : cipher,
    random === null ? null : bytesOf(password),
    random,
  );
  if (written === null) {
    throw new Error(`Failed to encode ${data.isPrivate ? "private" : "public"} key`);
  }
  if (Array.isArray(written)) throw writeRefused(written[0], type);
  return wantsPem ? written : toBuffer(written);
}

// each part of openssl has its own number for it
function writeRefused(reason, type) {
  if (reason === "missing OID") {
    return structures[type] === "sec1"
      ? opensslError("EC", 0xa7, reason)
      : opensslError("PROV", 0xd1, reason);
  }
  if (reason !== "unsupported cipher") return opensslError("ASN1", 0x6c, reason);
  if (structures[type] === "pkcs8") return opensslError("EVP", 0x6b, reason);
  return opensslError("PEM", 0x71, reason);
}

const incompatible = () => nodeError("ERR_CRYPTO_INCOMPATIBLE_KEY_OPTIONS");

// what generateKeyPair gives for one half of a pair: a key object's handle, or
// the key in the format that was asked for. A `format` of undefined is the first
function encodeKey(data, format, type, cipher, password) {
  if (format === undefined) return handleOf(data);
  if (format === kKeyFormatJWK) return jwkOf(data, {}, false);
  if (isRaw(format)) {
    if (format === kKeyFormatRawSeed) return seedOf(data);
    if (data.kind === "ec" && !data.isPrivate) return pointOf(data, type);
    return rawOf(data, data.isPrivate);
  }
  return writeKey(data, format, type, cipher, password);
}

function pointOf(data, form) {
  const point = native.keyPoint(data.bytes, data.isPrivate, form);
  if (point === null) {
    throw nodeError("ERR_CRYPTO_OPERATION_FAILED", "Failed to export EC public key");
  }
  return toBuffer(point);
}

function rawOf(data, isPrivate) {
  if (isPrivate && seededKinds.includes(data.kind)) throw incompatible();
  const raw = native.rawHalf(data.bytes, data.isPrivate, isPrivate);
  if (raw === null) throw incompatible();
  return toBuffer(raw);
}

function seedOf(data) {
  if (!seededKinds.includes(data.kind)) throw incompatible();
  const seed = native.rawHalf(data.bytes, data.isPrivate, true);
  if (seed === null) throw nodeError("ERR_CRYPTO_OPERATION_FAILED", "Failed to get raw seed");
  return toBuffer(seed);
}

class KeyObjectHandle {
  #data;

  get data() {
    return this.#data;
  }

  // gives the kind of key that it turned out to be if a jwk was read
  init(type, holder, format, kind, password, curve) {
    if (type === kKeyTypeSecret) {
      if (format === kKeyFormatJWK) {
        if (typeof holder.k !== "string") {
          throw nodeError("ERR_CRYPTO_INVALID_JWK", "Invalid JWK secret key format");
        }
        this.#data = new KeyData(type, undefined, new Uint8Array(fromBase64url(holder.k)));
        return undefined;
      }
      this.#data = new KeyData(type, undefined, bytesOf(holder));
      return undefined;
    }
    const read = type === kKeyTypePublic ? anyKeyOf : privateKeyOf;
    const data = read(holder, format, kind, password, curve);
    if (type === kKeyTypePrivate && !data.isPrivate) {
      throw nodeError("ERR_CRYPTO_INVALID_JWK", "JWK does not contain private key material");
    }
    this.#data = type === kKeyTypePublic ? data.shown : data;
    return format === kKeyFormatJWK ? type : undefined;
  }

  static of(data) {
    const handle = new KeyObjectHandle();
    handle.#data = data;
    return handle;
  }

  getKeyType() {
    return this.#data.type;
  }

  getSymmetricKeySize() {
    return this.#data.bytes.length;
  }

  getAsymmetricKeyType() {
    // node has no name for these
    return this.#data.kind === "sm2" ? undefined : this.#data.kind;
  }

  checkEcKeyData() {
    return native.isSoundKey(this.#data.bytes, this.#data.isPrivate);
  }

  export(format, type, cipher, password) {
    if (this.#data.type === kKeyTypeSecret) return toBuffer(this.#data.bytes);
    return writeKey(this.#data, format, type, cipher, password);
  }

  exportJwk(target, takesPss) {
    return jwkOf(this.#data, target, takesPss);
  }

  rawPublicKey() {
    return rawOf(this.#data, false);
  }

  rawPrivateKey() {
    if (this.#data.kind === "ec") throw incompatible();
    return rawOf(this.#data, true);
  }

  rawSeed() {
    return seedOf(this.#data);
  }

  exportECPublicRaw(form) {
    if (this.#data.kind !== "ec") throw incompatible();
    return pointOf(this.#data, form);
  }

  exportECPrivateRaw() {
    if (this.#data.kind !== "ec") throw incompatible();
    return rawOf(this.#data, true);
  }

  exportECPrivatePkcs8() {
    return writeKey(this.#data, kKeyFormatDER, structures.indexOf("pkcs8"));
  }

  keyDetail(target) {
    const data = this.#data;
    if (data.type === kKeyTypeSecret) {
      target.length = data.bytes.length * 8;
      return target;
    }
    if (edwardsKinds.includes(data.kind) || quantumKinds.includes(data.kind)) {
      throw nodeError("ERR_CRYPTO_INVALID_KEYTYPE");
    }
    const detail = native.keyDetail(data.bytes, data.isPrivate);
    if (data.kind.startsWith("rsa")) {
      [target.modulusLength, target.publicExponent] = detail;
      if (detail.length > 2) {
        [, , target.hashAlgorithm, target.mgf1HashAlgorithm, target.saltLength] = detail;
      }
    } else if (data.kind === "dsa") {
      [target.modulusLength, target.divisorLength] = detail;
    } else if (data.kind === "ec" && detail[0] !== "") {
      [target.namedCurve] = detail;
    }
    return target;
  }

  equals(other) {
    const one = this.#data;
    const two = other.#data;
    if (one.type === kKeyTypeSecret) return isSame(one.bytes, two.bytes);
    return native.sameKey(one.bytes, one.isPrivate, two.bytes, two.isPrivate);
  }
}

const handleOf = KeyObjectHandle.of;

// a secret key comes as its handle or as bytes
function secretOf(key) {
  return key instanceof KeyObjectHandle ? key.data.bytes : bytesOf(key);
}

// the c++ side of KeyObject, which only its handle can make
class NativeKeyObject {
  #handle;

  constructor(handle) {
    this.#handle = handle;
  }

  static is(value) {
    return typeof value === "object" && value !== null && #handle in value;
  }

  static slots(key) {
    if (!NativeKeyObject.is(key)) {
      throw nodeError("ERR_INVALID_THIS", 'Value of "this" must be of type KeyObject');
    }
    return [key.#handle.data.type, key.#handle];
  }
}

class NativeCryptoKey {
  #slots;

  constructor(handle, algorithm, usages, extractable, second, seed) {
    this.#slots = [handle.data.type, extractable === true, algorithm, usages, handle, second, seed];
  }

  static is(value) {
    return typeof value === "object" && value !== null && #slots in value;
  }

  static slots(key) {
    if (!NativeCryptoKey.is(key)) {
      throw nodeError("ERR_INVALID_THIS", 'Value of "this" must be of type CryptoKey');
    }
    return [...key.#slots];
  }
}

// the classes that node makes out of those two. The ones for KeyObject are by
// the type of key
let keyObjects;
let InternalCryptoKey;

internal.transferable.copiers.push(
  {
    is: NativeKeyObject.is,
    copy(key) {
      const [type, handle] = NativeKeyObject.slots(key);
      return new keyObjects[type](handle);
    },
  },
  {
    is: NativeCryptoKey.is,
    copy(key) {
      const [, extractable, algorithm, usages, handle, ...rest] = NativeCryptoKey.slots(key);
      return new InternalCryptoKey(handle, algorithm, usages, extractable, ...rest);
    },
  },
);

function cryptoKeyOf(data, algorithm, usages, extractable) {
  return new InternalCryptoKey(handleOf(data), algorithm, usages, extractable);
}

// ---- signatures ----

const kSigEncDER = 0;
const kSigEncP1363 = 1;
const kSignJobModeSign = 0;
const kSignJobModeVerify = 1;

const oneShotKinds = ["ed25519", "ed448", ...quantumDsa, ...slhDsa];

// what comes in the way when a context string goes with a signature
function checkContext(context) {
  if (context === undefined) return;
  if (viewOf(context).length > 255) {
    throw nodeError("ERR_OUT_OF_RANGE", "context string must be at most 255 bytes");
  }
}

// only a whole message is signed along with who signs it
function sm2Scheme(data, digest, message, context, isOneShot) {
  const prefix = isOneShot
    ? new Uint8Array(native.sm2Identity(data.bytes, data.isPrivate))
    : new Uint8Array(0);
  const hashed = new Uint8Array(native.hash(digest, concatBytes([prefix, message])));
  return { size: 0, args: [digest, 100, null, context, hashed] };
}

const noContext = new Uint8Array(0);

// what the natives need to sign or verify, from a key and node's options
function schemeOf(data, digest, padding, salt, message, context = noContext, isOneShot = false) {
  if (data.kind === "sm2") return sm2Scheme(data, digest ?? "sm3", message, context, isOneShot);
  const [usual, size] = native.signingFacts(data.bytes, data.isPrivate);
  const name = digest ?? usual;
  const isPlain = oneShotKinds.includes(data.kind);
  const hashed = isPlain || name === "" ? message : new Uint8Array(native.hash(name, message));
  return { size, args: [name, padding ?? 0, salt ?? null, context, hashed] };
}

function signedWith(made, size, encoding) {
  if (typeof made === "string") throw failedFor(made);
  if (encoding !== kSigEncP1363 || size === 0) return made;
  return native.convertSignature(size, made, true) ?? made;
}

function checkEncoding(encoding) {
  if (encoding !== kSigEncDER && encoding !== kSigEncP1363) {
    throw nodeError("ERR_OUT_OF_RANGE", "invalid signature encoding");
  }
}

// a message in pieces has its salt looked at before its digest
function checkSalt(data, salt) {
  if (data.kind !== "rsa-pss" || !(salt >= 0)) return;
  const { saltLength } = handleOf(data).keyDetail({});
  if (salt < saltLength) throw failedFor("pss saltlen too small");
}

class SignBase {
  #digest;
  #chunks;

  init(digest) {
    checkFips();
    if (!isDigest(digest)) throw noDigest(digest, nodeError("ERR_CRYPTO_INVALID_DIGEST"));
    this.#digest = digest;
    this.#chunks = [];
  }

  update(data, encoding) {
    if (this.#chunks === undefined) throw nodeError("ERR_CRYPTO_INVALID_STATE", "Not initialised");
    this.#chunks.push(bytesOf(data, encoding));
  }

  // the digest and the whole message, which only come once
  finish() {
    if (this.#chunks === undefined) throw nodeError("ERR_CRYPTO_INVALID_STATE", "Not initialised");
    const message = joined(this.#chunks);
    this.#chunks = undefined;
    return [this.#digest, message];
  }
}

class Sign extends SignBase {
  sign(holder, format, type, password, curve, padding, salt, encoding) {
    const data = privateKeyOf(holder, format, type, password, curve);
    if (oneShotKinds.includes(data.kind)) throw nodeError("ERR_CRYPTO_UNSUPPORTED_OPERATION");
    checkEncoding(encoding);
    const [digest, message] = this.finish();
    checkSalt(data, salt);
    const { size, args } = schemeOf(data, digest, padding, salt, message);
    return toBuffer(signedWith(native.sign(data.bytes, ...args), size, encoding));
  }
}

class Verify extends SignBase {
  verify(holder, format, type, password, curve, signature, padding, salt, encoding) {
    const data = anyKeyOf(holder, format, type, password, curve).shown;
    if (oneShotKinds.includes(data.kind)) throw nodeError("ERR_CRYPTO_UNSUPPORTED_OPERATION");
    checkEncoding(encoding);
    const [digest, message] = this.finish();
    const { size, args } = schemeOf(data, digest, padding, salt, message);
    signature = bytesOf(signature);
    if (encoding === kSigEncP1363 && size !== 0) {
      signature = native.convertSignature(size, signature, false);
      if (signature === null) throw nodeError("ERR_CRYPTO_OPERATION_FAILED", "Malformed signature");
    }
    const verified = native.verify(data.bytes, ...args, signature);
    if (verified === "operation not supported for this keytype") throw failedFor(verified);
    return verified === true;
  }
}

class SignJob extends Job {
  constructor(
    mode,
    purpose,
    holder,
    format,
    type,
    password,
    curve,
    message,
    digest,
    salt,
    padding,
    encoding,
    context,
    signature,
  ) {
    super();
    const signs = purpose === kSignJobModeSign;
    const keyOf = signs ? privateKeyOf : anyKeyOf;
    const data = keyOf(holder, format, type, password, curve);
    message = bytesOf(message);
    if (typeof digest === "string" && !isDigest(digest)) {
      throw nodeError("ERR_CRYPTO_INVALID_DIGEST", `Invalid digest: ${digest}`);
    }
    if (typeof encoding === "number") checkEncoding(encoding);
    checkContext(context);
    context = context === undefined ? noContext : bytesOf(context);
    signature = signs ? undefined : bytesOf(signature);
    const prepared = () => schemeOf(signs ? data : data.shown, digest, padding, salt, message, context, true);
    if (signs) {
      let size;
      this.prepareSlow(
        mode,
        (isLater) => {
          const scheme = prepared();
          size = scheme.size;
          const args = [data.bytes, ...scheme.args];
          return isLater ? native.signLater(...args) : native.sign(...args);
        },
        (made) => signedWith(made, size, encoding),
      );
      return;
    }
    this.prepare(mode, () => {
      const { size, args } = prepared();
      let written = signature;
      if (encoding === kSigEncP1363 && size !== 0) {
        written = native.convertSignature(size, signature, false);
        if (written === null) return false;
      }
      const verified = native.verify(data.shown.bytes, ...args, written);
      if (typeof verified === "string") throw failedFor(verified);
      return verified;
    });
  }
}

// ---- ciphers ----

const noTagLength = -1;
const unauthenticated = "Unsupported state or unable to authenticate data";

function cipherInfo(name) {
  const found = native.cipherInfo(name);
  if (found === null) return null;
  const [mode, label, number, keySize, blockSize, ivSize, whole] = found;
  const hasTag =
    label.endsWith("poly1305") || ["gcm", "ccm", "ocb", "siv", "gcm-siv"].includes(mode);
  return { mode, label, number, keySize, blockSize, ivSize, whole, hasTag };
}

function canHaveIv(info, size) {
  switch (info.mode) {
    case "ccm":
      return size >= 7 && size <= 13;
    case "gcm":
      return size <= 128;
    case "ocb":
      return size > 0 && size < 16;
    default:
      return size === info.ivSize;
  }
}

function canHaveTag({ mode }, size) {
  switch (mode) {
    case "siv":
    case "gcm-siv":
      return size === 16;
    case "gcm":
      return size === 4 || size === 8 || (size >= 12 && size <= 16);
    case "ccm":
      return size >= 4 && size <= 16 && size % 2 === 0;
    case "ocb":
      return size <= 16;
    default:
      return size > 0 && size <= 16;
  }
}

class CipherBase {
  #info;
  #encrypts;
  #name;
  #key;
  #iv;
  // undefined once the last bytes are out
  #state;
  #variant = "";
  #aad = [];
  #tagSize = noTagLength;
  #tag;
  #largest = Infinity;
  #started = false;
  #failed = false;

  constructor(encrypts, name, key, iv, tagLength, ctsMode, xtsStandard) {
    const info = cipherInfo(name);
    if (info === null) throw nodeError("ERR_CRYPTO_UNKNOWN_CIPHER");
    checkFips();
    key = secretOf(key);
    iv = iv === null ? new Uint8Array(0) : bytesOf(iv);
    const given = iv.length;
    if (given === 0 ? info.ivSize !== 0 : !info.hasTag && given !== info.ivSize) {
      throw nodeError("ERR_CRYPTO_INVALID_IV");
    }
    if (ctsMode !== undefined && !info.label.endsWith("-cts")) {
      throw nodeError("ERR_CRYPTO_UNSUPPORTED_OPERATION", `${name} does not support the ctsMode option`);
    }
    if (xtsStandard !== undefined && info.label !== "sm4-xts") {
      throw nodeError("ERR_CRYPTO_UNSUPPORTED_OPERATION", `${name} does not support the xtsStandard option`);
    }
    if (info.hasTag) {
      if (!canHaveIv(info, given)) throw nodeError("ERR_CRYPTO_INVALID_IV");
      if (info.mode === "ccm") {
        this.#largest = given === 13 ? 65535 : given === 12 ? 16777215 : 2 ** 31 - 1;
      }
      if (tagLength === noTagLength) {
        if (info.mode === "ccm" || info.mode === "ocb") {
          throw nodeError("ERR_CRYPTO_INVALID_AUTH_TAG", `authTagLength required for ${name}`);
        }
        tagLength = 16;
      } else if (!canHaveTag(info, tagLength)) {
        throw nodeError("ERR_CRYPTO_INVALID_AUTH_TAG", `Invalid authentication tag length: ${tagLength}`);
      }
      this.#tagSize = tagLength;
    }
    if (key.length !== info.keySize) throw nodeError("ERR_CRYPTO_INVALID_KEYLEN");
    const half = key.length / 2;
    if (info.mode === "xts" && isSame(part(key, 0, half), part(key, half))) {
      if (encrypts) throw failedCipher("xts duplicated keys", 0x95);
    }
    this.#info = info;
    this.#encrypts = encrypts;
    this.#name = name;
    this.#key = key;
    this.#iv = iv;
    this.#variant = ctsMode ?? xtsStandard ?? "";
    this.#state = info.whole ? null : native.cipherStart(name, key, iv, encrypts, tagLength);
  }

  // ccm wants to know the length of the message first
  setAAD(aad, length) {
    const { mode, hasTag, whole } = this.#info;
    if (this.#state === undefined || !hasTag) return false;
    if (mode === "ccm") {
      if (length < 0) {
        throw nodeError("ERR_MISSING_ARGS", "options.plaintextLength required for CCM mode with AAD");
      }
      if (length > this.#largest) throw nodeError("ERR_CRYPTO_INVALID_MESSAGELEN");
    }
    if (whole) {
      if (this.#started || (mode === "siv" && this.#aad.length >= 126)) return false;
      this.#aad.push(bytesOf(aad));
      return true;
    }
    const state = native.cipherAad(this.#state, aad);
    if (state === null) return false;
    this.#state = state;
    return true;
  }

  setAuthTag(tag) {
    const { mode, hasTag } = this.#info;
    if (this.#state === undefined || !hasTag || this.#encrypts || this.#tag !== undefined) return false;
    if (this.#started && mode.endsWith("siv")) return false;
    const { length } = viewOf(tag);
    if (length !== this.#tagSize) {
      throw nodeError("ERR_CRYPTO_INVALID_AUTH_TAG", `Invalid authentication tag length: ${length}`);
    }
    this.#tag = bytesOf(tag);
    return true;
  }

  getAuthTag() {
    if (this.#state !== undefined || !this.#encrypts || this.#tag === undefined) return undefined;
    return toBuffer(this.#tag);
  }

  setAutoPadding(pads) {
    if (this.#state === undefined) return false;
    if (this.#state !== null) this.#state = native.cipherPadding(this.#state, pads);
    return true;
  }

  update(data, encoding) {
    // openssl counts in 32 bits, and adds up to a block
    if (isBytes(data) && viewOf(data).length + 16 >= 2 ** 31) throw notNow();
    data = bytesOf(data, encoding);
    if (data.length > this.#largest) throw nodeError("ERR_CRYPTO_INVALID_MESSAGELEN");
    if (this.#state === undefined || this.#tagSize === 0) throw notNow();
    if (this.#info.whole) return this.#updateWhole(data);
    const [state, out] = native.cipherUpdate(this.#state, data);
    this.#state = state;
    return toBuffer(out);
  }

  #updateWhole(data) {
    if (this.#started) throw notNow();
    const { mode, hasTag, label } = this.#info;
    if (this.#encrypts ? mode === "ccm" && data.length === 0 : mode === "ccm" && data.length === 0 && this.#tag === undefined) {
      return emptyBuffer(0);
    }
    const made = this.#whole(data);
    if (made === null) {
      if (!hasTag) throw notNow();
      // it only comes out at the end that the tag was wrong
      this.#started = true;
      this.#failed = true;
      return emptyBuffer(0);
    }
    this.#started = true;
    if (this.#encrypts && hasTag) this.#tag = new Uint8Array(made[1]);
    return toBuffer(made[0]);
  }

  #whole(data) {
    if (this.#info.hasTag && !this.#encrypts && this.#tag === undefined) return null;
    return native.cipherWhole(
      this.#name,
      this.#key,
      this.#iv,
      this.#encrypts,
      data,
      this.#tag ?? new Uint8Array(0),
      Math.max(this.#tagSize, 0),
      this.#variant,
      this.#info.label.includes("3des") && this.#encrypts ? native.random(8) : new Uint8Array(0),
      ...this.#aad,
    );
  }

  final() {
    if (this.#state === undefined) throw nodeError("ERR_CRYPTO_INVALID_STATE");
    const { hasTag, whole, mode } = this.#info;
    const state = this.#state;
    this.#state = undefined;
    const fail = () => new Error(hasTag ? unauthenticated : "Unsupported state");
    if (whole) {
      if (!this.#started && mode === "ccm" && this.#encrypts) {
        this.#tag = new Uint8Array(this.#whole(new Uint8Array(0))[1]);
      } else if (!this.#started || this.#failed) {
        throw fail();
      }
      return emptyBuffer(0);
    }
    const ended = native.cipherFinish(state);
    if (ended === "bad decrypt") throw failedCipher(ended, 0x64);
    if (ended === "wrong final block length") throw failedCipher(ended, 0x6b);
    const [rest, tag] = ended;
    if (!hasTag) return toBuffer(rest);
    const own = new Uint8Array(tag, 0, this.#tagSize);
    if (this.#encrypts) this.#tag = own;
    else if (this.#tag === undefined || !isSame(own, this.#tag)) throw fail();
    return toBuffer(rest);
  }
}

// everything in one go. Gives the message and the tag, or null if the message
// can't be one
function runCipher(name, key, iv, encrypts, data, tagSize, tag, aad) {
  const size = tagSize === 0 ? noTagLength : tagSize;
  const isWhole = cipherInfo(name).whole;
  const empty = new Uint8Array(0);
  if (isWhole) {
    const more = aad === undefined ? [] : [aad];
    return native.cipherWhole(name, key, iv, encrypts, data, tag ?? empty, tagSize, "", empty, ...more);
  }
  let state = native.cipherStart(name, key, iv, encrypts, size);
  if (state !== null && aad !== undefined) state = native.cipherAad(state, aad);
  if (state === null) return null;
  const [next, out] = native.cipherUpdate(state, data);
  const ended = native.cipherFinish(next);
  if (typeof ended === "string") return null;
  const [rest, made] = ended;
  if (tag !== undefined && !isSame(new Uint8Array(made, 0, tagSize), tag)) return null;
  return [joined([new Uint8Array(out), new Uint8Array(rest)]).buffer, made];
}

const notNow = () => new Error("Trying to add data in unsupported state");

function getCipherInfo(name, keyLength, ivLength) {
  const info = cipherInfo(name);
  if (info === null) return undefined;
  if (keyLength !== undefined && keyLength !== info.keySize) return undefined;
  if (ivLength !== undefined) {
    if (info.mode === "gcm") {
      // any length will do
    } else if (!canHaveIv(info, ivLength)) return undefined;
  }
  const iv = ivLength ?? info.ivSize;
  const about = { __proto__: null, mode: info.mode, name: info.label };
  if (info.number !== 0) about.nid = info.number;
  about.keyLength = info.keySize;
  if (info.mode !== "stream") about.blockSize = info.blockSize;
  if (iv !== 0) about.ivLength = iv;
  return about;
}

// ---- the binding ----

function notHere(what) {
  const { codes } = internal.load("internal/errors");
  return new codes.ERR_METHOD_NOT_IMPLEMENTED(what);
}

const binding = {
  Hash,
  Hmac,
  oneShotDigest,
  RandomBytesJob,
  kCryptoJobAsync,
  kCryptoJobSync,
  kCryptoJobWebCrypto,
  randomFillSync: fill,
  secureBuffer: (size) => new Uint8Array(size),
  timingSafeEqual(a, b) {
    [a, b].forEach((data, at) => {
      if (isBytes(data)) return;
      const expected = "an instance of ArrayBuffer, Buffer, TypedArray, or DataView";
      throw nodeError("ERR_INVALID_ARG_TYPE", `The "buf${at + 1}" argument must be ${expected}.`);
    });
    const [one, other] = [viewOf(a), viewOf(b)];
    if (one.length === other.length) return isSame(one, other);
    throw nodeError("ERR_CRYPTO_TIMING_SAFE_EQUAL_LENGTH");
  },

  KeyObjectHandle,
  createNativeKeyObjectClass(define) {
    const classes = define(NativeKeyObject);
    keyObjects = classes.slice(1, 4);
    return classes;
  },
  getKeyObjectSlots: NativeKeyObject.slots,
  isKeyObject: NativeKeyObject.is,
  createCryptoKeyClass(define) {
    const classes = define(NativeCryptoKey);
    [, InternalCryptoKey] = classes;
    return classes;
  },
  getCryptoKeySlots: NativeCryptoKey.slots,
  isCryptoKey: NativeCryptoKey.is,
  kKeyTypeSecret,
  kKeyTypePublic,
  kKeyTypePrivate,
  kKeyFormatDER,
  kKeyFormatPEM,
  kKeyFormatJWK,
  kKeyFormatRawPublic,
  kKeyFormatRawPrivate,
  kKeyFormatRawSeed,
  kKeyFormatStore,
  kKeyEncodingPKCS1: 0,
  kKeyEncodingPKCS8: 1,
  kKeyEncodingSPKI: 2,
  kKeyEncodingSEC1: 3,

  Sign,
  Verify,
  SignJob,
  kSigEncDER,
  kSigEncP1363,
  kSignJobModeSign,
  kSignJobModeVerify,
  RSA_PKCS1_PSS_PADDING: 6,

  parsePKCS12() {
    const { codes } = internal.load("internal/errors");
    throw new codes.ERR_FEATURE_UNAVAILABLE_ON_PLATFORM("crypto.parsePKCS12");
  },
  getHashes: () => (fips.isOn === 1 ? [] : native.hashes()),
  getCachedAliases: () => ({}),
  getCachedMacAliases: () => ({}),
  CipherBase,
  getCipherInfo,
  getCiphers: () => (fips.isOn === 1 ? [] : native.ciphers()),
  getCurves: () => (fips.isOn === 1 ? [] : native.curves()),
  secureHeapUsed: () => undefined,
  getOpenSSLSecLevelCrypto: () => 2,
  testFipsCrypto: () => 0,
  getFipsCrypto: () => fips.isOn,
  getFipsCryptoGeneration: () => fips.generation,
  setFipsCrypto(value) {
    const isOn = value ? 1 : 0;
    if (isOn !== fips.isOn) fips.generation += 1n;
    fips.isOn = isOn;
  },
  isKeyAlgorithmAvailable: () => true,
};

internal.addBinding("crypto", () => binding);

module.exports = {
  binding,
  opensslError,
  opensslText,
  nodeError,
  bytesOf,
  viewOf,
  part,
  Job,
  KeyData,
  anyKeyOf,
  privateKeyOf,
  secretOf,
  encodeKey,
  quantumKinds,
  quantumKem,
  handleOf,
  cryptoKeyOf,
  isDigest,
  isXof: (name) => typeof name === "string" && native.isXof(name),
  digestSize,
  noDigest,
  isKeyCipher: (name) => native.isKeyCipher(name),
  isSame,
  curveName: (name) => native.curveName(name),
  pointAs: (curve, point, form) => native.convertPoint(curve, point, form),
  random,
  runCipher,
};
