"use strict";

// the rest of what node has in c++ for its crypto: making keys and primes,
// agreeing on secrets, encrypting with rsa, and keys out of passwords

const { Buffer } = require("node:buffer");
// the script can change these
const { from: toBuffer, alloc: emptyBuffer, compare: compareBytes, concat: concatBytes } = Buffer;
const {
  binding,
  bytesOf,
  viewOf,
  part,
  nodeError,
  opensslError,
  opensslText,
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
  isXof,
  digestSize,
  noDigest,
  isKeyCipher,
  isSame,
  curveName,
  pointAs,
  random,
  runCipher,
} = require("spark:crypto_binding");

const { kCryptoJobWebCrypto, kKeyTypePrivate } = binding;

const isText = (value) => typeof value === "string";
const buffer = (bytes) => toBuffer(bytes);

// a whole number that fits in 32 bits, as bytes
function smallNumber(number) {
  const bytes = new Uint8Array(4);
  new DataView(bytes.buffer).setUint32(0, number);
  return bytes;
}

// how many bits a number has that comes as bytes
function bitSize(bytes) {
  const first = bytes.findIndex((byte) => byte !== 0);
  if (first < 0) return 0;
  return (bytes.length - first) * 8 - Math.clz32(bytes[first]) + 24;
}

// less than 0 if the first number is smaller
function compareNumbers(one, other) {
  const size = Math.max(one.length, other.length);
  const padded = (bytes) => concatBytes([new Uint8Array(size - bytes.length), bytes]);
  return compareBytes(padded(one), padded(other));
}

// ---- new keys ----

const reasons = {
  __proto__: null,
  "key size too small": ["PROV", 0xab],
  "pub exponent out of range": ["RSA", 0xb2],
  "provider keymgmt failure": ["EVP", 0xe9],
  "bad ffc parameters": ["DSA", 0x72],
  "modulus too small": ["DH", 0x7e],
  "bad generator": ["DH", 0x65],
  "missing OID": ["PROV", 0xd1],
  "failed during derivation": ["PROV", 0xa4],
  "operation not supported for this keytype": ["EVP", 0x96],
  "mismatching domain parameters": ["PROV", 0xcb],
  "bits too small": ["BN", 0x76],
};

function errorFor(reason, otherwise) {
  if (!(reason in reasons)) return otherwise();
  const [library, number] = reasons[reason];
  const stack =
    reason === "bad generator"
      ? ["error:02880003:Diffie-Hellman routines::BN lib"]
      : undefined;
  return opensslError(library, number, reason, stack);
}

// gives the bytes that a native made, or throws openssl's reason
function made(answer, otherwise) {
  if (isText(answer)) throw errorFor(answer, otherwise);
  return answer;
}

const notMade = () => new Error("Key generation job failed");

const keyOf = (kind, der) => new KeyData(kKeyTypePrivate, kind, new Uint8Array(made(der, notMade)));

// makes a key out of a recipe, which is what the native takes. What comes after
// it says how to give both halves back
class KeyPairJob extends Job {
  plan(mode, kind, recipe, rest, checked = () => undefined) {
    let give;
    if (mode === kCryptoJobWebCrypto) {
      const [algorithm, publicUsages, privateUsages, extractable] = rest;
      give = (data) => ({
        publicKey: cryptoKeyOf(data.shown, algorithm, publicUsages, true),
        privateKey: cryptoKeyOf(data, algorithm, privateUsages, extractable),
      });
    } else {
      const [publicFormat, publicType, privateFormat, privateType, cipher, password] = rest;
      if (isText(cipher) && !isKeyCipher(cipher)) throw nodeError("ERR_CRYPTO_UNKNOWN_CIPHER");
      give = (data) => [
        encodeKey(data.shown, publicFormat, publicType),
        encodeKey(data, privateFormat, privateType, cipher, password),
      ];
    }
    this.prepareSlow(
      mode,
      (isLater) => {
        checked();
        return isLater ? native.makeKeyLater(...recipe) : native.makeKey(...recipe);
      },
      (der) => give(keyOf(kind, der)),
    );
  }
}

const kKeyVariantRSA_SSA_PKCS1_v1_5 = 0;
const kKeyVariantRSA_PSS = 1;
const kKeyVariantRSA_OAEP = 2;

class RsaKeyPairGenJob extends KeyPairJob {
  constructor(mode, variant, bits, exponent, ...rest) {
    super();
    if (variant !== kKeyVariantRSA_PSS) {
      this.plan(mode, "rsa", ["rsa", bits, exponent], rest, () => checkExponent(bits, exponent));
      return;
    }
    let [hash, mgfHash, salt] = rest;
    if (hash !== undefined && !isDigest(hash)) {
      throw nodeError("ERR_CRYPTO_INVALID_DIGEST", `Invalid digest: ${hash}`);
    }
    if (mgfHash !== undefined && !isDigest(mgfHash)) {
      throw nodeError("ERR_CRYPTO_INVALID_DIGEST", `Invalid MGF1 digest: ${mgfHash}`);
    }
    if (salt < 0) throw nodeError("ERR_OUT_OF_RANGE", "salt length is out of range");
    const limits = [];
    if (hash !== undefined || mgfHash !== undefined || salt !== undefined) {
      salt ??= hash === undefined ? 20 : digestSize(hash);
      limits.push(hash ?? "sha1", mgfHash ?? hash ?? "sha1", salt);
    }
    this.plan(mode, "rsa-pss", ["rsa-pss", bits, exponent, ...limits], rest.slice(3), () => {
      // openssl has to have a number for it
      if ([hash, mgfHash].some((name) => name !== undefined && !native.hasNumber(name))) {
        throw notMade();
      }
      if ([hash, mgfHash].some((name) => isXof(name))) {
        throw new Error("Failed to encode public key");
      }
      checkExponent(bits, exponent);
    });
  }
}

function checkExponent(bits, exponent) {
  if (bits >= 512 && exponent === 0) throw notMade();
}

class DsaKeyPairGenJob extends KeyPairJob {
  constructor(mode, bits, divisor, ...rest) {
    super();
    this.plan(mode, "dsa", divisor <= 0 ? ["dsa", bits] : ["dsa", bits, divisor], rest);
  }
}

const OPENSSL_EC_EXPLICIT_CURVE = 0;
const OPENSSL_EC_NAMED_CURVE = 1;

const edwardsCurves = { __proto__: null, Ed25519: "ed25519", Ed448: "ed448", X25519: "x25519", X448: "x448" };

class EcKeyPairGenJob extends KeyPairJob {
  constructor(mode, curve, encoding, ...rest) {
    super();
    const edwards = edwardsCurves[curve];
    if (edwards !== undefined) {
      this.plan(mode, edwards, [edwards], rest);
      return;
    }
    if (curveName(curve) === null) throw nodeError("ERR_CRYPTO_INVALID_CURVE");
    encoding ??= OPENSSL_EC_NAMED_CURVE;
    if (encoding !== OPENSSL_EC_NAMED_CURVE && encoding !== OPENSSL_EC_EXPLICIT_CURVE) {
      throw nodeError("ERR_OUT_OF_RANGE", "Invalid param_encoding specified");
    }
    this.plan(mode, "ec", ["ec", curve, encoding === OPENSSL_EC_EXPLICIT_CURVE], rest);
  }
}

class DhKeyPairGenJob extends KeyPairJob {
  constructor(mode, prime, ...rest) {
    super();
    if (isText(prime)) {
      this.plan(mode, "dh", ["dh", groupPrime(prime), smallNumber(2)], rest);
      return;
    }
    const generator = smallNumber(rest.shift());
    if (typeof prime === "number") {
      if (prime < 0) throw nodeError("ERR_OUT_OF_RANGE", "Invalid prime size");
      this.plan(mode, "dh", ["dh", prime, generator], rest);
      return;
    }
    this.plan(mode, "dh", ["dh", bytesOf(prime), generator], rest);
  }
}

const namedKinds = ["ed25519", "ed448", "x25519", "x448", ...quantumKinds];

class NamedKeyPairGenJob extends KeyPairJob {
  constructor(mode, name, ...rest) {
    super();
    const kind = mode === kCryptoJobWebCrypto ? name.toLowerCase() : name;
    if (!namedKinds.includes(kind)) {
      throw nodeError(
        "ERR_INVALID_ARG_VALUE",
        `The argument 'type' must be a supported key type. Received '${name}'`,
      );
    }
    this.plan(mode, kind, [kind], rest);
  }
}

class SecretKeyGenJob extends Job {
  constructor(mode, bits, algorithm, usages, extractable) {
    super();
    const forWeb = mode === kCryptoJobWebCrypto;
    const size = forWeb ? Math.ceil(bits / 8) : Math.floor(bits / 8);
    const give = (bytes) => {
      bytes = new Uint8Array(bytes);
      if (forWeb && bits % 8 !== 0) bytes[size - 1] &= 0xff << (8 - (bits % 8));
      const data = new KeyData(binding.kKeyTypeSecret, undefined, bytes);
      return forWeb ? cryptoKeyOf(data, algorithm, usages, extractable) : handleOf(data);
    };
    this.prepareSlow(mode, (isLater) => random(size, isLater), give);
  }
}

// ---- primes ----

class RandomPrimeJob extends Job {
  constructor(mode, bits, safe, add, rem) {
    super();
    add = add === undefined ? null : bytesOf(add);
    rem = rem === undefined ? null : bytesOf(rem);
    if (add !== null) {
      if (bitSize(add) > bits) throw nodeError("ERR_OUT_OF_RANGE", "invalid options.add");
      if (rem !== null && compareNumbers(add, rem) <= 0) {
        throw nodeError("ERR_OUT_OF_RANGE", "invalid options.rem");
      }
    }
    const notDerived = () => nodeError("ERR_CRYPTO_OPERATION_FAILED", "Deriving bits failed");
    const args = [bits, safe, add, rem];
    this.prepareSlow(
      mode,
      (isLater) => (isLater ? native.makePrimeLater(...args) : native.makePrime(...args)),
      (prime) => made(prime, notDerived),
    );
  }
}

class CheckPrimeJob extends Job {
  constructor(mode, candidate, checks) {
    super();
    candidate = bytesOf(candidate);
    // as much as openssl lets a number have
    if (candidate.length > 2 ** 26 - 8) throw opensslError("BN", 0x72, "bignum too long");
    const rounds = Math.max(checks, bitSize(candidate) > 2048 ? 128 : 64);
    this.prepare(mode, () => native.isPrime(candidate, rounds));
  }
}

// ---- Diffie-Hellman ----

function groupPrime(name) {
  const prime = native.dhPrime(name.toLowerCase());
  if (prime === null) throw nodeError("ERR_CRYPTO_UNKNOWN_DH_GROUP");
  return new Uint8Array(prime);
}

// what both classes do once they have a prime and a generator
class DhExchange {
  #prime;
  #generator;
  #public;
  #private;

  constructor(prime, generator) {
    this.#prime = prime;
    this.#generator = generator;
    const check = () => native.dhCheck(this.#prime, this.#generator);
    Object.defineProperty(this, "verifyError", { get: check, enumerable: true });
  }

  getPrime() {
    return trimmed(this.#prime);
  }

  getGenerator() {
    return trimmed(this.#generator);
  }

  generateKeys() {
    if (this.#private !== undefined) {
      const shown = native.dhPublic(this.#prime, this.#generator, this.#private);
      if (shown === null) throw nodeError("ERR_CRYPTO_OPERATION_FAILED", "Key generation failed");
      this.#public = new Uint8Array(shown);
      return buffer(this.#public);
    }
    const der = native.makeKey("dh", this.#prime, this.#generator);
    if (isText(der)) throw nodeError("ERR_CRYPTO_OPERATION_FAILED", "Key generation failed");
    const [hidden, shown] = native.dhNumbers(new Uint8Array(der));
    this.#private = new Uint8Array(hidden);
    this.#public = new Uint8Array(shown);
    return buffer(this.#public);
  }

  computeSecret(peer) {
    peer = bytesOf(peer);
    const secret = native.dhSecret(
      this.#prime,
      this.#generator,
      this.#private ?? new Uint8Array(0),
      peer,
    );
    switch (secret) {
      case "too small":
      case "too large":
        throw nodeError("ERR_CRYPTO_INVALID_KEYLEN", `Supplied key is ${secret}`);
      case "invalid":
        throw nodeError("ERR_CRYPTO_INVALID_KEYTYPE", "Supplied key is invalid");
    }
    if (isText(secret) || this.#private === undefined) {
      throw nodeError("ERR_CRYPTO_OPERATION_FAILED", "Failed to compute shared secret");
    }
    return buffer(secret);
  }

  getPublicKey() {
    if (this.#public === undefined) throw missingKey("public");
    return trimmed(this.#public);
  }

  getPrivateKey() {
    if (this.#private === undefined) throw missingKey("private");
    return trimmed(this.#private);
  }

  setPublicKey(key) {
    this.#public = bytesOf(key);
  }

  setPrivateKey(key) {
    this.#private = bytesOf(key);
  }
}

const missingKey = (which) =>
  nodeError("ERR_CRYPTO_INVALID_STATE", `No ${which} key - did you forget to generate one?`);

// a number without the zeros before it
function trimmed(bytes) {
  const first = bytes.findIndex((byte) => byte !== 0);
  return first < 0 ? emptyBuffer(0) : buffer(part(bytes, first));
}

const badGenerator = () => opensslError("DH", 0x65, "bad generator");

class DiffieHellman extends DhExchange {
  constructor(...args) {
    if (args.length !== 2) {
      throw nodeError("ERR_MISSING_ARGS", "Constructor must have two arguments");
    }
    const [prime, generator] = args;
    super(...(typeof prime === "number" ? newGroup(prime, generator) : ownGroup(prime, generator)));
  }
}

function newGroup(bits, generator) {
  if (bits < 2) throw opensslError("DH", 0x7e, "modulus too small");
  if (typeof generator !== "number") {
    throw nodeError("ERR_INVALID_ARG_TYPE", "Second argument must be an int32");
  }
  if (generator < 2) throw badGenerator();
  const [add, rem] = generator === 2 ? [24, 23] : generator === 5 ? [60, 59] : [12, 11];
  const prime =
    bits >= 512 && bits <= 10000
      ? native.makePrime(bits, true, smallNumber(add), smallNumber(rem))
      : "modulus too small";
  if (isText(prime)) throw nodeError("ERR_INVALID_ARG_VALUE", "Invalid DH parameters");
  return [new Uint8Array(prime), smallNumber(generator)];
}

function ownGroup(prime, generator) {
  prime = bytesOf(prime);
  if (typeof generator === "number") {
    if (generator < 2) throw badGenerator();
    generator = smallNumber(generator);
  } else {
    generator = bytesOf(generator);
    if (bitSize(generator) < 2) throw badGenerator();
  }
  if (bitSize(prime) >= 512 && compareNumbers(generator, prime) >= 0) throw badGenerator();
  return [prime, generator];
}

class DiffieHellmanGroup extends DhExchange {
  constructor(name) {
    super(groupPrime(name), smallNumber(2));
  }
}

// ---- the same over a curve ----

class ECDH {
  #curve;
  #private;
  #public;

  constructor(curve) {
    if (curveName(curve) === null) throw nodeError("ERR_CRYPTO_INVALID_CURVE");
    this.#curve = curve;
  }

  generateKeys() {
    // with the whole curve in it, because not every one has a number
    const der = native.makeKey("ec", this.#curve, true);
    if (isText(der)) throw nodeError("ERR_CRYPTO_OPERATION_FAILED", "Failed to generate key");
    const data = new KeyData(kKeyTypePrivate, "ec", new Uint8Array(der));
    const handle = handleOf(data);
    this.#private = trimmed(handle.exportECPrivateRaw());
    this.#public = handle.exportECPublicRaw(4);
  }

  computeSecret(peer) {
    if (!this.#isSound()) throw nodeError("ERR_CRYPTO_INVALID_KEYPAIR");
    peer = bytesOf(peer);
    if (native.curvePoint(this.#curve, peer) === null) return "ERR_CRYPTO_ECDH_INVALID_PUBLIC_KEY";
    const secret = native.curveSecret(this.#curve, this.#private, peer);
    if (secret === null) {
      throw nodeError("ERR_CRYPTO_OPERATION_FAILED", "Failed to compute ECDH key");
    }
    return buffer(secret);
  }

  #isSound() {
    if (this.#private === undefined || this.#public === undefined) return false;
    const own = native.curvePublic(this.#curve, this.#private);
    return own !== null && isSame(new Uint8Array(own), this.#public);
  }

  getPublicKey(form) {
    if (this.#public === undefined) {
      throw nodeError("ERR_CRYPTO_OPERATION_FAILED", "Failed to get ECDH public key");
    }
    return buffer(pointAs(this.#curve, this.#public, form));
  }

  getPrivateKey() {
    if (this.#private === undefined) {
      throw nodeError("ERR_CRYPTO_OPERATION_FAILED", "Failed to get ECDH private key");
    }
    return buffer(this.#private);
  }

  setPrivateKey(key) {
    key = bytesOf(key);
    const shown = native.curvePublic(this.#curve, key);
    if (shown === null) {
      throw nodeError(
        "ERR_CRYPTO_INVALID_KEYTYPE",
        "Private key is not valid for specified curve.",
      );
    }
    this.#private = trimmed(key);
    this.#public = new Uint8Array(shown);
  }

  setPublicKey(key) {
    this.#public = wholePoint(this.#curve, key);
  }
}

function wholePoint(curve, key) {
  const point = native.curvePoint(curve, bytesOf(key));
  if (point === null) {
    throw nodeError("ERR_CRYPTO_OPERATION_FAILED", "Failed to convert Buffer to EC_POINT");
  }
  return new Uint8Array(point);
}

function ECDHConvertKey(key, curve, form) {
  if (viewOf(key).length === 0) return "";
  if (curveName(curve) === null) throw nodeError("ERR_CRYPTO_INVALID_CURVE");
  return buffer(pointAs(curve, wholePoint(curve, key), form));
}

const notDerived = () => nodeError("ERR_CRYPTO_OPERATION_FAILED", "Deriving bits failed");

// both keys take five arguments, the public one first
class DHBitsJob extends Job {
  constructor(mode, ...args) {
    super();
    const shown = anyKeyOf(...args.slice(0, 5)).shown;
    const hidden = privateKeyOf(...args.slice(5, 10));
    this.prepare(mode, () => made(native.agree(hidden.bytes, shown.bytes), notDerived));
  }
}

// ---- a secret that only the owner of a key can find ----

const kemKinds = ["rsa", "ec", "x25519", "x448", ...quantumKem];

class KEMEncapsulateJob extends Job {
  constructor(mode, ...args) {
    super();
    const data = anyKeyOf(...args.slice(0, 5)).shown;
    const failed = () => nodeError("ERR_CRYPTO_OPERATION_FAILED", "Encapsulation failed");
    const give = (extra) => {
      if (isText(extra)) throw failed();
      const both = native.encapsulate(data.bytes, new Uint8Array(extra));
      if (both === null) throw failed();
      const [sharedKey, ciphertext] = both;
      if (mode === kCryptoJobWebCrypto) return { sharedKey, ciphertext };
      return both.map(buffer);
    };
    this.prepareSlow(
      mode,
      (isLater) => {
        if (!kemKinds.includes(data.kind)) throw failed();
        if (data.kind === "rsa") return random(2 * rsaSize(data), isLater);
        if (quantumKem.includes(data.kind)) return random(32, isLater);
        const recipe = ephemeral(data);
        return isLater ? native.makeKeyLater(...recipe) : native.makeKey(...recipe);
      },
      give,
    );
  }
}

function ephemeral(data) {
  if (data.kind !== "ec") return [data.kind];
  const { namedCurve } = handleOf(data).keyDetail({});
  return ["ec", namedCurve, true];
}

class KEMDecapsulateJob extends Job {
  constructor(mode, ...args) {
    super();
    const data = privateKeyOf(...args.slice(0, 5));
    const ciphertext = bytesOf(args[5]);
    this.prepare(mode, () => {
      const secret = kemKinds.includes(data.kind) ? native.decapsulate(data.bytes, ciphertext) : null;
      if (secret === null) throw nodeError("ERR_CRYPTO_OPERATION_FAILED", "Decapsulation failed");
      return mode === kCryptoJobWebCrypto ? secret : buffer(secret);
    });
  }
}

// ---- encrypting with rsa ----

const rsaReasons = {
  __proto__: null,
  "bad fixed header decrypt": 0x66,
  "bad pad byte count": 0x67,
  "block type is not 01": 0x6a,
  "data greater than mod len": 0x6c,
  "data too large for key size": 0x6e,
  "data too small": 0x6f,
  "null before block missing": 0x71,
  "unknown padding type": 0x76,
  "key size too small": 0x78,
  "oaep decoding error": 0x79,
  "data too small for key size": 0x7a,
  "data too large for modulus": 0x84,
  "invalid padding": 0x8a,
  "invalid length": 0xb5,
};

const wrongPadding = [
  "bad fixed header decrypt",
  "bad pad byte count",
  "block type is not 01",
  "null before block missing",
  "invalid padding",
];

function rsaError(reason, operation, isOaep) {
  const number = rsaReasons[reason];
  if (number === undefined) return new Error(reason);
  const stack = [];
  if (operation === "seal" || operation === "unseal") {
    stack.push(
      opensslText("EVP", 0xea, "provider signature failure"),
      opensslText("PROV", 0x80004, "RSA lib"),
    );
    if (wrongPadding.includes(reason)) {
      stack.push(opensslText("RSA", 0x72, "padding check failed"));
    }
  } else if (operation === "decrypt" && isOaep && reason !== "oaep decoding error") {
    stack.push(opensslText("PROV", 0xa2, "failed to decrypt"));
  }
  return opensslError("RSA", number, reason, stack.length > 0 ? stack : undefined);
}

// openssl fails without saying why
const noReason = () => new Error("error:00000000:lib(0)::reason(0)");

const unsupportedPadding = () =>
  opensslError("PROV", 0xa5, "illegal or unsupported padding mode");

const rsaSize = (data) => Math.ceil(handleOf(data).keyDetail({}).modulusLength / 8);

// an operation is to encrypt or decrypt, or to seal or unseal, which is the same
// with the two halves of the key the other way round
function rsa(operation, data, message, padding, digest, label, mgfDigest) {
  const isSealing = operation === "seal" || operation === "unseal";
  if (!data.kind.startsWith("rsa")) {
    if (operation === "seal") throw noReason();
    if (operation === "unseal") {
      throw opensslError("EVP", 0xed, "provider signature not supported");
    }
    throw opensslError("EVP", 0x96, "operation not supported for this keytype");
  }
  if (operation === "seal" && padding === 6) {
    throw opensslError("PROV", 0xa6, "invalid digest length", [
      opensslText("EVP", 0xea, "provider signature failure"),
    ]);
  }
  if (data.kind === "rsa-pss") {
    if (operation === "seal") throw unsupportedPadding();
    throw opensslError("PROV", 0xb2, "operation not supported for this keytype");
  }
  const names = isSealing ? ["pkcs1", "pkcs1", , ""] : ["oaep", "pkcs1", , "", "oaep"];
  const name = names[padding];
  const size = rsaSize(data);
  if (name === undefined) {
    if (isSealing) {
      if (padding === 5) throw opensslError("PROV", 0xaa, "invalid x931 digest");
      throw unsupportedPadding();
    }
    if (padding === 6) throw noReason();
    if (operation === "decrypt") {
      // it looks at the message first
      const looked = native.rsa(
        data.bytes, true, operation, "", message, "", "", new Uint8Array(0), new Uint8Array(0),
      );
      if (isText(looked)) throw rsaError(looked, operation, false);
    }
    throw rsaError("unknown padding type", operation, false);
  }
  const isOaep = name === "oaep";
  digest ??= "sha1";
  if (isOaep && isXof(digest)) throw rsaError("invalid length", "encrypt", false);
  if (isOaep && isXof(mgfDigest)) {
    throw opensslError("EVP", 0xe8, "provider asym cipher failure");
  }
  const needsRandom = operation === "encrypt" && name !== "";
  const answer = native.rsa(
    data.bytes,
    data.isPrivate,
    operation,
    name,
    message,
    digest,
    mgfDigest ?? digest,
    label ?? new Uint8Array(0),
    needsRandom ? random(2 * size) : new Uint8Array(0),
  );
  if (isText(answer)) throw rsaError(answer, operation, isOaep);
  return answer;
}

function checkDigest(name) {
  if (isText(name) && !isDigest(name)) throw nodeError("ERR_OSSL_EVP_INVALID_DIGEST");
}

// five arguments for the key, and then the message and how to pad it
function rsaFunction(operation) {
  const isPrivate = operation === "seal" || operation === "decrypt";
  return (...args) => {
    const [message, padding, digest, label, mgfDigest] = args.slice(5);
    checkDigest(digest);
    checkDigest(mgfDigest);
    const key = (isPrivate ? privateKeyOf : anyKeyOf)(...args.slice(0, 5));
    return buffer(
      rsa(
        operation,
        isPrivate ? key : key.shown,
        bytesOf(message),
        padding,
        digest ?? undefined,
        label === undefined ? undefined : bytesOf(label),
        mgfDigest ?? undefined,
      ),
    );
  };
}

// ---- encrypting for web crypto ----

const kWebCryptoCipherEncrypt = 0;
const kWebCryptoCipherDecrypt = 1;

const cipherFailed = () => nodeError("ERR_CRYPTO_OPERATION_FAILED", "Cipher job failed");

class RSACipherJob extends Job {
  constructor(mode, direction, key, message, variant, digest, label) {
    super();
    if (variant !== kKeyVariantRSA_OAEP) throw nodeError("ERR_CRYPTO_INVALID_KEYTYPE");
    checkedDigest(digest);
    const operation = direction === kWebCryptoCipherEncrypt ? "encrypt" : "decrypt";
    message = bytesOf(message);
    label = label === undefined ? undefined : bytesOf(label);
    this.prepare(mode, () => rsa(operation, key.data, message, 4, digest, label));
  }
}

const aesVariants = { __proto__: null };
const aesModes = [];
for (const mode of ["CTR", "CBC", "GCM", "KW", "OCB"]) {
  for (const size of [128, 192, 256]) {
    aesVariants[`kKeyVariantAES_${mode}_${size}`] = aesModes.length;
    aesModes.push([mode, size]);
  }
}

class AESCipherJob extends Job {
  constructor(mode, direction, key, message, variant, iv, length, aad) {
    super();
    const [kind, size] = aesModes[variant];
    const encrypts = direction === kWebCryptoCipherEncrypt;
    message = bytesOf(message);
    iv = iv === undefined ? undefined : bytesOf(iv);
    aad = aad == null ? undefined : bytesOf(aad);
    if (kind === "CTR" && (iv.length !== 16 || length === 0 || length > 128)) {
      throw nodeError("ERR_CRYPTO_INVALID_COUNTER");
    }
    if (kind === "CBC" ? iv.length < 16 : iv?.length === 0 || (kind === "OCB" && iv.length > 15)) {
      throw nodeError("ERR_CRYPTO_INVALID_IV");
    }
    const secret = key.data.bytes;
    const name = `aes-${size}-${kind.toLowerCase()}`;
    this.prepare(mode, () => {
      if (secret.length !== size / 8) throw cipherFailed();
      switch (kind) {
        case "CTR":
          return countedCipher(name, secret, iv, message, length);
        case "CBC":
          return ciphered(name, secret, part(iv, 0, 16), encrypts, message);
        case "KW":
          if (message.length < (encrypts ? 16 : 24) || message.length % 8 !== 0) throw cipherFailed();
          return ciphered(`aes${size}-wrap`, secret, emptyBuffer(8, 0xa6), encrypts, message);
        default:
          return ciphered(name, secret, iv, encrypts, message, length, aad);
      }
    });
  }
}

// the tag, if there is one, goes after the message
function ciphered(name, key, iv, encrypts, message, tagSize = 0, aad) {
  let tag;
  if (tagSize > 0 && !encrypts) {
    if (message.length < tagSize) throw cipherFailed();
    tag = part(message, message.length - tagSize);
    message = part(message, 0, message.length - tagSize);
  }
  const done = runCipher(name, key, iv, encrypts, message, tagSize, tag, aad);
  if (done === null) throw cipherFailed();
  const [out, made] = done;
  if (tagSize === 0 || !encrypts) return toArrayBuffer(new Uint8Array(out));
  return toArrayBuffer(concatBytes([new Uint8Array(out), new Uint8Array(made, 0, tagSize)]));
}

function toArrayBuffer(bytes) {
  return bytes.buffer.slice(bytes.byteOffset, bytes.byteOffset + bytes.length);
}

// only the last `length` bits of the counter count, and the rest stays as it is
function countedCipher(name, key, iv, message, length) {
  const mask = (1n << BigInt(length)) - 1n;
  const counter = BigInt(`0x${buffer(iv).toString("hex")}`);
  const blocks = BigInt(Math.ceil(message.length / 16));
  if (blocks > mask + 1n) throw cipherFailed();
  const left = mask + 1n - (counter & mask);
  if (blocks <= left) return ciphered(name, key, iv, true, message);
  const at = Number(left) * 16;
  const start = toBuffer((counter & ~mask).toString(16).padStart(32, "0"), "hex");
  return toArrayBuffer(
    concatBytes([
      new Uint8Array(ciphered(name, key, iv, true, part(message, 0, at))),
      new Uint8Array(ciphered(name, key, start, true, part(message, at))),
    ]),
  );
}

class ChaCha20Poly1305CipherJob extends Job {
  constructor(mode, direction, key, message, iv, aad) {
    super();
    iv = bytesOf(iv);
    if (iv.length !== 12) throw nodeError("ERR_CRYPTO_INVALID_IV");
    message = bytesOf(message);
    aad = aad == null ? undefined : bytesOf(aad);
    const encrypts = direction === kWebCryptoCipherEncrypt;
    this.prepare(mode, () =>
      ciphered("chacha20-poly1305", key.data.bytes, iv, encrypts, message, 16, aad),
    );
  }
}

// ---- digests for web crypto ----

class HashJob extends Job {
  constructor(mode, digest, message, bits) {
    super();
    const invalid = (text) => nodeError("ERR_CRYPTO_INVALID_DIGEST", text);
    if (!isDigest(digest)) throw invalid(`Invalid digest: ${digest}`);
    message = bytesOf(message);
    const size = bits === undefined ? undefined : Math.floor(bits / 8);
    if (size !== undefined && !isXof(digest) && size !== digestSize(digest)) {
      throw invalid("Digest method not supported");
    }
    this.prepare(mode, () => {
      if (size === 0) return new ArrayBuffer(0);
      return toArrayBuffer(hashed(digest, size, message));
    });
  }
}

function hashed(digest, size, message) {
  const hash = new binding.Hash(digest, size);
  hash.update(message);
  return hash.digest();
}

class HmacJob extends Job {
  constructor(mode, purpose, digest, key, message, signature) {
    super();
    checkedDigest(digest);
    const secret = key.data.bytes;
    message = bytesOf(message);
    signature = signature === undefined ? undefined : bytesOf(signature);
    this.prepare(mode, () => {
      const hmac = new binding.Hmac();
      hmac.init(digest, secret);
      hmac.update(message);
      const own = hmac.digest();
      if (purpose === binding.kSignJobModeSign) return toArrayBuffer(own);
      return isSame(own, signature);
    });
  }
}

// ---- keys out of passwords and of other keys ----

function checkedDigest(digest) {
  if (!isDigest(digest)) {
    throw nodeError("ERR_CRYPTO_INVALID_DIGEST", `Invalid digest: ${digest}`);
  }
}

// what openssl says goes along with what was being done
function noDerivation(text) {
  const how = ["EVP", 0x8010c, "unsupported"];
  return opensslError(...how, [opensslText(...how)], text);
}

class HKDFJob extends Job {
  refuse() {
    throw noDerivation("HKDF derivation failed");
  }

  constructor(mode, digest, key, salt, info, size) {
    super();
    checkedDigest(digest);
    const secret = secretOf(key);
    salt = bytesOf(salt);
    info = bytesOf(info);
    const isShake = isXof(digest);
    const room = isShake ? Number(digest.slice(-3)) / 8 : digestSize(digest);
    if (size > 255 * room) throw nodeError("ERR_CRYPTO_INVALID_KEYLEN");
    this.prepare(mode, () => {
      if (size === 0 || isShake) throw new Error("HKDF derivation failed");
      return native.hkdf(digest, secret, salt, info, size);
    });
  }
}

class PBKDF2Job extends Job {
  refuse() {
    throw noDerivation("PBKDF2 derivation failed");
  }

  constructor(mode, password, salt, iterations, size, digest) {
    super();
    password = secretOf(password);
    salt = bytesOf(salt);
    if (iterations < 0) throw nodeError("ERR_OUT_OF_RANGE", "iterations must be <= 2147483647");
    if (size < 0) throw nodeError("ERR_OUT_OF_RANGE", "length must be <= 2147483647");
    const failed = "PBKDF2 derivation failed";
    const unknown = nodeError("ERR_CRYPTO_INVALID_DIGEST", `Invalid digest: ${digest}`);
    const fault = isDigest(digest) ? undefined : noDigest(digest, unknown);
    if (fault === unknown) throw fault;
    const check = () => {
      if (fault !== undefined) throw Object.assign(fault, { message: failed });
      if (size === 0 || iterations === 0) throw new Error(failed);
      if (!isXof(digest)) return;
      const reason = ["PROV", 0xb7, "xof digests not allowed"];
      throw opensslError(...reason, [opensslText(...reason)], failed);
    };
    const args = [digest, password, salt, iterations, size];
    this.prepareSlow(
      mode,
      (isLater) => {
        check();
        return isLater ? native.pbkdf2Later(...args) : native.pbkdf2(...args);
      },
      (bytes) => made(bytes, () => new Error(failed)),
    );
  }
}

const usualScryptMemory = 32 * 1024 * 1024;

class ScryptJob extends Job {
  constructor(mode, password, salt, N, r, p, maxmem, size) {
    super();
    password = bytesOf(password);
    salt = bytesOf(salt);
    checkScrypt(N, r, p, maxmem);
    const args = [password, salt, N, r, p, size];
    this.prepareSlow(mode, (isLater) =>
      isLater ? native.scryptLater(...args) : native.scrypt(...args),
    );
  }
}

// openssl's own checks, in its order
function checkScrypt(N, r, p, maxmem) {
  const invalid = (message) => nodeError("ERR_CRYPTO_INVALID_SCRYPT_PARAMS", message);
  if (r === 0 || p === 0 || N < 2 || !Number.isInteger(Math.log2(N))) throw invalid();
  const tooMuch = () =>
    invalid(
      `Invalid scrypt params: ${opensslText("EVP", 0xac, "memory limit exceeded")}`,
    );
  if (p > (2 ** 30 - 1) / r) throw tooMuch();
  if (16 * r <= 32 && N >= 2 ** (16 * r)) throw tooMuch();
  const needed = 128 * r * p + 32 * r * (N + 2) * 4;
  if (needed > (maxmem === 0 ? usualScryptMemory : maxmem)) throw tooMuch();
}

const argonReasons = {
  __proto__: null,
  "invalid salt length": 0x70,
  "invalid iteration count": 0x7b,
  "invalid output length": 0xd9,
  "invalid thread pool size": 0xea,
  "invalid memory size": 0xeb,
};

// in the order that openssl has
function argonFault(salt, lanes, size, memory, passes) {
  if (salt.length < 8) return "invalid salt length";
  if (size < 4) return "invalid output length";
  if (lanes < 1 || lanes >= 2 ** 24) return "invalid thread pool size";
  if (memory < 8 * lanes) return "invalid memory size";
  return passes < 1 ? "invalid iteration count" : undefined;
}

class Argon2Job extends Job {
  constructor(mode, password, salt, lanes, size, memory, passes, secret, extra, kind) {
    super();
    const sized = [salt, secret, extra].map((bytes) => bytesOf(bytes));
    const args = [kind, secretOf(password), ...sized, lanes, memory, passes, size];
    if (size === 0) {
      this.prepare(mode, () => new ArrayBuffer(0));
      return;
    }
    const fault = argonFault(sized[0], lanes, size, memory, passes);
    if (fault !== undefined) {
      const how = ["PROV", argonReasons[fault], fault];
      this.prepare(mode, () => {
        throw opensslError(...how, [opensslText(...how)], "Argon2 derivation failed");
      });
      return;
    }
    this.prepareSlow(mode, (isLater) =>
      isLater ? native.argon2Later(...args) : native.argon2(...args),
    );
  }
}

// ---- message codes ----

const macReasons = {
  __proto__: null,
  "unsupported": ["EVP", 0x8010c],
  "invalid key length of cipher": ["EVP", 0x82],
  "invalid key length": ["PROV", 0x69],
  "invalid mode": ["PROV", 0x7d],
  "invalid iv length": ["PROV", 0x6d],
  "invalid custom length": ["PROV", 0x6f],
  "invalid salt length": ["PROV", 0x70],
  "not xof or invalid length": ["PROV", 0x71],
  "invalid output length": ["PROV", 0xd9],
};

function mac(name, ...args) {
  const code = native.mac(name, ...args);
  if (code === null) throw nodeError("ERR_CRYPTO_INVALID_MAC", `Invalid MAC: ${name}`);
  if (!Array.isArray(code)) return code;
  const [isNodes, reason] = code;
  if (isNodes) throw nodeError("ERR_INVALID_ARG_VALUE", reason);
  if (reason === "") throw nodeError("ERR_CRYPTO_OPERATION_FAILED", "Failed to initialize MAC");
  const [library, number] = macReasons[reason];
  throw opensslError(library, number, reason.replace(" of cipher", ""));
}

class Mac {
  #name;
  #key;
  #options;
  #chunks = [];

  constructor(name, id, cache, key, digest, cipher, iv, customization, salt, size) {
    this.#name = name;
    this.#key = secretOf(key);
    this.#options = [digest, cipher, iv, customization, salt].map((option) =>
      option === undefined || isText(option) ? option : bytesOf(option),
    );
    this.#options.push(size);
    this.#run(new Uint8Array(0));
  }

  #run(message) {
    return mac(this.#name, this.#key, message, ...this.#options);
  }

  update(data, encoding) {
    this.#chunks.push(bytesOf(data, encoding));
    return true;
  }

  final(encoding) {
    const code = buffer(this.#run(concatBytes(this.#chunks)));
    return encoding === undefined || encoding === "buffer" ? code : code.toString(encoding);
  }
}

class KmacJob extends Job {
  constructor(mode, purpose, key, name, customization, bits, message, signature) {
    super();
    const secret = secretOf(key);
    message = bytesOf(message);
    customization = customization === undefined ? undefined : bytesOf(customization);
    signature = signature === undefined ? undefined : bytesOf(signature);
    this.prepare(mode, () => {
      if (bits % 8 !== 0) throw notDerived();
      const options = [undefined, undefined, undefined, customization, undefined, bits / 8];
      const own = mac(name, secret, message, ...options);
      if (purpose === binding.kSignJobModeSign) return own;
      return isSame(buffer(own), signature);
    });
  }
}

class TurboShakeJob extends Job {
  constructor(mode, name, domain, size, message) {
    super();
    message = bytesOf(message);
    this.prepare(mode, () => native.turboshake(name === "TurboSHAKE256", domain, message, size));
  }
}

class KangarooTwelveJob extends Job {
  constructor(mode, name, customization, size, message) {
    super();
    message = bytesOf(message);
    customization = customization === undefined ? new Uint8Array(0) : bytesOf(customization);
    this.prepare(mode, () => native.kangaroo(name === "KT256", customization, message, size));
  }
}

// ---- spkac ----

// the public key, the challenge and whether the one signed the other. Null if
// it's something else, and undefined if it's nothing
function spkac(data) {
  const text = viewOf(data);
  if (text.length > 2 ** 31 - 1) throw nodeError("ERR_OUT_OF_RANGE", "spkac is too large");
  return text.length === 0 ? undefined : native.spkac(text);
}

function certVerifySpkac(data) {
  const found = spkac(data);
  return found === undefined ? "" : found !== null && found[2];
}

function certExportPublicKey(data) {
  const found = spkac(data);
  if (!found) return "";
  const { kKeyFormatDER, kKeyFormatPEM, kKeyEncodingSPKI } = binding;
  const key = anyKeyOf(new Uint8Array(found[0]), kKeyFormatDER, kKeyEncodingSPKI);
  return buffer(encodeKey(key, kKeyFormatPEM, kKeyEncodingSPKI));
}

function certExportChallenge(data) {
  const found = spkac(data);
  return found ? buffer(found[1]) : "";
}

Object.assign(binding, {
  certVerifySpkac,
  certExportPublicKey,
  certExportChallenge,
  RsaKeyPairGenJob,
  DsaKeyPairGenJob,
  EcKeyPairGenJob,
  DhKeyPairGenJob,
  NamedKeyPairGenJob,
  SecretKeyGenJob,
  kKeyVariantRSA_SSA_PKCS1_v1_5,
  kKeyVariantRSA_PSS,
  kKeyVariantRSA_OAEP,
  OPENSSL_EC_NAMED_CURVE,
  OPENSSL_EC_EXPLICIT_CURVE,
  RandomPrimeJob,
  CheckPrimeJob,
  DiffieHellman,
  DiffieHellmanGroup,
  ECDH,
  ECDHConvertKey,
  DHBitsJob,
  KEMEncapsulateJob,
  KEMDecapsulateJob,
  publicEncrypt: rsaFunction("encrypt"),
  privateDecrypt: rsaFunction("decrypt"),
  privateEncrypt: rsaFunction("seal"),
  publicDecrypt: rsaFunction("unseal"),
  RSACipherJob,
  AESCipherJob,
  ChaCha20Poly1305CipherJob,
  ...aesVariants,
  kWebCryptoCipherEncrypt,
  kWebCryptoCipherDecrypt,
  kWebCryptoKeyFormatRaw: 0,
  kWebCryptoKeyFormatPKCS8: 1,
  kWebCryptoKeyFormatSPKI: 2,
  kWebCryptoKeyFormatJWK: 3,
  HashJob,
  HmacJob,
  HKDFJob,
  PBKDF2Job,
  ScryptJob,
  Argon2Job,
  kTypeArgon2d: 0,
  kTypeArgon2i: 1,
  kTypeArgon2id: 2,
  Mac,
  getMacs: () => native.macs(),
  KmacJob,
  TurboShakeJob,
  KangarooTwelveJob,
});
